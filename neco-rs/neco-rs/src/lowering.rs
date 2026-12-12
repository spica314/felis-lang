pub(crate) struct ValidatedSource<'a>(
    neco_rs_frontend::lowering::source_context::ValidatedSource<'a>,
);

impl<'a> std::ops::Deref for ValidatedSource<'a> {
    type Target = neco_rs_frontend::lowering::source_context::ValidatedSource<'a>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}
pub(crate) use source_ssa::{SourceKernel, SourceModule};

mod package;
pub mod proofs;

#[cfg(test)]
mod frontend_integration_tests;
#[cfg(test)]
mod shared_declarations_tests;

pub(crate) mod source_ssa;

use crate::{Error, Result};
pub(crate) use neco_rs_frontend::lowering::{
    checked_source, frontend_value, models, ownership, return_provenance, scalar, source_admission,
    source_context, source_syntax, source_types, symbol, traits, type_aliases, visibility,
};
use neco_rs_parser::{Item, ParsedPackage, Term};
use symbol::SymbolTable;

fn select_source_entrypoint(
    package: &ParsedPackage,
) -> Result<(
    symbol::DeclarationIdentity,
    &neco_rs_parser::FunctionDeclaration,
)> {
    let entrypoint_names = package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
        .filter_map(|item| match item {
            Item::EntryPoint(entrypoint) => Some(entrypoint.token_ident.lexeme.as_str()),
            _ => None,
        })
        .collect::<Vec<_>>();
    let [entrypoint_name] = entrypoint_names.as_slice() else {
        return match entrypoint_names.as_slice() {
            [] => Err(Error::Unsupported(
                "missing #entrypoint declaration".to_string(),
            )),
            names => Err(Error::Unsupported(format!(
                "multiple #entrypoint declarations are not supported: {}",
                names.join(", ")
            ))),
        };
    };

    let entry_file = package
        .source_files
        .iter()
        .find(|file| {
            file.syntax.items.iter().any(|item| {
                matches!(item,
            Item::EntryPoint(e) if e.token_ident.lexeme == *entrypoint_name)
            })
        })
        .expect("selected entrypoint directive belongs to a source file");
    let entry_module = symbol::module_path(package, entry_file);
    let main_fn = package
        .source_files
        .iter()
        .filter(|file| symbol::module_path(package, file) == entry_module)
        .flat_map(|file| file.syntax.items.iter())
        .find_map(|item| match item {
            Item::Function(function) if function.name.name == *entrypoint_name => Some(function),
            _ => None,
        })
        .ok_or_else(|| {
            Error::Unsupported(format!(
                "missing function body for entrypoint `{entrypoint_name}`"
            ))
        })?;

    validate_entrypoint_signature(main_fn)?;

    if !main_fn
        .body
        .tail
        .as_deref()
        .is_some_and(|tail| matches!(ungroup(tail), Term::Unit | Term::If(_)))
        && !main_fn.body.contains_return()
    {
        return Err(Error::Unsupported(
            "entrypoint body must end with `()`".to_string(),
        ));
    }

    Ok((
        symbol::DeclarationIdentity {
            package: package.manifest.name.clone(),
            module: entry_module,
            name: (*entrypoint_name).into(),
        },
        main_fn,
    ))
}

pub(crate) struct PackageSource {
    packages: Vec<ParsedPackage>,
}

pub(crate) struct PackageEntry {
    declarations: source_context::SourceDeclarations,
    pub entrypoint: String,
}

impl PackageSource {
    pub(crate) fn collect(
        package: &ParsedPackage,
        sysroot: Option<&std::path::Path>,
    ) -> Result<Self> {
        let packages = crate::measure_compilation("collect-packages", || {
            package::collect_owned_packages(package, sysroot)
        })?;
        visibility::validate(&packages)?;
        Ok(Self {
            packages: type_aliases::expand(packages)?,
        })
    }

    pub(crate) fn prepare_entry(&self) -> Result<PackageEntry> {
        let package = self.packages.last().expect("target package is last");
        let (entry_identity, _) = select_source_entrypoint(package)?;
        let symbols = SymbolTable::build(&self.packages);
        let entrypoint = symbols.function_key(&entry_identity);
        let mut declarations = crate::measure_compilation("collect-declarations", || {
            source_context::SourceDeclarations::collect(&self.packages, &symbols)
        })?;
        // This only resolves ordered declaration identities. It executes no source.
        declarations.prepare_package_initialization(package, &symbols)?;
        Ok(PackageEntry {
            declarations,
            entrypoint,
        })
    }

    pub(crate) fn error_context(&self, error: Error) -> Error {
        let aliases = type_aliases::diagnostic_notes(&self.packages);
        if aliases.is_empty() {
            return error;
        }
        match error {
            Error::Diagnostic(mut diagnostic) => {
                diagnostic.notes.extend(aliases);
                Error::Diagnostic(diagnostic)
            }
            error => Error::Unsupported(format!("{error}\n{}", aliases.join("\n"))),
        }
    }
}

impl PackageEntry {
    pub(crate) fn validate(&self) -> Result<ValidatedSource<'_>> {
        let validated =
            crate::measure_compilation("validate-source", || self.declarations.validate())?;
        crate::measure_compilation("runtime-acceptance", || {
            validated.validate_cpu_runtime_acceptance(&self.entrypoint)
        })?;
        Ok(ValidatedSource(validated))
    }
}

fn validate_entrypoint_signature(function: &neco_rs_parser::FunctionDeclaration) -> Result<()> {
    if function
        .effect
        .as_ref()
        .is_some_and(|effect| effect.lexeme != "IO")
    {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` effect must be `IO`",
            function.name.name
        )));
    }

    let mut parameter_count = 0;
    let mut current = &function.ty;
    while let Term::Arrow(arrow) = current {
        parameter_count += 1;
        current = arrow.result.as_ref();
    }

    if parameter_count != 0 {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` must not declare parameters",
            function.name.name
        )));
    }

    if !matches!(current, Term::Unit) {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` must declare result type `()`",
            function.name.name
        )));
    }

    Ok(())
}

pub(crate) use neco_rs_frontend::lowering::{
    normalize_numeric_literal_arguments, reject_control_flow_block_tail, ungroup,
};
