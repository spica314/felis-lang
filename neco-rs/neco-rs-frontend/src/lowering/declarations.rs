use std::collections::{HashMap, HashSet};

use neco_rs_parser::{
    ArrowParameter, Block, ConstructorDeclaration, DeclaredName, FunctionDeclaration,
    StructDeclaration, Term,
};

use crate::{Error, Result};

use super::symbol::SymbolTable;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct PureFunction {
    pub(super) parameters: Vec<PureFunctionParameter>,
    pub(super) result_ty: Term,
    pub(super) body: Block,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct PureFunctionParameter {
    pub(super) name: String,
    pub(super) ty: Term,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StatementFunction {
    pub parameters: Vec<StatementFunctionParameter>,
    pub result_ty: Term,
    pub effect: Option<String>,
    pub body: Block,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StatementFunctionParameter {
    pub span: Option<neco_rs_parser::Span>,
    pub name: String,
    pub ty: Term,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct ConstructorSignature {
    pub(super) span: Option<neco_rs_parser::Span>,
    pub(super) type_name: String,
    pub(super) constructor_name: String,
    pub(super) parameters: Vec<ConstructorParameter>,
    pub(super) is_rc: bool,
    pub(super) tag: i32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct ConstructorParameter {
    pub(super) span: Option<neco_rs_parser::Span>,
    pub(super) name: Option<String>,
    pub(super) ty: Term,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct StructSignature {
    pub(super) type_name: String,
    pub(super) is_rc: bool,
    pub(super) fields: Vec<StructFieldSignature>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct StructFieldSignature {
    pub(super) name: String,
    pub(super) ty: Term,
}

pub(super) fn collect_pure_functions(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, PureFunction>> {
    let mut functions = HashMap::new();
    for (identity, function) in symbols
        .function_identities()
        .zip(symbols.function_declarations())
    {
        if function.effect.is_some() {
            continue;
        }
        let name = symbols.function_key(&identity);
        let value = pure_function_from_decl(function)?;
        if functions.insert(name.clone(), value).is_some() {
            return Err(Error::Unsupported(format!(
                "duplicate function `{name}` is not supported"
            )));
        }
    }
    Ok(functions)
}

pub(super) fn collect_statement_functions(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, StatementFunction>> {
    let mut functions = HashMap::new();
    for (identity, function) in symbols
        .function_identities()
        .zip(symbols.function_declarations())
    {
        if function
            .effect
            .as_ref()
            .is_some_and(|effect| effect.lexeme == "PTX")
        {
            continue;
        }
        let name = symbols.function_key(&identity);
        let value = statement_function_from_decl(function)?;
        if functions.insert(name.clone(), value).is_some() {
            return Err(Error::Unsupported(format!(
                "duplicate function `{name}` is not supported"
            )));
        }
    }
    Ok(functions)
}

pub(super) fn collect_constructors(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, ConstructorSignature>> {
    let mut constructors = HashMap::new();
    for (id, declaration) in symbols.nominal_declarations() {
        let super::symbol::DeclarationRef::Type(original) = declaration else {
            continue;
        };
        let mut type_decl = original.clone();
        type_decl.name.name = symbols.nominal_key(&id);
        let names = symbols.owned_names_for(&id);
        for constructor in &mut type_decl.constructors {
            super::owned_names::term(&mut constructor.ty, &names);
        }
        validate_modifier("type", &type_decl.name.name, type_decl.modifier.as_deref())?;
        validate_type_kind_annotation("type", &type_decl.name, &type_decl.ty, symbols, &id)?;

        for (tag, constructor) in type_decl.constructors.iter().enumerate() {
            let parameters = constructor_parameters(constructor, &type_decl.name, symbols, &id)?;

            let key = constructor_key(&type_decl.name.name, &constructor.name.name);
            let value = ConstructorSignature {
                span: constructor.name.span,
                type_name: type_decl.name.name.clone(),
                constructor_name: constructor.name.name.clone(),
                parameters,
                is_rc: type_decl.modifier.as_deref() == Some("rc"),
                tag: tag as i32,
            };
            if constructors.insert(key.clone(), value).is_some() {
                return Err(Error::Unsupported(format!(
                    "duplicate constructor `{key}` is not supported"
                )));
            }
        }
    }
    Ok(constructors)
}

pub(super) fn collect_structs(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, StructSignature>> {
    let mut structs = HashMap::new();
    let type_names = collect_type_names(symbols)?;
    for (id, declaration) in symbols.nominal_declarations() {
        let super::symbol::DeclarationRef::Struct(original) = declaration else {
            continue;
        };
        let mut struct_decl = original.clone();
        struct_decl.name.name = symbols.nominal_key(&id);
        let names = symbols.owned_names_for(&id);
        for field in &mut struct_decl.fields {
            super::owned_names::term(&mut field.ty, &names);
        }
        let signature = struct_signature_from_decl(&struct_decl, symbols, &id)?;
        if structs
            .insert(signature.type_name.clone(), signature)
            .is_some()
        {
            return Err(Error::Unsupported(format!(
                "duplicate struct `{}` is not supported",
                struct_decl.name.name
            )));
        }
        if type_names.contains(&struct_decl.name.name) {
            return Err(Error::Unsupported(format!(
                "type name `{}` is already used by an algebraic type",
                struct_decl.name.name
            )));
        }
    }
    Ok(structs)
}

pub(super) fn collect_builtin_aliases(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, String>> {
    let mut aliases = HashMap::new();
    let mut ambiguous = HashSet::new();
    let mut seen = HashSet::new();
    for (id, d) in symbols.builtin_identities() {
        if !seen.insert(id.qualified()) {
            return Err(Error::Unsupported(format!(
                "duplicate builtin alias `{}`",
                d.alias
            )));
        }
        let target = if d.builtin_name == "never" {
            "@builtin:never"
        } else {
            &d.builtin_name
        };
        aliases.insert(id.qualified(), target.to_owned());
        if aliases.insert(d.alias.clone(), target.to_owned()).is_some() {
            ambiguous.insert(d.alias.clone());
        }
    }
    for name in ambiguous {
        aliases.remove(&name);
    }
    Ok(aliases)
}

fn collect_type_names(symbols: &SymbolTable<'_>) -> Result<HashSet<String>> {
    let mut type_names = HashSet::new();
    for (id, declaration) in symbols.nominal_declarations() {
        let super::symbol::DeclarationRef::Type(type_decl) = declaration else {
            continue;
        };
        if !type_names.insert(symbols.nominal_key(&id)) {
            return Err(Error::Unsupported(format!(
                "duplicate type `{}` is not supported",
                type_decl.name.name
            )));
        }
    }
    Ok(type_names)
}

fn struct_signature_from_decl(
    struct_decl: &StructDeclaration,
    symbols: &SymbolTable<'_>,
    identity: &super::symbol::DeclarationIdentity,
) -> Result<StructSignature> {
    validate_modifier(
        "struct",
        &struct_decl.name.name,
        struct_decl.modifier.as_deref(),
    )?;
    validate_type_kind_annotation(
        "struct",
        &struct_decl.name,
        &struct_decl.ty,
        symbols,
        identity,
    )?;

    let mut field_names = HashSet::new();
    let mut fields = Vec::new();
    for field in &struct_decl.fields {
        let name = field.token_ident.lexeme.clone();
        if !field_names.insert(name.clone()) {
            return Err(Error::Unsupported(format!(
                "duplicate field `{name}` in struct `{}`",
                struct_decl.name.name
            )));
        }
        fields.push(StructFieldSignature {
            name,
            ty: field.ty.clone(),
        });
    }

    Ok(StructSignature {
        type_name: struct_decl.name.name.clone(),
        is_rc: struct_decl.modifier.as_deref() == Some("rc"),
        fields,
    })
}

fn validate_modifier(decl_kind: &str, name: &str, modifier: Option<&str>) -> Result<()> {
    match modifier {
        Some("rc") | None => Ok(()),
        Some(modifier) => Err(Error::Unsupported(format!(
            "unknown {decl_kind} modifier `{modifier}` on `{name}`"
        ))),
    }
}

fn validate_type_kind_annotation(
    decl_kind: &str,
    name: &DeclaredName,
    ty: &Term,
    symbols: &SymbolTable<'_>,
    identity: &super::symbol::DeclarationIdentity,
) -> Result<()> {
    let mut current = ty;
    while let Term::Arrow(arrow) = current {
        let parameter_ty = match &arrow.parameter {
            ArrowParameter::Binder(binder) => binder.ty.as_ref(),
            ArrowParameter::Domain(domain) => domain.as_ref(),
        };
        if let Err(rejected) = super::source_types::frontend_kind_at(parameter_ty) {
            let error = Error::Unsupported(format!(
                "{decl_kind} `{}` kind parameters must be Type universes or arrows between kinds",
                name.name
            ));
            return Err(symbols.diagnostic_sources.error(
                error,
                Some((identity, rejected.source_span())),
                Some(super::source_types::KIND_ANNOTATION_SHAPE.into()),
                None,
                Some(identity),
            ));
        }
        current = arrow.result.as_ref();
    }

    if is_type_zero_annotation(current) {
        Ok(())
    } else {
        Err(symbols.diagnostic_sources.error(
            Error::Unsupported(format!(
                "{decl_kind} `{}` kind must end in `Type[0]`",
                name.name
            )),
            Some((identity, current.source_span())),
            Some("Type[0]".into()),
            None,
            Some(identity),
        ))
    }
}

fn is_type_zero_annotation(ty: &Term) -> bool {
    let Term::Application { callee, arguments } = ty else {
        return false;
    };
    let Term::Path(path) = callee.as_ref() else {
        return false;
    };
    path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && path.segments[0].lexeme == "Type"
        && matches!(arguments.as_slice(), [Term::IntegerLiteral(level)] if level == "0")
}

fn constructor_parameters(
    constructor: &ConstructorDeclaration,
    type_name: &DeclaredName,
    symbols: &SymbolTable<'_>,
    identity: &super::symbol::DeclarationIdentity,
) -> Result<Vec<ConstructorParameter>> {
    let mut parameter_names = HashSet::new();
    let mut parameters = Vec::new();
    let mut current = &constructor.ty;
    while let Term::Arrow(arrow) = current {
        let (name, ty) = match &arrow.parameter {
            ArrowParameter::Binder(binder) => {
                validate_parameter_name(
                    &mut parameter_names,
                    &binder.name,
                    "constructor",
                    &constructor.name.name,
                )?;
                (Some(binder.name.clone()), binder.ty.as_ref().clone())
            }
            ArrowParameter::Domain(domain) => (None, domain.as_ref().clone()),
        };
        parameters.push(ConstructorParameter {
            span: match &arrow.parameter {
                ArrowParameter::Binder(binder) => binder.span,
                ArrowParameter::Domain(domain) => domain.source_span(),
            },
            name,
            ty,
        });
        current = arrow.result.as_ref();
    }

    let path = match current {
        Term::Path(path) => path,
        Term::Application { callee, .. } => {
            let Term::Path(path) = callee.as_ref() else {
                return Err(invalid_constructor_result_error(
                    constructor,
                    type_name,
                    current,
                    symbols,
                    identity,
                ));
            };
            path
        }
        _ => {
            return Err(invalid_constructor_result_error(
                constructor,
                type_name,
                current,
                symbols,
                identity,
            ));
        }
    };
    if path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && path.segments[0].lexeme == type_name.name
    {
        Ok(parameters)
    } else {
        Err(invalid_constructor_result_error(
            constructor,
            type_name,
            current,
            symbols,
            identity,
        ))
    }
}

fn invalid_constructor_result_error(
    constructor: &ConstructorDeclaration,
    type_name: &DeclaredName,
    current: &Term,
    symbols: &SymbolTable<'_>,
    identity: &super::symbol::DeclarationIdentity,
) -> Error {
    symbols.diagnostic_sources.error(
        Error::Unsupported(format!(
            "constructor `{}` result type must be `{}`",
            constructor.name.name, type_name.name
        )),
        Some((identity, current.source_span())),
        Some(super::ownership::type_display::render(
            &super::source_types::SourceType::Named(identity.qualified(), vec![]),
        )),
        None,
        Some(identity),
    )
}

pub(super) fn constructor_key(type_name: &str, constructor_name: &str) -> String {
    format!("{type_name}::{constructor_name}")
}

pub(super) fn pure_function_from_decl(function: &FunctionDeclaration) -> Result<PureFunction> {
    let mut parameter_names = HashSet::new();
    let mut parameters = Vec::new();
    let mut current = &function.ty;
    while let Term::Arrow(arrow) = current {
        let ArrowParameter::Binder(binder) = &arrow.parameter else {
            return Err(Error::Unsupported(format!(
                "pure function `{}` must use named parameters",
                function.name.name
            )));
        };
        validate_parameter_name(
            &mut parameter_names,
            &binder.name,
            "function",
            &function.name.name,
        )?;
        parameters.push(PureFunctionParameter {
            name: binder.name.clone(),
            ty: binder.ty.as_ref().clone(),
        });
        current = arrow.result.as_ref();
    }
    Ok(PureFunction {
        parameters,
        result_ty: current.clone(),
        body: function.body.clone(),
    })
}

pub(super) fn statement_function_from_decl(
    function: &FunctionDeclaration,
) -> Result<StatementFunction> {
    if function.body.tail.is_none() && !function.body.contains_return() {
        return Err(Error::Unsupported(format!(
            "function `{}` body must end with a value expression",
            function.name.name
        )));
    }
    statement_signature_from_decl(function)
}

/// Collect a declaration signature without requiring an executable body.
pub(super) fn statement_signature_from_decl(
    function: &FunctionDeclaration,
) -> Result<StatementFunction> {
    validate_function_effect(function)?;

    let mut parameter_names = HashSet::new();
    let mut parameters = Vec::new();
    let mut current = &function.ty;
    while let Term::Arrow(arrow) = current {
        let ArrowParameter::Binder(binder) = &arrow.parameter else {
            return Err(Error::Unsupported(format!(
                "function `{}` must use named parameters",
                function.name.name
            )));
        };
        validate_parameter_name(
            &mut parameter_names,
            &binder.name,
            "function",
            &function.name.name,
        )?;
        parameters.push(StatementFunctionParameter {
            span: binder.span,
            name: binder.name.clone(),
            ty: binder.ty.as_ref().clone(),
        });
        current = arrow.result.as_ref();
    }
    Ok(StatementFunction {
        parameters,
        result_ty: current.clone(),
        effect: function.effect.as_ref().map(|effect| effect.lexeme.clone()),
        body: function.body.clone(),
    })
}

fn validate_parameter_name(
    parameter_names: &mut HashSet<String>,
    name: &str,
    decl_kind: &str,
    decl_name: &str,
) -> Result<()> {
    if parameter_names.insert(name.to_string()) {
        return Ok(());
    }
    Err(Error::Unsupported(format!(
        "duplicate parameter `{name}` in {decl_kind} `{decl_name}`"
    )))
}

fn validate_function_effect(function: &FunctionDeclaration) -> Result<()> {
    if function
        .effect
        .as_ref()
        .is_some_and(|effect| !matches!(effect.lexeme.as_str(), "IO" | "PTX"))
    {
        return Err(Error::Unsupported(format!(
            "function `{}` effect must be `IO` or `PTX`",
            function.name.name
        )));
    }
    Ok(())
}
