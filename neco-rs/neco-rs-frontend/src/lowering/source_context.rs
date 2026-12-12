//! Declaration-only input for source validation, independent of runtime slots.
use super::declarations::{ConstructorSignature, PureFunction, StatementFunction, StructSignature};
use std::collections::{HashMap, HashSet};

use super::{simple_path_segments, single_segment_path_name, ungroup};
use neco_rs_parser::{ElseBranch, Statement, Term};

/// Frontend declaration collection and name normalization precede all runtime
/// evaluation. Source checking, CPU SSA and PTX preparation share these maps.
pub struct SourceDeclarations {
    source_map: crate::core_ir::SourceMap,
    function_contract_positions:
        HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceSpan>,
    type_positions: HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceSpan>,
    source_files: HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceFileId>,
    traits: super::traits::TraitDeclarations,
    members: super::visibility::Members,
    pub(super) functions: HashMap<String, PureFunction>,
    return_graph: super::return_provenance::ReturnGraph,
    pub(super) statement_functions: HashMap<String, StatementFunction>,
    pub(super) constructors: HashMap<String, ConstructorSignature>,
    pub(super) structs: HashMap<String, StructSignature>,
    pub(super) builtin_aliases: HashMap<String, String>,
    pub(super) static_bindings: HashSet<String>,
    pub(super) compiled_kernel_targets: HashSet<String>,
    pub(super) types: super::source_types::TypeDeclarations,
    ptx_declarations: Vec<neco_rs_parser::FunctionDeclaration>,
    ptx_directives: Vec<(
        neco_rs_parser::CompilePtxDeclaration,
        Option<neco_rs_parser::FunctionDeclaration>,
    )>,
    pub imported_values: Vec<(String, super::symbol::DeclarationIdentity)>,
    pub function_identities: HashMap<String, super::symbol::DeclarationIdentity>,
}
impl SourceDeclarations {
    pub fn checkable_function_names(&self) -> impl Iterator<Item = &str> {
        self.statement_functions
            .keys()
            .filter(|name| {
                !self
                    .traits
                    .implementations
                    .abstract_methods
                    .contains_key(*name)
            })
            .map(String::as_str)
    }

    pub fn collect(
        packages: &[neco_rs_parser::ParsedPackage],
        symbols: &super::symbol::SymbolTable<'_>,
    ) -> crate::Result<Self> {
        let mut statement_functions = super::declarations::collect_statement_functions(symbols)?;
        symbols.validate_function_imports()?;
        for (id, f) in symbols
            .function_identities()
            .zip(symbols.function_declarations())
            .filter(|(_, f)| f.effect.as_ref().is_some_and(|e| e.lexeme == "PTX"))
        {
            statement_functions.insert(
                symbols.function_key(&id),
                super::declarations::statement_function_from_decl(f)?,
            );
        }
        let types = super::source_types::TypeDeclarations::collect(symbols)?;
        super::models::validate(packages, symbols, &types)?;
        let traits = super::traits::TraitDeclarations::collect(packages, &types)?;
        let mut type_positions = HashMap::new();
        let mut function_contract_positions = HashMap::new();
        let mut source_map = crate::core_ir::SourceMap::default();
        let mut source_files = HashMap::new();
        let mut files_by_path = HashMap::new();
        for package in packages {
            for file in &package.source_files {
                let Some(source) = &file.source else { continue };
                let relative = file
                    .path
                    .strip_prefix(&package.root_dir)
                    .unwrap_or(&file.path);
                let logical = format!("{}/{}", package.manifest.name, relative.display());
                let id = source_map.register(logical, source.clone());
                files_by_path.insert((package.manifest.name.clone(), file.path.clone()), id);
                let module = super::symbol::module_path(package, file);
                for item in &file.syntax.items {
                    let name = match item {
                        neco_rs_parser::Item::Type(d) => Some(&d.name),
                        neco_rs_parser::Item::Struct(d) => Some(&d.name),
                        _ => None,
                    };
                    if let Some(name) = name
                        && let Some(span) = name.span
                    {
                        type_positions.insert(
                            super::symbol::DeclarationIdentity {
                                package: package.manifest.name.clone(),
                                module: module.clone(),
                                name: name.name.clone(),
                            },
                            source_map
                                .parser_span(id, span)
                                .map_err(|e| crate::Error::Unsupported(e.to_string()))?,
                        );
                    }
                    if let neco_rs_parser::Item::Function(f) = item {
                        let identity = super::symbol::DeclarationIdentity {
                            package: package.manifest.name.clone(),
                            module: module.clone(),
                            name: f.name.name.clone(),
                        };
                        // An explicit effect token is the contract location. For a
                        // value function, only the actual declaration name is known.
                        if let Some(span) = f.effect.as_ref().map(|e| e.span).or(f.name.span)
                            && let Ok(span) = source_map.parser_span(id, span)
                        {
                            function_contract_positions.insert(identity, span);
                        }
                        source_files.insert(
                            super::symbol::DeclarationIdentity {
                                package: package.manifest.name.clone(),
                                module: module.clone(),
                                name: f.name.name.clone(),
                            },
                            id,
                        );
                    }
                }
            }
        }
        for (name, path) in &traits.implementations.source_paths {
            let identity = &traits.implementations.identities[name];
            if let Some(file) = files_by_path.get(&(identity.package.clone(), path.clone())) {
                source_files.insert(identity.clone(), *file);
                if let Some(declaration) = traits.implementations.declarations.get(name)
                    && let Some(span) = declaration
                        .effect
                        .as_ref()
                        .map(|e| e.span)
                        .or(declaration.name.span)
                    && let Ok(span) = source_map.parser_span(*file, span)
                {
                    function_contract_positions.insert(identity.clone(), span);
                }
            }
        }
        let mut result = Self {
            source_map,
            source_files,
            type_positions,
            function_contract_positions,
            members: super::visibility::Members::collect(symbols),
            traits,
            functions: super::declarations::collect_pure_functions(symbols)?,
            return_graph: Default::default(),
            statement_functions,
            constructors: super::declarations::collect_constructors(symbols)?,
            structs: super::declarations::collect_structs(symbols)?,
            builtin_aliases: super::declarations::collect_builtin_aliases(symbols)?,
            static_bindings: HashSet::new(),
            compiled_kernel_targets: HashSet::new(),
            types,
            ptx_declarations: symbols
                .function_identities()
                .zip(symbols.function_declarations())
                .filter(|(_, f)| f.effect.as_ref().is_some_and(|e| e.lexeme == "PTX"))
                .map(|(id, f)| {
                    let mut f = f.clone();
                    f.name.name = symbols.function_key(&id);
                    f
                })
                .collect(),
            ptx_directives: vec![],
            imported_values: vec![],
            function_identities: symbols
                .function_identities()
                .zip(symbols.function_declarations())
                .filter(|(_, f)| !f.effect.as_ref().is_some_and(|e| e.lexeme == "PTX"))
                .chain(
                    symbols
                        .function_identities()
                        .zip(symbols.function_declarations())
                        .filter(|(_, f)| f.effect.as_ref().is_some_and(|e| e.lexeme == "PTX")),
                )
                .map(|(id, _)| (symbols.function_key(&id), id))
                .collect(),
        };
        result
            .traits
            .implementations
            .rewrite_functions(packages, &mut result.statement_functions)?;
        for (name, declaration) in &result.traits.implementations.declarations {
            result.statement_functions.insert(
                name.clone(),
                if result
                    .traits
                    .implementations
                    .abstract_methods
                    .contains_key(name)
                {
                    super::declarations::statement_signature_from_decl(declaration)?
                } else {
                    super::declarations::statement_function_from_decl(declaration)?
                },
            );
            if declaration.effect.is_none() {
                result.functions.insert(
                    name.clone(),
                    super::declarations::pure_function_from_decl(declaration)?,
                );
            }
            result.function_identities.insert(
                name.clone(),
                result.traits.implementations.identities[name].clone(),
            );
            if declaration
                .effect
                .as_ref()
                .is_some_and(|e| e.lexeme == "PTX")
                && !result
                    .traits
                    .implementations
                    .abstract_methods
                    .contains_key(name)
            {
                result.ptx_declarations.push(declaration.clone());
            }
        }
        for (name, function) in &result.statement_functions {
            if let Some(pure) = result.functions.get_mut(name) {
                pure.body = function.body.clone();
            }
        }
        for package in packages {
            for file in &package.source_files {
                for item in &file.syntax.items {
                    if let neco_rs_parser::Item::CompilePtx(c) = item {
                        let identity = super::symbol::DeclarationIdentity {
                            package: package.manifest.name.clone(),
                            module: super::symbol::module_path(package, file),
                            name: c.function_name.clone(),
                        };
                        let key = symbols.function_key(&identity);
                        result.static_bindings.insert(c.value_name.clone());
                        result.compiled_kernel_targets.insert(key.clone());
                        let function = symbols.find_function(&identity).cloned().map(|mut f| {
                            f.name.name = key;
                            f
                        });
                        result.ptx_directives.push((c.clone(), function));
                    }
                }
            }
        }
        result.members.add_functions(&result.function_identities);
        let function_names =
            symbols.owned_function_names(&result.traits.implementations.identities);
        super::owned_names::normalize(
            &mut result.functions,
            &mut result.statement_functions,
            &mut result.structs,
            &mut result.constructors,
            &mut result.builtin_aliases,
            symbols.owned_names(),
            function_names,
        );
        result.return_graph = super::return_provenance::ReturnGraph::new(
            &result.statement_functions,
            &result.function_identities,
            &result.structs,
            &result.types.constructor_evidence(),
            &result.builtin_aliases,
        );
        // Type-result annotations read the same declaration return equations
        // as value provenance. Preserve their normal-result projection; no
        // annotation executes a source call or guesses equality from layout.
        let original_functions = result.statement_functions.clone();
        for (name, function) in &mut result.statement_functions {
            let mut scope = HashMap::new();
            let copy = |ty: &super::source_types::SourceType| {
                result
                    .types
                    .resolve_checked(ty, &HashSet::new())
                    .is_ok_and(|ty| result.types.is_copy(&ty, &HashSet::new()))
            };
            for parameter in &mut function.parameters {
                parameter.ty = result.return_graph.annotation(
                    &parameter.ty,
                    &original_functions,
                    &scope,
                    &result.builtin_aliases,
                    &copy,
                );
                if let Ok(ty) =
                    super::source_types::parse_type(&parameter.ty, &result.builtin_aliases)
                {
                    scope.insert(parameter.name.clone(), ty);
                }
            }
            function.result_ty = result.return_graph.annotation(
                &function.result_ty,
                &original_functions,
                &scope,
                &result.builtin_aliases,
                &copy,
            );
            if let Some(pure) = result.functions.get_mut(name) {
                for (parameter, checked) in pure.parameters.iter_mut().zip(&function.parameters) {
                    parameter.ty = checked.ty.clone();
                }
                pure.result_ty = function.result_ty.clone();
            }
        }
        Ok(result)
    }
    /// Retain ordered global initialization independently of the entry body.
    /// Imports are binding instances, not synthetic local linear declarations.
    pub fn prepare_package_initialization(
        &mut self,
        package: &neco_rs_parser::ParsedPackage,
        symbols: &super::symbol::SymbolTable<'_>,
    ) -> crate::Result<()> {
        for file in &package.source_files {
            for item in &file.syntax.items {
                let neco_rs_parser::Item::Use(use_) = item else {
                    continue;
                };
                if self.traits.is_import(package, file, use_) {
                    continue;
                }
                let resolved = symbols.imported_function(package, file, use_);
                let identity = if let Some(id) = resolved {
                    symbols
                        .find_function(&id)
                        .filter(|f| f.effect.is_none())
                        .and_then(|f| super::declarations::pure_function_from_decl(f).ok())
                        .filter(|f| f.parameters.is_empty())
                        .map(|_| id)
                } else {
                    super::package::resolve_zero_arg_imported_pure_function(
                        package, symbols, &use_.path,
                    )?
                };
                let Some(identity) = identity else {
                    continue;
                };
                let name = symbols.function_key(&identity);
                self.imported_values.push((name, identity));
            }
        }
        Ok(())
    }
    pub fn validate(&self) -> crate::Result<ValidatedSource<'_>> {
        let array_operations = super::ownership::check_with_array_constraints(&self.context())?;
        Ok(ValidatedSource {
            declarations: self,
            array_operations,
        })
    }
    pub(super) fn context(&self) -> SourceContext<'_> {
        SourceContext {
            provenance: Some(SourceProvenance {
                map: &self.source_map,
                files: &self.source_files,
                identities: &self.function_identities,
                function_contract_positions: &self.function_contract_positions,
            }),
            members: Some(&self.members),
            traits: Some((&self.traits.implementations, &self.types)),
            frontend_snapshot: None,
            capture_names: &self.imported_values,
            owned_values: true,
            return_graph: &self.return_graph,
            functions: &self.functions,
            statement_functions: &self.statement_functions,
            constructors: &self.constructors,
            structs: &self.structs,
            builtin_aliases: &self.builtin_aliases,
            static_bindings: &self.static_bindings,
            compiled_kernel_targets: &self.compiled_kernel_targets,
        }
    }
}

/// Source validation proof, borrowing immutable declaration and body data.
/// It is not proof of SSA/owned IR verification and carries no runtime slots.
pub struct ValidatedSource<'a> {
    declarations: &'a SourceDeclarations,
    array_operations: super::ownership::ArrayOperationRequirements,
}
pub struct KernelRequest<'a> {
    pub entry: String,
    pub identity: super::symbol::DeclarationIdentity,
    pub binding: String,
    pub target: &'a str,
    pub block_x: Option<i32>,
}

impl ValidatedSource<'_> {
    pub(super) fn context(&self) -> SourceContext<'_> {
        self.declarations.context()
    }
    pub fn imported_values(&self) -> &[(String, super::symbol::DeclarationIdentity)] {
        &self.declarations.imported_values
    }
    fn validate_generic_ptx_implementation(
        &self,
        declaration: &neco_rs_parser::FunctionDeclaration,
    ) -> crate::Result<()> {
        use super::source_types::ResolvedSourceType as R;
        super::ptx::validate_generic_implementation(declaration)?;
        let checked = self.checked_function(&declaration.name.name)?;
        if matches!(checked.node_type(checked.root()), R::Type | R::Kind(_)) {
            return Err(crate::Error::Unsupported(
                "PTX implementation cannot return frontend metadata".into(),
            ));
        }
        fn symbolic_runtime(t: &R) -> bool {
            match t {
                R::Parameter(_, xs) => xs.is_empty(),
                R::Tuple(xs) => xs.iter().all(symbolic_runtime),
                R::SharedView(x) | R::DeviceView(x) => symbolic_runtime(x),
                R::Scalar(n) => matches!(
                    n.as_str(),
                    "i32" | "i64" | "u32" | "u64" | "f32" | "u8" | "bool"
                ),
                R::Unit => true,
                _ => false,
            }
        }
        let function = self.function(&declaration.name.name)?;
        let parameters = super::source_types::frontend_parameter_names(function)
            .into_iter()
            .collect();
        let mut signature_types = Vec::new();
        for term in function
            .parameters
            .iter()
            .filter(|p| !super::source_syntax::is_frontend_type_parameter(&p.ty))
            .map(|p| &p.ty)
            .chain(std::iter::once(&function.result_ty))
        {
            let source = super::source_types::parse_type(term, &HashMap::new())?;
            signature_types.push(
                self.declarations
                    .types
                    .resolve_checked(&source, &parameters)?,
            );
        }
        let mut types = super::source_types::ConcreteTypes::new(self.declarations.types.clone());
        for index in 0..checked.nodes().len() {
            let node = super::checked_source::CheckedNodeId(index);
            match checked.call(node) {
                Some(super::checked_source::ResolvedCall::Builtin(name)) => {
                    if super::scalar::scalar_primitive(name)
                        .is_some_and(|p| !super::scalar::ptx_primitive_allowed(name, p))
                    {
                        return Err(crate::Error::Unsupported(format!(
                            "PTX implementation: unsupported numeric primitive `{name}`"
                        )));
                    }
                }
                Some(super::checked_source::ResolvedCall::Function(identity))
                    if self
                        .function(self.function_key(identity)?)?
                        .effect
                        .as_deref()
                        != Some("PTX") =>
                {
                    return Err(crate::Error::Unsupported(format!(
                        "PTX implementation cannot call CPU helper `{}`",
                        identity.qualified()
                    )));
                }
                _ => (),
            }
        }
        for ty in signature_types.iter().chain(
            (0..checked.nodes().len())
                .map(|index| checked.node_type(super::checked_source::CheckedNodeId(index))),
        ) {
            if matches!(ty, R::Never | R::Type | R::Kind(_) | R::Constructor(_)) {
                continue;
            }
            match self
                .declarations
                .types
                .concretize_checked(ty, &HashMap::new())
            {
                Ok(concrete) => {
                    if self.declarations.types.contains_metadata(&concrete)? {
                        return Err(crate::Error::Unsupported(
                            "PTX implementation cannot use frontend metadata aggregates".into(),
                        ));
                    }
                    let id = types.intern(&concrete)?;
                    crate::core_ir::verify_target_type(
                        types.module(),
                        id,
                        crate::core_ir::Target::Ptx,
                    )
                    .map_err(|e| crate::Error::Unsupported(format!("PTX implementation: {e}")))?;
                }
                Err(_) if symbolic_runtime(ty) => (),
                Err(e) => return Err(e),
            }
        }
        Ok(())
    }
    pub fn kernel_requests(
        &self,
    ) -> crate::Result<impl Iterator<Item = crate::Result<KernelRequest<'_>>> + '_> {
        for declaration in &self.declarations.ptx_declarations {
            if self
                .declarations
                .traits
                .implementations
                .is_generic_method(&declaration.name.name)
            {
                self.validate_generic_ptx_implementation(declaration)?;
                continue;
            }
            super::ptx::validate_declaration(declaration, &self.declarations.structs)?;
            // Target checking precedes metadata erasure. CPU's frontend
            // aggregate ABI must not enable Type-bearing structs on PTX.
            let signature = self.specialize_signature(&declaration.name.name, &[])?;
            if signature.result.is_none() {
                return Err(crate::Error::Unsupported(format!(
                    "PTX function `{}` cannot return frontend metadata",
                    declaration.name.name
                )));
            }
            let checked = self.checked_function(&declaration.name.name)?;
            let mut types =
                super::source_types::ConcreteTypes::new(self.declarations.types.clone());
            for concrete in signature.parameters.iter().chain(signature.result.iter()) {
                if self.declarations.types.contains_metadata(concrete)? {
                    return Err(crate::Error::Unsupported(format!(
                        "PTX function `{}` cannot use frontend metadata aggregates",
                        declaration.name.name
                    )));
                }
                let id = types.intern(concrete)?;
                crate::core_ir::verify_target_type(types.module(), id, crate::core_ir::Target::Ptx)
                    .map_err(|e| {
                        crate::Error::Unsupported(format!(
                            "PTX function `{}`: {e}",
                            declaration.name.name
                        ))
                    })?;
            }
            for index in 0..checked.nodes().len() {
                use super::source_types::{ConcreteType, ResolvedSourceType as R};
                let node = super::checked_source::CheckedNodeId(index);
                match checked.call(node) {
                    Some(super::checked_source::ResolvedCall::Builtin(name)) => {
                        if super::scalar::scalar_primitive(name)
                            .is_some_and(|p| !super::scalar::ptx_primitive_allowed(name, p))
                        {
                            return Err(crate::Error::Unsupported(format!(
                                "PTX function `{}`: unsupported numeric primitive `{name}`",
                                declaration.name.name
                            )));
                        }
                    }
                    Some(super::checked_source::ResolvedCall::Function(identity)) => {
                        let arguments = checked
                            .type_arguments(node)
                            .iter()
                            .map(|t| {
                                self.declarations
                                    .types
                                    .concretize_checked(t, &HashMap::new())
                            })
                            .collect::<crate::Result<Vec<_>>>()?;
                        let (identity, arguments) =
                            self.resolve_function_call(identity, &arguments)?;
                        if identity.name != "$clone$copy"
                            && self
                                .specialize_signature(self.function_key(&identity)?, &arguments)?
                                .target
                                != crate::core_ir::Target::Ptx
                        {
                            return Err(crate::Error::Unsupported(format!(
                                "PTX function `{}` cannot call CPU helper `{}`",
                                declaration.name.name,
                                identity.qualified()
                            )));
                        }
                    }
                    _ => (),
                }
                let ty = checked.node_type(node);
                if matches!(ty, R::Never | R::Type | R::Kind(_) | R::Constructor(_)) {
                    continue;
                }
                let concrete = self
                    .declarations
                    .types
                    .concretize_checked(ty, &HashMap::new())?;
                if !matches!(concrete, ConcreteType::Type)
                    && self.declarations.types.contains_metadata(&concrete)?
                {
                    return Err(crate::Error::Unsupported(format!(
                        "PTX function `{}` cannot use frontend metadata aggregates",
                        declaration.name.name
                    )));
                }
                let id = types.intern(&concrete)?;
                crate::core_ir::verify_target_type(types.module(), id, crate::core_ir::Target::Ptx)
                    .map_err(|e| {
                        crate::Error::Unsupported(format!(
                            "PTX function `{}`: {e}",
                            declaration.name.name
                        ))
                    })?;
            }
        }
        let mut names = HashSet::new();
        Ok(self
            .declarations
            .ptx_directives
            .iter()
            .map(move |(directive, function)| {
                if !names.insert(&directive.value_name) {
                    return Err(crate::Error::Unsupported(format!(
                        "duplicate compiled PTX value `{}`",
                        directive.value_name
                    )));
                }
                let mut function = function.clone().ok_or_else(|| {
                    crate::Error::Unsupported(format!(
                        "`#compile_ptx` target `{}` was not found",
                        directive.function_name
                    ))
                })?;
                let checked = self.function(&function.name.name)?;
                let mut ty = &mut function.ty;
                for parameter in &checked.parameters {
                    let Term::Arrow(arrow) = ty else {
                        unreachable!("collected PTX signature")
                    };
                    match &mut arrow.parameter {
                        neco_rs_parser::ArrowParameter::Binder(b) => *b.ty = parameter.ty.clone(),
                        neco_rs_parser::ArrowParameter::Domain(t) => **t = parameter.ty.clone(),
                    }
                    ty = &mut arrow.result;
                }
                *ty = checked.result_ty.clone();
                super::ptx::validate_kernel_signature(&function)?;
                let identity = self.declarations.function_identities[&function.name.name].clone();
                Ok(KernelRequest {
                    entry: function.name.name,
                    identity,
                    binding: directive.value_name.clone(),
                    target: directive.target.as_deref().unwrap_or("sm_52"),
                    block_x: directive.block_x,
                })
            }))
    }
    pub fn function_key(
        &self,
        identity: &super::symbol::DeclarationIdentity,
    ) -> crate::Result<&str> {
        self.declarations
            .function_identities
            .iter()
            .find_map(|(key, id)| (id == identity).then_some(key.as_str()))
            .ok_or_else(|| {
                crate::Error::Unsupported(format!(
                    "unknown source function identity `{}`",
                    identity.qualified()
                ))
            })
    }
    pub fn function(&self, name: &str) -> crate::Result<&StatementFunction> {
        self.declarations
            .statement_functions
            .get(name)
            .ok_or_else(|| crate::Error::Unsupported(format!("unknown source function `{name}`")))
    }
    pub fn specialize_signature(
        &self,
        name: &str,
        type_arguments: &[super::source_types::ConcreteType],
    ) -> crate::Result<super::source_types::SourceSignature> {
        let declaration = self
            .declarations
            .statement_functions
            .get(name)
            .ok_or_else(|| {
                crate::Error::Unsupported(format!("unknown source function `{name}`"))
            })?;
        let identity = self
            .declarations
            .function_identities
            .get(name)
            .ok_or_else(|| {
                crate::Error::Unsupported(format!("missing source identity `{name}`"))
            })?;
        let source_arguments = type_arguments
            .iter()
            .map(|t| self.declarations.types.to_source(t))
            .collect::<crate::Result<Vec<_>>>()?;
        let substitutions = super::source_types::frontend_parameter_names(declaration)
            .into_iter()
            .zip(source_arguments.iter().cloned())
            .collect();
        self.declarations.traits.implementations.check_call(
            "",
            name,
            &substitutions,
            &self.declarations.types,
        )?;
        super::ownership::check_specialization(
            &self.declarations.context(),
            name,
            &source_arguments,
            &self.array_operations,
        )?;
        self.declarations
            .types
            .specialize_signature(identity, declaration, type_arguments)
    }
    pub fn resolve_function_call(
        &self,
        identity: &super::symbol::DeclarationIdentity,
        arguments: &[super::source_types::ConcreteType],
    ) -> crate::Result<(
        super::symbol::DeclarationIdentity,
        Vec<super::source_types::ConcreteType>,
    )> {
        Ok(self
            .declarations
            .traits
            .implementations
            .resolve_call(&identity.name, arguments, &self.declarations.types)?
            .unwrap_or_else(|| (identity.clone(), arguments.to_vec())))
    }
    pub fn resolve_symbolic_call_arguments(
        &self,
        abstract_name: &str,
        implementation: &str,
        arguments: &[super::source_types::SourceType],
    ) -> crate::Result<Vec<super::source_types::SourceType>> {
        self.declarations
            .traits
            .implementations
            .symbolic_call_arguments(
                abstract_name,
                implementation,
                arguments,
                &self.declarations.types,
            )
    }
    pub fn checked_function(
        &self,
        name: &str,
    ) -> crate::Result<super::checked_source::CheckedFunction> {
        self.checked_function_in_context(name, &Default::default())
    }
    pub fn initialized_frontend(
        &self,
        name: &str,
        previous: &std::collections::BTreeMap<String, super::frontend_value::FrontendValue>,
    ) -> super::frontend_value::FrontendValue {
        let mut context = self.declarations.context();
        context.frontend_snapshot = Some(previous);
        super::ownership::initializer_frontend(&context, name)
    }
    pub fn checked_function_in_context(
        &self,
        name: &str,
        snapshot: &std::collections::BTreeMap<String, super::frontend_value::FrontendValue>,
    ) -> crate::Result<super::checked_source::CheckedFunction> {
        use super::checked_source::{CheckedFunction, CheckedNodeId, ResolvedCall, SourceCall};
        let mut context = self.declarations.context();
        context.frontend_snapshot = Some(snapshot);
        let body = super::ownership::checked_body(&context, name)?;
        let mut calls = HashMap::new();
        for (index, node) in body.nodes.iter().enumerate() {
            let Some(call) = &node.call else {
                continue;
            };
            let resolved = match call {
                SourceCall::Function(name) => ResolvedCall::Function(
                    self.declarations
                        .function_identities
                        .get(name)
                        .cloned()
                        .ok_or_else(|| {
                            crate::Error::Unsupported(format!("missing function identity `{name}`"))
                        })?,
                ),
                SourceCall::Constructor(key) => {
                    let (declaration, variant) =
                        self.declarations.types.constructor_identity(key)?;
                    ResolvedCall::Constructor {
                        declaration,
                        variant,
                    }
                }
                SourceCall::Builtin(id) => ResolvedCall::Builtin(id.clone()),
            };
            calls.insert(CheckedNodeId(index), resolved);
        }
        let function = &self.declarations.statement_functions[name];
        let parameters = super::source_types::frontend_parameter_names(function)
            .into_iter()
            .collect();
        let types = body
            .nodes
            .iter()
            .map(|node| {
                self.declarations
                    .types
                    .resolve_checked(&node.ty, &parameters)
            })
            .collect::<crate::Result<Vec<_>>>()?;
        let type_arguments = body
            .nodes
            .iter()
            .map(|node| {
                node.type_arguments
                    .iter()
                    .map(|t| self.declarations.types.resolve_checked(t, &parameters))
                    .collect::<crate::Result<Vec<_>>>()
            })
            .collect::<crate::Result<Vec<_>>>()?;
        let kernels = body
            .nodes
            .iter()
            .enumerate()
            .filter(|(_, node)| !node.kernel_targets.is_empty())
            .map(|(i, node)| {
                let targets = node
                    .kernel_targets
                    .iter()
                    .map(|name| {
                        self.declarations
                            .function_identities
                            .get(name)
                            .cloned()
                            .ok_or_else(|| {
                                crate::Error::Unsupported(format!(
                                    "missing kernel identity `{name}`"
                                ))
                            })
                    })
                    .collect::<crate::Result<Vec<_>>>()?;
                Ok((CheckedNodeId(i), targets))
            })
            .collect::<crate::Result<HashMap<_, _>>>()?;
        let mut patterns = HashMap::new();
        for (index, node) in body.nodes.iter().enumerate() {
            if let super::checked_source::CheckedNodeKind::Expression(t) = &node.kind
                && let Term::Match(m) = super::ungroup(t)
            {
                patterns.insert(
                    CheckedNodeId(index),
                    m.arms
                        .iter()
                        .map(|a| self.declarations.types.resolve_pattern(&a.pattern))
                        .collect::<crate::Result<Vec<_>>>()?,
                );
            }
        }
        CheckedFunction::new(
            self.declarations.function_identities[name].clone(),
            body,
            super::checked_source::CheckedResolutions {
                calls,
                types,
                type_arguments,
                patterns,
                kernels,
                shadowed_literals: self
                    .imported_values()
                    .iter()
                    .filter(|&(name, _)| matches!(name.as_str(), "true" | "false"))
                    .map(|(name, _)| name.clone())
                    .collect(),
            },
        )
        .with_demand(
            self.type_declarations(),
            &self.declarations.return_graph.checked,
        )
    }
    pub fn return_origin(
        &self,
        identity: &super::symbol::DeclarationIdentity,
    ) -> Option<&super::return_provenance::Origin> {
        self.declarations.return_graph.checked.get(identity)
    }
    pub fn type_positions(
        &self,
    ) -> &HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceSpan> {
        &self.declarations.type_positions
    }
    pub fn source_map(&self) -> &crate::core_ir::SourceMap {
        &self.declarations.source_map
    }
    pub fn source_files(
        &self,
    ) -> &HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceFileId> {
        &self.declarations.source_files
    }
    pub fn type_declarations(&self) -> &super::source_types::TypeDeclarations {
        &self.declarations.types
    }
}

#[derive(Clone, Copy)]
pub(super) struct SourceProvenance<'a> {
    pub function_contract_positions:
        &'a HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceSpan>,
    pub map: &'a crate::core_ir::SourceMap,
    pub files: &'a HashMap<super::symbol::DeclarationIdentity, crate::core_ir::SourceFileId>,
    pub identities: &'a HashMap<String, super::symbol::DeclarationIdentity>,
}
pub(super) struct SourceContext<'a> {
    pub provenance: Option<SourceProvenance<'a>>,
    pub members: Option<&'a super::visibility::Members>,
    pub traits: Option<(
        &'a super::traits::Implementations,
        &'a super::source_types::TypeDeclarations,
    )>,
    pub frontend_snapshot:
        Option<&'a std::collections::BTreeMap<String, super::frontend_value::FrontendValue>>,
    pub capture_names: &'a [(String, super::symbol::DeclarationIdentity)],
    pub owned_values: bool,
    pub return_graph: &'a super::return_provenance::ReturnGraph,
    pub functions: &'a HashMap<String, PureFunction>,
    pub statement_functions: &'a HashMap<String, StatementFunction>,
    pub constructors: &'a HashMap<String, ConstructorSignature>,
    pub structs: &'a HashMap<String, StructSignature>,
    pub builtin_aliases: &'a HashMap<String, String>,
    pub static_bindings: &'a HashSet<String>,
    pub compiled_kernel_targets: &'a HashSet<String>,
}
impl<'a> SourceContext<'a> {
    pub fn resolve_builtin_alias<'b>(&'b self, name: &'b str) -> &'b str {
        self.builtin_aliases
            .get(name)
            .map(String::as_str)
            .unwrap_or(name)
    }
}

pub(super) fn block_uses_io_builtin(
    block: &neco_rs_parser::Block,
    state: &SourceContext<'_>,
    visited: &mut HashSet<String>,
) -> bool {
    block.statements.iter().any(|statement| match statement {
        Statement::Let(let_stmt) => term_uses_io_builtin(let_stmt.value.as_ref(), state, visited),
        Statement::Return(term) | Statement::Expression(term) => {
            term_uses_io_builtin(term.as_ref(), state, visited)
        }
        Statement::If(if_stmt) => if_statement_uses_io_builtin(if_stmt, state, visited),
        Statement::Loop(loop_stmt) => loop_uses_io_builtin(loop_stmt, state, visited),
        Statement::Break(value) => value
            .as_deref()
            .is_some_and(|term| term_uses_io_builtin(term, state, visited)),
        Statement::Continue(arguments) => arguments
            .iter()
            .any(|term| term_uses_io_builtin(term, state, visited)),
        Statement::Item(_) => false,
    }) || block
        .tail
        .as_deref()
        .is_some_and(|tail| term_uses_io_builtin(tail, state, visited))
}

pub(super) fn if_statement_uses_io_builtin(
    if_stmt: &neco_rs_parser::IfStatement,
    state: &SourceContext<'_>,
    visited: &mut HashSet<String>,
) -> bool {
    term_uses_io_builtin(if_stmt.condition.as_ref(), state, visited)
        || block_uses_io_builtin(&if_stmt.then_block, state, visited)
        || match &if_stmt.else_branch {
            Some(ElseBranch::Block(block)) => block_uses_io_builtin(block, state, visited),
            Some(ElseBranch::If(if_stmt)) => if_statement_uses_io_builtin(if_stmt, state, visited),
            None => false,
        }
}

pub(super) fn loop_uses_io_builtin(
    loop_expr: &neco_rs_parser::LoopStatement,
    state: &SourceContext<'_>,
    visited: &mut HashSet<String>,
) -> bool {
    loop_expr
        .parameters
        .iter()
        .any(|parameter| term_uses_io_builtin(&parameter.initial, state, visited))
        || block_uses_io_builtin(&loop_expr.body, state, visited)
}

pub(super) fn term_uses_io_builtin(
    term: &Term,
    state: &SourceContext<'_>,
    visited: &mut HashSet<String>,
) -> bool {
    if owned_io_builtin_name(term, state).is_some() {
        return true;
    }

    if state.owned_values
        && let Term::Application { callee, arguments } = ungroup(term)
        && let Some(name) = single_segment_path_name(ungroup(callee))
        && let Some(f) = state.statement_functions.get(name)
    {
        return f.effect.as_deref() == Some("IO")
            || arguments
                .iter()
                .any(|a| term_uses_io_builtin(a, state, visited));
    }

    if builtin_context(term, state).is_some() {
        return match term {
            Term::Application { arguments, .. } => arguments
                .iter()
                .any(|a| term_uses_io_builtin(a, state, visited)),
            _ => false,
        };
    }
    match term {
        Term::Tuple(elements) => elements
            .iter()
            .any(|element| term_uses_io_builtin(element, state, visited)),
        Term::Group(inner) => term_uses_io_builtin(inner, state, visited),
        Term::Path(path) => simple_path_segments(path)
            .is_some_and(|segments| matches!(segments.as_slice(), ["IO", _])),
        Term::Application { callee, arguments } => {
            if let Term::Path(path) = callee.as_ref()
                && let Some(segments) = simple_path_segments(path)
            {
                if matches!(segments.as_slice(), ["IO", _]) {
                    return true;
                }
                if let [name] = segments.as_slice()
                    && visited.insert((*name).to_string())
                    && let Some(function) = state.statement_functions.get(*name)
                    && function.effect.as_deref() == Some("IO")
                    && block_uses_io_builtin(&function.body, state, visited)
                {
                    return true;
                }
            }
            arguments
                .iter()
                .any(|argument| term_uses_io_builtin(argument, state, visited))
        }
        Term::MethodCall { receiver, .. } => term_uses_io_builtin(receiver, state, visited),
        Term::FieldAccess { receiver, .. } => term_uses_io_builtin(receiver, state, visited),
        Term::StructLiteral { fields, .. } => fields
            .iter()
            .any(|field| term_uses_io_builtin(&field.value, state, visited)),
        Term::Arrow(arrow) => match &arrow.parameter {
            neco_rs_parser::ArrowParameter::Binder(binder) => {
                term_uses_io_builtin(&binder.ty, state, visited)
                    || term_uses_io_builtin(&arrow.result, state, visited)
            }
            neco_rs_parser::ArrowParameter::Domain(domain) => {
                term_uses_io_builtin(domain, state, visited)
                    || term_uses_io_builtin(&arrow.result, state, visited)
            }
        },
        Term::Forall(forall) => {
            term_uses_io_builtin(&forall.binder.ty, state, visited)
                || term_uses_io_builtin(&forall.body, state, visited)
        }
        Term::Block(block) => block_uses_io_builtin(block, state, visited),
        Term::If(branch) => if_statement_uses_io_builtin(branch, state, visited),
        Term::Loop(loop_expr) => loop_uses_io_builtin(loop_expr, state, visited),
        Term::Match(match_expr) => {
            term_uses_io_builtin(match_expr.scrutinee.as_ref(), state, visited)
                || match_expr.arms.iter().any(|arm| {
                    arm.guard
                        .as_ref()
                        .is_some_and(|g| term_uses_io_builtin(g, state, visited))
                        || term_uses_io_builtin(arm.result.as_ref(), state, visited)
                })
        }
        Term::Unit
        | Term::StringLiteral(_)
        | Term::CharLiteral(_)
        | Term::IntegerLiteral(_)
        | Term::TypedBinder(_) => false,
    }
}

pub(super) fn owned_io_builtin_name(term: &Term, state: &SourceContext<'_>) -> Option<String> {
    if !state.owned_values {
        return None;
    }
    let callee = match ungroup(term) {
        Term::Application { callee, .. } => ungroup(callee),
        t => t,
    };
    let name = single_segment_path_name(callee)?;
    if state.statement_functions.contains_key(name) {
        return None;
    }
    let id = state.resolve_builtin_alias(name);
    id.starts_with("IO::").then(|| id.to_string())
}

pub(super) fn builtin_context(
    term: &Term,
    state: &super::source_context::SourceContext<'_>,
) -> Option<&'static str> {
    if !state.owned_values {
        return None;
    }
    let Term::Application { callee, .. } = super::ungroup(term) else {
        return None;
    };
    let Term::Path(path) = callee.as_ref() else {
        return None;
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return None;
    }
    let name = &path.segments[0].lexeme;
    // Return stable IDs, never classify a user function by its spelling.
    if state.functions.contains_key(name) || state.statement_functions.contains_key(name) {
        return None;
    }
    match state.resolve_builtin_alias(name) {
        "file_descriptor_code" => Some("file_descriptor_code"),
        "static_bytes_len" => Some("static_bytes_len"),
        "static_bytes_get" => Some("static_bytes_get"),
        "arena_fresh_identity" => Some("arena_fresh_identity"),
        "owned_slots_new" => Some("owned_slots_new"),
        "owned_slots_len" => Some("owned_slots_len"),
        "owned_slots_occupied" => Some("owned_slots_occupied"),
        "owned_slots_take_full" => Some("owned_slots_take_full"),
        "owned_slots_put_empty" => Some("owned_slots_put_empty"),
        "owned_slots_free_empty" => Some("owned_slots_free_empty"),
        "array_new" => Some("array_new"),
        "arrayvl_new" => Some("arrayvl_new"),
        "array_get" => Some("array_get"),
        "array_share_get" => Some("array_share_get"),
        "array_share_clone" => Some("array_share_clone"),
        "array_set" => Some("array_set"),
        "array_len" => Some("array_len"),
        "array_clone" => Some("array_clone"),
        "array_free" => Some("array_free"),
        "array_vec_free" => Some("array_vec_free"),
        "arrayvl_resize" => Some("arrayvl_resize"),
        "array_validate_prefix" => Some("array_validate_prefix"),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn check(source: &str, static_names: &[&str]) -> crate::Result<()> {
        check_with_constructors(source, static_names, &HashMap::new())
    }
    fn check_with_constructors(
        source: &str,
        static_names: &[&str],
        constructors: &HashMap<String, ConstructorSignature>,
    ) -> crate::Result<()> {
        let (_, syntax) = neco_rs_parser::parse_source(source).unwrap();
        let functions = HashMap::new();
        let statement_functions = syntax
            .unwrap()
            .items
            .iter()
            .filter_map(|item| {
                let neco_rs_parser::Item::Function(f) = item else {
                    return None;
                };
                Some((
                    f.name.name.clone(),
                    super::super::declarations::statement_function_from_decl(f).unwrap(),
                ))
            })
            .collect();
        let structs = HashMap::new();
        let builtin_aliases = HashMap::new();
        let static_bindings = static_names.iter().map(|s| (*s).to_string()).collect();
        let graph = super::super::return_provenance::ReturnGraph::new(
            &statement_functions,
            &HashMap::new(),
            &structs,
            &Default::default(),
            &builtin_aliases,
        );
        super::super::ownership::check(&SourceContext {
            provenance: None,
            members: None,
            traits: None,
            frontend_snapshot: None,
            capture_names: &[],
            owned_values: true,
            return_graph: &graph,
            functions: &functions,
            statement_functions: &statement_functions,
            constructors,
            structs: &structs,
            builtin_aliases: &builtin_aliases,
            static_bindings: &static_bindings,
            compiled_kernel_targets: &HashSet::new(),
        })
    }

    #[test]
    fn constructor_diagnostics_without_snapshot_do_not_fabricate_locations() {
        let (_, syntax) = neco_rs_parser::parse_source("#fn parameter:(x:i32)->() {()}").unwrap();
        let neco_rs_parser::Item::Function(f) = &syntax.unwrap().items[0] else {
            panic!()
        };
        let neco_rs_parser::Term::Arrow(arrow) = &f.ty else {
            panic!()
        };
        let neco_rs_parser::ArrowParameter::Binder(binder) = &arrow.parameter else {
            panic!()
        };
        let constructors = HashMap::from([(
            "Box::make".into(),
            ConstructorSignature {
                span: f.name.span,
                type_name: "Box".into(),
                constructor_name: "make".into(),
                parameters: vec![super::super::declarations::ConstructorParameter {
                    span: binder.span,
                    name: None,
                    ty: *binder.ty.clone(),
                }],
                is_rc: false,
                tag: 0,
            },
        )]);
        for (source, code) in [
            ("#fn unused:() {Box::make missing 1i32; ()}", "EARG001"),
            ("#fn unused:() {Box::make (); ()}", "ETYPE001"),
        ] {
            let crate::Error::Diagnostic(d) =
                check_with_constructors(source, &[], &constructors).unwrap_err()
            else {
                panic!()
            };
            assert_eq!(d.code, code);
            assert!(d.primary.is_none() && d.related.is_empty());
            assert!(d.to_string().contains("position unavailable"));
        }
    }

    #[test]
    fn signature_kind_diagnostics_without_snapshot_do_not_fabricate_locations() {
        for source in [
            "#fn unused:(F:i32 -> Type[0])->() {()}",
            "#fn unused:(F:Type[0]->Type[0])->(x:F Type[0])->() {()}",
            "#fn unused:(F:Type[0]->Type[0])->(x:F i32 i32)->() {()}",
            "#fn unused:(F:Type[0]->Type[0])->(x:F)->() {()}",
        ] {
            let crate::Error::Diagnostic(d) = check(source, &[]).unwrap_err() else {
                panic!("expected signature diagnostic")
            };
            assert_eq!(d.code, "ETYPE002");
            assert!(d.primary.is_none());
            assert!(d.related.is_empty());
            assert!(d.to_string().contains("position unavailable"));
        }
    }

    #[test]
    fn ownership_structured_diagnostics_without_snapshot_do_not_fabricate_locations() {
        for (source, code) in [
            ("#fn unused : () { missing }", "ENAME001"),
            ("#fn unused : u8 { 1i32 }", "ETYPE001"),
            (
                "#fn choose:(x:i32)->i32 {x} #fn unused:i32 {choose 1i32 2i32}",
                "EARG001",
            ),
            (
                "#fn choose:(F:Type[1]->Type[0])->i32 {1i32} #fn unused:i32 {choose Rc}",
                "ETYPE002",
            ),
            (
                "#fn unused : (a : ArrayVL i32) -> () { array_free a; array_free a; () }",
                "EOWN001",
            ),
            ("#fn unused : (a : ArrayVL i32) -> () { () }", "EOWN002"),
            (
                "#fn unused : () { #let a = arrayvl_new i32 1i32; #if true { array_free a; } #else { (); }; () }",
                "EOWN003",
            ),
            (
                "#fn unused : () { #let a = arrayvl_new i32 1i32; #loop { array_free a; #break (); }; () }",
                "EOWN004",
            ),
            (
                "#fn unused : () #with IO { #let n = IO::argc (); () }",
                "EEFFECT001",
            ),
            (
                "#fn unused : () { #let n <- IO::argc (); () }",
                "EEFFECT002",
            ),
            ("#fn unused : () { IO::stdout; () }", "EEFFECT002"),
            (
                "#fn unused : i32 #with IO { #return (IO::argc ()); }",
                "EEFFECT001",
            ),
            (
                "#fn device : (n:i32)->i32 #with PTX { n } #fn unused : i32 { device 1i32 }",
                "ETARGET001",
            ),
            ("#fn unused : () { arrayvl_new i32 1i32; () }", "EOWN005"),
            (
                "#fn unused : () { #let _ = arrayvl_new i32 1i32; () }",
                "EOWN005",
            ),
        ] {
            let crate::Error::Diagnostic(diagnostic) = check(source, &[]).unwrap_err() else {
                panic!("expected structured diagnostic: {source}");
            };
            assert_eq!(diagnostic.code, code);
            assert!(diagnostic.primary.is_none());
            assert!(diagnostic.related.is_empty());
            let rendered = diagnostic.to_string();
            assert!(rendered.contains("position unavailable"), "{rendered}");
            assert!(!rendered.contains("[bytes"), "{rendered}");
        }
    }

    #[test]
    fn ownership_witness_without_source_snapshot_reports_missing_position() {
        let error = check("#fn unused : (a : ArrayVL i32) -> () { () }", &[])
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("subject unused binding#0 `a`: live"),
            "{error}"
        );
        assert!(
            error.contains("Parameter at position unavailable"),
            "{error}"
        );
        assert!(!error.contains("[bytes"), "{error}");
    }

    #[test]
    fn declaration_only_checker_preserves_numeric_boundaries_and_unused_checks() {
        for (ty, valid, invalid) in [
            ("i32", "-2147483648i32", "2147483648i32"),
            ("i64", "-0x8000000000000000i64", "9223372036854775808i64"),
            ("u8", "255u8", "256u8"),
            ("f32", "-0.0f32", "not_a_literal"),
        ] {
            check(&format!("#fn unused : {ty} {{ {valid} }}"), &[]).unwrap();
            assert!(check(&format!("#fn unused : {ty} {{ {invalid} }}"), &[]).is_err());
        }
    }

    #[test]
    fn static_bindings_require_no_runtime_descriptor() {
        let source = "#fn size : i32 { static_bytes_len blob }";
        check(source, &["blob"]).unwrap();
        assert!(check(source, &[]).is_err());
    }

    #[test]
    fn declaration_only_checker_preserves_effect_and_owner_rejections() {
        assert!(
            check(
                "#fn work : (x : i32) -> () #with IO { #let _ : () <- IO::sys_exit x; () } #fn f : () #with IO { #let result = work 0i32; () }",
                &[]
            )
            .is_err()
        );
        assert!(check("#fn f : () { #let a = arrayvl_new i32 1i32; () }", &[]).is_err());
        check(
            "#fn f : () { #let a = arrayvl_new i32 1i32; #let _ : () = array_free a; () }",
            &[],
        )
        .unwrap();
    }
}
