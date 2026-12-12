//! Compile-time contracts. Nothing in this registry is a runtime value or type alias.
use super::source_types::{ResolvedSourceType, SourceType, TypeDeclarations};
use super::symbol::DeclarationIdentity;
use crate::{Error, Result};
use neco_rs_parser::{ArrowParameter, Item, ParsedPackage, PathExpression, Term};
use std::collections::{BTreeMap, HashSet};
mod implementations;
pub(super) use implementations::{Implementations, source_term};

// Resolved compile-time method signatures; never lowered.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum ContractType {
    Value(ResolvedSourceType),
    Function {
        name: Option<String>,
        parameter: Box<ContractType>,
        result: Box<ContractType>,
    },
    Tuple(Vec<ContractType>),
}
#[derive(Debug)]
pub(super) struct TraitContract {
    pub identity: DeclarationIdentity,
    pub parameter: String,
    pub methods: BTreeMap<String, ContractType>,
}
#[derive(Default, Debug)]
pub(super) struct TraitDeclarations {
    pub contracts: Vec<TraitContract>,
    pub implementations: Implementations,
    imports: HashSet<(Scope, bool, Vec<String>)>,
}

type Scope = Vec<String>;
pub struct Namespace<'a> {
    pub(super) source_files: Vec<&'a neco_rs_parser::ParsedSourceFile>,
    pub items: BTreeMap<Scope, Vec<&'a Item>>,
    packages: HashSet<String>,
    model_names: BTreeMap<Scope, HashSet<&'a str>>,
    pub physical_scopes: BTreeMap<Scope, Scope>,
}
fn error(message: impl Into<String>) -> Error {
    Error::Unsupported(format!("trait declaration: {}", message.into()))
}
pub fn declaration(item: &Item) -> Option<(&str, bool)> {
    Some(match item {
        Item::Trait(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::Struct(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::TypeAlias(d) => (&d.name.lexeme, d.token_keyword_pub.is_some()),
        Item::Type(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::Function(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::BindBuiltin(d) => (&d.alias, false),
        Item::Mod(d) => (&d.name, d.token_keyword_pub.is_some()),
        Item::Prop(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::Theorem(d) => (&d.name.name, d.token_keyword_pub.is_some()),
        Item::Model(d) => (&d.name.lexeme, false),
        _ => return None,
    })
}
impl<'a> Namespace<'a> {
    pub fn new(packages: &'a [ParsedPackage]) -> Self {
        let mut items: BTreeMap<Scope, Vec<&Item>> = BTreeMap::new();
        let mut physical_scopes = BTreeMap::new();
        let mut model_names: BTreeMap<Scope, HashSet<&str>> = BTreeMap::new();
        for package in packages {
            let mut logical_paths = BTreeMap::new();
            fn visit(
                package: &ParsedPackage,
                path: &std::path::Path,
                scope: Scope,
                paths: &mut BTreeMap<std::path::PathBuf, Scope>,
            ) {
                if paths.contains_key(path) {
                    return;
                }
                paths.insert(path.into(), scope.clone());
                if let Some(file) = package.source_files.iter().find(|f| f.path == path) {
                    for item in &file.syntax.items {
                        if let Item::Mod(d) = item {
                            let mut child = scope.clone();
                            child.push(d.name.clone());
                            visit(
                                package,
                                &super::package::module_source_path(path, &d.name),
                                child,
                                paths,
                            );
                        }
                    }
                }
            }
            for file in &package.source_files {
                if file.role != neco_rs_parser::SourceFileRole::Module {
                    visit(package, &file.path, vec![], &mut logical_paths);
                }
            }
            for file in &package.source_files {
                let raw = super::symbol::module_path(package, file);
                let mut scope = vec![package.manifest.name.clone()];
                scope.extend(logical_paths.get(&file.path).unwrap_or(&raw).clone());
                let mut physical = vec![package.manifest.name.clone()];
                physical.extend(raw);
                physical_scopes.insert(scope.clone(), physical);
                let declarations = items.entry(scope.clone()).or_default();
                for item in &file.syntax.items {
                    if let Item::Model(model) = item {
                        model_names
                            .entry(scope.clone())
                            .or_default()
                            .insert(&model.name.lexeme);
                    }
                    declarations.push(item);
                }
            }
        }
        Self {
            source_files: packages.iter().flat_map(|p| &p.source_files).collect(),
            items,
            model_names,
            physical_scopes,
            packages: packages.iter().map(|p| p.manifest.name.clone()).collect(),
        }
    }
    pub fn resolve(&self, scope: &Scope, path: &PathExpression) -> Result<(&'a Item, Scope)> {
        if let [model_name, member_name] = path.segments.as_slice()
            && path.token_keyword_package.is_none()
            && self
                .model_names
                .get(scope)
                .is_some_and(|names| names.contains(model_name.lexeme.as_str()))
        {
            let mut target = scope.clone();
            target.push(super::models::member_name(
                &model_name.lexeme,
                &member_name.lexeme,
            ));
            return self.lookup(scope, &target, &mut HashSet::new());
        }

        let names = path
            .segments
            .iter()
            .map(|s| s.lexeme.clone())
            .collect::<Vec<_>>();
        let mut target = if path.token_keyword_package.is_some() {
            vec![scope[0].clone()]
        } else if names.first().is_some_and(|n| self.packages.contains(n)) {
            vec![]
        } else {
            scope.clone()
        };
        target.extend(names);
        let direct = self.lookup(scope, &target, &mut HashSet::new());
        if direct.is_ok() || path.token_keyword_package.is_some() || path.segments.len() < 2 {
            return direct;
        }
        // An imported module is a namespace binding too (e.g. `array::Array`).
        let mut prefix = scope.clone();
        prefix.push(path.segments[0].lexeme.clone());
        if let Ok((Item::Mod(module), declaring_scope)) =
            self.lookup(scope, &prefix, &mut HashSet::new())
        {
            let mut imported = declaring_scope;
            imported.push(module.name.clone());
            imported.extend(path.segments[1..].iter().map(|s| s.lexeme.clone()));
            return self.lookup(scope, &imported, &mut HashSet::new());
        }
        direct
    }
    pub(super) fn public_target(&self, item: &Item, scope: &Scope) -> Result<()> {
        let (name, _) = declaration(item).ok_or_else(|| error("not an importable declaration"))?;
        let mut target = scope.clone();
        target.push(name.into());
        self.lookup(&vec![], &target, &mut HashSet::new())
            .map(|_| ())
    }
    fn lookup(
        &self,
        requester: &Scope,
        target: &Scope,
        seen: &mut HashSet<Scope>,
    ) -> Result<(&'a Item, Scope)> {
        if !seen.insert(target.clone()) {
            return Err(error("cyclic import or re-export"));
        }
        let (name, parent) = target.split_last().ok_or_else(|| error("empty path"))?;
        let parent = parent.to_vec();
        let items = self
            .items
            .get(&parent)
            .ok_or_else(|| error(format!("unknown module `{}`", parent.join("::"))))?;
        // Crossing a module boundary requires each module on the exposed path.
        for depth in 1..parent.len() {
            let container = parent[..depth].to_vec();
            if requester.starts_with(&parent[..=depth]) {
                continue;
            }
            let module = self
                .items
                .get(&container)
                .and_then(|items| {
                    items.iter().find_map(|item| {
                        if let Item::Mod(d) = item {
                            (d.name == parent[depth]).then_some(d)
                        } else {
                            None
                        }
                    })
                })
                .ok_or_else(|| error("module path is not declared"))?;
            if module.token_keyword_pub.is_none() {
                return Err(error(format!(
                    "private module `{}`",
                    parent[..=depth].join("::")
                )));
            }
        }
        let exports_local = items.iter().any(|item| {
            matches!(item, Item::Use(d)
            if d.token_keyword_pub.is_some() && d.path.token_keyword_package.is_none()
            && d.is_self_export() && d.local_name() == name)
        });
        let mut found = None;
        for item in items {
            if let Some((local, public)) = declaration(item)
                && local == name
            {
                if !requester.starts_with(&parent) && !public && !exports_local {
                    return Err(error(format!(
                        "private declaration `{}`",
                        target.join("::")
                    )));
                }
                if found.replace((*item, parent.clone())).is_some() {
                    return Err(error(format!(
                        "duplicate declaration `{}`",
                        target.join("::")
                    )));
                }
            }
        }
        if let Some(found) = found {
            return Ok(found);
        }
        for item in items {
            let Item::Use(d) = item else { continue };
            if d.local_name() != name {
                continue;
            }
            // A short self use exports/references the existing local binding.
            // It is not another import edge back into this namespace.
            if d.is_self_export() {
                continue;
            }
            if !requester.starts_with(&parent) && d.token_keyword_pub.is_none() && !exports_local {
                continue;
            }
            let names = d
                .path
                .segments
                .iter()
                .map(|s| s.lexeme.clone())
                .collect::<Vec<_>>();
            let mut imported = if d.path.token_keyword_package.is_some() {
                vec![parent[0].clone()]
            } else if names.first().is_some_and(|n| self.packages.contains(n)) {
                vec![]
            } else {
                parent.clone()
            };
            imported.extend(names);
            // `#pub #use local` exports a local declaration (handled above).
            let resolved = self.lookup(&parent, &imported, &mut seen.clone())?;
            if d.alias.is_some() {
                if matches!(resolved.0, Item::Mod(_)) {
                    return Err(error("module aliases are unsupported"));
                }
                if d.token_keyword_pub.is_some() || exports_local {
                    self.public_target(resolved.0, &resolved.1)?;
                }
            }
            if found.replace(resolved).is_some() {
                return Err(error(format!("ambiguous import `{name}`")));
            }
        }
        found.ok_or_else(|| error(format!("unknown name `{}`", target.join("::"))))
    }
}
fn type_zero(term: &Term) -> bool {
    let Term::Application { callee, arguments } = super::ungroup(term) else {
        return false;
    };
    super::single_segment_path_name(super::ungroup(callee)) == Some("Type")
        && matches!(arguments.as_slice(), [Term::IntegerLiteral(n)] if n == "0")
}
fn arity(term: &Term) -> usize {
    let mut term = super::ungroup(term);
    let mut count = 0;
    while let Term::Arrow(a) = term {
        count += 1;
        term = super::ungroup(&a.result);
    }
    count
}
impl TraitDeclarations {
    pub fn is_import(
        &self,
        package: &ParsedPackage,
        file: &neco_rs_parser::ParsedSourceFile,
        declaration: &neco_rs_parser::UseDeclaration,
    ) -> bool {
        let mut scope = vec![package.manifest.name.clone()];
        scope.extend(super::symbol::module_path(package, file));
        self.imports.contains(&(
            scope,
            declaration.path.token_keyword_package.is_some(),
            declaration
                .path
                .segments
                .iter()
                .map(|s| s.lexeme.clone())
                .collect(),
        ))
    }
    pub fn collect(packages: &[ParsedPackage], types: &TypeDeclarations) -> Result<Self> {
        if !packages
            .iter()
            .flat_map(|p| &p.source_files)
            .flat_map(|f| &f.syntax.items)
            .any(|i| {
                matches!(i, Item::Trait(_) | Item::Implementation(_))
                    || matches!(i, Item::Function(f) if !f.requirements.is_empty())
            })
        {
            return Ok(Self::default());
        }
        let ns = Namespace::new(packages);
        let mut result = Self::default();
        let mut trait_names = HashSet::new();
        for items in ns.items.values() {
            for item in items {
                if let Item::Trait(d) = item {
                    trait_names.insert(d.name.name.clone());
                }
            }
        }
        for (scope, items) in &ns.items {
            for item in items {
                let Item::Trait(d) = item else { continue };
                let name = &d.name.name;
                if !d.name.suffixes.is_empty() {
                    return Err(error("trait name suffixes are unsupported"));
                }
                if items
                    .iter()
                    .filter(|i| declaration(i).is_some_and(|(n, _)| n == name))
                    .count()
                    != 1
                {
                    return Err(error(format!("duplicate declaration `{name}`")));
                }
                let Term::Arrow(kind) = super::ungroup(&d.ty) else {
                    return Err(error("kind must be `(t : Type[0]) -> Type[0]`"));
                };
                let ArrowParameter::Binder(binder) = &kind.parameter else {
                    return Err(error("trait requires one named Type[0] parameter"));
                };
                if !type_zero(&binder.ty) || !type_zero(&kind.result) {
                    return Err(error(
                        "trait requires exactly one Type[0] parameter and Type[0] result",
                    ));
                }
                let mut methods = BTreeMap::new();
                for method in &d.methods {
                    let method_name = &method.token_ident.lexeme;
                    let signature = signature(
                        &ns,
                        scope,
                        &method.ty,
                        &BTreeMap::from([(binder.name.clone(), true)]),
                        types,
                    )?;
                    if methods.insert(method_name.clone(), signature).is_some() {
                        return Err(error(format!(
                            "duplicate method `{method_name}` in `{name}`"
                        )));
                    }
                }
                result.contracts.push(TraitContract {
                    identity: DeclarationIdentity {
                        package: scope[0].clone(),
                        module: ns.physical_scopes[scope][1..].to_vec(),
                        name: name.clone(),
                    },
                    parameter: binder.name.clone(),
                    methods,
                });
            }
            for item in items {
                if let Item::Function(f) = item {
                    let uses = ContractUses {
                        namespace: &ns,
                        scope,
                    };
                    uses.term(&f.ty, &HashSet::new())?;
                    let mut bound = HashSet::new();
                    let mut ty = super::ungroup(&f.ty);
                    while let Term::Arrow(a) = ty {
                        if let ArrowParameter::Binder(b) = &a.parameter {
                            bound.insert(b.name.clone());
                        }
                        ty = super::ungroup(&a.result);
                    }
                    uses.block(&f.body, &bound)?;
                }
            }
            // Validate trait imports even if neither the contract nor its methods are used.
            let mut imported_names = HashSet::new();
            for item in items {
                if let Item::Use(d) = item
                    && d.path
                        .segments
                        .last()
                        .is_some_and(|s| trait_names.contains(&s.lexeme))
                {
                    let (resolved, declaring_scope) = ns.resolve(scope, &d.path)?;
                    if matches!(resolved, Item::Trait(_)) {
                        let local_name = d.local_name();
                        let self_reference = d.is_self_export();
                        if !self_reference
                            && declaring_scope != *scope
                            && (items.iter().any(|item| {
                                declaration(item).is_some_and(|(name, _)| name == local_name)
                            }) || !imported_names.insert(local_name.to_string()))
                        {
                            return Err(error(format!(
                                "duplicate contract binding `{local_name}`"
                            )));
                        }
                        result.imports.insert((
                            ns.physical_scopes[scope].clone(),
                            d.path.token_keyword_package.is_some(),
                            d.path.segments.iter().map(|s| s.lexeme.clone()).collect(),
                        ));
                    }
                }
            }
        }
        result.implementations = Implementations::build(&ns, &result.contracts, types)?;
        Ok(result)
    }
}
fn signature(
    ns: &Namespace<'_>,
    scope: &Scope,
    term: &Term,
    bindings: &BTreeMap<String, bool>,
    types: &TypeDeclarations,
) -> Result<ContractType> {
    match super::ungroup(term) {
        Term::Arrow(a) => {
            let domain = match &a.parameter {
                ArrowParameter::Binder(b) => &b.ty,
                ArrowParameter::Domain(t) => t,
            };
            let parameter = signature(ns, scope, domain, bindings, types)?;
            let mut inner = bindings.clone();
            let name = if let ArrowParameter::Binder(b) = &a.parameter {
                if inner.contains_key(&b.name) {
                    return Err(error(format!("duplicate signature parameter `{}`", b.name)));
                }
                inner.insert(b.name.clone(), type_zero(&b.ty));
                Some(b.name.clone())
            } else {
                None
            };
            Ok(ContractType::Function {
                name,
                parameter: Box::new(parameter),
                result: Box::new(signature(ns, scope, &a.result, &inner, types)?),
            })
        }
        Term::Tuple(ts) => Ok(ContractType::Tuple(
            ts.iter()
                .map(|t| signature(ns, scope, t, bindings, types))
                .collect::<Result<_>>()?,
        )),
        _ => Ok(ContractType::Value(
            types.resolve_checked(
                &source_type(ns, scope, term, bindings)?,
                &bindings
                    .iter()
                    .filter_map(|(n, is_type)| is_type.then_some(n.clone()))
                    .collect(),
            )?,
        )),
    }
}
fn source_type(
    ns: &Namespace<'_>,
    scope: &Scope,
    term: &Term,
    bindings: &BTreeMap<String, bool>,
) -> Result<SourceType> {
    let term = super::ungroup(term);
    if matches!(term, Term::Unit) {
        return Ok(SourceType::Unit);
    }
    if let Term::Tuple(ts) = term {
        return Ok(SourceType::Tuple(
            ts.iter()
                .map(|t| source_type(ns, scope, t, bindings))
                .collect::<Result<_>>()?,
        ));
    }
    let (path, args) = match term {
        Term::Path(p) => (p, vec![]),
        Term::Application { callee, arguments } => {
            let Term::Path(p) = super::ungroup(callee) else {
                return Err(error("invalid type constructor"));
            };
            (p, super::normalize_numeric_literal_arguments(arguments))
        }
        _ => return Err(error("method signature must contain types")),
    };
    if path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && let Some(is_type) = bindings.get(&path.segments[0].lexeme)
    {
        if !is_type {
            return Err(error("method value parameter is not a type"));
        }
        if !args.is_empty() {
            return Err(error("Type[0] parameter is not a type constructor"));
        }
        return Ok(SourceType::Named(path.segments[0].lexeme.clone(), vec![]));
    }
    if path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && path.segments[0].lexeme == "Type"
    {
        if !type_zero(term) {
            return Err(error("only Type[0] is supported"));
        }
        return Ok(SourceType::Type);
    }
    let (item, declaring_scope) = ns.resolve(scope, path)?;
    let (name, count) = match item {
        Item::Struct(d) => (d.name.name.as_str(), arity(&d.ty)),
        Item::Type(d) => (d.name.name.as_str(), arity(&d.ty)),
        Item::BindBuiltin(d) => {
            let name = d.builtin_name.as_str();
            let expected = match name {
                "Rc" | "LeakBox" | "ArrayVL" | "OwnedSlots" | "ArrayVLPTX" | "DeviceView"
                | "SharedView" => 1,
                "Array" => 2,
                "i32" | "i64" | "u32" | "u64" | "u8" | "bool" | "f32" | "StaticBytes"
                | "StandardDescriptor" | "FileDescriptor" | "never" => 0,
                _ => return Err(error(format!("`{}` is not a type", d.alias))),
            };
            if args.len() != expected {
                return Err(error(format!("type `{name}` arity mismatch")));
            }
            if name == "Array" || name == "ArrayVL" {
                let element = source_type(ns, scope, &args[0], bindings)?;
                let length = if name == "Array" {
                    match super::numeric_literals::literal(&args[1], "i32")? {
                        crate::core_ir::Constant::I32(n) if n >= 0 => Some(n),
                        _ => return Err(error("array length must be a nonnegative i32 constant")),
                    }
                } else {
                    None
                };
                return Ok(SourceType::Array(Box::new(element), length));
            }
            if name == "never" {
                return Ok(SourceType::Never);
            }
            if expected == 0 {
                return Ok(SourceType::Scalar(name.into()));
            }
            return Ok(SourceType::Named(
                name.into(),
                args.iter()
                    .map(|t| source_type(ns, scope, t, bindings))
                    .collect::<Result<_>>()?,
            ));
        }
        Item::Trait(_) => return Err(error("a trait contract is not a type or runtime value")),
        _ => return Err(error("method signature name does not refer to a type")),
    };
    if args.len() != count {
        return Err(error(format!("type `{name}` arity mismatch")));
    }
    let mut qualified = ns.physical_scopes[&declaring_scope].clone();
    qualified.push(name.into());
    Ok(SourceType::Named(
        qualified.join("::"),
        args.iter()
            .map(|t| source_type(ns, scope, t, bindings))
            .collect::<Result<_>>()?,
    ))
}

// Resolve contract paths before the existing value/type checker can interpret
// an identically named function from another module. Lexical binders still shadow.
struct ContractUses<'a, 'b> {
    namespace: &'a Namespace<'b>,
    scope: &'a Scope,
}
impl ContractUses<'_, '_> {
    fn path(&self, path: &PathExpression, bound: &HashSet<String>) -> Result<()> {
        if path.token_keyword_package.is_none()
            && path
                .segments
                .first()
                .is_some_and(|s| bound.contains(&s.lexeme))
        {
            return Ok(());
        }
        for length in 1..=path.segments.len() {
            let mut prefix = path.clone();
            prefix.segments.truncate(length);
            if let Ok((Item::Trait(d), _)) = self.namespace.resolve(self.scope, &prefix) {
                if length + 1 == path.segments.len()
                    && d.methods
                        .iter()
                        .any(|m| m.token_ident.lexeme == path.segments[length].lexeme)
                {
                    return Ok(());
                }
                return Err(error(if length == path.segments.len() {
                    "a trait contract is not a type or runtime value"
                } else {
                    "unknown trait method"
                }));
            }
        }
        Ok(())
    }
    fn term(&self, term: &Term, bound: &HashSet<String>) -> Result<()> {
        match term {
            Term::Path(p) => self.path(p, bound)?,
            Term::Tuple(ts) => {
                for t in ts {
                    self.term(t, bound)?;
                }
            }
            Term::Group(t) | Term::TypedBinder(neco_rs_parser::TypedBinder { ty: t, .. }) => {
                self.term(t, bound)?
            }
            Term::Application { callee, arguments } => {
                self.term(callee, bound)?;
                for t in arguments {
                    self.term(t, bound)?;
                }
            }
            Term::FieldAccess { receiver, .. } | Term::MethodCall { receiver, .. } => {
                self.term(receiver, bound)?
            }
            Term::StructLiteral { path, fields } => {
                self.path(path, bound)?;
                for f in fields {
                    self.term(&f.value, bound)?;
                }
            }
            Term::Arrow(a) => {
                let mut inner = bound.clone();
                match &a.parameter {
                    ArrowParameter::Binder(b) => {
                        self.term(&b.ty, bound)?;
                        inner.insert(b.name.clone());
                    }
                    ArrowParameter::Domain(t) => self.term(t, bound)?,
                }
                self.term(&a.result, &inner)?;
            }
            Term::Forall(f) => {
                self.term(&f.binder.ty, bound)?;
                let mut inner = bound.clone();
                inner.insert(f.binder.name.clone());
                self.term(&f.body, &inner)?;
            }
            Term::Block(b) => self.block(b, bound)?,
            Term::If(b) => self.branch(b, bound)?,
            Term::Loop(l) => self.loop_body(l, bound)?,
            Term::Match(m) => {
                self.term(&m.scrutinee, bound)?;
                for arm in &m.arms {
                    let mut inner = bound.clone();
                    self.pattern(&arm.pattern, &mut inner)?;
                    if let Some(guard) = &arm.guard {
                        self.term(guard, &inner)?;
                    }
                    self.term(&arm.result, &inner)?;
                }
            }
            Term::Unit
            | Term::StringLiteral(_)
            | Term::CharLiteral(_)
            | Term::IntegerLiteral(_) => {}
        }
        Ok(())
    }
    fn pattern(
        &self,
        pattern: &neco_rs_parser::Pattern,
        bound: &mut HashSet<String>,
    ) -> Result<()> {
        match pattern {
            neco_rs_parser::Pattern::Bind(n) => {
                bound.insert(n.clone());
            }
            neco_rs_parser::Pattern::Constructor { path, subpatterns } => {
                self.path(path, bound)?;
                for p in subpatterns {
                    self.pattern(p, bound)?;
                }
            }
            neco_rs_parser::Pattern::Tuple(ps) => {
                for p in ps {
                    self.pattern(p, bound)?;
                }
            }
            neco_rs_parser::Pattern::Struct { path, fields } => {
                self.path(path, bound)?;
                for (_, p) in fields {
                    self.pattern(p, bound)?;
                }
            }
            neco_rs_parser::Pattern::Wildcard => {}
        }
        Ok(())
    }
    fn binding(pattern: &neco_rs_parser::BindingPattern, bound: &mut HashSet<String>) {
        use neco_rs_parser::BindingPattern as B;
        match pattern {
            B::Name(n) => {
                bound.insert(n.clone());
            }
            B::Tuple(ps) => {
                for p in ps {
                    Self::binding(p, bound);
                }
            }
            B::Struct { fields, .. } => {
                for (_, p) in fields {
                    Self::binding(p, bound);
                }
            }
            B::Wildcard => {}
        }
    }
    fn branch(&self, b: &neco_rs_parser::IfStatement, bound: &HashSet<String>) -> Result<()> {
        self.term(&b.condition, bound)?;
        self.block(&b.then_block, bound)?;
        match &b.else_branch {
            Some(neco_rs_parser::ElseBranch::Block(b)) => self.block(b, bound)?,
            Some(neco_rs_parser::ElseBranch::If(b)) => self.branch(b, bound)?,
            None => {}
        }
        Ok(())
    }
    fn loop_body(&self, l: &neco_rs_parser::LoopStatement, bound: &HashSet<String>) -> Result<()> {
        let mut inner = bound.clone();
        for p in &l.parameters {
            self.term(&p.binder.ty, bound)?;
            self.term(&p.initial, bound)?;
            inner.insert(p.binder.name.clone());
        }
        self.block(&l.body, &inner)
    }
    fn block(&self, block: &neco_rs_parser::Block, bound: &HashSet<String>) -> Result<()> {
        use neco_rs_parser::Statement as S;
        let mut inner = bound.clone();
        for statement in &block.statements {
            match statement {
                S::Let(l) => {
                    if !l.inferred {
                        self.term(&l.ty, &inner)?;
                    }
                    self.term(&l.value, &inner)?;
                    Self::binding(&l.binder, &mut inner);
                }
                S::Return(t) | S::Expression(t) | S::Break(Some(t)) => self.term(t, &inner)?,
                S::Continue(ts) => {
                    for t in ts {
                        self.term(t, &inner)?;
                    }
                }
                S::If(b) => self.branch(b, &inner)?,
                S::Loop(l) => self.loop_body(l, &inner)?,
                S::Break(None) | S::Item(_) => {}
            }
        }
        if let Some(t) = &block.tail {
            self.term(t, &inner)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use neco_rs_parser::{NativeLinkMode, PackageManifest, ParsedSourceFile, SourceFileRole};
    use std::path::PathBuf;
    pub(super) fn package(files: &[(&str, &str)]) -> ParsedPackage {
        let root = PathBuf::from("/tmp/trait-contract-package");
        ParsedPackage {
            manifest_path: root.join("neco-package.json"),
            root_dir: root.clone(),
            manifest: PackageManifest {
                name: "contracts".into(),
                dependencies: vec![],
                felis_lib_entrypoint: Some("src/lib.fe".into()),
                felis_bin_entrypoints: vec![],
                felis_test_entrypoints: vec![],
                native_link_mode: NativeLinkMode::KernelStart,
                native_libraries: vec![],
                native_library_sonames: Default::default(),
            },
            source_files: files
                .iter()
                .map(|(path, source)| {
                    let (tokens, syntax) = neco_rs_parser::parse_source(source).unwrap();
                    ParsedSourceFile {
                        source: None,
                        path: root.join(path),
                        role: if *path == "src/lib.fe" {
                            SourceFileRole::LibraryEntrypoint
                        } else {
                            SourceFileRole::Module
                        },
                        tokens,
                        syntax: syntax.unwrap(),
                    }
                })
                .collect(),
        }
    }
    fn collect(files: &[(&str, &str)]) -> Result<TraitDeclarations> {
        let packages = [package(files)];
        let symbols = super::super::symbol::SymbolTable::build(&packages);
        let types = TypeDeclarations::collect(&symbols)?;
        TraitDeclarations::collect(&packages, &types)
    }
    #[test]
    fn traits_resolve_declaration_site_types_and_reexports() {
        let registry = collect(&[
            ("src/lib.fe", "#pub #mod contracts; #pub #mod facade; #use #package::facade::Duplicate; #fn duplicate : () { () }"),
            ("src/contracts.fe", "#bind_builtin \"i32\" #as Word; #struct Box : (t : Type[0]) -> Type[0] { value : t, } #pub #trait Duplicate : (t : Type[0]) -> Type[0] { duplicate : (x : Box t) -> (t, Word), } #pub #struct PublicBox : (t : Type[0]) -> Type[0] { value : t, } #trait Private : (t : Type[0]) -> Type[0] { generic : (u : Type[0]) -> u -> (t, u), }"),
            ("src/facade.fe", "#use #package::contracts::Duplicate; #pub #use Duplicate; #use #package::contracts; #trait ModuleLookup : (t : Type[0]) -> Type[0] { method : contracts::PublicBox t -> t, }"),
        ]).unwrap();
        assert_eq!(registry.contracts.len(), 3);
        let contract = &registry.contracts[0];
        assert_eq!(
            contract.identity.qualified(),
            "contracts::contracts::Duplicate"
        );
        assert_eq!(contract.parameter, "t");
        let ContractType::Function {
            parameter, result, ..
        } = &contract.methods["duplicate"]
        else {
            panic!()
        };
        assert!(
            matches!(parameter.as_ref(), ContractType::Value(ResolvedSourceType::Nominal(_, args)) if matches!(args.as_slice(), [ResolvedSourceType::Parameter(n, xs)] if n == "t" && xs.is_empty()))
        );
        assert!(
            matches!(result.as_ref(), ContractType::Tuple(xs) if xs.len() == 2 && matches!(xs[1], ContractType::Value(ResolvedSourceType::Scalar(ref n)) if n == "i32"))
        );
    }
    #[test]
    fn unused_traits_reject_invalid_contracts() {
        for (declaration, diagnostic) in [
            ("#trait T : Type[0] {}", "kind must"),
            ("#trait T : Type[0] -> Type[0] {}", "named"),
            ("#trait T : (t : Type[1]) -> Type[0] {}", "exactly one"),
            (
                "#trait T : (t : Type[0]) -> (u : Type[0]) -> Type[0] {}",
                "exactly one",
            ),
            ("#trait T[u] : (t : Type[0]) -> Type[0] {}", "suffixes"),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : t -> t, m : t, }",
                "duplicate method",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] {} #trait T : (t : Type[0]) -> Type[0] {}",
                "duplicate declaration",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] {} #fn T : () { () }",
                "duplicate declaration",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : Missing -> t, }",
                "unknown name",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : 37, }",
                "contain types",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : t t, }",
                "not a type constructor",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : T t, }",
                "not a type",
            ),
            (
                "#struct Box : (t : Type[0]) -> Type[0] { value : t, } #trait T : (t : Type[0]) -> Type[0] { m : Box, }",
                "arity mismatch",
            ),
            (
                "#struct X : Type[0] {} #trait T : (t : Type[0]) -> Type[0] { m : (X : t) -> X, }",
                "value parameter is not a type",
            ),
            (
                "#trait T : (t : Type[0]) -> Type[0] { m : (t : t) -> t, }",
                "duplicate signature parameter",
            ),
            (
                "#fn value : () { () } #trait T : (t : Type[0]) -> Type[0] { m : value, }",
                "does not refer to a type",
            ),
        ] {
            let error = collect(&[("src/lib.fe", declaration)])
                .unwrap_err()
                .to_string();
            assert!(error.contains(diagnostic), "{declaration}: {error}");
        }
    }
    #[test]
    fn contracts_are_not_values_types_or_methods_even_with_same_named_foreign_functions() {
        for (source, diagnostic) in [
            ("#fn bad : () { Contract }", "not a type or runtime value"),
            ("#fn bad : Contract { () }", "not a type or runtime value"),
            (
                "#fn bad : () { Contract::unknown () }",
                "unknown trait method",
            ),
            (
                "#fn bad : () { #if true { () } #else { Contract } }",
                "not a type or runtime value",
            ),
        ] {
            let root = format!(
                "#pub #mod foreign; #trait Contract : (t : Type[0]) -> Type[0] {{ method : t -> t, }} {source}"
            );
            let error = collect(&[
                ("src/lib.fe", &root),
                ("src/foreign.fe", "#fn Contract : () { () }"),
            ])
            .unwrap_err()
            .to_string();
            assert!(error.contains(diagnostic), "{error}");
        }
        collect(&[("src/lib.fe", "#trait Contract : (t : Type[0]) -> Type[0] {} #fn good : (Contract : ()) -> () { #let Contract = Contract; Contract }")]).unwrap();
        let package = package(&[
            (
                "src/lib.fe",
                "#pub #mod foreign; #trait Contract : (t : Type[0]) -> Type[0] {} #use Contract;",
            ),
            ("src/foreign.fe", "#fn Contract : () { () }"),
        ]);
        let packages = [package.clone()];
        let symbols = super::super::symbol::SymbolTable::build(&packages);
        let mut declarations =
            super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
        declarations
            .prepare_package_initialization(&package, &symbols)
            .unwrap();
        assert!(
            declarations.imported_values.is_empty(),
            "contract import initialized a same-named function"
        );
    }
    #[test]
    fn contracts_keep_package_identity_and_check_external_exports() {
        let mut dependency = package(&[(
            "src/lib.fe",
            "#pub #trait Shared : (t : Type[0]) -> Type[0] { method : t -> t, }",
        )]);
        dependency.manifest.name = "dependency".into();
        let consumer = package(&[(
            "src/lib.fe",
            "#use dependency::Shared; #trait Local : (t : Type[0]) -> Type[0] { method : t -> t, }",
        )]);
        let packages = [dependency.clone(), consumer];
        let symbols = super::super::symbol::SymbolTable::build(&packages);
        let types = TypeDeclarations::collect(&symbols).unwrap();
        let contracts = TraitDeclarations::collect(&packages, &types).unwrap();
        assert_eq!(contracts.contracts.len(), 2);
        assert!(
            contracts
                .contracts
                .iter()
                .any(|c| c.identity.qualified() == "dependency::Shared")
        );
        let (_, syntax) =
            neco_rs_parser::parse_source("#trait Shared : (t : Type[0]) -> Type[0] {}").unwrap();
        dependency.source_files[0].syntax = syntax.unwrap();
        let packages = [dependency, packages[1].clone()];
        let error = TraitDeclarations::collect(&packages, &types)
            .unwrap_err()
            .to_string();
        assert!(error.contains("private declaration"), "{error}");
    }
    #[test]
    fn contracts_follow_modules_from_custom_entrypoint_paths() {
        let mut package = package(&[
            (
                "src/app.fe",
                "#pub #mod inner; #use #package::inner::Contract;",
            ),
            (
                "src/app/inner.fe",
                "#struct Box : (t : Type[0]) -> Type[0] { value : t, } #pub #trait Contract : (t : Type[0]) -> Type[0] { method : Box t -> t, }",
            ),
        ]);
        package.source_files[0].role = SourceFileRole::BinaryEntrypoint;
        let packages = [package];
        let symbols = super::super::symbol::SymbolTable::build(&packages);
        let types = TypeDeclarations::collect(&symbols).unwrap();
        let contracts = TraitDeclarations::collect(&packages, &types).unwrap();
        assert_eq!(
            contracts.contracts[0].identity.qualified(),
            "contracts::app::inner::Contract"
        );
    }
    #[test]
    fn traits_do_not_bypass_module_visibility() {
        for (root, a, b, diagnostic) in [
            (
                "#pub #mod a; #pub #mod b; #trait Known : (t : Type[0]) -> Type[0] {} #use #package::a::Known;",
                "#pub #use #package::b::Known;",
                "#pub #use #package::a::Known;",
                "cyclic import",
            ),
            (
                "#pub #mod a; #pub #mod b; #use #package::a::Shared; #use #package::b::Shared;",
                "#pub #trait Shared : (t : Type[0]) -> Type[0] {}",
                "#pub #trait Shared : (t : Type[0]) -> Type[0] {}",
                "duplicate contract binding",
            ),
        ] {
            let error = collect(&[("src/lib.fe", root), ("src/a.fe", a), ("src/b.fe", b)])
                .unwrap_err()
                .to_string();
            assert!(error.contains(diagnostic), "{error}");
        }
        for (root, module, diagnostic) in [
            (
                "#pub #mod inner; #use #package::inner::Secret;",
                "#trait Secret : (t : Type[0]) -> Type[0] {}",
                "private declaration",
            ),
            (
                "#mod inner; #pub #mod client;",
                "#pub #trait Secret : (t : Type[0]) -> Type[0] {}",
                "private module",
            ),
            (
                "#pub #mod inner; #trait Local : (t : Type[0]) -> Type[0] { m : #package::inner::Hidden, }",
                "#struct Hidden : Type[0] {}",
                "private declaration",
            ),
            (
                "#pub #mod inner; #trait Local : (t : Type[0]) -> Type[0] { m : Hidden, }",
                "#pub #struct Hidden : Type[0] {}",
                "unknown name",
            ),
        ] {
            let mut files = vec![("src/lib.fe", root), ("src/inner.fe", module)];
            if root.contains("client") {
                files.push(("src/client.fe", "#use #package::inner::Secret;"));
            }
            let error = collect(&files).unwrap_err().to_string();
            assert!(error.contains(diagnostic), "{error}");
        }
    }
}

#[cfg(test)]
mod implementation_tests {
    use super::*;
    fn validate(source: &str) -> Result<()> {
        let root = std::path::PathBuf::from("/tmp/trait-implementation-check");
        let (_, syntax) = neco_rs_parser::parse_source(source).unwrap();
        let package = ParsedPackage {
            root_dir: root.clone(),
            manifest_path: root.join("neco-package.json"),
            manifest: neco_rs_parser::PackageManifest {
                name: "test".into(),
                dependencies: vec![],
                felis_lib_entrypoint: Some("src/lib.fe".into()),
                felis_bin_entrypoints: vec![],
                felis_test_entrypoints: vec![],
                native_link_mode: neco_rs_parser::NativeLinkMode::KernelStart,
                native_libraries: vec![],
                native_library_sonames: Default::default(),
            },
            source_files: vec![neco_rs_parser::ParsedSourceFile {
                source: None,
                path: root.join("src/lib.fe"),
                role: neco_rs_parser::SourceFileRole::LibraryEntrypoint,
                tokens: vec![],
                syntax: syntax.unwrap(),
            }],
        };
        let packages = [package];
        let symbols = super::super::symbol::SymbolTable::build(&packages);
        let declarations =
            super::super::source_context::SourceDeclarations::collect(&packages, &symbols)?;
        declarations.validate()?;
        Ok(())
    }
    #[test]
    fn unused_implementations_and_calls_are_checked() {
        let prefix = "#bind_builtin \"i32\" #as i32; #bind_builtin \"u8\" #as u8; #trait Step : (t : Type[0]) -> Type[0] { step : t -> t, } ";
        for (source, diagnostic) in [
            ("#impl Step i32 {}", "missing implementation"),
            (
                "#impl Step i32 {#fn other : (x:i32)->i32 {x}}",
                "extra implementation",
            ),
            (
                "#impl Step i32 {#fn step : (x:u8)->u8 {x}}",
                "signature mismatch",
            ),
            (
                "#impl Step i32 {#fn step : (x:i32)->i32 {x} #fn step : (x:i32)->i32 {x}}",
                "duplicate implementation method",
            ),
            (
                "#impl Step i32 {#fn step : (x:i32)->i32 {x}} #impl Step i32 {#fn step : (x:i32)->i32 {x}}",
                "duplicate trait implementation",
            ),
            (
                "#impl Step Type[0] {#fn step : (x:Type[0])->Type[0] {x}}",
                "concrete value type",
            ),
            ("#impl Step i32 {#fn step : (x:i32)->i32 {()}}", "expected"),
            (
                "#fn unused : (t:Type[0])->(x:t)->t {Step::step t x}",
                "unconstrained",
            ),
            (
                "#fn unused : (x:i32)->i32 {Step::step i32 x}",
                "unsatisfied",
            ),
            (
                "#fn required : (t:Type[0])->(x:t)->t #requires Step t {x} #fn unused : (x:u8)->u8 {required u8 x}",
                "unsatisfied",
            ),
            (
                "#fn required : (t:Type[0])->(x:t)->t #requires Step t {x} #fn unused : (t:Type[0])->(x:t)->t {required t x}",
                "unconstrained",
            ),
            (
                "#impl Step i32 {#fn step : (x:i32)->i32 #with IO {x}}",
                "effect mismatch",
            ),
        ] {
            let e = validate(&format!("{prefix}{source}"))
                .unwrap_err()
                .to_string();
            assert!(e.contains(diagnostic), "{source}: {e}");
        }
    }
    #[test]
    fn generic_method_binders_and_constraint_propagation() {
        validate("#bind_builtin \"i32\" #as i32; #trait Swap : (t:Type[0])->Type[0] { swap : (u:Type[0])->(x:t)->(y:u)->(u,t), } #impl Swap i32 { #fn swap : (v:Type[0])->(x:i32)->(y:v)->(v,i32) {(y,x)} } #fn constrained : (t:Type[0])->(x:t)->t #requires Swap t {x} #fn caller : (t:Type[0])->(x:t)->t #requires Swap t {constrained t x}").unwrap();
    }
    #[test]
    fn constrained_generic_implementations_check_decreasing_premises_and_bodies() {
        let prefix = r#"#bind_builtin "i32" #as i32; #bind_builtin "u8" #as u8;
            #trait Step : (v:Type[0])->Type[0] { step : v -> v, }
            #type Box : (a:Type[0])->Type[0] { box : (a:Type[0]) -> a -> Box a, }
            #impl Step i32 { #fn step:(x:i32)->i32{x} }
        "#;
        let generic = "#impl (t:Type[0]) : Step (Box t) #requires Step t { #fn step:(x:Box t)->Box t { #match x {Box::box _ v => Box::box t (Step::step t v),} } }";
        validate(&format!("{prefix}{generic} #fn nested:(x:Box (Box i32))->Box (Box i32) {{Step::step (Box (Box i32)) x}} ")).unwrap();
        validate(&format!("{prefix} #trait Tag:(v:Type[0])->Type[0] {{ tag:()->i32, }} #impl (a:Type[0]) : Tag (Box a) {{#fn tag:(u:())->i32{{1i32}}}} #trait Local:(v:Type[0])->Type[0] {{ local:(a:Type[0])->()->i32, }} #impl (t:Type[0]) : Local (Box t) {{#fn local:(b:Type[0])->(u:())->i32{{Tag::tag (Box b) ()}}}} ")).unwrap();
        validate(&format!(r#"{prefix} #bind_builtin "OwnedSlots" #as OwnedSlots; #trait Move:(v:Type[0])->Type[0] {{move_value:(a:Type[0])->OwnedSlots a -> OwnedSlots a,}} #impl (t:Type[0]) : Move (Box t) {{#fn move_value:(b:Type[0])->(x:OwnedSlots b)->OwnedSlots b{{x}}}} "#)).unwrap();
        validate(&format!(r#"{prefix} #bind_builtin "ArrayVL" #as ArrayVL; #trait Tag:(v:Type[0])->Type[0] {{tag:()->i32,}} #impl (t:Type[0]) : Tag (ArrayVL t) {{#fn tag:(u:())->i32{{1i32}}}} #fn caller:(u:())->i32{{Tag::tag (ArrayVL i32) ()}} "#)).unwrap();
        for (source, diagnostic) in [
            (format!("{generic} #impl Step (Box i32) {{#fn step:(x:Box i32)->Box i32{{x}}}}"), "duplicate trait implementation"),
            (format!("{generic} {generic}"), "duplicate trait implementation"),
            (format!("{generic} #trait Other:(v:Type[0])->Type[0] {{}} #impl (u:Type[0]) : Step (Box u) #requires Other u {{}}"), "duplicate trait implementation"),
            ("#trait Dup:(v:Type[0])->Type[0]{dup:v -> (v,v),} #impl (t:Type[0]) : Dup (Box t) {#fn dup:(x:Box t)->(Box t,Box t){(x,x)}}".into(), "moved"),
            ("#impl (t:Type[0]) : Step t {#fn step:(x:t)->t{x}}".into(), "constructor head"),
            ("#impl (t:Type[0]) : Step (Box t) #requires Step (Box t) {#fn step:(x:Box t)->Box t{x}}".into(), "proper structural part"),
            ("#impl (t:Type[0]) : Step (Box t) #requires Step (Box (Box t)) {#fn step:(x:Box t)->Box t{x}}".into(), "proper structural part"),
            ("#impl (t:Type[0]) (u:Type[0]) : Step (Box t) {}".into(), "unconstrained implementation binder"),
            ("#impl (t:Type[0]) : Step (Box t) #requires Step t #requires Step t {}".into(), "duplicate trait constraint"),
            ("#impl (t:Type[1]) : Step (Box t) {}".into(), "Type[0] binders"),
            (format!("{generic} #fn unused:(x:Box u8)->Box u8 {{Step::step (Box u8) x}}"), "unsatisfied"),
            ("#impl (t:Type[0]) : Step (Box t) {#fn step:(x:Box t)->Box t {#match x {Box::box _ v => Box::box t (Step::step t v),}}}".into(), "unconstrained"),
        ] {
            let e=validate(&format!("{prefix}{source}")).unwrap_err().to_string();
            assert!(e.contains(diagnostic), "{source}: {e}");
        }
    }
    #[test]
    fn generic_impl_signature_avoids_method_binder_capture() {
        validate(
            r#"#trait Swap : (v:Type[0])->Type[0] { swap:(u:Type[0])->v -> u -> (u,v), }
            #type Box:(a:Type[0])->Type[0]{box:(a:Type[0])->a -> Box a,}
            #impl (u:Type[0]) : Swap (Box u) {
                #fn swap:(w:Type[0])->(x:Box u)->(y:w)->(w,Box u){(y,x)}
            }
        "#,
        )
        .unwrap();
    }
    #[test]
    fn implementation_package_locality_and_cross_package_uniqueness() {
        fn check(dependency: &str, consumer: &str) -> Result<()> {
            let mut a = super::tests::package(&[("src/lib.fe", dependency)]);
            a.manifest.name = "dependency".into();
            let mut b = super::tests::package(&[("src/lib.fe", consumer)]);
            b.manifest.name = "consumer".into();
            let packages = [a, b];
            let symbols = super::super::symbol::SymbolTable::build(&packages);
            let declarations =
                super::super::source_context::SourceDeclarations::collect(&packages, &symbols)?;
            declarations.validate()?;
            Ok(())
        }
        let dependency = r#"#bind_builtin "i32" #as i32; #pub #use i32; #pub #trait Shared : (t:Type[0]) -> Type[0] { method : t -> t, } #pub #struct Foreign : Type[0] { value:i32, }"#;
        let local = r#"#use dependency::i32; #use dependency::Shared; #struct Local : Type[0] { value:i32, } #impl Shared Local { #fn method : (x:Local) -> Local {x} }"#;
        check(dependency, local).unwrap();
        for consumer in [
            r#"#use dependency::Shared; #use dependency::Foreign; #bind_builtin "ArrayVL" #as ArrayVL; #struct Local : Type[0] {} #impl (t:Type[0]) : Shared (ArrayVL t) {#fn method:(x:ArrayVL t)->ArrayVL t{x}}"#,
            r#"#use dependency::i32; #use dependency::Shared; #impl Shared i32 {#fn method:(x:i32) -> i32{x}}"#,
            "#use dependency::Shared; #use dependency::Foreign; #impl Shared Foreign {#fn method:(x:Foreign) -> Foreign{x}}",
        ] {
            assert!(
                check(dependency, consumer)
                    .unwrap_err()
                    .to_string()
                    .contains("orphan")
            );
        }
        let first = format!(
            "{dependency} #impl Shared consumer::Local {{#fn method:(x:consumer::Local) -> consumer::Local{{x}}}}"
        );
        let second = local.replace("#struct Local", "#pub #struct Local");
        assert!(
            check(&first, &second)
                .unwrap_err()
                .to_string()
                .contains("duplicate trait implementation")
        );
        let private = dependency.replace("#pub #trait", "#trait");
        assert!(
            check(&private, local)
                .unwrap_err()
                .to_string()
                .contains("private declaration")
        );
    }
}
