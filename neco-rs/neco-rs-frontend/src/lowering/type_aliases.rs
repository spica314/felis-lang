//! Closed aliases are expanded once, before declaration checking and CPU/PTX
//! admission. They never acquire a nominal identity, runtime slot or ABI name.
use super::{
    symbol::{DeclarationIdentity, SymbolTable},
    traits::{Namespace, declaration},
};
use crate::{Error, Result};
use neco_rs_parser::{Item, ParsedPackage, PathExpression, Term};
use std::collections::{BTreeMap, HashSet};
pub mod walk;
type Scope = Vec<String>;
type Key = (Scope, String);
fn error(message: impl std::fmt::Display) -> Error {
    Error::Unsupported(format!("type alias: {message}"))
}
fn key(item: &Item, scope: &Scope) -> Key {
    (scope.clone(), declaration(item).unwrap().0.into())
}
fn spelling(p: &PathExpression) -> String {
    p.segments
        .iter()
        .map(|s| s.lexeme.as_str())
        .collect::<Vec<_>>()
        .join("::")
}
fn display(t: &Term) -> String {
    match t {
        Term::Unit => "()".into(),
        Term::Path(p) => spelling(p),
        Term::Group(t) => format!("({})", display(t)),
        Term::Tuple(ts) => format!(
            "({})",
            ts.iter().map(display).collect::<Vec<_>>().join(", ")
        ),
        Term::IntegerLiteral(n) => n.value.clone(),
        Term::Application { callee, arguments } => format!(
            "({} {})",
            display(callee),
            arguments.iter().map(display).collect::<Vec<_>>().join(" ")
        ),
        // Invalid non-type syntax is shown honestly; it is never evaluated.
        other => format!("{other:?}"),
    }
}
fn canonical(path: &PathExpression, name: String) -> Term {
    let mut path = path.clone();
    path.token_keyword_package = None;
    let source = path.segments.last().unwrap().clone();
    path.segments = name
        .split("::")
        .map(|name| {
            let mut token = source.clone();
            token.lexeme = name.into();
            token
        })
        .collect();
    Term::Path(path)
}
// Expanded closed type syntax is attributed to the original alias use, not
// to token coordinates in the alias declaration's different source buffer.
fn at_use(mut term: Term, span: Option<neco_rs_parser::Span>) -> Term {
    fn visit(t: &mut Term, span: Option<neco_rs_parser::Span>) {
        match t {
            Term::Path(p) => {
                p.span = span;
                if let Some(span) = span {
                    for token in &mut p.segments {
                        token.span = span;
                    }
                }
            }
            Term::IntegerLiteral(l) | Term::StringLiteral(l) => l.span = span,
            Term::CharLiteral(l) => l.span = span,
            Term::Group(t) => visit(t, span),
            Term::Tuple(ts) => {
                for t in ts {
                    visit(t, span);
                }
            }
            Term::Application { callee, arguments } => {
                visit(callee, span);
                for t in arguments {
                    visit(t, span);
                }
            }
            _ => (), // closed aliases contain only the type syntax above or Unit
        }
    }
    visit(&mut term, span);
    term
}
struct Expander<'a> {
    namespace: Namespace<'a>,
    expanded: BTreeMap<Key, Term>,
    active: HashSet<Key>,
}
impl Expander<'_> {
    fn alias(&mut self, item: &Item, scope: &Scope) -> Result<Term> {
        let Item::TypeAlias(d) = item else {
            unreachable!()
        };
        let id = key(item, scope);
        if let Some(term) = self.expanded.get(&id) {
            return Ok(term.clone());
        }
        if !self.active.insert(id.clone()) {
            return Err(error(format!("cyclic alias `{}`", id.1)));
        }
        if self.namespace.items[scope].iter().any(
            |i| matches!(i, Item::Use(u) if !u.is_self_export() && u.local_name() == d.name.lexeme),
        ) {
            return Err(error(format!(
                "duplicate alias/import binding `{}` at {:?}",
                d.name.lexeme, d.name.span
            )));
        }
        // Resolve even unused declarations, including namespace collisions.
        let path = PathExpression {
            span: None,
            token_keyword_package: None,
            segments: vec![d.name.clone()],
        };
        self.namespace
            .resolve(scope, &path)
            .map_err(|e| error(format!("`{}` at {:?}: {e}", d.name.lexeme, d.name.span)))?;
        let exposed =
            d.token_keyword_pub.is_some() || self.namespace.public_target(item, scope).is_ok();
        let target = self.closed(&d.target, scope, exposed).map_err(|e| {
            error(format!(
                "`{}` at {:?} = {}: {e}",
                d.name.lexeme,
                d.name.span,
                display(&d.target)
            ))
        })?;
        self.active.remove(&id);
        self.expanded.insert(id, target.clone());
        Ok(target)
    }
    fn closed(&mut self, t: &Term, scope: &Scope, exposed: bool) -> Result<Term> {
        Ok(match t {
            Term::Unit => Term::Unit,
            Term::Group(t) => Term::Group(Box::new(self.closed(t, scope, exposed)?)),
            Term::Tuple(ts) => Term::Tuple(
                ts.iter()
                    .map(|t| self.closed(t, scope, exposed))
                    .collect::<Result<_>>()?,
            ),
            Term::Path(path) => {
                if path.token_keyword_package.is_none()
                    && path.segments.len() == 1
                    && path.segments[0].lexeme == "Type"
                {
                    return Ok(t.clone());
                }
                let (item, declaring) = self.namespace.resolve(scope, path)?;
                if exposed {
                    self.namespace.public_target(item, &declaring)?;
                }
                match item {
                    Item::TypeAlias(_) => at_use(self.alias(item, &declaring)?, path.span),
                    Item::Struct(_) | Item::Type(_) => {
                        let physical = &self.namespace.physical_scopes[&declaring];
                        canonical(
                            path,
                            DeclarationIdentity {
                                package: physical[0].clone(),
                                module: physical[1..].to_vec(),
                                name: declaration(item).unwrap().0.into(),
                            }
                            .qualified(),
                        )
                    }
                    Item::BindBuiltin(d)
                        if matches!(
                            d.builtin_name.as_str(),
                            "never"
                                | "i32"
                                | "i64"
                                | "u32"
                                | "u64"
                                | "u8"
                                | "f32"
                                | "bool"
                                | "StaticBytes"
                                | "StandardDescriptor"
                                | "FileDescriptor"
                                | "Array"
                                | "ArrayVL"
                                | "Rc"
                                | "LeakBox"
                                | "OwnedSlots"
                                | "ArrayVLPTX"
                                | "DeviceView"
                                | "SharedView"
                        ) =>
                    {
                        canonical(path, {
                            let physical = &self.namespace.physical_scopes[&declaring];
                            physical
                                .iter()
                                .map(String::as_str)
                                .chain(std::iter::once(d.alias.as_str()))
                                .collect::<Vec<_>>()
                                .join("::")
                        })
                    }
                    _ => return Err(error(format!("`{}` is not a closed type", spelling(path)))),
                }
            }
            Term::Application { callee, arguments } => {
                // Only type constructors, never arbitrary Type-result functions.
                let callee = self.closed(callee, scope, exposed)?;
                let normalized = super::normalize_numeric_literal_arguments(arguments);
                let arguments = normalized
                    .iter()
                    .map(|a| match a {
                        // Fixed Array lengths are checked by the existing type resolver.
                        Term::IntegerLiteral(_) => Ok(a.clone()),
                        _ if super::numeric_literals::literal(a, "i32").is_ok() => Ok(a.clone()),
                        _ => self.closed(a, scope, exposed),
                    })
                    .collect::<Result<_>>()?;
                Term::Application {
                    callee: Box::new(callee),
                    arguments,
                }
            }
            _ => {
                return Err(error(
                    "expected a closed type expression; generic, dependent and recursive aliases are unsupported",
                ));
            }
        })
    }
}

pub fn expand(mut packages: Vec<ParsedPackage>) -> Result<Vec<ParsedPackage>> {
    if !packages
        .iter()
        .flat_map(|p| &p.source_files)
        .flat_map(|f| &f.syntax.items)
        .any(|i| matches!(i, Item::TypeAlias(_)))
    {
        return Ok(packages);
    }
    let original = packages.clone();
    let mut expander = Expander {
        namespace: Namespace::new(&original),
        expanded: BTreeMap::new(),
        active: HashSet::new(),
    };
    let aliases: Vec<_> = expander
        .namespace
        .items
        .iter()
        .flat_map(|(scope, items)| {
            items
                .iter()
                .filter(|i| matches!(i, Item::TypeAlias(_)))
                .map(move |i| (*i, scope.clone()))
        })
        .collect();
    for (item, scope) in &aliases {
        expander.alias(item, scope)?;
    }
    // Include renamed facade bindings when recognizing imports whose alias
    // access must be checked even if unused. This is only a finite syntactic
    // candidate set; Namespace remains the authority for identity and access.
    let mut alias_spellings: HashSet<String> = aliases
        .iter()
        .map(|(i, _)| declaration(i).unwrap().0.into())
        .collect();
    loop {
        let mut changed = false;
        for item in original
            .iter()
            .flat_map(|p| &p.source_files)
            .flat_map(|f| &f.syntax.items)
        {
            if let Item::Use(d) = item
                && alias_spellings.contains(&d.path.segments.last().unwrap().lexeme)
            {
                changed |= alias_spellings.insert(d.local_name().into());
            }
        }
        if !changed {
            break;
        }
    }
    for package in &mut packages {
        for file in &mut package.source_files {
            let original_package = original
                .iter()
                .find(|p| p.manifest.name == package.manifest.name)
                .unwrap();
            let physical: Scope = std::iter::once(package.manifest.name.clone())
                .chain(super::symbol::module_path(original_package, file))
                .collect();
            let scope = expander
                .namespace
                .physical_scopes
                .iter()
                .find_map(|(s, p)| (*p == physical).then_some(s))
                .unwrap();
            let mut replace = |t: &mut Term, bound: &HashSet<String>| -> Result<()> {
                let Term::Path(path) = t else { return Ok(()) };
                if path.token_keyword_package.is_none()
                    && path.segments.len() == 1
                    && bound.contains(&path.segments[0].lexeme)
                {
                    return Ok(());
                }
                if let Ok((item @ Item::TypeAlias(_), declaring)) =
                    expander.namespace.resolve(scope, path)
                {
                    *t = at_use(expander.expanded[&key(item, &declaring)].clone(), path.span);
                } else if alias_spellings.contains(&path.segments.last().unwrap().lexeme) {
                    // Preserve an access/ambiguity error instead of letting a
                    // failed alias lookup fall through into global type names.
                    expander.namespace.resolve(scope, path).map_err(|e| {
                        error(format!(
                            "`{}` at {:?}: {e}",
                            spelling(path),
                            path.segments.last().unwrap().span
                        ))
                    })?;
                }
                Ok(())
            };
            for item in &mut file.syntax.items {
                walk::item(item, &HashSet::new(), &mut replace)?;
            }
            // Validate imports of aliases even if no type annotation uses them.
            for item in &file.syntax.items {
                if let Item::Use(d) = item {
                    let alias_name = d.path.segments.last().unwrap().lexeme.as_str();
                    if alias_spellings.contains(alias_name) {
                        let (target, declaring) =
                            expander.namespace.resolve(scope, &d.path).map_err(|e| {
                                error(format!(
                                    "import `{}` at {:?}: {e}",
                                    d.local_name(),
                                    d.path.segments.last().unwrap().span
                                ))
                            })?;
                        if matches!(target, Item::TypeAlias(_)) {
                            let mut local = d.path.clone();
                            local.token_keyword_package = None;
                            let mut token = local.segments.last().unwrap().clone();
                            token.lexeme = d.local_name().into();
                            local.segments = vec![token];
                            expander.namespace.resolve(scope, &local).map_err(|e| {
                                error(format!(
                                    "import `{}` at {:?}: {e}",
                                    d.local_name(),
                                    local.segments[0].span
                                ))
                            })?;
                            if d.token_keyword_pub.is_some() {
                                expander.namespace.public_target(target, &declaring)?;
                            }
                        }
                    }
                }
            }
        }
    }
    // Resolve every fully expanded target, even an unused one. This uses the
    // same nominal registry, arity/kind rules and primitive layouts as source.
    let symbols = SymbolTable::build(&packages);
    let types = super::source_types::TypeDeclarations::collect(&symbols)?;
    let builtin_aliases = super::declarations::collect_builtin_aliases(&symbols)?;
    for ((scope, name), target) in &expander.expanded {
        let (item, _) = aliases
            .iter()
            .find(|(i, s)| *s == *scope && declaration(i).unwrap().0 == name)
            .unwrap();
        let Item::TypeAlias(d) = item else {
            unreachable!()
        };
        let physical = &expander.namespace.physical_scopes[scope];
        let identity = DeclarationIdentity {
            package: physical[0].clone(),
            module: physical[1..].to_vec(),
            name: name.clone(),
        };
        // `closed` reattributes each nested alias to its actual use. Direct
        // arguments retain their own spans, never another file's coordinates.
        let located = target;
        let context = |e| match e {
            Error::Diagnostic(mut diagnostic) => {
                if let Some(label) = symbols
                    .diagnostic_sources
                    .contract(&identity, "closed alias declared here")
                {
                    diagnostic.related.push(label);
                }
                let expanded = super::source_types::parse_type(target, &builtin_aliases)
                    .ok()
                    .map(|ty| super::ownership::type_display::render(&ty));
                if let Some(expanded) = expanded {
                    diagnostic
                        .notes
                        .push(format!("closed alias `{name}` expands to {expanded}"));
                }
                Error::Diagnostic(diagnostic)
            }
            e => error(format!(
                "{}::{name} at {:?} expands to {}: {e}",
                scope.join("::"),
                d.name.span,
                display(target)
            )),
        };
        let ty = types
            .resolve_alias_target(located, &identity)
            .map_err(context)?;
        types
            .validate_closed_alias(&ty, located, &identity)
            .map_err(context)?;
    }
    for package in &mut packages {
        for file in &mut package.source_files {
            let original_package = original
                .iter()
                .find(|p| p.manifest.name == package.manifest.name)
                .unwrap();
            let physical: Scope = std::iter::once(package.manifest.name.clone())
                .chain(super::symbol::module_path(original_package, file))
                .collect();
            let scope = expander
                .namespace
                .physical_scopes
                .iter()
                .find_map(|(s, p)| (*p == physical).then_some(s))
                .unwrap();
            for item in &mut file.syntax.items {
                if let Item::TypeAlias(d) = item {
                    d.target = expander.expanded[&(scope.clone(), d.name.lexeme.clone())].clone();
                }
            }
        }
    }
    Ok(packages)
}

/// Retain both the user spelling/location and expanded type in a diagnostic.
/// The normal checker remains the authority for the actual failure.
pub fn diagnostic_notes(packages: &[ParsedPackage]) -> Vec<String> {
    packages
        .iter()
        .flat_map(|p| &p.source_files)
        .flat_map(|f| {
            f.syntax.items.iter().filter_map(move |i| match i {
                Item::TypeAlias(d) => Some(format!(
                    "{} at {}:{:?} expands to {}",
                    d.name.lexeme,
                    f.path.display(),
                    d.name.span,
                    display(&d.target)
                )),
                _ => None,
            })
        })
        .collect()
}
