//! Source access checks run before name normalization or alias expansion.
use super::traits::{Namespace, declaration};
use crate::{Error, Result};
use neco_rs_parser::{Item, ParsedPackage, PathExpression, Term};
use std::collections::{HashMap, HashSet};

fn error(message: impl std::fmt::Display) -> Error {
    Error::Unsupported(format!("visibility: {message}"))
}
// Constructor members are not namespace declarations. Check them without
// changing the existing declaration/alias validation and diagnostic priority.
fn check_constructor_path(
    ns: &Namespace<'_>,
    scope: &Vec<String>,
    path: &PathExpression,
    exposed: bool,
) -> Result<()> {
    let mut nominal = path.clone();
    if nominal.segments.len() > 1 {
        let member = nominal.segments.pop().expect("member suffix").lexeme;
        if let Ok((Item::Type(d), declaring)) = ns.resolve(scope, &nominal)
            && d.constructors
                .iter()
                .any(|c| c.name.name == member && c.token_keyword_pub.is_none())
            && (exposed || !scope.starts_with(&declaring))
        {
            return Err(error(format!(
                "private member `{}::{member}` in `{}`",
                d.name.name,
                scope.join("::")
            )));
        }
    }
    Ok(())
}
fn check_path(
    ns: &Namespace<'_>,
    private_sources: &HashMap<String, Vec<Vec<String>>>,
    scope: &Vec<String>,
    path: &PathExpression,
    bound: &HashSet<String>,
    exposed: bool,
) -> Result<()> {
    if path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && bound.contains(&path.segments[0].lexeme)
    {
        return Ok(());
    }
    // Constructor paths extend a type path by one member segment.
    let mut nominal = path.clone();
    let resolved = ns.resolve(scope, path).or_else(|original| {
        if nominal.segments.len() > 1 {
            nominal.segments.pop();
            match ns.resolve(scope, &nominal) {
                Ok(found @ (Item::Type(_), _)) => {
                    check_constructor_path(ns, scope, path, exposed)?;
                    return Ok(found);
                }
                Err(e) if e.to_string().contains("private ") => return Err(e),
                _ => (),
            }
        }
        Err(original)
    });
    match resolved {
        Ok((item, declaring)) => {
            if exposed {
                ns.public_target(item, &declaring).map_err(error)?;
            }
        }
        Err(e) => {
            let message = e.to_string();
            // Unknown local values, constructor suffixes and implicit primitive
            // types are checked by their ordinary source checker. Access failures
            // must never fall back to the global normalization map.
            if message.contains("private ") {
                return Err(e);
            }
            if path.token_keyword_package.is_none() && message.contains("unknown ") {
                let first = &path.segments[0].lexeme;
                if private_sources.get(first).is_some_and(|sources| {
                    sources
                        .iter()
                        .all(|declaring| !scope.starts_with(declaring))
                }) {
                    return Err(error(format!(
                        "private declaration `{first}` is not accessible in {}",
                        scope.join("::")
                    )));
                }
            }
        }
    }
    Ok(())
}
pub fn validate(packages: &[ParsedPackage]) -> Result<()> {
    let ns = Namespace::new(packages);
    // The legacy short-name view can see declarations without an explicit
    // import. Compute its public/private boundary once, rather than scanning
    // every loaded declaration for every primitive or local source name.
    let mut private_sources: HashMap<String, Vec<Vec<String>>> = HashMap::new();
    let mut public_names = HashSet::new();
    for (scope, items) in &ns.items {
        for item in items {
            if matches!(
                item,
                Item::Function(_) | Item::Struct(_) | Item::Type(_) | Item::BindBuiltin(_)
            ) && let Some((name, _)) = declaration(item)
            {
                if ns.public_target(item, scope).is_ok() {
                    public_names.insert(name.to_owned());
                } else {
                    private_sources
                        .entry(name.to_owned())
                        .or_default()
                        .push(scope.clone());
                }
            }
        }
    }
    private_sources.retain(|name, _| !public_names.contains(name));
    for (scope, items) in &ns.items {
        for original in items {
            if let Item::Use(d) = original
                && !d.is_self_export()
            {
                check_constructor_path(&ns, scope, &d.path, d.token_keyword_pub.is_some())?;
            }
            if let Item::Use(d) = original
                && d.alias.is_none()
                && !d.is_self_export()
            {
                match ns.resolve(scope, &d.path) {
                    Ok((item, declaring))
                        if d.token_keyword_pub.is_some() && !d.is_self_export() =>
                    {
                        ns.public_target(item, &declaring).map_err(error)?;
                    }
                    Err(e) if e.to_string().contains("private ") => return Err(e),
                    _ => (),
                }
            }
            let mut item = (*original).clone();
            super::type_aliases::walk::item(&mut item, &HashSet::new(), &mut |t, bound| {
                if let Term::Path(p) = t {
                    check_path(&ns, &private_sources, scope, p, bound, false)?;
                }
                Ok(())
            })?;
            let exposed = declaration(original).is_some_and(|(_, public)| public)
                || ns.public_target(original, scope).is_ok();
            if !exposed {
                continue;
            }
            let mut signature = (*original).clone();
            match &mut signature {
                Item::Function(f) => {
                    f.body.statements.clear();
                    f.body.tail = None;
                }
                Item::Struct(d) => d.fields.retain(|f| f.token_keyword_pub.is_some()),
                Item::Type(d) => d.constructors.retain(|c| c.token_keyword_pub.is_some()),
                // Closed aliases already validate their entire expanded target.
                Item::TypeAlias(_) | Item::Use(_) | Item::Mod(_) | Item::BindBuiltin(_) => continue,
                _ => (),
            }
            super::type_aliases::walk::item(&mut signature, &HashSet::new(), &mut |t, bound| {
                if let Term::Path(p) = t {
                    check_path(&ns, &private_sources, scope, p, bound, true)?;
                }
                Ok(())
            })?;
        }
    }
    Ok(())
}

#[derive(Default)]
pub(super) struct Members {
    functions: HashMap<String, super::symbol::DeclarationIdentity>,
    private: HashMap<(String, String), super::symbol::DeclarationIdentity>,
}
impl Members {
    pub fn collect(symbols: &super::symbol::SymbolTable<'_>) -> Self {
        let functions = symbols
            .function_identities()
            .map(|id| (symbols.function_key(&id), id))
            .collect();
        let mut private = HashMap::new();
        for (id, declaration) in symbols.nominal_declarations() {
            let key = symbols.nominal_key(&id);
            match declaration {
                super::symbol::DeclarationRef::Type(d) => {
                    for c in &d.constructors {
                        if c.token_keyword_pub.is_none() {
                            private.insert((key.clone(), c.name.name.clone()), id.clone());
                        }
                    }
                }
                super::symbol::DeclarationRef::Struct(d) => {
                    for f in &d.fields {
                        if f.token_keyword_pub.is_none() {
                            private.insert((key.clone(), f.token_ident.lexeme.clone()), id.clone());
                        }
                    }
                }
                _ => (),
            }
        }
        Self { functions, private }
    }
    pub fn add_functions(
        &mut self,
        functions: &HashMap<String, super::symbol::DeclarationIdentity>,
    ) {
        self.functions.extend(functions.clone());
    }
    pub fn check(&self, function: &str, ty: &str, member: &str) -> Result<()> {
        let Some(declaring) = self.private.get(&(ty.into(), member.into())) else {
            return Ok(());
        };
        let allowed = self.functions.get(function).is_some_and(|caller| {
            caller.package == declaring.package && caller.module.starts_with(&declaring.module)
        });
        if !allowed {
            return Err(error(format!(
                "private member `{ty}::{member}` in `{function}`"
            )));
        }
        Ok(())
    }
}
