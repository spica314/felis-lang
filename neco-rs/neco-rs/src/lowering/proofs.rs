//! Explicit dependent logical checking, separate from runtime lowering.
mod erasure;
mod inductives;
mod kernel;
pub mod lean_export;
use kernel::{Expr, Kernel, KernelContext, Level, Sort};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::path::Path;
use std::sync::Arc;

use neco_rs_parser::{
    ArrowParameter, BindingPattern, Block, DeclaredName, FunctionDeclaration, Item, LetOperator,
    ParsedPackage, ParsedRoot, PathExpression, Statement, Term, TheoremDeclaration, Token,
    TokenKeywordKind, parse_root,
};

use super::traits::Namespace;
type Scope = Vec<String>;
type Result<T> = std::result::Result<T, ProofError>;

/// Failures never carry a checked result.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProofErrorKind {
    Input,
    EmptyAudit,
    NameResolution,
    UnsupportedForm,
    InvalidProof,
}

#[derive(Debug, Clone)]
pub struct ProofError {
    pub kind: ProofErrorKind,
    pub subject: String,
    pub message: String,
}
impl fmt::Display for ProofError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "proof checking {:?} [{}]: {}",
            self.kind, self.subject, self.message
        )
    }
}
impl std::error::Error for ProofError {}
fn error(
    kind: ProofErrorKind,
    subject: impl Into<String>,
    message: impl Into<String>,
) -> ProofError {
    ProofError {
        kind,
        subject: subject.into(),
        message: message.into(),
    }
}
fn unsupported(subject: &str, message: &str) -> ProofError {
    error(ProofErrorKind::UnsupportedForm, subject, message)
}

/// An in-memory audit result. Its private fields prevent unchecked construction.
/// Names are compilation-local declaration identities, not persistent proof tokens.
#[derive(Debug)]
pub struct CheckedProofs {
    target_theorems: Vec<String>,
    dependency_theorems: Vec<String>,
}
impl CheckedProofs {
    pub fn target_theorems(&self) -> &[String] {
        &self.target_theorems
    }
    pub fn dependency_theorems(&self) -> &[String] {
        &self.dependency_theorems
    }
}

/// Check all top-level theorems in every source module of one package, plus
/// referenced dependency theorems. No entrypoint, code generation or Lean is used.
pub fn check_proofs(package_directory: &Path) -> Result<CheckedProofs> {
    if !package_directory.is_dir() {
        return Err(error(
            ProofErrorKind::Input,
            package_directory.display().to_string(),
            "expected a package directory",
        ));
    }
    let parsed = parse_root(package_directory).map_err(|e| {
        error(
            ProofErrorKind::Input,
            package_directory.display().to_string(),
            e.to_string(),
        )
    })?;
    check_parsed(parsed)
}

pub(crate) fn check_parsed(parsed: ParsedRoot) -> Result<CheckedProofs> {
    let ParsedRoot::Package(package) = parsed else {
        return Err(error(
            ProofErrorKind::Input,
            "workspace",
            "check-proofs requires one package directory",
        ));
    };
    let target = package.manifest.name.clone();
    let mut packages = vec![package];
    let mut seen = BTreeSet::from([target.clone()]);
    let mut index = 0;
    while index < packages.len() {
        let dependencies = super::package::resolve_workspace_dependency_packages(&packages[index])
            .map_err(|e| {
                error(
                    ProofErrorKind::Input,
                    &packages[index].manifest.name,
                    e.to_string(),
                )
            })?;
        for dependency in dependencies {
            if seen.insert(dependency.manifest.name.clone()) {
                packages.push(dependency);
            }
        }
        index += 1;
    }
    audit(&packages, &target, false)
}

#[derive(Clone)]
struct Definition {
    ty: Expr,
    body: Option<Expr>,
    universes: Vec<String>,
    theorem: bool,
}
#[derive(Clone)]
enum State {
    Checking,
    Checked(Definition),
}
#[derive(Clone, Default)]
struct Locals {
    names: Vec<(String, u64)>,
    types: KernelContext,
    values: BTreeMap<u64, Expr>,
    forbidden: BTreeSet<String>,
    levels: BTreeMap<String, Level>,
    recursive_levels: BTreeMap<u64, Vec<Level>>,
}
struct Checker<'a> {
    namespace: Namespace<'a>,
    states: BTreeMap<Scope, State>,
    families: BTreeMap<Scope, inductives::Family>,
    building_family: Option<Scope>,
    checking_families: BTreeSet<Scope>,
    checking_family_kinds: BTreeSet<Scope>,
    subject: String,
    next_variable: u64,
}
fn qualified(scope: &Scope, name: &str) -> Scope {
    let mut id = scope.clone();
    id.push(name.into());
    id
}
fn ungroup(mut term: &Term) -> &Term {
    while let Term::Group(inner) = term {
        term = inner;
    }
    term
}
fn path_name(path: &PathExpression) -> Option<&str> {
    (path.token_keyword_package.is_none() && path.segments.len() == 1)
        .then(|| path.segments[0].lexeme.as_str())
}

/// Audit the exact parsed snapshot before runtime-only declaration filtering.
/// Empty packages are normal compilation inputs, unlike explicit audit requests.
pub(super) fn check_compilation(packages: &[ParsedPackage]) -> Result<()> {
    audit(packages, "compilation", true).map(|_| ())
}

/// Erase checked local witnesses after the complete original-snapshot proof audit.
pub(super) fn erase_compilation(packages: &mut [ParsedPackage]) -> Result<()> {
    erasure::erase(packages)
}

fn audit(packages: &[ParsedPackage], target: &str, compilation: bool) -> Result<CheckedProofs> {
    // Every theorem keyword belongs to a parsed declaration. Nested theorem
    // declarations are outside this initial entrypoint, never silently omitted.
    for package in packages
        .iter()
        .filter(|p| compilation || p.manifest.name == target)
    {
        for file in &package.source_files {
            let total = file
                .tokens
                .iter()
                .filter(|t| matches!(t, Token::Keyword(k) if k.kind == TokenKeywordKind::Theorem))
                .count();
            let top_level = file
                .syntax
                .items
                .iter()
                .filter(|i| matches!(i, Item::Theorem(_)))
                .count();
            if total != top_level {
                return Err(unsupported(
                    &file.path.display().to_string(),
                    "nested theorem declarations are not supported",
                ));
            }
        }
    }
    let namespace = Namespace::new(packages);
    let mut targets = Vec::new();
    for (scope, items) in &namespace.items {
        if !compilation && scope[0] != target {
            continue;
        }
        let mut names = BTreeSet::new();
        // Ordinary declaration collisions retain the runtime front end's
        // diagnostics. Theorems themselves are erased there, so protect their
        // identities (including collisions with runtime names) here.
        let theorem_names: BTreeSet<_> = items
            .iter()
            .filter_map(|item| {
                if let Item::Theorem(t) = item {
                    Some(&t.name.name)
                } else {
                    None
                }
            })
            .collect();
        for item in items {
            let name = match item {
                Item::Prop(d) => Some(&d.name.name),
                Item::Theorem(d) => {
                    targets.push((scope.clone(), d));
                    Some(&d.name.name)
                }
                Item::Function(d) => Some(&d.name.name),
                Item::Type(d) => Some(&d.name.name),
                Item::Struct(d) => Some(&d.name.name),
                Item::Trait(d) => Some(&d.name.name),
                Item::Mod(d) => Some(&d.name),
                Item::BindBuiltin(d) => Some(&d.alias),
                _ => None,
            };
            if let Some(name) = name
                && (!compilation || theorem_names.contains(name))
                && !names.insert(name)
            {
                return Err(error(
                    ProofErrorKind::NameResolution,
                    scope.join("::"),
                    format!("duplicate declaration `{name}`"),
                ));
            }
        }
    }
    if targets.is_empty() && !compilation {
        return Err(error(
            ProofErrorKind::EmptyAudit,
            target,
            "target package has zero theorems",
        ));
    }
    let mut checker = Checker {
        namespace,
        states: BTreeMap::new(),
        families: BTreeMap::new(),
        building_family: None,
        checking_families: BTreeSet::new(),
        checking_family_kinds: BTreeSet::new(),
        subject: target.into(),
        next_variable: 0,
    };
    // Validate target imports even when a theorem does not use them. Referenced
    // dependency imports are checked on demand, not advertised as a package audit.
    let scopes: Vec<_> = checker
        .namespace
        .items
        .keys()
        // Runtime visibility validates ordinary imports. Proof references
        // resolve imports on demand without interpreting runtime builtins.
        .filter(|s| !compilation && s[0] == target)
        .cloned()
        .collect();
    for scope in scopes {
        let items = checker.namespace.items[&scope].clone();
        let mut imports = BTreeMap::new();
        for item in items {
            if let Item::Use(d) = item {
                let resolved = checker.resolve(&scope, &d.path)?;
                let Some((resolved_name, _)) = super::traits::declaration(resolved.0) else {
                    continue;
                };
                let identity = qualified(&resolved.1, resolved_name);
                let name = d.local_name();
                if let Some(previous) = imports.insert(name, identity.clone())
                    && previous != identity
                {
                    return Err(error(
                        ProofErrorKind::NameResolution,
                        scope.join("::"),
                        "ambiguous proof import",
                    ));
                }
                if checker.namespace.items[&scope].iter().any(|i| {
                    super::traits::declaration(i).is_some_and(|(local, _)| {
                        local == name && qualified(&scope, name) != identity
                    })
                }) {
                    return Err(error(
                        ProofErrorKind::NameResolution,
                        scope.join("::"),
                        "import conflicts with a local proof declaration",
                    ));
                }
            }
        }
    }
    let mut target_theorems = Vec::new();
    for (scope, theorem) in targets {
        checker.theorem(&scope, theorem).map_err(|mut error| {
            // Preserve the helper identity in `subject` while locating the
            // originating theorem in this same immutable source snapshot.
            for package in packages {
                for file in &package.source_files {
                    if file
                        .syntax
                        .items
                        .iter()
                        .any(|item| matches!(item, Item::Theorem(t) if std::ptr::eq(t, theorem)))
                    {
                        let position = theorem
                            .name
                            .span
                            .map(|s| format!(":{}:{}", s.start.r + 1, s.start.c + 1))
                            .unwrap_or_default();
                        error.message = format!(
                            "{} (theorem {} at {}{})",
                            error.message,
                            qualified(&scope, &theorem.name.name).join("::"),
                            file.path.display(),
                            position
                        );
                    }
                }
            }
            error
        })?;
        target_theorems.push(qualified(&scope, &theorem.name.name).join("::"));
    }
    let dependency_theorems = checker
        .states
        .iter()
        .filter(|(id, state)| id[0] != target && matches!(state,State::Checked(d) if d.theorem))
        .map(|(id, _)| id.join("::"))
        .collect();
    target_theorems.sort();
    Ok(CheckedProofs {
        target_theorems,
        dependency_theorems,
    })
}

impl<'a> Checker<'a> {
    fn invalid(&self, message: impl Into<String>) -> ProofError {
        error(ProofErrorKind::InvalidProof, &self.subject, message)
    }
    fn kernel<T>(&self, result: kernel::KResult<T>) -> Result<T> {
        result.map_err(|m| {
            if m.contains("unsupported") || m.contains("resource limit") {
                unsupported(&self.subject, &m)
            } else {
                self.invalid(m)
            }
        })
    }
    fn fresh(&mut self) -> u64 {
        let id = self.next_variable;
        self.next_variable += 1;
        id
    }
    fn resolve(&self, scope: &Scope, path: &PathExpression) -> Result<(&'a Item, Scope)> {
        self.namespace
            .resolve(scope, path)
            .map_err(|e| error(ProofErrorKind::NameResolution, &self.subject, e.to_string()))
    }
    fn universes(&self, name: &DeclaredName, id: &Scope) -> Result<Locals> {
        let mut locals = Locals::default();
        for suffix in &name.suffixes {
            let Term::Path(p) = ungroup(suffix) else {
                return Err(unsupported(&self.subject, "universe binders must be names"));
            };
            let Some(n) = path_name(p) else {
                return Err(unsupported(&self.subject, "universe binders must be names"));
            };
            if matches!(n, "Type" | "Prop" | "succ" | "max") || locals.levels.contains_key(n) {
                return Err(self.invalid("duplicate or reserved universe binder"));
            }
            locals
                .levels
                .insert(n.into(), Level::variable(format!("{}[{n}]", id.join("::"))));
        }
        Ok(locals)
    }
    fn level(&self, term: &Term, locals: &Locals) -> Result<Level> {
        match ungroup(term) {
            Term::IntegerLiteral(n) if n.bytes().all(|b| b.is_ascii_digit()) => n
                .parse::<u64>()
                .map(Level::number)
                .map_err(|_| self.invalid("universe overflow")),
            Term::Path(p) => path_name(p)
                .and_then(|n| locals.levels.get(n))
                .cloned()
                .ok_or_else(|| {
                    self.invalid("unknown universe parameter (or cyclic universe expression)")
                }),
            Term::Application { callee, arguments } => {
                let Term::Path(p) = ungroup(callee) else {
                    return Err(self.invalid("invalid universe expression"));
                };
                match (path_name(p), arguments.as_slice()) {
                    (Some("succ"), [a]) => self.kernel(self.level(a, locals)?.successor()),
                    (Some("max"), [a, b]) => {
                        Ok(self.level(a, locals)?.maximum(&self.level(b, locals)?))
                    }
                    _ => Err(self.invalid("expected finite successor/max universe expression")),
                }
            }
            _ => Err(self.invalid("invalid universe expression")),
        }
    }
    fn theorem(&mut self, scope: &Scope, declaration: &TheoremDeclaration) -> Result<Definition> {
        let id = qualified(scope, &declaration.name.name);
        if let Some(state) = self.states.get(&id) {
            return match state {
                State::Checked(d) => Ok(d.clone()),
                State::Checking => {
                    Err(self.invalid("cyclic logical definition/theorem dependency"))
                }
            };
        }
        self.states.insert(id.clone(), State::Checking);
        let previous = std::mem::replace(&mut self.subject, id.join("::"));
        let locals = self.universes(&declaration.name, &id)?;
        let statement = self.type_term(scope, &declaration.statement, &locals)?;
        if self.kernel(Kernel::new().sort(&statement, &mut KernelContext::new()))? != Sort::Prop {
            return Err(self.invalid("theorem statement must be a proposition"));
        }
        let [Statement::Item(item)] = declaration.body.statements.as_slice() else {
            return Err(unsupported(
                &self.subject,
                "theorem body must contain exactly one #fn proof",
            ));
        };
        let Item::Function(proof) = &**item else {
            return Err(unsupported(
                &self.subject,
                "theorem body must contain exactly one #fn proof",
            ));
        };
        if declaration.body.tail.is_some()
            || proof.name.name != "proof"
            || !proof.name.suffixes.is_empty()
            || proof.token_keyword_pub.is_some()
        {
            return Err(unsupported(
                &self.subject,
                "expected one private pure explicitly typed proof function",
            ));
        }
        let (ty, body) = self.function_body(scope, proof, &locals)?;
        if !self.kernel(Kernel::new().equal(&ty, &statement))? {
            return Err(self.invalid("proof function type differs from theorem statement"));
        }
        self.kernel(Kernel::new().check(&body, &statement, &mut KernelContext::new()))?;
        let d = Definition {
            ty: statement,
            body: None,
            universes: universe_keys(&declaration.name, &id),
            theorem: true,
        };
        self.states.insert(id, State::Checked(d.clone()));
        self.subject = previous;
        Ok(d)
    }
    fn function(&mut self, scope: &Scope, f: &FunctionDeclaration) -> Result<Definition> {
        let id = qualified(scope, &f.name.name);
        if let Some(state) = self.states.get(&id) {
            return match state {
                State::Checked(d) => Ok(d.clone()),
                State::Checking => Err(self.invalid("recursive or cyclic logical definition")),
            };
        }
        self.states.insert(id.clone(), State::Checking);
        let previous = std::mem::replace(&mut self.subject, id.join("::"));
        let locals = self.universes(&f.name, &id)?;
        let (ty, body) = self.function_body(scope, f, &locals)?;
        let d = Definition {
            ty,
            body: Some(body),
            universes: universe_keys(&f.name, &id),
            theorem: false,
        };
        self.states.insert(id, State::Checked(d.clone()));
        self.subject = previous;
        Ok(d)
    }
    fn function_body(
        &mut self,
        scope: &Scope,
        f: &FunctionDeclaration,
        locals: &Locals,
    ) -> Result<(Expr, Expr)> {
        if f.effect.is_some() || !f.requirements.is_empty() {
            return Err(unsupported(
                &self.subject,
                "effectful or constrained definitions cannot enter logic",
            ));
        }
        let ty = self.type_term(scope, &f.ty, locals)?;
        self.kernel(Kernel::new().sort(&ty, &mut locals.types.clone()))?;
        let mut recursive_locals = locals.clone();
        let rec = self.fresh();
        recursive_locals.names.push((f.name.name.clone(), rec));
        recursive_locals.types.insert(rec, ty.clone());
        let rec_levels = f
            .name
            .suffixes
            .iter()
            .map(|t| self.level(t, locals))
            .collect::<Result<Vec<_>>>()?;
        recursive_locals.recursive_levels.insert(rec, rec_levels);
        let mut body = self.lambda_body(scope, &f.ty, &f.body, &recursive_locals)?;
        if kernel::free(&body, rec) {
            body = Expr::Fix(rec, Arc::new(ty.clone()), Arc::new(body));
        }
        self.kernel(Kernel::new().check(&body, &ty, &mut locals.types.clone()))?;
        Ok((ty, body))
    }
    fn bind(&mut self, locals: &Locals, name: &str, ty: Expr) -> Result<(Locals, u64)> {
        if name == "proof" || locals.levels.contains_key(name) {
            return Err(unsupported(&self.subject, "reserved logical binder"));
        }
        let id = self.fresh();
        let mut next = locals.clone();
        next.names.push((name.into(), id));
        next.types.insert(id, ty);
        Ok((next, id))
    }
    fn lambda_body(
        &mut self,
        scope: &Scope,
        ty: &Term,
        body: &Block,
        locals: &Locals,
    ) -> Result<Expr> {
        if let Term::Arrow(arrow) = ungroup(ty) {
            let ArrowParameter::Binder(b) = &arrow.parameter else {
                return Err(unsupported(
                    &self.subject,
                    "function parameters require explicit typed names",
                ));
            };
            let domain = self.type_term(scope, &b.ty, locals)?;
            let (next, id) = self.bind(locals, &b.name, domain.clone())?;
            let value = self.lambda_body(scope, &arrow.result, body, &next)?;
            Ok(Expr::Lambda(id, Arc::new(domain), Arc::new(value)))
        } else {
            let expected = self.type_term(scope, ty, locals)?;
            self.block_expected(scope, body, locals, Some(&expected))
        }
    }
    fn block(&mut self, scope: &Scope, block: &Block, locals: &Locals) -> Result<Expr> {
        self.block_expected(scope, block, locals, None)
    }
    fn block_expected(
        &mut self,
        scope: &Scope,
        block: &Block,
        locals: &Locals,
        expected: Option<&Expr>,
    ) -> Result<Expr> {
        self.statements(
            scope,
            &block.statements,
            block.tail.as_deref(),
            locals,
            expected,
        )
    }
    fn statements(
        &mut self,
        scope: &Scope,
        statements: &[Statement],
        tail: Option<&Term>,
        locals: &Locals,
        expected: Option<&Expr>,
    ) -> Result<Expr> {
        let Some((first, rest)) = statements.split_first() else {
            return self.term_expected(
                scope,
                tail.ok_or_else(|| unsupported(&self.subject, "missing logical term"))?,
                locals,
                expected,
            );
        };
        match first {
            Statement::Let(binding) if binding.operator == LetOperator::Equals => {
                if matches!(&binding.binder, BindingPattern::Tuple(_)) {
                    let annotation = if binding.inferred {
                        None
                    } else {
                        Some(self.type_term(scope, &binding.ty, locals)?)
                    };
                    let value =
                        self.term_expected(scope, &binding.value, locals, annotation.as_ref())?;
                    let ty = self.kernel(Kernel::new().infer(&value, &mut locals.types.clone()))?;
                    if let Some(annotation) = &annotation {
                        self.kernel(Kernel::new().check(
                            &value,
                            annotation,
                            &mut locals.types.clone(),
                        ))?;
                    }
                    let id = self.fresh();
                    let mut next = locals.clone();
                    self.bind_product(&binding.binder, value.clone(), &ty, &mut next)?;
                    let result = self.statements(scope, rest, tail, &next, expected)?;
                    return Ok(Expr::Let(
                        id,
                        Box::new(ty),
                        Box::new(value),
                        Box::new(result),
                    ));
                }
                let name = match &binding.binder {
                    BindingPattern::Name(name) => Some(name.as_str()),
                    BindingPattern::Wildcard => None,
                    _ => {
                        return Err(unsupported(
                            &self.subject,
                            "logical let requires a name or wildcard",
                        ));
                    }
                };
                let annotation = if binding.inferred {
                    None
                } else {
                    Some(self.type_term(scope, &binding.ty, locals)?)
                };
                let value =
                    self.term_expected(scope, &binding.value, locals, annotation.as_ref())?;
                let ty = if binding.inferred {
                    self.kernel(Kernel::new().infer(&value, &mut locals.types.clone()))?
                } else {
                    annotation.unwrap()
                };
                self.kernel(Kernel::new().sort(&ty, &mut locals.types.clone()))?;
                self.kernel(Kernel::new().check(&value, &ty, &mut locals.types.clone()))?;
                let (mut next, id) = if let Some(name) = name {
                    self.bind(locals, name, ty.clone())?
                } else {
                    (locals.clone(), self.fresh())
                };
                if name.is_some() {
                    next.values.insert(id, value.clone());
                }
                let result = self.statements(scope, rest, tail, &next, expected)?;
                Ok(Expr::Let(
                    id,
                    Box::new(ty),
                    Box::new(value),
                    Box::new(result),
                ))
            }
            Statement::Item(item) if matches!(&**item, Item::Function(_)) => {
                let Item::Function(f) = &**item else {
                    unreachable!()
                };
                if !f.name.suffixes.is_empty() || f.token_keyword_pub.is_some() {
                    return Err(unsupported(
                        &self.subject,
                        "local logical helpers cannot be public or universe-polymorphic",
                    ));
                }
                let mut helper_locals = locals.clone();
                helper_locals.forbidden.insert(f.name.name.clone());
                helper_locals.names.retain(|(name, _)| name != &f.name.name);
                let (ty, value) = self.function_body(scope, f, &helper_locals)?;
                let (mut next, id) = self.bind(locals, &f.name.name, ty.clone())?;
                next.values.insert(id, value.clone());
                let result = self.statements(scope, rest, tail, &next, expected)?;
                Ok(Expr::Let(
                    id,
                    Box::new(ty),
                    Box::new(value),
                    Box::new(result),
                ))
            }
            _ => Err(unsupported(
                &self.subject,
                "unsupported logical statement (no effects, recursion, loop or mutation)",
            )),
        }
    }
    // Destructuring is checked projection, with one let-bound source value.
    fn bind_product(
        &mut self,
        pattern: &BindingPattern,
        value: Expr,
        ty: &Expr,
        locals: &mut Locals,
    ) -> Result<()> {
        match pattern {
            BindingPattern::Name(name) => {
                let (mut next, id) = self.bind(locals, name, ty.clone())?;
                next.values.insert(id, value);
                *locals = next;
                Ok(())
            }
            BindingPattern::Wildcard => Ok(()),
            BindingPattern::Tuple(ps) => {
                let reduced = self.kernel(Kernel::new().whnf(ty))?;
                let Expr::Product(ts) = reduced else {
                    return Err(self.invalid("logical tuple pattern requires a tuple"));
                };
                if ps.len() != ts.len() {
                    return Err(self.invalid("logical tuple pattern arity mismatch"));
                }
                for (i, (p, t)) in ps.iter().zip(ts).enumerate() {
                    self.bind_product(p, Expr::Project(Box::new(value.clone()), i), &t, locals)?;
                }
                Ok(())
            }
            _ => Err(unsupported(
                &self.subject,
                "unsupported logical product pattern",
            )),
        }
    }
    fn reference(
        &mut self,
        scope: &Scope,
        path: &PathExpression,
        args: &[Term],
        locals: &Locals,
    ) -> Result<(Expr, usize)> {
        let (item, declaring_scope) = self.resolve(scope, path)?;
        let (d, name) = match item {
            Item::Theorem(t) => (self.theorem(&declaring_scope, t)?, &t.name.name),
            Item::Function(f) => (self.function(&declaring_scope, f)?, &f.name.name),
            Item::Prop(_) | Item::Type(_) => {
                return self.family_reference(scope, path, args, locals);
            }
            _ => {
                return Err(unsupported(
                    &self.subject,
                    "declaration is outside the logical kernel",
                ));
            }
        };
        if args.len() < d.universes.len() {
            return Err(self.invalid("missing explicit universe arguments"));
        }
        let levels = args[..d.universes.len()]
            .iter()
            .map(|t| self.level(t, locals))
            .collect::<Result<Vec<_>>>()?;
        let mapping = d.universes.iter().cloned().zip(levels.clone()).collect();
        let ty = self.kernel(d.ty.instantiate(&mapping))?;
        let body = d
            .body
            .as_ref()
            .map(|b| self.kernel(b.instantiate(&mapping)))
            .transpose()?;
        // Substitution may overflow a successor even when the generic form was
        // valid. Recheck closed instantiated types/bodies before exposing them.
        self.kernel(Kernel::new().sort(&ty, &mut KernelContext::new()))?;
        if let Some(body) = &body {
            self.kernel(Kernel::new().check(body, &ty, &mut KernelContext::new()))?;
        }
        Ok((
            Expr::Global(
                qualified(&declaring_scope, name).join("::"),
                levels,
                Arc::new(ty),
                body.map(Arc::new),
            ),
            d.universes.len(),
        ))
    }
    fn term(&mut self, scope: &Scope, term: &Term, locals: &Locals) -> Result<Expr> {
        match ungroup(term) {
            Term::Path(path) => {
                if let Some(name) = path_name(path) {
                    if let Some((_, v)) = locals.names.iter().rev().find(|(n, _)| n == name) {
                        return Ok(locals.values.get(v).cloned().unwrap_or(Expr::Var(*v)));
                    }
                    if name == "proof" || locals.forbidden.contains(name) {
                        return Err(self.invalid("recursive proof function"));
                    }
                }
                if let Some(value) = self.constructor_reference(scope, path, &[], locals)? {
                    return Ok(value.0);
                }
                Ok(self.reference(scope, path, &[], locals)?.0)
            }
            Term::Arrow(a) => {
                let (name, source) = match &a.parameter {
                    ArrowParameter::Binder(b) => (b.name.as_str(), &b.ty),
                    ArrowParameter::Domain(d) => ("", d),
                };
                self.pi(scope, name, source, &a.result, locals)
            }
            Term::Forall(f) => self.pi(scope, &f.binder.name, &f.binder.ty, &f.body, locals),
            Term::Application { callee, arguments } => {
                let (mut value, used) = if let Term::Path(p) = ungroup(callee) {
                    let name = path_name(p);
                    if name.is_some_and(|n| {
                        (n == "proof" || locals.forbidden.contains(n))
                            && !locals.names.iter().any(|(local, _)| local == n)
                    }) {
                        return Err(self.invalid("recursive logical function"));
                    }
                    if name == Some("proof_eliminate")
                        && !locals.names.iter().any(|(n, _)| n == "proof_eliminate")
                        && self.namespace.resolve(scope, p).is_err()
                    {
                        return self.explicit_elimination(scope, arguments, locals);
                    }
                    if matches!(name, Some("Type" | "Prop"))
                        && !locals.names.iter().any(|(n, _)| Some(n.as_str()) == name)
                    {
                        if arguments.len() != 1 {
                            return Err(self.invalid("sort expects exactly one universe"));
                        }
                        let l = self.level(&arguments[0], locals)?;
                        return if name == Some("Prop") {
                            if l != Level::number(0) {
                                Err(unsupported(&self.subject, "only Prop[0] is supported"))
                            } else {
                                Ok(Expr::Sort(Sort::Prop))
                            }
                        } else {
                            Ok(Expr::Sort(Sort::Type(l)))
                        };
                    }
                    if name.is_some_and(|n| locals.names.iter().any(|(m, _)| m == n)) {
                        let value = self.term(scope, callee, locals)?;
                        let used = if let Expr::Var(v) = &value {
                            if let Some(expected) = locals.recursive_levels.get(v) {
                                if arguments.len() < expected.len() {
                                    return Err(
                                        self.invalid("missing recursive universe arguments")
                                    );
                                }
                                for (argument, expected) in arguments.iter().zip(expected) {
                                    if self.level(argument, locals)? != *expected {
                                        return Err(
                                            self.invalid("polymorphic recursion is unsupported")
                                        );
                                    }
                                }
                                expected.len()
                            } else {
                                0
                            }
                        } else {
                            0
                        };
                        (value, used)
                    } else if let Ok((item, _)) = self.namespace.resolve(scope, p) {
                        if matches!(
                            item,
                            Item::Function(_) | Item::Theorem(_) | Item::Type(_) | Item::Prop(_)
                        ) {
                            self.reference(scope, p, arguments, locals)?
                        } else {
                            (self.term(scope, callee, locals)?, 0)
                        }
                    } else if let Some(value) =
                        self.constructor_reference(scope, p, arguments, locals)?
                    {
                        value
                    } else {
                        (self.term(scope, callee, locals)?, 0)
                    }
                } else {
                    (self.term(scope, callee, locals)?, 0)
                };
                for a in &arguments[used..] {
                    let argument = if matches!(ungroup(a), Term::Tuple(_) | Term::Unit) {
                        let ty =
                            self.kernel(Kernel::new().infer(&value, &mut locals.types.clone()))?;
                        let reduced = self.kernel(Kernel::new().whnf(&ty))?;
                        let Expr::Pi(_, domain, _) = reduced else {
                            return Err(self.invalid("logical tuple argument to non-function"));
                        };
                        self.term_expected(scope, a, locals, Some(&domain))?
                    } else {
                        self.term(scope, a, locals)?
                    };
                    value = kernel::apply(value, argument);
                }
                Ok(value)
            }
            Term::Unit => Ok(Expr::Tuple(vec![])),
            Term::Tuple(ts) => Ok(Expr::Tuple(
                ts.iter()
                    .map(|t| self.term(scope, t, locals))
                    .collect::<Result<_>>()?,
            )),
            Term::Block(b) => self.block(scope, b, locals),
            Term::Match(m) => self.match_term(scope, m, locals, None),
            _ => Err(unsupported(
                &self.subject,
                "term is outside the finite pure logical subset",
            )),
        }
    }
    // Tuple syntax denotes a product only in a type position. Inferred
    // values, including unit and tuples of types, remain tuple values.
    fn type_term(&mut self, scope: &Scope, term: &Term, locals: &Locals) -> Result<Expr> {
        if matches!(ungroup(term), Term::Unit) {
            return Ok(Expr::Product(vec![]));
        }
        if let Term::Tuple(ts) = ungroup(term) {
            Ok(Expr::Product(
                ts.iter()
                    .map(|t| self.type_term(scope, t, locals))
                    .collect::<Result<_>>()?,
            ))
        } else {
            self.term(scope, term, locals)
        }
    }
    fn pi(
        &mut self,
        scope: &Scope,
        name: &str,
        domain: &Term,
        result: &Term,
        locals: &Locals,
    ) -> Result<Expr> {
        let a = self.type_term(scope, domain, locals)?;
        let (next, v) = self.bind(locals, name, a.clone())?;
        let b = self.type_term(scope, result, &next)?;
        Ok(Expr::Pi(v, Arc::new(a), Arc::new(b)))
    }
}
fn universe_keys(name: &DeclaredName, id: &Scope) -> Vec<String> {
    name.suffixes
        .iter()
        .map(|s| {
            let Term::Path(p) = ungroup(s) else {
                unreachable!("validated universe name")
            };
            format!("{}[{}]", id.join("::"), path_name(p).unwrap())
        })
        .collect()
}
