//! Checked local proof erasure over closed terms and direct inductive data symbols. No runtime binder, value, effect or control is discarded.
use super::*;
use neco_rs_parser::{ElseBranch, IfStatement, LoopStatement, Pattern};

#[derive(Clone, Default)]
struct Bound {
    runtime: BTreeSet<String>,
    proofs: BTreeMap<String, (Expr, Expr)>,
    math: BTreeMap<String, u64>,
    types: KernelContext,
}
impl Bound {
    fn new() -> Self {
        Self::default()
    }
    fn insert(&mut self, name: String) {
        self.proofs.remove(&name);
        self.math.remove(&name);
        self.runtime.insert(name);
    }
    fn contains(&self, name: &str) -> bool {
        self.runtime.contains(name) || self.proofs.contains_key(name)
    }
}
struct Witness {
    name: Option<String>,
    ty: Expr,
    value: Expr,
}

pub(super) fn erase(packages: &mut [ParsedPackage]) -> Result<()> {
    let mut checker = Checker {
        namespace: Namespace::new(packages),
        states: BTreeMap::new(),
        families: BTreeMap::new(),
        building_family: None,
        checking_families: BTreeSet::new(),
        checking_family_kinds: BTreeSet::new(),
        subject: "proof erasure".into(),
        next_variable: 0,
    };
    let mut replacements = Vec::new();
    for (pi, package) in packages.iter().enumerate() {
        for (fi, file) in package.source_files.iter().enumerate() {
            // Parsed files without an annotated let cannot contain a witness.
            // Synthetic AST clients omit source and always receive the full walk.
            let mut header = false;
            let annotated = file.tokens.iter().any(|token| match token {
                Token::Keyword(k) if k.kind == TokenKeywordKind::Let => {
                    header = true;
                    false
                }
                Token::Equals(_) | Token::LeftArrow(_) | Token::Semicolon(_) => {
                    header = false;
                    false
                }
                Token::Colon(_) if header => true,
                _ => false,
            });
            if file.source.is_some() && !annotated {
                continue;
            }
            let mut physical = vec![package.manifest.name.clone()];
            physical.extend(super::super::symbol::module_path(package, file));
            let scope = checker
                .namespace
                .physical_scopes
                .iter()
                .find_map(|(logical, raw)| (raw == &physical).then_some(logical.clone()))
                .ok_or_else(|| unsupported("proof erasure", "missing source module identity"))?;
            for (ii, item) in file.syntax.items.iter().enumerate() {
                let Item::Function(function) = item else {
                    continue;
                };
                // Ordinary runtime functions must not acquire logical-kernel
                // validation merely because they have an annotated data let.
                let mut candidate = Item::Function(function.clone());
                let mut mentions_prop = false;
                super::super::type_aliases::walk::item(
                    &mut candidate,
                    &std::collections::HashSet::new(),
                    &mut |term, bound| {
                        if let Term::Path(path) = term
                            && !(path.token_keyword_package.is_none()
                                && path
                                    .segments
                                    .first()
                                    .is_some_and(|s| bound.contains(&s.lexeme)))
                            && matches!(
                                checker.namespace.resolve(&scope, path),
                                Ok((Item::Prop(_), _))
                            )
                        {
                            mentions_prop = true;
                        }
                        Ok(())
                    },
                )
                .map_err(|e| unsupported("proof erasure", &e.to_string()))?;
                if !mentions_prop {
                    continue;
                }
                let Item::Function(mut function) = candidate else {
                    unreachable!()
                };
                checker.subject = format!("{}::{}", scope.join("::"), function.name.name);
                let mut visitor = Erasure {
                    checker: &mut checker,
                    scope: &scope,
                    changed: false,
                };
                visitor.function(&mut function, &Bound::new())?;
                if visitor.changed {
                    replacements.push((pi, fi, ii, Item::Function(function)));
                }
            }
        }
    }
    drop(checker);
    for (pi, fi, ii, item) in replacements {
        packages[pi].source_files[fi].syntax.items[ii] = item;
    }
    Ok(())
}

struct Erasure<'a, 'b> {
    checker: &'a mut Checker<'b>,
    scope: &'a Scope,
    changed: bool,
}
fn binding(pattern: &BindingPattern, bound: &mut Bound) {
    match pattern {
        BindingPattern::Name(name) => {
            bound.insert(name.clone());
        }
        BindingPattern::Tuple(ps) => {
            for p in ps {
                binding(p, bound);
            }
        }
        BindingPattern::Struct { fields, .. } => {
            for (_, p) in fields {
                binding(p, bound);
            }
        }
        BindingPattern::Wildcard => (),
    }
}
fn pattern(pattern: &Pattern, bound: &mut Bound, erasure: &Erasure<'_, '_>) -> Result<()> {
    if let Pattern::Constructor { path, .. } | Pattern::Struct { path, .. } = pattern {
        erasure.no_runtime_proof(&Term::Path(path.clone()), bound)?;
    }
    match pattern {
        Pattern::Bind(name) => {
            bound.insert(name.clone());
        }
        Pattern::Tuple(ps)
        | Pattern::Constructor {
            subpatterns: ps, ..
        } => {
            for p in ps {
                self::pattern(p, bound, erasure)?;
            }
        }
        Pattern::Struct { fields, .. } => {
            for (_, p) in fields {
                self::pattern(p, bound, erasure)?;
            }
        }
        _ => (),
    }
    Ok(())
}
impl Erasure<'_, '_> {
    fn function(&mut self, f: &mut FunctionDeclaration, outer: &Bound) -> Result<()> {
        self.no_runtime_proof(&f.ty, outer)?;
        for r in &f.requirements {
            self.no_runtime_proof(&r.target, outer)?;
        }
        let mut bound = outer.clone();
        bound.insert(f.name.name.clone());
        for suffix in &f.name.suffixes {
            if let Term::Path(p) = ungroup(suffix)
                && let Some(name) = path_name(p)
            {
                bound.insert(name.into());
            }
        }
        let mut ty = ungroup(&f.ty);
        while let Term::Arrow(a) = ty {
            if let ArrowParameter::Binder(b) = &a.parameter {
                self.bind_math(&b.name, &b.ty, &mut bound)?;
            }
            ty = ungroup(&a.result);
        }
        self.block(&mut f.body, &bound)
    }
    // Admit only source families whose entire payload schema has the same
    // monomorphic, direct nominal interpretation in the two consumers. This
    // preflight deliberately does not invoke the logical kernel for ordinary
    // runtime declarations (aliases, builtins, effects and arbitrary layouts).
    fn data_family(&self, scope: &Scope, ty: &Term, seen: &mut BTreeSet<Scope>) -> bool {
        let Term::Path(path) = ungroup(ty) else {
            return false;
        };
        let Ok((Item::Type(d), declaring)) = self.checker.namespace.resolve(scope, path) else {
            return false;
        };
        if d.modifier.is_some()
            || !d.name.suffixes.is_empty()
            || !matches!(ungroup(&d.ty), Term::Application { callee, arguments }
                if matches!(ungroup(callee), Term::Path(p) if path_name(p) == Some("Type"))
                    && matches!(arguments.as_slice(), [Term::IntegerLiteral(n)] if n.value == "0"))
        {
            return false;
        }
        let id = qualified(&declaring, &d.name.name);
        if !seen.insert(id.clone()) {
            // The kernel accepts a single recursive family, not mutual cycles.
            return false;
        }
        for constructor in &d.constructors {
            if !constructor.name.suffixes.is_empty() {
                return false;
            }
            let mut tail = ungroup(&constructor.ty);
            while let Term::Arrow(arrow) = tail {
                let ArrowParameter::Domain(field) = &arrow.parameter else {
                    return false;
                };
                let direct_self = matches!(ungroup(field), Term::Path(p)
                    if matches!(self.checker.namespace.resolve(&declaring, p),
                        Ok((Item::Type(target), scope))
                            if qualified(&scope, &target.name.name) == id));
                if !direct_self && !self.data_family(&declaring, field, seen) {
                    return false;
                }
                tail = ungroup(&arrow.result);
            }
            let Term::Path(result) = tail else {
                return false;
            };
            if !matches!(self.checker.namespace.resolve(&declaring, result),
                Ok((Item::Type(target), scope))
                    if qualified(&scope, &target.name.name) == id)
            {
                return false;
            }
        }
        seen.remove(&id);
        true
    }
    fn bind_math(&mut self, name: &str, ty: &Term, bound: &mut Bound) -> Result<()> {
        let shadowed = matches!(ungroup(ty), Term::Path(path)
            if path.token_keyword_package.is_none()
                && path.segments.first().is_some_and(|s| bound.contains(&s.lexeme)));
        let candidate = !shadowed && self.data_family(self.scope, ty, &mut BTreeSet::new());
        bound.insert(name.into());
        if candidate {
            // family_reference validates the complete constructor schema,
            // positivity, nominal identity and universe before a symbol exists.
            let ty = self.checker.term(self.scope, ty, &Locals::default())?;
            let v = self.checker.fresh();
            bound.types.insert(v, ty);
            bound.math.insert(name.into(), v);
        }
        Ok(())
    }
    fn symbol(&mut self, name: &str, ty: Expr, bound: &mut Bound) {
        let v = self.checker.fresh();
        bound.types.insert(v, ty);
        bound.math.insert(name.into(), v);
    }
    // Pattern symbols carry the exact checked constructor domains, never an
    // equation claiming that a runtime scrutinee took a particular branch.
    fn pattern_math(&mut self, pattern: &Pattern, ty: &Expr, bound: &mut Bound) -> Result<()> {
        match pattern {
            Pattern::Bind(name) => self.symbol(name, ty.clone(), bound),
            Pattern::Constructor { path, subpatterns } => {
                let constructor =
                    self.checker
                        .term(self.scope, &Term::Path(path.clone()), &Locals::default())?;
                let mut fields = self
                    .checker
                    .kernel(Kernel::new().infer(&constructor, &mut KernelContext::new()))?;
                for pattern in subpatterns {
                    let Expr::Pi(_, domain, rest) = fields else {
                        return Err(self.checker.invalid("data pattern constructor arity"));
                    };
                    // Eligible families have no dependent fields or parameters.
                    self.pattern_math(pattern, &domain, bound)?;
                    fields = Arc::unwrap_or_clone(rest);
                }
                if !self.checker.kernel(Kernel::new().equal(&fields, ty))? {
                    return Err(self
                        .checker
                        .invalid("data pattern constructor family or arity"));
                }
            }
            _ => (),
        }
        Ok(())
    }
    fn witness(&mut self, statement: &Statement, bound: &Bound) -> Result<Option<Witness>> {
        let Statement::Let(l) = statement else {
            return Ok(None);
        };
        if l.inferred {
            return Ok(None);
        }
        let name = match &l.binder {
            BindingPattern::Wildcard => None,
            BindingPattern::Name(name) => Some(name.clone()),
            _ => return Ok(None),
        };
        let mut head = ungroup(&l.ty);
        while let Term::Application { callee, .. } = head {
            head = ungroup(callee);
        }
        let Term::Path(path) = head else {
            return Ok(None);
        };
        // Even a qualified path may be shadowed by a local namespace head.
        if path.token_keyword_package.is_none()
            && path
                .segments
                .first()
                .is_some_and(|s| bound.contains(&s.lexeme))
        {
            return Ok(None);
        }
        if !matches!(
            self.checker.namespace.resolve(self.scope, path),
            Ok((Item::Prop(_), _))
        ) {
            return Ok(None);
        }
        if l.operator != LetOperator::Equals {
            return Err(unsupported(
                &self.checker.subject,
                "erased proof witness must be pure (=), not effectful (<-)",
            ));
        }
        for source in [&*l.ty, &*l.value] {
            let mut source = source.clone();
            super::super::type_aliases::walk::term(
                &mut source,
                &std::collections::HashSet::new(),
                &mut |term, logical_bound| {
                    if let Term::Path(path) = term
                        && path.token_keyword_package.is_none()
                        && let Some(head) = path.segments.first()
                        && bound.runtime.contains(&head.lexeme)
                        && (!bound.math.contains_key(&head.lexeme) || path.segments.len() != 1)
                        && !logical_bound.contains(&head.lexeme)
                    {
                        return Err(neco_rs_frontend::Error::Unsupported(format!(
                            "erased proof witness cannot reference runtime binder `{}`",
                            head.lexeme
                        )));
                    }
                    Ok(())
                },
            )
            .map_err(|e| unsupported(&self.checker.subject, &e.to_string()))?;
        }
        let mut locals = Locals {
            forbidden: bound.runtime.clone(),
            ..Locals::default()
        };
        locals.types = bound.types.clone();
        for (name, id) in &bound.math {
            locals.names.push((name.clone(), *id));
        }
        for (name, (ty, value)) in &bound.proofs {
            let id = self.checker.fresh();
            locals.names.push((name.clone(), id));
            locals.types.insert(id, ty.clone());
            locals.values.insert(id, value.clone());
        }
        let ty = self.checker.term(self.scope, &l.ty, &locals)?;
        if self
            .checker
            .kernel(Kernel::new().sort(&ty, &mut locals.types.clone()))?
            != Sort::Prop
        {
            return Err(self
                .checker
                .invalid("erased witness annotation must inhabit Prop[0]"));
        }
        let proof = self
            .checker
            .term_expected(self.scope, &l.value, &locals, Some(&ty))?;
        self.checker
            .kernel(Kernel::new().check(&proof, &ty, &mut locals.types.clone()))?;
        Ok(Some(Witness {
            name,
            ty,
            value: proof,
        }))
    }
    fn no_runtime_proof(&self, source: &Term, bound: &Bound) -> Result<()> {
        if bound.proofs.is_empty() {
            return Ok(());
        }
        let mut source = source.clone();
        super::super::type_aliases::walk::term(
            &mut source,
            &std::collections::HashSet::new(),
            &mut |term, inner| {
                if let Term::Path(p) = term
                    && p.token_keyword_package.is_none()
                    && let Some(head) = p.segments.first()
                    && bound.proofs.contains_key(&head.lexeme)
                    && !inner.contains(&head.lexeme)
                {
                    return Err(neco_rs_frontend::Error::Unsupported(format!(
                        "erased proof `{}` cannot affect runtime values or types",
                        head.lexeme
                    )));
                }
                Ok(())
            },
        )
        .map_err(|e| unsupported(&self.checker.subject, &e.to_string()))
    }
    fn block(&mut self, block: &mut Block, outer: &Bound) -> Result<()> {
        let mut bound = outer.clone();
        for statement in &block.statements {
            if let Statement::Item(item) = statement {
                if let Some((name, _)) = super::super::traits::declaration(item) {
                    bound.insert(name.into());
                }
                if let Item::Use(u) = &**item {
                    bound.insert(u.local_name().into());
                }
            }
        }
        let spans = std::mem::take(&mut block.statement_spans);
        let mut kept = Vec::new();
        for (index, mut statement) in std::mem::take(&mut block.statements)
            .into_iter()
            .enumerate()
        {
            if let Some(witness) = self.witness(&statement, &bound)? {
                if let Some(name) = witness.name {
                    if name == "proof" {
                        return Err(unsupported(
                            &self.checker.subject,
                            "reserved logical binder",
                        ));
                    }
                    bound.runtime.remove(&name);
                    bound.math.remove(&name);
                    bound.proofs.insert(name, (witness.ty, witness.value));
                }
                self.changed = true;
                continue;
            }
            match &mut statement {
                Statement::Let(l) => {
                    self.no_runtime_proof(&l.ty, &bound)?;
                    self.term(&mut l.value, &bound)?;
                    if !l.inferred
                        && let BindingPattern::Name(name) = &l.binder
                    {
                        self.bind_math(name, &l.ty, &mut bound)?;
                    } else {
                        binding(&l.binder, &mut bound);
                    }
                }
                Statement::If(b) => self.branch(b, &bound)?,
                Statement::Loop(l) => self.loop_(l, &bound)?,
                Statement::Expression(t) | Statement::Return(t) | Statement::Break(Some(t)) => {
                    self.term(t, &bound)?
                }
                Statement::Continue(ts) => {
                    for t in ts {
                        self.term(t, &bound)?;
                    }
                }
                Statement::Item(i) => {
                    if let Item::Function(f) = &mut **i {
                        self.function(f, &bound)?;
                    } else if !bound.proofs.is_empty() {
                        // Declarations do not turn an erased lexical name back
                        // into a global type, field schema or import path.
                        if let Item::TypeAlias(a) = &**i {
                            self.no_runtime_proof(&a.target, &bound)?;
                        }
                        let mut copy = (**i).clone();
                        super::super::type_aliases::walk::item(
                            &mut copy,
                            &std::collections::HashSet::new(),
                            &mut |term, inner| {
                                if let Term::Path(p) = term
                                    && p.token_keyword_package.is_none()
                                    && let Some(head) = p.segments.first()
                                    && bound.proofs.contains_key(&head.lexeme)
                                    && !inner.contains(&head.lexeme)
                                {
                                    return Err(neco_rs_frontend::Error::Unsupported(
                                        "erased proof cannot affect a runtime declaration".into(),
                                    ));
                                }
                                Ok(())
                            },
                        )
                        .map_err(|e| unsupported(&self.checker.subject, &e.to_string()))?;
                    }
                }
                Statement::Break(None) => (),
            }
            kept.push(statement);
            block
                .statement_spans
                .push(spans.get(index).copied().flatten());
        }
        block.statements = kept;
        if let Some(t) = &mut block.tail {
            self.term(t, &bound)?;
        }
        Ok(())
    }
    fn branch(&mut self, b: &mut IfStatement, bound: &Bound) -> Result<()> {
        self.term(&mut b.condition, bound)?;
        self.block(&mut b.then_block, bound)?;
        match &mut b.else_branch {
            Some(ElseBranch::Block(b)) => self.block(b, bound)?,
            Some(ElseBranch::If(b)) => self.branch(b, bound)?,
            None => (),
        }
        Ok(())
    }
    fn loop_(&mut self, l: &mut LoopStatement, bound: &Bound) -> Result<()> {
        for p in &mut l.parameters {
            self.no_runtime_proof(&p.binder.ty, bound)?;
            self.term(&mut p.initial, bound)?;
        }
        let mut inner = bound.clone();
        for p in &l.parameters {
            self.bind_math(&p.binder.name, &p.binder.ty, &mut inner)?;
        }
        self.block(&mut l.body, &inner)
    }
    fn term(&mut self, t: &mut Term, bound: &Bound) -> Result<()> {
        // Inspect leaves here; recursive scopes below handle runtime shadowing.
        match t {
            Term::Path(_)
            | Term::StructLiteral { .. }
            | Term::Arrow(_)
            | Term::Forall(_)
            | Term::TypedBinder(_) => {
                if matches!(t, Term::StructLiteral { .. }) {
                    if let Term::StructLiteral { path, .. } = t {
                        self.no_runtime_proof(&Term::Path(path.clone()), bound)?;
                    }
                } else {
                    self.no_runtime_proof(t, bound)?;
                }
            }
            _ => (),
        }
        match t {
            Term::Block(b) => self.block(b, bound)?,
            Term::If(b) => self.branch(b, bound)?,
            Term::Loop(l) => self.loop_(l, bound)?,
            Term::Match(m) => {
                self.term(&mut m.scrutinee, bound)?;
                let symbol_type = if let Term::Path(path) = ungroup(&m.scrutinee)
                    && let Some(name) = path_name(path)
                {
                    bound
                        .math
                        .get(name)
                        .and_then(|v| bound.types.get(v))
                        .cloned()
                } else {
                    None
                };
                for arm in &mut m.arms {
                    let mut inner = bound.clone();
                    pattern(&arm.pattern, &mut inner, self)?;
                    if let Some(ty) = &symbol_type {
                        self.pattern_math(&arm.pattern, ty, &mut inner)?;
                    }
                    if let Some(g) = &mut arm.guard {
                        self.term(g, &inner)?;
                    }
                    self.term(&mut arm.result, &inner)?;
                }
            }
            Term::Group(t)
            | Term::FieldAccess { receiver: t, .. }
            | Term::MethodCall { receiver: t, .. } => self.term(t, bound)?,
            Term::Tuple(ts) => {
                for t in ts {
                    self.term(t, bound)?;
                }
            }
            Term::Application { callee, arguments } => {
                self.term(callee, bound)?;
                for t in arguments {
                    self.term(t, bound)?;
                }
            }
            Term::StructLiteral { fields, .. } => {
                for f in fields {
                    self.term(&mut f.value, bound)?;
                }
            }
            _ => (),
        }
        Ok(())
    }
}
