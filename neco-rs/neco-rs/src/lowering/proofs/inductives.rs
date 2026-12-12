//! Checked single-family declarations; nested recursive constructors are refused.
use super::kernel::spine;
use super::*;
use neco_rs_parser::{ConstructorDeclaration, TypeDeclaration};
#[derive(Clone)]
pub(super) struct Family {
    pub definition: Definition,
    pub constructors: BTreeMap<String, Expr>,
    pub constructor_order: Vec<String>,
    pub parameters: usize,
    pub complete: bool,
}
fn declaration(item: &Item) -> Option<(&DeclaredName, &Term, &[ConstructorDeclaration])> {
    match item {
        Item::Type(TypeDeclaration {
            name,
            ty,
            constructors,
            modifier: None,
            ..
        }) => Some((name, ty, constructors)),
        Item::Prop(p) => Some((&p.name, &p.ty, &p.constructors)),
        _ => None,
    }
}
pub(super) fn mentions(term: &Expr, name: &str) -> bool {
    mentions_impl(term, name, true)
}

// Replay only resolves already checked declarations. Their bodies cannot
// refer to a fresh inductive family, so positivity only scans the field.
pub(super) fn mentions_replayed_family(term: &Expr, name: &str) -> bool {
    mentions_impl(term, name, false)
}

fn mentions_impl(term: &Expr, name: &str, unfold_globals: bool) -> bool {
    let contains = |term: &Expr| mentions_impl(term, name, unfold_globals);
    match term {
        Expr::Global(n, _, _, body) => {
            n == name || (unfold_globals && body.as_ref().is_some_and(|body| contains(body)))
        }
        Expr::LeanUniverseInstance(body) => contains(&body.template),
        Expr::Product(ts) | Expr::Tuple(ts) => ts.iter().any(contains),
        Expr::Project(t, _) | Expr::LeanProject(t, _, _) => contains(t),
        Expr::Fix(_, ty, body) => contains(ty) || contains(body),
        Expr::Eliminate(e) => e.terms().into_iter().any(contains),
        Expr::Apply(a, b) => contains(a) || contains(b),
        Expr::Pi(_, a, b) | Expr::Lambda(_, a, b) => contains(a) || contains(b),
        Expr::Let(_, a, b, c) => contains(a) || contains(b) || contains(c),
        _ => false,
    }
}
impl Checker<'_> {
    pub(super) fn family(&mut self, scope: &Scope, item: &Item) -> Result<Scope> {
        let (name, source_ty, constructors) = declaration(item).ok_or_else(|| {
            unsupported(&self.subject, "unsupported inductive declaration/modifier")
        })?;
        let id = qualified(scope, &name.name);
        if let Some(f) = self.families.get(&id) {
            if f.complete
                || (self.building_family.as_ref() == Some(&id)
                    && self.checking_family_kinds.is_empty())
            {
                return Ok(id);
            }
            return Err(self.invalid("mutual inductive dependency is unsupported"));
        }
        if !self.checking_families.insert(id.clone()) {
            return Err(self.invalid("cyclic inductive family kind"));
        }
        let locals = self.universes(name, &id)?;
        self.checking_family_kinds.insert(id.clone());
        let ty = self.type_term(scope, source_ty, &locals)?;
        self.checking_family_kinds.remove(&id);
        self.kernel(Kernel::new().sort(&ty, &mut KernelContext::new()))?;
        let mut result = &ty;
        while let Expr::Pi(_, _, b) = result {
            result = b;
        }
        if !matches!(result, Expr::Sort(_)) {
            return Err(self.invalid("inductive family must end in a sort"));
        }
        // Named initial domains are uniform parameters; anonymous domains indices.
        let mut parameters = 0;
        let mut source = ungroup(source_ty);
        let mut indices = false;
        while let Term::Arrow(a) = source {
            match &a.parameter {
                ArrowParameter::Binder(_) if !indices => parameters += 1,
                ArrowParameter::Binder(_) => {
                    return Err(self.invalid("parameters must precede indices"));
                }
                _ => indices = true,
            }
            source = ungroup(&a.result);
        }
        self.families.insert(
            id.clone(),
            Family {
                definition: Definition {
                    ty: ty.clone(),
                    body: None,
                    universes: universe_keys(name, &id),
                    theorem: false,
                },
                constructors: BTreeMap::new(),
                constructor_order: constructors.iter().map(|c| c.name.name.clone()).collect(),
                parameters,
                complete: false,
            },
        );
        let previous_family = self.building_family.replace(id.clone());
        let mut checked = BTreeMap::new();
        for c in constructors {
            if !c.name.suffixes.is_empty() || checked.contains_key(&c.name.name) {
                return Err(self.invalid("duplicate or universe-bound constructor"));
            }
            let ct = self.term(scope, &c.ty, &locals)?;
            self.kernel(Kernel::new().sort(&ct, &mut KernelContext::new()))?;
            let mut fields = vec![];
            let mut tail = &ct;
            while let Expr::Pi(v, a, b) = tail {
                fields.push((*v, &**a));
                tail = b;
            }
            let (head, args) = spine(tail);
            let expected_levels = universe_keys(name, &id)
                .into_iter()
                .map(Level::variable)
                .collect::<Vec<_>>();
            if !matches!(head, Expr::Global(n, ls, _, None) if n == &id.join("::") && *ls==expected_levels)
            {
                return Err(self.invalid("constructor result is not its inductive family"));
            }
            let mut domains = ty.clone();
            for (i, arg) in args.iter().enumerate() {
                let Expr::Pi(v, domain, rest) = domains else {
                    return Err(self.invalid("constructor family arity mismatch"));
                };
                if i < parameters {
                    let Some((fv, ft)) = fields.get(i) else {
                        return Err(self.invalid("missing uniform constructor parameter"));
                    };
                    if !matches!(arg, Expr::Var(x) if x == fv)
                        || !self.kernel(Kernel::new().equal(&domain, ft))?
                    {
                        return Err(self.invalid("nonuniform inductive parameter"));
                    }
                }
                domains = kernel::substitute(&rest, v, arg);
            }
            if args.len() < parameters || matches!(domains, Expr::Pi(..)) {
                return Err(self.invalid("incomplete constructor family result"));
            }
            let mut field_context = KernelContext::new();
            for (index, (variable, field)) in fields.iter().enumerate() {
                if index >= parameters {
                    let field_sort = self.kernel(Kernel::new().sort(field, &mut field_context))?;
                    if let (Expr::Sort(Sort::Type(bound)), Sort::Type(actual)) =
                        (result, field_sort)
                        && !actual.maximum_matches_bound(bound)
                    {
                        return Err(
                            self.invalid("constructor field universe exceeds family universe")
                        );
                    }
                }
                field_context.insert(*variable, (*field).clone());
            }
            for (_, field) in fields.iter().skip(parameters) {
                if mentions(field, &id.join("::")) {
                    let (head, args) = spine(field);
                    if !matches!(head, Expr::Global(n, _, _, None) if n == &id.join("::"))
                        || args.iter().any(|a| mentions(a, &id.join("::")))
                    {
                        return Err(self.invalid(
                            "strict positivity: only direct recursive fields are supported",
                        ));
                    }
                    for (i, arg) in args.iter().take(parameters).enumerate() {
                        if !matches!(arg, Expr::Var(v) if v == &fields[i].0) {
                            return Err(self.invalid("nonuniform recursive parameter"));
                        }
                    }
                }
            }
            checked.insert(c.name.name.clone(), ct);
        }
        self.building_family = previous_family;
        self.checking_families.remove(&id);
        let f = self.families.get_mut(&id).unwrap();
        f.constructors = checked;
        f.complete = true;
        Ok(id)
    }
    pub(super) fn family_reference(
        &mut self,
        scope: &Scope,
        path: &PathExpression,
        args: &[Term],
        locals: &Locals,
    ) -> Result<(Expr, usize)> {
        let (item, declaring) = self.resolve(scope, path)?;
        let id = self.family(&declaring, item)?;
        self.instantiate_definition(
            id.join("::"),
            self.families[&id].definition.clone(),
            args,
            locals,
        )
    }
    fn instantiate_definition(
        &self,
        name: String,
        d: Definition,
        args: &[Term],
        locals: &Locals,
    ) -> Result<(Expr, usize)> {
        if args.len() < d.universes.len() {
            return Err(self.invalid("missing explicit universe arguments"));
        }
        let levels = args[..d.universes.len()]
            .iter()
            .map(|a| self.level(a, locals))
            .collect::<Result<Vec<_>>>()?;
        let mapping = d.universes.iter().cloned().zip(levels.clone()).collect();
        let ty = self.kernel(d.ty.instantiate(&mapping))?;
        self.kernel(Kernel::new().sort(&ty, &mut KernelContext::new()))?;
        Ok((
            Expr::Global(name, levels, Arc::new(ty), None),
            d.universes.len(),
        ))
    }
    pub(super) fn constructor_reference(
        &mut self,
        scope: &Scope,
        path: &PathExpression,
        args: &[Term],
        locals: &Locals,
    ) -> Result<Option<(Expr, usize)>> {
        if path.segments.len() < 2 {
            return Ok(None);
        }
        let mut prefix = path.clone();
        let name = prefix.segments.pop().unwrap().lexeme;
        let Ok((item, declaring)) = self.namespace.resolve(scope, &prefix) else {
            return Ok(None);
        };
        let Some((_, _, constructors)) = declaration(item) else {
            return Ok(None);
        };
        let id = self.family(&declaring, item)?;
        let c = constructors
            .iter()
            .find(|c| c.name.name == name)
            .ok_or_else(|| self.invalid("unknown inductive constructor"))?;
        if c.token_keyword_pub.is_none() && !scope.starts_with(&declaring) {
            return Err(error(
                ProofErrorKind::NameResolution,
                &self.subject,
                if matches!(item, Item::Prop(_)) {
                    "private proposition constructor"
                } else {
                    "private inductive constructor"
                },
            ));
        }
        let f = &self.families[&id];
        let ty =
            f.constructors.get(&name).cloned().ok_or_else(|| {
                self.invalid("constructor used before inductive checking completed")
            })?;
        let d = Definition {
            ty,
            body: None,
            universes: f.definition.universes.clone(),
            theorem: false,
        };
        Ok(Some(self.instantiate_definition(
            format!("{}::{name}", id.join("::")),
            d,
            args,
            locals,
        )?))
    }
}

impl Checker<'_> {
    pub(super) fn term_expected(
        &mut self,
        scope: &Scope,
        term: &Term,
        locals: &Locals,
        expected: Option<&Expr>,
    ) -> Result<Expr> {
        match ungroup(term) {
            Term::Unit if expected.is_some() => {
                let ty = self.kernel(Kernel::new().whnf(expected.unwrap()))?;
                if matches!(ty, Expr::Sort(_)) {
                    self.type_term(scope, term, locals)
                } else {
                    Ok(Expr::Tuple(vec![]))
                }
            }
            Term::Tuple(ts) if expected.is_some() => {
                let expected = self.kernel(Kernel::new().whnf(expected.unwrap()))?;
                if matches!(expected, Expr::Sort(_)) {
                    return self.type_term(scope, term, locals);
                }
                let Expr::Product(types) = expected else {
                    return Err(self.invalid("logical tuple requires a product type"));
                };
                if ts.len() != types.len() {
                    return Err(self.invalid("logical tuple arity mismatch"));
                }
                Ok(Expr::Tuple(
                    ts.iter()
                        .zip(types)
                        .map(|(t, ty)| self.term_expected(scope, t, locals, Some(&ty)))
                        .collect::<Result<_>>()?,
                ))
            }
            Term::Match(m) => self.match_term(scope, m, locals, expected),
            Term::Block(b) => self.block_expected(scope, b, locals, expected),
            _ => self.term(scope, term, locals),
        }
    }
    fn elimination(
        &self,
        scrutinee: Expr,
        motive: Expr,
        locals: &Locals,
    ) -> Result<kernel::Elimination> {
        let ty = self.kernel(Kernel::new().infer(&scrutinee, &mut locals.types.clone()))?;
        let ty = self.kernel(Kernel::new().whnf(&ty))?;
        let (head, _) = spine(&ty);
        let Expr::Global(name, levels, _, None) = head else {
            return Err(self.invalid("expected inductive scrutinee"));
        };
        let f = self
            .families
            .iter()
            .find(|(id, _)| id.join("::") == *name)
            .map(|(_, f)| f)
            .ok_or_else(|| self.invalid("unchecked elimination family"))?;
        let mapping = f
            .definition
            .universes
            .iter()
            .cloned()
            .zip(levels.clone())
            .collect();
        Ok(kernel::Elimination {
            family: Box::new(head.clone()),
            parameters: f.parameters,
            equality: equality_family(f),
            lean_k: None,
            lean_large_elimination: false,
            constructors: f
                .constructor_order
                .iter()
                .map(|n| {
                    let t = &f.constructors[n];
                    Ok((
                        format!("{name}::{n}"),
                        self.kernel(t.instantiate(&mapping))?,
                    ))
                })
                .collect::<Result<_>>()?,
            motive: Box::new(motive),
            scrutinee: Box::new(scrutinee),
            branches: vec![],
        })
    }
    pub(super) fn explicit_elimination(
        &mut self,
        scope: &Scope,
        args: &[Term],
        locals: &Locals,
    ) -> Result<Expr> {
        let [motive, scrutinee, branches @ ..] = args else {
            return Err(
                self.invalid("proof_eliminate expects motive, scrutinee and constructor branches")
            );
        };
        let motive = self.term(scope, motive, locals)?;
        let scrutinee = self.term(scope, scrutinee, locals)?;
        let mut e = self.elimination(scrutinee, motive, locals)?;
        e.branches = branches
            .iter()
            .map(|t| self.term(scope, t, locals))
            .collect::<Result<_>>()?;
        let result = Expr::Eliminate(Box::new(e));
        self.kernel(Kernel::new().infer(&result, &mut locals.types.clone()))?;
        Ok(result)
    }
    pub(super) fn match_term(
        &mut self,
        scope: &Scope,
        m: &neco_rs_parser::MatchExpression,
        locals: &Locals,
        expected: Option<&Expr>,
    ) -> Result<Expr> {
        let expected = expected.ok_or_else(|| {
            unsupported(
                &self.subject,
                "logical match requires an expected result type or explicit proof_eliminate motive",
            )
        })?;
        let scrutinee = self.term(scope, &m.scrutinee, locals)?;
        let ty = self.kernel(Kernel::new().infer(&scrutinee, &mut locals.types.clone()))?;
        let ty = self.kernel(Kernel::new().whnf(&ty))?;
        let (_, args) = spine(&ty);
        let v = self.fresh();
        let motive_body = if let Expr::Var(x) = &scrutinee {
            kernel::substitute(expected, *x, &Expr::Var(v))
        } else {
            expected.clone()
        };
        let motive = Expr::Lambda(v, Arc::new(ty.clone()), Arc::new(motive_body));
        let mut e = self.elimination(scrutinee, motive, locals)?;
        if args.len() != e.parameters {
            return Err(unsupported(
                &self.subject,
                "indexed match requires explicit proof_eliminate motive",
            ));
        }
        if m.arms.len() != e.constructors.len() {
            return Err(self.invalid("logical match must cover every constructor exactly once"));
        }
        for (name, ct) in &e.constructors {
            let mut found = None;
            for arm in &m.arms {
                let neco_rs_parser::Pattern::Constructor { path, subpatterns } = &arm.pattern
                else {
                    return Err(unsupported(
                        &self.subject,
                        "logical match requires constructor patterns",
                    ));
                };
                let mut prefix = path.clone();
                let Some(constructor) = prefix.segments.pop() else {
                    return Err(self.invalid("empty constructor pattern"));
                };
                let (item, declaring) = self.resolve(scope, &prefix)?;
                let Some((family, _, constructors)) = declaration(item) else {
                    return Err(self.invalid("non-inductive match constructor"));
                };
                let c = constructors
                    .iter()
                    .find(|c| c.name.name == constructor.lexeme)
                    .ok_or_else(|| self.invalid("unknown match constructor"))?;
                if c.token_keyword_pub.is_none() && !scope.starts_with(&declaring) {
                    return Err(error(
                        ProofErrorKind::NameResolution,
                        &self.subject,
                        "private inductive constructor",
                    ));
                }
                let n = format!(
                    "{}::{}",
                    qualified(&declaring, &family.name).join("::"),
                    constructor.lexeme
                );
                if n == *name {
                    if found.is_some() || arm.guard.is_some() {
                        return Err(self.invalid("duplicate or guarded logical branch"));
                    }
                    found = Some((subpatterns, &*arm.result));
                } else if !e.constructors.iter().any(|(expected, _)| *expected == n) {
                    return Err(self.invalid("foreign match constructor"));
                }
            }
            let (patterns, result) =
                found.ok_or_else(|| self.invalid("missing logical match constructor"))?;
            let mut ctor = Expr::Global(
                name.clone(),
                match &*e.family {
                    Expr::Global(_, ls, _, _) => ls.clone(),
                    _ => unreachable!(),
                },
                Arc::new(ct.clone()),
                None,
            );
            let mut ct = ct.clone();
            for arg in args.iter().take(e.parameters) {
                let Expr::Pi(v, _, b) = ct else {
                    return Err(self.invalid("constructor parameter missing"));
                };
                ct = kernel::substitute(&b, v, arg);
                ctor = kernel::apply(ctor, (*arg).clone());
            }
            let mut next = locals.clone();
            let mut binders = vec![];
            for pattern in patterns {
                let Expr::Pi(old, domain, rest) = ct else {
                    return Err(self.invalid("too many constructor patterns"));
                };
                let name = match pattern {
                    neco_rs_parser::Pattern::Bind(n) => n.as_str(),
                    neco_rs_parser::Pattern::Wildcard => "",
                    _ => {
                        return Err(unsupported(
                            &self.subject,
                            "nested logical patterns are unsupported",
                        ));
                    }
                };
                let (bound, id) = self.bind(&next, name, domain.as_ref().clone())?;
                next = bound;
                binders.push((id, Arc::unwrap_or_clone(domain)));
                ct = kernel::substitute(&rest, old, &Expr::Var(id));
                ctor = kernel::apply(ctor, Expr::Var(id));
            }
            if matches!(ct, Expr::Pi(..)) {
                return Err(self.invalid("missing constructor field patterns"));
            }
            let branch_expected = kernel::apply(e.motive.as_ref().clone(), ctor);
            let branch_expected = self.kernel(Kernel::new().whnf(&branch_expected))?;
            let mut body = self.term_expected(scope, result, &next, Some(&branch_expected))?;
            for (id, ty) in binders.into_iter().rev() {
                body = Expr::Lambda(id, Arc::new(ty), Arc::new(body));
            }
            e.branches.push(body);
        }
        let result = Expr::Eliminate(Box::new(e));
        self.kernel(Kernel::new().infer(&result, &mut locals.types.clone()))?;
        Ok(result)
    }
}
// Equality elimination into Type requires the checked two-index reflexive shape,
// not a name or a merely single-constructor proposition.
fn equality_family(f: &Family) -> bool {
    if f.parameters != 1 || f.constructors.len() != 1 {
        return false;
    }
    let Expr::Pi(a, sort, rest) = &f.definition.ty else {
        return false;
    };
    if !matches!(&**sort, Expr::Sort(Sort::Type(_))) {
        return false;
    }
    let Expr::Pi(_, x, rest) = &**rest else {
        return false;
    };
    let Expr::Pi(_, y, result) = &**rest else {
        return false;
    };
    if !matches!((&**x,&**y,&**result),(Expr::Var(x),Expr::Var(y),Expr::Sort(Sort::Prop)) if x==a&&y==a)
    {
        return false;
    }
    let ct = f.constructors.values().next().unwrap();
    let Expr::Pi(t, _, rest) = ct else {
        return false;
    };
    let Expr::Pi(v, domain, result) = &**rest else {
        return false;
    };
    let (_, args) = spine(result);
    matches!(&**domain,Expr::Var(x) if x==t)
        && matches!(args.as_slice(),[Expr::Var(x),Expr::Var(y),Expr::Var(z)] if x==t&&y==v&&z==v)
}
