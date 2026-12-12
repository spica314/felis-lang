use super::*;

#[derive(Clone)]
pub(super) enum Cover {
    Wild,
    Case(String, Vec<Cover>),
}
pub(super) fn cover_pattern(p: &Pattern) -> Cover {
    match p {
        Pattern::Bind(_) | Pattern::Wildcard => Cover::Wild,
        Pattern::Constructor { path, subpatterns } => Cover::Case(
            name(&Term::Path(path.clone())).unwrap(),
            subpatterns.iter().map(cover_pattern).collect(),
        ),
        Pattern::Tuple(fields) => {
            Cover::Case("$tuple".into(), fields.iter().map(cover_pattern).collect())
        }
        Pattern::Struct { path, fields } => {
            // Named fields are sorted in the same order as coverage signatures.
            let mut fields = fields.iter().collect::<Vec<_>>();
            fields.sort_by_key(|(n, _)| n);
            Cover::Case(
                name(&Term::Path(path.clone())).unwrap(),
                fields.iter().map(|(_, p)| cover_pattern(p)).collect(),
            )
        }
    }
}
pub(super) fn ensure_unique_pattern_bindings(
    p: &Pattern,
    seen: &mut HashSet<String>,
) -> Result<()> {
    match p {
        Pattern::Bind(n) if !seen.insert(n.clone()) => {
            return Err(err("duplicate pattern binding"));
        }
        Pattern::Tuple(ps)
        | Pattern::Constructor {
            subpatterns: ps, ..
        } => {
            for p in ps {
                ensure_unique_pattern_bindings(p, seen)?;
            }
        }
        Pattern::Struct { fields, .. } => {
            for (_, p) in fields {
                ensure_unique_pattern_bindings(p, seen)?;
            }
        }
        _ => (),
    }
    Ok(())
}

impl Checker<'_> {
    // Specialize only constructors appearing in the finite source matrix.
    // A column without constructor tests uses the default matrix, so recursive
    // declarations never require enumerating arbitrary runtime value depth.
    fn pattern_cases(&self, ty: &Ty) -> Result<Vec<(String, Vec<Ty>)>> {
        Ok(match ty {
            Ty::Unit => vec![("$tuple".into(), vec![])],
            Ty::Tuple(ts) => vec![("$tuple".into(), ts.clone())],
            Ty::Named(n, _) if self.state.structs.contains_key(n) => {
                let mut fs = self.state.structs[n].fields.iter().collect::<Vec<_>>();
                fs.sort_by_key(|f| &f.name);
                vec![(
                    n.clone(),
                    fs.iter()
                        .map(|f| self.member_ty(&f.ty, n, None))
                        .collect::<Result<_>>()?,
                )]
            }
            Ty::Named(n, args) => {
                let mut cases = vec![];
                for (key, c) in self
                    .state
                    .constructors
                    .iter()
                    .filter(|(_, c)| c.type_name == *n)
                {
                    let mut types = vec![];
                    let mut subst = HashMap::new();
                    let mut args = args.iter();
                    for param in &c.parameters {
                        let t = self.parse_member_type(&param.ty, &c.type_name, c.span)?;
                        if matches!(t, Ty::Type | Ty::Kind(_)) {
                            if let (Some(n), Some(a)) = (&param.name, args.next()) {
                                subst.insert(n.clone(), a.clone());
                            }
                            types.push(t);
                        } else {
                            types.push(substitute(&t, &subst));
                        }
                    }
                    cases.push((key.clone(), types));
                }
                cases.sort_by(|a, b| a.0.cmp(&b.0));
                cases
            }
            _ => vec![],
        })
    }
    pub(super) fn pattern_useful(
        &self,
        matrix: &[Vec<Cover>],
        row: &[Cover],
        types: &[Ty],
    ) -> Result<bool> {
        if row.is_empty() {
            return Ok(matrix.is_empty());
        }
        if matrix
            .iter()
            .any(|r| r.iter().all(|p| matches!(p, Cover::Wild)))
        {
            return Ok(false);
        }
        let specialize = |key: &str, count: usize| -> Vec<Vec<Cover>> {
            matrix
                .iter()
                .filter_map(|r| {
                    let mut head = match &r[0] {
                        Cover::Wild => vec![Cover::Wild; count],
                        Cover::Case(k, fs) if k == key => fs.clone(),
                        _ => return None,
                    };
                    head.extend_from_slice(&r[1..]);
                    Some(head)
                })
                .collect()
        };
        let cases = self.pattern_cases(&types[0])?;
        match &row[0] {
            Cover::Case(key, fields) => {
                let (_, ts) = cases
                    .iter()
                    .find(|(k, _)| k == key)
                    .ok_or_else(|| err("pattern coverage type mismatch"))?;
                let mut next = fields.clone();
                next.extend_from_slice(&row[1..]);
                let mut tys = ts.clone();
                tys.extend_from_slice(&types[1..]);
                self.pattern_useful(&specialize(key, fields.len()), &next, &tys)
            }
            Cover::Wild
                if !cases.is_empty() && matrix.iter().any(|r| matches!(r[0], Cover::Case(..))) =>
            {
                for (key, ts) in cases {
                    let mut next = vec![Cover::Wild; ts.len()];
                    next.extend_from_slice(&row[1..]);
                    let mut tys = ts.clone();
                    tys.extend_from_slice(&types[1..]);
                    if self.pattern_useful(&specialize(&key, ts.len()), &next, &tys)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Cover::Wild => {
                let default = matrix
                    .iter()
                    .filter(|r| matches!(r[0], Cover::Wild))
                    .map(|r| r[1..].to_vec())
                    .collect::<Vec<_>>();
                self.pattern_useful(&default, &row[1..], &types[1..])
            }
        }
    }
    pub(super) fn guard_captures(&self, helper: &str, visited: &mut HashSet<String>) -> Result<()> {
        if !visited.insert(helper.into()) {
            return Ok(());
        }
        // Reuse source checking but collect transitive calls in this finite
        // visited set, rather than recursively starting another guard audit.
        let function = self
            .state
            .statement_functions
            .get(helper)
            .ok_or_else(|| err("unknown guard helper"))?;
        let body = check_function(self.state, helper, function, true, false)?.unwrap();
        for node in &body.nodes {
            if let Some(SourceCall::Function(callee)) = &node.call {
                if self
                    .state
                    .capture_names
                    .iter()
                    .any(|(capture, _)| capture == callee)
                    && self.linear(&node.ty)
                {
                    return Err(err("match guard helper cannot access a Linear capture"));
                }
                self.guard_captures(callee, visited)?;
            }
        }
        Ok(())
    }
    pub(super) fn pattern(&self, p: &Pattern, t: &Ty, env: &mut Env) -> Result<()> {
        match p {
            Pattern::Tuple(patterns) => {
                let types = match t {
                    Ty::Tuple(types) => types.as_slice(),
                    Ty::Unit if patterns.is_empty() => &[],
                    _ => return Err(err("tuple pattern type mismatch")),
                };
                if patterns.len() != types.len() {
                    return Err(err("tuple pattern arity"));
                }
                for (p, t) in patterns.iter().zip(types) {
                    self.pattern(p, t, env)?;
                }
                Ok(())
            }
            Pattern::Struct { path, fields } => {
                let key = name(&Term::Path(path.clone())).unwrap();
                let Ty::Named(n, args) = t else {
                    return Err(err("struct pattern type mismatch"));
                };
                if *n != key || !args.is_empty() {
                    return Err(err("struct pattern identity mismatch"));
                }
                let signature = self
                    .state
                    .structs
                    .get(n)
                    .ok_or_else(|| err("unknown struct pattern"))?;
                if signature.fields.len() != fields.len() {
                    return Err(err("struct pattern must decompose every field"));
                }
                let mut names = HashSet::new();
                for (name, p) in fields {
                    self.member(n, name)?;
                    if !names.insert(name) {
                        return Err(err("duplicate struct pattern field"));
                    }
                    let f = signature
                        .fields
                        .iter()
                        .find(|f| f.name == *name)
                        .ok_or_else(|| err("unknown struct pattern field"))?;
                    self.pattern(p, &self.member_ty(&f.ty, n, None)?, env)?;
                }
                Ok(())
            }
            Pattern::Wildcard => self.discard(t, None),
            Pattern::Bind(n) => self.bind(&BindingPattern::Name(n.clone()), t.clone(), env),
            Pattern::Constructor { path, subpatterns } => {
                let key = name(&Term::Path(path.clone())).unwrap();
                let c = self
                    .state
                    .constructors
                    .get(&key)
                    .ok_or_else(|| err("unknown constructor"))?;
                self.member(&c.type_name, &c.constructor_name)?;
                let Ty::Named(n, args) = t else {
                    return Err(err("constructor type mismatch"));
                };
                if *n != c.type_name || subpatterns.len() != c.parameters.len() {
                    return Err(err("constructor pattern mismatch"));
                }
                let mut subst = HashMap::new();
                let mut types = args.iter();
                for (p, param) in subpatterns.iter().zip(&c.parameters) {
                    let ty = self.parse_member_type(&param.ty, &c.type_name, c.span)?;
                    if matches!(ty, Ty::Type | Ty::Kind(_)) {
                        let argument = types
                            .next()
                            .ok_or_else(|| err("missing type argument"))?
                            .clone();
                        if let Some(n) = &param.name {
                            subst.insert(n.clone(), argument.clone());
                        }
                        self.pattern(p, &ty, env)?;
                        if let Pattern::Bind(name) = p {
                            self.bind_frontend_value(
                                &BindingPattern::Name(name.clone()),
                                FrontendValue::Type(argument),
                                env,
                            );
                        }
                    } else {
                        self.pattern(p, &substitute(&ty, &subst), env)?
                    }
                }
                Ok(())
            }
        }
    }
}
