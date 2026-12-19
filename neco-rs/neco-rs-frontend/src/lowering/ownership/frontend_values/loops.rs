//! Metadata-only CFG evidence. None is an absent normal edge, while Unknown is
//! an existing edge without proof. Widening never evaluates a scalar condition.
use super::*;

impl FrontendValue {
    pub(super) fn widen(&self, other: &Self) -> Self {
        use FrontendValue as V;
        match (self, other) {
            (V::Bottom, value) | (value, V::Bottom) => value.clone(),
            (left, right) if left == right => left.clone(),
            (V::Tuple(left), V::Tuple(right)) if left.len() == right.len() => {
                V::Tuple(left.iter().zip(right).map(|(l, r)| l.widen(r)).collect())
            }
            (V::Struct(left), V::Struct(right)) if left.keys().eq(right.keys()) => V::Struct(
                left.iter()
                    .map(|(n, l)| (n.clone(), l.widen(&right[n])))
                    .collect(),
            ),
            (V::Array(left), V::Array(right)) => {
                V::Array(left.merge(right, |l, r| Some(Box::new(l.widen(r)))))
            }
            (V::Rc(left), V::Rc(right)) => V::Rc(Box::new(left.widen(right))),
            (V::Variants(left), V::Variants(right)) => {
                let mut values = (**left).clone();
                for (tag, fields) in right.iter() {
                    if let Some(previous) = values.get(tag) {
                        if previous.len() != fields.len() {
                            return V::Unknown;
                        }
                        values.insert(
                            tag.clone(),
                            previous
                                .iter()
                                .zip(fields)
                                .map(|(l, r)| l.widen(r))
                                .collect(),
                        );
                    } else {
                        values.insert(tag.clone(), fields.clone());
                    }
                }
                V::Variants(values.into())
            }
            _ => V::Unknown,
        }
    }
}
#[derive(Default)]
struct Edges {
    backedges: Vec<Vec<FrontendValue>>,
    breaks: Option<FrontendValue>,
}
impl Edges {
    fn exit(&mut self, value: FrontendValue) {
        self.breaks = Some(match self.breaks.take() {
            Some(previous) => previous.widen(&value),
            None => value,
        });
    }
}
impl Checker<'_> {
    pub(super) fn frontend_normal_block(
        &self,
        block: &Block,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> Option<FrontendValue> {
        self.evidence_block(block, env, active, &mut Edges::default())
    }
    pub(super) fn frontend_normal_branch(
        &self,
        branch: &neco_rs_parser::IfStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> Option<FrontendValue> {
        self.evidence_branch(branch, env, active, &mut Edges::default())
    }
    pub(in super::super) fn loop_frontend_states(
        &self,
        loop_: &neco_rs_parser::LoopStatement,
        env: &Env,
    ) -> Vec<FrontendValue> {
        if loop_.parameters.is_empty() {
            return Vec::new();
        }
        let values = Values::from_bindings(env);
        let mut evaluation = Evaluation::default();
        loop {
            evaluation.begin_pass();
            let initial = self.frontend_loop_initial(loop_, &values, &mut evaluation);
            // Unknown cannot become more precise by joining a backedge.
            if initial.iter().all(|value| *value == FrontendValue::Unknown) {
                return initial;
            }
            let (states, _) = self.solve_frontend_loop(loop_, &values, &mut evaluation, initial);
            if !evaluation.changed {
                return states;
            }
        }
    }
    pub(super) fn frontend_loop(
        &self,
        loop_: &neco_rs_parser::LoopStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> (Vec<FrontendValue>, Option<FrontendValue>) {
        let initial = self.frontend_loop_initial(loop_, env, active);
        self.solve_frontend_loop(loop_, env, active, initial)
    }
    fn frontend_loop_initial(
        &self,
        loop_: &neco_rs_parser::LoopStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> Vec<FrontendValue> {
        loop_
            .parameters
            .iter()
            .map(|p| {
                self.constrain_frontend(
                    self.frontend_term(&p.initial, env, active),
                    &self.ty(&p.binder.ty).unwrap_or(Ty::Never),
                    &mut HashSet::new(),
                )
            })
            .collect()
    }
    fn solve_frontend_loop(
        &self,
        loop_: &neco_rs_parser::LoopStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
        mut states: Vec<FrontendValue>,
    ) -> (Vec<FrontendValue>, Option<FrontendValue>) {
        loop {
            let mut scoped = env.child();
            for (p, value) in loop_.parameters.iter().zip(&states) {
                scoped.bindings.insert(p.binder.name.clone(), value.clone());
            }
            let mut edges = Edges::default();
            self.evidence_block(&loop_.body, &scoped, active, &mut edges);
            let mut next = states.clone();
            for edge in edges.backedges {
                if edge.len() != next.len() {
                    next.fill(FrontendValue::Unknown);
                    break;
                }
                for ((state, value), parameter) in next.iter_mut().zip(edge).zip(&loop_.parameters)
                {
                    let value = self.constrain_frontend(
                        value,
                        &self.ty(&parameter.binder.ty).unwrap_or(Ty::Never),
                        &mut HashSet::new(),
                    );
                    *state = state.widen(&value);
                }
            }
            // Finite declared schemas bound field/variant nodes. Recursive
            // nominal boundaries remain unknown rather than growing paths.
            if next == states {
                return (states, edges.breaks);
            }
            states = next;
        }
    }
    fn evidence_term(
        &self,
        term: &Term,
        env: &Values<'_>,
        active: &mut Evaluation,
        edges: &mut Edges,
    ) -> Option<FrontendValue> {
        match super::super::super::ungroup(term) {
            Term::Application { callee, .. }
                if name(callee).is_some_and(|n| {
                    !self.state.statement_functions.contains_key(&n)
                        && matches!(
                            self.state.resolve_builtin_alias(&n),
                            "IO::sys_exit" | "IO::panic"
                        )
                }) =>
            {
                None
            }
            Term::Block(block) => self.evidence_block(block, env, active, edges),
            Term::If(branch) => self.evidence_branch(branch, env, active, edges),
            Term::Loop(loop_) => self.frontend_loop(loop_, env, active).1,
            Term::Match(match_) => {
                let scrutinee = self.evidence_term(&match_.scrutinee, env, active, edges)?;
                let mut result: Option<FrontendValue> = None;
                fn bind(
                    pattern: &Pattern,
                    value: FrontendValue,
                    env: &mut BTreeMap<String, FrontendValue>,
                ) -> bool {
                    match pattern {
                        Pattern::Bind(name) => {
                            env.insert(name.clone(), value);
                            true
                        }
                        Pattern::Constructor { path, subpatterns } => {
                            let fields = if let FrontendValue::Variants(variants) = value {
                                let key = super::super::super::simple_path_segments(path)
                                    .map(|p| p.join("::"));
                                let Some(fields) = key.and_then(|key| variants.get(&key)).cloned()
                                else {
                                    return false;
                                };
                                fields
                            } else {
                                vec![FrontendValue::Unknown; subpatterns.len()]
                            };
                            subpatterns.iter().zip(fields).all(|(p, v)| bind(p, v, env))
                        }
                        Pattern::Tuple(ps) => {
                            let vs = match value {
                                FrontendValue::Tuple(vs) => vs,
                                _ => vec![FrontendValue::Unknown; ps.len()],
                            };
                            ps.iter().zip(vs).all(|(p, v)| bind(p, v, env))
                        }
                        Pattern::Struct { fields, .. } => {
                            let vs = match value {
                                FrontendValue::Struct(vs) => vs,
                                _ => BTreeMap::new(),
                            };
                            fields
                                .iter()
                                .all(|(n, p)| bind(p, vs.get(n).cloned().unwrap_or_default(), env))
                        }
                        Pattern::Wildcard => true,
                    }
                }
                for arm in &match_.arms {
                    let mut scoped = env.child();
                    if !bind(&arm.pattern, scrutinee.clone(), &mut scoped.bindings) {
                        continue;
                    }
                    if let Some(value) = self.evidence_term(&arm.result, &scoped, active, edges) {
                        result = Some(match result {
                            Some(previous) => previous.widen(&value),
                            None => value,
                        });
                    }
                }
                result
            }
            Term::Tuple(fields) => fields
                .iter()
                .map(|field| self.evidence_term(field, env, active, edges))
                .collect::<Option<Vec<_>>>()
                .map(FrontendValue::Tuple),
            Term::StructLiteral { fields, .. } => fields
                .iter()
                .map(|field| {
                    Some((
                        field.name.clone(),
                        self.evidence_term(&field.value, env, active, edges)?,
                    ))
                })
                .collect::<Option<BTreeMap<_, _>>>()
                .map(FrontendValue::Struct),
            Term::Application { arguments, .. } => {
                for argument in arguments {
                    self.evidence_term(argument, env, active, edges)?;
                }
                Some(self.frontend_term(term, env, active))
            }
            // Scalar operations and calls are never executed. Static metadata
            // analysis of an argument is independent of its runtime value.
            _ => Some(self.frontend_term(term, env, active)),
        }
    }
    fn evidence_branch(
        &self,
        branch: &neco_rs_parser::IfStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
        edges: &mut Edges,
    ) -> Option<FrontendValue> {
        self.evidence_term(&branch.condition, env, active, edges)?;
        let literal = name(&branch.condition)
            .filter(|n| env.get(n).is_none() && !self.state.statement_functions.contains_key(n));
        if literal.as_deref() == Some("true") {
            return self.evidence_block(&branch.then_block, env, active, edges);
        }
        let no = |edges: &mut Edges, active: &mut Evaluation| match &branch.else_branch {
            Some(ElseBranch::Block(block)) => self.evidence_block(block, env, active, edges),
            Some(ElseBranch::If(branch)) => self.evidence_branch(branch, env, active, edges),
            None => Some(FrontendValue::Unknown),
        };
        if literal.as_deref() == Some("false") {
            return no(edges, active);
        }
        let yes = self.evidence_block(&branch.then_block, env, active, edges);
        let no = no(edges, active);
        match (yes, no) {
            (Some(left), Some(right)) => Some(left.widen(&right)),
            (left, None) => left,
            (None, right) => right,
        }
    }
    fn evidence_block(
        &self,
        block: &Block,
        env: &Values<'_>,
        active: &mut Evaluation,
        edges: &mut Edges,
    ) -> Option<FrontendValue> {
        let mut env = env.child();
        for statement in &block.statements {
            match statement {
                Statement::Return(value) => {
                    let value = self.evidence_term(value, &env, active, edges)?;
                    if let Some(returned) = active.returns.last_mut() {
                        *returned = Some(match returned.take() {
                            Some(previous) => previous.widen(&value),
                            None => value,
                        });
                    }
                    return None;
                }
                Statement::Break(value) => {
                    let value = match value {
                        Some(value) => self.evidence_term(value, &env, active, edges)?,
                        None => FrontendValue::Unknown,
                    };
                    edges.exit(value);
                    return None;
                }
                Statement::Continue(arguments) => {
                    let arguments =
                        super::super::super::normalize_numeric_literal_arguments(arguments);
                    let values = arguments
                        .iter()
                        .map(|arg| self.evidence_term(arg, &env, active, edges))
                        .collect::<Option<Vec<_>>>()?;
                    edges.backedges.push(values);
                    return None;
                }
                Statement::Let(binding) => {
                    let value = self.evidence_term(&binding.value, &env, active, edges)?;
                    Checker::frontend_bind(&binding.binder, value, &mut env.bindings);
                }
                Statement::If(branch) => {
                    self.evidence_branch(branch, &env, active, edges)?;
                }
                Statement::Loop(loop_) => {
                    self.frontend_loop(loop_, &env, active).1?;
                }
                Statement::Expression(term) => {
                    self.evidence_term(term, &env, active, edges)?;
                }
                Statement::Item(_) => return Some(FrontendValue::Unknown),
            }
        }
        match &block.tail {
            Some(tail) => self.evidence_term(tail, &env, active, edges),
            None => Some(FrontendValue::Unknown),
        }
    }
}
