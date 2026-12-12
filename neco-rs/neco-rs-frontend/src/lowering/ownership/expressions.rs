use super::patterns::{Cover, cover_pattern, ensure_unique_pattern_bindings};
use super::*;

impl Checker<'_> {
    pub(super) fn block(&mut self, b: &Block, env: &mut Env) -> Result<Ty> {
        let node = self
            .checked
            .as_mut()
            .map(|body| body.begin(CheckedNodeKind::Block(b.clone())));
        let saved_span = self.span.get();
        let result = self.block_inner(b, env);
        self.span.set(saved_span);
        if let Some(id) = node {
            self.checked
                .as_mut()
                .unwrap()
                .finish(id, result.as_ref().cloned().unwrap_or(Ty::Never));
        }
        result
    }
    fn block_inner(&mut self, b: &Block, env: &mut Env) -> Result<Ty> {
        let old = env.clone();
        let strict_reachability = self.has_return;
        let mut dead = false;
        for (index, s) in b.statements.iter().enumerate() {
            if dead && strict_reachability {
                return Err(err("unreachable statement after control transfer"));
            }
            self.position += 1;
            let first = self.checked.as_ref().map(|body| body.nodes.len());
            self.span
                .set(b.statement_spans.get(index).copied().flatten());
            dead |= self.statement(s, env)? == Ty::Never;
            if let (Some(first), Some(body)) = (first, &mut self.checked) {
                body.nodes[first].source_span = b.statement_spans.get(index).copied().flatten();
            }
        }
        if dead && b.tail.is_some() && strict_reachability {
            return Err(err("unreachable tail after control transfer"));
        }
        let result = if let Some(t) = &b.tail {
            self.expr(t, env)?
        } else {
            Ty::Unit
        };
        dead |= result == Ty::Never;
        if !dead {
            self.span.set(b.span.map(|s| neco_rs_parser::Span {
                start: s.end,
                end: s.end,
            }));
            self.no_live(env, &old)?
        }
        let after = env.clone();
        *env = old;
        for (n, b) in env.iter_mut() {
            if let Some(next) = after.get(n)
                && b.id == next.id
            {
                b.moved = next.moved.clone();
                b.trace = next.trace;
            } else if self.linear(&b.ty) {
                b.moved = Some(self.site());
            }
        }
        Ok(if dead { Ty::Never } else { result })
    }
    fn statement(&mut self, s: &Statement, env: &mut Env) -> Result<Ty> {
        let node = self
            .checked
            .as_mut()
            .map(|body| body.begin(CheckedNodeKind::Statement(s.clone())));
        let statement_span = self.span.get();
        // Ordinary statements inside an operand block keep their established
        // IO positions; its tail remains in the enclosing return expression.
        let return_operand = std::mem::replace(&mut self.return_operand, false);
        let result = self.statement_inner(s, env);
        self.return_operand = return_operand;
        self.span.set(statement_span);
        if let Some(id) = node {
            self.checked
                .as_mut()
                .unwrap()
                .finish(id, result.as_ref().cloned().unwrap_or(Ty::Never));
        }
        result
    }
    fn statement_inner(&mut self, s: &Statement, env: &mut Env) -> Result<Ty> {
        if self.guarding
            && matches!(
                s,
                Statement::Return(_) | Statement::Break(_) | Statement::Continue(_)
            )
        {
            return Err(err("match guard cannot escape control flow"));
        }
        match s {
            Statement::Let(b) => {
                if b.operator == neco_rs_parser::LetOperator::Equals
                    && crate::lowering::source_context::term_uses_io_builtin(
                        &b.value,
                        self.state,
                        &mut HashSet::new(),
                    )
                {
                    return Err(self.effect_error(
                        "EEFFECT001",
                        "IO expression must be bound with <-; memory operations do not hide argument effects",
                        b.value.source_span(),
                        self.direct_io_function(&b.value),
                    ));
                }
                if b.operator == neco_rs_parser::LetOperator::LeftArrow && !self.io && !self.ptx {
                    return Err(self.effect_error(
                        "EEFFECT002",
                        "<- requires IO or PTX",
                        b.value.source_span(),
                        None,
                    ));
                }

                let definition = (b.span.start.r + 1, b.span.start.c + 1);
                let t = self.expr(&b.value, env)?;
                let frontend = self.binding_frontend_value(&b.value, &t, env);
                if !b.inferred {
                    let annotation = self.local_annotation(&b.ty, env)?;
                    self.expect_at(&t, &annotation, b.value.source_span())
                        .map_err(|e| {
                            self.with_expected_label(e, &self.function, b.ty.source_span())
                        })?
                }
                if t == Ty::Never {
                    return Ok(t);
                }
                self.location = Some(definition);
                self.span.set(Some(b.span));
                self.bind_kind.set(
                    if matches!(
                        b.binder,
                        BindingPattern::Tuple(_) | BindingPattern::Struct { .. }
                    ) {
                        EventKind::Decompose
                    } else {
                        EventKind::Definition
                    },
                );
                self.binding_parent
                    .set(name(&b.value).and_then(|n| env.get(&n)).map(|b| b.trace));
                self.bind(&b.binder, t, env)?;
                self.binding_parent.set(None);
                self.bind_kind.set(EventKind::Definition);
                self.bind_frontend_value(&b.binder, frontend, env);
                Ok(Ty::Unit)
            }
            Statement::Expression(t) => {
                let span = t.source_span();
                let t = self.expr(t, env)?;
                self.discard(&t, span)?;
                Ok(t)
            }
            Statement::If(b) => {
                let t = self.branch(b, env)?;
                self.discard(&t, b.span)?;
                Ok(t)
            }
            Statement::Loop(l) => {
                let t = self.loop_expr(l, env)?;
                self.discard(&t, l.span)?;
                Ok(t)
            }
            Statement::Return(t) => {
                if self.ptx {
                    return Err(err("#return is not supported in PTX"));
                }
                let expected = self
                    .return_type
                    .clone()
                    .ok_or_else(|| err("return outside function"))?;
                self.return_operand = true;
                let edge = self.span.get();
                let ty = self.expr(t, env)?;
                self.expect_at(&ty, &expected, t.source_span())
                    .map_err(|e| {
                        let span = self
                            .state
                            .statement_functions
                            .get(&self.function)
                            .and_then(|f| f.result_ty.source_span());
                        self.with_expected_label(e, &self.function, span)
                    })?;
                if ty != Ty::Never {
                    self.span.set(edge);
                    self.no_live(env, &Env::new())?;
                }
                Ok(Ty::Never)
            }
            Statement::Break(t) => {
                let edge = self.span.get();
                let t = if let Some(t) = t {
                    self.expr(t, env)?
                } else {
                    Ty::Unit
                };
                let l = self.loops.last().ok_or_else(|| err("break outside loop"))?;
                self.span.set(edge);
                self.no_live(env, &l.outer)?;
                self.loops.last_mut().unwrap().breaks.push(t);
                Ok(Ty::Never)
            }
            Statement::Continue(args) => {
                let edge = self.span.get();
                let args = crate::lowering::normalize_numeric_literal_arguments(args);
                let ts = args
                    .iter()
                    .map(|a| self.expr(a, env))
                    .collect::<Result<Vec<_>>>()?;
                let l = self
                    .loops
                    .last()
                    .ok_or_else(|| err("continue outside loop"))?;
                self.expect(&Ty::Tuple(ts), &Ty::Tuple(l.parameters.clone()))?;
                self.span.set(edge);
                self.no_live(env, &l.outer)?;
                Ok(Ty::Never)
            }
            Statement::Item(_) => Err(err("local declarations unsupported")),
        }
    }
    fn branch(&mut self, b: &neco_rs_parser::IfStatement, env: &mut Env) -> Result<Ty> {
        let node = self
            .checked
            .as_mut()
            .map(|body| body.begin(CheckedNodeKind::Branch(b.clone())));
        let result = self.branch_inner(b, env);
        if let Some(id) = node {
            self.checked
                .as_mut()
                .unwrap()
                .finish(id, result.as_ref().cloned().unwrap_or(Ty::Never));
        }
        result
    }
    fn branch_inner(&mut self, b: &neco_rs_parser::IfStatement, env: &mut Env) -> Result<Ty> {
        let c = self.expr(&b.condition, env)?;
        self.expect_at(&c, &scalar("bool"), b.condition.source_span())?;
        let mut a = env.clone();
        let mut e = env.clone();
        let parent = self.frame.get();
        self.enter_frame("then (static path)", b.condition.source_span());
        let at = self.block(&b.then_block, &mut a)?;
        self.mark_branch(&mut a, b.then_block.span);
        self.frame.set(parent);
        self.enter_frame("else (static path)", b.condition.source_span());
        let et = match &b.else_branch {
            Some(ElseBranch::Block(b)) => self.block(b, &mut e)?,
            Some(ElseBranch::If(b)) => self.branch(b, &mut e)?,
            None => Ty::Unit,
        };
        let else_span = match &b.else_branch {
            Some(ElseBranch::Block(block)) => block.span,
            Some(ElseBranch::If(branch)) => branch.span,
            None => None,
        };
        self.mark_branch(&mut e, else_span);
        self.frame.set(parent);
        self.span.set(b.span);
        if at == Ty::Never {
            *env = e;
            return Ok(et);
        }
        if et == Ty::Never {
            *env = a;
            return Ok(at);
        }
        self.expect(&at, &et)?;
        self.merge(env, &a, &e)?;
        Ok(at)
    }
    fn loop_expr(&mut self, l: &neco_rs_parser::LoopStatement, env: &mut Env) -> Result<Ty> {
        let node = self
            .checked
            .as_mut()
            .map(|body| body.begin(CheckedNodeKind::Loop(l.clone())));
        let result = self.loop_expr_inner(l, env);
        if let Some(id) = node {
            self.checked
                .as_mut()
                .unwrap()
                .finish(id, result.as_ref().cloned().unwrap_or(Ty::Never));
        }
        result
    }
    fn loop_expr_inner(&mut self, l: &neco_rs_parser::LoopStatement, env: &mut Env) -> Result<Ty> {
        let frontend_states = self.loop_frontend_states(l, env);
        let mut params = vec![];
        for p in &l.parameters {
            let t = self.expr(&p.initial, env)?;
            self.expect_at(
                &t,
                &self.annotation_ty(&p.binder.ty)?,
                p.initial.source_span(),
            )
            .map_err(|e| self.with_expected_label(e, &self.function, p.binder.ty.source_span()))?;
            params.push(t)
        }
        let mut outer = env.clone();
        let mut body = outer.clone();
        for ((p, t), frontend) in l.parameters.iter().zip(&params).zip(frontend_states) {
            self.span.set(p.binder.span);
            self.bind_kind.set(EventKind::StateTransfer);
            self.binding_parent
                .set(name(&p.initial).and_then(|n| env.get(&n)).map(|b| b.trace));
            self.bind(
                &BindingPattern::Name(p.binder.name.clone()),
                t.clone(),
                &mut body,
            )?;
            self.binding_parent.set(None);
            body.get_mut(&p.binder.name).unwrap().frontend = frontend;
            outer.remove(&p.binder.name);
        }
        self.bind_kind.set(EventKind::Definition);
        self.loops.push(Loop {
            span: l.span,
            outer,
            parameters: params,
            breaks: vec![],
        });
        let parent = self.frame.get();
        self.enter_frame("loop (one static iteration; backedge not expanded)", l.span);
        let t = self.block(&l.body, &mut body)?;
        self.span.set(l.body.span.map(|s| neco_rs_parser::Span {
            start: s.end,
            end: s.end,
        }));
        if t != Ty::Never {
            self.no_live(&body, &self.loops.last().unwrap().outer)?
        }
        self.frame.set(parent);
        let c = self.loops.pop().unwrap();
        let Some(result) = c.breaks.first().cloned() else {
            return Ok(Ty::Never);
        };
        for t in c.breaks {
            self.expect(&t, &result)?
        }
        Ok(result)
    }
    pub(super) fn expr(&mut self, t: &Term, env: &mut Env) -> Result<Ty> {
        // Legacy runtime lookup gives lexical bindings precedence over bool
        // names. Keep the existing checker result, but do not publish a literal
        // constant for a shadowed checked path.
        let shadowed_bool = matches!(crate::lowering::ungroup(t), Term::Path(path)
            if path.segments.len() == 1 && matches!(path.segments[0].lexeme.as_str(), "true" | "false")
                && env.contains_key(&path.segments[0].lexeme));
        let node = self
            .checked
            .as_mut()
            .map(|body| body.begin(CheckedNodeKind::Expression(t.clone())));
        let saved_span = self.span.get();
        self.span.set(t.source_span());
        let result = self.expr_inner(t, env);
        self.span.set(saved_span);
        let result = if self.guarding && result.as_ref().is_ok_and(|t| self.linear(t)) {
            Err(err("match guard cannot use Linear values"))
        } else if self.guarding && result.as_ref().is_ok_and(|t| *t == Ty::Never) {
            Err(err(
                "match guard cannot return Never or escape control flow",
            ))
        } else {
            result
        };
        if let Some(id) = node {
            // A pattern-bound constructor is frontend data even when no
            // runtime binding exists for its erased source binder.
            if matches!(result, Ok(Ty::Kind(_)))
                && matches!(crate::lowering::ungroup(t), Term::Path(_))
                && self.checked.as_ref().unwrap().nodes[id.0]
                    .type_arguments
                    .is_empty()
                && self.checked.as_ref().unwrap().nodes[id.0].call.is_none()
                && let FrontendValue::Type(value) = self.frontend_value(t, env)
            {
                self.checked
                    .as_mut()
                    .unwrap()
                    .type_argument(value, t.source_span());
            }
            self.checked
                .as_mut()
                .unwrap()
                .finish(id, result.as_ref().cloned().unwrap_or(Ty::Never));
            if shadowed_bool {
                self.checked.as_mut().unwrap().nodes[id.0].constant = None;
            }
        }
        result
    }
    fn expr_inner(&mut self, t: &Term, env: &mut Env) -> Result<Ty> {
        self.position += 1;
        if let Term::Path(p) = crate::lowering::ungroup(t)
            && let Some(token) = p.segments.first()
        {
            self.location = Some((token.span.start.r + 1, token.span.start.c + 1));
        }
        match crate::lowering::ungroup(t) {
            Term::Unit => Ok(Ty::Unit),
            Term::Tuple(ts) => Ok(Ty::Tuple(
                ts.iter()
                    .map(|t| self.expr(t, env))
                    .collect::<Result<_>>()?,
            )),
            Term::Path(_) => {
                let n = name(t).unwrap();
                if matches!(
                    n.as_str(),
                    "true" | "false" | "@builtin:true" | "@builtin:false"
                ) {
                    return Ok(scalar("bool"));
                }
                if env.contains_key(&n) {
                    return self.consume(&n, env);
                }
                if self.state.resolve_builtin_alias(&n) == "@builtin:never" {
                    if let Some(body) = &mut self.checked {
                        body.type_argument(Ty::Never, t.source_span());
                    }
                    return Ok(Ty::Type);
                }
                if self.state.static_bindings.contains(&n) {
                    return Ok(scalar("StaticBytes"));
                }
                if self.ptx && crate::core_ir::ptx::thread_index(&n) {
                    return Ok(scalar("i32"));
                }
                if matches!(n.as_str(), "IO::stdin" | "IO::stdout" | "IO::stderr") {
                    if self.return_operand {
                        return Err(self.effect_error(
                            "EEFFECT001",
                            "return operand IO must be bound with <-",
                            t.source_span(),
                            None,
                        ));
                    }
                    if !self.io {
                        return Err(self.effect_error(
                            "EEFFECT002",
                            "standard descriptor requires IO",
                            t.source_span(),
                            None,
                        ));
                    }
                    return Ok(scalar("StandardDescriptor"));
                }
                if matches!(
                    self.state.resolve_builtin_alias(&n),
                    "IO::cu_ctx_synchronize" | "IO::cu_ctx_get_device"
                ) {
                    return self.call(&n, &[], env);
                }
                if self.state.statement_functions.contains_key(&n)
                    || self.state.constructors.contains_key(&n)
                {
                    return self.call(&n, &[], env);
                }
                if !self.ptx
                    && !self.state.structs.contains_key(&n)
                    && !self.state.constructors.values().any(|c| c.type_name == n)
                    && matches!(self.state.resolve_builtin_alias(&n), "Rc" | "LeakBox")
                {
                    let identity = if self.state.resolve_builtin_alias(&n) == "Rc" {
                        TypeConstructor::Rc
                    } else {
                        TypeConstructor::LeakBox
                    };
                    let kind = self.constructor_kind(&identity)?;
                    if let Some(body) = &mut self.checked {
                        body.type_argument(Ty::Constructor(identity), t.source_span());
                    }
                    return Ok(Ty::Kind(kind));
                }
                if !self.ptx
                    && let Some((_, types)) = self.state.traits
                    && let Some(identity) = types.type_constructor(&n)
                {
                    let kind = self.constructor_kind(&identity)?;
                    if let Some(body) = &mut self.checked {
                        body.type_argument(Ty::Constructor(identity), t.source_span());
                    }
                    return Ok(Ty::Kind(kind));
                }
                Err(Error::Diagnostic(Box::new(self.diagnostic(
                    "ENAME001",
                    format!("ownership: unknown value `{n}`"),
                    t.source_span(),
                ))))
            }
            Term::IntegerLiteral(s) => {
                for suffix in ["i32", "i64", "u32", "u64", "f32", "u8"] {
                    if s.ends_with(suffix) {
                        return self.numeric(t, suffix);
                    }
                }
                Err(err("literal requires numeric suffix"))
            }
            Term::StringLiteral(_) => Ok(scalar("StaticBytes")),
            Term::CharLiteral(_) => Ok(scalar("u8")),
            Term::Application { callee, arguments } => {
                if crate::lowering::source_syntax::is_type_universe_annotation(t) {
                    let value = self.ty(t)?;
                    let level = match &value {
                        Ty::Type => 0,
                        Ty::Kind(crate::lowering::source_types::FrontendKind::Universe(level)) => {
                            *level
                        }
                        _ => unreachable!(),
                    };
                    if let Some(body) = &mut self.checked {
                        body.type_argument(value, t.source_span());
                    }
                    return Ok(Ty::Kind(
                        crate::lowering::source_types::FrontendKind::successor(level)?,
                    ));
                }
                if let Term::IntegerLiteral(_) = callee.as_ref()
                    && arguments.len() == 1
                {
                    return self.numeric(
                        t,
                        &name(&arguments[0]).ok_or_else(|| err("invalid literal suffix"))?,
                    );
                }
                let n = name(callee)
                    .ok_or_else(|| err("callee must be a declared function/builtin"))?;
                self.call(
                    &n,
                    &crate::lowering::normalize_numeric_literal_arguments(arguments),
                    env,
                )
            }
            Term::Block(b) => self.block(b, env),
            Term::If(b) => self.branch(b, env),
            Term::Loop(l) => self.loop_expr(l, env),
            Term::StructLiteral { path, fields } => {
                let n = name(&Term::Path(path.clone())).unwrap();
                let s = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct"))?;
                if s.is_rc {
                    return Err(err(
                        "legacy struct(rc) construction is unavailable; use explicit Rc",
                    ));
                }
                if fields.len() != s.fields.len() {
                    return Err(err("struct fields mismatch"));
                }
                let mut seen = HashSet::new();
                for f in fields {
                    self.member(&n, &f.name)?;
                    if !seen.insert(&f.name) {
                        return Err(err("duplicate field"));
                    }
                    let field = s
                        .fields
                        .iter()
                        .find(|x| x.name == f.name)
                        .ok_or_else(|| err("unknown field"))?;
                    let expected = self.member_ty(&field.ty, &n, None)?;
                    let actual = self.expr(&f.value, env)?;
                    self.expect_at(&actual, &expected, f.value.source_span())?;
                }
                Ok(Ty::Named(n, vec![]))
            }
            Term::FieldAccess { receiver, field } => {
                let Ty::Named(n, _) = self.expr(receiver, env)? else {
                    return Err(err("projection requires a struct"));
                };
                self.member(&n, field)?;
                let s = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct"))?;
                for f in &s.fields {
                    if f.name != *field {
                        self.discard(&self.member_ty(&f.ty, &n, None)?, None)?
                    }
                }
                let field = s
                    .fields
                    .iter()
                    .find(|f| f.name == *field)
                    .ok_or_else(|| err("unknown field"))?;
                self.member_ty(&field.ty, &n, None)
            }
            Term::Match(m) => {
                let frontend = self.frontend_value(&m.scrutinee, env);
                let ty = self.expr(&m.scrutinee, env)?;
                let source_parent = name(&m.scrutinee)
                    .and_then(|n| env.get(&n))
                    .map(|b| b.trace);
                let mut branches = vec![];
                let mut matrix = vec![];
                let mut redundant = false;
                let mut guards = vec![];

                let parent_frame = self.frame.get();
                for (arm_index, arm) in m.arms.iter().enumerate() {
                    self.frame.set(parent_frame);
                    self.enter_frame(
                        &format!(
                            "constructor arm {} (static path): {:?}",
                            arm_index + 1,
                            arm.pattern
                        ),
                        arm.span,
                    );
                    self.span.set(arm.span);
                    self.bind_kind.set(EventKind::Decompose);
                    ensure_unique_pattern_bindings(&arm.pattern, &mut HashSet::new())?;
                    let pattern = match self.state.traits {
                        Some((_, types)) => types.normalize_pattern(&arm.pattern)?,
                        None => arm.pattern.clone(),
                    };
                    let cover = cover_pattern(&pattern);
                    let mut b = env.clone();
                    self.binding_parent.set(source_parent);
                    self.pattern(&pattern, &ty, &mut b)?;
                    self.binding_parent.set(None);
                    self.bind_kind.set(EventKind::Definition);
                    redundant |= !self.pattern_useful(
                        &matrix,
                        std::slice::from_ref(&cover),
                        std::slice::from_ref(&ty),
                    )?;
                    self.bind_pattern_frontend(&pattern, frontend.clone(), &mut b);
                    let guard_id = if let Some(guard) = &arm.guard {
                        let mut guard_env = b.clone();
                        for binding in guard_env.values_mut() {
                            if self.linear(&binding.ty) {
                                binding.moved = Some("unavailable in match guard".into());
                            }
                        }
                        let previous_io = self.io;
                        let previous_guarding = self.guarding;
                        self.guarding = true;
                        self.io = false;
                        let start = self.checked.as_ref().map(|body| body.nodes.len());
                        let result = self.expr(guard, &mut guard_env);
                        self.io = previous_io;
                        self.guarding = previous_guarding;
                        self.expect(&result?, &scalar("bool"))?;
                        if let (Some(start), Some(body)) = (start, &self.checked)
                            && body.nodes[start..].iter().any(|node| {
                                node.ty == Ty::Never
                                    || matches!(
                                        node.kind,
                                        CheckedNodeKind::Statement(
                                            Statement::Return(_)
                                                | Statement::Break(_)
                                                | Statement::Continue(_)
                                        )
                                    )
                            })
                        {
                            return Err(err(
                                "match guard cannot escape control flow or return Never",
                            ));
                        }
                        self.checked.as_mut().map(|body| {
                            let id = body.detach_guard();
                            body.guard_copy_bindings.insert(
                                id,
                                guard_env
                                    .iter()
                                    .filter(|(_, binding)| binding.moved.is_none())
                                    .map(|(name, _)| name.clone())
                                    .collect(),
                            );
                            id
                        })
                    } else {
                        matrix.push(vec![cover]);
                        None
                    };
                    guards.push(guard_id);
                    let t = self.expr(&arm.result, &mut b)?;
                    if t != Ty::Never {
                        self.no_live(&b, env)?;
                        self.span.set(arm.span);
                        self.mark_branch(&mut b, arm.span);
                        branches.push((b, t));
                    }
                }
                self.frame.set(parent_frame);
                self.span.set(m.span);
                if let Some(body) = &mut self.checked {
                    body.match_guards(guards);
                }
                if redundant {
                    return Err(err("unreachable match arm after unguarded patterns"));
                }
                if self.pattern_useful(&matrix, &[Cover::Wild], std::slice::from_ref(&ty))? {
                    return Err(err("nonexhaustive match loses owner"));
                }
                let Some((first, result)) = branches.first() else {
                    return Ok(Ty::Never);
                };
                for (other, t) in &branches {
                    self.expect(t, result)?;
                    let mut e = env.clone();
                    self.merge(&mut e, first, other)?
                }
                for (n, b) in env.iter_mut() {
                    b.moved = first[n].moved.clone();
                    b.trace = first[n].trace;
                }
                Ok(result.clone())
            }
            _ => Err(err(
                "references, strings, proof captures and methods are unavailable in owned units",
            )),
        }
    }
}
