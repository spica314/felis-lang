use super::*;

impl Checker<'_> {
    pub(super) fn call(&mut self, n: &str, args: &[Term], env: &mut Env) -> Result<Ty> {
        if let Some(local) = n.strip_prefix("@local:") {
            let binding = env.get(local).ok_or_else(|| {
                err(format!(
                    "missing lexical call binding `{local}` at {}",
                    self.site()
                ))
            })?;
            return Err(err(format!(
                "local binding `{local}` defined at {} hides a function/builtin and is not callable at {}",
                binding.definition,
                self.site()
            )));
        }
        // Check the resolved call after lexical value/call classification, so
        // a local Copy value shadowing an IO function is still returnable.
        if self.return_operand
            && self
                .state
                .statement_functions
                .get(n)
                .map(|f| f.effect.as_deref() == Some("IO"))
                .unwrap_or_else(|| self.state.resolve_builtin_alias(n).starts_with("IO::"))
        {
            return Err(self.effect_error(
                "EEFFECT001",
                "return operand IO must be bound with <-",
                self.span.get(),
                Some(n),
            ));
        }
        let snapshot = self.checked.as_ref().map(|_| {
            env.iter()
                .filter(|(name, _)| {
                    self.state
                        .capture_names
                        .iter()
                        .any(|(capture, _)| capture == *name)
                })
                .map(|(n, b)| {
                    (
                        n.clone(),
                        self.constrain_frontend(b.frontend.clone(), &b.ty, &mut HashSet::new()),
                    )
                })
                .collect()
        });
        if let Some(body) = &mut self.checked {
            body.capture_snapshot(
                snapshot.unwrap(),
                env.iter()
                    .filter(|(name, _)| {
                        self.state
                            .capture_names
                            .iter()
                            .any(|(capture, _)| capture == *name)
                    })
                    .map(|(n, b)| (n.clone(), b.definition.clone()))
                    .collect(),
            );
            body.call(if self.state.statement_functions.contains_key(n) {
                SourceCall::Function(n.into())
            } else if self.state.constructors.contains_key(n) {
                SourceCall::Constructor(n.into())
            } else {
                SourceCall::Builtin(self.state.resolve_builtin_alias(n).into())
            });
        }
        if let Some(f) = self.state.statement_functions.get(n) {
            if self.guarding && self.scan_guard_calls {
                self.guard_captures(n, &mut HashSet::new())?;
            }
            let arguments = f
                .parameters
                .iter()
                .zip(args)
                .filter(|(p, _)| !crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty))
                .map(|(p, a)| {
                    if self.ty(&p.ty).is_ok_and(|ty| {
                        (matches!(&ty, Ty::Array(_, _))
                            || matches!(&ty, Ty::Named(name, _) if name == "Rc"))
                            && self.needs_metadata(&ty, &mut HashSet::new())
                    }) {
                        self.frontend_value(a, env)
                    } else {
                        FrontendValue::Unknown
                    }
                })
                .collect();
            if let Some(body) = &mut self.checked {
                body.argument_snapshot(arguments);
            }
            if args.len() != f.parameters.len() {
                return Err(self.argument_count_error(n, f, args.len()));
            }
            if f.effect.as_deref() == Some("PTX") && !self.ptx {
                return Err(self.effect_error(
                    "ETARGET001",
                    "PTX helper cannot be called on host",
                    self.span.get(),
                    Some(n),
                ));
            }
            if f.effect.as_deref() == Some("IO") && !self.io {
                return Err(self.effect_error(
                    "EEFFECT002",
                    "IO argument/call in a value function",
                    self.span.get(),
                    Some(n),
                ));
            }
            let mut subst = HashMap::new();
            let dependencies = self.dependent_signature(n, f)?;
            let mut nonreturning_argument = false;
            for (index, (p, a)) in f.parameters.iter().zip(args).enumerate() {
                let expected = substitute(&self.parse_callee_annotation(&p.ty, n)?, &subst);
                if matches!(expected, Ty::Type | Ty::Kind(_)) {
                    let argument = if let Ty::Kind(arity) = &expected {
                        self.constructor_argument(a, arity.clone(), env)
                    } else {
                        self.value_type_argument(a, env)
                    }
                    .map_err(|error| self.type_argument_error(error, a, &expected, n, p))?;
                    if let Some(body) = &mut self.checked {
                        body.type_argument(argument.clone(), a.source_span());
                    }
                    subst.insert(p.name.clone(), argument);
                } else {
                    let frontend = self.frontend_value(a, env);
                    let actual = self.expr(a, env)?;
                    nonreturning_argument |= actual == Ty::Never;
                    self.expect_at(&actual, &expected, a.source_span())
                        .map_err(|e| self.with_expected_label(e, n, p.ty.source_span()))?;
                    for (key, parameter, fields) in &dependencies {
                        if *parameter == index {
                            let FrontendValue::Type(ty) =
                                Self::frontend_projection(frontend.clone(), fields)
                            else {
                                return Err(err(
                                    "dependent argument requires static frontend field evidence",
                                ));
                            };
                            subst.insert(key.clone(), ty);
                        }
                    }
                }
            }
            for (key, _, _) in &dependencies {
                let ty = subst
                    .get(key)
                    .ok_or_else(|| err("missing dependent argument field evidence"))?
                    .clone();
                if let Some(body) = &mut self.checked {
                    body.type_argument(ty, None);
                }
            }
            if let Some((traits, types)) = self.state.traits {
                traits.check_call(&self.function, n, &subst, types)?;
            }
            for parameter in self.signature_constraints(n, f)? {
                let t = subst
                    .get(&parameter)
                    .ok_or_else(|| err("missing scalar element type argument"))?;
                if !matches!(t,Ty::Scalar(n) if matches!(n.as_str(),"i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                    && !matches!(t,Ty::Named(n, args) if matches!(n.as_str(), "LeakBox" | "Rc") && args.len() == 1 && !self.ptx)
                    && !matches!(t,Ty::Named(n,_) if self.scalar_parameters.contains(n))
                {
                    return Err(err("unsupported array element type argument"));
                }
            }
            let result = substitute(&self.parse_callee_annotation(&f.result_ty, n)?, &subst);
            if result == Ty::Never && !nonreturning_argument {
                // Ordinary calls transfer their explicit arguments only. They
                // cannot silently abandon caller-owned linear values.
                self.no_live(env, &Env::new())?;
            }
            return Ok(if nonreturning_argument {
                Ty::Never
            } else {
                result
            });
        }
        if let Some(c) = self.state.constructors.get(n) {
            self.member(&c.type_name, &c.constructor_name)?;
            if c.is_rc {
                return Err(err(
                    "legacy type(rc) construction is unavailable; use explicit Rc",
                ));
            }
            if args.len() != c.parameters.len() {
                return Err(self.constructor_count_error(c, args.len()));
            }
            let mut subst = HashMap::new();
            let mut types = vec![];
            for (p, a) in c.parameters.iter().zip(args) {
                let ty = substitute(
                    &self.parse_member_type(&p.ty, &c.type_name, c.span)?,
                    &subst,
                );
                if matches!(ty, Ty::Type | Ty::Kind(_)) {
                    let t = match &ty {
                        Ty::Kind(kind) => self.constructor_argument(a, kind.clone(), env),
                        _ => self.value_type_argument(a, env),
                    }
                    .map_err(|e| self.constructor_parameter_error(e, c, p, a, &ty))?;
                    if let Some(body) = &mut self.checked {
                        body.type_argument(t.clone(), a.source_span());
                    }
                    types.push(t.clone());
                    if let Some(n) = &p.name {
                        subst.insert(n.clone(), t);
                    }
                } else {
                    let actual = self.expr(a, env)?;
                    self.expect_at(&actual, &ty, a.source_span())
                        .map_err(|e| self.constructor_parameter_error(e, c, p, a, &ty))?
                }
            }
            return Ok(Ty::Named(c.type_name.clone(), types));
        }
        let id = self.state.resolve_builtin_alias(n);
        if id == "$array_clone" {
            if self.function != "$clone$array" || args.len() != 1 {
                return Err(err("internal array clone wrapper"));
            }
            let owner = self.expr(&args[0], env)?;
            if !matches!(&owner, Ty::Named(n,xs) if n=="t" && xs.is_empty()) {
                return Err(err("internal array clone parameter"));
            }
            return Ok(Ty::Tuple(vec![owner.clone(), owner]));
        }
        if matches!(
            id,
            "array_new"
                | "arrayvl_new"
                | "array_get"
                | "array_share_get"
                | "array_share_clone"
                | "array_set"
                | "array_len"
                | "array_clone"
                | "array_free"
                | "array_vec_free"
                | "arrayvl_resize"
                | "array_validate_prefix"
        ) && args.iter().any(|a| {
            crate::lowering::source_context::term_uses_io_builtin(
                a,
                self.state,
                &mut HashSet::new(),
            )
        }) {
            return Err(self.effect_error(
                "EEFFECT001",
                "evaluate IO arguments in an explicit IO binding before owned memory operations",
                self.span.get(),
                None,
            ));
        }

        if id == "arena_fresh_identity" {
            if self.ptx || args.len() != 1 {
                return Err(err(
                    "arena identity requires one Unit argument and CPU target",
                ));
            }
            let unit = self.expr(&args[0], env)?;
            self.expect(&unit, &Ty::Unit)?;
            return Ok(scalar("u64"));
        }
        if matches!(
            id,
            "owned_slots_new"
                | "owned_slots_len"
                | "owned_slots_occupied"
                | "owned_slots_take_full"
                | "owned_slots_put_empty"
                | "owned_slots_free_empty"
        ) {
            if self.ptx {
                return Err(err("OwnedSlots is CPU-only"));
            }
            if args.iter().any(|a| {
                crate::lowering::source_context::term_uses_io_builtin(
                    a,
                    self.state,
                    &mut HashSet::new(),
                )
            }) {
                return Err(self.effect_error(
                    "EEFFECT001",
                    "evaluate IO arguments in explicit IO bindings before OwnedSlots operations",
                    self.span.get(),
                    None,
                ));
            }
            if id == "owned_slots_new" {
                if args.len() != 2 {
                    return Err(err("owned_slots_new expects type and capacity"));
                }
                let element = self.value_type_argument(&args[0], env)?;
                self.valid_type(&element, &self.scalar_parameters)?;
                if let Some(body) = &mut self.checked {
                    body.type_argument(element.clone(), args[0].source_span());
                }
                let n = self.expr(&args[1], env)?;
                self.expect(&n, &scalar("i32"))?;
                self.nonnegative(&args[1])?;
                return Ok(Ty::Named("OwnedSlots".into(), vec![element]));
            }
            let arity = match id {
                "owned_slots_len" | "owned_slots_free_empty" => 1,
                "owned_slots_put_empty" => 3,
                _ => 2,
            };
            if args.len() != arity {
                return Err(err(format!(
                    "OwnedSlots builtin `{id}` expects {arity} arguments, got {}",
                    args.len()
                )));
            }
            let owner = self.expr(&args[0], env)?;
            let Ty::Named(name, ts) = &owner else {
                return Err(err("OwnedSlots requires typed owner"));
            };
            if name != "OwnedSlots" || ts.len() != 1 {
                return Err(err("OwnedSlots requires typed owner"));
            }
            if arity >= 2 {
                let index = self.expr(&args[1], env)?;
                self.expect(&index, &scalar("i32"))?;
            }
            return Ok(match id {
                "owned_slots_len" => Ty::Tuple(vec![owner.clone(), scalar("i32")]),
                "owned_slots_occupied" => Ty::Tuple(vec![owner.clone(), scalar("bool")]),
                "owned_slots_take_full" => Ty::Tuple(vec![owner.clone(), ts[0].clone()]),
                "owned_slots_put_empty" => {
                    let value = self.expr(&args[2], env)?;
                    self.expect(&value, &ts[0])?;
                    owner
                }
                "owned_slots_free_empty" => Ty::Unit,
                _ => return Err(err("unknown OwnedSlots operation")),
            });
        }
        if matches!(id, "leak_box_new" | "leak_box_read") {
            if args.len() != 2 || self.ptx {
                return Err(err("LeakBox builtin requires CPU payload type and value"));
            }
            let payload = self.value_type_argument(&args[0], env)?;
            if let Some(body) = &mut self.checked {
                body.type_argument(
                    payload.clone(),
                    if args.len() > 1 {
                        args[0].source_span()
                    } else {
                        None
                    },
                );
            }
            self.leak_payload(&payload, &mut HashSet::new())?;
            let handle = Ty::Named("LeakBox".into(), vec![payload.clone()]);
            let actual = self.expr(&args[1], env)?;
            self.expect(
                &actual,
                if id == "leak_box_new" {
                    &payload
                } else {
                    &handle
                },
            )?;
            return Ok(if id == "leak_box_new" {
                handle
            } else {
                payload
            });
        }
        if matches!(
            id,
            "rc_new" | "rc_share" | "rc_read" | "rc_read_shared" | "rc_release"
        ) || id.starts_with("rc_read:")
        {
            let typed_read = id.strip_prefix("rc_read:");
            let (payload, value) = if let Some(n) = typed_read {
                if args.len() != 1 {
                    return Err(err("typed RC read arity"));
                }
                (Ty::Named(n.into(), vec![]), &args[0])
            } else {
                if args.len() != 2 {
                    return Err(err("RC builtin requires a payload type and value"));
                }
                (self.value_type_argument(&args[0], env)?, &args[1])
            };
            if let Some(body) = &mut self.checked {
                body.type_argument(
                    payload.clone(),
                    if args.len() > 1 {
                        args[0].source_span()
                    } else {
                        None
                    },
                );
            }
            self.rc_payload(&payload, &mut HashSet::new())?;
            let handle = Ty::Named("Rc".into(), vec![payload.clone()]);
            let actual = self.expr(value, env)?;
            self.expect(&actual, if id == "rc_new" { &payload } else { &handle })?;
            return Ok(match id {
                "rc_new" => handle,
                "rc_share" => Ty::Tuple(vec![handle.clone(), handle]),
                "rc_release" => Ty::Unit,
                _ => {
                    if id == "rc_read" && self.linear(&payload) {
                        return Err(err(
                            "rc_read requires a copyable payload; use rc_read_shared or its type-specific read",
                        ));
                    }
                    Ty::Tuple(vec![handle, payload])
                }
            });
        }
        if matches!(id, "static_bytes_len" | "static_bytes_get") {
            if args.len() != if id == "static_bytes_len" { 1 } else { 2 } {
                return Err(err("static bytes builtin arity"));
            }
            let source = self.expr(&args[0], env)?;
            self.expect(&source, &scalar("StaticBytes"))?;
            if id == "static_bytes_get" {
                let index = self.expr(&args[1], env)?;
                self.expect(&index, &scalar("i32"))?;
                return Ok(scalar("u8"));
            }
            return Ok(scalar("i32"));
        }
        if matches!(id, "array_new" | "arrayvl_new") {
            if args.len() != 2 {
                return Err(err("new expects element and length"));
            }
            let e = self.value_type_argument(&args[0], env)?;
            if let Some(body) = &mut self.checked {
                body.type_argument(e.clone(), args[0].source_span());
            }
            if !matches!(&e, Ty::Scalar(n) if matches!(n.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                && !matches!(&e, Ty::Named(n, args) if matches!(n.as_str(), "LeakBox" | "Rc") && args.len() == 1 && !self.ptx)
                && !matches!(&e, Ty::Named(n, args) if args.is_empty() && self.scalar_parameters.contains(n))
            {
                return Err(err("unsupported array element type"));
            }
            self.valid_type(&e, &self.scalar_parameters)?;
            let len = self.expr(&args[1], env)?;
            self.expect(&len, &scalar("i32"))?;
            self.nonnegative(&args[1])?;
            return Ok(Ty::Array(
                Box::new(e),
                if id == "array_new" {
                    Some(self.length(&args[1])?)
                } else {
                    None
                },
            ));
        }
        if matches!(
            id,
            "array_get"
                | "array_share_get"
                | "array_share_clone"
                | "array_set"
                | "array_len"
                | "array_clone"
                | "array_free"
                | "array_vec_free"
                | "arrayvl_resize"
                | "array_validate_prefix"
        ) {
            let arity = match id {
                "array_set" => 3,
                "array_get"
                | "array_share_get"
                | "array_vec_free"
                | "arrayvl_resize"
                | "array_validate_prefix" => 2,
                _ => 1,
            };
            if args.len() != arity {
                return Err(err("array builtin arity"));
            }
            let owner = self.expr(&args[0], env)?;
            let Ty::Array(e, len) = &owner else {
                return Err(err("array builtin requires owner"));
            };
            let rc = matches!(e.as_ref(), Ty::Named(n, args) if n == "Rc" && args.len() == 1);
            let generic = matches!(e.as_ref(), Ty::Named(n, args) if args.is_empty() && self.scalar_parameters.contains(n));
            if rc && matches!(id, "array_get" | "array_clone") {
                return Err(err("Rc arrays require array_share_get/array_share_clone"));
            }
            if !rc && !generic && matches!(id, "array_share_get" | "array_share_clone") {
                return Err(err("array sharing requires Rc elements"));
            }
            match id {
                "array_get" | "array_share_get" | "array_set" => {
                    let i = self.expr(&args[1], env)?;
                    if i != scalar("i32") && i != scalar("i64") {
                        return Err(err("index must be i32/i64"));
                    }
                    let index = crate::lowering::numeric_literals::literal(&args[1], "i64")
                        .ok()
                        .or_else(|| {
                            crate::lowering::numeric_literals::literal(&args[1], "i32").ok()
                        })
                        .and_then(|v| match v {
                            crate::core_ir::Constant::I64(n) => Some(n),
                            crate::core_ir::Constant::I32(n) => Some(n as i64),
                            _ => None,
                        });
                    if index.is_some_and(|i| i < 0 || len.is_some_and(|n| i >= n as i64)) {
                        return Err(err("index is statically out of bounds"));
                    }
                    if id == "array_set" {
                        let t = self.expr(&args[2], env)?;
                        self.expect(&t, e)?;
                        return Ok(owner);
                    }
                    return Ok(Ty::Tuple(vec![owner.clone(), *e.clone()]));
                }
                "array_len" => return Ok(Ty::Tuple(vec![owner, scalar("i32")])),
                "array_clone" | "array_share_clone" => {
                    return Ok(Ty::Tuple(vec![owner.clone(), owner]));
                }
                "array_free" => return Ok(Ty::Unit),
                "array_vec_free" => {
                    let t = self.expr(&args[1], env)?;
                    self.expect(&t, &scalar("i32"))?;
                    return Ok(Ty::Unit);
                }
                "array_validate_prefix" => {
                    let t = self.expr(&args[1], env)?;
                    self.expect(&t, &scalar("i32"))?;
                    return Ok(owner);
                }
                "arrayvl_resize" => {
                    if len.is_some() {
                        return Err(err("resize requires ArrayVL"));
                    }
                    let t = self.expr(&args[1], env)?;
                    self.expect(&t, &scalar("i32"))?;
                    self.nonnegative(&args[1])?;
                    return Ok(owner);
                }
                _ => unreachable!(),
            }
        }
        if matches!(id, "bool_not" | "bool_and" | "bool_or") {
            let expected = if id == "bool_not" { 1 } else { 2 };
            if args.len() != expected {
                return Err(err("boolean builtin arity"));
            }
            let first = self.expr(&args[0], env)?;
            self.expect(&first, &scalar("bool"))?;
            if args.len() == 2 {
                let before = env.clone();
                let mut evaluated = env.clone();
                let second = self.expr(&args[1], &mut evaluated)?;
                self.expect(&second, &scalar("bool"))?;
                self.merge(env, &before, &evaluated)?;
            }
            return Ok(scalar("bool"));
        }
        if let Some(p) = scalar_primitive(id) {
            if args.len() != p.arity() {
                return Err(err("scalar builtin arity"));
            }
            let (input, output) = match p {
                ScalarPrimitive::Binary { ty, .. } | ScalarPrimitive::Unary { ty, .. } => {
                    (scalar_ty(ty), scalar_ty(ty))
                }
                ScalarPrimitive::Comparison { ty, .. } => (scalar_ty(ty), scalar("bool")),
                ScalarPrimitive::Conversion { source, dest } => {
                    (scalar_ty(source), scalar_ty(dest))
                }
            };
            for a in args {
                let t = self.expr(a, env)?;
                self.expect(&t, &input)?
            }
            return Ok(output);
        }
        if id == "warp_shuffle_xor_f32" {
            if !self.ptx || args.len() != 2 {
                return Err(err(
                    "warp_shuffle_xor_f32 requires PTX, an f32 value and an i32 lane mask",
                ));
            }
            for (arg, ty) in args.iter().zip(["f32", "i32"]) {
                let actual = self.expr(arg, env)?;
                self.expect(&actual, &scalar(ty))?;
            }
            return Ok(scalar("f32"));
        }
        if crate::core_ir::ptx::block_collective(id) {
            if !self.ptx || args.len() != 1 {
                return Err(err("block barrier requires PTX and unit"));
            }
            let t = self.expr(&args[0], env)?;
            self.expect(&t, &Ty::Unit)?;
            return Ok(Ty::Unit);
        }
        if matches!(id, "shared_i32" | "shared_f32") {
            if !self.ptx || args.len() != 1 {
                return Err(err(
                    "static shared declaration requires PTX and literal length",
                ));
            }
            let t = self.expr(&args[0], env)?;
            self.expect(&t, &scalar("i32"))?;
            return Ok(Ty::Named(
                "SharedView".into(),
                vec![scalar(if id == "shared_i32" { "i32" } else { "f32" })],
            ));
        }
        if id == "shared_end" {
            if !self.ptx || args.len() != 1 {
                return Err(err("shared_end requires PTX capability"));
            }
            let t = self.expr(&args[0], env)?;
            if !matches!(t, Ty::Named(ref n, _) if n == "SharedView") {
                return Err(err("shared_end requires SharedView"));
            }
            return Ok(Ty::Unit);
        }
        if matches!(id, "exp2_approx_f32" | "div_approx_f32" | "max_f32") {
            let arity = if id == "exp2_approx_f32" { 1 } else { 2 };
            if !self.ptx || args.len() != arity {
                return Err(err(
                    "floating-point operation requires PTX and matching operands",
                ));
            }
            for arg in args {
                let value = self.expr(arg, env)?;
                self.expect(&value, &scalar("f32"))?;
            }
            return Ok(scalar("f32"));
        }
        if matches!(id, "pack_f16x2" | "unpack_f16_low") {
            let (inputs, output): (&[&str], _) = if id == "pack_f16x2" {
                (&["f32", "f32"], "u32")
            } else {
                (&["u32"], "f32")
            };
            if !self.ptx || args.len() != inputs.len() {
                return Err(err(
                    "packed f16 conversion requires PTX and matching operands",
                ));
            }
            for (arg, ty) in args.iter().zip(inputs) {
                let actual = self.expr(arg, env)?;
                self.expect(&actual, &scalar(ty))?;
            }
            return Ok(scalar(output));
        }
        if matches!(id, "mma_bf16" | "mma_f16") {
            if !self.ptx || args.len() != 3 {
                return Err(err(if id == "mma_bf16" {
                    "mma_bf16 requires PTX and A/B/C fragments"
                } else {
                    "mma_f16 requires PTX and A/B/C fragments"
                }));
            }
            for (arg, (element, count)) in args.iter().zip([("u32", 4), ("u32", 2), ("f32", 4)]) {
                let actual = self.expr(arg, env)?;
                self.expect(&actual, &Ty::Tuple(vec![scalar(element); count]))?;
            }
            return Ok(Ty::Tuple(vec![scalar("f32"); 4]));
        }
        if let Some(count) = crate::core_ir::ptx::ldmatrix_count(id) {
            if !self.ptx || args.len() != 2 {
                return Err(err("ldmatrix requires PTX, a shared view and a row index"));
            }
            let view = self.expr(&args[0], env)?;
            if !matches!(&view, Ty::Named(name, fields) if name == "SharedView"
                && matches!(fields.as_slice(), [word] if *word == scalar("i32") || *word == scalar("f32")))
            {
                return Err(err("ldmatrix requires a shared view of 32-bit elements"));
            }
            let index = self.expr(&args[1], env)?;
            self.expect(&index, &scalar("i32"))?;
            return Ok(Ty::Tuple(vec![view, Ty::Tuple(vec![scalar("u32"); count])]));
        }
        if matches!(
            id,
            "copy_to_shared_v4" | "copy_to_shared_v4_async" | "copy_to_shared_v4_async_ca"
        ) {
            if !self.ptx || args.len() != 4 {
                return Err(err(
                    "copy_to_shared_v4 requires PTX and two views with indices",
                ));
            }
            let source = self.expr(&args[0], env)?;
            let source_index = self.expr(&args[1], env)?;
            self.expect(&source_index, &scalar("i32"))?;
            let destination = self.expr(&args[2], env)?;
            let destination_index = self.expr(&args[3], env)?;
            self.expect(&destination_index, &scalar("i32"))?;
            let view = |ty: &Ty, expected: &str| {
                matches!(ty, Ty::Named(name, fields) if name == expected
                    && matches!(fields.as_slice(), [word]
                        if *word == scalar("i32") || *word == scalar("u32") || *word == scalar("f32")))
            };
            if !view(&source, "DeviceView") || !view(&destination, "SharedView") {
                return Err(err("copy_to_shared_v4 requires views of 32-bit elements"));
            }
            return Ok(Ty::Tuple(vec![source, destination]));
        }
        if matches!(
            id,
            "device_get_v2" | "device_set_v2" | "device_get_v4" | "device_set_v4"
        ) {
            let width = if id.ends_with("_v2") { 2 } else { 4 };
            let load = id.starts_with("device_get_");
            if !self.ptx || args.len() != if load { 2 } else { 3 } {
                return Err(err(
                    "vector access requires PTX, view, index and optional vector",
                ));
            }
            let view = self.expr(&args[0], env)?;
            let Ty::Named(name, fields) = &view else {
                return Err(err("vector access requires DeviceView"));
            };
            if name != "DeviceView"
                || !matches!(fields.as_slice(), [element]
                if [scalar("i32"), scalar("u32"), scalar("f32")].contains(element))
            {
                return Err(err("vector access requires DeviceView of 32-bit elements"));
            }
            let index = self.expr(&args[1], env)?;
            self.expect(&index, &scalar("i32"))?;
            let vector = Ty::Tuple(vec![fields[0].clone(); width]);
            if load {
                return Ok(Ty::Tuple(vec![view, vector]));
            }
            let value = self.expr(&args[2], env)?;
            self.expect(&value, &vector)?;
            return Ok(view);
        }
        if matches!(
            id,
            "device_get" | "device_get_streaming" | "device_set" | "shared_get" | "shared_set"
        ) {
            if !self.ptx || args.len() != if id.ends_with("_set") { 3 } else { 2 } {
                return Err(err(
                    "device access requires PTX, view, index and optional value",
                ));
            }
            let owner = self.expr(&args[0], env)?;
            let Ty::Named(n, types) = &owner else {
                return Err(err("device access requires view"));
            };
            if n != if id.starts_with("shared_") {
                "SharedView"
            } else {
                "DeviceView"
            } || types.len() != 1
            {
                return Err(err("device access requires view"));
            }
            let index = self.expr(&args[1], env)?;
            self.expect(&index, &scalar("i32"))?;
            if id.ends_with("_set") {
                let value = self.expr(&args[2], env)?;
                self.expect(&value, &types[0])?;
                return Ok(owner);
            }
            return Ok(Ty::Tuple(vec![owner.clone(), types[0].clone()]));
        }
        if id.starts_with("IO::cu_")
            || matches!(
                id,
                "IO::arrayvlptx_new"
                    | "IO::arrayvl_to_ptx"
                    | "IO::arrayvl_from_ptx"
                    | "IO::device_free"
            )
        {
            if !self.io {
                return Err(err("CUDA requires IO"));
            }
            if id == "IO::arrayvlptx_new" {
                if args.len() != 2 {
                    return Err(err("device allocation requires element and length"));
                }
                let e = self.value_type_argument(&args[0], env)?;
                if let Some(body) = &mut self.checked {
                    body.type_argument(e.clone(), args[0].source_span());
                }
                let t = Ty::Named("ArrayVLPTX".into(), vec![e]);
                self.valid_type(&t, &HashSet::new())?;
                let len = self.expr(&args[1], env)?;
                self.expect(&len, &scalar("i32"))?;
                return Ok(Ty::Tuple(vec![scalar("i32"), t]));
            }
            let operation = crate::core_ir::CudaIntrinsic::from_loaded_sequence(id);
            let sequence = operation.and_then(crate::core_ir::CudaIntrinsic::sequence_len);
            if matches!(id, "IO::cu_launch_typed" | "IO::cu_launch_loaded") || sequence.is_some() {
                let targets = sequence.unwrap_or(1);
                let handles = if id == "IO::cu_launch_typed" {
                    0
                } else {
                    targets
                };
                let dimensions = sequence.map_or(6, |count| count + 3);
                let conditional_wait =
                    operation.is_some_and(crate::core_ir::CudaIntrinsic::has_wait_argument);
                if args.len() != targets + handles + 1 + dimensions + usize::from(conditional_wait)
                {
                    return Err(err(
                        "typed launch requires kernel(s), loaded handle(s), tuple pack and launch dimensions",
                    ));
                }
                let mut expected = None;
                for term in &args[..targets] {
                    let target = name(term)
                        .ok_or_else(|| err("typed launch requires a named PTX kernel"))?;
                    if !self.state.compiled_kernel_targets.contains(&target) {
                        return Err(err("typed launch target needs #compile_ptx"));
                    }
                    if env.contains_key(&target) {
                        return Err(err("typed launch kernel cannot be a local binding"));
                    }
                    let function = self
                        .state
                        .statement_functions
                        .get(&target)
                        .cloned()
                        .ok_or_else(|| err("unknown typed launch kernel"))?;
                    if function.effect.as_deref() != Some("PTX") {
                        return Err(err("typed launch target must use PTX"));
                    }
                    let mut parameter_types = Vec::new();
                    for parameter in &function.parameters {
                        let t = self.ty(&parameter.ty)?;
                        parameter_types.push(match t {
                            Ty::Named(n, a) if n == "DeviceView" => {
                                Ty::Named("ArrayVLPTX".into(), a)
                            }
                            Ty::Scalar(n) if matches!(n.as_str(), "i32" | "u32" | "u64") => {
                                scalar(&n)
                            }
                            _ => {
                                return Err(err(
                                    "typed launch kernel accepts only DeviceView, i32, u32 or u64",
                                ));
                            }
                        });
                    }
                    if expected
                        .as_ref()
                        .is_some_and(|types| *types != parameter_types)
                    {
                        return Err(err(
                            "launch sequence requires the same parameter types for every kernel",
                        ));
                    }
                    expected = Some(parameter_types);
                    if let Some(body) = &mut self.checked {
                        body.kernel_target(target);
                    }
                }
                for handle in &args[targets..targets + handles] {
                    let handle = self.expr(handle, env)?;
                    self.expect(&handle, &scalar("i64"))?;
                }
                let pack = self.expr(&args[targets + handles], env)?;
                self.expect(&pack, &Ty::Tuple(expected.expect("kernel parameters")))?;
                let first_dimension = targets + handles + 1;
                for term in &args[first_dimension..first_dimension + dimensions] {
                    let t = self.expr(term, env)?;
                    self.expect(&t, &scalar("i32"))?;
                }
                if conditional_wait {
                    let wait = self.expr(&args[first_dimension + dimensions], env)?;
                    self.expect(&wait, &scalar("bool"))?;
                }
                return Ok(Ty::Tuple(vec![pack, scalar("i32")]));
            }
            let ts = args
                .iter()
                .map(|a| self.expr(a, env))
                .collect::<Result<Vec<_>>>()?;
            let contract = match id {
                "IO::cu_init" => (vec![scalar("i32")], scalar("i32")),
                "IO::cu_device_get" => (
                    vec![scalar("i32")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i32")]),
                ),
                "IO::cu_device_get_attribute" => (
                    vec![scalar("i32"), scalar("i32")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i32")]),
                ),
                "IO::cu_ctx_get_device" => (vec![], Ty::Tuple(vec![scalar("i32"), scalar("i32")])),
                "IO::cu_ctx_create_v2" => (
                    vec![scalar("i32"), scalar("i32")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_module_load_data" => (
                    vec![scalar("StaticBytes")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_module_get_function" => (
                    vec![scalar("i64"), scalar("StaticBytes")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_ctx_synchronize" => (vec![], scalar("i32")),
                "IO::cu_ctx_destroy_v2" | "IO::cu_module_unload" => {
                    (vec![scalar("i64")], scalar("i32"))
                }
                "IO::device_free" => {
                    if !matches!(ts.as_slice(), [Ty::Named(n, _)] if n == "ArrayVLPTX") {
                        return Err(err("device_free requires device owner"));
                    }
                    return Ok(Ty::Unit);
                }
                "IO::arrayvl_to_ptx" | "IO::arrayvl_from_ptx" => {
                    if ts.len() != 3 {
                        return Err(err("transfer requires two owners and length"));
                    }
                    let (host, device) = if id == "IO::arrayvl_to_ptx" {
                        (&ts[0], &ts[1])
                    } else {
                        (&ts[1], &ts[0])
                    };
                    let Ty::Array(e, _) = host else {
                        return Err(err("transfer host owner"));
                    };
                    if !matches!(e.as_ref(),Ty::Scalar(n) if matches!(n.as_str(),"i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                    {
                        return Err(err("CUDA transfer requires scalar elements"));
                    }
                    self.expect(device, &Ty::Named("ArrayVLPTX".into(), vec![*e.clone()]))?;
                    self.expect(&ts[2], &scalar("i32"))?;
                    return Ok(Ty::Tuple(vec![ts[0].clone(), ts[1].clone(), scalar("i32")]));
                }
                "IO::cu_launch_kernel" => {
                    if ts.len() != 8 || !matches!(&ts[1], Ty::Named(n, _) if n == "ArrayVLPTX") {
                        return Err(err(
                            "launch requires function, device owner, grid xyz and block xyz",
                        ));
                    }
                    self.expect(&ts[0], &scalar("i64"))?;
                    for t in &ts[2..] {
                        self.expect(t, &scalar("i32"))?;
                    }
                    return Ok(Ty::Tuple(vec![ts[1].clone(), scalar("i32")]));
                }
                _ => return Err(err("unsupported owned CUDA operation")),
            };
            self.expect(&Ty::Tuple(ts), &Ty::Tuple(contract.0))?;
            return Ok(contract.1);
        }
        if id == "file_descriptor_code" {
            if args.len() != 1 {
                return Err(err("file_descriptor_code arity"));
            }
            let fd = self.expr(&args[0], env)?;
            if fd != scalar("FileDescriptor") && fd != scalar("StandardDescriptor") {
                return Err(err("descriptor code requires a descriptor"));
            }
            return Ok(if fd == scalar("FileDescriptor") {
                Ty::Tuple(vec![fd, scalar("i32")])
            } else {
                scalar("i32")
            });
        }
        if id == "IO::argc" {
            if !self.io || args.len() != 1 {
                return Err(err("argc requires IO and unit"));
            }
            let unit = self.expr(&args[0], env)?;
            self.expect(&unit, &Ty::Unit)?;
            return Ok(scalar("i32"));
        }
        if id == "IO::arg" {
            if !self.io || args.len() != 1 {
                return Err(err("arg requires IO and index"));
            }
            let index = self.expr(&args[0], env)?;
            self.expect(&index, &scalar("i32"))?;
            return Ok(Ty::Named("String".into(), vec![]));
        }
        if id == "IO::sys_open" {
            if !self.io || args.len() != 3 {
                return Err(err("open requires IO and path, flags, mode"));
            }
            let path = self.expr(&args[0], env)?;
            self.expect(&path, &Ty::Named("PathBuf".into(), vec![]))?;
            for a in &args[1..] {
                let t = self.expr(a, env)?;
                self.expect(&t, &scalar("i32"))?;
            }
            return Ok(Ty::Tuple(vec![
                path,
                self.io_result(scalar("FileDescriptor"))?,
            ]));
        }
        if id == "IO::panic" {
            if !self.io || args.len() != 1 {
                return Err(err("panic requires IO and message"));
            }
            let msg = self.expr(&args[0], env)?;
            if msg != scalar("StaticBytes") && msg != Ty::Named("String".into(), vec![]) {
                return Err(err("panic requires StaticBytes or String"));
            }
            return Ok(Ty::Never);
        }
        if matches!(id, "IO::sys_read" | "IO::sys_write" | "IO::sys_send") {
            if !self.io || args.len() != 3 {
                return Err(err("byte IO requires IO and fd, buffer, length"));
            }
            let fd = self.expr(&args[0], env)?;
            if fd != scalar("FileDescriptor")
                && !(id != "IO::sys_send" && fd == scalar("StandardDescriptor"))
            {
                return Err(err(
                    "byte IO requires an owned or standard descriptor; send requires owned",
                ));
            }
            let owner = self.expr(&args[1], env)?;
            if !matches!(&owner, Ty::Array(e, _) if e.as_ref() == &scalar("u8"))
                && !(matches!(id, "IO::sys_write" | "IO::sys_send")
                    && owner == scalar("StaticBytes"))
            {
                return Err(err(
                    "byte IO requires an owned u8 array (or StaticBytes for write/send)",
                ));
            }
            let len = self.expr(&args[2], env)?;
            self.expect(&len, &scalar("i32"))?;
            let result = if owner == scalar("StaticBytes") {
                scalar("i32")
            } else {
                Ty::Tuple(vec![owner.clone(), scalar("i32")])
            };
            return Ok(if fd == scalar("FileDescriptor") {
                let mut fields = vec![fd];
                if owner != scalar("StaticBytes") {
                    fields.push(owner);
                }
                fields.push(scalar("i32"));
                Ty::Tuple(fields)
            } else {
                result
            });
        }
        if matches!(
            id,
            "IO::socket_tcp4" | "IO::bind_tcp4" | "IO::connect_tcp4" | "IO::listen" | "IO::accept"
        ) {
            let expected = match id {
                "IO::socket_tcp4" => vec![Ty::Unit],
                "IO::bind_tcp4" | "IO::connect_tcp4" => vec![
                    scalar("FileDescriptor"),
                    scalar("i32"),
                    scalar("i32"),
                    scalar("i32"),
                    scalar("i32"),
                    scalar("i32"),
                ],
                "IO::listen" => vec![scalar("FileDescriptor"), scalar("i32")],
                _ => vec![scalar("FileDescriptor")],
            };
            if !self.io || args.len() != expected.len() {
                return Err(err("TCP IO requires IO and its exact arguments"));
            }
            for (arg, ty) in args.iter().zip(&expected) {
                let actual = self.expr(arg, env)?;
                self.expect(&actual, ty)?;
            }
            return Ok(match id {
                "IO::socket_tcp4" => self.io_result(scalar("FileDescriptor"))?,
                "IO::accept" => Ty::Tuple(vec![
                    scalar("FileDescriptor"),
                    self.io_result(scalar("FileDescriptor"))?,
                ]),
                _ => Ty::Tuple(vec![scalar("FileDescriptor"), scalar("i32")]),
            });
        }
        if id == "IO::sys_close" {
            if !self.io || args.len() != 1 {
                return Err(err("close requires IO and fd"));
            }
            let fd = self.expr(&args[0], env)?;
            self.expect(&fd, &scalar("FileDescriptor"))?;
            return self.io_result(Ty::Unit);
        }
        if id == "IO::sys_exit" {
            if !self.io || args.len() != 1 {
                return Err(err("sys_exit requires IO and one argument"));
            }
            let t = self.expr(&args[0], env)?;
            self.expect(&t, &scalar("i32"))?;
            return Ok(Ty::Never);
        }
        Err(err(format!(
            "builtin `{id}` unavailable in owned unit; legacy IO/reference bridges are forbidden"
        )))
    }
}
