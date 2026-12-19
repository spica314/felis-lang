use super::*;

impl Emitter<'_> {
    pub(super) fn call(&mut self, id: N, children: &[N], env: &mut Env) -> Result<Option<V>> {
        self.validate_frontend_arguments(id, env)?;
        if matches!(
            self.prepared.checked.call(id),
            Some(ResolvedCall::Function(_))
        ) && children
            .iter()
            .any(|child| self.prepared.nonreturning_nodes.contains(child))
        {
            for child in children {
                if self.node(*child, env)?.is_none() {
                    return Ok(None);
                }
            }
            return Err(error("non-returning call argument produced a value"));
        }
        if let Some(key) = self.inline_key(id) {
            let Some(value) = self.inline_source_call(key, id, env, true)? else {
                return Ok(None);
            };
            return self.force(value).map(Some);
        }
        let call = self
            .prepared
            .checked
            .call(id)
            .cloned()
            .ok_or_else(|| error("call identity missing"))?;
        if matches!(call, ResolvedCall::Function(_))
            && let Some(path) = self.prepared.checked.nodes()[id.0].path()
            && path.segments.len() == 1
            && let Some(value) = env.get(&path.segments[0].lexeme)
        {
            return self.force(*value).map(Some);
        }
        if let Some(key) = self.prepared.calls.get(&id)
            && self.prepared_functions[key].policy.frontend_only
        {
            if let Some(key) = self.prepared.calls.get(&id)
                && self.prepared_functions[key].signature.result == Some(ConcreteType::Never)
            {
                return Err(error(
                    "recursive never calls with frontend metadata parameters or captures require a frontend value graph",
                ));
            }
            return Err(error(
                "recursive metadata aggregate specialization requires a frontend value graph",
            ));
        }
        if matches!(call, ResolvedCall::Function(_)) && !self.prepared.calls.contains_key(&id) {
            return Err(error("reference to an uninitialized imported binding"));
        }
        if matches!(&call, ResolvedCall::Builtin(b) if b == "bool_not") {
            let Some(condition) = self.node(children[0], env)? else {
                return Ok(None);
            };
            let (yes, no, before) = self.split(condition)?;
            let carried: Vec<_> = before.live.iter().copied().collect();
            let mut join = None;
            for (block, value) in [(yes, false), (no, true)] {
                self.enter(block, &before, &carried);
                let value = self.constant(c::Constant::Bool(value))?;
                self.join_edge(&mut join, value)?;
            }
            return join.map(|join| self.enter_join(join, &before)).transpose();
        }
        if let ResolvedCall::Builtin(b) = &call
            && matches!(b.as_str(), "bool_and" | "bool_or")
        {
            let Some(condition) = self.node(children[0], env)? else {
                return Ok(None);
            };
            let (yes, no, before) = self.split(condition)?;
            let carried: Vec<_> = before.live.iter().copied().collect();
            let mut join = None;
            for (block, evaluate) in [(yes, b == "bool_and"), (no, b == "bool_or")] {
                self.enter(block, &before, &carried);
                let mut scoped = env.clone();
                let value = if evaluate {
                    self.node(children[1], &mut scoped)?
                } else {
                    Some(self.constant(c::Constant::Bool(b == "bool_or"))?)
                };
                if let Some(value) = value {
                    self.join_edge(&mut join, value)?;
                }
            }
            return join.map(|join| self.enter_join(join, &before)).transpose();
        }
        if let ResolvedCall::Constructor { variant, .. } = &call {
            let ty = self.ty(id)?;
            if self.prepared.metadata_nodes.contains(&id) {
                let mut fields = vec![];
                for child in children {
                    let Some(value) = self.binding_value(*child, env)? else {
                        return Ok(None);
                    };
                    fields.push(value);
                }
                return Ok(Some(self.source_variant(ty, *variant, fields)));
            }
        }
        let mut values = vec![];
        for child in children {
            let Some(value) = self.node(*child, env)? else {
                return Ok(None);
            };
            values.push(
                if matches!(call, ResolvedCall::Function(_))
                    && self.prepared.calls.get(&id).is_some_and(|key| {
                        self.prepared_functions[key].signature.result == Some(ConcreteType::Never)
                    })
                {
                    // Keep argument evaluation in source order. Only frontend
                    // evidence survives runtime materialization for the later
                    // input checks; deferred scalar work must not cross the
                    // evaluation of the next operand.
                    let shape = self.source_shape(value)?;
                    let runtime = self.runtime_value(value)?;
                    if shape.contains_metadata() {
                        self.restore_source_value(runtime, &shape)?
                    } else {
                        runtime
                    }
                } else if matches!(&call, ResolvedCall::Builtin(name) if matches!(name.as_str(), "rc_new" | "rc_read" | "rc_read_shared" | "rc_share" | "rc_release"))
                    || matches!(call, ResolvedCall::Function(_))
                    && self.prepared.calls.get(&id).is_some_and(|key| {
                        self.prepared_functions[key]
                            .result_evidence
                            .parameters
                            .is_some()
                            || self.prepared_functions[key].result_evidence.shape.is_some()
                    })
                {
                    value
                } else {
                    self.runtime_value(value)?
                },
            );
        }
        if matches!(&call, ResolvedCall::Builtin(b) if matches!(b.as_str(), "IO::sys_exit" | "IO::panic"))
        {
            let panic = matches!(&call, ResolvedCall::Builtin(b) if b == "IO::panic");
            let buffer = panic.then(|| self.value(values[0]).ty);
            let intrinsic = self
                .module
                .owned_io_intrinsic(
                    if panic {
                        c::IoIntrinsic::Panic
                    } else {
                        c::IoIntrinsic::Exit
                    },
                    buffer,
                )
                .ok_or_else(|| error("non-returning IO contract"))?;
            let arguments = values
                .iter()
                .map(|v| {
                    let value = self.runtime_value(*v)?;
                    self.consume(value)
                })
                .collect::<Result<_>>()?;
            self.terminate(c::Terminator::NonReturning {
                intrinsic,
                arguments,
                end_regions: vec![],
            })?;
            return Ok(None);
        }
        if let ResolvedCall::Function(_) = &call {
            let key = &self.prepared.calls[&id];
            if let Some(metadata) = self.metadata_results.get(key).cloned() {
                for name in &self.captures[key] {
                    values.push(self.capture_lookup(name, env)?);
                }
                self.function_call(key, &values)?;
                return Ok(Some(self.metadata_value(metadata)));
            }
        }
        if let ResolvedCall::Function(_) = &call {
            let key = &self.prepared.calls[&id];
            if self.prepared_functions[key].signature.result == Some(ConcreteType::Never) {
                for name in &self.captures[key] {
                    values.push(self.capture_lookup(name, env)?);
                }
                self.validate_input_shapes(key, &values)?;
                self.validate_dependent_inputs(key, &values)?;
                // Validate metadata while the source handles still exist, then
                // erase it for the actual terminal owner/descriptor ABI.
                let mut values = values
                    .into_iter()
                    .map(|v| self.runtime_value(v))
                    .collect::<Result<Vec<_>>>()?;
                let function = self.function_call_target(key, &values)?;
                let parameters = self.module.functions[function.0]
                    .signature
                    .parameters
                    .clone();
                for (value, expected) in values.iter_mut().zip(parameters) {
                    *value = self.coerce_process_value(*value, expected)?;
                }
                let arguments = values
                    .into_iter()
                    .map(|v| self.consume(v))
                    .collect::<Result<Vec<_>>>()?;
                self.terminate(c::Terminator::CallNever {
                    function,
                    arguments,
                    end_regions: vec![],
                })?;
                return Ok(None);
            }
        }
        let ty = self.ty(id)?;
        let value = match call {
            ResolvedCall::Function(_) => {
                let key = &self.prepared.calls[&id];
                for name in &self.captures[key] {
                    values.push(self.capture_lookup(name, env)?);
                }
                self.function_call(key, &values)?
            }
            ResolvedCall::Constructor { variant, .. } => self.emit(ty, &values, |fields| {
                c::Operation::Variant { variant, fields }
            })?,
            ResolvedCall::Builtin(b) => self.builtin(id, &b, ty, &values)?,
        };
        Ok(Some(value))
    }
}
