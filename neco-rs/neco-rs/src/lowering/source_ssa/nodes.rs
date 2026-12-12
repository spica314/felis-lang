use super::*;

impl Emitter<'_> {
    pub(super) fn node(&mut self, id: N, env: &mut Env) -> Result<Option<V>> {
        let span = self.prepared.checked.nodes()[id.0].source_span;
        let origin = if let (Some(file), Some(span)) = (self.prepared.source_file, span) {
            c::SourceOrigin::source(
                self.module
                    .source_map
                    .parser_span(file, span)
                    .map_err(|e| error(e.to_string()))?,
            )
        } else {
            c::SourceOrigin::generated("checked source node without retained range")
        };
        let previous_node = self
            .active_checked_node
            .replace((self.prepared.source_context, id));
        let previous = std::mem::replace(&mut self.active_origin, origin);
        let root = id == self.prepared.checked.root();
        let before = root.then(|| self.state.clone());
        if root {
            self.returns.push(None);
        }
        let result = self.node_inner(id, env);
        let result = if root {
            let mut join = self.returns.pop().unwrap();
            match result {
                Ok(value) => {
                    if join.is_some() {
                        if let Some(value) = value {
                            self.join_edge(&mut join, value)?;
                        }
                        self.enter_join(join.unwrap(), &before.unwrap()).map(Some)
                    } else {
                        Ok(value)
                    }
                }
                Err(error) => Err(error),
            }
        } else {
            result
        };
        self.active_origin = previous;
        self.active_checked_node = previous_node;
        result
    }
    fn node_inner(&mut self, id: N, env: &mut Env) -> Result<Option<V>> {
        if self.current.is_none() {
            return Ok(None);
        }
        if matches!(
            self.prepared.checked.node_type(id),
            ResolvedSourceType::Kind(_)
        ) && self.prepared.checked.call(id).is_none()
            && let [argument] = self.prepared.checked.type_arguments(id)
        {
            let substitutions = self
                .prepared
                .type_parameter_names
                .iter()
                .cloned()
                .zip(self.prepared.key.arguments.iter().cloned())
                .collect();
            let value = self
                .declarations
                .concretize_checked(argument, &substitutions)?;
            let ResolvedSourceType::Kind(expected) = self.prepared.checked.node_type(id) else {
                unreachable!()
            };
            if self.declarations.value_kind(&value)? != *expected {
                return Err(error("kind value requires evidence of its exact kind"));
            }
            return Ok(Some(self.metadata_value(value)));
        }
        let node = &self.prepared.checked.nodes()[id.0];
        if let Some(constant) = node.constant.clone() {
            if matches!(constant, c::Constant::Bool(_))
                && let Some(path) = node.path()
                && let Some(value) = env.get(&path.segments[0].lexeme).copied()
            {
                return self.force(value).map(Some);
            }
            return self.constant(constant).map(Some);
        }
        let children = node.children.clone();
        let kind = node.kind.clone();
        match kind {
            CheckedNodeKind::Block(block) => {
                let outer = env.clone();
                let mut result = None;
                for (i, child) in children.iter().enumerate() {
                    let value = self.node(*child, env)?;
                    if self.current.is_none() {
                        // Validation has checked the types of dead syntax, but
                        // old source also rejects subsequent statements. A final
                        // unit tail remains legal for an IO function/entry.
                        if i + 1 < block.statements.len()
                            && let Some(diagnostic) = self.dead_statement_diagnostic(*child)
                        {
                            return Err(diagnostic);
                        }
                        *env = outer;
                        return Ok(None);
                    }
                    if block.tail.is_some() && i == children.len() - 1 {
                        result = value;
                    }
                }
                *env = outer;
                Ok(Some(match result {
                    Some(value) => value,
                    None => self.unit()?,
                }))
            }
            CheckedNodeKind::Statement(statement) => {
                match statement {
                    Statement::Let(b) => {
                        let Some(value) = self.binding_value(children[0], env)? else {
                            return Ok(None);
                        };
                        self.bind(&b.binder, value, env)?;
                    }
                    Statement::Return(_) => {
                        let Some(value) = self.binding_value(children[0], env)? else {
                            return Ok(None);
                        };
                        let mut join = self
                            .returns
                            .last_mut()
                            .ok_or_else(|| error("return outside function"))?
                            .take();
                        self.join_edge(&mut join, value)?;
                        *self.returns.last_mut().unwrap() = join;
                        return Ok(None);
                    }
                    Statement::Break(_) => {
                        let value = if let Some(child) = children.first() {
                            let Some(value) = self.node(*child, env)? else {
                                return Ok(None);
                            };
                            value
                        } else {
                            self.unit()?
                        };
                        let mut join = self
                            .loops
                            .last_mut()
                            .ok_or_else(|| error("break outside loop"))?
                            .join
                            .take();
                        self.join_edge(&mut join, value)?;
                        self.loops.last_mut().unwrap().join = join;
                        return Ok(None);
                    }
                    Statement::Continue(_) => {
                        let shapes = self
                            .loops
                            .last()
                            .ok_or_else(|| error("continue outside loop"))?
                            .shapes
                            .clone();
                        let mut values = vec![];
                        for (index, child) in children.into_iter().enumerate() {
                            let Some(value) = self.node(child, env)? else {
                                return Ok(None);
                            };
                            if shapes[index].contains_metadata() {
                                if !self.safe_metadata_snapshot(value) {
                                    return Err(error(
                                        "metadata loop ABI would force a deferred scalar; frontend phase graph required",
                                    ));
                                }
                                if join_metadata_shapes(&shapes[index], &self.source_shape(value)?)
                                    != Some(shapes[index].clone())
                                {
                                    return Err(error(
                                        "metadata loop backedge changes its frontend value shape; fixed-point graph required",
                                    ));
                                }
                            }
                            values.push(self.runtime_value(value)?);
                        }
                        let context = self
                            .loops
                            .last()
                            .ok_or_else(|| error("continue outside loop"))?;
                        let header = context.header;
                        let mut edge_values = context.carried.clone();
                        edge_values.extend(values);
                        let types = self.module.functions[self.function.0].blocks[header.index]
                            .parameters
                            .iter()
                            .map(|v| v.ty)
                            .collect::<Vec<_>>();
                        for (value, expected) in edge_values.iter_mut().zip(types) {
                            *value = self.coerce_process_value(*value, expected)?;
                        }
                        let edge = self.edge(header, &edge_values)?;
                        self.terminate(c::Terminator::Br(edge))?;
                        return Ok(None);
                    }
                    Statement::Expression(_) | Statement::If(_) | Statement::Loop(_) => {
                        if let Statement::Loop(loop_) = &statement
                            && let Some(tail) = loop_.body.tail.as_deref()
                            && !matches!(crate::lowering::ungroup(tail), Term::Match(_))
                        {
                            crate::lowering::reject_control_flow_block_tail(Some(tail), "#loop")?;
                        }
                        if let Some(child) = children.first() {
                            self.node(*child, env)?;
                        }
                    }
                    Statement::Item(_) => return Err(error("local declaration")),
                }
                if self.current.is_none() {
                    Ok(None)
                } else {
                    self.unit().map(Some)
                }
            }
            CheckedNodeKind::Branch(_) => self.branch(id, &children, env),
            CheckedNodeKind::Loop(loop_) => {
                if self.prepared.storage_writers[id.0] {
                    self.storage_evidence.fill(StorageEvidence::Unknown);
                }
                let mut initial = vec![];
                let mut shapes = vec![];
                for child in &children[..loop_.parameters.len()] {
                    let Some(value) = self.node(*child, env)? else {
                        return Ok(None);
                    };
                    let metadata = self.prepared.metadata_nodes.contains(child);
                    if metadata && !self.safe_metadata_snapshot(value) {
                        return Err(error(
                            "metadata loop ABI would force a deferred scalar; frontend phase graph required",
                        ));
                    }
                    let shape = if metadata {
                        Some(self.source_shape(value)?)
                    } else {
                        None
                    };
                    let runtime = self.runtime_value(value)?;
                    shapes.push(shape.unwrap_or(SourceShape::Runtime(self.value(runtime).ty)));
                    initial.push(runtime);
                }
                if shapes.iter().any(SourceShape::contains_metadata) {
                    shapes = self.metadata_loop_shapes(id, env, shapes)?;
                }
                let mut flow_env = HashMap::new();
                for (name, value) in env.iter() {
                    if let Some(ty) = self.flow_type(*value)? {
                        flow_env.insert(name.clone(), ty);
                    }
                }
                let initial_types = initial.iter().map(|v| self.value(*v).ty).collect();
                let (expected, _) = process_flow::Flow::new(
                    self.module,
                    self.prepared_functions,
                    self.functions,
                    &mut self.process_functions.equations,
                    self.declarations,
                    self.nominals,
                    self.process_imports,
                )
                .loop_states(self.prepared, id, flow_env, initial_types)?;
                for (value, expected) in initial.iter_mut().zip(expected) {
                    *value = self.coerce_process_value(*value, expected)?;
                }
                let carried: Vec<_> = self
                    .state
                    .live
                    .iter()
                    .copied()
                    .filter(|v| !initial.contains(v))
                    .collect();
                let mut inputs = carried.clone();
                inputs.extend(initial);
                let types: Vec<_> = inputs.iter().map(|v| self.value(*v).ty).collect();
                let before = self.state.clone();
                let (header, parameters) = self.block(&types);
                self.restore(&before);
                self.terminate(c::Terminator::Br(self.edge(header, &inputs)?))?;
                // State parameter handles are fixed for all iterations.
                self.state.live.clear();
                for (v, parameter) in carried.iter().zip(&parameters) {
                    self.state.values[v.runtime()?.0] = self.value(*parameter);
                    if self.module.ownership(self.value(*v).ty) == c::Ownership::Linear {
                        self.state.live.insert(*v);
                    }
                }
                let states = parameters[carried.len()..].to_vec();
                for v in &states {
                    if self.module.ownership(self.value(*v).ty) == c::Ownership::Linear {
                        self.state.live.insert(*v);
                    }
                }
                self.current = Some(header);
                self.loops.push(Loop {
                    header,
                    carried: carried.clone(),
                    join: None,
                    shapes: shapes.clone(),
                });
                let outer = env.clone();
                for ((p, value), shape) in loop_.parameters.iter().zip(states).zip(&shapes) {
                    let value = self.restore_source_value(value, shape)?;
                    env.insert(p.binder.name.clone(), value);
                }
                self.node(*children.last().unwrap(), env)?;
                if self.current.is_some() {
                    if !loop_.parameters.is_empty() {
                        return Err(error("stateful loop requires explicit next state"));
                    }
                    self.terminate(c::Terminator::Br(self.edge(header, &carried)?))?;
                }
                let context = self.loops.pop().unwrap();
                *env = outer;
                if let Some(join) = context.join {
                    self.enter_join(join, &before).map(Some)
                } else {
                    Ok(None)
                }
            }
            CheckedNodeKind::Expression(term) => {
                match crate::lowering::ungroup(&term) {
                    Term::Block(_) | Term::If(_) | Term::Loop(_) => self.node(children[0], env),
                    Term::StringLiteral(bytes) => {
                        let data = self
                            .data
                            .insert(bytes.as_bytes().to_vec())
                            .ok_or_else(|| error("static bytes length exceeds i32"))?;
                        self.append_raw(self.ty(id)?, c::Operation::StaticData(data))
                            .map(Some)
                    }
                    Term::CharLiteral(value) => {
                        self.constant(c::Constant::U8(value.value as u8)).map(Some)
                    }
                    Term::Tuple(_) => {
                        let mut values = vec![];
                        for child in children {
                            let Some(value) = self.node(child, env)? else {
                                return Ok(None);
                            };
                            if matches!(value, V::Metadata(_) | V::Evidence(_)) {
                                values.push(value);
                            } else {
                                let shape = self.source_shape(value)?;
                                let runtime = self.runtime_value(value)?;
                                values.push(self.restore_source_value(runtime, &shape)?);
                            }
                        }
                        self.source_aggregate(self.ty(id)?, values).map(Some)
                    }
                    Term::StructLiteral { fields, .. } => {
                        // Evaluate source field order, then pack declaration order.
                        let ty = self.ty(id)?;
                        let mut values = vec![None; fields.len()];
                        let nominal = self
                            .nominals
                            .get(&ty)
                            .copied()
                            .ok_or_else(|| error("struct identity missing"))?;
                        for (field, child) in fields.iter().zip(children) {
                            let Some(value) = self.binding_value(child, env)? else {
                                return Ok(None);
                            };
                            let index =
                                self.declarations.struct_field_index(nominal, &field.name)?;
                            values[index] = Some(value);
                        }
                        let values = values
                            .into_iter()
                            .map(|v| v.ok_or_else(|| error("missing struct field")))
                            .collect::<Result<Vec<_>>>()?;
                        self.source_aggregate(ty, values).map(Some)
                    }
                    Term::FieldAccess { field, .. } => {
                        let Some(receiver) = self.node(children[0], env)? else {
                            return Ok(None);
                        };
                        let ty = self.source_value_type(receiver);
                        let nominal = self
                            .nominals
                            .get(&ty)
                            .copied()
                            .ok_or_else(|| error("struct identity missing"))?;
                        let index = self.declarations.struct_field_index(nominal, field)?;
                        let value = self.struct_field_value(receiver, nominal, index)?;
                        self.force(value).map(Some)
                    }
                    Term::Match(_) => self.match_(id, &children, env),
                    Term::Path(path) if self.prepared.checked.call(id).is_none() => {
                        let name = path
                            .segments
                            .iter()
                            .map(|s| s.lexeme.as_str())
                            .collect::<Vec<_>>()
                            .join("::");
                        if let Some(fd) = match name.as_str() {
                            "IO::stdin" => Some(0),
                            "IO::stdout" => Some(1),
                            "IO::stderr" => Some(2),
                            _ => None,
                        } {
                            return self.constant(c::Constant::StandardDescriptor(fd)).map(Some);
                        }
                        if self.module.functions[self.function.0].target == c::Target::Ptx
                            && c::ptx::thread_index(&name)
                            && !env.contains_key(&name)
                        {
                            return self.ptx_intrinsic(&name, self.ty(id)?, &[]).map(Some);
                        }
                        // A checked local binding shadows a compiled artifact of the same name.
                        // Resolve the current environment before the package's static bindings.
                        if let Some(value) = env.get(&name).copied() {
                            return self.force(value).map(Some);
                        }
                        if let Some(data) = self.static_bindings.get(&name).copied() {
                            return self
                                .append_raw(self.ty(id)?, c::Operation::StaticData(data))
                                .map(Some);
                        }
                        if self.prepared.checked.node_type(id) == &ResolvedSourceType::Type {
                            if let Some(value) = env.get(&name).copied() {
                                return Ok(Some(value));
                            }
                            let ty = self.declarations.resolve_term(&term)?;
                            return Ok(Some(self.metadata_value(ty)));
                        }
                        let value = env.get(&name).copied().ok_or_else(|| {
                            error(format!("unconnected runtime binding `{name}`"))
                        })?;
                        self.force(value).map(Some)
                    }
                    Term::Path(_) | Term::Application { .. } => self.call(id, &children, env),
                    _ => Err(error(format!("unconnected source expression {term:?}"))),
                }
            }
        }
    }
    fn branch(&mut self, id: N, children: &[N], env: &mut Env) -> Result<Option<V>> {
        if let Some(value) = self.prepared.checked.literal_branch(id) {
            return if let Some(child) = children.get(if value { 1 } else { 2 }) {
                self.node(*child, &mut env.clone())
            } else {
                self.unit().map(Some)
            };
        }
        let Some(condition) = self.node(children[0], env)? else {
            return Ok(None);
        };
        let (yes, no, before) = self.split(condition)?;
        let carried: Vec<_> = before.live.iter().copied().collect();
        let mut join = None;
        for (block, child) in [(yes, children.get(1)), (no, children.get(2))] {
            self.enter(block, &before, &carried);
            let mut scoped = env.clone();
            let value = if let Some(child) = child {
                self.node(*child, &mut scoped)?
            } else {
                Some(self.unit()?)
            };
            if let Some(value) = value {
                self.join_edge(&mut join, value)?;
            }
        }
        join.map(|join| self.enter_join(join, &before)).transpose()
    }
}
