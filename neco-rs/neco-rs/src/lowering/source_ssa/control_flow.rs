//! CFG edge construction and process-aware join lowering for source SSA.
use super::*;

impl Emitter<'_> {
    pub(super) fn terminate(&mut self, term: c::Terminator) -> Result<()> {
        let block = self
            .current
            .take()
            .ok_or_else(|| error("duplicate source terminator"))?;
        if let Some((context, node)) = self.active_checked_node {
            self.module.source_node_links.insert(
                c::SourceSubject::Terminator(block),
                c::SourceSubject::CheckedNode(context, node.0),
            );
        }
        self.module.source_origins.insert(
            c::SourceSubject::Terminator(block),
            self.active_origin.clone(),
        );
        let edges = match &term {
            c::Terminator::Br(_) => 1,
            c::Terminator::CondBr { .. } => 2,
            _ => 0,
        };
        for i in 0..edges {
            self.module
                .source_origins
                .insert(c::SourceSubject::Edge(block, i), self.active_origin.clone());
        }
        self.module.functions[self.function.0].blocks[block.index].terminator = Some(term);
        Ok(())
    }
    pub(super) fn edge(&self, block: c::BlockId, values: &[V]) -> Result<c::Edge> {
        Ok(c::Edge {
            block,
            arguments: values
                .iter()
                .map(|v| Ok(self.ssa_value(v.runtime()?).id))
                .collect::<Result<_>>()?,
            end_regions: vec![],
        })
    }
    pub(super) fn split(&mut self, condition: V) -> Result<(c::BlockId, c::BlockId, State)> {
        let before = self.state.clone();
        let carried: Vec<_> = before.live.iter().copied().collect();
        let types: Vec<_> = carried.iter().map(|v| self.value(*v).ty).collect();
        let (yes, _) = self.block(&types);
        self.restore(&before);
        let (no, _) = self.block(&types);
        self.restore(&before);
        self.terminate(c::Terminator::CondBr {
            condition: self.ssa_value(condition.runtime()?).id,
            yes: self.edge(yes, &carried)?,
            no: self.edge(no, &carried)?,
        })?;
        Ok((yes, no, before))
    }
    pub(super) fn enter(&mut self, block: c::BlockId, before: &State, carried: &[V]) {
        self.restore(before);
        self.state.live.clear();
        let parameters = self.module.functions[self.function.0].blocks[block.index]
            .parameters
            .clone();
        for (v, parameter) in carried.iter().zip(parameters) {
            self.state.values[v.runtime().expect("carried value is a runtime owner").0] = parameter;
            if self.module.ownership(self.value(*v).ty) == c::Ownership::Linear {
                self.state.live.insert(*v);
            }
        }
        self.current = Some(block);
    }
    /// Merge descriptors component by component; a fresh sibling remains linear
    /// unless that same field receives a descriptor on another incoming edge.
    fn merge_process_types(&mut self, left: c::TypeId, right: c::TypeId) -> Result<c::TypeId> {
        process_flow::merge_types(self.module, left, right)
    }
    fn process_fields(&mut self, ty: c::TypeId) -> Result<Vec<c::TypeId>> {
        process_flow::fields(self.module, ty)
    }
    fn append_at(&mut self, block: usize, ty: c::TypeId, operation: c::Operation) -> c::ValueId {
        let result = self.raw_value(ty);
        let id = result.id;
        self.module.functions[self.function.0].blocks[block]
            .instructions
            .push(c::Instruction {
                result,
                operation,
                origin: c::Origin::generated("process graph edge transfer"),
            });
        id
    }
    fn coerce_process_id(
        &mut self,
        block: usize,
        value: c::ValueId,
        actual: c::TypeId,
        expected: c::TypeId,
    ) -> Result<c::ValueId> {
        if actual == expected {
            return Ok(value);
        }
        if let (
            c::Type::RcAlternative { handles: input, .. },
            c::Type::RcAlternative {
                handles: output, ..
            },
        ) = (&self.module.types[actual.0], &self.module.types[expected.0])
            && let Some(cases) = input
                .iter()
                .map(|h| {
                    output.iter().position(|candidate| {
                        self.module.payload_widening(*h, *candidate)
                            && self.module.payload_widening(*candidate, *h)
                    })
                })
                .collect::<Option<Vec<_>>>()
        {
            return Ok(self.append_at(
                block,
                expected,
                c::Operation::RcAlternativeRemap { value, cases },
            ));
        }
        if let c::Type::RcAlternative { handles, .. } = self.module.types[expected.0].clone()
            && !matches!(self.module.types[actual.0], c::Type::RcAlternative { .. })
        {
            let exact = self.module.process_payload(actual);
            if let Some(handle) = handles
                .into_iter()
                .find(|h| process_flow::equivalent_graphs(self.module, exact, *h))
            {
                let target = if matches!(self.module.types[actual.0], c::Type::ProcessAlias { .. })
                {
                    self.module
                        .intern_type(c::Type::ProcessAlias { payload: handle })
                } else {
                    handle
                };
                let value = self.coerce_process_id(block, value, actual, target)?;
                return Ok(self.append_at(block, expected, c::Operation::RcAlternative(value)));
            }
        }
        if matches!(
            self.module.types[expected.0],
            c::Type::OwnedAdt { .. }
                | c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    ..
                }
        ) && self.module.payload_widening(actual, expected)
        {
            return Ok(self.append_at(block, expected, c::Operation::WidenPayload(value)));
        }
        if let c::Type::ProcessAlias { payload } = self.module.types[expected.0] {
            if matches!(self.module.types[actual.0], c::Type::ProcessAlias { .. })
                && self.module.payload_widening(actual, expected)
            {
                return Ok(self.append_at(block, expected, c::Operation::WidenPayload(value)));
            }
            if self.module.payload_widening(actual, payload) {
                let value = self.coerce_process_id(block, value, actual, payload)?;
                return Ok(self.append_at(block, expected, c::Operation::ProcessBind(value)));
            }
        }
        if let c::Type::ProcessShape { fields, .. } = self.module.types[expected.0].clone() {
            let actual_fields = self.process_fields(actual)?;
            let process = matches!(
                self.module.types[actual.0],
                c::Type::ProcessShape { .. } | c::Type::ProcessAlias { .. }
            );
            // Emit the complete projection group before any child transfer.
            let values = actual_fields
                .iter()
                .enumerate()
                .map(|(field, ty)| {
                    self.append_at(
                        block,
                        *ty,
                        if process {
                            c::Operation::ProcessProject {
                                aggregate: value,
                                field,
                            }
                        } else {
                            c::Operation::Project {
                                aggregate: value,
                                field,
                            }
                        },
                    )
                })
                .collect::<Vec<_>>();
            let values = values
                .into_iter()
                .zip(actual_fields)
                .zip(fields)
                .map(|((v, a), e)| self.coerce_process_id(block, v, a, e))
                .collect::<Result<Vec<_>>>()?;
            return Ok(self.append_at(block, expected, c::Operation::ProcessAggregate(values)));
        }
        if matches!(self.module.types[expected.0], c::Type::ProcessAlias { payload } if payload == actual)
        {
            return Ok(self.append_at(block, expected, c::Operation::ProcessBind(value)));
        }
        Err(error(format!(
            "cannot convert process value in `{}` from {:?} to {:?}",
            self.prepared.key.declaration.name,
            self.module.types[actual.0],
            self.module.types[expected.0],
        )))
    }
    pub(super) fn coerce_process_value(&mut self, value: V, expected: c::TypeId) -> Result<V> {
        let actual = self.value(value).ty;
        if actual == expected {
            return Ok(value);
        }
        let id = self.consume(value)?;
        let block = self
            .current
            .ok_or_else(|| error("process transfer after termination"))?
            .index;
        let id = self.coerce_process_id(block, id, actual, expected)?;
        Ok(self.logical(c::Value { id, ty: expected }))
    }
    pub(super) fn join_edge(&mut self, join: &mut Option<Join>, result: V) -> Result<()> {
        let mut shape = self.source_shape(result)?;
        // Unit carries completion of a Type-only branch, never the Type value.
        let mut result = if matches!(result, V::Metadata(_) | V::Evidence(_)) {
            self.unit()?
        } else {
            self.runtime_value(result)?
        };
        if let Some(join) = join.as_mut() {
            // Metadata proof and actual owner masks are separate parts of the
            // same edge. Widen real runtime capabilities even when static
            // metadata shapes already agree; never replace an alias by an owner.
            let left = self.value(join.result).ty;
            let right = self.value(result).ty;
            if left != right {
                if self.module.source_identity(left) != self.module.source_identity(right) {
                    return Err(error(
                        "runtime source identities differ across control-flow exits",
                    ));
                }
                let merged = self.merge_process_types(left, right)?;
                if merged != left {
                    let predecessors = self.module.functions[self.function.0]
                        .blocks
                        .iter()
                        .enumerate()
                        .filter_map(|(index, block)| match &block.terminator {
                            Some(c::Terminator::Br(edge)) if edge.block == join.block => {
                                Some((index, edge.arguments[0]))
                            }
                            _ => None,
                        })
                        .collect::<Vec<_>>();
                    for (index, value) in predecessors {
                        let value = self.coerce_process_id(index, value, left, merged)?;
                        let Some(c::Terminator::Br(edge)) =
                            &mut self.module.functions[self.function.0].blocks[index].terminator
                        else {
                            unreachable!()
                        };
                        edge.arguments[0] = value;
                    }
                    self.module.functions[self.function.0].blocks[join.block.index].parameters[0]
                        .ty = merged;
                    self.state.values[join.result.runtime()?.0].ty = merged;
                    if self.module.ownership(merged) == c::Ownership::Copy {
                        self.state.live.remove(&join.result);
                    }
                }
                result = self.coerce_process_value(result, merged)?;
            }
            if join.shape != shape {
                join.shape = join_metadata_shapes(&join.shape, &shape).ok_or_else(|| {
                    error(format!("frontend value shapes differ across runtime control-flow exits: {:?} / {:?}", join.shape, shape))
                })?;
                shape = join.shape.clone();
            }
        }
        let mut carried: Vec<_> = self
            .state
            .live
            .iter()
            .copied()
            .filter(|v| *v != result)
            .collect();
        carried.sort();
        if join.is_none() {
            let before = self.state.clone();
            let mut types = vec![self.value(result).ty];
            types.extend(carried.iter().map(|v| self.value(*v).ty));
            let (block, parameters) = self.block(&types);
            let result = parameters[0];
            self.restore(&before);
            *join = Some(Join {
                shape,
                block,
                carried: carried.clone(),
                result,
            });
        }
        let join = join.as_ref().unwrap();
        if join.carried != carried {
            return Err(error("branch owner sets disagree"));
        }
        let mut values = vec![result];
        values.extend(carried);
        self.terminate(c::Terminator::Br(self.edge(join.block, &values)?))
    }
    pub(super) fn enter_join(&mut self, join: Join, before: &State) -> Result<V> {
        let parameters = self.module.functions[self.function.0].blocks[join.block.index]
            .parameters
            .clone();
        self.restore(before);
        self.state.live.clear();
        // New logical IDs must never alias handles allocated in another arm.
        let result_index = join.result.runtime()?.0;
        while self.state.values.len() <= result_index {
            self.state.values.push(parameters[0].clone());
        }
        self.state.values[result_index] = parameters[0].clone();
        if self.module.ownership(parameters[0].ty) == c::Ownership::Linear {
            self.state.live.insert(join.result);
        }
        for (v, parameter) in join.carried.iter().zip(parameters.into_iter().skip(1)) {
            self.state.values[v.runtime()?.0] = parameter;
            self.state.live.insert(*v);
        }
        self.current = Some(join.block);
        self.restore_source_value(join.result, &join.shape)
    }
}
