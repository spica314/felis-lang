//! Metadata-only control-flow analysis. Scalar expressions are never emitted or
//! evaluated here. Runtime ownership remains the responsibility of process_flow.
use super::*;
type Shapes = HashMap<String, SourceShape>;
#[derive(Default)]
struct Edges {
    backedges: Vec<Vec<SourceShape>>,
    breaks: Option<SourceShape>,
}
fn join(left: SourceShape, right: SourceShape) -> Result<SourceShape> {
    (if shape_graph::recursive(&left) || shape_graph::recursive(&right) {
        shape_graph::join(&left, &right)
    } else {
        join_metadata_shapes(&left, &right)
    })
    .ok_or_else(|| error("metadata loop backedge changes incompatible frontend Type evidence"))
}
fn bind(
    pattern: &BindingPattern,
    shape: SourceShape,
    env: &mut Shapes,
    emitter: &Emitter<'_>,
) -> Result<()> {
    let shape = shape.unfolded();
    match pattern {
        BindingPattern::Name(name) => {
            env.insert(name.clone(), shape);
        }
        BindingPattern::Wildcard => (),
        BindingPattern::Tuple(patterns) => {
            let SourceShape::Aggregate(_, fields) = shape else {
                return Err(error("metadata flow tuple binding"));
            };
            if fields.len() != patterns.len() {
                return Err(error("metadata flow tuple arity"));
            }
            for (p, shape) in patterns.iter().zip(fields) {
                bind(p, shape, env, emitter)?;
            }
        }
        BindingPattern::Struct { fields, .. } => {
            let SourceShape::Aggregate(ty, shapes) = shape else {
                return Err(error("metadata flow struct binding"));
            };
            let nominal = emitter
                .nominals
                .get(&emitter.module.source_identity(ty))
                .ok_or_else(|| error("metadata flow struct identity"))?;
            for (name, p) in fields {
                let index = emitter.declarations.struct_field_index(*nominal, name)?;
                bind(
                    p,
                    shapes
                        .get(index)
                        .ok_or_else(|| error("metadata flow field index"))?
                        .clone(),
                    env,
                    emitter,
                )?;
            }
        }
    }
    Ok(())
}
fn pattern_bind(
    pattern: &ResolvedPattern,
    shape: SourceShape,
    env: &mut Shapes,
    emitter: &Emitter<'_>,
) -> Result<bool> {
    let shape = shape.unfolded();
    match pattern {
        ResolvedPattern::Product { fields, names } => {
            let shapes = match shape {
                SourceShape::Aggregate(_, fs) => fs,
                SourceShape::Runtime(ty) => {
                    let types = emitter.fields(ty)?;
                    emitter
                        .product_slots(ty, fields.len(), names)?
                        .into_iter()
                        .map(|slot| match slot {
                            Some(slot) => SourceShape::Runtime(types[slot]),
                            None => SourceShape::Evidence(
                                super::super::return_provenance::Origin::Opaque,
                            ),
                        })
                        .collect()
                }
                _ => return Err(error("product pattern requires aggregate evidence")),
            };
            if fields.len() != shapes.len() {
                return Err(error("product pattern shape arity"));
            }
            for (p, s) in fields.iter().zip(shapes) {
                if !pattern_bind(p, s, env, emitter)? {
                    return Ok(false);
                }
            }
            Ok(true)
        }
        ResolvedPattern::Wildcard => Ok(true),
        ResolvedPattern::Binding(name) => {
            env.insert(name.clone(), shape);
            Ok(true)
        }
        ResolvedPattern::Constructor {
            variant, fields, ..
        } => {
            let shapes = match shape {
                SourceShape::Variant(_, tag, shapes) => {
                    if tag != *variant {
                        return Ok(false);
                    }
                    shapes
                }
                SourceShape::Variants(_, mut variants) => {
                    let Some(shapes) = variants.remove(variant) else {
                        return Ok(false);
                    };
                    shapes
                }
                SourceShape::Runtime(ty) => match &emitter.module.types
                    [emitter.module.process_payload(ty).0]
                {
                    c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => variants
                        .get(*variant)
                        .ok_or_else(|| error("metadata flow pattern tag"))?
                        .fields
                        .iter()
                        .map(|ty| SourceShape::Runtime(*ty))
                        .collect(),
                    _ if fields.is_empty() => vec![],
                    _ => return Err(error("metadata flow pattern requires proven payload")),
                },
                _ => return Err(error("metadata flow pattern requires variant evidence")),
            };
            if fields.len() != shapes.len() {
                return Err(error("metadata flow pattern arity"));
            }
            for (pattern, shape) in fields.iter().zip(shapes) {
                if !pattern_bind(pattern, shape, env, emitter)? {
                    return Ok(false);
                }
            }
            Ok(true)
        }
    }
}
impl Emitter<'_> {
    /// Read a deferred binding's checked type without forcing its scalar code.
    fn static_shape(&self, value: V) -> Result<SourceShape> {
        if let Some(shape) = self.storage_shape(value) {
            return Ok(shape);
        }
        if let Some(shape) = self.runtime_shapes.get(&value) {
            return Ok(shape.clone());
        }
        Ok(match value {
            V::Deferred(index) => {
                let (prepared, id, _) = &self.deferred[index.0];
                SourceShape::Runtime(
                    prepared.types[id.0].ok_or_else(|| error("deferred metadata flow type"))?,
                )
            }
            V::Metadata(index) => SourceShape::Metadata(self.metadata[index.0].clone()),
            V::Evidence(index) => SourceShape::Evidence(self.evidence[index.0].clone()),
            V::Aggregate(index) => {
                let (ty, fields) = &self.aggregates[index.0];
                SourceShape::Aggregate(
                    *ty,
                    fields
                        .iter()
                        .map(|v| self.static_shape(*v))
                        .collect::<Result<_>>()?,
                )
            }
            V::Variant(index) => {
                let (ty, tag, fields) = &self.variants[index.0];
                SourceShape::Variant(
                    *ty,
                    *tag,
                    fields
                        .iter()
                        .map(|v| self.static_shape(*v))
                        .collect::<Result<_>>()?,
                )
            }
            V::Runtime(_) => {
                SourceShape::Runtime(self.module.source_identity(self.value(value).ty))
            }
        })
    }
    pub(super) fn metadata_loop_shapes(
        &mut self,
        id: N,
        env: &Env,
        initial: Vec<SourceShape>,
    ) -> Result<Vec<SourceShape>> {
        let env = env
            .iter()
            .map(|(n, v)| Ok((n.clone(), self.static_shape(*v)?)))
            .collect::<Result<_>>()?;
        Ok(self.shape_loop(id, &env, initial)?.0)
    }
    fn shape_loop(
        &mut self,
        id: N,
        env: &Shapes,
        states: Vec<SourceShape>,
    ) -> Result<(Vec<SourceShape>, Option<SourceShape>)> {
        let node = &self.prepared.checked.nodes()[id.0];
        let CheckedNodeKind::Loop(loop_) = &node.kind else {
            return Err(error("metadata flow loop node"));
        };
        let names: Vec<_> = loop_
            .parameters
            .iter()
            .map(|p| p.binder.name.clone())
            .collect();
        let body = *node.children.last().unwrap();
        loop_equations::solve(
            states,
            |states| {
                let mut scoped = env.clone();
                scoped.extend(names.iter().cloned().zip(states.iter().cloned()));
                let mut edges = Edges::default();
                self.shape_node(body, &mut scoped, &mut edges)?;
                Ok((edges.backedges, edges.breaks))
            },
            join,
            || error("metadata flow continue arity"),
        )
    }

    fn shape_node(
        &mut self,
        id: N,
        env: &mut Shapes,
        edges: &mut Edges,
    ) -> Result<Option<SourceShape>> {
        let node = &self.prepared.checked.nodes()[id.0];
        let children = node.children.clone();
        let kind = node.kind.clone();
        if let Some(path) = node.path()
            && path.segments.len() == 1
            && let Some(shape) = env.get(&path.segments[0].lexeme)
        {
            return Ok(Some(shape.clone()));
        }
        let unit_type = self.module.intern_type(c::Type::Unit);
        let unit = || SourceShape::Runtime(unit_type);
        match kind {
            CheckedNodeKind::Block(block) => {
                let mut scoped = env.clone();
                for child in children.iter().take(block.statements.len()) {
                    if self.shape_node(*child, &mut scoped, edges)?.is_none() {
                        return Ok(None);
                    }
                }
                if block.tail.is_some() {
                    self.shape_node(*children.last().unwrap(), &mut scoped, edges)
                } else {
                    Ok(Some(unit()))
                }
            }
            CheckedNodeKind::Statement(Statement::Return(_)) => {
                self.shape_node(children[0], env, edges)?;
                Ok(None)
            }
            CheckedNodeKind::Statement(Statement::Continue(_)) => {
                let mut values = vec![];
                for child in children {
                    let Some(shape) = self.shape_node(child, env, edges)? else {
                        return Ok(None);
                    };
                    values.push(shape);
                }
                edges.backedges.push(values);
                Ok(None)
            }
            CheckedNodeKind::Statement(Statement::Break(_)) => {
                let value = if let Some(child) = children.first() {
                    let Some(value) = self.shape_node(*child, env, edges)? else {
                        return Ok(None);
                    };
                    value
                } else {
                    unit()
                };
                edges.breaks = Some(match edges.breaks.take() {
                    Some(previous) => join(previous, value)?,
                    None => value,
                });
                Ok(None)
            }
            CheckedNodeKind::Statement(Statement::Let(binding)) => {
                let Some(shape) = self.shape_node(children[0], env, edges)? else {
                    return Ok(None);
                };
                bind(&binding.binder, shape, env, self)?;
                Ok(Some(unit()))
            }
            CheckedNodeKind::Statement(_) => {
                for child in children {
                    if self.shape_node(child, env, edges)?.is_none() {
                        return Ok(None);
                    }
                }
                Ok(Some(unit()))
            }
            CheckedNodeKind::Branch(_) => {
                if self.shape_node(children[0], env, edges)?.is_none() {
                    return Ok(None);
                }
                let arms = if let Some(value) = self.prepared.checked.literal_branch(id) {
                    children
                        .get(if value { 1 } else { 2 })
                        .copied()
                        .into_iter()
                        .collect::<Vec<_>>()
                } else {
                    children[1..].to_vec()
                };
                let mut result = (children.len() == 2
                    && self.prepared.checked.literal_branch(id) != Some(true))
                .then(unit);
                for arm in arms {
                    if let Some(value) = self.shape_node(arm, &mut env.clone(), edges)? {
                        result = Some(match result {
                            Some(previous) => join(previous, value)?,
                            None => value,
                        });
                    }
                }
                Ok(result)
            }
            CheckedNodeKind::Loop(loop_) => {
                let mut initial = vec![];
                for child in children.iter().take(loop_.parameters.len()) {
                    let Some(value) = self.shape_node(*child, env, edges)? else {
                        return Ok(None);
                    };
                    initial.push(value);
                }
                Ok(self.shape_loop(id, env, initial)?.1)
            }
            CheckedNodeKind::Expression(term) => {
                match super::super::ungroup(&term) {
                    Term::Block(_) | Term::If(_) | Term::Loop(_) => {
                        return self.shape_node(children[0], env, edges);
                    }
                    Term::Match(_) => {
                        let Some(scrutinee) = self.shape_node(children[0], env, edges)? else {
                            return Ok(None);
                        };
                        let patterns = self
                            .prepared
                            .checked
                            .patterns(id)
                            .ok_or_else(|| error("metadata flow match patterns"))?
                            .to_vec();
                        let mut result = None;
                        for (index, child) in self.prepared.checked.demanded_match_arms(id) {
                            let mut scoped = env.clone();
                            if !pattern_bind(
                                &patterns[index],
                                scrutinee.clone(),
                                &mut scoped,
                                self,
                            )? {
                                continue;
                            }
                            if let Some(value) = self.shape_node(child, &mut scoped, edges)? {
                                result = Some(match result {
                                    Some(previous) => join(previous, value)?,
                                    None => value,
                                });
                            }
                            if !self
                                .prepared
                                .checked
                                .match_guards(id)
                                .get(index)
                                .is_some_and(Option::is_some)
                                && matches!(
                                    patterns[index],
                                    ResolvedPattern::Binding(_) | ResolvedPattern::Wildcard
                                )
                            {
                                break;
                            }
                        }
                        return Ok(result);
                    }
                    Term::StructLiteral { fields, .. } => {
                        let ty = self.ty(id)?;
                        let nominal = self
                            .nominals
                            .get(&ty)
                            .ok_or_else(|| error("metadata flow nominal identity"))?;
                        let mut shapes = vec![None; fields.len()];
                        for (field, child) in fields.iter().zip(children) {
                            let index = self
                                .declarations
                                .struct_field_index(*nominal, &field.name)?;
                            let Some(shape) = self.shape_node(child, env, edges)? else {
                                return Ok(None);
                            };
                            shapes[index] = Some(shape);
                        }
                        return Ok(Some(SourceShape::Aggregate(
                            ty,
                            shapes
                                .into_iter()
                                .collect::<Option<_>>()
                                .ok_or_else(|| error("metadata flow missing struct field"))?,
                        )));
                    }
                    Term::Tuple(_) => {
                        let mut shapes = vec![];
                        for child in children {
                            let Some(shape) = self.shape_node(child, env, edges)? else {
                                return Ok(None);
                            };
                            shapes.push(shape);
                        }
                        return Ok(Some(SourceShape::Aggregate(self.ty(id)?, shapes)));
                    }
                    Term::FieldAccess { field, .. } => {
                        let Some(SourceShape::Aggregate(ty, fields)) = self
                            .shape_node(children[0], env, edges)?
                            .map(|s| s.unfolded())
                        else {
                            return Err(error(
                                "metadata flow projection requires proven aggregate",
                            ));
                        };
                        let nominal = self
                            .nominals
                            .get(&self.module.source_identity(ty))
                            .ok_or_else(|| error("metadata flow projection identity"))?;
                        let index = self.declarations.struct_field_index(*nominal, field)?;
                        return Ok(Some(
                            fields
                                .get(index)
                                .ok_or_else(|| error("metadata flow projection index"))?
                                .clone(),
                        ));
                    }
                    _ => (),
                }
                if let Some(ResolvedCall::Constructor {
                    declaration,
                    variant,
                }) = self.prepared.checked.call(id)
                {
                    let _ = declaration;
                    let tag = *variant;
                    let mut fields = vec![];
                    for child in children {
                        let Some(shape) = self.shape_node(child, env, edges)? else {
                            return Ok(None);
                        };
                        fields.push(shape);
                    }
                    return Ok(Some(SourceShape::Variant(self.ty(id)?, tag, fields)));
                }
                if let Some(ResolvedCall::Builtin(name)) = self.prepared.checked.call(id).cloned()
                    && (matches!(
                        name.as_str(),
                        "rc_new" | "rc_read" | "rc_read_shared" | "rc_share"
                    ) || name.starts_with("rc_read:"))
                {
                    let Some(value) = self.shape_node(children[0], env, edges)? else {
                        return Ok(None);
                    };
                    let shape = if name == "rc_new" {
                        if value.contains_metadata() {
                            SourceShape::Rc(self.ty(id)?, Box::new(value))
                        } else {
                            SourceShape::Runtime(self.ty(id)?)
                        }
                    } else if name == "rc_share" {
                        SourceShape::Aggregate(self.ty(id)?, vec![value.clone(), value])
                    } else {
                        let SourceShape::Rc(_, payload) = value.unfolded() else {
                            return Err(error(
                                "metadata loop Rc read requires proven payload evidence",
                            ));
                        };
                        SourceShape::Aggregate(self.ty(id)?, vec![value.clone(), *payload])
                    };
                    return Ok(Some(shape));
                }
                if let Some(key) = self.prepared.calls.get(&id) {
                    if let Some(ty) = self.metadata_results.get(key).cloned() {
                        // A fixed metadata value has no operand, but its source
                        // arguments still contribute break/continue/exit edges.
                        for child in &children {
                            if self.shape_node(*child, env, edges)?.is_none() {
                                return Ok(None);
                            }
                        }
                        return Ok(Some(SourceShape::Metadata(ty)));
                    }
                    if let Some(template) =
                        self.prepared_functions[key].result_evidence.shape.clone()
                    {
                        let mut inputs = vec![];
                        for child in &children {
                            let Some(shape) = self.shape_node(*child, env, edges)? else {
                                return Ok(None);
                            };
                            inputs.push(shape);
                        }
                        for name in &self.captures[key] {
                            inputs.push(
                                env.get(name)
                                    .ok_or_else(|| error("regular metadata flow capture"))?
                                    .clone(),
                            );
                        }
                        return shape_graph::instantiate(
                            &template,
                            &inputs,
                            self.declarations,
                            self.nominals,
                        )
                        .ok_or_else(|| error("regular metadata flow input evidence"))
                        .map(Some);
                    }
                    if let Some(origin) = self.prepared_functions[key]
                        .result_evidence
                        .parameters
                        .clone()
                    {
                        let mut inputs = vec![];
                        for child in children {
                            let Some(shape) = self.shape_node(child, env, edges)? else {
                                return Ok(None);
                            };
                            inputs.push(shape);
                        }
                        for name in &self.captures[key] {
                            inputs.push(
                                env.get(name)
                                    .ok_or_else(|| error("metadata flow missing capture"))?
                                    .clone(),
                            );
                        }
                        let source = self.prepared_functions[key]
                            .signature
                            .result
                            .clone()
                            .ok_or_else(|| error("metadata flow result type"))?;
                        return self
                            .origin_shape(&origin, &source, self.ty(id)?, Some(&inputs))
                            .map(Some);
                    }
                }
                if matches!(
                    self.prepared.checked.node_type(id),
                    ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
                ) {
                    let substitutions = self
                        .prepared
                        .type_parameter_names
                        .iter()
                        .cloned()
                        .zip(self.prepared.key.arguments.iter().cloned())
                        .collect();
                    let ty = self
                        .prepared
                        .checked
                        .type_arguments(id)
                        .first()
                        .ok_or_else(|| {
                            error("metadata flow requires static frontend Type evidence")
                        })?;
                    return Ok(Some(SourceShape::Metadata(
                        self.declarations.concretize_checked(ty, &substitutions)?,
                    )));
                }
                for child in children {
                    if self.shape_node(child, env, edges)?.is_none() {
                        return Ok(None);
                    }
                }
                if self.prepared.checked.node_type(id) == &ResolvedSourceType::Never {
                    return Ok(None);
                }
                if self.prepared.metadata_nodes.contains(&id) {
                    return Err(error(
                        "metadata loop widening requires a proven finite frontend value graph for this expression",
                    ));
                }
                Ok(Some(SourceShape::Runtime(self.ty(id)?)))
            }
        }
    }
}
