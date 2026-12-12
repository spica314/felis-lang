//! Normal-result equations for regular metadata reconstruction. Unsupported
//! normal edges are absorbing; only an unresolved/nonreturning edge is Bottom.
use super::*;
#[derive(Clone, Debug, PartialEq, Eq)]
enum Proof {
    Bottom,
    Known(SourceShape),
    Unsupported,
}
impl Proof {
    fn join(self, right: Self) -> Self {
        match (self, right) {
            (Self::Unsupported, _) | (_, Self::Unsupported) => Self::Unsupported,
            (Self::Bottom, right) | (right, Self::Bottom) => right,
            (Self::Known(left), Self::Known(right)) => {
                let joined = if shape_graph::recursive(&left) || shape_graph::recursive(&right) {
                    shape_graph::join(&left, &right)
                } else {
                    join_metadata_shapes(&left, &right)
                };
                joined.map(Self::Known).unwrap_or(Self::Unsupported)
            }
        }
    }
}
type Shapes = HashMap<String, SourceShape>;
/// Adapt an actual ordered capture snapshot. Unknown metadata is deliberately
/// not replaced by the declaration initializer. Runtime leaves grant no owner.
pub(super) fn snapshot(
    value: &super::super::frontend_value::FrontendValue,
    ty: &ConcreteType,
    declarations: &super::super::source_types::TypeDeclarations,
    types: &ConcreteTypes,
) -> Option<SourceShape> {
    use super::super::frontend_value::FrontendValue as V;
    if !declarations.contains_metadata(ty).ok()? {
        return Some(SourceShape::Runtime(types.type_id(ty)?));
    }
    Some(match (value, ty) {
        (V::Unknown, _) => SourceShape::Runtime(types.type_id(ty)?),
        (V::Type(value), ConcreteType::Type | ConcreteType::Kind(_)) => {
            SourceShape::Metadata(declarations.resolve(value).ok()?)
        }
        (V::Rc(value), ConcreteType::Rc(payload)) => SourceShape::Rc(
            types.type_id(ty)?,
            Box::new(snapshot(value, payload, declarations, types)?),
        ),
        (V::Array(proof), ConcreteType::Array(element, _)) => SourceShape::Array(
            types.type_id(ty)?,
            match proof {
                StorageEvidence::Empty => StorageEvidence::Empty,
                StorageEvidence::Unknown => StorageEvidence::Unknown,
                StorageEvidence::Known(value) => {
                    StorageEvidence::Known(Box::new(snapshot(value, element, declarations, types)?))
                }
            },
        ),
        (V::Struct(values), ConcreteType::Nominal(id, _)) => SourceShape::Aggregate(
            types.type_id(ty)?,
            declarations
                .struct_fields(*id)
                .ok()?
                .into_iter()
                .map(|(n, t)| {
                    snapshot(
                        values.get(&n)?,
                        &declarations.resolve(&t).ok()?,
                        declarations,
                        types,
                    )
                })
                .collect::<Option<_>>()?,
        ),
        (V::Tuple(values), ConcreteType::Tuple(fields)) if values.len() == fields.len() => {
            SourceShape::Aggregate(
                types.type_id(ty)?,
                values
                    .iter()
                    .zip(fields)
                    .map(|(v, t)| snapshot(v, t, declarations, types))
                    .collect::<Option<_>>()?,
            )
        }
        (V::Variants(values), ConcreteType::Nominal(id, arguments)) => {
            let mut variants = BTreeMap::new();
            for (name, values) in values.iter() {
                let (identity, tag) = declarations.constructor_identity(name).ok()?;
                if &identity != declarations.identity(*id).ok()? {
                    return None;
                }
                let fields = declarations.variant_fields(*id, arguments, tag).ok()?;
                let slots = declarations.pattern_slots(*id, tag).ok()?;
                if slots.len() != values.len() {
                    return None;
                }
                let values = values
                    .iter()
                    .zip(slots)
                    .filter_map(|(v, s)| s.map(|i| (v, i)))
                    .map(|(v, i)| snapshot(v, &fields[i], declarations, types))
                    .collect::<Option<Vec<_>>>()?;
                variants.insert(tag, values);
            }
            SourceShape::Variants(types.type_id(ty)?, variants)
        }
        _ => return None,
    })
}
struct LoopEdges {
    backedges: Vec<Vec<SourceShape>>,
    breaks: Proof,
    empty_break: Option<SourceShape>,
}
struct Analysis<'a> {
    loops: std::cell::RefCell<Vec<LoopEdges>>,
    returns: std::cell::RefCell<Proof>,
    prepared: &'a HashMap<Key, &'a Prepared>,
    summaries: &'a HashMap<Key, Proof>,
    metadata: &'a HashMap<Key, ConcreteType>,
    declarations: &'a super::super::source_types::TypeDeclarations,
    nominals: &'a HashMap<c::TypeId, super::super::source_types::NominalId>,
}
impl Analysis<'_> {
    fn node(&self, p: &Prepared, id: N, env: &mut Shapes) -> Proof {
        let node = &p.checked.nodes()[id.0];
        let runtime = || {
            if p.checked.node_type(id) == &ResolvedSourceType::Never {
                return Proof::Bottom;
            }
            p.types[id.0]
                .map(SourceShape::Runtime)
                .map(Proof::Known)
                .unwrap_or(Proof::Unsupported)
        };
        if let Some(path) = node.path()
            && path.segments.len() == 1
            && let Some(value) = env.get(&path.segments[0].lexeme)
        {
            return Proof::Known(value.clone());
        }
        if let Some(key) = p.calls.get(&id) {
            // Even a fixed Type result does not erase argument control edges.
            // Unsupported normal argument values can be ignored only by an
            // input-independent result; an absent normal edge never can.
            let mut arguments = vec![];
            for child in &node.children {
                match self.node(p, *child, env) {
                    Proof::Bottom => return Proof::Bottom,
                    Proof::Known(value) => arguments.push(Some(value)),
                    Proof::Unsupported => arguments.push(None),
                }
            }
            if let Some(ty) = self.metadata.get(key) {
                return Proof::Known(SourceShape::Metadata(ty.clone()));
            }
            if let Some(summary) = self.summaries.get(key) {
                let template = match summary {
                    Proof::Known(s) => s,
                    other => return other.clone(),
                };
                let Some(mut inputs) = arguments.into_iter().collect::<Option<Vec<_>>>() else {
                    return Proof::Unsupported;
                };
                for name in &self.prepared[key].captures {
                    let Some(shape) = env.get(name) else {
                        return Proof::Unsupported;
                    };
                    inputs.push(shape.clone());
                }
                return shape_graph::instantiate(
                    template,
                    &inputs,
                    self.declarations,
                    self.nominals,
                )
                .map(Proof::Known)
                .unwrap_or(Proof::Unsupported);
            }
            return if p.metadata_nodes.contains(&id) {
                Proof::Unsupported
            } else {
                runtime()
            };
        }
        match &node.kind {
            CheckedNodeKind::Block(block) => {
                let mut scoped = env.clone();
                for child in node.children.iter().take(block.statements.len()) {
                    match self.node(p, *child, &mut scoped) {
                        Proof::Known(_) => (),
                        other => return other,
                    }
                }
                if block.tail.is_some() {
                    self.node(p, *node.children.last().unwrap(), &mut scoped)
                } else {
                    runtime()
                }
            }
            CheckedNodeKind::Statement(Statement::Let(binding)) => {
                let value = match self.node(p, node.children[0], env) {
                    Proof::Known(value) => value,
                    other => return other,
                };
                if self.bind(&binding.binder, value, env).is_none() {
                    return Proof::Unsupported;
                }
                runtime()
            }
            CheckedNodeKind::Statement(Statement::Return(_)) => {
                let value = self.node(p, node.children[0], env);
                let joined = self.returns.borrow().clone().join(value);
                *self.returns.borrow_mut() = joined;
                Proof::Bottom
            }
            CheckedNodeKind::Statement(Statement::Break(_)) => {
                let value = if let Some(child) = node.children.first() {
                    self.node(p, *child, env)
                } else {
                    let loops = self.loops.borrow();
                    let Some(target) = loops.last() else {
                        return Proof::Unsupported;
                    };
                    let Some(value) = &target.empty_break else {
                        return Proof::Unsupported;
                    };
                    Proof::Known(value.clone())
                };
                if matches!(value, Proof::Unsupported) {
                    return value;
                }
                let mut loops = self.loops.borrow_mut();
                let Some(target) = loops.last_mut() else {
                    return Proof::Unsupported;
                };
                target.breaks = target.breaks.clone().join(value);
                Proof::Bottom
            }
            CheckedNodeKind::Statement(Statement::Continue(_)) => {
                let mut values = vec![];
                for child in &node.children {
                    match self.node(p, *child, env) {
                        Proof::Known(value) => values.push(value),
                        other => return other,
                    }
                }
                let mut loops = self.loops.borrow_mut();
                let Some(target) = loops.last_mut() else {
                    return Proof::Unsupported;
                };
                target.backedges.push(values);
                Proof::Bottom
            }
            CheckedNodeKind::Loop(loop_) => {
                let mut initial = vec![];
                for child in node.children.iter().take(loop_.parameters.len()) {
                    match self.node(p, *child, env) {
                        Proof::Known(value) => initial.push(value),
                        other => return other,
                    }
                }
                let runtime = p.types[id.0];
                let body = *node.children.last().unwrap();
                let result = loop_equations::solve(
                    initial,
                    |states| {
                        let mut scoped = env.clone();
                        scoped.extend(
                            loop_
                                .parameters
                                .iter()
                                .map(|p| p.binder.name.clone())
                                .zip(states.iter().cloned()),
                        );
                        self.loops.borrow_mut().push(LoopEdges {
                            backedges: vec![],
                            breaks: Proof::Bottom,
                            empty_break: runtime.map(SourceShape::Runtime),
                        });
                        let normal = self.node(p, body, &mut scoped);
                        let edges = self.loops.borrow_mut().pop().unwrap();
                        if matches!(normal, Proof::Unsupported) {
                            return Err(());
                        }
                        Ok((edges.backedges, edges.breaks))
                    },
                    |a, b| match Proof::Known(a).join(Proof::Known(b)) {
                        Proof::Known(value) => Ok(value),
                        _ => Err(()),
                    },
                    || (),
                );
                result
                    .map(|(_, result)| result)
                    .unwrap_or(Proof::Unsupported)
            }
            CheckedNodeKind::Statement(_) => {
                for child in &node.children {
                    match self.node(p, *child, env) {
                        Proof::Known(_) => (),
                        other => return other,
                    }
                }
                runtime()
            }
            CheckedNodeKind::Branch(_) => {
                if matches!(
                    self.node(p, node.children[0], &mut env.clone()),
                    Proof::Bottom
                ) {
                    return Proof::Bottom;
                }
                let literal = p.checked.literal_branch(id);
                let arms: Vec<_> = if let Some(value) = literal {
                    node.children
                        .get(if value { 1 } else { 2 })
                        .copied()
                        .into_iter()
                        .collect()
                } else {
                    node.children[1..].to_vec()
                };
                let result = arms.into_iter().fold(Proof::Bottom, |result, arm| {
                    result.join(self.node(p, arm, &mut env.clone()))
                });
                if node.children.len() < 3 && literal != Some(true) {
                    result.join(runtime())
                } else {
                    result
                }
            }
            CheckedNodeKind::Expression(term) => {
                match super::super::ungroup(term) {
                    Term::Block(_) | Term::If(_) | Term::Loop(_) => {
                        return self.node(p, node.children[0], env);
                    }
                    Term::StructLiteral { fields, .. } => {
                        let Some(ty) = p.types[id.0] else {
                            return Proof::Unsupported;
                        };
                        let Some(nominal) = self.nominals.get(&ty) else {
                            return Proof::Unsupported;
                        };
                        let mut result = vec![None; fields.len()];
                        for (field, child) in fields.iter().zip(&node.children) {
                            let index =
                                match self.declarations.struct_field_index(*nominal, &field.name) {
                                    Ok(i) => i,
                                    Err(_) => return Proof::Unsupported,
                                };
                            match self.node(p, *child, env) {
                                Proof::Known(value) => result[index] = Some(value),
                                other => return other,
                            }
                        }
                        return result
                            .into_iter()
                            .collect::<Option<Vec<_>>>()
                            .map(|fields| Proof::Known(SourceShape::Aggregate(ty, fields)))
                            .unwrap_or(Proof::Unsupported);
                    }
                    Term::Tuple(_) => {
                        let mut result = vec![];
                        for child in &node.children {
                            match self.node(p, *child, env) {
                                Proof::Known(value) => result.push(value),
                                other => return other,
                            }
                        }
                        return p.types[id.0]
                            .map(|ty| Proof::Known(SourceShape::Aggregate(ty, result)))
                            .unwrap_or(Proof::Unsupported);
                    }
                    Term::FieldAccess { field, .. } => {
                        let value = match self.node(p, node.children[0], env) {
                            Proof::Known(value) => value,
                            other => return other,
                        };
                        let SourceShape::Aggregate(ty, fields) = value.unfolded() else {
                            return Proof::Unsupported;
                        };
                        return self
                            .nominals
                            .get(&ty)
                            .and_then(|nominal| {
                                self.declarations.struct_field_index(*nominal, field).ok()
                            })
                            .and_then(|i| fields.get(i))
                            .cloned()
                            .map(Proof::Known)
                            .unwrap_or(Proof::Unsupported);
                    }
                    _ => (),
                }
                let mut fields = vec![];
                for child in &node.children {
                    match self.node(p, *child, env) {
                        Proof::Known(value) => fields.push(value),
                        other => return other,
                    }
                }
                if let Some(ResolvedCall::Constructor { variant, .. }) = p.checked.call(id) {
                    return p.types[id.0]
                        .map(|ty| Proof::Known(SourceShape::Variant(ty, *variant, fields)))
                        .unwrap_or(Proof::Unsupported);
                }
                if let Some(ResolvedCall::Builtin(name)) = p.checked.call(id)
                    && name == "rc_new"
                {
                    return p.types[id.0]
                        .zip(fields.into_iter().next())
                        .map(|(ty, payload)| Proof::Known(SourceShape::Rc(ty, Box::new(payload))))
                        .unwrap_or(Proof::Unsupported);
                }
                if let Some(ResolvedCall::Builtin(name)) = p.checked.call(id) {
                    if matches!(name.as_str(), "array_new" | "arrayvl_new") {
                        return p.types[id.0]
                            .map(|ty| Proof::Known(SourceShape::Array(ty, StorageEvidence::Empty)))
                            .unwrap_or(Proof::Unsupported);
                    }
                    if let Some(SourceShape::Array(ty, proof)) =
                        fields.first().map(SourceShape::unfolded)
                    {
                        let array = SourceShape::Array(ty, proof.clone());
                        let shape = match name.as_str() {
                            "array_set" if fields.len() == 3 => Some(SourceShape::Array(
                                ty,
                                proof.merge(
                                    &StorageEvidence::Known(Box::new(fields[2].clone())),
                                    |l, r| join_metadata_shapes(l, r).map(Box::new),
                                ),
                            )),
                            "array_get" | "array_share_get" => match proof {
                                StorageEvidence::Known(value) => p.types[id.0]
                                    .map(|ty| SourceShape::Aggregate(ty, vec![array, *value])),
                                _ => None,
                            },
                            "array_validate_prefix" | "arrayvl_resize" => Some(array),
                            _ => None,
                        };
                        if let Some(shape) = shape {
                            return Proof::Known(shape);
                        }
                    }
                }
                if matches!(
                    p.checked.node_type(id),
                    ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
                ) {
                    let substitutions = p
                        .type_parameter_names
                        .iter()
                        .cloned()
                        .zip(p.key.arguments.iter().cloned())
                        .collect();
                    return p
                        .checked
                        .type_arguments(id)
                        .first()
                        .and_then(|ty| {
                            self.declarations
                                .concretize_checked(ty, &substitutions)
                                .ok()
                        })
                        .map(|ty| Proof::Known(SourceShape::Metadata(ty)))
                        .unwrap_or(Proof::Unsupported);
                }
                if p.metadata_nodes.contains(&id) {
                    Proof::Unsupported
                } else {
                    runtime()
                }
            }
        }
    }
    fn bind(&self, pattern: &BindingPattern, shape: SourceShape, env: &mut Shapes) -> Option<()> {
        match pattern {
            BindingPattern::Name(name) => {
                env.insert(name.clone(), shape);
            }
            BindingPattern::Wildcard => (),
            BindingPattern::Tuple(patterns) => {
                let SourceShape::Aggregate(_, fields) = shape.unfolded() else {
                    return None;
                };
                if patterns.len() != fields.len() {
                    return None;
                }
                for (pattern, shape) in patterns.iter().zip(fields) {
                    self.bind(pattern, shape, env)?;
                }
            }
            BindingPattern::Struct { fields, .. } => {
                let SourceShape::Aggregate(ty, shapes) = shape.unfolded() else {
                    return None;
                };
                let nominal = self.nominals.get(&ty)?;
                for (name, pattern) in fields {
                    self.bind(
                        pattern,
                        shapes
                            .get(self.declarations.struct_field_index(*nominal, name).ok()?)?
                            .clone(),
                        env,
                    )?;
                }
            }
        }
        Some(())
    }
}
fn parameter(
    ty: &ConcreteType,
    index: usize,
    path: Vec<super::super::return_provenance::Field>,
    declarations: &super::super::source_types::TypeDeclarations,
    types: &ConcreteTypes,
    active: &mut std::collections::HashSet<ConcreteType>,
) -> Option<SourceShape> {
    use super::super::return_provenance::{Field, Origin};
    let origin = if path.is_empty() {
        Origin::parameter(index)
    } else {
        Origin::Projected(BTreeSet::from([(index, path.clone())]))
    };
    if matches!(ty, ConcreteType::Type | ConcreteType::Kind(_)) {
        return Some(SourceShape::Evidence(origin));
    }
    let runtime = types.type_id(ty)?;
    if !active.insert(ty.clone()) {
        return Some(SourceShape::Parameter(runtime, origin));
    }
    let shape = match ty {
        ConcreteType::Nominal(id, _) if declarations.struct_fields(*id).is_ok() => {
            let mut fields = vec![];
            for (name, ty) in declarations.struct_fields(*id).ok()? {
                let mut path = path.clone();
                path.push(Field::Name(name));
                fields.push(parameter(
                    &declarations.resolve(&ty).ok()?,
                    index,
                    path,
                    declarations,
                    types,
                    active,
                )?);
            }
            SourceShape::Aggregate(runtime, fields)
        }
        ConcreteType::Tuple(fields) => SourceShape::Aggregate(
            runtime,
            fields
                .iter()
                .enumerate()
                .map(|(i, ty)| {
                    let mut path = path.clone();
                    path.push(Field::Index(i));
                    parameter(ty, index, path, declarations, types, active)
                })
                .collect::<Option<_>>()?,
        ),
        ConcreteType::Rc(payload) => {
            let mut path = path;
            path.push(Field::RcPayload);
            SourceShape::Rc(
                runtime,
                Box::new(parameter(
                    payload,
                    index,
                    path,
                    declarations,
                    types,
                    active,
                )?),
            )
        }
        _ if declarations.contains_metadata(ty).ok()? => SourceShape::Parameter(runtime, origin),
        _ => SourceShape::Runtime(runtime),
    };
    active.remove(ty);
    Some(shape)
}

pub(super) fn solve(
    prepared: &[Prepared],
    declarations: &super::super::source_types::TypeDeclarations,
    types: &ConcreteTypes,
    metadata: &HashMap<Key, ConcreteType>,
    imports: &HashMap<String, ConcreteType>,
) -> HashMap<Key, SourceShape> {
    let candidates: Vec<_> = prepared
        .iter()
        .filter(|p| {
            p.signature
                .result
                .as_ref()
                .is_some_and(|ty| declarations.contains_metadata(ty).unwrap_or(false))
        })
        .collect();
    let functions = prepared.iter().map(|p| (p.key.clone(), p)).collect();
    let nominals = types.nominal_types();
    let mut summaries: HashMap<_, _> = candidates
        .iter()
        .map(|p| (p.key.clone(), Proof::Bottom))
        .collect();
    loop {
        let mut changed = false;
        for p in &candidates {
            let mut env = Shapes::new();
            let mut supported = true;
            for (i, (name, ty)) in p
                .parameter_names
                .iter()
                .zip(&p.signature.parameters)
                .enumerate()
            {
                if let Some(shape) = p.input_shapes.get(i).and_then(Clone::clone).or_else(|| {
                    parameter(ty, i, vec![], declarations, types, &mut Default::default())
                }) {
                    env.insert(name.clone(), shape);
                } else {
                    supported = false;
                }
            }
            for (index, name) in p.captures.iter().enumerate() {
                if let Some(shape) = imports.get(name).and_then(|ty| {
                    if let Some(value) = p.key.context.get(name)
                        && let Some(shape) = snapshot(value, ty, declarations, types)
                    {
                        return Some(shape);
                    }
                    parameter(
                        ty,
                        p.parameter_names.len() + index,
                        vec![],
                        declarations,
                        types,
                        &mut Default::default(),
                    )
                }) {
                    env.insert(name.clone(), shape);
                } else {
                    supported = false;
                }
            }
            for (name, ty) in p.type_parameter_names.iter().zip(&p.key.arguments) {
                env.insert(name.clone(), SourceShape::Metadata(ty.clone()));
            }
            let value = if supported {
                let analysis = Analysis {
                    loops: Default::default(),
                    returns: std::cell::RefCell::new(Proof::Bottom),
                    prepared: &functions,
                    summaries: &summaries,
                    metadata,
                    declarations,
                    nominals: &nominals,
                };
                let normal = analysis.node(p, p.checked.root(), &mut env);
                let returned = analysis.returns.into_inner();
                normal.join(returned)
            } else {
                Proof::Unsupported
            };
            let value = summaries[&p.key].clone().join(value);
            if value != summaries[&p.key] {
                summaries.insert(p.key.clone(), value);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    summaries
        .into_iter()
        .filter_map(|(key, value)| match value {
            Proof::Known(shape) => Some((key, shape)),
            _ => None,
        })
        .collect()
}
