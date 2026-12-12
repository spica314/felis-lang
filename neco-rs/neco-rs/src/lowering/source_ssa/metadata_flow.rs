//! Finite normal-return provenance. Bottom denotes no known normal-return edge,
//! not a fake metadata value. Whole-parameter alternatives form a finite set;
//! unsupported normal edges become opaque monotonically.
use super::*;

use super::super::return_provenance::{Field, Origin};
fn merge(left: Origin, right: Origin) -> Origin {
    left.merge(right)
}
pub(super) fn parameter(
    ty: &ConcreteType,
    index: usize,
    declarations: &super::super::source_types::TypeDeclarations,
) -> Origin {
    fn visit(
        ty: &ConcreteType,
        index: usize,
        path: Vec<Field>,
        d: &super::super::source_types::TypeDeclarations,
        active: &mut std::collections::HashSet<ConcreteType>,
    ) -> Origin {
        if !active.insert(ty.clone()) {
            return Origin::Opaque;
        }
        let value = match ty {
            ConcreteType::Nominal(id, _) if d.struct_fields(*id).is_ok() => Origin::Struct(
                d.struct_fields(*id)
                    .unwrap()
                    .into_iter()
                    .map(|(n, ty)| {
                        let mut next = path.clone();
                        next.push(Field::Name(n.clone()));
                        let value = d
                            .resolve(&ty)
                            .map(|ty| visit(&ty, index, next, d, active))
                            .unwrap_or(Origin::Opaque);
                        (n, value)
                    })
                    .collect(),
            ),
            ConcreteType::Rc(payload) => {
                let mut next = path;
                next.push(Field::RcPayload);
                Origin::Rc(Box::new(visit(payload, index, next, d, active)))
            }
            ConcreteType::Tuple(fields) => Origin::Tuple(
                fields
                    .iter()
                    .enumerate()
                    .map(|(i, ty)| {
                        let mut next = path.clone();
                        next.push(Field::Index(i));
                        visit(ty, index, next, d, active)
                    })
                    .collect(),
            ),
            ConcreteType::Scalar(_) | ConcreteType::Unit if !path.is_empty() => Origin::Opaque,
            _ if path.is_empty() => Origin::parameter(index),
            _ => Origin::Projected(BTreeSet::from([(index, path)])),
        };
        active.remove(ty);
        value
    }
    visit(ty, index, vec![], declarations, &mut Default::default())
}
pub(super) fn solve(
    prepared: &[Prepared],
    declarations: &super::super::source_types::TypeDeclarations,
    imports: &HashMap<String, ConcreteType>,
    metadata: &HashMap<Key, ConcreteType>,
) -> Result<HashMap<Key, Origin>> {
    let mut tracked = Vec::new();
    for p in prepared {
        if p.signature
            .result
            .as_ref()
            .map(|t| declarations.contains_metadata(t))
            .transpose()?
            .unwrap_or(false)
        {
            tracked.push(p);
        }
    }
    let mut summaries: HashMap<_, _> = tracked
        .iter()
        .map(|p| (p.key.clone(), Origin::Bottom))
        .collect();
    loop {
        let mut changed = false;
        for p in &tracked {
            let mut env: HashMap<String, Origin> = p
                .parameter_names
                .iter()
                .enumerate()
                .map(|(i, name)| {
                    (
                        name.clone(),
                        parameter(&p.signature.parameters[i], i, declarations),
                    )
                })
                .collect();
            for name in &p.captures {
                env.insert(
                    name.clone(),
                    parameter(&imports[name], 0, declarations).captured_schema(name),
                );
            }
            for (name, ty) in p.type_parameter_names.iter().zip(&p.key.arguments) {
                env.insert(name.clone(), Origin::Fixed(ty.clone()));
            }
            let result_type = p.signature.result.as_ref().unwrap();
            let schema = parameter(result_type, 0, declarations);
            let result = node(
                p,
                p.checked.root(),
                &mut env,
                &summaries,
                declarations,
                metadata,
            )
            .constrain(&schema);
            let result = merge(summaries[&p.key].clone(), result);
            if summaries[&p.key] != result {
                summaries.insert(p.key.clone(), result);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    Ok(summaries
        .into_iter()
        .filter_map(|(key, result)| match result {
            result @ (Origin::Parameters(_)
            | Origin::Struct(_)
            | Origin::Tuple(_)
            | Origin::Projected(_)
            | Origin::Captured(_)
            | Origin::Rc(_)) => {
                let p = prepared.iter().find(|p| p.key == key).unwrap();
                let result = result.bind_captures(&mut |name| {
                    p.captures
                        .iter()
                        .position(|n| n == name)
                        .map(|index| {
                            parameter(
                                &imports[name],
                                p.parameter_names.len() + index,
                                declarations,
                            )
                        })
                        .unwrap_or(Origin::Opaque)
                });
                Some((key, result))
            }
            _ => None,
        })
        .collect())
}
fn node(
    p: &Prepared,
    id: N,
    env: &mut HashMap<String, Origin>,
    summaries: &HashMap<Key, Origin>,
    declarations: &super::super::source_types::TypeDeclarations,
    metadata: &HashMap<Key, ConcreteType>,
) -> Origin {
    let value = &p.checked.nodes()[id.0];
    if p.checked.node_type(id) == &ResolvedSourceType::Never {
        return Origin::Bottom;
    }
    if let Some(path) = value.path()
        && path.segments.len() == 1
        && p.captures.contains(&path.segments[0].lexeme)
    {
        return env
            .get(&path.segments[0].lexeme)
            .cloned()
            .unwrap_or(Origin::Opaque);
    }
    if let Some(key) = p.calls.get(&id) {
        if let Some(value) = metadata.get(key) {
            return Origin::Fixed(value.clone());
        }
        return summaries
            .get(key)
            .unwrap_or(&Origin::Opaque)
            .substitute(|index| {
                value
                    .children
                    .get(index)
                    .map(|child| node(p, *child, env, summaries, declarations, metadata))
                    .unwrap_or(Origin::Opaque)
            });
    }
    if matches!(p.checked.call(id), Some(ResolvedCall::Builtin(name)) if name == "rc_new") {
        return value
            .children
            .first()
            .map(|child| {
                Origin::Rc(Box::new(node(
                    p,
                    *child,
                    env,
                    summaries,
                    declarations,
                    metadata,
                )))
            })
            .unwrap_or(Origin::Opaque);
    }
    if let Some(ResolvedCall::Builtin(name)) = p.checked.call(id)
        && (matches!(name.as_str(), "rc_read" | "rc_read_shared" | "rc_share")
            || name.starts_with("rc_read:"))
    {
        let input = value
            .children
            .first()
            .map(|child| node(p, *child, env, summaries, declarations, metadata))
            .unwrap_or(Origin::Opaque);
        return if name == "rc_share" {
            Origin::Tuple(vec![input.clone(), input])
        } else {
            Origin::Tuple(vec![input.clone(), input.project(&Field::RcPayload)])
        };
    }
    match &value.kind {
        CheckedNodeKind::Block(block) => {
            let mut scoped = env.clone();
            for child in value.children.iter().take(block.statements.len()) {
                node(p, *child, &mut scoped, summaries, declarations, metadata);
            }
            if block.tail.is_some() {
                node(
                    p,
                    *value.children.last().unwrap(),
                    &mut scoped,
                    summaries,
                    declarations,
                    metadata,
                )
            } else {
                Origin::Opaque
            }
        }
        CheckedNodeKind::Statement(Statement::Let(binding)) => {
            let origin = node(p, value.children[0], env, summaries, declarations, metadata);
            bind(&binding.binder, origin, env);
            Origin::Opaque
        }
        CheckedNodeKind::Branch(_) => p
            .checked
            .demanded_children(id, declarations)
            .iter()
            .skip(1)
            .fold(Origin::Bottom, |result, child| {
                merge(
                    result,
                    node(
                        p,
                        *child,
                        &mut env.clone(),
                        summaries,
                        declarations,
                        metadata,
                    ),
                )
            }),
        CheckedNodeKind::Expression(term) => match super::super::ungroup(term) {
            Term::StructLiteral { fields, .. } => Origin::Struct(
                fields
                    .iter()
                    .zip(&value.children)
                    .map(|(f, child)| {
                        (
                            f.name.clone(),
                            node(p, *child, env, summaries, declarations, metadata),
                        )
                    })
                    .collect(),
            ),
            Term::Tuple(_) => Origin::Tuple(
                value
                    .children
                    .iter()
                    .map(|child| node(p, *child, env, summaries, declarations, metadata))
                    .collect(),
            ),
            Term::FieldAccess { field, .. } => {
                node(p, value.children[0], env, summaries, declarations, metadata)
                    .project(&Field::Name(field.clone()))
            }
            Term::Path(path) if p.checked.call(id).is_none() && path.segments.len() == 1 => env
                .get(&path.segments[0].lexeme)
                .cloned()
                .unwrap_or(Origin::Opaque),
            Term::Block(_) | Term::If(_) => {
                node(p, value.children[0], env, summaries, declarations, metadata)
            }
            Term::Match(_) => {
                let scrutinee = node(p, value.children[0], env, summaries, declarations, metadata);
                p.checked.demanded_match_arms(id).iter().fold(
                    Origin::Bottom,
                    |result, (index, child)| {
                        let mut scoped = env.clone();
                        pattern_bind(
                            &p.checked.patterns(id).unwrap()[*index],
                            scrutinee.clone(),
                            &mut scoped,
                        );
                        merge(
                            result,
                            node(p, *child, &mut scoped, summaries, declarations, metadata),
                        )
                    },
                )
            }
            _ => Origin::Opaque,
        },
        _ => Origin::Opaque,
    }
}
fn bind(pattern: &BindingPattern, origin: Origin, env: &mut HashMap<String, Origin>) {
    match pattern {
        BindingPattern::Name(name) => {
            env.insert(name.clone(), origin);
        }
        BindingPattern::Wildcard => (),
        BindingPattern::Tuple(fields) => {
            for (i, field) in fields.iter().enumerate() {
                bind(field, origin.clone().project(&Field::Index(i)), env);
            }
        }
        BindingPattern::Struct { fields, .. } => {
            for (n, field) in fields {
                bind(field, origin.clone().project(&Field::Name(n.clone())), env);
            }
        }
    }
}

fn pattern_bind(pattern: &ResolvedPattern, origin: Origin, env: &mut HashMap<String, Origin>) {
    match pattern {
        ResolvedPattern::Binding(name) => {
            env.insert(name.clone(), origin);
        }
        ResolvedPattern::Product { fields, names } => {
            for (i, p) in fields.iter().enumerate() {
                let field = match names.get(i) {
                    Some(n) => Field::Name(n.clone()),
                    None => Field::Index(i),
                };
                pattern_bind(p, origin.clone().project(&field), env);
            }
        }
        ResolvedPattern::Wildcard => (),
        ResolvedPattern::Constructor { fields, .. } => {
            for field in fields {
                pattern_bind(field, Origin::Opaque, env);
            }
        }
    }
}
