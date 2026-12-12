//! Type-specialized clone/drop callbacks built entirely as verified SSA/CFG.
use super::*;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Clone, Copy)]
pub struct PayloadFunctions {
    pub clone: FunctionId,
    pub drop: FunctionId,
}
fn origin() -> Origin {
    Origin::generated("owned payload callback")
}
fn error(message: &str) -> Diagnostic {
    Diagnostic {
        kind: ErrorKind::Type,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: message.into(),
    }
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
fn append(
    b: &mut FunctionBuilder<'_>,
    block: BlockId,
    ty: TypeId,
    operation: Operation,
) -> Result<ValueId, Diagnostic> {
    b.append(block, ty, operation, origin())
}
fn ret(value: ValueId) -> Terminator {
    Terminator::Return {
        value,
        end_regions: vec![],
    }
}
fn edge(block: BlockId, arguments: Vec<ValueId>) -> Edge {
    Edge {
        block,
        arguments,
        end_regions: vec![],
    }
}
impl Module {
    /// Register both signatures before building any body, including recursive Rc
    /// callbacks. Unsupported payloads leave the original module unchanged.
    #[allow(
        clippy::result_large_err,
        reason = "Keep structured public Diagnostic errors consistent with the verifier API."
    )]
    pub fn owned_payload_functions(
        &mut self,
        payload: TypeId,
    ) -> Result<PayloadFunctions, Diagnostic> {
        super::verify::verify_types(self)?;
        if !super::verify::rc_payload(self, payload, &mut BTreeSet::new()) {
            return Err(error("unsupported owned payload type"));
        }
        let mut working = self.clone();
        let result = generate(&mut working, payload, &mut BTreeMap::new())?;
        *self = working;
        Ok(result)
    }
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
fn generate(
    m: &mut Module,
    ty: TypeId,
    cache: &mut BTreeMap<TypeId, PayloadFunctions>,
) -> Result<PayloadFunctions, Diagnostic> {
    if let Some(functions) = cache.get(&ty) {
        return Ok(*functions);
    }
    let unit = m.intern_type(Type::Unit);
    let cloned_ty = m.cloned_payload_type(ty);
    let view = m.intern_type(Type::PayloadView { payload: ty });
    let functions = PayloadFunctions {
        clone: m.function(
            format!("@owned.clone.t{}.f{}", ty.0, m.functions.len()),
            Signature {
                parameters: vec![view],
                result: cloned_ty,
            },
            Target::Cpu,
        ),
        drop: m.function(
            format!("@owned.drop.t{}.f{}", ty.0, m.functions.len()),
            Signature {
                parameters: vec![ty],
                result: unit,
            },
            Target::Cpu,
        ),
    };
    m.payload_callback_types.insert(functions.clone, ty);
    m.payload_callback_types.insert(functions.drop, ty);
    cache.insert(ty, functions);
    let alias = matches!(m.types[ty.0], Type::ProcessAlias { .. });
    let layout = m.descriptor_layout(ty);
    let copy = !alias && super::intrinsics::copy_payload(m, ty);
    let children: Vec<TypeId> = if copy {
        vec![]
    } else {
        match &layout {
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => fields.clone(),
            Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. } => variants
                .iter()
                .flat_map(|v| v.fields.iter().copied())
                .collect(),
            Type::RcAlternative { .. } => vec![],
            Type::Resource {
                kind: ResourceKind::Rc { .. },
                arguments,
            } => vec![arguments[0]],
            Type::ProcessAlias { payload } => match &m.types[payload.0] {
                Type::Resource {
                    kind: ResourceKind::Rc { .. },
                    arguments,
                } => vec![arguments[0]],
                _ => vec![],
            },
            _ => vec![],
        }
    };
    let mut child_functions = BTreeMap::new();
    for child in children {
        child_functions.insert(child, generate(m, child, cache)?);
        m.intern_type(Type::PayloadView { payload: child });
    }
    let views = child_functions
        .keys()
        .map(|t| (*t, m.intern_type(Type::PayloadView { payload: *t })))
        .collect::<BTreeMap<_, _>>();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let unit_constant = m.constant(Constant::Unit);
    let array_free = if matches!(
        m.types[m.process_payload(ty).0],
        Type::Resource {
            kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
            ..
        }
    ) {
        Some(
            m.owned_array_intrinsic(ArrayIntrinsic::Free, m.process_payload(ty), int)
                .ok_or_else(|| error("unsupported payload array"))?,
        )
    } else {
        None
    };
    let tag_pair = m.intern_type(Type::Tuple(vec![ty, int]));
    let variants = if let Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. } = &layout {
        variants.clone()
    } else {
        vec![]
    };
    let field_tuples = variants
        .iter()
        .map(|v| m.intern_type(Type::Tuple(v.fields.clone())))
        .collect::<Vec<_>>();
    let tags = (0..variants.len())
        .map(|i| m.constant(Constant::I32(i as i32)))
        .collect::<Vec<_>>();
    let cloned_layout = m.types[cloned_ty.0].clone();
    let clone_types = child_functions
        .iter()
        .map(|(t, functions)| (*t, m.functions[functions.clone.0].signature.result))
        .collect::<BTreeMap<_, _>>();

    for cloning in [true, false] {
        let id = if cloning {
            functions.clone
        } else {
            functions.drop
        };
        let parameter_ty = if cloning { view } else { ty };
        let mut b = FunctionBuilder::new(m, id)?;
        let entry = b.block(&[parameter_ty], origin())?;
        let value = b.parameters(entry)?[0];
        // An alias stored inside an immutable payload has no release right.
        // Cloning it still obtains an independent owner through a real retain
        // (or an array/ADT clone). Explicit source release remains a separate
        // ProcessRcRelease/ProcessArray operation on the process owner.
        if alias && !cloning {
            let result = append(&mut b, entry, unit, Operation::Constant(unit_constant))?;
            b.terminate(entry, ret(result))?;
            continue;
        }
        if copy {
            let result = if cloning {
                append(&mut b, entry, ty, Operation::CloneView(value))?
            } else {
                append(&mut b, entry, unit, Operation::Constant(unit_constant))?
            };
            b.terminate(entry, ret(result))?;
            continue;
        }
        match &layout {
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => {
                let mut extracted = vec![];
                for (field, t) in fields.iter().enumerate() {
                    extracted.push(append(
                        &mut b,
                        entry,
                        if cloning { views[t] } else { *t },
                        if cloning {
                            Operation::ViewProject { view: value, field }
                        } else {
                            if matches!(layout, Type::ProcessShape { .. }) {
                                Operation::ProcessProject {
                                    aggregate: value,
                                    field,
                                }
                            } else {
                                Operation::Project {
                                    aggregate: value,
                                    field,
                                }
                            }
                        },
                    )?);
                }
                let mut results = vec![];
                for (t, value) in fields.iter().zip(extracted) {
                    results.push(append(
                        &mut b,
                        entry,
                        if cloning { clone_types[t] } else { unit },
                        Operation::Call {
                            function: if cloning {
                                child_functions[t].clone
                            } else {
                                child_functions[t].drop
                            },
                            arguments: vec![value],
                        },
                    )?);
                }
                let result = append(
                    &mut b,
                    entry,
                    if cloning { cloned_ty } else { unit },
                    if cloning {
                        if matches!(cloned_layout, Type::ProcessShape { .. }) {
                            Operation::ProcessAggregate(results)
                        } else {
                            Operation::Aggregate(results)
                        }
                    } else {
                        Operation::Constant(unit_constant)
                    },
                )?;
                b.terminate(entry, ret(result))?;
            }
            Type::Adt { .. } | Type::OwnedAdt { .. } => {
                let (owner, tag) = if cloning {
                    (
                        value,
                        append(&mut b, entry, int, Operation::ViewVariantTag(value))?,
                    )
                } else {
                    let pair = append(
                        &mut b,
                        entry,
                        tag_pair,
                        if alias {
                            Operation::ProcessVariantTagAt {
                                value,
                                path: vec![],
                            }
                        } else {
                            Operation::VariantTag(value)
                        },
                    )?;
                    let owner = append(
                        &mut b,
                        entry,
                        ty,
                        Operation::Project {
                            aggregate: pair,
                            field: 0,
                        },
                    )?;
                    let tag = append(
                        &mut b,
                        entry,
                        int,
                        Operation::Project {
                            aggregate: pair,
                            field: 1,
                        },
                    )?;
                    (owner, tag)
                };
                let mut current = entry;
                let mut owner = owner;
                for (variant, v) in variants.iter().enumerate() {
                    let yes = b.block(&[parameter_ty], origin())?;
                    let no = b.block(&[parameter_ty], origin())?;
                    let expected =
                        append(&mut b, current, int, Operation::Constant(tags[variant]))?;
                    let condition = append(
                        &mut b,
                        current,
                        boolean,
                        Operation::Compare {
                            op: Comparison::Eq,
                            lhs: tag,
                            rhs: expected,
                        },
                    )?;
                    b.terminate(
                        current,
                        Terminator::CondBr {
                            condition,
                            yes: edge(yes, vec![owner]),
                            no: edge(no, vec![owner]),
                        },
                    )?;
                    let arg = b.parameters(yes)?[0];
                    let tuple = if cloning {
                        None
                    } else {
                        Some(append(
                            &mut b,
                            yes,
                            field_tuples[variant],
                            if alias {
                                Operation::ProcessVariantUnpack {
                                    value: arg,
                                    variant,
                                }
                            } else {
                                Operation::VariantUnpack {
                                    value: arg,
                                    variant,
                                }
                            },
                        )?)
                    };
                    let mut extracted = vec![];
                    for (field, t) in v.fields.iter().enumerate() {
                        extracted.push(append(
                            &mut b,
                            yes,
                            if cloning { views[t] } else { *t },
                            if cloning {
                                Operation::ViewVariantField {
                                    view: arg,
                                    variant,
                                    field,
                                }
                            } else {
                                Operation::Project {
                                    aggregate: tuple.unwrap(),
                                    field,
                                }
                            },
                        )?);
                    }
                    let mut results = vec![];
                    for (t, value) in v.fields.iter().zip(extracted) {
                        results.push(append(
                            &mut b,
                            yes,
                            if cloning { clone_types[t] } else { unit },
                            Operation::Call {
                                function: if cloning {
                                    child_functions[t].clone
                                } else {
                                    child_functions[t].drop
                                },
                                arguments: vec![value],
                            },
                        )?);
                    }
                    let result = append(
                        &mut b,
                        yes,
                        if cloning { cloned_ty } else { unit },
                        if cloning {
                            Operation::Variant {
                                variant,
                                fields: results,
                            }
                        } else {
                            Operation::Constant(unit_constant)
                        },
                    )?;
                    b.terminate(yes, ret(result))?;
                    current = no;
                    owner = b.parameters(no)?[0];
                }
                b.terminate(
                    current,
                    Terminator::Trap {
                        end_regions: vec![],
                    },
                )?;
            }
            Type::ProcessAlias { payload } => {
                let operation = if cloning {
                    Operation::CloneView(value)
                } else if let Some(child) = child_functions.keys().next() {
                    Operation::ProcessRcRelease {
                        value,
                        drop: child_functions[child].drop,
                    }
                } else {
                    Operation::ProcessArray {
                        intrinsic: array_free
                            .ok_or_else(|| error("unsupported descriptor payload"))?,
                        arguments: vec![value],
                    }
                };
                let result = append(
                    &mut b,
                    entry,
                    if cloning { *payload } else { unit },
                    operation,
                )?;
                b.terminate(entry, ret(result))?;
            }
            Type::RcAlternative { .. } => {
                let result = append(
                    &mut b,
                    entry,
                    if cloning { cloned_ty } else { unit },
                    if cloning {
                        Operation::CloneView(value)
                    } else {
                        Operation::RcAlternativeRelease(value)
                    },
                )?;
                b.terminate(entry, ret(result))?;
            }
            Type::Resource {
                kind: ResourceKind::Rc { .. },
                arguments,
            } => {
                let result = append(
                    &mut b,
                    entry,
                    if cloning { ty } else { unit },
                    if cloning {
                        Operation::CloneView(value)
                    } else {
                        Operation::RcRelease {
                            value,
                            drop: child_functions[&arguments[0]].drop,
                        }
                    },
                )?;
                b.terminate(entry, ret(result))?;
            }
            Type::Resource {
                kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                ..
            } => {
                let result = append(
                    &mut b,
                    entry,
                    if cloning { ty } else { unit },
                    if cloning {
                        Operation::CloneView(value)
                    } else {
                        Operation::Intrinsic {
                            intrinsic: array_free.unwrap(),
                            arguments: vec![value],
                        }
                    },
                )?;
                b.terminate(entry, ret(result))?;
            }
            _ => return Err(error("unsupported owned payload layout")),
        }
    }
    Ok(functions)
}
