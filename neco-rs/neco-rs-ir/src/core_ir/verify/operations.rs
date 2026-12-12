use crate::core_ir::*;
use std::collections::BTreeSet;

use super::functions::{Definitions, check_arguments, region_index};
use super::intrinsics::check_intrinsic_call;
use super::types::{rc_payload, rc_type, ty};
use super::{Diagnostic, ErrorKind, Result, require};

fn callback(m: &Module, f: &Function, id: FunctionId, input: TypeId, output: &Type) -> Result<()> {
    let callee = m
        .functions
        .get(id.0)
        .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown Rc drop callback"))?;
    require(
        callee.target == Target::Cpu
            && f.target == Target::Cpu
            && callee.signature.parameters.as_slice() == [input]
            && ty(m, callee.signature.result)? == output,
        ErrorKind::Type,
        "Rc drop callback signature",
    )?;
    require(
        !callback_has_external_effects(m, id),
        ErrorKind::Type,
        "Rc drop callback must not hide external IO",
    )
}
// Follow a finite declaration graph, including recursive callback pairs. Heap
// effects remain allowed; IO cannot be hidden behind an immutable descriptor.
pub(super) fn callback_has_external_effects(m: &Module, start: FunctionId) -> bool {
    let mut pending = vec![start];
    let mut seen = BTreeSet::new();
    while let Some(id) = pending.pop() {
        if !seen.insert(id) {
            continue;
        }
        let Some(function) = m.functions.get(id.0) else {
            return true;
        };
        for block in &function.blocks {
            for instruction in &block.instructions {
                match &instruction.operation {
                    Operation::Call { function, .. } => pending.push(*function),
                    Operation::RcNew { clone, drop, .. } => pending.extend([*clone, *drop]),
                    Operation::RcRead { clone, .. } | Operation::ProcessRcRead { clone, .. } => {
                        pending.push(*clone)
                    }
                    Operation::RcRelease { drop, .. }
                    | Operation::ProcessRcRelease { drop, .. } => pending.push(*drop),
                    Operation::Intrinsic { intrinsic, .. }
                    | Operation::ProcessIo { intrinsic, .. }
                    | Operation::ProcessCuda { intrinsic, .. }
                    | Operation::ProcessArray { intrinsic, .. }
                        if m.intrinsics
                            .get(intrinsic.0)
                            .is_none_or(|i| i.effects.external) =>
                    {
                        return true;
                    }
                    _ => {}
                }
            }
            if let Some(Terminator::CallNever { function, .. }) = &block.terminator {
                pending.push(*function);
            }
            if let Some(Terminator::NonReturning { intrinsic, .. }) = &block.terminator
                && m.intrinsics
                    .get(intrinsic.0)
                    .is_none_or(|i| i.effects.external)
            {
                return true;
            }
        }
    }
    false
}
pub(super) fn verify_operation(
    m: &Module,
    id: FunctionId,
    f: &Function,
    defs: &Definitions,
    ins: &Instruction,
) -> Result<()> {
    let result = ins.result.ty;
    let result_ty = ty(m, result)?;
    let vt = |v: &ValueId| defs[v].ty;
    let same = |t| {
        require(
            result == t,
            ErrorKind::Type,
            "instruction result type mismatch",
        )
    };
    match &ins.operation {
        Operation::RcAlternativeRemap { value, cases } => {
            let (
                Type::RcAlternative {
                    payload: a,
                    handles: input,
                },
                Type::RcAlternative {
                    payload: b,
                    handles: output,
                },
            ) = (ty(m, vt(value))?, result_ty)
            else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "Rc case remap requires alternatives",
                ));
            };
            require(
                f.target == Target::Cpu
                    && a == b
                    && cases.len() == input.len()
                    && input.iter().zip(cases).all(|(handle, case)| {
                        output.get(*case).is_some_and(|target| {
                            m.payload_widening(*handle, *target)
                                && m.payload_widening(*target, *handle)
                        })
                    }),
                ErrorKind::Type,
                "Rc case remap must preserve every exact handle and release right",
            )
        }
        Operation::RcAlternativeRelease(value) => require(
            f.target == Target::Cpu
                && result_ty == &Type::Unit
                && matches!(ty(m, vt(value))?, Type::RcAlternative { .. }),
            ErrorKind::Type,
            "conditional release requires an exact Rc alternative",
        ),
        Operation::RcAlternative(value) => {
            let actual = vt(value);
            let handle = match ty(m, actual)? {
                Type::ProcessAlias { payload } => *payload,
                _ => actual,
            };
            rc_type(m, handle)?;
            require(
                f.target == Target::Cpu
                    && matches!(result_ty, Type::RcAlternative { handles, .. } if handles.contains(&handle)),
                ErrorKind::Type,
                "Rc alternative must preserve exact handle and release rights",
            )
        }
        Operation::RcStorage(value) => require(
            f.target == Target::Cpu && m.rc_storage_compatible(vt(value), result),
            ErrorKind::Type,
            "Rc storage must preserve an owning root, source identity and callback ABI",
        ),
        Operation::WidenPayload(value) => {
            let owns_shell = m.ownership(vt(value)) == Ownership::Linear
                && m.ownership(result) == Ownership::Linear
                && matches!(
                    result_ty,
                    Type::Resource {
                        kind: ResourceKind::Rc { .. },
                        ..
                    } | Type::OwnedAdt { .. }
                        | Type::RcAlternative { .. }
                );
            let descriptor = matches!(ty(m, vt(value))?, Type::ProcessAlias { .. })
                && matches!(result_ty, Type::ProcessAlias { .. });
            require(
                f.target == Target::Cpu
                    && (owns_shell || descriptor)
                    && m.payload_widening(vt(value), result),
                ErrorKind::Type,
                "payload widening must preserve its owning shell or process descriptor and only widen child descriptors",
            )
        }
        Operation::ProcessBind(value) => require(
            f.target == Target::Cpu
                && m.ownership(vt(value)) == Ownership::Linear
                && matches!(result_ty, Type::ProcessAlias { payload } if *payload == vt(value)),
            ErrorKind::Type,
            "process bind must consume an owner into its process alias",
        ),
        Operation::ProcessRcShare(value)
        | Operation::ProcessRcRead { value, .. }
        | Operation::ProcessRcRelease { value, .. }
        | Operation::ProcessVariantTagAt { value, .. }
        | Operation::ProcessVariantUnpack { value, .. } => {
            require(
                f.target == Target::Cpu && matches!(ty(m, vt(value))?, Type::ProcessAlias { .. }),
                ErrorKind::Type,
                "process operation requires a CPU descriptor alias",
            )?;
            let payload = m.process_payload(vt(value));
            let mut expected = m.clone();
            let (logical_result, result, operation) = match &ins.operation {
                Operation::ProcessRcShare(_) => {
                    rc_type(m, payload)?;
                    let logical = expected.intern_type(Type::Tuple(vec![payload, payload]));
                    let actual = expected.process_shape(logical, vec![vt(value), payload]);
                    (logical, actual, Operation::RcShare(*value))
                }
                Operation::ProcessRcRead { clone, .. } => {
                    rc_type(m, payload)?;
                    let child = m
                        .functions
                        .get(clone.0)
                        .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown Rc clone callback"))?
                        .signature
                        .result;
                    let logical = expected.intern_type(Type::Tuple(vec![payload, child]));
                    let actual = expected.process_shape(logical, vec![vt(value), child]);
                    (
                        logical,
                        actual,
                        Operation::RcRead {
                            value: *value,
                            clone: *clone,
                        },
                    )
                }
                Operation::ProcessRcRelease { drop, .. } => {
                    let unit = expected.intern_type(Type::Unit);
                    (
                        unit,
                        unit,
                        Operation::RcRelease {
                            value: *value,
                            drop: *drop,
                        },
                    )
                }
                Operation::ProcessVariantTagAt { path, .. } => {
                    let int = expected.intern_type(Type::I32);
                    let logical = expected.intern_type(Type::Tuple(vec![payload, int]));
                    let actual = expected.intern_type(Type::Tuple(vec![vt(value), int]));
                    (
                        logical,
                        actual,
                        Operation::VariantTagAt {
                            value: *value,
                            path: path.clone(),
                        },
                    )
                }
                Operation::ProcessVariantUnpack { variant, .. } => {
                    let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) =
                        ty(m, payload)?
                    else {
                        return Err(Diagnostic::new(
                            ErrorKind::Type,
                            "process unpack requires ADT",
                        ));
                    };
                    let fields = &variants
                        .get(*variant)
                        .ok_or_else(|| {
                            Diagnostic::new(ErrorKind::Type, "process variant out of bounds")
                        })?
                        .fields;
                    let logical = expected.intern_type(Type::Tuple(fields.clone()));
                    let aliases = fields.iter().map(|t| expected.process_result(*t)).collect();
                    let actual = expected.intern_type(Type::Tuple(aliases));
                    (
                        logical,
                        actual,
                        Operation::VariantUnpack {
                            value: *value,
                            variant: *variant,
                        },
                    )
                }
                _ => unreachable!(),
            };
            require(
                result == ins.result.ty,
                ErrorKind::Type,
                "process result must distinguish descriptor aliases from fresh owners",
            )?;
            let mut logical = defs.clone();
            logical.get_mut(value).unwrap().ty = payload;
            let mut instruction = ins.clone();
            instruction.result.ty = logical_result;
            instruction.operation = operation;
            verify_operation(&expected, id, f, &logical, &instruction)
        }
        Operation::ProcessArray {
            intrinsic,
            arguments,
        }
        | Operation::ProcessCuda {
            intrinsic,
            arguments,
        }
        | Operation::ProcessIo {
            intrinsic,
            arguments,
        } => {
            require(
                f.target == Target::Cpu,
                ErrorKind::Target,
                "process resource operation is CPU-only",
            )?;
            let declaration = m.intrinsics.get(intrinsic.0).ok_or_else(|| {
                Diagnostic::new(ErrorKind::Id, "unknown process resource intrinsic")
            })?;
            let mut expected = m.clone();
            let argument_types = arguments.iter().map(&vt).collect::<Vec<_>>();
            let expected_result = (if matches!(ins.operation, Operation::ProcessIo { .. }) {
                expected.process_io_result(*intrinsic, &argument_types)
            } else if matches!(ins.operation, Operation::ProcessCuda { .. }) {
                expected.process_cuda_result(*intrinsic, &argument_types)
            } else {
                expected.process_array_result(*intrinsic, &argument_types)
            })
            .ok_or_else(|| Diagnostic::new(ErrorKind::Type, "invalid process resource contract"))?;
            require(
                expected_result == result,
                ErrorKind::Type,
                "process result must preserve descriptor aliases and fresh owners",
            )?;
            let mut logical = defs.clone();
            for argument in arguments {
                let definition = logical.get_mut(argument).unwrap();
                definition.ty = if matches!(ins.operation, Operation::ProcessIo { .. }) {
                    m.source_identity(definition.ty)
                } else {
                    m.process_payload(definition.ty)
                };
            }
            let mut instruction = ins.clone();
            instruction.result.ty = declaration.signature.result;
            instruction.operation = Operation::Intrinsic {
                intrinsic: *intrinsic,
                arguments: arguments.clone(),
            };
            verify_operation(m, id, f, &logical, &instruction)
        }
        Operation::ProcessVariant {
            variant,
            fields: arguments,
        } => {
            require(
                f.target == Target::Cpu && matches!(result_ty, Type::ProcessAlias { .. }),
                ErrorKind::Type,
                "process variant requires process ADT result",
            )?;
            let mut logical = defs.clone();
            let mut alias = false;
            for argument in arguments {
                let definition = logical.get_mut(argument).unwrap();
                alias |= matches!(m.types[definition.ty.0], Type::ProcessAlias { .. });
                definition.ty = m.process_payload(definition.ty);
            }
            require(
                alias,
                ErrorKind::Type,
                "process variant requires a descriptor child",
            )?;
            let mut instruction = ins.clone();
            instruction.result.ty = m.process_payload(result);
            instruction.operation = Operation::Variant {
                variant: *variant,
                fields: arguments.clone(),
            };
            verify_operation(m, id, f, &logical, &instruction)
        }
        Operation::ProcessAggregate(arguments) => {
            let Type::ProcessShape { payload, fields } = result_ty else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "process aggregate requires an explicit field graph",
                ));
            };
            require(
                f.target == Target::Cpu,
                ErrorKind::Target,
                "process aggregate is CPU-only",
            )?;
            check_arguments(defs, arguments, fields)?;
            let (Type::Tuple(original)
            | Type::Struct {
                fields: original, ..
            }) = ty(m, *payload)?
            else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "process aggregate requires nominal tuple/struct layout",
                ));
            };
            require(
                original.len() == fields.len(),
                ErrorKind::Type,
                "process aggregate source arity",
            )?;
            let mut logical = defs.clone();
            for (argument, original) in arguments.iter().zip(original) {
                require(
                    m.source_identity(vt(argument)) == m.source_identity(*original),
                    ErrorKind::Type,
                    "process aggregate source field identity",
                )?;
                logical.get_mut(argument).unwrap().ty = *original;
            }
            let mut instruction = ins.clone();
            instruction.result.ty = *payload;
            instruction.operation = Operation::Aggregate(arguments.clone());
            verify_operation(m, id, f, &logical, &instruction)
        }
        Operation::ProcessProject { aggregate, field } => {
            require(
                f.target == Target::Cpu,
                ErrorKind::Target,
                "process projection is CPU-only",
            )?;
            let actual = match ty(m, vt(aggregate))? {
                Type::ProcessShape { fields, .. } => *fields.get(*field).ok_or_else(|| {
                    Diagnostic::new(ErrorKind::Type, "process field out of range")
                })?,
                Type::ProcessAlias { payload } => {
                    let fields = match ty(m, *payload)? {
                        Type::Tuple(fields) | Type::Struct { fields, .. } => fields,
                        _ => {
                            return Err(Diagnostic::new(
                                ErrorKind::Type,
                                "process project requires aggregate",
                            ));
                        }
                    };
                    let field = *fields.get(*field).ok_or_else(|| {
                        Diagnostic::new(ErrorKind::Type, "process field out of range")
                    })?;
                    let mut expected = m.clone();
                    expected.process_result(field)
                }
                _ => {
                    return Err(Diagnostic::new(
                        ErrorKind::Type,
                        "process projection requires alias or field graph",
                    ));
                }
            };
            require(
                result == actual,
                ErrorKind::Type,
                "process projection must preserve exact field ownership",
            )
        }
        Operation::StaticData(_) => require(
            f.target == Target::Cpu && result_ty == &Type::StaticBytes,
            ErrorKind::Type,
            "static data requires CPU StaticBytes",
        ),
        Operation::StaticBytesLen(bytes) => require(
            result_ty == &Type::I32
                && ty(m, vt(bytes))? == &Type::StaticBytes
                && f.target == Target::Cpu,
            ErrorKind::Type,
            "static bytes length signature",
        ),
        Operation::StaticBytesGet { bytes, index } => require(
            result_ty == &Type::U8
                && ty(m, vt(bytes))? == &Type::StaticBytes
                && ty(m, vt(index))? == &Type::I32
                && f.target == Target::Cpu,
            ErrorKind::Type,
            "static bytes get signature",
        ),
        Operation::Constant(c) => {
            let c = m
                .constants
                .get(c.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown constant"))?;
            require(
                !matches!(c, Constant::StandardDescriptor(n) if !(0..=2).contains(n)),
                ErrorKind::Type,
                "standard descriptor constant must be stdin, stdout or stderr",
            )?;
            require(
                result_ty == &c.ty(),
                ErrorKind::Type,
                "constant type mismatch",
            )
        }
        Operation::Binary { op, lhs, rhs } => {
            same(vt(lhs))?;
            require(
                vt(lhs) == vt(rhs) && op.allows(result_ty, f.target),
                ErrorKind::Type,
                "binary operation/type/target mismatch",
            )
        }
        Operation::Compare { lhs, rhs, .. } => require(
            result_ty == &Type::Bool
                && vt(lhs) == vt(rhs)
                && comparison_allowed(ty(m, vt(lhs))?, f.target),
            ErrorKind::Type,
            "comparison type/target mismatch",
        ),
        Operation::Sqrt(v) => require(
            result_ty == &Type::F32 && vt(v) == result,
            ErrorKind::Type,
            "sqrt requires f32",
        ),
        Operation::Convert(v) => require(
            conversion_allowed(ty(m, vt(v))?, result_ty, f.target),
            ErrorKind::Type,
            "unsupported conversion",
        ),
        Operation::Bitcast(v) => require(
            matches!(
                (ty(m, vt(v))?, result_ty),
                (Type::I32, Type::F32) | (Type::F32, Type::I32)
            ),
            ErrorKind::Type,
            "bitcast requires i32/f32 operands",
        ),
        Operation::Variant { variant, fields } => {
            let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) = result_ty else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "variant requires nominal ADT",
                ));
            };
            let v = variants
                .get(*variant)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Type, "variant out of bounds"))?;
            check_arguments(defs, fields, &v.fields)
        }
        Operation::VariantPeek { value, variant } => {
            let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) =
                ty(m, m.process_payload(vt(value)))?
            else {
                return Err(Diagnostic::new(ErrorKind::Type, "peek requires ADT"));
            };
            let fields = &variants
                .get(*variant)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Type, "peek variant out of bounds"))?
                .fields;
            require(
                f.target == Target::Cpu
                    && fields.iter().all(|t| m.ownership(*t) == Ownership::Copy)
                    && matches!(result_ty, Type::Tuple(result) if result.len() == 2 && result[0] == vt(value) && matches!(ty(m, result[1])?, Type::Tuple(actual) if actual == fields)),
                ErrorKind::Type,
                "peek requires (root, complete Copy payload) result",
            )
        }
        Operation::VariantTagAt { value, path } | Operation::CopyAt { value, path } => {
            let mut current = vt(value);
            for projection in path {
                current = if let Some(variant) = projection.variant {
                    current = m.process_payload(current);
                    let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) =
                        ty(m, current)?
                    else {
                        return Err(Diagnostic::new(
                            ErrorKind::Type,
                            "tag inspection path requires ADT",
                        ));
                    };
                    variants
                        .get(variant)
                        .and_then(|v| v.fields.get(projection.field))
                        .copied()
                } else {
                    m.product_fields(current)
                        .and_then(|fields| fields.get(projection.field))
                        .copied()
                }
                .ok_or_else(|| {
                    Diagnostic::new(
                        ErrorKind::Type,
                        "tag inspection path out of bounds or invalid product",
                    )
                })?;
            }
            if matches!(ins.operation, Operation::CopyAt { .. }) {
                require(
                    f.target == Target::Cpu
                        && m.ownership(current) == Ownership::Copy
                        && matches!(result_ty, Type::Tuple(fields) if fields.as_slice() == [vt(value), current]),
                    ErrorKind::Type,
                    "Copy projection requires (exact root, Copy field) result",
                )
            } else {
                require(
                    f.target == Target::Cpu
                        && matches!(
                            ty(m, m.process_payload(current))?,
                            Type::Adt { .. } | Type::OwnedAdt { .. }
                        )
                        && matches!(result_ty, Type::Tuple(fields) if fields.len() == 2 && fields[0] == vt(value) && ty(m, fields[1])? == &Type::I32),
                    ErrorKind::Type,
                    "nested tag requires (root ADT, i32) result",
                )
            }
        }
        Operation::VariantTag(value) => require(
            matches!(ty(m, vt(value))?, Type::Adt { .. } | Type::OwnedAdt { .. })
                && matches!(result_ty, Type::Tuple(fields) if fields.len() == 2 && fields[0] == vt(value) && ty(m, fields[1])? == &Type::I32),
            ErrorKind::Type,
            "variant tag requires (original ADT, i32) result",
        ),
        Operation::VariantUnpack { value, variant } => {
            let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) = ty(m, vt(value))?
            else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "unpack requires nominal ADT",
                ));
            };
            let v = variants
                .get(*variant)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Type, "variant out of bounds"))?;
            require(
                matches!(result_ty, Type::Tuple(fields) if fields == &v.fields),
                ErrorKind::Type,
                "unpack requires complete selected field tuple",
            )
        }
        Operation::CloneView(view) => {
            let Type::PayloadView { payload } = ty(m, vt(view))? else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "clone requires payload view",
                ));
            };
            if matches!(ty(m, *payload)?, Type::RcAlternative { .. }) {
                require(
                    m.payload_clone_matches(*payload, result),
                    ErrorKind::Type,
                    "Rc alternative clone must retain into the proved owning ABI",
                )?;
            } else {
                same(match ty(m, *payload)? {
                    Type::ProcessAlias { payload } => *payload,
                    _ => *payload,
                })?;
            }
            let payload = m.process_payload(*payload);
            let allowed = matches!(ty(m, payload)?, Type::RcAlternative { .. })
                || crate::core_ir::intrinsics::copy_payload(m, payload)
                || matches!(ty(m, payload)?,
                Type::Resource { kind: ResourceKind::Rc { .. }, arguments } if arguments.len() == 1)
                || matches!(ty(m, payload)?,
                Type::Resource { kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl, arguments } if arguments.len() == 1 && matches!(ty(m, arguments[0])?, Type::I32 | Type::I64 | Type::U32 | Type::U64 | Type::U8 | Type::F32 | Type::LeakBox { .. }));
            require(
                allowed,
                ErrorKind::Type,
                "view clone requires Copy data, supported array, or child Rc",
            )
        }
        Operation::ViewProject { view, field } => {
            let Type::PayloadView { payload } = ty(m, vt(view))? else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "projection requires payload view",
                ));
            };
            let layout = if matches!(ty(m, *payload)?, Type::ProcessAlias { .. }) {
                m.clone().descriptor_layout(*payload)
            } else {
                ty(m, *payload)?.clone()
            };
            let (Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. }) = &layout
            else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "view projection requires tuple/struct",
                ));
            };
            let t = fields
                .get(*field)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Type, "view field out of bounds"))?;
            require(
                matches!(result_ty, Type::PayloadView { payload } if payload == t),
                ErrorKind::Type,
                "view projection result type",
            )
        }
        Operation::ViewVariantTag(view) | Operation::ViewVariantField { view, .. } => {
            let Type::PayloadView { payload } = ty(m, vt(view))? else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "variant requires payload view",
                ));
            };
            let layout = if matches!(ty(m, *payload)?, Type::ProcessAlias { .. }) {
                m.clone().descriptor_layout(*payload)
            } else {
                ty(m, *payload)?.clone()
            };
            let (Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) = &layout else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "variant view requires ADT",
                ));
            };
            if let Operation::ViewVariantField { variant, field, .. } = &ins.operation {
                let t = variants
                    .get(*variant)
                    .and_then(|v| v.fields.get(*field))
                    .ok_or_else(|| {
                        Diagnostic::new(ErrorKind::Type, "view variant/field out of bounds")
                    })?;
                require(
                    matches!(result_ty, Type::PayloadView { payload } if payload == t),
                    ErrorKind::Type,
                    "variant field view type",
                )
            } else {
                require(
                    result_ty == &Type::I32,
                    ErrorKind::Type,
                    "view tag result must be i32",
                )
            }
        }
        Operation::RcNew {
            payload,
            clone,
            drop,
        } => {
            let Type::Resource {
                kind: ResourceKind::Rc { name },
                arguments,
            } = result_ty
            else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "rc_new requires Rc result",
                ));
            };
            require(
                !name.is_empty()
                    && arguments.as_slice() == [vt(payload)]
                    && rc_payload(m, vt(payload), &mut BTreeSet::new()),
                ErrorKind::Type,
                "Rc payload identity/storage",
            )?;
            callback(m, f, *drop, vt(payload), &Type::Unit)?;
            let callee = m
                .functions
                .get(clone.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown Rc clone callback"))?;
            require(
                f.target == Target::Cpu
                    && callee.target == Target::Cpu
                    && callee.signature.parameters.len() == 1
                    && matches!(ty(m, callee.signature.parameters[0])?, Type::PayloadView { payload: t } if *t == vt(payload))
                    && m.payload_clone_matches(vt(payload), callee.signature.result),
                ErrorKind::Type,
                "Rc constructor clone callback signature",
            )?;
            require(
                !callback_has_external_effects(m, *clone),
                ErrorKind::Type,
                "Rc clone callback must not hide external IO",
            )
        }
        Operation::RcShare(value) => {
            if !matches!(ty(m, vt(value))?, Type::RcAlternative { .. }) {
                rc_type(m, vt(value))?;
            }
            require(
                matches!(result_ty, Type::Tuple(ts) if ts.as_slice() == [vt(value), vt(value)]),
                ErrorKind::Type,
                "rc_share requires two original owners",
            )
        }
        Operation::RcRead { value, clone } => {
            let payloads = match ty(m, vt(value))? {
                Type::RcAlternative { handles, .. } => handles
                    .iter()
                    .map(|h| rc_type(m, *h))
                    .collect::<Result<Vec<_>>>()?,
                _ => vec![rc_type(m, vt(value))?],
            };
            let callee = m
                .functions
                .get(clone.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown Rc clone callback"))?;
            require(
                callee.target == Target::Cpu
                    && f.target == Target::Cpu
                    && callee.signature.parameters.len() == 1
                    && matches!(ty(m, callee.signature.parameters[0])?, Type::PayloadView { payload: t } if payloads.contains(t))
                    && payloads
                        .iter()
                        .all(|p| m.payload_clone_matches(*p, callee.signature.result)),
                ErrorKind::Type,
                "Rc clone callback signature",
            )?;
            require(
                !callback_has_external_effects(m, *clone),
                ErrorKind::Type,
                "Rc clone callback must not hide external IO",
            )?;
            require(
                matches!(result_ty, Type::Tuple(ts) if ts.as_slice() == [vt(value), callee.signature.result]),
                ErrorKind::Type,
                "rc_read owner/payload result",
            )
        }
        Operation::RcRelease { value, drop } => {
            let payload = rc_type(m, vt(value))?;
            require(
                result_ty == &Type::Unit,
                ErrorKind::Type,
                "rc_release requires unit",
            )?;
            callback(m, f, *drop, payload, &Type::Unit)
        }
        Operation::Aggregate(args) => {
            let (Type::Tuple(fields) | Type::Struct { fields, .. }) = result_ty else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "aggregate requires tuple/struct",
                ));
            };
            check_arguments(defs, args, fields)
        }
        Operation::Project { aggregate, field } => {
            let (Type::Tuple(fields) | Type::Struct { fields, .. }) = ty(m, vt(aggregate))? else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "projection requires tuple/struct",
                ));
            };
            let t = fields.get(*field).ok_or_else(|| {
                Diagnostic::new(ErrorKind::Type, "projection field out of bounds")
            })?;
            same(*t)
        }
        Operation::Call {
            function,
            arguments,
        } => {
            let callee = m
                .functions
                .get(function.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown callee"))?;
            require(
                callee.target == f.target,
                ErrorKind::Target,
                "cross-target direct call",
            )?;
            require(
                ty(m, callee.signature.result)? != &Type::Never,
                ErrorKind::Signature,
                "never call must be a terminator",
            )?;
            check_arguments(defs, arguments, &callee.signature.parameters)?;
            same(callee.signature.result)
        }
        Operation::Intrinsic {
            intrinsic,
            arguments,
        } => same(
            check_intrinsic_call(m, f, defs, *intrinsic, arguments, false)?
                .signature
                .result,
        ),
        Operation::LocalAllocInit { region, initial } => {
            let r = region_index(f, id, *region)?;
            require(
                f.target == Target::Cpu
                    && vt(initial) == f.regions[r].ty
                    && matches!(result_ty, Type::Ref { pointee, space: AddressSpace::CpuLocal, .. } if *pointee == vt(initial)),
                ErrorKind::Region,
                "local allocation type/address space mismatch",
            )
        }
        Operation::Load(reference) => {
            let Type::Ref { pointee, .. } = ty(m, vt(reference))? else {
                return Err(Diagnostic::new(ErrorKind::Type, "load requires reference"));
            };
            same(*pointee)
        }
        Operation::Store { reference, value } => require(
            matches!(ty(m, vt(reference))?, Type::Ref { pointee, access: Access::ReadWrite, .. } if *pointee == vt(value))
                && result_ty == &Type::Unit,
            ErrorKind::Type,
            "store requires writable reference, matching value and unit result",
        ),
    }
}
