use super::*;

fn shell_bytes(fields: usize) -> Result<i32> {
    fields
        .checked_add(1)
        .and_then(|n| n.checked_mul(8))
        .and_then(|n| i32::try_from(n).ok())
        .ok_or_else(|| unsupported("ADT shell size overflow"))
}
fn adt_tag(value: &Place, code: &mut Vec<u8>) {
    match value {
        Place::Aggregate(places) => load(places[0].scalar(), code),
        Place::Scalar(pointer) => {
            load(*pointer, code);
            code.extend_from_slice(&[0x48, 0x85, 0xc0]);
            require(code, 0x75);
            code.extend_from_slice(&[0x8b, 0x00]);
        }
        _ => unreachable!("verified ADT"),
    }
}

fn view_load(pointer: Slot, dest: &Place, code: &mut Vec<u8>) {
    for (index, leaf) in dest.leaves().iter().enumerate() {
        memory(&[0x4c, 0x8b, 0x9d], pointer.offset, code);
        memory(&[0x49, 0x8b, 0x83], (index * 8) as i32, code);
        store(*leaf, code);
    }
}
fn view_adt_base(m: &c::Module, ty: c::TypeId, pointer: Slot, code: &mut Vec<u8>) {
    load(pointer, code);
    if m.ownership(m.process_payload(ty)) == c::Ownership::Linear {
        code.extend_from_slice(&[0x48, 0x8b, 0x00, 0x48, 0x85, 0xc0]);
        require(code, 0x75);
    }
}
fn nested_adt_tag(
    m: &c::Module,
    root: &Place,
    root_ty: c::TypeId,
    path: &[c::VariantProjection],
    code: &mut Vec<u8>,
    copy_to: Option<&Place>,
) -> Result<()> {
    let mut local = Some(root);
    let mut current = root_ty;
    for projection in path {
        let Some(variant) = projection.variant else {
            let fields = m.product_fields(current).expect("verified product path");
            if let Some(place) = local {
                let Place::Aggregate(places) = place else {
                    unreachable!("product place");
                };
                local = Some(&places[projection.field]);
            } else {
                let words = fields
                    .iter()
                    .take(projection.field)
                    .try_fold(0usize, |n, t| Ok::<_, Error>(n + region_words(m, *t)?))?;
                view_offset(words, code)?;
            }
            current = fields[projection.field];
            continue;
        };
        current = m.process_payload(current);
        let (c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. }) =
            &m.types[current.0]
        else {
            unreachable!("verified ADT path")
        };
        if let Some(place) = local {
            adt_tag(place, code);
            code.push(0x3d);
            code.extend_from_slice(&(variant as u32).to_le_bytes());
            require(code, 0x74);
            match place {
                Place::Aggregate(places) => {
                    let Place::Aggregate(fields) = &places[variant + 1] else {
                        unreachable!()
                    };
                    local = Some(&fields[projection.field]);
                }
                Place::Scalar(pointer) => {
                    load(*pointer, code);
                    let words = variants[variant]
                        .fields
                        .iter()
                        .take(projection.field)
                        .try_fold(1usize, |n, t| Ok::<_, Error>(n + region_words(m, *t)?))?;
                    view_offset(words, code)?;
                    local = None;
                }
                _ => unreachable!(),
            }
        } else {
            if m.ownership(m.process_payload(current)) == c::Ownership::Linear {
                code.extend_from_slice(&[0x48, 0x8b, 0x00, 0x48, 0x85, 0xc0]);
                require(code, 0x75);
            }
            code.extend_from_slice(&[0x81, 0x38]);
            code.extend_from_slice(&(variant as u32).to_le_bytes());
            require(code, 0x74);
            let start = if m.ownership(m.process_payload(current)) == c::Ownership::Linear {
                1
            } else {
                variants
                    .iter()
                    .take(variant)
                    .flat_map(|v| &v.fields)
                    .try_fold(1usize, |n, t| Ok::<_, Error>(n + region_words(m, *t)?))?
            };
            let words = variants[variant]
                .fields
                .iter()
                .take(projection.field)
                .try_fold(start, |n, t| Ok::<_, Error>(n + region_words(m, *t)?))?;
            view_offset(words, code)?;
        }
        current = variants[variant].fields[projection.field];
    }
    if let Some(dest) = copy_to {
        if let Some(place) = local {
            copy(place, dest, code);
        } else {
            // RAX points at the checked field, including inline Copy aggregates.
            code.extend_from_slice(&[0x49, 0x89, 0xc3]);
            for (index, slot) in dest.leaves().iter().enumerate() {
                memory(&[0x49, 0x8b, 0x83], (index * 8) as i32, code);
                store(*slot, code);
            }
        }
        return Ok(());
    }
    if let Some(place) = local {
        adt_tag(place, code);
    } else {
        if m.ownership(m.process_payload(current)) == c::Ownership::Linear {
            code.extend_from_slice(&[0x48, 0x8b, 0x00, 0x48, 0x85, 0xc0]);
            require(code, 0x75);
        }
        code.extend_from_slice(&[0x8b, 0x00]);
    }
    Ok(())
}
pub(super) fn view_offset(offset: usize, code: &mut Vec<u8>) -> Result<()> {
    let offset = offset
        .checked_mul(8)
        .and_then(|n| i32::try_from(n).ok())
        .ok_or_else(|| unsupported("payload view offset overflow"))?;
    code.extend_from_slice(&[0x48, 0x05]);
    code.extend_from_slice(&offset.to_le_bytes());
    Ok(())
}
pub(super) fn rc_positive(pointer: Slot, code: &mut Vec<u8>) {
    load(pointer, code);
    code.extend_from_slice(&[0x48, 0x85, 0xc0]);
    require(code, 0x75);
    code.extend_from_slice(&[0x48, 0x89, 0xc3, 0x48, 0x8b, 0x03, 0x48, 0x85, 0xc0]);
    require(code, 0x7f);
}

pub(super) fn instruction(
    m: &c::Module,
    i: &c::Instruction,
    l: &FunctionLayout,
    data: &[(u64, i32)],
    accumulator: Option<c::ValueId>,
    keep_accumulator: bool,
    output: CodeOutput<'_>,
) -> Result<()> {
    let CodeOutput {
        code,
        calls,
        external_calls,
        relocations,
        ..
    } = output;
    let dest = &l.values[&i.result.id];
    let source = |id: &c::ValueId| l.values[id].scalar();
    match &i.operation {
        c::Operation::RcAlternative(value) => {
            let Place::Aggregate(fields) = dest else {
                unreachable!()
            };
            let c::Type::RcAlternative { handles, .. } = &m.types[i.result.ty.0] else {
                unreachable!()
            };
            let handle = m.process_payload(l.types[value]);
            let case = handles
                .iter()
                .position(|h| *h == handle)
                .expect("verified exact Rc case");
            copy(&l.values[value], &fields[0], code);
            code.push(0xb8);
            code.extend_from_slice(
                &((case * 2 + usize::from(m.ownership(l.types[value]) == c::Ownership::Linear))
                    as i32)
                    .to_le_bytes(),
            );
            store(fields[1].scalar(), code);
        }
        c::Operation::RcAlternativeRemap { value, cases } => {
            let Place::Aggregate(input) = &l.values[value] else {
                unreachable!()
            };
            let Place::Aggregate(output) = dest else {
                unreachable!()
            };
            copy(&input[0], &output[0], code);
            let mut exits = vec![];
            for (old, new) in cases.iter().enumerate() {
                load(input[1].scalar(), code);
                code.extend_from_slice(&[0xd1, 0xe8, 0x3d]);
                code.extend_from_slice(&(old as i32).to_le_bytes());
                code.extend_from_slice(&[0x0f, 0x85]);
                let next = emit_jump_placeholder(code);
                load(input[1].scalar(), code);
                code.extend_from_slice(&[0x83, 0xe0, 1, 0x0d]);
                code.extend_from_slice(&((*new * 2) as i32).to_le_bytes());
                store(output[1].scalar(), code);
                code.push(0xe9);
                exits.push(emit_jump_placeholder(code));
                patch_jumps_to_current(&[next], code);
            }
            code.extend_from_slice(&[0x0f, 0x0b]);
            patch_jumps_to_current(&exits, code);
        }
        c::Operation::RcAlternativeRelease(value) => {
            let Place::Aggregate(fields) = &l.values[value] else {
                unreachable!()
            };
            let c::Type::RcAlternative { handles, .. } = &m.types[l.types[value].0] else {
                unreachable!()
            };
            load(fields[1].scalar(), code);
            code.extend_from_slice(&[0xa8, 1, 0x0f, 0x84]);
            let borrowed = emit_jump_placeholder(code);
            let mut exits = vec![borrowed];
            for (case, handle) in handles.iter().enumerate() {
                load(fields[1].scalar(), code);
                code.push(0x3d);
                code.extend_from_slice(&((case * 2 + 1) as i32).to_le_bytes());
                code.extend_from_slice(&[0x0f, 0x85]);
                let next = emit_jump_placeholder(code);
                rc_release_instruction(
                    m,
                    *handle,
                    &fields[0],
                    &l.temporary[&i.result.id],
                    code,
                    calls,
                )?;
                code.push(0xe9);
                exits.push(emit_jump_placeholder(code));
                patch_jumps_to_current(&[next], code);
            }
            code.extend_from_slice(&[0x0f, 0x0b]);
            patch_jumps_to_current(&exits, code);
        }
        c::Operation::ProcessBind(value) => copy(&l.values[value], dest, code),
        c::Operation::ProcessAggregate(fields) => {
            let Place::Aggregate(places) = dest else {
                unreachable!("verified process aggregate")
            };
            for (field, place) in fields.iter().zip(places) {
                copy(&l.values[field], place, code);
            }
        }
        c::Operation::ProcessProject { aggregate, field } => {
            let Place::Aggregate(fields) = &l.values[aggregate] else {
                unreachable!("verified process projection")
            };
            copy(&fields[*field], dest, code);
        }
        c::Operation::StaticData(id) => {
            let (address, length) = data
                .get(id.0)
                .ok_or_else(|| unsupported("missing static data artifact"))?;
            let (pointer, len) = array_slots(dest);
            code.extend_from_slice(&[0x48, 0xb8]);
            emit_address(code, relocations, AddressTarget::Data(*address));
            store(pointer, code);
            code.push(0xb8);
            code.extend_from_slice(&length.to_le_bytes());
            store(len, code);
        }
        c::Operation::StaticBytesLen(bytes) => {
            load(array_slots(&l.values[bytes]).1, code);
            store(dest.scalar(), code);
        }
        c::Operation::StaticBytesGet { bytes, index } => {
            array_address(&l.values[bytes], source(index), 1, code);
            code.extend_from_slice(&[0x0f, 0xb6, 0x03]);
            store(dest.scalar(), code);
        }
        c::Operation::Constant(id) => {
            match m.constants[id.0] {
                c::Constant::Unit => return Ok(()),
                c::Constant::U64(v) => {
                    code.extend_from_slice(&[0x48, 0xb8]);
                    code.extend_from_slice(&v.to_le_bytes());
                }
                c::Constant::I64(v) => {
                    code.extend_from_slice(&[0x48, 0xb8]);
                    code.extend_from_slice(&v.to_le_bytes());
                }
                ref c => {
                    let bits = match c {
                        c::Constant::I32(v) | c::Constant::StandardDescriptor(v) => *v as u32,
                        c::Constant::F32Bits(v) | c::Constant::U32(v) => *v,
                        c::Constant::U8(v) => u32::from(*v),
                        c::Constant::Bool(v) => u32::from(*v),
                        _ => unreachable!(),
                    };
                    code.push(0xb8);
                    code.extend_from_slice(&bits.to_le_bytes());
                }
            }
            store(dest.scalar(), code);
        }
        c::Operation::Binary { op, lhs, rhs } => {
            match accumulator {
                Some(id) if id == *lhs => binary_with_accumulator(*op, source(rhs), true, code),
                Some(id) if id == *rhs => binary_with_accumulator(*op, source(lhs), false, code),
                _ => binary(*op, source(lhs), source(rhs), code),
            }
            if !keep_accumulator {
                store(dest.scalar(), code);
            }
        }
        c::Operation::Compare { op, lhs, rhs } => {
            compare(*op, source(lhs), source(rhs), code);
            store(dest.scalar(), code);
        }
        c::Operation::Convert(id) => convert(source(id), dest.scalar(), code),
        c::Operation::Bitcast(id) => {
            load(source(id), code);
            store(dest.scalar(), code);
        }
        c::Operation::Sqrt(id) => {
            float_load(source(id), false, code);
            code.extend_from_slice(&[0xf3, 0x0f, 0x51, 0xc0]);
            float_bits(code);
            store(dest.scalar(), code);
        }
        c::Operation::Call {
            function,
            arguments,
        } => {
            let args = arguments
                .iter()
                .flat_map(|id| l.values[id].leaves())
                .collect::<Vec<_>>();
            call(*function, &args, &dest.leaves(), code, calls)?;
        }
        c::Operation::Intrinsic {
            intrinsic,
            arguments,
        }
        | c::Operation::ProcessArray {
            intrinsic,
            arguments,
        }
        | c::Operation::ProcessCuda {
            intrinsic,
            arguments,
        }
        | c::Operation::ProcessIo {
            intrinsic,
            arguments,
        } => {
            intrinsic_instruction(
                m,
                &m.intrinsics[intrinsic.0],
                arguments,
                dest,
                l,
                l.temporary.get(&i.result.id),
                CodeOutput {
                    code,
                    external_calls,
                    calls,
                    relocations,
                },
            )?;
        }
        c::Operation::Variant { variant, fields }
        | c::Operation::ProcessVariant { variant, fields } => {
            if let Place::Scalar(pointer) = dest {
                let leaves = fields
                    .iter()
                    .flat_map(|v| l.values[v].leaves())
                    .collect::<Vec<_>>();
                let bytes = shell_bytes(leaves.len())?;
                code.push(0xbe);
                code.extend_from_slice(&bytes.to_le_bytes());
                mmap_with_failure(code, m.heap_syscall_failure);
                store(*pointer, code);
                code.extend_from_slice(&[0x48, 0xc7, 0x00]);
                code.extend_from_slice(&(*variant as i32).to_le_bytes());
                for (index, slot) in leaves.iter().enumerate() {
                    load(*slot, code);
                    memory(&[0x4c, 0x8b, 0x9d], pointer.offset, code);
                    memory(&[0x49, 0x89, 0x83], ((index + 1) * 8) as i32, code);
                }
            } else {
                let Place::Aggregate(places) = dest else {
                    unreachable!("verified variant");
                };
                // Inactive inline fields travel through calls and snapshots too.
                code.extend_from_slice(&[0x31, 0xc0]);
                for slot in dest.leaves() {
                    store(slot, code);
                }
                code.push(0xb8);
                code.extend_from_slice(&(*variant as u32).to_le_bytes());
                store(places[0].scalar(), code);
                let Place::Aggregate(selected) = &places[variant + 1] else {
                    unreachable!();
                };
                for (value, dest) in fields.iter().zip(selected) {
                    copy(&l.values[value], dest, code);
                }
            }
        }
        c::Operation::VariantPeek { value, variant } => {
            let Place::Aggregate(result) = dest else {
                unreachable!("verified peek result")
            };
            let adt = &l.values[value];
            copy(adt, &result[0], code);
            adt_tag(adt, code);
            code.push(0x3d);
            code.extend_from_slice(&(*variant as u32).to_le_bytes());
            require(code, 0x74);
            match adt {
                Place::Aggregate(places) => copy(&places[variant + 1], &result[1], code),
                Place::Scalar(pointer) => {
                    for (index, slot) in result[1].leaves().iter().enumerate() {
                        memory(&[0x4c, 0x8b, 0x9d], pointer.offset, code);
                        memory(&[0x49, 0x8b, 0x83], ((index + 1) * 8) as i32, code);
                        store(*slot, code);
                    }
                }
                _ => unreachable!("verified ADT"),
            }
        }
        c::Operation::CopyAt { value, path }
        | c::Operation::VariantTagAt { value, path }
        | c::Operation::ProcessVariantTagAt { value, path } => {
            let Place::Aggregate(result) = dest else {
                unreachable!("verified owner return")
            };
            copy(&l.values[value], &result[0], code);
            nested_adt_tag(
                m,
                &l.values[value],
                l.types[value],
                path,
                code,
                matches!(i.operation, c::Operation::CopyAt { .. }).then_some(&result[1]),
            )?;
            if !matches!(i.operation, c::Operation::CopyAt { .. }) {
                store(result[1].scalar(), code);
            }
        }
        c::Operation::VariantTag(value) => {
            let Place::Aggregate(result) = dest else {
                unreachable!("verified tag result");
            };
            copy(&l.values[value], &result[0], code);
            adt_tag(&l.values[value], code);
            store(result[1].scalar(), code);
        }
        c::Operation::VariantUnpack { value, variant }
        | c::Operation::ProcessVariantUnpack { value, variant } => {
            let adt = &l.values[value];
            adt_tag(adt, code);
            code.push(0x3d);
            code.extend_from_slice(&(*variant as u32).to_le_bytes());
            require(code, 0x74);
            match adt {
                Place::Aggregate(places) => copy(&places[variant + 1], dest, code),
                Place::Scalar(pointer) => {
                    let leaves = dest.leaves();
                    for (index, slot) in leaves.iter().enumerate() {
                        memory(&[0x4c, 0x8b, 0x9d], pointer.offset, code);
                        memory(&[0x49, 0x8b, 0x83], ((index + 1) * 8) as i32, code);
                        store(*slot, code);
                    }
                    load(*pointer, code);
                    code.extend_from_slice(&[0x48, 0x89, 0xc7, 0xbe]);
                    code.extend_from_slice(&shell_bytes(leaves.len())?.to_le_bytes());
                    code.extend_from_slice(&[0xb8, 11, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0]);
                    heap_syscall_check(code, m.heap_syscall_failure);
                }
                _ => unreachable!("verified ADT"),
            }
        }
        c::Operation::CloneView(view) => {
            let c::Type::PayloadView { payload } = m.types[l.types[view].0] else {
                unreachable!();
            };
            let temp = &l.temporary[&i.result.id];
            view_load(source(view), temp, code);
            let clone_type = if matches!(m.types[payload.0], c::Type::RcAlternative { .. }) {
                payload
            } else {
                m.process_payload(payload)
            };
            match &m.types[clone_type.0] {
                c::Type::RcAlternative { .. } => {
                    let Place::Aggregate(input) = temp else {
                        unreachable!()
                    };
                    rc_positive(input[0].scalar(), code);
                    code.extend_from_slice(&[0x48, 0x3d, 0xff, 0xff, 0xff, 0x7f]);
                    require(code, 0x7c);
                    code.extend_from_slice(&[0x48, 0x83, 0xc0, 1, 0x48, 0x89, 0x03]);
                    if let Place::Aggregate(output) = dest {
                        copy(&input[0], &output[0], code);
                        load(input[1].scalar(), code);
                        code.extend_from_slice(&[0x83, 0xc8, 1]);
                        store(output[1].scalar(), code);
                    } else {
                        copy(&input[0], dest, code);
                    }
                }
                c::Type::Resource {
                    kind:
                        c::ResourceKind::Array { .. }
                        | c::ResourceKind::ArrayVl
                        | c::ResourceKind::ArrayVlPtx,
                    ..
                } => {
                    let (size, _) = array_element(m, m.process_payload(payload))?;
                    array_new(
                        m,
                        m.process_payload(payload),
                        array_slots(temp).1,
                        dest,
                        size,
                        code,
                    )?;
                    array_copy(temp, dest, size, code);
                }
                c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    ..
                } => {
                    rc_positive(temp.scalar(), code);
                    code.extend_from_slice(&[0x48, 0x3d, 0xff, 0xff, 0xff, 0x7f]);
                    require(code, 0x7c);
                    code.extend_from_slice(&[0x48, 0x83, 0xc0, 1, 0x48, 0x89, 0x03]);
                    copy(temp, dest, code);
                }
                _ => copy(temp, dest, code),
            }
        }
        c::Operation::ViewProject { view, field } => {
            let c::Type::PayloadView { payload } = m.types[l.types[view].0] else {
                unreachable!();
            };
            let (c::Type::Tuple(fields)
            | c::Type::Struct { fields, .. }
            | c::Type::ProcessShape { fields, .. }) = &m.types[m.process_payload(payload).0]
            else {
                unreachable!();
            };
            let offset = fields[..*field].iter().try_fold(0usize, |n, t| {
                n.checked_add(region_words(m, *t)?)
                    .ok_or_else(|| unsupported("view offset overflow"))
            })?;
            load(source(view), code);
            view_offset(offset, code)?;
            store(dest.scalar(), code);
        }
        c::Operation::ViewVariantTag(view) | c::Operation::ViewVariantField { view, .. } => {
            let c::Type::PayloadView { payload } = m.types[l.types[view].0] else {
                unreachable!();
            };
            let (c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. }) =
                &m.types[m.process_payload(payload).0]
            else {
                unreachable!();
            };
            view_adt_base(m, payload, source(view), code);
            if let c::Operation::ViewVariantField { variant, field, .. } = &i.operation {
                code.extend_from_slice(&[0x81, 0x38]);
                code.extend_from_slice(&(*variant as i32).to_le_bytes());
                require(code, 0x74);
                let prior = if m.ownership(m.process_payload(payload)) == c::Ownership::Copy {
                    variants[..*variant]
                        .iter()
                        .flat_map(|v| &v.fields)
                        .try_fold(1usize, |n, t| {
                            n.checked_add(region_words(m, *t)?)
                                .ok_or_else(|| unsupported("view offset overflow"))
                        })?
                } else {
                    1
                };
                let offset =
                    variants[*variant].fields[..*field]
                        .iter()
                        .try_fold(prior, |n, t| {
                            n.checked_add(region_words(m, *t)?)
                                .ok_or_else(|| unsupported("view offset overflow"))
                        })?;
                view_offset(offset, code)?;
            } else {
                code.extend_from_slice(&[0x8b, 0x00]);
            }
            store(dest.scalar(), code);
        }
        c::Operation::RcStorage(value) | c::Operation::WidenPayload(value) => {
            copy(&l.values[value], dest, code)
        }
        c::Operation::RcNew {
            payload,
            clone,
            drop,
        } => {
            rc_instruction(
                m,
                c::RcIntrinsic::New,
                i.result.ty,
                &l.values[payload],
                dest,
                None,
                CodeOutput {
                    code,
                    calls,
                    external_calls,
                    relocations,
                },
            )?;
            let words = l.values[payload].leaves().len();
            for (offset, target) in [
                (words + 1, CodeTarget::Function(*clone)),
                (words + 2, CodeTarget::RcDrop(*drop)),
            ] {
                code.extend_from_slice(&[0x48, 0x8d, 0x05]); // immutable RIP-relative code identity
                calls.push((emit_jump_placeholder(code), target));
                memory(&[0x4c, 0x8b, 0x9d], dest.scalar().offset, code);
                memory(&[0x49, 0x89, 0x83], (offset * 8) as i32, code);
            }
        }
        c::Operation::RcShare(value) | c::Operation::ProcessRcShare(value) => {
            if let c::Type::RcAlternative { .. } = m.types[l.types[value].0] {
                let Place::Aggregate(input) = &l.values[value] else {
                    unreachable!()
                };
                let Place::Aggregate(outputs) = dest else {
                    unreachable!()
                };
                let Place::Aggregate(second) = &outputs[1] else {
                    unreachable!()
                };
                rc_positive(input[0].scalar(), code);
                code.extend_from_slice(&[0x48, 0x3d, 0xff, 0xff, 0xff, 0x7f]);
                require(code, 0x7c);
                code.extend_from_slice(&[0x48, 0x83, 0xc0, 1, 0x48, 0x89, 0x03]);
                copy(&l.values[value], &outputs[0], code);
                copy(&input[0], &second[0], code);
                load(input[1].scalar(), code);
                code.extend_from_slice(&[0x83, 0xc8, 1]);
                store(second[1].scalar(), code);
                return Ok(());
            }
            rc_instruction(
                m,
                c::RcIntrinsic::Share,
                m.process_payload(l.types[value]),
                &l.values[value],
                dest,
                None,
                CodeOutput {
                    code,
                    calls,
                    external_calls,
                    relocations,
                },
            )?;
        }
        c::Operation::RcRead { value, .. } | c::Operation::ProcessRcRead { value, .. } => {
            if let c::Type::RcAlternative { handles, .. } = &m.types[l.types[value].0] {
                let Place::Aggregate(fields) = &l.values[value] else {
                    unreachable!()
                };
                let mut exits = vec![];
                for (case, handle) in handles.iter().enumerate() {
                    load(fields[1].scalar(), code);
                    code.extend_from_slice(&[0xd1, 0xe8, 0x3d]);
                    code.extend_from_slice(&(case as i32).to_le_bytes());
                    code.extend_from_slice(&[0x0f, 0x85]);
                    let next = emit_jump_placeholder(code);
                    rc_read_instruction(
                        m,
                        *handle,
                        &l.values[value],
                        dest,
                        &l.temporary[&i.result.id],
                        code,
                        calls,
                    )?;
                    code.push(0xe9);
                    exits.push(emit_jump_placeholder(code));
                    patch_jumps_to_current(&[next], code);
                }
                code.extend_from_slice(&[0x0f, 0x0b]);
                patch_jumps_to_current(&exits, code);
                return Ok(());
            }
            rc_read_instruction(
                m,
                match &m.types[l.types[value].0] {
                    c::Type::RcAlternative { handles, .. } => handles[0],
                    _ => m.process_payload(l.types[value]),
                },
                &l.values[value],
                dest,
                &l.temporary[&i.result.id],
                code,
                calls,
            )?;
        }
        c::Operation::RcRelease { value, .. } | c::Operation::ProcessRcRelease { value, .. } => {
            rc_release_instruction(
                m,
                match &m.types[l.types[value].0] {
                    c::Type::RcAlternative { handles, .. } => handles[0],
                    _ => m.process_payload(l.types[value]),
                },
                &l.values[value],
                &l.temporary[&i.result.id],
                code,
                calls,
            )?;
        }
        c::Operation::Aggregate(fields) => {
            let Place::Aggregate(places) = dest else {
                unreachable!("verified aggregate")
            };
            for (value, dest) in fields.iter().zip(places) {
                copy(&l.values[value], dest, code);
            }
        }
        c::Operation::Project { aggregate, field } => {
            let Place::Aggregate(fields) = &l.values[aggregate] else {
                unreachable!("verified projection")
            };
            copy(&fields[*field], dest, code);
        }
        c::Operation::LocalAllocInit { region, initial } => {
            memory(&[0x48, 0x8d, 0x85], l.regions[region.index].offset, code);
            store(dest.scalar(), code);
            memory_store(dest.scalar(), &l.values[initial], code);
        }
        c::Operation::Load(reference) => {
            for (index, dest) in dest.leaves().iter().enumerate() {
                memory(&[0x4c, 0x8b, 0x9d], source(reference).offset, code);
                memory(&[0x49, 0x8b, 0x83], (index * 8) as i32, code);
                store(*dest, code);
            }
        }
        c::Operation::Store { reference, value } => {
            memory_store(source(reference), &l.values[value], code)
        }
    }
    Ok(())
}
