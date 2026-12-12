use super::*;

pub(super) fn allocate(m: &c::Module, ty: c::TypeId, frame: &mut Frame) -> Result<Place> {
    let kind = match &m.types[ty.0] {
        c::Type::RcAlternative { .. } => {
            return Ok(Place::Aggregate(vec![
                Place::Scalar(frame.slot(Scalar::Pointer)?),
                Place::Scalar(frame.slot(Scalar::I32)?),
            ]));
        }
        c::Type::ProcessAlias { payload } => return allocate(m, *payload, frame),
        c::Type::Unit => return Ok(Place::Unit),
        c::Type::Tuple(fields)
        | c::Type::Struct { fields, .. }
        | c::Type::ProcessShape { fields, .. } => {
            return Ok(Place::Aggregate(
                fields
                    .iter()
                    .map(|t| allocate(m, *t, frame))
                    .collect::<Result<_>>()?,
            ));
        }
        c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
            if m.ownership(ty) == c::Ownership::Linear {
                return Ok(Place::Scalar(frame.slot(Scalar::Pointer)?));
            }
            let mut places = vec![Place::Scalar(frame.slot(Scalar::I32)?)];
            for v in variants {
                places.push(Place::Aggregate(
                    v.fields
                        .iter()
                        .map(|t| allocate(m, *t, frame))
                        .collect::<Result<_>>()?,
                ));
            }
            return Ok(Place::Aggregate(places));
        }
        c::Type::PayloadView { .. }
        | c::Type::LeakBox { .. }
        | c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            ..
        } => Scalar::Pointer,
        c::Type::Resource {
            kind: c::ResourceKind::OwnedSlots,
            ..
        } => {
            return Ok(Place::Aggregate(vec![
                Place::Scalar(frame.slot(Scalar::Pointer)?),
                Place::Scalar(frame.slot(Scalar::I32)?),
                Place::Scalar(frame.slot(Scalar::I64)?),
            ]));
        }
        c::Type::Resource {
            kind:
                c::ResourceKind::Array { .. } | c::ResourceKind::ArrayVl | c::ResourceKind::ArrayVlPtx,
            ..
        } => {
            return Ok(Place::Aggregate(vec![
                Place::Scalar(frame.slot(Scalar::Pointer)?),
                Place::Scalar(frame.slot(Scalar::I32)?),
            ]));
        }
        c::Type::StaticBytes => {
            return Ok(Place::Aggregate(vec![
                Place::Scalar(frame.slot(Scalar::Pointer)?),
                Place::Scalar(frame.slot(Scalar::I32)?),
            ]));
        }
        c::Type::I32 | c::Type::FileDescriptor | c::Type::StandardDescriptor => Scalar::I32,
        c::Type::I64 => Scalar::I64,
        c::Type::U32 => Scalar::U32,
        c::Type::U64 => Scalar::U64,
        c::Type::F32 => Scalar::F32,
        c::Type::U8 => Scalar::U8,
        c::Type::Bool => Scalar::Bool,
        c::Type::Ref {
            space: c::AddressSpace::CpuLocal,
            ..
        } => Scalar::Pointer,
        ty => return Err(unsupported(format!("unsupported type {ty:?}"))),
    };
    Ok(Place::Scalar(frame.slot(kind)?))
}
pub(super) struct FunctionLayout {
    pub(super) types: HashMap<c::ValueId, c::TypeId>,
    pub(super) temporary: HashMap<c::ValueId, Place>,
    pub(super) values: HashMap<c::ValueId, Place>,
    pub(super) scratch: Vec<Vec<Place>>,
    pub(super) regions: Vec<Slot>,
    pub(super) edge_forwarding: Vec<Option<EdgeForwarding>>,
    pub(super) register_results: std::collections::HashSet<c::ValueId>,
}

fn register_results(m: &c::Module, f: &c::Function) -> std::collections::HashSet<c::ValueId> {
    let mut uses = HashMap::<_, u8>::new();
    for block in &f.blocks {
        for pair in block.instructions.windows(2) {
            let [producer, consumer] = pair else {
                unreachable!()
            };
            let c::Operation::Binary {
                op: producer_op, ..
            } = producer.operation
            else {
                continue;
            };
            let c::Operation::Binary {
                op: consumer_op,
                lhs,
                rhs,
            } = consumer.operation
            else {
                continue;
            };
            let result = producer.result.id;
            if (result == lhs || result == rhs)
                && matches!(
                    m.types[producer.result.ty.0],
                    c::Type::I32 | c::Type::U32 | c::Type::I64 | c::Type::U64
                )
                && register_arithmetic(producer_op)
                && register_arithmetic(consumer_op)
            {
                uses.insert(result, 0);
            }
        }
    }
    if !uses.is_empty() {
        for block in &f.blocks {
            for value in block
                .instructions
                .iter()
                .flat_map(|i| i.operation.operands())
                .chain(
                    block
                        .terminator
                        .as_ref()
                        .expect("verified terminator")
                        .operands(),
                )
            {
                if let Some(count) = uses.get_mut(&value) {
                    *count = count.saturating_add(1);
                }
            }
        }
    }
    uses.into_iter()
        .filter_map(|(id, uses)| (uses == 1).then_some(id))
        .collect()
}

pub(super) struct EdgeForwarding {
    pub(super) target: c::BlockId,
    // A Unit constant defined in the intermediate block has no stack leaves.
    pub(super) arguments: Vec<Option<usize>>,
}

fn forwarding_target(m: &c::Module, b: &c::Block, index: usize) -> Option<EdgeForwarding> {
    let Some(c::Terminator::Br(edge)) = &b.terminator else {
        return None;
    };
    if edge.block.index == index || !edge.end_regions.is_empty() {
        return None;
    }
    let mut units = std::collections::HashSet::new();
    for i in &b.instructions {
        if !matches!(&i.operation, c::Operation::Constant(id) if matches!(m.constants[id.0], c::Constant::Unit))
        {
            return None;
        }
        units.insert(i.result.id);
    }
    let parameters: HashMap<_, _> = b
        .parameters
        .iter()
        .enumerate()
        .map(|(i, value)| (value.id, i))
        .collect();
    let arguments = edge
        .arguments
        .iter()
        .map(|id| {
            if units.contains(id) {
                Some(None)
            } else {
                parameters.get(id).copied().map(Some)
            }
        })
        .collect::<Option<_>>()?;
    Some(EdgeForwarding {
        target: edge.block,
        arguments,
    })
}

fn edge_forwarding(m: &c::Module, f: &c::Function) -> Vec<Option<EdgeForwarding>> {
    let mut definitions = HashMap::new();
    let mut forwarding: Vec<_> = f
        .blocks
        .iter()
        .enumerate()
        .map(|(index, block)| {
            let target = forwarding_target(m, block, index)?;
            definitions.extend(block.parameters.iter().map(|value| (value.id, index)));
            Some(target)
        })
        .collect();
    if definitions.is_empty() {
        return forwarding;
    }
    // A direct use outside a forwarding block still needs that parameter's
    // stack snapshot. Only references through edge arguments can be remapped.
    for (index, block) in f.blocks.iter().enumerate() {
        let operands = block
            .instructions
            .iter()
            .flat_map(|i| i.operation.operands())
            .chain(
                block
                    .terminator
                    .as_ref()
                    .expect("verified terminator")
                    .operands(),
            );
        for id in operands {
            if let Some(&definition) = definitions.get(&id)
                && definition != index
            {
                forwarding[definition] = None;
            }
        }
    }
    forwarding
}
pub(super) fn region_words(m: &c::Module, ty: c::TypeId) -> Result<usize> {
    match &m.types[ty.0] {
        c::Type::RcAlternative { .. } => Ok(2),
        c::Type::ProcessAlias { payload } => region_words(m, *payload),
        c::Type::Unit => Ok(0),
        c::Type::Tuple(fields)
        | c::Type::Struct { fields, .. }
        | c::Type::ProcessShape { fields, .. } => fields.iter().try_fold(0usize, |n, field| {
            n.checked_add(region_words(m, *field)?)
                .ok_or_else(|| unsupported("region size overflow"))
        }),
        c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
            if m.ownership(ty) == c::Ownership::Linear {
                return Ok(1);
            }
            variants
                .iter()
                .flat_map(|v| &v.fields)
                .try_fold(1usize, |n, t| {
                    n.checked_add(region_words(m, *t)?)
                        .ok_or_else(|| unsupported("ADT region size overflow"))
                })
        }
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            ..
        } => Ok(1),
        c::Type::Resource {
            kind: c::ResourceKind::OwnedSlots,
            ..
        } => Ok(3),
        c::Type::Resource {
            kind:
                c::ResourceKind::Array { .. } | c::ResourceKind::ArrayVl | c::ResourceKind::ArrayVlPtx,
            ..
        } => Ok(2),
        c::Type::StaticBytes => Ok(2),
        c::Type::LeakBox { .. }
        | c::Type::FileDescriptor
        | c::Type::StandardDescriptor
        | c::Type::I32
        | c::Type::I64
        | c::Type::U32
        | c::Type::U64
        | c::Type::F32
        | c::Type::U8
        | c::Type::Bool
        | c::Type::Ref {
            space: c::AddressSpace::CpuLocal,
            ..
        } => Ok(1),
        ty => Err(unsupported(format!("unsupported region type {ty:?}"))),
    }
}
// A borrowed parameter slot is stable only until this block's edge copies.
// Reject the entire block if any instruction result can be read after that
// transfer; this also covers descendants of the existing structural views.
fn block_confined_results(f: &c::Function) -> Vec<bool> {
    let definitions: HashMap<_, _> = f
        .blocks
        .iter()
        .enumerate()
        .flat_map(|(block, b)| b.instructions.iter().map(move |i| (i.result.id, block)))
        .collect();
    let mut confined = vec![true; f.blocks.len()];
    for (block, b) in f.blocks.iter().enumerate() {
        let operands = b
            .instructions
            .iter()
            .flat_map(|i| i.operation.operands())
            .chain(
                b.terminator
                    .as_ref()
                    .expect("verified terminator")
                    .operands(),
            );
        for value in operands {
            if let Some(&definition) = definitions.get(&value)
                && definition != block
            {
                confined[definition] = false;
            }
        }
    }
    confined
}

pub(super) fn layout(m: &c::Module, f: &c::Function, frame: &mut Frame) -> Result<FunctionLayout> {
    let mut values = HashMap::new();
    let mut types = HashMap::new();
    let mut temporary = HashMap::new();
    let mut scratch = vec![];
    for b in &f.blocks {
        for v in b
            .parameters
            .iter()
            .chain(b.instructions.iter().map(|i| &i.result))
        {
            values.insert(v.id, allocate(m, v.ty, frame)?);
            types.insert(v.id, v.ty);
        }
        scratch.push(
            b.parameters
                .iter()
                .map(|v| allocate(m, v.ty, frame))
                .collect::<Result<_>>()?,
        );
    }
    let confined = block_confined_results(f);
    for (block, b) in f.blocks.iter().enumerate() {
        let parameters: std::collections::HashSet<_> = b.parameters.iter().map(|v| v.id).collect();
        // Instruction results have private storage; same-block structural views
        // can name it directly. Structural views of parameters and cross-block
        // sources retain copies. Owner forwarding below has the stronger whole-
        // block confinement guard; loaded elements and edge scratch stay fresh.
        let mut local = std::collections::HashSet::new();
        for i in &b.instructions {
            let view = match &i.operation {
                c::Operation::Aggregate(fields) | c::Operation::ProcessAggregate(fields)
                    if fields.iter().all(|id| local.contains(id)) =>
                {
                    Some(Place::Aggregate(
                        fields.iter().map(|id| values[id].clone()).collect(),
                    ))
                }
                c::Operation::Project { aggregate, field }
                | c::Operation::ProcessProject { aggregate, field }
                    if local.contains(aggregate) =>
                {
                    let Place::Aggregate(fields) = &values[aggregate] else {
                        unreachable!("verified structural projection")
                    };
                    Some(fields[*field].clone())
                }
                c::Operation::ProcessBind(value) if local.contains(value) => {
                    Some(values[value].clone())
                }
                c::Operation::Intrinsic {
                    intrinsic,
                    arguments,
                }
                | c::Operation::ProcessArray {
                    intrinsic,
                    arguments,
                } if confined[block]
                    && arguments
                        .first()
                        .is_some_and(|id| local.contains(id) || parameters.contains(id)) =>
                {
                    match c::decode_array_intrinsic(&m.intrinsics[intrinsic.0]) {
                        Some((c::ArrayIntrinsic::Get | c::ArrayIntrinsic::Len, _, _)) => {
                            let Place::Aggregate(mut fields) = values[&i.result.id].clone() else {
                                unreachable!("verified owner-return tuple")
                            };
                            fields[0] = values[&arguments[0]].clone();
                            Some(Place::Aggregate(fields))
                        }
                        Some((c::ArrayIntrinsic::Set, _, _)) => Some(values[&arguments[0]].clone()),
                        _ => None,
                    }
                }
                _ => None,
            };
            if let Some(view) = view {
                values.insert(i.result.id, view);
            }
            local.insert(i.result.id);
            match &i.operation {
                c::Operation::CloneView(view) => {
                    let c::Type::PayloadView { payload } = m.types[types[view].0] else {
                        unreachable!();
                    };
                    temporary.insert(i.result.id, allocate(m, payload, frame)?);
                }
                c::Operation::RcRead { .. }
                | c::Operation::ProcessRcRead { .. }
                | c::Operation::RcAlternativeRelease(_)
                | c::Operation::RcRelease { .. }
                | c::Operation::ProcessRcRelease { .. } => {
                    temporary.insert(
                        i.result.id,
                        Place::Aggregate(vec![
                            Place::Scalar(frame.slot(Scalar::Pointer)?),
                            Place::Scalar(frame.slot(Scalar::Pointer)?),
                        ]),
                    );
                }
                c::Operation::Intrinsic { intrinsic, .. }
                | c::Operation::ProcessArray { intrinsic, .. } => {
                    if c::decode_slots_intrinsic(&m.intrinsics[intrinsic.0]).is_some() {
                        temporary.insert(i.result.id, Place::Scalar(frame.slot(Scalar::Pointer)?));
                    }
                    if matches!(
                        c::decode_owned_rc_intrinsic(&m.intrinsics[intrinsic.0]),
                        Some((c::RcIntrinsic::Read | c::RcIntrinsic::Release, _))
                    ) {
                        temporary.insert(
                            i.result.id,
                            Place::Aggregate(vec![
                                Place::Scalar(frame.slot(Scalar::Pointer)?),
                                Place::Scalar(frame.slot(Scalar::Pointer)?),
                            ]),
                        );
                    }
                    if let Some((_, array, _)) =
                        c::decode_array_intrinsic(&m.intrinsics[intrinsic.0])
                        && array_rc_element(m, array).is_some()
                    {
                        temporary.insert(
                            i.result.id,
                            Place::Aggregate(vec![
                                Place::Scalar(frame.slot(Scalar::I64)?),
                                Place::Scalar(frame.slot(Scalar::Pointer)?),
                                Place::Scalar(frame.slot(Scalar::Pointer)?),
                            ]),
                        );
                    }
                }
                _ => {}
            }
        }
    }
    let mut regions = vec![];
    for r in &f.regions {
        let words = region_words(m, r.ty)?.max(1);
        let bytes = i32::try_from(
            words
                .checked_mul(8)
                .ok_or_else(|| unsupported("region size overflow"))?,
        )
        .map_err(|_| unsupported("region exceeds i32 offsets"))?;
        frame.bytes = frame
            .bytes
            .checked_add(bytes)
            .ok_or_else(|| unsupported("stack frame exceeds i32 offsets"))?;
        regions.push(Slot {
            offset: -frame.bytes,
            kind: Scalar::Pointer,
        });
    }
    Ok(FunctionLayout {
        types,
        temporary,
        values,
        scratch,
        regions,
        edge_forwarding: edge_forwarding(m, f),
        register_results: register_results(m, f),
    })
}
