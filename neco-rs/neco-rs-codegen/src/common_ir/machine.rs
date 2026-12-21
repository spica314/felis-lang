use super::*;

pub(super) fn memory(opcode: &[u8], offset: i32, code: &mut Vec<u8>) {
    code.extend_from_slice(opcode);
    code.extend_from_slice(&offset.to_le_bytes());
}
/// Load scalar bits into rax; narrow leaves are zero extended.
pub(super) fn load(s: Slot, code: &mut Vec<u8>) {
    let op: &[u8] = match s.kind {
        Scalar::I64 | Scalar::U64 | Scalar::Pointer => &[0x48, 0x8b, 0x85],
        Scalar::I32 | Scalar::U32 | Scalar::F32 => &[0x8b, 0x85],
        Scalar::U8 | Scalar::Bool => &[0x0f, 0xb6, 0x85],
    };
    memory(op, s.offset, code);
}
pub(super) fn store(s: Slot, code: &mut Vec<u8>) {
    let op: &[u8] = match s.kind {
        Scalar::I64 | Scalar::U64 | Scalar::Pointer => &[0x48, 0x89, 0x85],
        Scalar::I32 | Scalar::U32 | Scalar::F32 => &[0x89, 0x85],
        Scalar::U8 | Scalar::Bool => &[0x88, 0x85],
    };
    memory(op, s.offset, code);
}
pub(super) fn float_load(s: Slot, rhs: bool, code: &mut Vec<u8>) {
    memory(
        &[0xf3, 0x0f, 0x10, if rhs { 0x8d } else { 0x85 }],
        s.offset,
        code,
    );
}
pub(super) fn float_bits(code: &mut Vec<u8>) {
    code.extend_from_slice(&[0x66, 0x0f, 0x7e, 0xc0]);
}
pub(super) fn copy(from: &Place, to: &Place, code: &mut Vec<u8>) {
    for (source, dest) in from.leaves().into_iter().zip(to.leaves()) {
        if source.offset != dest.offset {
            load(source, code);
            store(dest, code);
        }
    }
}
/// A direct copy is safe only when no destination can overwrite any source.
/// Identity leaves do not write anything. Cycles and even acyclic dependencies
/// conservatively capture every remaining source in the original private scratch.
/// Slots are disjoint qwords, including narrow scalar leaves; heap aliasing is
/// irrelevant here because these instructions only copy stack-resident bits.
pub(super) fn edge_copies(copies: &[(Slot, Slot, Slot)], code: &mut Vec<u8>) {
    let sources: std::collections::HashSet<_> = copies.iter().map(|(s, _, _)| s.offset).collect();
    if copies.iter().all(|(_, _, d)| !sources.contains(&d.offset)) {
        for (source, _, dest) in copies {
            load(*source, code);
            store(*dest, code);
        }
    } else {
        for (source, tmp, _) in copies {
            load(*source, code);
            store(*tmp, code);
        }
        for (_, tmp, dest) in copies {
            load(*tmp, code);
            store(*dest, code);
        }
    }
}
pub(super) fn edge(
    e: &c::Edge,
    f: &c::Function,
    l: &FunctionLayout,
    code: &mut Vec<u8>,
    patches: &mut Vec<(usize, usize)>,
) {
    let forwarding = if e.end_regions.is_empty() {
        l.edge_forwarding[e.block.index].as_ref()
    } else {
        None
    };
    let target = forwarding.map_or(e.block, |plan| plan.target);
    let dest = &f.blocks[target.index].parameters;
    let scratch = &l.scratch[target.index];
    let copies = dest
        .iter()
        .zip(scratch)
        .enumerate()
        .filter_map(|(index, (dest, tmp))| {
            let index = match forwarding {
                Some(plan) => plan.arguments[index]?,
                None => index,
            };
            Some((e.arguments[index], tmp, dest))
        })
        .flat_map(|(arg, tmp, dest)| {
            l.values[&arg]
                .leaves()
                .into_iter()
                .zip(tmp.leaves())
                .zip(l.values[&dest.id].leaves())
                .map(|((source, tmp), dest)| (source, tmp, dest))
        })
        .filter(|(source, _, dest)| source.offset != dest.offset)
        .collect::<Vec<_>>();
    edge_copies(&copies, code);
    code.push(0xe9);
    patches.push((emit_jump_placeholder(code), target.index));
}
pub(super) fn call(
    function: c::FunctionId,
    arguments: &[Slot],
    result: &[Slot],
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    call_target(Some(function), None, arguments, result, code, calls)
}
pub(super) fn call_target(
    function: Option<c::FunctionId>,
    pointer: Option<Slot>,
    arguments: &[Slot],
    result: &[Slot],
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    let padding = (arguments.len() + 1 + result.len()) % 2;
    let buffer_bytes = u32::try_from((result.len() + padding) * 8)
        .map_err(|_| unsupported("call buffer too large"))?;
    code.extend_from_slice(&[0x48, 0x81, 0xec]);
    code.extend_from_slice(&buffer_bytes.to_le_bytes());
    for arg in arguments.iter().rev() {
        load(*arg, code);
        code.push(0x50);
    }
    memory(
        &[0x4c, 0x8d, 0x9c, 0x24],
        (arguments.len() * 8) as i32,
        code,
    );
    code.extend_from_slice(&[0x41, 0x53]);
    if let Some(function) = function {
        code.push(0xe8);
        calls.push((emit_jump_placeholder(code), CodeTarget::Function(function)));
    } else {
        load(pointer.expect("indirect call target"), code);
        code.extend_from_slice(&[0xff, 0xd0]);
    }
    code.extend_from_slice(&[0x48, 0x81, 0xc4]);
    code.extend_from_slice(&(((arguments.len() + 1) * 8) as u32).to_le_bytes());
    for dest in result {
        code.push(0x58);
        store(*dest, code);
    }
    if padding != 0 {
        code.extend_from_slice(&[0x48, 0x83, 0xc4, 8]);
    }
    Ok(())
}
pub(super) fn register_arithmetic(op: c::BinaryOp) -> bool {
    matches!(
        op,
        c::BinaryOp::Add | c::BinaryOp::Sub | c::BinaryOp::Mul | c::BinaryOp::Xor
    )
}

pub(super) fn binary_with_accumulator(
    op: c::BinaryOp,
    other: Slot,
    accumulator_is_lhs: bool,
    code: &mut Vec<u8>,
) {
    let wide = matches!(other.kind, Scalar::I64 | Scalar::U64);
    if accumulator_is_lhs || op != c::BinaryOp::Sub {
        // ADD/MUL/XOR commute. Keep either producer in (r)ax and let the
        // instruction read the other operand directly from its frame slot.
        integer_binary_memory(op, other, code);
    } else {
        // Subtraction must retain other - accumulator, not reverse its operands.
        code.extend_from_slice(&[0x48, 0x89, 0xc1]);
        load(other, code);
        integer_binary(op, wide, code);
    }
}

fn integer_binary_memory(op: c::BinaryOp, rhs: Slot, code: &mut Vec<u8>) {
    use c::BinaryOp::*;
    if matches!(rhs.kind, Scalar::I64 | Scalar::U64) {
        code.push(0x48);
    }
    let opcode: &[u8] = match op {
        Add => &[0x03, 0x85],
        Sub => &[0x2b, 0x85],
        Mul => &[0x0f, 0xaf, 0x85],
        Xor => &[0x33, 0x85],
        _ => unreachable!("frame operand arithmetic"),
    };
    memory(opcode, rhs.offset, code);
}

fn integer_binary(op: c::BinaryOp, wide: bool, code: &mut Vec<u8>) {
    use c::BinaryOp::*;
    if wide {
        code.push(0x48);
    }
    code.extend_from_slice(match op {
        Add => &[0x01, 0xc8],
        Sub => &[0x29, 0xc8],
        Mul => &[0x0f, 0xaf, 0xc1],
        Xor => &[0x31, 0xc8],
        Shl => &[0xd3, 0xe0],
        Shr => &[0xd3, 0xe8],
        _ => unreachable!(),
    });
}

pub(super) fn binary(op: c::BinaryOp, lhs: Slot, rhs: Slot, code: &mut Vec<u8>) {
    use c::BinaryOp::*;
    if matches!(lhs.kind, Scalar::F32) {
        float_load(lhs, false, code);
        float_load(rhs, true, code);
        let opcode = match op {
            Add => 0x58,
            Sub => 0x5c,
            Mul => 0x59,
            Div => 0x5e,
            _ => unreachable!("verified f32 binary"),
        };
        code.extend_from_slice(&[0xf3, 0x0f, opcode, 0xc1]);
        float_bits(code);
        return;
    }
    if matches!(
        lhs.kind,
        Scalar::I32 | Scalar::U32 | Scalar::I64 | Scalar::U64
    ) && register_arithmetic(op)
    {
        load(lhs, code);
        integer_binary_memory(op, rhs, code);
        return;
    }
    load(rhs, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc1]);
    load(lhs, code);
    let wide = matches!(lhs.kind, Scalar::I64 | Scalar::U64);
    if matches!(op, Div | Rem) {
        if matches!(lhs.kind, Scalar::U32 | Scalar::U64) {
            // Explicit fatal exit 101 rather than hardware division fault.
            code.extend_from_slice(&[
                0x48, 0x85, 0xc9, 0x75, 12, 0xbf, 101, 0, 0, 0, 0xb8, 60, 0, 0, 0, 0x0f, 0x05,
            ]);
            code.extend_from_slice(&[0x31, 0xd2]);
            if wide {
                code.push(0x48);
            }
            code.extend_from_slice(&[0xf7, 0xf1]);
        } else if matches!(lhs.kind, Scalar::U8) {
            code.extend_from_slice(&[0x31, 0xd2, 0xf7, 0xf1]);
        } else if wide {
            code.extend_from_slice(&[0x48, 0x99, 0x48, 0xf7, 0xf9]);
        } else {
            code.extend_from_slice(&[0x99, 0xf7, 0xf9]);
        }
        if op == Rem {
            if wide {
                code.push(0x48);
            }
            code.extend_from_slice(&[0x89, 0xd0]);
        }
    } else {
        // REX.W preserves all i64 bits and makes CL shifts mask the count to 63.
        // SHR stays logical; i32 keeps its existing hardware count behavior.
        integer_binary(op, wide, code);
    }
    if matches!(lhs.kind, Scalar::U8) {
        code.extend_from_slice(&[0x0f, 0xb6, 0xc0]);
    }
}
pub(super) fn compare(op: c::Comparison, lhs: Slot, rhs: Slot, code: &mut Vec<u8>) {
    use c::Comparison::*;
    let unsigned = matches!(
        lhs.kind,
        Scalar::F32 | Scalar::U8 | Scalar::U32 | Scalar::U64
    );
    if matches!(lhs.kind, Scalar::F32) {
        float_load(lhs, false, code);
        float_load(rhs, true, code);
        code.extend_from_slice(&[0x0f, 0x2e, 0xc1]);
    } else {
        load(rhs, code);
        code.extend_from_slice(&[0x48, 0x89, 0xc1]);
        load(lhs, code);
        if matches!(lhs.kind, Scalar::I64 | Scalar::U64) {
            code.push(0x48);
        }
        code.extend_from_slice(&[0x39, 0xc8]);
    }
    // Preserve the existing CPU unordered NaN profile, including Eq/Lt/Le.
    let condition = match (op, unsigned) {
        (Eq, _) => 0x94,
        (Lt, true) => 0x92,
        (Le, true) => 0x96,
        (Gt, true) => 0x97,
        (Ge, true) => 0x93,
        (Lt, false) => 0x9c,
        (Le, false) => 0x9e,
        (Gt, false) => 0x9f,
        (Ge, false) => 0x9d,
    };
    code.extend_from_slice(&[0x0f, condition, 0xc0]);
}
pub(super) fn convert(from: Slot, to: Slot, code: &mut Vec<u8>) {
    if matches!(from.kind, Scalar::F32) {
        float_load(from, false, code);
        code.push(0xf3);
        if matches!(to.kind, Scalar::I64) {
            code.push(0x48);
        }
        code.extend_from_slice(&[0x0f, 0x2c, 0xc0]);
    } else {
        load(from, code);
        if matches!(to.kind, Scalar::F32) {
            code.push(0xf3);
            if matches!(from.kind, Scalar::I64) {
                code.push(0x48);
            }
            code.extend_from_slice(&[0x0f, 0x2a, 0xc0]);
            float_bits(code);
        } else if matches!(from.kind, Scalar::I32) && matches!(to.kind, Scalar::I64 | Scalar::U64) {
            code.extend_from_slice(&[0x48, 0x98]);
        }
    }
    store(to, code);
}
pub(super) fn memory_store(reference: Slot, value: &Place, code: &mut Vec<u8>) {
    for (index, leaf) in value.leaves().iter().enumerate() {
        load(*leaf, code);
        memory(&[0x4c, 0x8b, 0x9d], reference.offset, code);
        memory(&[0x49, 0x89, 0x83], (index * 8) as i32, code);
    }
}
// All heap access is internal to typed contracts. No source reference is exposed.
pub(super) fn require(code: &mut Vec<u8>, condition: u8) {
    code.extend_from_slice(&[condition, 2, 0x0f, 0x0b]);
}
pub(super) fn mmap(code: &mut Vec<u8>) {
    mmap_with_failure(code, c::HeapSyscallFailure::Trap);
}
pub(super) fn heap_syscall_check(code: &mut Vec<u8>, failure: c::HeapSyscallFailure) {
    match failure {
        c::HeapSyscallFailure::Trap => require(code, 0x79),
        c::HeapSyscallFailure::Exit(exit) => {
            code.extend_from_slice(&[0x79, 12, 0xbf]);
            code.extend_from_slice(&exit.to_le_bytes());
            code.extend_from_slice(&[0xb8, 60, 0, 0, 0, 0x0f, 0x05]);
        }
    }
}
pub(super) fn mmap_with_failure(code: &mut Vec<u8>, failure: c::HeapSyscallFailure) {
    // rsi is the byte length; anonymous mappings initialize array slots to zero.
    code.extend_from_slice(&[
        0x31, 0xff, 0xba, 3, 0, 0, 0, 0x41, 0xba, 0x22, 0, 0, 0, 0x49, 0xc7, 0xc0, 0xff, 0xff,
        0xff, 0xff, 0x45, 0x31, 0xc9, 0xb8, 9, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0,
    ]);
    heap_syscall_check(code, failure); // jns: reject syscall errors
}
