use super::*;

pub(super) fn array_slots(p: &Place) -> (Slot, Slot) {
    let Place::Aggregate(fields) = p else {
        unreachable!("array descriptor")
    };
    (fields[0].scalar(), fields[1].scalar())
}
pub(super) fn array_element(m: &c::Module, ty: c::TypeId) -> Result<(u8, bool)> {
    let c::Type::Resource { arguments, .. } = &m.types[ty.0] else {
        return Err(unsupported("array contract type"));
    };
    Ok(match m.types[arguments[0].0] {
        c::Type::I32 | c::Type::F32 => (4, false),
        c::Type::I64 | c::Type::U64 => (8, false),
        c::Type::U32 => (4, false),
        c::Type::U8 => (1, false),
        c::Type::LeakBox { .. }
        | c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            ..
        } => (8, true),
        _ => return Err(unsupported("array element type")),
    })
}
pub(super) fn array_rc_element(m: &c::Module, array: c::TypeId) -> Option<c::TypeId> {
    let c::Type::Resource { arguments, .. } = &m.types[array.0] else {
        return None;
    };
    let element = arguments[0];
    matches!(
        m.types[element.0],
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            ..
        }
    )
    .then_some(element)
}
// rax holds a non-null Rc handle. Null array slots never reach this function.
pub(super) fn array_retain(code: &mut Vec<u8>) {
    code.extend_from_slice(&[0x48, 0x89, 0xc3, 0x48, 0x8b, 0x03, 0x48, 0x85, 0xc0]);
    require(code, 0x7f);
    code.extend_from_slice(&[0x48, 0x3d, 0xff, 0xff, 0xff, 0x7f]);
    require(code, 0x7c);
    code.extend_from_slice(&[0x48, 0xff, 0x03]); // increment the handle's count
}
pub(super) fn array_drop_slot(
    address: Slot,
    handle: Slot,
    drop: c::FunctionId,
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    load(address, code);
    code.extend_from_slice(&[0x48, 0x8b, 0x00, 0x48, 0x85, 0xc0, 0x0f, 0x84]);
    let empty = emit_jump_placeholder(code);
    store(handle, code);
    call(drop, &[handle], &[], code, calls)?;
    patch_jumps_to_current(&[empty], code);
    Ok(())
}
// Walk slots iteratively. Frame slots survive type-specialized callback calls.
pub(super) fn array_rc_scan(
    array: &Place,
    start: Option<Slot>,
    temp: &Place,
    drop: Option<c::FunctionId>,
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    let Place::Aggregate(t) = temp else {
        unreachable!()
    };
    let index = t[0].scalar();
    let address = t[1].scalar();
    let handle = t[2].scalar();
    if let Some(start) = start {
        load(start, code);
    } else {
        code.extend_from_slice(&[0x31, 0xc0]);
    }
    store(index, code);
    let head = code.len();
    load(array_slots(array).1, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc1]);
    load(index, code);
    code.extend_from_slice(&[0x48, 0x39, 0xc8, 0x0f, 0x83]);
    let done = emit_jump_placeholder(code);
    array_address(array, index, 8, code);
    code.extend_from_slice(&[0x48, 0x89, 0xd8]);
    store(address, code);
    if let Some(drop) = drop {
        array_drop_slot(address, handle, drop, code, calls)?;
    } else {
        code.extend_from_slice(&[0x48, 0x8b, 0x03, 0x48, 0x85, 0xc0, 0x0f, 0x84]);
        let empty = emit_jump_placeholder(code);
        array_retain(code);
        patch_jumps_to_current(&[empty], code);
    }
    load(index, code);
    code.extend_from_slice(&[0x48, 0xff, 0xc0]);
    store(index, code);
    code.push(0xe9);
    let back = emit_jump_placeholder(code);
    patch_jumps_to(&[back], head, code);
    patch_jumps_to_current(&[done], code);
    Ok(())
}
fn array_byte_len(length: Slot, size: u8, code: &mut Vec<u8>) {
    load(length, code);
    code.extend_from_slice(&[0x48, 0x6b, 0xc0, size]);
    // Source lengths are nonnegative i32, so multiplication fits i64.
    code.extend_from_slice(&[0x48, 0x85, 0xc0, 0x75, 5, 0xb8, 1, 0, 0, 0]);
}
pub(super) fn array_new(
    m: &c::Module,
    ty: c::TypeId,
    length: Slot,
    dest: &Place,
    size: u8,
    code: &mut Vec<u8>,
) -> Result<()> {
    let (ptr, len) = array_slots(dest);
    load(length, code);
    code.extend_from_slice(&[0x85, 0xc0]);
    require(code, 0x79);
    if let c::Type::Resource {
        kind: c::ResourceKind::Array { length },
        ..
    } = m.types[ty.0]
    {
        let n = i32::try_from(length).map_err(|_| unsupported("fixed array length exceeds i32"))?;
        code.push(0x3d);
        code.extend_from_slice(&n.to_le_bytes());
        require(code, 0x74);
    }
    store(len, code);
    array_byte_len(len, size, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc6]);
    mmap(code);
    store(ptr, code);
    Ok(())
}
pub(super) fn array_free(array: &Place, size: u8, code: &mut Vec<u8>) {
    let (ptr, len) = array_slots(array);
    array_byte_len(len, size, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc6]);
    load(ptr, code);
    code.extend_from_slice(&[
        0x48, 0x89, 0xc7, 0xb8, 11, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0,
    ]);
    require(code, 0x79);
}
pub(super) fn array_address(array: &Place, index: Slot, size: u8, code: &mut Vec<u8>) {
    let (ptr, len) = array_slots(array);
    load(len, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc1]);
    load(index, code);
    if matches!(index.kind, Scalar::I32) {
        code.extend_from_slice(&[0x48, 0x98]);
    }
    code.extend_from_slice(&[0x48, 0x85, 0xc0]);
    require(code, 0x79);
    code.extend_from_slice(&[0x48, 0x39, 0xc8]);
    require(code, 0x72); // unsigned index < length, including full i64 index
    code.extend_from_slice(&[0x48, 0x6b, 0xc0, size, 0x48, 0x89, 0xc3]);
    load(ptr, code);
    code.extend_from_slice(&[0x48, 0x01, 0xc3]); // rbx = element address
}
pub(super) fn array_copy(source: &Place, dest: &Place, size: u8, code: &mut Vec<u8>) {
    let (source_ptr, source_len) = array_slots(source);
    let (dest_ptr, dest_len) = array_slots(dest);
    load(source_len, code);
    code.extend_from_slice(&[0x89, 0xc1]);
    load(dest_len, code);
    code.extend_from_slice(&[0x39, 0xc1, 0x0f, 0x47, 0xc8, 0x48, 0x6b, 0xc9, size]);
    load(source_ptr, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc6]);
    load(dest_ptr, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc7, 0xfc, 0xf3, 0xa4]); // cld; rep movsb
}
pub(super) fn array_prefix(array: &Place, length: Slot, leak: bool, code: &mut Vec<u8>) {
    let (ptr, len) = array_slots(array);
    load(length, code);
    code.extend_from_slice(&[0x85, 0xc0]);
    require(code, 0x79);
    code.extend_from_slice(&[0x89, 0xc2]);
    load(len, code);
    code.extend_from_slice(&[0x39, 0xc2]);
    require(code, 0x76);
    if !leak {
        return;
    }
    load(ptr, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc3, 0x31, 0xc9]);
    let head = code.len();
    code.extend_from_slice(&[0x39, 0xd1, 0x0f, 0x83]);
    let done = emit_jump_placeholder(code);
    code.extend_from_slice(&[0x48, 0x83, 0x3c, 0xcb, 0]);
    require(code, 0x75);
    code.extend_from_slice(&[0xff, 0xc1, 0xe9]);
    let back = emit_jump_placeholder(code);
    patch_jumps_to(&[back], head, code);
    patch_jumps_to_current(&[done], code);
}
// Validate start <= length and count <= length - start before computing any
// address. Subtraction avoids overflow for full-width i64 range arguments.
// The one-past-end address is valid only for an empty range.
pub(super) fn array_range_address(
    array: &Place,
    start: Slot,
    count: Slot,
    size: u8,
    code: &mut Vec<u8>,
) {
    let (ptr, len) = array_slots(array);
    load(len, code);
    code.extend_from_slice(&[0x48, 0x89, 0xc1]);
    load(start, code);
    if matches!(start.kind, Scalar::I32) {
        code.extend_from_slice(&[0x48, 0x98]);
    }
    // Unsigned comparison also rejects negative starts.
    code.extend_from_slice(&[0x48, 0x39, 0xc8]);
    require(code, 0x76);
    code.extend_from_slice(&[0x48, 0x29, 0xc1, 0x48, 0x89, 0xc3]);
    load(count, code);
    if matches!(count.kind, Scalar::I32) {
        code.extend_from_slice(&[0x48, 0x98]);
    }
    code.extend_from_slice(&[0x48, 0x39, 0xc8]);
    require(code, 0x76);
    code.extend_from_slice(&[0x48, 0x6b, 0xdb, size]);
    load(ptr, code);
    code.extend_from_slice(&[0x48, 0x01, 0xc3]);
}
