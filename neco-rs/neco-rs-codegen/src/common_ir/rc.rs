use super::*;

fn rc_body_bytes(m: &c::Module, payload: c::TypeId) -> Result<i32> {
    region_words(m, payload)?
        .checked_add(3)
        .and_then(|n| n.checked_mul(8))
        .and_then(|n| i32::try_from(n).ok())
        .ok_or_else(|| unsupported("Rc payload size"))
}

pub(super) fn rc_read_instruction(
    m: &c::Module,
    handle: c::TypeId,
    arg: &Place,
    dest: &Place,
    temp: &Place,
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    let Place::Aggregate(fields) = dest else {
        unreachable!();
    };
    let Place::Aggregate(temp) = temp else {
        unreachable!();
    };
    let pointer = temp[0].scalar();
    let target = temp[1].scalar();
    let handle = m.process_payload(handle);
    let c::Type::Resource { arguments, .. } = &m.types[handle.0] else {
        unreachable!();
    };
    let bytes = rc_body_bytes(m, arguments[0])?;
    let original = arg;
    let arg = match arg {
        Place::Aggregate(fields) => &fields[0],
        _ => arg,
    };
    rc_positive(arg.scalar(), code);
    load(arg.scalar(), code);
    view_offset(1, code)?;
    store(pointer, code);
    load(arg.scalar(), code);
    memory(&[0x48, 0x8b, 0x80], bytes - 16, code);
    store(target, code);
    code.extend_from_slice(&[0x48, 0x85, 0xc0, 0x0f, 0x84]);
    let copy_payload = emit_jump_placeholder(code);
    call_target(
        None,
        Some(target),
        &[pointer],
        &fields[1].leaves(),
        code,
        calls,
    )?;
    code.push(0xe9);
    let done = emit_jump_placeholder(code);
    patch_jumps_to_current(&[copy_payload], code);
    // A zero descriptor is produced only by verified Copy-only intrinsics.
    for (index, leaf) in fields[1].leaves().iter().enumerate() {
        load(pointer, code);
        memory(&[0x48, 0x8b, 0x80], (index * 8) as i32, code);
        store(*leaf, code);
    }
    patch_jumps_to_current(&[done], code);
    copy(original, &fields[0], code);
    Ok(())
}
pub(super) fn rc_release_instruction(
    m: &c::Module,
    handle: c::TypeId,
    arg: &Place,
    temp: &Place,
    code: &mut Vec<u8>,
    calls: &mut Vec<(usize, CodeTarget)>,
) -> Result<()> {
    let Place::Aggregate(temp) = temp else {
        unreachable!();
    };
    let pointer = temp[0].scalar();
    let target = temp[1].scalar();
    let handle = m.process_payload(handle);
    let c::Type::Resource { arguments, .. } = &m.types[handle.0] else {
        unreachable!();
    };
    let bytes = rc_body_bytes(m, arguments[0])?;
    let skipped = if let Place::Aggregate(fields) = arg {
        load(fields[1].scalar(), code);
        code.extend_from_slice(&[0xa8, 1, 0x0f, 0x84]);
        Some(emit_jump_placeholder(code))
    } else {
        None
    };
    let arg = match arg {
        Place::Aggregate(fields) => &fields[0],
        _ => arg,
    };
    rc_positive(arg.scalar(), code);
    code.extend_from_slice(&[0x48, 0xff, 0xc8, 0x48, 0x89, 0x03, 0x0f, 0x85]);
    let shared = emit_jump_placeholder(code);
    load(arg.scalar(), code);
    view_offset(1, code)?;
    store(pointer, code);
    load(arg.scalar(), code);
    memory(&[0x48, 0x8b, 0x80], bytes - 8, code);
    store(target, code);
    code.extend_from_slice(&[0x48, 0x85, 0xc0, 0x0f, 0x84]);
    let trivial = emit_jump_placeholder(code);
    call_target(None, Some(target), &[pointer], &[], code, calls)?;
    patch_jumps_to_current(&[trivial], code);
    load(arg.scalar(), code);
    code.extend_from_slice(&[0x48, 0x89, 0xc7, 0xbe]);
    code.extend_from_slice(&bytes.to_le_bytes());
    code.extend_from_slice(&[0xb8, 11, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0]);
    heap_syscall_check(code, m.heap_syscall_failure);
    patch_jumps_to_current(&[shared], code);
    if let Some(skipped) = skipped {
        patch_jumps_to_current(&[skipped], code);
    }
    Ok(())
}

pub(super) fn rc_instruction(
    m: &c::Module,
    op: c::RcIntrinsic,
    handle: c::TypeId,
    arg: &Place,
    dest: &Place,
    temp: Option<&Place>,
    output: CodeOutput<'_>,
) -> Result<()> {
    let CodeOutput { code, calls, .. } = output;
    let c::Type::Resource { arguments, .. } = &m.types[handle.0] else {
        unreachable!("verified Rc contract")
    };
    let bytes = rc_body_bytes(m, arguments[0])?;
    use c::RcIntrinsic::*;
    if op == Read {
        return rc_read_instruction(
            m,
            handle,
            arg,
            dest,
            temp.expect("Rc read scratch"),
            code,
            calls,
        );
    }
    if op == Release {
        return rc_release_instruction(
            m,
            handle,
            arg,
            temp.expect("Rc release scratch"),
            code,
            calls,
        );
    }
    if op == New {
        code.push(0xbe);
        code.extend_from_slice(&bytes.to_le_bytes());
        mmap_with_failure(code, m.heap_syscall_failure);
        store(dest.scalar(), code);
        code.extend_from_slice(&[0x48, 0xc7, 0x00, 1, 0, 0, 0]);
        for (index, leaf) in arg.leaves().iter().enumerate() {
            load(*leaf, code);
            memory(&[0x4c, 0x8b, 0x9d], dest.scalar().offset, code);
            memory(&[0x49, 0x89, 0x83], ((index + 1) * 8) as i32, code);
        }
        // Copy-only intrinsic Rc bodies need no payload callback.
        load(dest.scalar(), code);
        memory(&[0x48, 0xc7, 0x80], bytes - 16, code);
        code.extend_from_slice(&0i32.to_le_bytes());
        memory(&[0x48, 0xc7, 0x80], bytes - 8, code);
        code.extend_from_slice(&0i32.to_le_bytes());
        return Ok(());
    }
    load(arg.scalar(), code);
    code.extend_from_slice(&[0x48, 0x85, 0xc0]);
    require(code, 0x75);
    code.extend_from_slice(&[0x48, 0x89, 0xc3, 0x48, 0x8b, 0x03, 0x48, 0x85, 0xc0]);
    require(code, 0x7f); // count must be positive
    if op == Share {
        let Place::Aggregate(fields) = dest else {
            unreachable!("Rc owner-return tuple");
        };
        code.extend_from_slice(&[0x48, 0x3d, 0xff, 0xff, 0xff, 0x7f]);
        require(code, 0x7c);
        code.extend_from_slice(&[0x48, 0x83, 0xc0, 1, 0x48, 0x89, 0x03]);
        copy(arg, &fields[0], code);
        copy(arg, &fields[1], code);
    }
    Ok(())
}
