use super::*;

pub(super) fn intrinsic_instruction(
    m: &c::Module,
    intrinsic: &c::Intrinsic,
    args: &[c::ValueId],
    dest: &Place,
    l: &FunctionLayout,
    temp: Option<&Place>,
    output: CodeOutput<'_>,
) -> Result<()> {
    let CodeOutput {
        code,
        external_calls,
        calls,
        relocations,
        ..
    } = output;
    if let Some((op, concrete, _)) = c::decode_cuda_intrinsic(intrinsic) {
        return cuda_instruction(
            m,
            op,
            concrete,
            args,
            dest,
            l,
            CodeOutput {
                code,
                external_calls,
                calls,
                relocations,
            },
        );
    }
    if let Some((op, buffer)) = c::decode_io_intrinsic(intrinsic) {
        return io_instruction(
            m,
            op,
            buffer,
            args,
            dest,
            l,
            CodeOutput {
                code,
                relocations,
                calls,
                external_calls,
            },
        );
    }
    if let Some((op, handle)) = c::decode_owned_rc_intrinsic(intrinsic) {
        return rc_instruction(
            m,
            op,
            handle,
            &l.values[&args[0]],
            dest,
            temp,
            CodeOutput {
                code,
                calls,
                external_calls,
                relocations,
            },
        );
    }
    if c::is_arena_identity(intrinsic) {
        // Dedicated zero-initialized word after argc/argv. Never wrap or reuse.
        // Single-threaded CPU subset: no cross-process identity is promised.
        code.extend_from_slice(&[0x48, 0xbb]); // movabs rbx, counter
        super::super::emit_address(code, relocations, super::super::AddressTarget::ArenaCounter);
        code.extend_from_slice(&[0x48, 0x8b, 0x03, 0x48, 0x83, 0xf8, 0xff]);
        require(code, 0x75); // counter != u64::MAX, otherwise UD2 before write
        code.extend_from_slice(&[0x48, 0xff, 0xc0, 0x48, 0x89, 0x03]);
        store(dest.scalar(), code);
        return Ok(());
    }
    if let Some((op, owner)) = c::decode_slots_intrinsic(intrinsic) {
        use c::SlotsIntrinsic::*;
        let arg = |n: usize| &l.values[&args[n]];
        let pair = |p: &Place| match p {
            Place::Aggregate(xs) => xs.clone(),
            _ => unreachable!("verified slots pair"),
        };
        match op {
            New => {
                array_new(m, owner, arg(0).scalar(), dest, 8, code)?;
                let c::Type::Resource { arguments, .. } = &m.types[owner.0] else {
                    unreachable!()
                };
                let bytes = u64::try_from(region_words(m, arguments[0])?.max(1))
                    .ok()
                    .and_then(|words| words.checked_mul(8))
                    .ok_or_else(|| unsupported("slots element layout overflow"))?;
                code.extend_from_slice(&[0x48, 0xb8]);
                code.extend_from_slice(&bytes.to_le_bytes());
                store(pair(dest)[2].scalar(), code);
            }
            Len => {
                let xs = pair(dest);
                copy(arg(0), &xs[0], code);
                copy(&pair(arg(0))[1], &xs[1], code);
            }
            Occupied => {
                let xs = pair(dest);
                array_address(arg(0), arg(1).scalar(), 8, code);
                code.extend_from_slice(&[0x48, 0x83, 0x3b, 0, 0x0f, 0x95, 0xc0, 0x0f, 0xb6, 0xc0]);
                store(xs[1].scalar(), code);
                copy(arg(0), &xs[0], code);
            }
            TakeFull => {
                let xs = pair(dest);
                let ptr = temp.expect("slots temporary").scalar();
                array_address(arg(0), arg(1).scalar(), 8, code);
                code.extend_from_slice(&[0x48, 0x8b, 0x03, 0x48, 0x85, 0xc0]);
                require(code, 0x75);
                store(ptr, code);
                // Move every ABI word before retiring the occupied slot.
                for (n, leaf) in xs[1].leaves().iter().enumerate() {
                    memory(&[0x4c, 0x8b, 0x9d], ptr.offset, code);
                    memory(&[0x49, 0x8b, 0x83], (n * 8) as i32, code);
                    store(*leaf, code);
                }
                array_address(arg(0), arg(1).scalar(), 8, code);
                code.extend_from_slice(&[0x48, 0xc7, 0x03, 0, 0, 0, 0]);
                load(pair(arg(0))[2].scalar(), code);
                code.extend_from_slice(&[0x48, 0x89, 0xc6]);
                load(ptr, code);
                code.extend_from_slice(&[0x48, 0x89, 0xc7]);
                code.extend_from_slice(&[0xb8, 11, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0]);
                require(code, 0x79);
                copy(arg(0), &xs[0], code);
            }
            PutEmpty => {
                array_address(arg(0), arg(1).scalar(), 8, code);
                code.extend_from_slice(&[0x48, 0x83, 0x3b, 0]);
                require(code, 0x74);
                load(pair(arg(0))[2].scalar(), code);
                code.extend_from_slice(&[0x48, 0x89, 0xc6]);
                mmap_with_failure(code, m.heap_syscall_failure);
                let ptr = temp.expect("slots temporary").scalar();
                store(ptr, code);
                memory_store(ptr, arg(2), code);
                array_address(arg(0), arg(1).scalar(), 8, code);
                load(ptr, code);
                code.extend_from_slice(&[0x48, 0x89, 0x03]);
                copy(arg(0), dest, code);
            }
            FreeEmpty => {
                let (ptr, len) = array_slots(arg(0));
                load(len, code);
                code.extend_from_slice(&[0x89, 0xc2]);
                load(ptr, code);
                code.extend_from_slice(&[0x48, 0x89, 0xc3, 0x31, 0xc9]);
                let head = code.len();
                code.extend_from_slice(&[0x39, 0xd1, 0x0f, 0x83]);
                let done = emit_jump_placeholder(code);
                code.extend_from_slice(&[0x48, 0x83, 0x3c, 0xcb, 0]);
                require(code, 0x74);
                code.extend_from_slice(&[0xff, 0xc1, 0xe9]);
                let back = emit_jump_placeholder(code);
                patch_jumps_to(&[back], head, code);
                patch_jumps_to_current(&[done], code);
                array_free(arg(0), 8, code);
            }
        }
        return Ok(());
    }
    if let Some((op, _)) = c::decode_leak_box_intrinsic(intrinsic) {
        let arg = &l.values[&args[0]];
        match op {
            c::LeakBoxIntrinsic::New => {
                let bytes = u32::try_from(arg.leaves().len().max(1) * 8)
                    .map_err(|_| unsupported("LeakBox payload size"))?;
                code.push(0xbe);
                code.extend_from_slice(&bytes.to_le_bytes());
                mmap_with_failure(code, m.heap_syscall_failure);
                store(dest.scalar(), code);
                memory_store(dest.scalar(), arg, code);
            }
            c::LeakBoxIntrinsic::Read => {
                load(arg.scalar(), code);
                code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                require(code, 0x75);
                for (index, leaf) in dest.leaves().iter().enumerate() {
                    memory(&[0x4c, 0x8b, 0x9d], arg.scalar().offset, code);
                    memory(&[0x49, 0x8b, 0x83], (index * 8) as i32, code);
                    store(*leaf, code);
                }
            }
        }
        return Ok(());
    }
    let Some((op, ty, _)) = c::decode_array_intrinsic(intrinsic) else {
        return Err(unsupported(
            "external and legacy intrinsics are not connected",
        ));
    };
    use c::ArrayIntrinsic::*;
    let (size, leak) = array_element(m, ty)?;
    let rc = array_rc_element(m, ty);
    let drop = rc.and_then(|t| m.array_element_drops.get(&t).copied());
    let arg = |n: usize| &l.values[&args[n]];
    match op {
        New => array_new(m, ty, arg(0).scalar(), dest, size, code)?,
        Free | VecFree => {
            if op == VecFree && rc.is_none() {
                array_prefix(arg(0), arg(1).scalar(), leak, code);
            }
            if rc.is_some() {
                array_rc_scan(arg(0), None, temp.unwrap(), drop, code, calls)?;
            }
            array_free(arg(0), size, code);
        }
        Len | Get | ShareGet | Clone | ShareClone => {
            let Place::Aggregate(fields) = dest else {
                unreachable!("owner-return tuple")
            };
            copy(arg(0), &fields[0], code);
            match op {
                Len => {
                    load(array_slots(arg(0)).1, code);
                    store(fields[1].scalar(), code);
                }
                Get | ShareGet => {
                    array_address(arg(0), arg(1).scalar(), size, code);
                    code.extend_from_slice(match size {
                        1 => &[0x0f, 0xb6, 0x03],
                        4 => &[0x8b, 0x03],
                        8 => &[0x48, 0x8b, 0x03],
                        _ => unreachable!(),
                    });
                    if leak {
                        code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                        require(code, 0x75);
                    }
                    store(fields[1].scalar(), code);
                    if op == ShareGet {
                        array_retain(code);
                    }
                }
                Clone | ShareClone => {
                    array_new(m, ty, array_slots(arg(0)).1, &fields[1], size, code)?;
                    array_copy(arg(0), &fields[1], size, code);
                    if op == ShareClone {
                        array_rc_scan(&fields[1], None, temp.unwrap(), None, code, calls)?;
                    }
                }
                _ => unreachable!(),
            }
        }
        Set => {
            array_address(arg(0), arg(1).scalar(), size, code);
            if let Some(drop) = drop {
                let Place::Aggregate(t) = temp.unwrap() else {
                    unreachable!()
                };
                code.extend_from_slice(&[0x48, 0x89, 0xd8]);
                store(t[1].scalar(), code);
                array_drop_slot(t[1].scalar(), t[2].scalar(), drop, code, calls)?;
                load(t[1].scalar(), code);
                code.extend_from_slice(&[0x48, 0x89, 0xc3]);
            }
            load(arg(2).scalar(), code);
            if leak {
                code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                require(code, 0x75);
            }
            code.extend_from_slice(match size {
                1 => &[0x88, 0x03],
                4 => &[0x89, 0x03],
                8 => &[0x48, 0x89, 0x03],
                _ => unreachable!(),
            });
            copy(arg(0), dest, code);
        }
        Resize => {
            array_new(m, ty, arg(1).scalar(), dest, size, code)?;
            array_copy(arg(0), dest, size, code);
            if rc.is_some() {
                array_rc_scan(
                    arg(0),
                    Some(array_slots(dest).1),
                    temp.unwrap(),
                    drop,
                    code,
                    calls,
                )?;
            }
            // Kept slots move to the new mapping; only removed slots were dropped.
            array_free(arg(0), size, code);
        }
        PrefixCheck => {
            array_prefix(arg(0), arg(1).scalar(), leak, code);
            copy(arg(0), dest, code);
        }
        CopyRange => {
            // (source, source_start, destination, destination_start, count).
            // Linear verification forbids passing the same owner twice.
            array_range_address(arg(0), arg(1).scalar(), arg(4).scalar(), size, code);
            code.extend_from_slice(&[0x48, 0x89, 0xde]);
            array_range_address(arg(2), arg(3).scalar(), arg(4).scalar(), size, code);
            code.extend_from_slice(&[0x48, 0x89, 0xdf]);
            load(arg(4).scalar(), code);
            code.extend_from_slice(&[0x48, 0x6b, 0xc8, size, 0xfc, 0xf3, 0xa4]);
            let Place::Aggregate(fields) = dest else {
                unreachable!("owner-return tuple")
            };
            copy(arg(0), &fields[0], code);
            copy(arg(2), &fields[1], code);
        }
    }
    Ok(())
}
