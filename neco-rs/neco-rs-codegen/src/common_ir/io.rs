use super::*;

fn runtime_require(code: &mut Vec<u8>, success: u8) {
    // Bad argv indices retain the source runtime-error exit 101, not UD2.
    code.extend_from_slice(&[0x0f, success + 0x10]);
    let pass = emit_jump_placeholder(code);
    code.extend_from_slice(&[0xbf, 101, 0, 0, 0, 0xb8, 60, 0, 0, 0, 0x0f, 0x05]);
    patch_jumps_to_current(&[pass], code);
}
// rax is the raw Linux result. Failure has no descriptor field or rights.
fn io_outcome(m: &c::Module, dest: &Place, code: &mut Vec<u8>) {
    if let Place::Scalar(pointer) = dest {
        code.push(0x50);
        code.extend_from_slice(&[0xbe, 16, 0, 0, 0]);
        mmap_with_failure(code, m.heap_syscall_failure);
        store(*pointer, code);
        code.extend_from_slice(&[
            0x5a, 0x31, 0xc9, 0x85, 0xd2, 0x0f, 0x9c, 0xc1, 0x48, 0x89, 0x08, 0x48, 0x89, 0x50, 8,
        ]);
    } else {
        let Place::Aggregate(fields) = dest else {
            unreachable!()
        };
        let Place::Aggregate(error) = &fields[2] else {
            unreachable!()
        };
        store(error[0].scalar(), code);
        code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x9c, 0xc0, 0x0f, 0xb6, 0xc0]);
        store(fields[0].scalar(), code);
    }
}
pub(super) fn io_instruction(
    m: &c::Module,
    op: c::IoIntrinsic,
    buffer: Option<c::TypeId>,
    args: &[c::ValueId],
    dest: &Place,
    l: &FunctionLayout,
    output: CodeOutput<'_>,
) -> Result<()> {
    let CodeOutput {
        code, relocations, ..
    } = output;
    use c::IoIntrinsic::*;
    let arg = |n: usize| &l.values[&args[n]];
    match op {
        ArgCount => {
            code.extend_from_slice(&[0x48, 0xa1]);
            emit_address(code, relocations, AddressTarget::Argc);
            store(dest.scalar(), code);
        }
        ArgCopy => {
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0]);
            runtime_require(code, 0x79);
            code.extend_from_slice(&[0x49, 0x89, 0xc3, 0x48, 0xa1]);
            emit_address(code, relocations, AddressTarget::Argc);
            code.extend_from_slice(&[0x49, 0x39, 0xc3]);
            runtime_require(code, 0x72);
            code.extend_from_slice(&[0x48, 0xa1]);
            emit_address(code, relocations, AddressTarget::Argv);
            code.extend_from_slice(&[0x4a, 0x8b, 0x04, 0xd8, 0x48, 0x85, 0xc0]);
            runtime_require(code, 0x75);
            code.extend_from_slice(&[0x50, 0x48, 0x89, 0xc2, 0x31, 0xc0]);
            let head = code.len();
            code.extend_from_slice(&[0x80, 0x3c, 0x02, 0, 0x0f, 0x84]);
            let done = emit_jump_placeholder(code);
            code.extend_from_slice(&[0xff, 0xc0]);
            require(code, 0x79);
            code.push(0xe9);
            let back = emit_jump_placeholder(code);
            patch_jumps_to(&[back], head, code);
            patch_jumps_to_current(&[done], code);
            let Place::Aggregate(fields) = dest else {
                unreachable!("argv owner return")
            };
            let length = fields[1].scalar();
            store(length, code);
            array_new(m, buffer.unwrap(), length, &fields[0], 1, code)?;
            code.push(0x5e);
            load(array_slots(&fields[0]).0, code);
            code.extend_from_slice(&[0x48, 0x89, 0xc7]);
            load(length, code);
            code.extend_from_slice(&[0x89, 0xc1, 0xfc, 0xf3, 0xa4]);
        }
        StandardCode => copy(arg(0), dest, code),
        DescriptorCode => {
            let Place::Aggregate(fields) = dest else {
                unreachable!()
            };
            copy(arg(0), &fields[0], code);
            copy(arg(0), &fields[1], code);
        }
        SocketTcp4 => {
            // socket(AF_INET, SOCK_STREAM, 0); no implicit retry or flags.
            code.extend_from_slice(&[
                0xbf, 2, 0, 0, 0, 0xbe, 1, 0, 0, 0, 0x31, 0xd2, 0xb8, 41, 0, 0, 0, 0x0f, 0x05,
            ]);
            io_outcome(m, dest, code);
        }
        BindTcp4 | ConnectTcp4 => {
            // Validate all source integers before constructing sockaddr_in.
            for n in 1..=5 {
                load(arg(n).scalar(), code);
                code.push(0x3d);
                code.extend_from_slice(&(if n == 5 { 65535u32 } else { 255u32 }).to_le_bytes());
                require(code, 0x76); // unsigned <= also rejects negative i32
            }
            // Private 16-byte sockaddr, including initialized sin_zero padding.
            code.extend_from_slice(&[
                0x48, 0x83, 0xec, 16, 0x31, 0xc0, 0x48, 0x89, 0x04, 0x24, 0x48, 0x89, 0x44, 0x24,
                8, 0x66, 0xc7, 0x04, 0x24, 2, 0,
            ]);
            load(arg(5).scalar(), code);
            code.extend_from_slice(&[0x66, 0xc1, 0xc0, 8, 0x66, 0x89, 0x44, 0x24, 2]);
            for n in 1..=4 {
                load(arg(n).scalar(), code);
                code.extend_from_slice(&[0x88, 0x44, 0x24, (n + 3) as u8]);
            }
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[
                0x89,
                0xc7,
                0x48,
                0x89,
                0xe6,
                0xba,
                16,
                0,
                0,
                0,
                0xb8,
                if op == ConnectTcp4 { 42 } else { 49 },
                0,
                0,
                0,
                0x0f,
                0x05,
                0x48,
                0x83,
                0xc4,
                16,
            ]);
            let Place::Aggregate(fields) = dest else {
                unreachable!()
            };
            store(fields[1].scalar(), code);
            copy(arg(0), &fields[0], code);
        }
        Listen => {
            load(arg(1).scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0]);
            require(code, 0x7f); // signed > 0
            code.extend_from_slice(&[0x89, 0xc6]);
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc7, 0xb8, 50, 0, 0, 0, 0x0f, 0x05]);
            let Place::Aggregate(fields) = dest else {
                unreachable!()
            };
            store(fields[1].scalar(), code);
            copy(arg(0), &fields[0], code);
        }
        Accept => {
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[
                0x89, 0xc7, 0x31, 0xf6, 0x31, 0xd2, 0xb8, 43, 0, 0, 0, 0x0f, 0x05,
            ]);
            let Place::Aggregate(fields) = dest else {
                unreachable!()
            };
            io_outcome(m, &fields[1], code);
            copy(arg(0), &fields[0], code);
        }
        Close => {
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc7, 0xb8, 3, 0, 0, 0, 0x0f, 0x05]);
            io_outcome(m, dest, code);
        }
        Read | Write | Send | StandardRead | StandardWrite => {
            let (pointer, capacity) = array_slots(arg(1));
            load(arg(2).scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0]);
            require(code, 0x79);
            memory(&[0x8b, 0x8d], capacity.offset, code);
            code.extend_from_slice(&[0x39, 0xc8]);
            require(code, 0x76);
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc7]);
            load(pointer, code);
            code.extend_from_slice(&[0x48, 0x89, 0xc6]);
            load(arg(2).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc2, 0xb8]);
            code.extend_from_slice(
                &(match op {
                    Read | StandardRead => 0u32,
                    Send => 44u32,
                    _ => 1u32,
                })
                .to_le_bytes(),
            );
            if op == Send {
                // sendto(fd, bytes, length, MSG_NOSIGNAL, NULL, 0).
                code.extend_from_slice(&[
                    0x41, 0xba, 0, 0x40, 0, 0, 0x45, 0x31, 0xc0, 0x45, 0x31, 0xc9,
                ]);
            }
            code.extend_from_slice(&[0x0f, 0x05]);
            if matches!(op, StandardRead | StandardWrite) {
                if let Place::Aggregate(fields) = dest {
                    store(fields[1].scalar(), code);
                    copy(arg(1), &fields[0], code);
                } else {
                    store(dest.scalar(), code);
                }
            } else {
                let Place::Aggregate(fields) = dest else {
                    unreachable!()
                };
                store(fields.last().unwrap().scalar(), code);
                copy(arg(0), &fields[0], code);
                if fields.len() == 3 {
                    copy(arg(1), &fields[1], code);
                }
            }
        }
        Open => {
            // The typed shim alone knows the nominal shell/array physical ABI.
            // PathBuf has one variant and (ArrayVL u8, logical i32 length).
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x48, 0x85, 0xc0]);
            require(code, 0x75);
            code.extend_from_slice(&[0x83, 0x38, 0]);
            require(code, 0x74);
            code.extend_from_slice(&[0x49, 0x89, 0xc0, 0x41, 0x8b, 0x48, 24, 0x85, 0xc9]);
            require(code, 0x79);
            code.extend_from_slice(&[0x41, 0x3b, 0x48, 16]);
            require(code, 0x72);
            code.extend_from_slice(&[0x49, 0x8b, 0x78, 8, 0xc6, 0x04, 0x0f, 0]);
            load(arg(1).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc6]);
            load(arg(2).scalar(), code);
            code.extend_from_slice(&[0x89, 0xc2, 0xb8, 2, 0, 0, 0, 0x0f, 0x05]);
            let Place::Aggregate(fields) = dest else {
                unreachable!("owned open return")
            };
            io_outcome(m, &fields[1], code);
            copy(arg(0), &fields[0], code);
        }
        Exit | Panic => {
            return Err(unsupported(
                "exit/panic requires a non-returning terminator",
            ));
        }
    }
    Ok(())
}
