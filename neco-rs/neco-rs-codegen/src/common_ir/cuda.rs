use super::*;

fn external_call(
    symbol: &'static str,
    code: &mut Vec<u8>,
    calls: &mut Vec<super::super::ExternalCall>,
) {
    code.extend_from_slice(&[0x48, 0x83, 0xec, 8]);
    let offset = code.len();
    code.extend_from_slice(&[0xe8, 0, 0, 0, 0]);
    calls.push(super::super::ExternalCall { offset, symbol });
    code.extend_from_slice(&[0x48, 0x83, 0xc4, 8]);
}
pub(super) fn cuda_instruction(
    m: &c::Module,
    op: c::CudaIntrinsic,
    concrete: Option<c::TypeId>,
    args: &[c::ValueId],
    dest: &Place,
    l: &FunctionLayout,
    output: CodeOutput<'_>,
) -> Result<()> {
    let CodeOutput {
        code,
        external_calls: calls,
        ..
    } = output;
    use c::CudaIntrinsic::*;
    let arg = |n: usize| &l.values[&args[n]];
    let reg = |slot: Slot, mov: &[u8], code: &mut Vec<u8>| {
        load(slot, code);
        code.extend_from_slice(mov);
    };
    let out = |slot: Slot, code: &mut Vec<u8>| {
        code.extend_from_slice(&[0x31, 0xc0]);
        store(slot, code);
        memory(&[0x48, 0x8d, 0xbd], slot.offset, code);
    };
    let pair = || {
        let Place::Aggregate(fields) = dest else {
            unreachable!("CUDA concrete result tuple")
        };
        fields
    };
    let checked_sync = |code: &mut Vec<u8>, calls: &mut Vec<super::super::ExternalCall>| {
        external_call("cuCtxSynchronize", code, calls);
        code.extend_from_slice(&[0x85, 0xc0]);
        require(code, 0x74);
    };
    let element_size = |device: c::TypeId| -> Result<u8> { array_element(m, device).map(|p| p.0) };
    match op {
        Require => {
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0]);
            require(code, 0x74);
        }
        Init => {
            reg(arg(0).scalar(), &[0x89, 0xc7], code);
            external_call("cuInit", code, calls);
            store(dest.scalar(), code);
        }
        DeviceGet | DeviceGetAttribute | ContextGetDevice | ContextCreate | ModuleLoad
        | FunctionGet => {
            let fields = pair();
            out(fields[1].scalar(), code);
            let symbol = match op {
                DeviceGet => {
                    reg(arg(0).scalar(), &[0x89, 0xc6], code);
                    "cuDeviceGet"
                }
                DeviceGetAttribute => {
                    reg(arg(1).scalar(), &[0x89, 0xc6], code);
                    reg(arg(0).scalar(), &[0x89, 0xc2], code);
                    "cuDeviceGetAttribute"
                }
                ContextGetDevice => "cuCtxGetDevice",
                ContextCreate => {
                    reg(arg(0).scalar(), &[0x89, 0xc6], code);
                    reg(arg(1).scalar(), &[0x89, 0xc2], code);
                    "cuCtxCreate_v2"
                }
                ModuleLoad => {
                    reg(array_slots(arg(0)).0, &[0x48, 0x89, 0xc6], code);
                    "cuModuleLoadData"
                }
                FunctionGet => {
                    reg(arg(0).scalar(), &[0x48, 0x89, 0xc6], code);
                    reg(array_slots(arg(1)).0, &[0x48, 0x89, 0xc2], code);
                    "cuModuleGetFunction"
                }
                _ => unreachable!(),
            };
            external_call(symbol, code, calls);
            store(fields[0].scalar(), code);
            // Driver output cells are unspecified on failure. Publish the
            // source contract's invalid value even if the Driver wrote a cell.
            code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x84]);
            let success = emit_jump_placeholder(code);
            code.push(0xb8);
            code.extend_from_slice(
                &(if matches!(op, DeviceGet | DeviceGetAttribute | ContextGetDevice) {
                    -1i32
                } else {
                    0i32
                })
                .to_le_bytes(),
            );
            store(fields[1].scalar(), code);
            patch_jumps_to_current(&[success], code);
        }
        Synchronize => {
            external_call("cuCtxSynchronize", code, calls);
            store(dest.scalar(), code);
        }
        ContextDestroy | ModuleUnload => {
            reg(arg(0).scalar(), &[0x48, 0x89, 0xc7], code);
            external_call(
                if op == ContextDestroy {
                    "cuCtxDestroy_v2"
                } else {
                    "cuModuleUnload"
                },
                code,
                calls,
            );
            store(dest.scalar(), code);
        }
        Allocate => {
            let fields = pair();
            let (pointer, capacity) = array_slots(&fields[1]);
            load(arg(0).scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0]);
            require(code, 0x79);
            store(capacity, code);
            out(pointer, code);
            load(capacity, code);
            code.extend_from_slice(&[0x48, 0x6b, 0xf0, element_size(concrete.unwrap())?]);
            external_call("cuMemAlloc_v2", code, calls);
            store(fields[0].scalar(), code);
            code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x84]);
            let success = emit_jump_placeholder(code);
            code.extend_from_slice(&[0x31, 0xc0]);
            store(pointer, code);
            store(capacity, code);
            patch_jumps_to_current(&[success], code);
        }
        Free => {
            reg(array_slots(arg(0)).0, &[0x48, 0x89, 0xc7], code);
            code.extend_from_slice(&[0x48, 0x85, 0xff, 0x0f, 0x84]);
            let empty = emit_jump_placeholder(code);
            external_call("cuMemFree_v2", code, calls);
            code.extend_from_slice(&[0x85, 0xc0]);
            require(code, 0x74);
            patch_jumps_to_current(&[empty], code);
        }
        ToDevice | FromDevice => {
            for buffer in [arg(0), arg(1)] {
                load(arg(2).scalar(), code);
                code.extend_from_slice(&[0x85, 0xc0]);
                require(code, 0x79);
                memory(&[0x8b, 0x8d], array_slots(buffer).1.offset, code);
                code.extend_from_slice(&[0x39, 0xc8]);
                require(code, 0x76);
            }
            let device = if op == ToDevice { arg(1) } else { arg(0) };
            load(array_slots(device).0, code);
            code.extend_from_slice(&[0x48, 0x85, 0xc0]);
            require(code, 0x75);
            reg(array_slots(arg(1)).0, &[0x48, 0x89, 0xc7], code);
            reg(array_slots(arg(0)).0, &[0x48, 0x89, 0xc6], code);
            load(arg(2).scalar(), code);
            code.extend_from_slice(&[0x48, 0x6b, 0xd0, element_size(concrete.unwrap())?]);
            external_call(
                if op == ToDevice {
                    "cuMemcpyHtoD_v2"
                } else {
                    "cuMemcpyDtoH_v2"
                },
                code,
                calls,
            );
            let fields = pair();
            store(fields[2].scalar(), code);
            checked_sync(code, calls);
            copy(arg(0), &fields[0], code);
            copy(arg(1), &fields[1], code);
        }
        Launch
        | LaunchPack
        | LaunchPackSequence2
        | LaunchPackSequence3
        | LaunchPackSequence7
        | LaunchPackSequence9
        | LaunchPackSequence10
        | LaunchPackSequence17
        | LaunchPackSequence9Wait
        | LaunchPackSequence10Wait
        | LaunchPackSequence12Wait
        | LaunchPackSequence11Wait
        | LaunchPackSequence5Wait
        | LaunchPackSequence13Wait
        | LaunchPackSequence14Wait
        | LaunchPackSequence16Wait
        | LaunchPackSequence1Wait
        | LaunchPackSequence15Wait
        | LaunchPackSequence17Wait => {
            let sequence = op.sequence_len();
            let pack = sequence.unwrap_or(1);
            let grid = pack + 1;
            let block = grid + sequence.unwrap_or(3);
            let parameters: Vec<Slot> = if op == Launch {
                vec![array_slots(arg(pack)).0]
            } else {
                let Place::Aggregate(fields) = arg(pack) else {
                    unreachable!("typed launch pack")
                };
                fields
                    .iter()
                    .map(|p| match p {
                        Place::Scalar(s) => *s,
                        Place::Aggregate(_) => array_slots(p).0,
                        _ => unreachable!(),
                    })
                    .collect()
            };
            if op == Launch {
                load(parameters[0], code);
                code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                require(code, 0x75);
            } else {
                let c::Type::Tuple(types) = &m.types[concrete.unwrap().0] else {
                    unreachable!()
                };
                for (ty, slot) in types.iter().zip(&parameters) {
                    if m.ownership(*ty) == c::Ownership::Linear {
                        load(*slot, code);
                        code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                        require(code, 0x75);
                    }
                }
            }
            let bytes = parameters
                .len()
                .checked_mul(8)
                .and_then(|n| n.checked_add(15))
                .map(|n| n / 16 * 16)
                .and_then(|n| i32::try_from(n).ok())
                .ok_or_else(|| unsupported("kernel parameter pack size"))?;
            code.extend_from_slice(&[0x48, 0x81, 0xec]);
            code.extend_from_slice(&bytes.to_le_bytes());
            for (index, slot) in parameters.iter().enumerate() {
                memory(&[0x48, 0x8d, 0x85], slot.offset, code);
                memory(&[0x48, 0x89, 0x84, 0x24], (index * 8) as i32, code);
            }
            let fields = pair();
            let mut failed = Vec::new();
            for phase in 0..pack {
                // All phases use CUDA's default stream and the same pack.
                code.extend_from_slice(&[0x49, 0x89, 0xe2, 0x6a, 0, 0x41, 0x52, 0x6a, 0, 0x6a, 0]);
                load(arg(block + 2).scalar(), code);
                code.push(0x50);
                reg(arg(phase).scalar(), &[0x48, 0x89, 0xc7], code);
                reg(arg(grid + phase).scalar(), &[0x89, 0xc6], code);
                if sequence.is_some() {
                    code.extend_from_slice(&[0xba, 1, 0, 0, 0, 0xb9, 1, 0, 0, 0]);
                } else {
                    reg(arg(grid + 1).scalar(), &[0x89, 0xc2], code);
                    reg(arg(grid + 2).scalar(), &[0x89, 0xc1], code);
                }
                reg(arg(block).scalar(), &[0x41, 0x89, 0xc0], code);
                reg(arg(block + 1).scalar(), &[0x41, 0x89, 0xc1], code);
                let offset = code.len();
                code.extend_from_slice(&[0xe8, 0, 0, 0, 0]);
                calls.push(super::super::ExternalCall {
                    offset,
                    symbol: "cuLaunchKernel",
                });
                code.extend_from_slice(&[0x48, 0x81, 0xc4]);
                code.extend_from_slice(
                    &(if sequence.is_some() { 40 } else { bytes + 40 }).to_le_bytes(),
                );
                store(fields[1].scalar(), code);
                if phase + 1 < pack {
                    // On a launch error, skip later phases but still wait for
                    // anything enqueued before returning the original status.
                    code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x85]);
                    failed.push(emit_jump_placeholder(code));
                }
            }
            if sequence.is_some() {
                patch_jumps_to_current(&failed, code);
                code.extend_from_slice(&[0x48, 0x81, 0xc4]);
                code.extend_from_slice(&bytes.to_le_bytes());
            }
            if op.has_wait_argument() {
                // Stop and drain on a failed launch, even when the requested
                // successful path leaves work queued in the default stream.
                load(fields[1].scalar(), code);
                code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x85]);
                let failed = emit_jump_placeholder(code);
                load(arg(block + 3).scalar(), code);
                code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x84]);
                let skip = emit_jump_placeholder(code);
                patch_jumps_to_current(&[failed], code);
                checked_sync(code, calls);
                patch_jumps_to_current(&[skip], code);
            } else {
                checked_sync(code, calls);
            }
            copy(arg(pack), &fields[0], code);
        }
    }
    Ok(())
}
