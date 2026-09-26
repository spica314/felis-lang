use super::*;
use crate::ir::*;

fn i32v(v: &Value) -> Result<I32Expr> {
    if let Value::I32(e) = v {
        Ok(e.clone())
    } else {
        Err(Error::Unsupported("CUDA i32 argument".into()))
    }
}
fn i64v(v: &Value) -> Result<I64Expr> {
    if let Value::I64(e) = v {
        Ok(e.clone())
    } else {
        Err(Error::Unsupported("CUDA i64 argument".into()))
    }
}
fn slot(v: &Value) -> Result<usize> {
    match v {
        Value::Array { slot, .. } | Value::StaticBytes { slot } => Ok(*slot),
        _ => Err(Error::Unsupported("CUDA buffer argument".into())),
    }
}
fn call(
    symbol: &'static str,
    args: Vec<CudaArg>,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> usize {
    loops::sync_slots(state, program);
    let result_slot = state.allocate_i32_slot();
    program.operations.push(Operation::OwnedCudaCall {
        symbol,
        args,
        result_slot,
    });
    result_slot
}
fn sync(state: &mut LoweringState, program: &mut LoweredProgram) {
    let result_slot = call("cuCtxSynchronize", vec![], state, program);
    program
        .operations
        .push(Operation::OwnedCudaRequire { result_slot });
}
pub(super) fn lower(
    name: &str,
    args: &[Term],
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    if !name.starts_with("IO::cu_")
        && !matches!(
            name,
            "IO::arrayvlptx_new"
                | "IO::arrayvl_to_ptx"
                | "IO::arrayvl_from_ptx"
                | "IO::device_free"
        )
    {
        return Ok(None);
    }
    if name == "IO::arrayvlptx_new" {
        let Term::Path(p) = &args[0] else {
            return Err(Error::Unsupported("device element type".into()));
        };
        let element_type = match p.segments.last().unwrap().lexeme.as_str() {
            "i32" => ArrayElementType::I32,
            "i64" => ArrayElementType::I64,
            "f32" => ArrayElementType::F32,
            "u8" => ArrayElementType::U8,
            _ => return Err(Error::Unsupported("device element type".into())),
        };
        let len = i32v(&pure::lower_pure_value(&args[1], state, program)?)?;
        loops::sync_slots(state, program);
        let array_slot = state.allocate_array(element_type, ArrayKind::DeviceDynamic, 0, program);
        program.operations.push(Operation::OwnedDeviceInit {
            array_slot,
            len: len.clone(),
        });
        let status = call(
            "cuMemAlloc_v2",
            vec![
                CudaArg::OutPointer(array_slot),
                CudaArg::ByteSize(array_slot, len),
            ],
            state,
            program,
        );
        return Ok(Some(Value::Tuple(vec![
            Value::I32(I32Expr::Local(status)),
            Value::Array {
                slot: array_slot,
                element_type,
                kind: ArrayKind::DeviceDynamic,
            },
        ])));
    }
    let mut values = vec![];
    for arg in args {
        values.push(pure::lower_pure_value(arg, state, program)?);
        loops::sync_slots(state, program);
    }
    let mut output = None;
    let (symbol, abi_args) = match name {
        "IO::cu_init" => ("cuInit", vec![CudaArg::I32(i32v(&values[0])?)]),
        "IO::cu_device_get" => {
            let out = state.allocate_i32_slot();
            output = Some(Value::I32(I32Expr::Local(out)));
            (
                "cuDeviceGet",
                vec![CudaArg::OutI32(out), CudaArg::I32(i32v(&values[0])?)],
            )
        }
        "IO::cu_ctx_create_v2" => {
            let out = state.allocate_i64_slot();
            output = Some(Value::I64(I64Expr::Local(out)));
            (
                "cuCtxCreate_v2",
                vec![
                    CudaArg::OutI64(out),
                    CudaArg::I32(i32v(&values[0])?),
                    CudaArg::I32(i32v(&values[1])?),
                ],
            )
        }
        "IO::cu_module_load_data" => {
            let out = state.allocate_i64_slot();
            output = Some(Value::I64(I64Expr::Local(out)));
            (
                "cuModuleLoadData",
                vec![CudaArg::OutI64(out), CudaArg::Pointer(slot(&values[0])?)],
            )
        }
        "IO::cu_module_get_function" => {
            let out = state.allocate_i64_slot();
            output = Some(Value::I64(I64Expr::Local(out)));
            (
                "cuModuleGetFunction",
                vec![
                    CudaArg::OutI64(out),
                    CudaArg::I64(i64v(&values[0])?),
                    CudaArg::Pointer(slot(&values[1])?),
                ],
            )
        }
        "IO::cu_ctx_synchronize" => ("cuCtxSynchronize", vec![]),
        "IO::device_free" => {
            let result_slot = call(
                "cuMemFree_v2",
                vec![CudaArg::Pointer(slot(&values[0])?)],
                state,
                program,
            );
            program
                .operations
                .push(Operation::OwnedCudaRequire { result_slot });
            return Ok(Some(Value::Unit));
        }
        "IO::arrayvl_to_ptx" | "IO::arrayvl_from_ptx" => {
            let a = slot(&values[0])?;
            let b = slot(&values[1])?;
            let len = i32v(&values[2])?;
            for array_slot in [a, b] {
                program.operations.push(Operation::OwnedIoLength {
                    array_slot,
                    len: len.clone(),
                });
            }
            let device = if name == "IO::arrayvl_to_ptx" { b } else { a };
            program
                .operations
                .push(Operation::OwnedDeviceCheck { array_slot: device });
            let result = call(
                if name == "IO::arrayvl_to_ptx" {
                    "cuMemcpyHtoD_v2"
                } else {
                    "cuMemcpyDtoH_v2"
                },
                vec![
                    CudaArg::Pointer(b),
                    CudaArg::Pointer(a),
                    CudaArg::ByteSize(a, len),
                ],
                state,
                program,
            );
            sync(state, program);
            return Ok(Some(Value::Tuple(vec![
                values[0].clone(),
                values[1].clone(),
                Value::I32(I32Expr::Local(result)),
            ])));
        }
        "IO::cu_launch_kernel" => {
            let array_slot = slot(&values[1])?;
            program
                .operations
                .push(Operation::OwnedDeviceCheck { array_slot });
            let result_slot = state.allocate_i32_slot();
            program.operations.push(Operation::CuLaunchKernel {
                function: i64v(&values[0])?,
                arg: KernelArgumentRef::ArrayPtx(array_slot),
                grid_dim_x: i32v(&values[2])?,
                grid_dim_y: i32v(&values[3])?,
                grid_dim_z: i32v(&values[4])?,
                block_dim_x: i32v(&values[5])?,
                block_dim_y: i32v(&values[6])?,
                block_dim_z: i32v(&values[7])?,
                shared_mem_bytes: I32Expr::Literal(0),
                stream: I64Expr::Literal(0),
                result_slot,
            });
            sync(state, program);
            return Ok(Some(Value::Tuple(vec![
                values[1].clone(),
                Value::I32(I32Expr::Local(result_slot)),
            ])));
        }
        _ => return Err(Error::Unsupported("unsupported owned CUDA call".into())),
    };
    let result = call(symbol, abi_args, state, program);
    let status = Value::I32(I32Expr::Local(result));
    Ok(Some(if let Some(output) = output {
        Value::Tuple(vec![status, output])
    } else {
        status
    }))
}
