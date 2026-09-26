//! Checked owned-array operations. Descriptors are frame values, payloads are mappings.
use super::*;
fn require(code: &mut Vec<u8>, condition: u8) {
    // Short conditional jump over a non-returning trap (UD2).
    code.extend_from_slice(&[condition, 2, 0x0f, 0x0b]);
}
fn byte_len(slot: usize, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_array_memory(&[0x8b, 0x85], slot, 8, code, program);
    let size = array_element_size(array_allocation(program, slot)) as u8;
    code.extend_from_slice(&[0x48, 0x6b, 0xc0, size]);
    require(code, 0x71); // jno
    // Allocate one byte even for an empty owner, so free is always paired.
    code.extend_from_slice(&[0x48, 0x85, 0xc0, 0x75, 0x05, 0xb8, 1, 0, 0, 0]);
}
pub(super) fn alloc(slot: usize, len: &I32Expr, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_i32_expr_to_eax(len, code, program);
    code.extend_from_slice(&[0x85, 0xc0]);
    require(code, 0x79); // jns
    emit_array_memory(&[0x89, 0x85], slot, 8, code, program);
    byte_len(slot, code, program);
    code.extend_from_slice(&[0x48, 0x89, 0xc6, 0x31, 0xff]); // rsi=size, rdi=0
    code.extend_from_slice(&[
        0xba, 3, 0, 0, 0, 0x41, 0xba, 0x22, 0, 0, 0, 0x49, 0xc7, 0xc0, 0xff, 0xff, 0xff, 0xff,
        0x45, 0x31, 0xc9, 0xb8, 9, 0, 0, 0, 0x0f, 0x05,
    ]);
    code.extend_from_slice(&[0x48, 0x85, 0xc0]);
    require(code, 0x79);
    emit_array_memory(&[0x48, 0x89, 0x85], slot, 0, code, program);
}
pub(super) fn free(slot: usize, code: &mut Vec<u8>, program: &LoweredProgram) {
    byte_len(slot, code, program);
    code.extend_from_slice(&[0x48, 0x89, 0xc6]);
    emit_array_memory(&[0x48, 0x8b, 0xbd], slot, 0, code, program);
    code.extend_from_slice(&[0xb8, 11, 0, 0, 0, 0x0f, 0x05, 0x48, 0x85, 0xc0]);
    require(code, 0x79);
}
pub(super) fn check(slot: usize, index: &I64Expr, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_i64_expr_to_rax(index, code, program);
    code.extend_from_slice(&[0x48, 0x85, 0xc0]);
    require(code, 0x79);
    code.push(0x50);
    emit_array_memory(&[0x8b, 0x85], slot, 8, code, program);
    code.extend_from_slice(&[0x48, 0x89, 0xc1, 0x58, 0x48, 0x39, 0xc8]);
    require(code, 0x72); // jb
}
pub(super) fn copy(dest: usize, source: usize, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_array_memory(&[0x8b, 0x85], source, 8, code, program);
    emit_array_memory(&[0x8b, 0x8d], dest, 8, code, program);
    code.extend_from_slice(&[0x39, 0xc8, 0x0f, 0x42, 0xc8]); // ecx=min(src,dst)
    let size = array_element_size(array_allocation(program, source)) as u8;
    code.extend_from_slice(&[0x48, 0x6b, 0xc9, size]);
    emit_array_memory(&[0x48, 0x8b, 0xb5], source, 0, code, program);
    emit_array_memory(&[0x48, 0x8b, 0xbd], dest, 0, code, program);
    code.extend_from_slice(&[0xfc, 0xf3, 0xa4]); // cld; rep movsb
}

pub(super) fn io_length(slot: usize, len: &I32Expr, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_i32_expr_to_eax(len, code, program);
    code.extend_from_slice(&[0x85, 0xc0]);
    require(code, 0x79);
    code.push(0x50);
    emit_array_memory(&[0x8b, 0x8d], slot, 8, code, program);
    code.extend_from_slice(&[0x58, 0x39, 0xc8]);
    require(code, 0x76); // jbe: a zero-length IO at capacity is valid
}

pub(super) fn arg(slot: usize, index: &I32Expr, code: &mut Vec<u8>, program: &LoweredProgram) {
    emit_runtime_arg_ptr_to_rax(
        index,
        code,
        program,
        LINUX_X86_64_EXECUTABLE_LAYOUT.argv_global_address,
    );
    code.extend_from_slice(&[0x50, 0x48, 0x89, 0xc2, 0x31, 0xc0]); // save source; count bytes
    let start = code.len();
    code.extend_from_slice(&[0x80, 0x3c, 0x02, 0, 0x74, 8, 0xff, 0xc0]);
    require(code, 0x79);
    code.push(0xeb);
    code.push((start as isize - (code.len() + 1) as isize) as u8);
    emit_array_memory(&[0x89, 0x85], slot, 8, code, program);
    alloc(slot, &I32Expr::ArrayLen { array_slot: slot }, code, program);
    code.push(0x5e); // source pointer, preserved across mmap
    emit_array_memory(&[0x48, 0x8b, 0xbd], slot, 0, code, program);
    emit_array_memory(&[0x8b, 0x8d], slot, 8, code, program);
    code.extend_from_slice(&[0xfc, 0xf3, 0xa4]);
}

pub(super) fn cuda_call(
    symbol: &'static str,
    args: &[crate::ir::CudaArg],
    result: usize,
    code: &mut Vec<u8>,
    context: &mut EmitOperationsContext<'_>,
) {
    use crate::ir::CudaArg;
    let program = context.program;
    fn reset(arg: &CudaArg, code: &mut Vec<u8>, program: &LoweredProgram) {
        match arg {
            CudaArg::OutI32(slot) => {
                code.extend_from_slice(&[0xc7, 0x85]);
                code.extend_from_slice(&i32_slot_offset(program, *slot).to_le_bytes());
                code.extend_from_slice(&(-1i32).to_le_bytes());
            }
            CudaArg::OutI64(slot) => {
                code.extend_from_slice(&[0x48, 0xc7, 0x85]);
                code.extend_from_slice(&i64_slot_offset(program, *slot).to_le_bytes());
                code.extend_from_slice(&0i32.to_le_bytes());
            }
            CudaArg::OutPointer(slot) => {
                code.extend_from_slice(&[0x31, 0xc0]);
                emit_array_memory(&[0x48, 0x89, 0x85], *slot, 0, code, program);
            }
            _ => (),
        }
    }
    for arg in args {
        reset(arg, code, program);
    }
    for arg in args {
        match arg {
            CudaArg::I32(e) => emit_i32_expr_to_eax(e, code, program),
            CudaArg::I64(e) => emit_i64_expr_to_rax(e, code, program),
            CudaArg::Pointer(slot) => {
                emit_array_memory(&[0x48, 0x8b, 0x85], *slot, 0, code, program)
            }
            CudaArg::OutPointer(slot) => {
                emit_array_memory(&[0x48, 0x8d, 0x85], *slot, 0, code, program)
            }
            CudaArg::OutI32(slot) => {
                code.extend_from_slice(&[0x48, 0x8d, 0x85]);
                code.extend_from_slice(&i32_slot_offset(program, *slot).to_le_bytes());
            }
            CudaArg::OutI64(slot) => {
                code.extend_from_slice(&[0x48, 0x8d, 0x85]);
                code.extend_from_slice(&i64_slot_offset(program, *slot).to_le_bytes());
            }
            CudaArg::ByteSize(slot, len) => {
                emit_i32_expr_to_eax(len, code, program);
                code.extend_from_slice(&[0x85, 0xc0]);
                require(code, 0x79);
                code.extend_from_slice(&[
                    0x48,
                    0x6b,
                    0xc0,
                    array_element_size(array_allocation(program, *slot)) as u8,
                ]);
            }
        }
        code.push(0x50);
    }
    for index in (0..args.len()).rev() {
        code.extend_from_slice(match index {
            0 => &[0x5f],
            1 => &[0x5e],
            2 => &[0x5a],
            3 => &[0x59],
            4 => &[0x41, 0x58],
            5 => &[0x41, 0x59],
            _ => unreachable!(),
        });
    }
    let skip = if symbol == "cuMemFree_v2" {
        code.extend_from_slice(&[0x31, 0xc0, 0x48, 0x85, 0xff, 0x0f, 0x84]);
        let at = code.len();
        code.extend_from_slice(&0i32.to_le_bytes());
        Some(at)
    } else {
        None
    };
    context.external_calls.push(ExternalCall {
        offset: code.len(),
        symbol,
    });
    code.extend_from_slice(&[0xe8, 0, 0, 0, 0]);
    if let Some(at) = skip {
        let delta = (code.len() - at - 4) as i32;
        code[at..at + 4].copy_from_slice(&delta.to_le_bytes());
    }
    code.extend_from_slice(&[0x89, 0x85]);
    code.extend_from_slice(&i32_slot_offset(program, result).to_le_bytes());
    code.extend_from_slice(&[0x85, 0xc0, 0x0f, 0x84]);
    let at = code.len();
    code.extend_from_slice(&0i32.to_le_bytes());
    for arg in args {
        reset(arg, code, program);
    }
    let delta = (code.len() - at - 4) as i32;
    code[at..at + 4].copy_from_slice(&delta.to_le_bytes());
}
