//! CPU image and PTX generation from verified common SSA IR.
use neco_rs_ir::core_ir;

#[derive(Debug)]
pub struct Error(String);

impl std::fmt::Display for Error {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl std::error::Error for Error {}

type Result<T> = std::result::Result<T, Error>;

pub struct CodeRange {
    pub subject: Option<core_ir::SourceSubject>,
    pub reason: Option<&'static str>,
    pub offset: usize,
    pub length: usize,
}

pub mod common_ir;
pub mod ptx;
use neco_rs_linker::{AddressTarget, ExternalCall, ImageRelocation, ProgramImage, emit_address};
pub const CODE_VIRTUAL_ADDRESS: u64 = 0x401000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EntryAbi {
    KernelStart,
    LibcMain,
}

fn emit_frame_prologue(stack_frame_size: usize, code: &mut Vec<u8>) {
    code.push(0x55);
    code.extend_from_slice(&[0x48, 0x89, 0xe5]);
    if stack_frame_size > 0 {
        code.extend_from_slice(&[0x48, 0x81, 0xec]);
        code.extend_from_slice(&(stack_frame_size as u32).to_le_bytes());
    }
}

fn emit_jump_placeholder(code: &mut Vec<u8>) -> usize {
    let patch_at = code.len();
    code.extend_from_slice(&0i32.to_le_bytes());
    patch_at
}

fn patch_jumps_to_current(patch_ats: &[usize], code: &mut [u8]) {
    patch_jumps_to(patch_ats, code.len(), code);
}

fn patch_jumps_to(patch_ats: &[usize], target: usize, code: &mut [u8]) {
    for patch_at in patch_ats {
        // The final image rejects code larger than i32::MAX before publication.
        let jump_len = (target as i128 - (*patch_at as i128 + 4)) as i32;
        code[*patch_at..*patch_at + 4].copy_from_slice(&jump_len.to_le_bytes());
    }
}

fn emit_argv_global_init(
    code: &mut Vec<u8>,
    relocations: &mut Vec<ImageRelocation>,
    entry_abi: EntryAbi,
) {
    match entry_abi {
        EntryAbi::KernelStart => {
            code.extend_from_slice(&[0x48, 0x8b, 0x04, 0x24]);
            code.extend_from_slice(&[0x48, 0xa3]);
            emit_address(code, relocations, AddressTarget::Argc);
            code.extend_from_slice(&[0x48, 0x8d, 0x44, 0x24, 0x08]);
            code.extend_from_slice(&[0x48, 0xa3]);
            emit_address(code, relocations, AddressTarget::Argv);
        }
        EntryAbi::LibcMain => {
            code.extend_from_slice(&[0x89, 0xf8]);
            code.extend_from_slice(&[0x48, 0xa3]);
            emit_address(code, relocations, AddressTarget::Argc);
            code.extend_from_slice(&[0x48, 0x89, 0xf0]);
            code.extend_from_slice(&[0x48, 0xa3]);
            emit_address(code, relocations, AddressTarget::Argv);
        }
    }
}
