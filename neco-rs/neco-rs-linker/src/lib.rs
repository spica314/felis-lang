//! Link native Linux x86-64 program images into ELF executables.

mod image_layout;

use std::fmt;

use neco_rs_elf::{
    DynamicElf64Executable, DynamicLoadSegment, Elf64Executable, LoadSegment, SegmentFlags,
};

use image_layout::ExecutableImageLayout;
pub use image_layout::{AddressTarget, ImageRelocation, emit_address};

#[derive(Debug)]
pub enum Error {
    InvalidImage(String),
    DynamicElf(neco_rs_elf::DynamicError),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidImage(message) => f.write_str(message),
            Self::DynamicElf(error) => error.fmt(f),
        }
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::InvalidImage(_) => None,
            Self::DynamicElf(error) => Some(error),
        }
    }
}

impl From<neco_rs_elf::DynamicError> for Error {
    fn from(error: neco_rs_elf::DynamicError) -> Self {
        Self::DynamicElf(error)
    }
}

type Result<T> = std::result::Result<T, Error>;

/// Machine code, static data and symbolic fixups for a native executable.
pub struct ProgramImage {
    pub code: Vec<u8>,
    pub data: Vec<u8>,
    pub requires_argv: bool,
    pub external_calls: Vec<ExternalCall>,
    pub code_virtual_address: u64,
    pub relocations: Vec<ImageRelocation>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExternalCall {
    pub offset: usize,
    pub symbol: &'static str,
}

/// Link an image whose entry point uses the Linux kernel startup ABI.
pub fn kernel_executable(mut image: ProgramImage) -> Result<Elf64Executable> {
    if !image.external_calls.is_empty() {
        return Err(Error::InvalidImage(
            "common IR CPU backend: kernel-start cannot resolve external calls".into(),
        ));
    }
    let layout = ExecutableImageLayout::plan(
        image.code_virtual_address,
        image.code.len() as u64,
        image.data.len() as u64,
        image.requires_argv,
    )?;
    layout.patch(
        &mut image.code,
        &image.relocations,
        image.data.len() as u64,
        image.requires_argv,
    )?;
    let mut elf = Elf64Executable::new(layout.code_virtual_address);
    elf.add_load_segment(LoadSegment::new(
        layout.code_virtual_address,
        0,
        SegmentFlags::READ_EXECUTE,
        image.code,
    ));
    if !image.data.is_empty() {
        elf.add_load_segment(LoadSegment::new(
            layout.data_virtual_address,
            4096,
            SegmentFlags::READ_ONLY,
            image.data,
        ));
    }
    if image.requires_argv {
        elf.add_load_segment(LoadSegment::new(
            layout.argv_global_address,
            4096,
            SegmentFlags::READ_WRITE,
            vec![0; layout.argv_storage_size()],
        ));
    }
    Ok(elf)
}
const START_MAIN: &str = "__libc_start_main";
const INTERPRETER: &str = "/lib64/ld-linux-x86-64.so.2";

fn invalid(message: &str) -> Error {
    Error::InvalidImage(format!("native libc-start image: {message}"))
}

fn add(address: u64, size: u64) -> Result<u64> {
    address
        .checked_add(size)
        .ok_or_else(|| invalid("address overflow"))
}

fn rel32(next: u64, target: u64) -> Result<[u8; 4]> {
    i32::try_from(i128::from(target) - i128::from(next))
        .map(i32::to_le_bytes)
        .map_err(|_| invalid("relative branch exceeds signed 32-bit range"))
}

/// Append startup and one GOT tail-jump per import while preserving the
/// generated main function and its internal branches. Symbolic data and argv addresses resolve after
/// final sizing. The input must contain a libc-compatible main function.
/// Library names are explicit SONAMEs; libc is always included. No tools are run.
pub fn emit_linux_x86_64_libc_start_executable(
    image: &ProgramImage,
    sonames: &[String],
) -> Result<Vec<u8>> {
    Ok(build_linux_x86_64_libc_start_executable(image, sonames)?.to_bytes()?)
}

// Keep the patched model private: changing layout inputs after patching would
// invalidate GOT displacements. The compiler-facing API returns finalized bytes.
fn build_linux_x86_64_libc_start_executable(
    image: &ProgramImage,
    sonames: &[String],
) -> Result<DynamicElf64Executable> {
    if image.code.is_empty() {
        return Err(invalid("empty main"));
    }
    let mut calls = image.external_calls.iter().collect::<Vec<_>>();
    calls.sort_by_key(|call| call.offset);
    let mut previous_end = 0;
    let mut imports = vec![START_MAIN.to_owned()];
    for call in &calls {
        let end = call
            .offset
            .checked_add(5)
            .ok_or_else(|| invalid("call offset overflow"))?;
        if call.offset < previous_end {
            return Err(invalid("overlapping external calls"));
        }
        if image.code.get(call.offset..end) != Some(&[0xe8, 0, 0, 0, 0]) {
            return Err(invalid(
                "external call must cover an E8 rel32 zero placeholder",
            ));
        }
        if call.symbol.is_empty() || call.symbol.as_bytes().contains(&0) {
            return Err(invalid("empty or NUL-containing import"));
        }
        if !imports.iter().any(|name| name == call.symbol) {
            imports.push(call.symbol.to_owned());
        }
        previous_end = end;
    }

    let base = image.code_virtual_address;
    let entry = add(base, image.code.len() as u64)?;
    // Linux x86-64/glibc startup: retain loader's rtld_fini in r9, pop argc
    // into rsi, argv into rdx, align rsp, pass stack_end as seventh argument.
    // Null init/fini lets glibc own executable initialization. See glibc start.S.
    let mut startup = vec![
        0x31, 0xed, // xor ebp, ebp
        0x49, 0x89, 0xd1, // mov r9, rdx
        0x5e, // pop rsi
        0x48, 0x89, 0xe2, // mov rdx, rsp
        0x48, 0x83, 0xe4, 0xf0, // and rsp, -16
        0x50, 0x54, // padding; push rsp (stack_end)
        0x45, 0x31, 0xc0, // xor r8d, r8d
        0x31, 0xc9, // xor ecx, ecx
        0x48, 0xbf, // movabs rdi, main
    ];
    startup.extend_from_slice(&base.to_le_bytes());
    let startup_call = startup.len();
    startup.extend_from_slice(&[0xe8, 0, 0, 0, 0, 0x0f, 0x0b]); // call; ud2 if returned
    let trampoline_offset = image
        .code
        .len()
        .checked_add(startup.len())
        .ok_or_else(|| invalid("code size overflow"))?;
    let trampoline_size = imports
        .len()
        .checked_mul(6)
        .ok_or_else(|| invalid("import size overflow"))?;
    let total_size = trampoline_offset
        .checked_add(trampoline_size)
        .ok_or_else(|| invalid("code size overflow"))?;
    let image_layout = ExecutableImageLayout::plan(
        base,
        total_size as u64,
        image.data.len() as u64,
        image.requires_argv,
    )?;
    let metadata = image_layout.metadata_virtual_address;
    let mut elf = DynamicElf64Executable::new(entry, metadata, INTERPRETER);
    elf.needed_libraries.push("libc.so.6".into());
    elf.needed_libraries.extend_from_slice(sonames);
    elf.imports = imports;
    let mut code = Vec::new();
    code.try_reserve_exact(total_size)
        .map_err(|_| invalid("code allocation failed"))?;
    code.extend_from_slice(&image.code);
    image_layout.patch(
        &mut code,
        &image.relocations,
        image.data.len() as u64,
        image.requires_argv,
    )?;
    code.extend_from_slice(&startup);
    code.resize(total_size, 0);
    elf.load_segments.push(DynamicLoadSegment {
        virtual_address: base,
        flags: SegmentFlags::READ_EXECUTE,
        memory_size: code.len() as u64,
        data: code,
    });
    if !image.data.is_empty() {
        elf.load_segments.push(DynamicLoadSegment {
            virtual_address: image_layout.data_virtual_address,
            flags: SegmentFlags::READ_ONLY,
            memory_size: image.data.len() as u64,
            data: image.data.clone(),
        });
    }
    if image.requires_argv {
        elf.load_segments.push(DynamicLoadSegment {
            virtual_address: image_layout.argv_global_address,
            flags: SegmentFlags::READ_WRITE,
            memory_size: image_layout.argv_storage_size() as u64,
            data: vec![0; image_layout.argv_storage_size()],
        });
    }
    // Validate full page ranges before patching. Sizes and layout inputs stay fixed.
    let layout = elf.layout()?;
    let code = &mut elf.load_segments[0].data;
    for (index, name) in elf.imports.iter().enumerate() {
        let offset = trampoline_offset + index * 6;
        let next = add(base, (offset + 6) as u64)?;
        let got = layout
            .got_address(name)
            .ok_or_else(|| invalid("missing GOT slot"))?;
        code[offset..offset + 2].copy_from_slice(&[0xff, 0x25]);
        code[offset + 2..offset + 6].copy_from_slice(&rel32(next, got)?);
    }
    let start_patch = image.code.len() + startup_call;
    code[start_patch + 1..start_patch + 5].copy_from_slice(&rel32(
        add(base, (start_patch + 5) as u64)?,
        add(base, trampoline_offset as u64)?,
    )?);
    for call in calls {
        let index = elf
            .imports
            .iter()
            .position(|name| name == call.symbol)
            .ok_or_else(|| invalid("missing import"))?;
        code[call.offset + 1..call.offset + 5].copy_from_slice(&rel32(
            add(base, (call.offset + 5) as u64)?,
            add(base, (trampoline_offset + index * 6) as u64)?,
        )?);
    }
    Ok(elf)
}

#[cfg(test)]
mod tests;
