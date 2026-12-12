//! Compiler adapter for direct libc-start ELF emission.

use crate::Result;
use crate::codegen::ProgramImage;

pub(crate) fn emit_linux_x86_64_libc_start_executable(
    image: &ProgramImage,
    sonames: &[String],
) -> Result<Vec<u8>> {
    Ok(neco_rs_linker::emit_linux_x86_64_libc_start_executable(
        image, sonames,
    )?)
}

#[cfg(test)]
mod tests;
