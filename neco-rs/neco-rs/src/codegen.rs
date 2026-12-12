//! Maps backend failures and assembles native ELF images for the compiler driver.
pub(crate) use neco_rs_codegen::{CODE_VIRTUAL_ADDRESS, EntryAbi, ptx};

pub(crate) use neco_rs_linker::ProgramImage;

#[cfg(test)]
pub(crate) use neco_rs_linker::{AddressTarget, ExternalCall, ImageRelocation, emit_address};

impl From<neco_rs_codegen::Error> for crate::Error {
    fn from(error: neco_rs_codegen::Error) -> Self {
        Self::Unsupported(error.to_string())
    }
}

pub(crate) mod common_ir {
    use crate::{Result, codegen::EntryAbi, core_ir};
    use neco_rs_elf::Elf64Executable;

    pub(crate) use neco_rs_codegen::common_ir::{image, image_with_ranges};

    pub(crate) fn executable_with_data(
        verified: &core_ir::VerifiedModule<'_>,
        entry: core_ir::FunctionId,
        artifacts: &core_ir::StaticData,
    ) -> Result<Elf64Executable> {
        kernel_executable(image(verified, entry, artifacts, EntryAbi::KernelStart)?)
    }

    pub(crate) fn kernel_executable(image: neco_rs_linker::ProgramImage) -> Result<Elf64Executable> {
        Ok(neco_rs_linker::kernel_executable(image)?)
    }
}
