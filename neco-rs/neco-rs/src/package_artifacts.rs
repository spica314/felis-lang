//! Native ABI selection, linking, and source maps for a lowered package.
use crate::{Error, Result, core_ir as c, lowering::SourceModule};

fn source_ssa_error(message: impl std::fmt::Display) -> Error {
    Error::Unsupported(format!("source SSA: {message}"))
}

impl SourceModule {
    pub fn package_elf_with_source_map(
        &self,
        manifest: &neco_rs_parser::PackageManifest,
    ) -> Result<(Vec<u8>, String)> {
        let verified = c::verify(&self.module).map_err(source_ssa_error)?;
        self.module
            .validate_source_metadata()
            .map_err(source_ssa_error)?;
        let abi = match manifest.native_link_mode {
            neco_rs_parser::NativeLinkMode::KernelStart => crate::codegen::EntryAbi::KernelStart,
            neco_rs_parser::NativeLinkMode::LibcStart => crate::codegen::EntryAbi::LibcMain,
        };
        let mut ranges = vec![];
        let image = crate::codegen::common_ir::image_with_ranges(
            &verified,
            self.entry,
            &self.data,
            abi,
            Some(&mut ranges),
        )?;
        let length = image.code.len();
        let elf = match manifest.native_link_mode {
            neco_rs_parser::NativeLinkMode::KernelStart => {
                crate::codegen::common_ir::kernel_executable(image)?.to_bytes()?
            }
            neco_rs_parser::NativeLinkMode::LibcStart => {
                crate::native_linker::emit_linux_x86_64_libc_start_executable(
                    &image,
                    &manifest.native_sonames()?,
                )?
            }
        };
        let map = crate::source_map::sidecar(&self.module, &elf, length, &ranges)?;
        Ok((elf, map))
    }
    /// Verify the package module and emit through the manifest-selected native ABI.
    pub fn package_elf(&self, manifest: &neco_rs_parser::PackageManifest) -> Result<Vec<u8>> {
        let verified = c::verify(&self.module).map_err(source_ssa_error)?;
        let owned = verified.verify_ownership().map_err(source_ssa_error)?;
        let abi = match manifest.native_link_mode {
            neco_rs_parser::NativeLinkMode::KernelStart => crate::codegen::EntryAbi::KernelStart,
            neco_rs_parser::NativeLinkMode::LibcStart => crate::codegen::EntryAbi::LibcMain,
        };
        let image =
            neco_rs_codegen::common_ir::image_owned(&owned, self.entry, &self.data, abi, None)?;
        match manifest.native_link_mode {
            neco_rs_parser::NativeLinkMode::KernelStart => {
                Ok(crate::codegen::common_ir::kernel_executable(image)?.to_bytes()?)
            }
            neco_rs_parser::NativeLinkMode::LibcStart => {
                crate::native_linker::emit_linux_x86_64_libc_start_executable(
                    &image,
                    &manifest.native_sonames()?,
                )
            }
        }
    }
}
