//! Orchestrates CPU lowering and PTX generation without backend calls in lowering.
use std::collections::HashMap;

use crate::{
    Error, Result, codegen, core_ir,
    lowering::{PackageSource, SourceKernel, SourceModule, ValidatedSource},
};

/// Compile a package through checked source, PTX artifacts and verified SSA.
pub(crate) fn lower_package_to_ssa(
    package: &neco_rs_parser::ParsedPackage,
) -> Result<SourceModule> {
    lower_package_with_sysroot(package, None)
}

pub(crate) fn lower_package_with_sysroot(
    package: &neco_rs_parser::ParsedPackage,
    sysroot: Option<&std::path::Path>,
) -> Result<SourceModule> {
    let source = PackageSource::collect(package, sysroot)?;
    let result = (|| {
        let entry = source.prepare_entry()?;
        let validated = entry.validate()?;
        crate::measure_compilation("lower-ssa", || validated.lower_to_ssa(&entry.entrypoint))
    })();
    result.map_err(|error| source.error_context(error))
}

impl ValidatedSource<'_> {
    pub(crate) fn lower_to_ssa(&self, entry: &str) -> Result<SourceModule> {
        with_ssa_stack(|| {
            let plan = self.prepare_ssa(entry)?;
            let kernels = if plan.target == core_ir::Target::Cpu {
                compile_kernels(self)?
            } else {
                Vec::new()
            };
            plan.finish(kernels)
        })
    }
}

fn compile_kernels(source: &ValidatedSource<'_>) -> Result<Vec<SourceKernel>> {
    let mut kernels = Vec::new();
    let mut mma_block_widths = HashMap::new();
    for request in source.kernel_requests()? {
        let request = request?;
        let (module, entry) = with_ssa_stack(|| source.lower_kernel_to_ssa(&request.entry))?;
        let verified =
            core_ir::verify(&module).map_err(|error| Error::Unsupported(error.to_string()))?;
        let (bytes, mma_block_x) = codegen::ptx::compile(
            &verified,
            entry,
            &request.identity.name,
            request.target,
            request.block_x,
        )?;
        // Typed launches identify the kernel by its function. Its artifacts
        // must agree on a required MMA block shape.
        if let Some(block_x) = mma_block_x
            && let Some(previous) = mma_block_widths.insert(request.identity.clone(), block_x)
            && previous != block_x
        {
            return Err(Error::Unsupported(format!(
                "conflicting MMA block widths ({previous}, {block_x}) for `{}`",
                request.identity.qualified()
            )));
        }
        kernels.push(SourceKernel {
            identity: request.identity,
            binding: request.binding,
            bytes,
            mma_block_x,
        });
    }
    Ok(kernels)
}

fn with_ssa_stack<T: Send>(operation: impl FnOnce() -> Result<T> + Send) -> Result<T> {
    // Checked body expansion can be deeper than a Rust test thread's stack.
    // Bound stack reservation explicitly without limiting source depth or count.
    std::thread::scope(|scope| {
        let worker = std::thread::Builder::new()
            .name("source-ssa".into())
            .stack_size(64 * 1024 * 1024)
            .spawn_scoped(scope, operation)
            .map_err(|source| Error::Io { path: None, source })?;
        match worker.join() {
            Ok(result) => result,
            Err(panic) => std::panic::resume_unwind(panic),
        }
    })
}
