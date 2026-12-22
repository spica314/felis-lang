//! PTX facade expands helpers, rechecks SSA, and emits without source AST dependencies.
use crate::{Error, Result, core_ir as c};
mod emit;
mod expand;

pub use expand::inline_module;

fn error(message: impl Into<String>) -> Error {
    Error(format!("PTX IR: {}", message.into()))
}

pub fn compile(
    verified: &c::VerifiedModule<'_>,
    entry: c::FunctionId,
    name: &str,
    target: &str,
    block_x: Option<i32>,
) -> Result<(Vec<u8>, Option<i32>)> {
    if !matches!(target, "sm_52" | "sm_80") {
        return Err(error("unsupported PTX artifact target"));
    }
    let module = inline_module(verified, entry)?;
    let verified = c::verify(&module).map_err(|e| error(e.to_string()))?;
    c::verify_owned(verified.module()).map_err(|e| error(e.to_string()))?;
    let warp_block_x = check_collectives(verified.module(), entry, target, block_x)?;
    Ok((
        emit::emit(&verified, entry, name, target, warp_block_x)?,
        warp_block_x,
    ))
}
/// Recheck participation after helper expansion, independently of target selection.
fn has_intrinsic(m: &c::Module, entry: c::FunctionId, name: &str) -> bool {
    m.functions[entry.0].blocks.iter().any(|b| {
        b.instructions.iter().any(|i| {
            matches!(&i.operation, c::Operation::Intrinsic { intrinsic, .. }
            if c::ptx::decode(m, &m.intrinsics[intrinsic.0]) == Some(name))
        })
    })
}
fn check_collectives(
    m: &c::Module,
    entry: c::FunctionId,
    target: &str,
    block_x: Option<i32>,
) -> Result<Option<i32>> {
    let f = &m.functions[entry.0];
    let sm80_warp = [
        "mma_bf16",
        "mma_f16",
        "shared_ldmatrix_x2",
        "shared_ldmatrix_x4",
    ]
    .into_iter()
    .find(|name| has_intrinsic(m, entry, name));
    let warp = sm80_warp.is_some() || has_intrinsic(m, entry, "warp_shuffle_xor_f32");
    if let Some(name) = sm80_warp
        && target != "sm_80"
    {
        return Err(error(format!("{name} requires sm_80 at {:?}", f.origin)));
    }
    if target != "sm_80"
        && let Some(name) = [
            "pack_f16x2",
            "copy_to_shared_v4_async",
            "copy_to_shared_v4_async_ca",
            "block_barrier_wait_async",
        ]
        .into_iter()
        .find(|name| has_intrinsic(m, entry, name))
    {
        return Err(error(format!("{name} requires sm_80 at {:?}", f.origin)));
    }
    if let Some(block_x) = block_x {
        if !warp {
            return Err(error(
                "#block_x requires an MMA kernel, warp shuffle, or ldmatrix",
            ));
        }
        if !(32..=1024).contains(&block_x) || block_x % 32 != 0 {
            return Err(error(
                "#block_x must be a multiple of 32 from 32 through 1024",
            ));
        }
    }
    if let Some(origin) = c::ptx::collective_control_error(m, entry) {
        return Err(error(format!(
            "PTX collectives require uniform control at {origin:?}"
        )));
    }
    Ok(warp.then_some(block_x.unwrap_or(32)))
}
