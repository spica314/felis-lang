#![allow(
    clippy::result_large_err,
    reason = "Preserve the public structured Diagnostic and Result API; boxing its public fields or error type breaks callers."
)]

use super::*;
mod dominators;
mod functions;
mod intrinsics;
mod operations;
mod regions;
mod types;

use functions::verify_function;
use intrinsics::verify_intrinsic;
use operations::callback_has_external_effects;
use types::ty;
pub use types::verify_target_type;
pub(crate) use types::{rc_payload, verify_types};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ErrorKind {
    Id,
    Type,
    Definition,
    Dominance,
    ControlFlow,
    Signature,
    Target,
    Intrinsic,
    Region,
    Builder,
    Ownership,
}
/// Internal compiler diagnostic, deliberately distinct from source type errors.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub kind: ErrorKind,
    pub function: Option<FunctionId>,
    pub block: Option<BlockId>,
    pub instruction: Option<usize>,
    pub origin: Option<Origin>,
    pub message: String,
}
impl Diagnostic {
    fn new(kind: ErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind,
            function: None,
            block: None,
            instruction: None,
            origin: None,
            message: message.into(),
        }
    }
    pub(super) fn builder(function: FunctionId, block: Option<BlockId>, message: &str) -> Self {
        Self {
            function: Some(function),
            block,
            ..Self::new(ErrorKind::Builder, message)
        }
    }
}
impl std::fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "invalid core IR ({:?}, {:?}, {:?}, {:?}): {}",
            self.kind, self.function, self.block, self.instruction, self.message
        )?;
        if let Some(origin) = &self.origin {
            if let Some(source) = &origin.source {
                write!(
                    f,
                    " at {}:{}:{} ({})",
                    source.file, source.line, source.column, origin.operation
                )?;
            } else {
                write!(f, " (source unavailable; {})", origin.operation)?;
            }
        }
        Ok(())
    }
}
impl std::error::Error for Diagnostic {}
type Result<T> = std::result::Result<T, Diagnostic>;
fn require(ok: bool, kind: ErrorKind, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(Diagnostic::new(kind, message))
    }
}
/// Immutable borrow prevents mutation while the verification token is in use.
///
/// ```compile_fail
/// use neco_rs_ir::core_ir::{Module, VerifiedModule};
/// let module = Module::default();
/// let forged = VerifiedModule { module: &module };
/// ```
/// ```compile_fail
/// use neco_rs_ir::core_ir::{Module, Type, verify};
/// let mut module = Module::default();
/// let verified = verify(&module).unwrap();
/// module.types.push(Type::I32);
/// println!("{}", verified.dump());
/// ```
#[derive(Debug, Clone)]
pub struct VerifiedModule<'a> {
    module: &'a Module,
}
impl<'a> VerifiedModule<'a> {
    pub fn module(&self) -> &'a Module {
        self.module
    }
}
pub fn verify(module: &Module) -> Result<VerifiedModule<'_>> {
    verify_types(module)?;
    for (i, intrinsic) in module.intrinsics.iter().enumerate() {
        require(
            !module.intrinsics[..i].iter().any(|other| {
                other.namespace == intrinsic.namespace && other.name == intrinsic.name
            }),
            ErrorKind::Intrinsic,
            "duplicate intrinsic name in namespace",
        )?;
        verify_intrinsic(module, intrinsic)?;
        super::ownership::intrinsic_contract(module, intrinsic)?;
        super::intrinsics::verify_contract(module, intrinsic)?;
        super::owned_slots::verify_contract(module, intrinsic)?;
        super::owned_rc::verify_contract(module, intrinsic)?;
        super::io::verify_contract(module, intrinsic)?;
        super::cuda::verify_contract(module, intrinsic)?;
    }
    for (element, callback) in &module.array_element_drops {
        require(
            matches!(ty(module,*element)?, Type::Resource { kind: ResourceKind::Rc { .. }, arguments } if arguments.len()==1),
            ErrorKind::Intrinsic,
            "array release requires an Rc element",
        )?;
        let function = module
            .functions
            .get(callback.0)
            .ok_or_else(|| Diagnostic::new(ErrorKind::Intrinsic, "array release callback index"))?;
        require(
            function.target == Target::Cpu
                && function.signature.parameters.as_slice() == [*element]
                && matches!(ty(module, function.signature.result)?, Type::Unit),
            ErrorKind::Intrinsic,
            "array release callback signature",
        )?;
        require(
            !callback_has_external_effects(module, *callback),
            ErrorKind::Intrinsic,
            "array release callback must not hide external IO",
        )?;
    }
    for intrinsic in &module.intrinsics {
        if let Some((op, array, _)) = super::ownership::decode_array_intrinsic(intrinsic)
            && matches!(
                op,
                ArrayIntrinsic::Set
                    | ArrayIntrinsic::Resize
                    | ArrayIntrinsic::Free
                    | ArrayIntrinsic::VecFree
            )
        {
            let Type::Resource { arguments, .. } = ty(module, array)? else {
                unreachable!()
            };
            if matches!(
                ty(module, arguments[0])?,
                Type::Resource {
                    kind: ResourceKind::Rc { .. },
                    ..
                }
            ) {
                require(
                    module.array_element_drops.contains_key(&arguments[0]),
                    ErrorKind::Intrinsic,
                    "missing Rc array release callback",
                )?;
            }
        }
    }
    for (i, function) in module.functions.iter().enumerate() {
        let id = FunctionId(i);
        verify_function(module, id, function).map_err(|mut e| {
            e.function = Some(id);
            if e.origin.is_none() {
                e.origin = Some(function.origin.clone());
            }
            e
        })?;
    }
    for (i, function) in module.functions.iter().enumerate() {
        if function.target == Target::Ptx
            && let Some(origin) = super::ptx::shared_storage_error(module, FunctionId(i))
        {
            let mut diagnostic = Diagnostic::new(
                ErrorKind::ControlFlow,
                "static shared storage requires a positive literal length, checked total size, and root kernel entry declaration (no helper/loop/branch declarations)",
            );
            diagnostic.function = Some(FunctionId(i));
            diagnostic.origin = Some(origin);
            return Err(diagnostic);
        }
    }
    // All callee CFGs and IDs must be structurally valid before traversal.
    for (i, function) in module.functions.iter().enumerate() {
        if function.target == Target::Ptx
            && let Some(origin) = super::ptx::collective_control_error(module, FunctionId(i))
        {
            let mut diagnostic = Diagnostic::new(
                ErrorKind::ControlFlow,
                "PTX collectives require uniform control or finite collective-free reconvergence, including helpers",
            );
            diagnostic.function = Some(FunctionId(i));
            diagnostic.origin = Some(origin);
            return Err(diagnostic);
        }
    }
    Ok(VerifiedModule { module })
}
