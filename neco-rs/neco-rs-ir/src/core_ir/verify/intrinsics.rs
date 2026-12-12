use crate::core_ir::*;
use std::collections::BTreeSet;

use super::functions::{Definitions, check_arguments};
use super::types::{signature, ty, type_target};
use super::{Diagnostic, ErrorKind, Result, require};

pub(super) fn verify_intrinsic(m: &Module, d: &Intrinsic) -> Result<()> {
    if d.namespace == Namespace::Ptx {
        require(
            crate::core_ir::ptx::decode(m, d).is_some(),
            ErrorKind::Intrinsic,
            "invalid PTX intrinsic contract",
        )?;
    }
    for id in d
        .signature
        .parameters
        .iter()
        .chain(std::iter::once(&d.signature.result))
    {
        require(
            !matches!(ty(m, *id)?, Type::PayloadView { .. }),
            ErrorKind::Intrinsic,
            "payload views cannot enter intrinsics",
        )?;
    }

    signature(m, &d.signature)?;
    require(
        !d.name.is_empty() && !d.targets.is_empty(),
        ErrorKind::Intrinsic,
        "empty intrinsic declaration",
    )?;
    for target in &d.targets {
        require(
            match d.namespace {
                Namespace::Ptx => *target == Target::Ptx,
                Namespace::LinuxIo
                | Namespace::PathBuf
                | Namespace::Rc
                | Namespace::Cuda
                | Namespace::OwnedSlots
                | Namespace::LeakBox => *target == Target::Cpu,
                Namespace::Array => true,
            },
            ErrorKind::Target,
            "intrinsic namespace/target mismatch",
        )?;
        for t in d
            .signature
            .parameters
            .iter()
            .chain(std::iter::once(&d.signature.result))
        {
            type_target(m, *t, *target, &mut BTreeSet::new())?;
        }
    }
    for c in &d.constraints {
        match c {
            Constraint::Reference {
                parameter,
                access,
                space,
            } => {
                let t = d.signature.parameters.get(*parameter).ok_or_else(|| {
                    Diagnostic::new(ErrorKind::Intrinsic, "constraint parameter index")
                })?;
                require(
                    matches!(ty(m, *t)?, Type::Ref { access: a, space: s, .. } if a == access && s == space),
                    ErrorKind::Intrinsic,
                    "reference constraint mismatch",
                )?;
            }
            Constraint::ArrayElement { array, element } => {
                ty(m, *element)?;
                let t = d.signature.parameters.get(*array).ok_or_else(|| {
                    Diagnostic::new(ErrorKind::Intrinsic, "array constraint parameter index")
                })?;
                require(
                    matches!(ty(m, *t)?, Type::Resource { kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl | ResourceKind::ArrayVlPtx, arguments } if arguments.as_slice() == [*element]),
                    ErrorKind::Intrinsic,
                    "array element constraint mismatch",
                )?;
            }
        }
    }
    Ok(())
}
pub(super) fn check_intrinsic_call<'a>(
    m: &'a Module,
    f: &Function,
    defs: &Definitions,
    id: IntrinsicId,
    args: &[ValueId],
    non_returning: bool,
) -> Result<&'a Intrinsic> {
    let d = m
        .intrinsics
        .get(id.0)
        .ok_or_else(|| Diagnostic::new(ErrorKind::Intrinsic, "unregistered intrinsic"))?;
    require(
        d.targets.contains(&f.target),
        ErrorKind::Target,
        "intrinsic unavailable on target",
    )?;
    require(
        d.effects.non_returning == non_returning,
        ErrorKind::Intrinsic,
        "non-returning intrinsic must be a terminator",
    )?;
    check_arguments(defs, args, &d.signature.parameters)?;
    Ok(d)
}
