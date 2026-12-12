use crate::core_ir::*;
use std::collections::BTreeSet;

use super::{Diagnostic, ErrorKind, Result, require};

pub(super) fn ty(m: &Module, id: TypeId) -> Result<&Type> {
    m.types
        .get(id.0)
        .ok_or_else(|| Diagnostic::new(ErrorKind::Id, format!("unknown type {id:?}")))
}
pub(super) fn signature(m: &Module, s: &Signature) -> Result<()> {
    for t in s.parameters.iter().chain(std::iter::once(&s.result)) {
        ty(m, *t)?;
    }
    Ok(())
}
pub(crate) fn verify_types(m: &Module) -> Result<()> {
    // A view can only occur directly as a callback parameter or SSA value.
    // No heap/local storage or owning type can extend its dynamic lifetime.
    for t in &m.types {
        let embedded: Vec<TypeId> = match t {
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => fields.clone(),
            Type::Adt {
                arguments,
                variants,
                ..
            } => arguments
                .iter()
                .copied()
                .chain(variants.iter().flat_map(|v| v.fields.iter().copied()))
                .collect(),
            Type::OwnedAdt { payload, variants } => std::iter::once(*payload)
                .chain(variants.iter().flat_map(|v| v.fields.iter().copied()))
                .collect(),
            Type::Resource { arguments, .. } => arguments.clone(),
            Type::Ref { pointee, .. } => vec![*pointee],
            Type::LeakBox { payload }
            | Type::PayloadView { payload }
            | Type::ProcessAlias { payload } => vec![*payload],
            Type::RcAlternative { payload, handles } => std::iter::once(*payload)
                .chain(handles.iter().copied())
                .collect(),
            _ => vec![],
        };
        for id in embedded {
            require(
                ty(m, id)? != &Type::Never,
                ErrorKind::Type,
                "never has no runtime storage layout",
            )?;
            require(
                !matches!(ty(m, id)?, Type::PayloadView { .. }),
                ErrorKind::Type,
                "payload view cannot enter storage or another view",
            )?;
        }
    }

    let mut names = BTreeSet::new();
    for (i, t) in m.types.iter().enumerate() {
        require(
            !m.types[..i].contains(t),
            ErrorKind::Type,
            "duplicate structural type; use intern_type",
        )?;
        match t {
            Type::Tuple(fields) | Type::Struct { fields, .. } => {
                for field in fields {
                    ty(m, *field)?;
                }
                if let Type::Struct { name, .. } = t {
                    require(
                        !name.is_empty() && names.insert((name, Vec::new())),
                        ErrorKind::Type,
                        "duplicate or empty nominal struct name",
                    )?;
                }
            }
            Type::Adt {
                name,
                arguments,
                variants,
            } => {
                require(
                    !name.is_empty() && names.insert((name, arguments.clone())),
                    ErrorKind::Type,
                    "duplicate or empty nominal type identity",
                )?;
                require(
                    !variants.is_empty() && variants.len() <= i32::MAX as usize,
                    ErrorKind::Type,
                    "ADT requires representable variants",
                )?;
                for a in arguments {
                    ty(m, *a)?;
                }
                let mut variant_names = BTreeSet::new();
                for v in variants {
                    require(
                        !v.name.is_empty() && variant_names.insert(&v.name),
                        ErrorKind::Type,
                        "duplicate or empty variant name",
                    )?;
                    for field in &v.fields {
                        ty(m, *field)?;
                    }
                }
            }
            Type::OwnedAdt { payload, variants } => {
                let Type::Adt {
                    variants: original, ..
                } = ty(m, *payload)?
                else {
                    return Err(Diagnostic::new(
                        ErrorKind::Type,
                        "owning ADT graph requires nominal source ADT",
                    ));
                };
                require(
                    m.ownership(*payload) == Ownership::Linear
                        && original.len() == variants.len()
                        && original.iter().zip(variants).all(|(a, b)| {
                            a.name == b.name
                                && a.fields.len() == b.fields.len()
                                && a.fields
                                    .iter()
                                    .zip(&b.fields)
                                    .all(|(a, b)| m.source_identity(*a) == m.source_identity(*b))
                        }),
                    ErrorKind::Type,
                    "owning ADT graph must preserve variants and source field identities",
                )?;
            }
            Type::LeakBox { payload } => {
                ty(m, *payload)?;
                require(
                    crate::core_ir::intrinsics::copy_payload(m, *payload),
                    ErrorKind::Type,
                    "LeakBox payload must be Copy and contain no references",
                )?;
            }
            Type::PayloadView { payload } => {
                ty(m, *payload)?;
            }
            Type::ProcessShape { payload, fields } => {
                let original = match ty(m, *payload)? {
                    Type::Tuple(fields) | Type::Struct { fields, .. } => fields,
                    _ => {
                        return Err(Diagnostic::new(
                            ErrorKind::Type,
                            "process shape requires tuple or nominal struct",
                        ));
                    }
                };
                require(
                    original.len() == fields.len()
                        && original.iter().zip(fields).all(|(original, actual)| {
                            m.source_identity(*actual) == m.source_identity(*original)
                        }),
                    ErrorKind::Type,
                    "process shape must preserve each source field identity",
                )?;
                for field in fields {
                    ty(m, *field)?;
                }
            }
            Type::RcAlternative { payload, handles } => {
                require(
                    matches!(
                        ty(m, *payload)?,
                        Type::Resource {
                            kind: ResourceKind::Rc { .. },
                            ..
                        }
                    ),
                    ErrorKind::Type,
                    "Rc alternative source must be an ordinary Rc",
                )?;
                rc_type(m, *payload)?;
                require(
                    !handles.is_empty() && handles.len() <= (i32::MAX as usize) / 2,
                    ErrorKind::Type,
                    "Rc alternative needs representable cases",
                )?;
                let mut seen = BTreeSet::new();
                for handle in handles {
                    require(
                        matches!(
                            ty(m, *handle)?,
                            Type::Resource {
                                kind: ResourceKind::Rc { .. },
                                ..
                            }
                        ) && seen.insert(*handle)
                            && m.source_identity(*handle) == *payload,
                        ErrorKind::Type,
                        "Rc alternative cases must preserve nominal identity and exact Rc graphs",
                    )?;
                    rc_type(m, *handle)?;
                }
            }
            Type::ProcessAlias { payload } => {
                ty(m, *payload)?;
                require(
                    m.process_alias_supported(*payload),
                    ErrorKind::Type,
                    "process alias requires a supported owning resource graph",
                )?;
            }
            Type::Ref { pointee, .. } => {
                ty(m, *pointee)?;
            }
            Type::Resource { kind, arguments } => {
                for a in arguments {
                    ty(m, *a)?;
                }
                let valid = match kind {
                    ResourceKind::Array { .. }
                    | ResourceKind::ArrayVl
                    | ResourceKind::ArrayVlPtx
                    | ResourceKind::OwnedSlots => arguments.len() == 1,
                    ResourceKind::SharedView => {
                        arguments.len() == 1
                            && arguments.first().is_some_and(|t| {
                                matches!(m.types.get(t.0), Some(Type::I32 | Type::F32))
                            })
                    }
                    ResourceKind::DeviceView => {
                        arguments.len() == 1
                            && arguments.first().is_some_and(|t| {
                                matches!(
                                    m.types.get(t.0),
                                    Some(
                                        Type::I32
                                            | Type::I64
                                            | Type::U32
                                            | Type::U64
                                            | Type::F32
                                            | Type::U8
                                    )
                                )
                            })
                    }
                    ResourceKind::Adt { name } | ResourceKind::Rc { name } => !name.is_empty(),
                    _ => arguments.is_empty(),
                };
                require(valid, ErrorKind::Type, "resource type arguments/name")?;
            }
            _ => {}
        }
    }
    // Inline aggregate recursion has no finite value representation. References and
    // resource handles and linear ADT shells break the cycle.
    fn visit(m: &Module, i: usize, states: &mut [u8]) -> Result<()> {
        require(
            states[i] != 1,
            ErrorKind::Type,
            "recursive inline aggregate",
        )?;
        if states[i] == 2 {
            return Ok(());
        }
        states[i] = 1;
        let fields: Vec<TypeId> = match &m.types[i] {
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => fields.clone(),
            Type::Adt { variants, .. } if m.ownership(TypeId(i)) == Ownership::Copy => variants
                .iter()
                .flat_map(|v| v.fields.iter().copied())
                .collect(),
            _ => vec![],
        };
        for f in fields {
            visit(m, f.0, states)?;
        }
        states[i] = 2;
        Ok(())
    }
    let mut states = vec![0; m.types.len()];
    for i in 0..m.types.len() {
        visit(m, i, &mut states)?;
    }
    Ok(())
}
/// Shared target capability check for frontend declarations before body erasure.
pub fn verify_target_type(m: &Module, id: TypeId, target: Target) -> Result<()> {
    type_target(m, id, target, &mut BTreeSet::new())
}
pub(super) fn type_target(
    m: &Module,
    id: TypeId,
    target: Target,
    seen: &mut BTreeSet<TypeId>,
) -> Result<()> {
    if !seen.insert(id) {
        return Ok(());
    }
    match ty(m, id)? {
        Type::Never => require(
            target == Target::Cpu,
            ErrorKind::Target,
            "never function ABI is CPU-only",
        )?,
        Type::OwnedAdt { payload, variants } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "owning payload graph is CPU-only",
            )?;
            type_target(m, *payload, target, seen)?;
            for field in variants.iter().flat_map(|v| &v.fields) {
                type_target(m, *field, target, seen)?;
            }
        }
        Type::ProcessShape { payload, fields } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "process shape is CPU-only",
            )?;
            type_target(m, *payload, target, seen)?;
            for field in fields {
                type_target(m, *field, target, seen)?;
            }
        }
        Type::RcAlternative { payload, handles } => {
            for handle in handles {
                type_target(m, *handle, target, seen)?;
            }
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "Rc alternative is CPU-only",
            )?;
            type_target(m, *payload, target, seen)?;
        }
        Type::ProcessAlias { payload } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "process alias is CPU-only",
            )?;
            type_target(m, *payload, target, seen)?;
        }
        Type::PayloadView { payload } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "host payload view in PTX",
            )?;
            type_target(m, *payload, target, seen)?;
        }
        Type::LeakBox { payload } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "host LeakBox in PTX",
            )?;
            type_target(m, *payload, target, seen)?;
        }
        Type::Ref { pointee, space, .. } => {
            require(
                space.target() == target,
                ErrorKind::Target,
                "reference address space is incompatible with target",
            )?;
            type_target(m, *pointee, target, seen)?;
        }
        Type::Tuple(fields) | Type::Struct { fields, .. } => {
            for f in fields {
                type_target(m, *f, target, seen)?;
            }
        }
        Type::Adt {
            arguments,
            variants,
            ..
        } => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "nominal ADT in PTX",
            )?;
            for t in arguments
                .iter()
                .chain(variants.iter().flat_map(|v| &v.fields))
            {
                type_target(m, *t, target, seen)?;
            }
        }
        Type::StaticBytes | Type::FileDescriptor | Type::StandardDescriptor => {
            require(
                target == Target::Cpu,
                ErrorKind::Target,
                "static bytes in PTX",
            )?;
        }
        Type::Resource { kind, arguments } => {
            require(
                (target == Target::Cpu
                    && !matches!(kind, ResourceKind::DeviceView | ResourceKind::SharedView))
                    || (target == Target::Ptx
                        && matches!(kind, ResourceKind::DeviceView | ResourceKind::SharedView)),
                ErrorKind::Target,
                "host resource in PTX",
            )?;
            for a in arguments {
                type_target(m, *a, target, seen)?;
            }
        }
        _ => {}
    }
    Ok(())
}
pub fn rc_payload(m: &Module, id: TypeId, seen: &mut BTreeSet<TypeId>) -> bool {
    if !seen.insert(id) {
        return true;
    }
    match m.types.get(id.0) {
        Some(Type::Ref { .. } | Type::PayloadView { .. }) | None => false,
        Some(Type::RcAlternative { handles, .. }) => {
            handles.iter().all(|h| rc_payload(m, *h, seen))
        }
        Some(Type::ProcessAlias { payload }) => {
            m.process_alias_supported(*payload) && rc_payload(m, *payload, seen)
        }
        Some(Type::ProcessShape { fields, .. }) => fields.iter().all(|t| rc_payload(m, *t, seen)),
        Some(Type::Tuple(fields) | Type::Struct { fields, .. }) => {
            fields.iter().all(|t| rc_payload(m, *t, seen))
        }
        Some(Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }) => variants
            .iter()
            .all(|v| v.fields.iter().all(|t| rc_payload(m, *t, seen))),
        Some(Type::LeakBox { payload }) => crate::core_ir::intrinsics::copy_payload(m, *payload),
        Some(Type::Resource {
            kind: ResourceKind::Rc { .. },
            arguments,
        }) => arguments.len() == 1 && rc_payload(m, arguments[0], seen),
        Some(Type::Resource {
            kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
            arguments,
        }) => {
            arguments.len() == 1
                && matches!(
                    m.types.get(arguments[0].0),
                    Some(
                        Type::I32
                            | Type::I64
                            | Type::U32
                            | Type::U64
                            | Type::U8
                            | Type::F32
                            | Type::LeakBox { .. }
                    )
                )
        }
        Some(Type::Resource { .. }) => false,
        Some(_) => true,
    }
}
pub(super) fn rc_type(m: &Module, id: TypeId) -> Result<TypeId> {
    let id = match ty(m, id)? {
        Type::RcAlternative { handles, .. } => {
            let Some(first) = handles.first() else {
                return Err(Diagnostic::new(ErrorKind::Type, "empty Rc alternative"));
            };
            require(
                handles.iter().all(|h| {
                    matches!(
                        m.types.get(h.0),
                        Some(Type::Resource {
                            kind: ResourceKind::Rc { .. },
                            ..
                        })
                    )
                }),
                ErrorKind::Type,
                "Rc alternative cases must be ordinary Rc handles",
            )?;
            let payload = rc_type(m, *first)?;
            for handle in &handles[1..] {
                require(
                    rc_type(m, *handle)? == payload,
                    ErrorKind::Type,
                    "Rc read requires one exact payload ABI across alternatives",
                )?;
            }
            *first
        }
        _ => id,
    };
    let Type::Resource {
        kind: ResourceKind::Rc { name },
        arguments,
    } = ty(m, id)?
    else {
        return Err(Diagnostic::new(ErrorKind::Type, "expected Rc handle"));
    };
    require(
        !name.is_empty()
            && arguments.len() == 1
            && rc_payload(m, arguments[0], &mut BTreeSet::new()),
        ErrorKind::Type,
        "invalid Rc payload",
    )?;
    Ok(arguments[0])
}
