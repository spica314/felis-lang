//! PTX-only contracts for global and CTA-local capabilities and collectives.
use super::*;

pub fn special_register(name: &str) -> Option<String> {
    if name == "lane_id" {
        return Some("%laneid".into());
    }
    let (prefix, axis) = name.split_once('_')?;
    (matches!(prefix, "tid" | "ntid" | "ctaid") && matches!(axis, "x" | "y" | "z"))
        .then(|| format!("%{prefix}.{axis}"))
}
pub fn thread_index(name: &str) -> bool {
    name == "warp_index" || special_register(name).is_some()
}
pub fn ldmatrix_count(name: &str) -> Option<usize> {
    match name {
        "shared_ldmatrix_x2" => Some(2),
        "shared_ldmatrix_x4" => Some(4),
        _ => None,
    }
}
pub(crate) fn warp_collective(name: &str) -> bool {
    matches!(name, "mma_bf16" | "mma_f16" | "warp_shuffle_xor_f32")
        || ldmatrix_count(name).is_some()
}
pub fn block_collective(name: &str) -> bool {
    matches!(name, "block_barrier" | "block_barrier_wait_async")
}
fn collective(name: Option<&str>) -> bool {
    name.is_some_and(|name| block_collective(name) || warp_collective(name))
}
pub fn declaration(
    name: &str,
    parameters: Vec<TypeId>,
    result: TypeId,
) -> Result<Intrinsic, String> {
    if !thread_index(name)
        && ldmatrix_count(name).is_none()
        && !matches!(
            name,
            "device_get"
                | "device_get_streaming"
                | "device_set"
                | "mma_bf16"
                | "mma_f16"
                | "pack_f16x2"
                | "unpack_f16_low"
                | "warp_shuffle_xor_f32"
                | "shared_i32"
                | "shared_f32"
                | "shared_get"
                | "shared_set"
                | "copy_to_shared_v4"
                | "copy_to_shared_v4_async"
                | "copy_to_shared_v4_async_ca"
                | "device_get_v2"
                | "device_get_v4"
                | "device_set_v2"
                | "device_set_v4"
                | "exp2_approx_f32"
                | "div_approx_f32"
                | "max_f32"
                | "shared_end"
                | "block_barrier"
                | "block_barrier_wait_async"
        )
    {
        return Err(format!("unknown PTX intrinsic {name}"));
    }
    Ok(Intrinsic {
        namespace: Namespace::Ptx,
        name: format!("{name}:{parameters:?}:{result:?}"),
        signature: Signature { parameters, result },
        targets: vec![Target::Ptx],
        effects: Effects {
            external: ldmatrix_count(name).is_some()
                || matches!(
                    name,
                    "mma_bf16"
                        | "mma_f16"
                        | "warp_shuffle_xor_f32"
                        | "block_barrier"
                        | "block_barrier_wait_async"
                        | "shared_i32"
                        | "shared_f32"
                        | "shared_end"
                ),
            reads_memory: ldmatrix_count(name).is_some()
                || matches!(
                    name,
                    "device_get"
                        | "device_get_streaming"
                        | "device_get_v2"
                        | "device_get_v4"
                        | "shared_get"
                        | "copy_to_shared_v4"
                        | "copy_to_shared_v4_async"
                        | "copy_to_shared_v4_async_ca"
                        | "block_barrier"
                        | "block_barrier_wait_async"
                ),
            writes_memory: matches!(
                name,
                "device_set"
                    | "device_set_v2"
                    | "device_set_v4"
                    | "shared_set"
                    | "copy_to_shared_v4"
                    | "copy_to_shared_v4_async"
                    | "copy_to_shared_v4_async_ca"
                    | "block_barrier"
                    | "block_barrier_wait_async"
            ),
            may_trap: matches!(
                name,
                "device_get"
                    | "device_get_streaming"
                    | "device_set"
                    | "device_get_v2"
                    | "device_get_v4"
                    | "device_set_v2"
                    | "device_set_v4"
                    | "copy_to_shared_v4"
                    | "copy_to_shared_v4_async"
                    | "copy_to_shared_v4_async_ca"
            ),
            ..Effects::default()
        },
        constraints: vec![],
    })
}
pub fn decode<'a>(m: &Module, d: &'a Intrinsic) -> Option<&'a str> {
    let name = d.name.split(':').next()?;
    let p = &d.signature.parameters;
    let r = d.signature.result;
    if d.namespace != Namespace::Ptx || d.targets != [Target::Ptx] || !d.constraints.is_empty() {
        return None;
    }
    let canonical = declaration(name, p.clone(), r).ok()?;
    if canonical.name != d.name || canonical.effects != d.effects {
        return None;
    }
    if thread_index(name) {
        return (p.is_empty() && m.types.get(r.0) == Some(&Type::I32)).then_some(name);
    }
    if name == "warp_shuffle_xor_f32" {
        return (p.len() == 2
            && m.types.get(p[0].0) == Some(&Type::F32)
            && m.types.get(p[1].0) == Some(&Type::I32)
            && m.types.get(r.0) == Some(&Type::F32))
        .then_some(name);
    }
    if block_collective(name) {
        return (p.len() == 1
            && m.types.get(p[0].0) == Some(&Type::Unit)
            && m.types.get(r.0) == Some(&Type::Unit))
        .then_some(name);
    }
    if matches!(name, "shared_i32" | "shared_f32") {
        let element = if name == "shared_i32" {
            Type::I32
        } else {
            Type::F32
        };
        return (p.len() == 1 && m.types.get(p[0].0) == Some(&Type::I32)
            && matches!(m.types.get(r.0), Some(Type::Resource { kind: ResourceKind::SharedView, arguments }) if arguments.len() == 1 && m.types.get(arguments[0].0) == Some(&element))).then_some(name);
    }
    if name == "shared_end" {
        return (p.len() == 1
            && m.types.get(r.0) == Some(&Type::Unit)
            && matches!(
                m.types.get(p[0].0),
                Some(Type::Resource {
                    kind: ResourceKind::SharedView,
                    ..
                })
            ))
        .then_some(name);
    }
    if name == "pack_f16x2" {
        return (p.len() == 2
            && p.iter().all(|ty| m.types.get(ty.0) == Some(&Type::F32))
            && m.types.get(r.0) == Some(&Type::U32))
        .then_some(name);
    }
    if matches!(name, "exp2_approx_f32" | "div_approx_f32" | "max_f32") {
        let arity = if name == "exp2_approx_f32" { 1 } else { 2 };
        return (p.len() == arity
            && p.iter().all(|ty| m.types.get(ty.0) == Some(&Type::F32))
            && m.types.get(r.0) == Some(&Type::F32))
        .then_some(name);
    }
    if name == "unpack_f16_low" {
        return (p.len() == 1
            && m.types.get(p[0].0) == Some(&Type::U32)
            && m.types.get(r.0) == Some(&Type::F32))
        .then_some(name);
    }
    if let Some(count) = ldmatrix_count(name) {
        if p.len() != 2
            || m.types.get(p[1].0) != Some(&Type::I32)
            || !matches!(m.types.get(p[0].0),
                Some(Type::Resource { kind: ResourceKind::SharedView, arguments })
                if matches!(arguments.as_slice(), [element]
                    if matches!(m.types.get(element.0), Some(Type::I32 | Type::F32))))
        {
            return None;
        }
        let Some(Type::Tuple(parts)) = m.types.get(r.0) else {
            return None;
        };
        return (parts.len() == 2 && parts[0] == p[0]
            && matches!(m.types.get(parts[1].0), Some(Type::Tuple(words))
                if words.len() == count && words.iter().all(|word| m.types.get(word.0) == Some(&Type::U32))))
        .then_some(name);
    }
    if matches!(name, "mma_bf16" | "mma_f16") {
        let tuple = |ty: TypeId, element: Type, count: usize| matches!(m.types.get(ty.0), Some(Type::Tuple(xs)) if xs.len() == count && xs.iter().all(|x| m.types.get(x.0) == Some(&element)));
        return (p.len() == 3
            && tuple(p[0], Type::U32, 4)
            && tuple(p[1], Type::U32, 2)
            && tuple(p[2], Type::F32, 4)
            && tuple(r, Type::F32, 4))
        .then_some(name);
    }
    if matches!(
        name,
        "copy_to_shared_v4" | "copy_to_shared_v4_async" | "copy_to_shared_v4_async_ca"
    ) {
        let view = |ty: TypeId, expected| {
            matches!(m.types.get(ty.0), Some(Type::Resource { kind, arguments })
                if *kind == expected && matches!(arguments.as_slice(), [element]
                    if matches!(m.types.get(element.0), Some(Type::I32 | Type::U32 | Type::F32))))
        };
        return (p.len() == 4
            && view(p[0], ResourceKind::DeviceView)
            && view(p[2], ResourceKind::SharedView)
            && m.types.get(p[1].0) == Some(&Type::I32)
            && m.types.get(p[3].0) == Some(&Type::I32)
            && m.types.get(r.0) == Some(&Type::Tuple(vec![p[0], p[2]])))
        .then_some(name);
    }
    let Type::Resource { kind, arguments } = m.types.get(p.first()?.0)? else {
        return None;
    };
    if *kind
        != if name.starts_with("shared_") {
            ResourceKind::SharedView
        } else {
            ResourceKind::DeviceView
        }
    {
        return None;
    }
    let [element] = arguments.as_slice() else {
        return None;
    };
    if !matches!(
        m.types.get(element.0),
        Some(Type::I32 | Type::I64 | Type::U32 | Type::U64 | Type::F32 | Type::U8)
    ) || m.types.get(p.get(1)?.0) != Some(&Type::I32)
    {
        return None;
    }
    if matches!(
        name,
        "device_get_v2" | "device_set_v2" | "device_get_v4" | "device_set_v4"
    ) {
        let width = if name.ends_with("_v2") { 2 } else { 4 };
        if !matches!(
            m.types.get(element.0),
            Some(Type::I32 | Type::U32 | Type::F32)
        ) {
            return None;
        }
        let vector = |ty: TypeId| {
            matches!(m.types.get(ty.0), Some(Type::Tuple(words))
            if words.len() == width && words.iter().all(|word| word == element))
        };
        return if name.starts_with("device_get_") {
            (p.len() == 2
                && matches!(m.types.get(r.0), Some(Type::Tuple(fields))
                if fields.len() == 2 && fields[0] == p[0] && vector(fields[1])))
            .then_some(name)
        } else {
            (p.len() == 3 && vector(p[2]) && r == p[0]).then_some(name)
        };
    }
    match name {
        "device_get" | "device_get_streaming" | "shared_get"
            if p.len() == 2 && m.types.get(r.0) == Some(&Type::Tuple(vec![p[0], *element])) =>
        {
            Some(name)
        }
        "device_set" | "shared_set" if p.len() == 3 && p[2] == *element && r == p[0] => Some(name),
        _ => None,
    }
}

mod uniform;

/// Validate each call context, then repeat on the inlined CFG before emission.
pub fn collective_control_error(m: &Module, entry: FunctionId) -> Option<Origin> {
    uniform::check(m, entry)
}

/// Static storage identity is the declaration instruction, never a runtime call.
/// Restrict declarations to the entry block of a root kernel. Helpers may use
/// passed capabilities but cannot declare storage, even at a single call site.
pub(crate) fn shared_storage_error(m: &Module, entry: FunctionId) -> Option<Origin> {
    let f = &m.functions[entry.0];
    if !f.blocks.iter().flat_map(|b| &b.instructions).any(|i| {
        matches!(&i.operation, Operation::Intrinsic { intrinsic, .. }
            if matches!(decode(m, &m.intrinsics[intrinsic.0]), Some("shared_i32" | "shared_f32")))
    }) {
        return None;
    }
    let called = m
        .functions
        .iter()
        .flat_map(|f| &f.blocks)
        .flat_map(|b| &b.instructions)
        .any(|i| matches!(i.operation, Operation::Call { function, .. } if function == entry));
    // The structural CFG verifier forbids edges back to entry.
    let mut bytes = 0u32;
    for (block, b) in f.blocks.iter().enumerate() {
        for i in &b.instructions {
            if let Operation::Intrinsic {
                intrinsic,
                arguments,
            } = &i.operation
                && matches!(
                    decode(m, &m.intrinsics[intrinsic.0]),
                    Some("shared_i32" | "shared_f32")
                )
            {
                if called || block != f.entry.index {
                    return Some(i.origin.clone());
                }
                let length = f.blocks[f.entry.index]
                    .instructions
                    .iter()
                    .find_map(|d| (d.result.id == arguments[0]).then_some(&d.operation));
                let Some(Operation::Constant(k)) = length else {
                    return Some(i.origin.clone());
                };
                let Constant::I32(n) = m.constants[k.0] else {
                    return Some(i.origin.clone());
                };
                let Some(size) = u32::try_from(n)
                    .ok()
                    .filter(|n| *n > 0)
                    .and_then(|n| n.checked_mul(4))
                else {
                    return Some(i.origin.clone());
                };
                let Some(total) = bytes
                    .checked_next_multiple_of(16)
                    .and_then(|offset| offset.checked_add(size))
                else {
                    return Some(i.origin.clone());
                };
                bytes = total;
            }
        }
    }
    None
}
