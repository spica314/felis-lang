//! Runtime storage for initialized aggregates. Ordinary ADTs are boxed only
//! when stored; their payload cells contain values or shared descriptor addresses.
use super::*;
use crate::ir::{
    ConstructorValue, F32Expr, I64Expr, StorageSlot, StructFieldValue, StructValue, U8Expr,
};
use neco_rs_parser::{MatchExpression, Pattern};

fn unsupported() -> Error {
    Error::Unsupported("owned aggregate storage supports only i32, i64, f32, u8, bool, supported ADTs and ordinary structs".into())
}

pub(super) fn nominal(ty: &Term) -> Result<(&str, Vec<Term>)> {
    match ungroup(ty) {
        Term::Path(p) if p.segments.len() == 1 => Ok((&p.segments[0].lexeme, vec![])),
        Term::Application { callee, arguments } => {
            let (name, _) = nominal(callee)?;
            Ok((name, normalize_numeric_literal_arguments(arguments)))
        }
        _ => Err(unsupported()),
    }
}

pub(super) fn fields(
    signature: &declarations::ConstructorSignature,
    ty: &Term,
) -> Result<Vec<Term>> {
    let (_, arguments) = nominal(ty)?;
    let mut arguments = arguments.into_iter();
    let mut bindings = HashMap::new();
    let mut fields = Vec::new();
    for parameter in &signature.parameters {
        if typecheck::is_type_universe_annotation(&parameter.ty) {
            let argument = arguments.next().ok_or_else(unsupported)?;
            if let Some(name) = &parameter.name {
                bindings.insert(name.clone(), argument);
            }
        } else {
            fields.push(substitute_type_bindings(&parameter.ty, &bindings));
        }
    }
    if arguments.next().is_some() {
        return Err(unsupported());
    }
    Ok(fields)
}

pub(super) fn validate_type(ty: &Term, state: &LoweringState, top: bool) -> Result<()> {
    fn visit(
        ty: &Term,
        state: &LoweringState,
        top: bool,
        seen: &mut HashSet<String>,
    ) -> Result<()> {
        match ungroup(ty) {
            Term::Unit if !top => return Ok(()),
            Term::Tuple(types) if !top => {
                for ty in types {
                    visit(ty, state, false, seen)?;
                }
                return Ok(());
            }
            _ => (),
        }
        if seen.len() > 128 {
            return Err(Error::Unsupported(
                "#alloca type nesting is too deep".into(),
            ));
        }
        let (name, _) = nominal(ty)?;
        if matches!(name, "i32" | "i64" | "f32" | "u8" | "bool") {
            return Ok(());
        }
        if matches!(name, "Array" | "ArrayVL") && !top {
            return Ok(());
        }
        if let Some(s) = state.structs.get(name) {
            if s.is_rc {
                return Err(unsupported());
            }
            if !seen.insert(format!("struct:{name}")) {
                return Err(unsupported());
            }
            fn field_type(
                ty: &Term,
                state: &LoweringState,
                seen: &mut HashSet<String>,
            ) -> Result<()> {
                match ungroup(ty) {
                    Term::Unit => Ok(()),
                    Term::Tuple(types) => {
                        for ty in types {
                            field_type(ty, state, seen)?;
                        }
                        Ok(())
                    }
                    _ => visit(ty, state, true, seen),
                }
            }
            for field in &s.fields {
                field_type(&field.ty, state, seen)?;
            }
            seen.remove(&format!("struct:{name}"));
            return Ok(());
        }
        let key = typecheck::render_term(ty);
        if !seen.insert(key.clone()) {
            return Ok(());
        }
        let signatures: Vec<_> = state
            .constructors
            .values()
            .filter(|s| s.type_name == name)
            .collect();
        if signatures.is_empty() {
            return Err(unsupported());
        }
        for signature in signatures {
            for field in fields(signature, ty)? {
                visit(&field, state, false, seen)?;
            }
        }
        seen.remove(&key);
        Ok(())
    }
    visit(ty, state, top, &mut HashSet::new())
}

// Native RC objects use compact integer/pointer fields. Preserve that ABI when
// it can describe every variant; otherwise materialize the ordinary value layout.
pub(super) fn uses_native_rc(ty: &Term, state: &LoweringState) -> bool {
    fn visit(ty: &Term, state: &LoweringState, seen: &mut HashSet<String>) -> bool {
        let Ok((name, _)) = nominal(ty) else {
            return false;
        };
        if matches!(name, "i32" | "i64") {
            return true;
        }
        let key = typecheck::render_term(ty);
        if seen.contains(&key) {
            return true;
        }
        if seen.len() > 128 {
            return false;
        }
        seen.insert(key);
        let signatures: Vec<_> = state
            .constructors
            .values()
            .filter(|s| s.type_name == name)
            .collect();
        !signatures.is_empty()
            && signatures.iter().all(|s| {
                s.is_rc
                    && fields(s, ty)
                        .is_ok_and(|fields| fields.iter().all(|f| visit(f, state, seen)))
            })
    }
    let Ok((name, _)) = nominal(ty) else {
        return false;
    };
    state
        .constructors
        .values()
        .any(|s| s.type_name == name && s.is_rc)
        && visit(ty, state, &mut HashSet::new())
}

pub(super) fn snapshot(
    value: Value,
    ty: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    loops::sync_slots(state, program);
    match value {
        Value::Tuple(values) => {
            let Term::Tuple(types) = ungroup(ty) else {
                return Err(unsupported());
            };
            Ok(Value::Tuple(
                values
                    .into_iter()
                    .zip(types)
                    .map(|(v, t)| snapshot(v, t, state, program))
                    .collect::<Result<_>>()?,
            ))
        }
        Value::StoredAdt { heap_slot, .. } => {
            let dest = allocate_heap_slot(program);
            program.operations.push(Operation::HeapSlotReplace {
                dest_heap_slot: dest,
                source_heap_slot: heap_slot,
            });
            Ok(Value::StoredAdt {
                ty: ty.clone(),
                heap_slot: dest,
            })
        }
        Value::Constructor(mut value) => {
            if let Some(actual) = &value.value_type {
                if !typecheck::same_type(actual, ty) {
                    return Err(Error::Unsupported(
                        "allocated ADT type arguments mismatch".into(),
                    ));
                }
            }
            if let Some(source_heap_slot) = value.heap_slot
                && uses_native_rc(ty, state)
            {
                let dest_heap_slot = allocate_heap_slot(program);
                program.operations.push(Operation::HeapSlotReplace {
                    dest_heap_slot,
                    source_heap_slot,
                });
                value.heap_slot = Some(dest_heap_slot);
                value.runtime_tag = true;
                value.fields.clear();
                Ok(Value::Constructor(value))
            } else {
                box_constructor(value, ty, state, program)
            }
        }
        Value::Struct(value) => {
            let mut out = Vec::new();
            let signature = state
                .structs
                .get(&value.type_name)
                .ok_or_else(unsupported)?
                .clone();
            for (field, declared) in value.fields.into_iter().zip(&signature.fields) {
                out.push(StructFieldValue {
                    name: field.name,
                    value: snapshot(field.value, &declared.ty, state, program)?,
                });
            }
            Ok(Value::Struct(StructValue {
                type_name: value.type_name,
                heap_slot: None,
                fields: out,
            }))
        }
        value => {
            let storage = loops::new_storage(&value, state, program)?;
            loops::store(&storage, value, program)?;
            Ok(storage)
        }
    }
}

pub(super) fn store(storage: &Value, value: Value, program: &mut LoweredProgram) -> Result<()> {
    if let Value::Array { slot, .. } = storage
        && program.arrays.iter().any(|a| a.slot == *slot && a.owned)
    {
        return loops::store(storage, value, program);
    }
    match (storage, value) {
        (
            Value::Array {
                slot: dest,
                element_type: a,
                kind: ak,
            },
            Value::Array {
                slot: source,
                element_type: b,
                kind: bk,
            },
        ) if *a == b && *ak == bk => {
            let dest = program
                .arrays
                .iter()
                .find(|a| a.slot == *dest)
                .and_then(|a| a.descriptor_alias)
                .ok_or_else(unsupported)?;
            program.operations.push(Operation::ArrayAlias {
                dest_heap_slot: dest,
                source_array: source,
            });
        }
        (Value::Tuple(dest), Value::Tuple(source)) if dest.len() == source.len() => {
            for (a, b) in dest.iter().zip(source) {
                store(a, b, program)?;
            }
        }
        (
            Value::StoredAdt {
                heap_slot: dest,
                ty,
            },
            Value::StoredAdt {
                heap_slot: source,
                ty: other,
            },
        ) if typecheck::same_type(ty, &other) => {
            program.operations.push(Operation::HeapSlotReplace {
                dest_heap_slot: *dest,
                source_heap_slot: source,
            });
        }
        (Value::Constructor(dest), Value::Constructor(source))
            if dest.type_name == source.type_name
                && match (&dest.value_type, &source.value_type) {
                    (Some(a), Some(b)) => typecheck::same_type(a, b),
                    (None, None) => true,
                    _ => false,
                } =>
        {
            program.operations.push(Operation::HeapSlotReplace {
                dest_heap_slot: dest.heap_slot.ok_or_else(unsupported)?,
                source_heap_slot: source.heap_slot.ok_or_else(unsupported)?,
            });
        }
        (Value::Struct(dest), Value::Struct(source)) if dest.type_name == source.type_name => {
            for (a, b) in dest.fields.iter().zip(source.fields) {
                store(&a.value, b.value, program)?;
            }
        }
        (dest, value) => loops::store(dest, value, program)?,
    }
    Ok(())
}

fn copy_value(
    value: Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if state.owned_values {
        let storage = loops::new_storage(&value, state, program)?;
        loops::store(&storage, value, program)?;
        return Ok(storage);
    }
    match value {
        Value::Array {
            slot,
            element_type,
            kind,
        } => {
            loops::sync_slots(state, program);
            let len = program
                .arrays
                .iter()
                .find(|a| a.slot == slot)
                .ok_or_else(unsupported)?
                .len;
            let alias = allocate_heap_slot(program);
            let dest = state.allocate_array(element_type, kind, len, program);
            program.arrays.last_mut().unwrap().descriptor_alias = Some(alias);
            program.operations.push(Operation::ArrayAlias {
                dest_heap_slot: alias,
                source_array: slot,
            });
            Ok(Value::Array {
                slot: dest,
                element_type,
                kind,
            })
        }
        Value::StoredAdt { ref ty, .. } => {
            let ty = ty.clone();
            snapshot(value, &ty, state, program)
        }
        Value::Constructor(ref c)
            if c.heap_slot.is_none()
                || c.value_type
                    .as_ref()
                    .is_some_and(|ty| !uses_native_rc(ty, state)) =>
        {
            let ty = c.value_type.clone().ok_or_else(unsupported)?;
            snapshot(value, &ty, state, program)
        }
        Value::Constructor(mut c) => {
            let dest = allocate_heap_slot(program);
            program.operations.push(Operation::HeapSlotReplace {
                dest_heap_slot: dest,
                source_heap_slot: c.heap_slot.unwrap(),
            });
            c.heap_slot = Some(dest);
            c.runtime_tag = true;
            c.fields.clear();
            Ok(Value::Constructor(c))
        }
        Value::Struct(mut s) => {
            for field in &mut s.fields {
                field.value = copy_value(field.value.clone(), state, program)?;
            }
            Ok(Value::Struct(s))
        }
        Value::Tuple(values) => Ok(Value::Tuple(
            values
                .into_iter()
                .map(|v| copy_value(v, state, program))
                .collect::<Result<_>>()?,
        )),
        value => {
            let dest = loops::new_storage(&value, state, program)?;
            loops::store(&dest, value, program)?;
            Ok(dest)
        }
    }
}

fn scalar_slot(value: &Value) -> Result<StorageSlot> {
    Ok(match value {
        Value::FileDescriptor(I32Expr::Local(n)) | Value::I32(I32Expr::Local(n)) => {
            StorageSlot::I32(*n)
        }
        Value::I64(I64Expr::Local(n)) => StorageSlot::I64(*n),
        Value::F32(F32Expr::Local(n)) => StorageSlot::F32(*n),
        Value::U8(U8Expr::Local(n)) => StorageSlot::U8(*n),
        Value::Bool(ConditionExpr::Local(n)) => StorageSlot::Bool(*n),
        Value::Rc { heap_slot, .. } | Value::StoredAdt { heap_slot, .. } => {
            StorageSlot::Heap(*heap_slot)
        }
        Value::Constructor(c) => StorageSlot::Heap(c.heap_slot.ok_or_else(unsupported)?),
        Value::Array { slot, .. } => StorageSlot::Array(*slot),
        _ => return Err(unsupported()),
    })
}

pub(super) fn box_constructor(
    value: ConstructorValue,
    ty: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let signature = state
        .constructors
        .get(&declarations::constructor_key(
            &value.type_name,
            &value.constructor_name,
        ))
        .ok_or_else(unsupported)?
        .clone();
    let types = fields(&signature, ty)?;
    let heap_slot = allocate_heap_slot(program);
    let cells = types.iter().map(|t| cell_count(t, state)).sum::<usize>();
    program.operations.push(Operation::Mmap {
        len: I32Expr::Literal(8 + 8 * cells as i32),
        result_slot: heap_slot,
    });
    program.operations.push(Operation::HeapStoreI32 {
        heap_slot,
        byte_offset: 0,
        value: I32Expr::Literal(signature.tag),
    });
    let mut offset = 8;
    for (value, ty) in value.fields.into_iter().zip(types) {
        save_field(value, &ty, heap_slot, offset, state, program)?;
        offset += 8 * cell_count(&ty, state) as i32;
    }
    Ok(Value::StoredAdt {
        ty: ty.clone(),
        heap_slot,
    })
}

pub(super) fn cell_count(ty: &Term, state: &LoweringState) -> usize {
    if super::copy_adt::supported(ty, state) {
        return cell_count(
            &super::copy_adt::layout(ty, state).expect("validated ADT layout"),
            state,
        );
    }
    if state.owned_values
        && nominal(ty)
            .is_ok_and(|(n, _)| matches!(n, "Array" | "ArrayVL" | "ArrayVLPTX" | "StaticBytes"))
    {
        return 2;
    }

    match ungroup(ty) {
        Term::Unit => 0,
        Term::Tuple(types) => types.iter().map(|ty| cell_count(ty, state)).sum(),
        _ => nominal(ty)
            .ok()
            .and_then(|(name, _)| state.structs.get(name))
            .map(|s| s.fields.iter().map(|f| cell_count(&f.ty, state)).sum())
            .unwrap_or(1),
    }
}

pub(super) fn save_field(
    value: Value,
    ty: &Term,
    heap: usize,
    mut offset: i32,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<()> {
    match value {
        Value::CopyAdt { ty, value } => save_field(
            *value,
            &super::copy_adt::layout(&ty, state)?,
            heap,
            offset,
            state,
            program,
        )?,
        Value::StaticBytes { slot } | Value::Array { slot, .. } if state.owned_values => {
            for delta in [0, 8] {
                program.operations.push(Operation::HeapStoreSlot {
                    heap_slot: heap,
                    byte_offset: offset + delta,
                    source: StorageSlot::ArrayField {
                        slot,
                        offset: delta,
                    },
                });
            }
        }
        Value::Unit => (),
        Value::Tuple(values) => {
            let Term::Tuple(types) = ungroup(ty) else {
                return Err(unsupported());
            };
            for (v, t) in values.into_iter().zip(types) {
                save_field(v, t, heap, offset, state, program)?;
                offset += 8 * cell_count(t, state) as i32;
            }
        }
        Value::Struct(value) => {
            let signature = state
                .structs
                .get(&value.type_name)
                .ok_or_else(unsupported)?
                .clone();
            for (value, field) in value.fields.into_iter().zip(signature.fields) {
                save_field(value.value, &field.ty, heap, offset, state, program)?;
                offset += 8 * cell_count(&field.ty, state) as i32;
            }
        }
        value => {
            let value = if matches!(value, Value::Array { .. }) {
                value
            } else {
                snapshot(value, ty, state, program)?
            };
            program.operations.push(Operation::HeapStoreSlot {
                heap_slot: heap,
                byte_offset: offset,
                source: scalar_slot(&value)?,
            });
        }
    }
    Ok(())
}

pub(super) fn load_field(
    ty: &Term,
    heap_slot: usize,
    byte_offset: i32,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if super::copy_adt::supported(ty, state) {
        let value = load_field(
            &super::copy_adt::layout(ty, state)?,
            heap_slot,
            byte_offset,
            state,
            program,
        )?;
        return Ok(Value::CopyAdt {
            ty: ty.clone(),
            value: Box::new(value),
        });
    }
    if let Some(payload) = super::owned_rc::payload_type(ty) {
        let slot = allocate_heap_slot(program);
        program.operations.push(Operation::HeapLoadSlot {
            heap_slot,
            byte_offset,
            dest: StorageSlot::Heap(slot),
        });
        return Ok(Value::Rc {
            payload: payload.clone(),
            heap_slot: slot,
        });
    }
    if matches!(ungroup(ty), Term::Unit) {
        return Ok(Value::Unit);
    }
    if let Term::Tuple(types) = ungroup(ty) {
        let mut offset = byte_offset;
        let mut values = Vec::new();
        for ty in types {
            values.push(load_field(ty, heap_slot, offset, state, program)?);
            offset += 8 * cell_count(ty, state) as i32;
        }
        return Ok(Value::Tuple(values));
    }
    let (name, _) = nominal(ty)?;
    if name == "StaticBytes" && state.owned_values {
        loops::sync_slots(state, program);
        let slot = state.allocate_array(
            crate::ir::ArrayElementType::U8,
            crate::ir::ArrayKind::Dynamic,
            0,
            program,
        );
        for delta in [0, 8] {
            program.operations.push(Operation::HeapLoadSlot {
                heap_slot,
                byte_offset: byte_offset + delta,
                dest: StorageSlot::ArrayField {
                    slot,
                    offset: delta,
                },
            });
        }
        return Ok(Value::StaticBytes { slot });
    }
    if let Some(signature) = state.structs.get(name).cloned() {
        let mut fields = Vec::new();
        let mut offset = byte_offset;
        for field in signature.fields {
            fields.push(StructFieldValue {
                name: field.name,
                value: load_field(&field.ty, heap_slot, offset, state, program)?,
            });
            offset += 8 * cell_count(&field.ty, state) as i32;
        }
        return Ok(Value::Struct(StructValue {
            type_name: name.into(),
            heap_slot: None,
            fields,
        }));
    }
    let literal = match name {
        "FileDescriptor" => Some(Value::FileDescriptor(I32Expr::Literal(0))),
        "i32" => Some(Value::I32(I32Expr::Literal(0))),
        "i64" => Some(Value::I64(I64Expr::Literal(0))),
        "f32" => Some(Value::F32(F32Expr::LiteralBits(0))),
        "u8" => Some(Value::U8(U8Expr::Literal(0))),
        "bool" => Some(Value::Bool(ConditionExpr::Literal(false))),
        _ => None,
    };
    let (value, slot) = if let Some(literal) = literal {
        let storage = loops::new_storage(&literal, state, program)?;
        let slot = scalar_slot(&storage)?;
        (storage, slot)
    } else if matches!(name, "Array" | "ArrayVL" | "ArrayVLPTX") {
        let (element, kind, len) = if state.owned_values {
            super::owned::array_type(ty, state)?.ok_or_else(unsupported)?
        } else if let Some((element, len)) = typecheck::parse_array_type_annotation(ty)? {
            (element, crate::ir::ArrayKind::Fixed, len)
        } else if let Some(element) = typecheck::parse_slice_type_annotation(ty)? {
            (element, crate::ir::ArrayKind::Dynamic, 0)
        } else {
            return Err(unsupported());
        };
        loops::sync_slots(state, program);
        let slot = state.allocate_array(element, kind, len, program);
        if state.owned_values {
            for delta in [0, 8] {
                program.operations.push(Operation::HeapLoadSlot {
                    heap_slot,
                    byte_offset: byte_offset + delta,
                    dest: StorageSlot::ArrayField {
                        slot,
                        offset: delta,
                    },
                });
            }
            return Ok(Value::Array {
                slot,
                element_type: element,
                kind,
            });
        }
        let alias = allocate_heap_slot(program);
        program.arrays.last_mut().unwrap().descriptor_alias = Some(alias);
        (
            Value::Array {
                slot,
                element_type: element,
                kind,
            },
            StorageSlot::Heap(alias),
        )
    } else {
        let slot = allocate_heap_slot(program);
        let rc = uses_native_rc(ty, state);
        let value = if rc {
            Value::Constructor(ConstructorValue {
                value_type: Some(ty.clone()),
                type_name: name.into(),
                constructor_name: String::new(),
                heap_slot: Some(slot),
                runtime_tag: true,
                fields: vec![],
            })
        } else {
            Value::StoredAdt {
                ty: ty.clone(),
                heap_slot: slot,
            }
        };
        (value, StorageSlot::Heap(slot))
    };
    program.operations.push(Operation::HeapLoadSlot {
        heap_slot,
        byte_offset,
        dest: slot,
    });
    Ok(value)
}

pub(super) fn lower_match(
    expr: &MatchExpression,
    ty: &Term,
    heap_slot: usize,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let (type_name, _) = nominal(ty)?;
    let mut arms = Vec::new();
    let mut result: Option<Value> = None;
    let mut storage_state = state.child_scope();
    for arm in &expr.arms {
        let Pattern::Constructor { path, subpatterns } = &arm.pattern else {
            return Err(Error::Unsupported(
                "runtime ADT match requires constructor arms".into(),
            ));
        };
        let signature = pure::lower_constructor_value(path, &state.constructors)?;
        if signature.type_name != type_name {
            return Err(Error::Unsupported("runtime ADT match type mismatch".into()));
        }
        let types = fields(&signature, ty)?;
        let start = program.operations.len();
        let mut scoped = state.child_scope();
        let mut field_index = 0;
        let mut offset = 8;
        if subpatterns.len() != signature.parameters.len() {
            return Err(unsupported());
        }
        for (parameter, pattern) in signature.parameters.iter().zip(subpatterns) {
            if typecheck::is_type_universe_annotation(&parameter.ty) {
                if !matches!(pattern, Pattern::Wildcard) {
                    return Err(unsupported());
                }
                continue;
            }
            let value = load_field(&types[field_index], heap_slot, offset, &mut scoped, program)?;
            offset += 8 * cell_count(&types[field_index], &scoped) as i32;
            field_index += 1;
            match pattern {
                Pattern::Wildcard => (),
                Pattern::Bind(name) => {
                    scoped.environment.insert(name.clone(), value);
                }
                _ => {
                    return Err(Error::Unsupported(
                        "nested runtime ADT patterns are not supported".into(),
                    ));
                }
            }
        }
        if state.owned_values {
            program.operations.push(Operation::OwnedHeapFree {
                heap_slot,
                len: offset,
            });
        }
        let value = lower_pure_value(&arm.result, &scoped, program)?;
        let value = copy_value(value, &mut storage_state, program)?;
        if let Some(target) = &result {
            store(target, value, program)?;
        } else {
            result = Some(value);
        }
        let mut operations = program.operations.split_off(start);
        let functions = pure::take_internal_functions(&mut operations);
        program.operations.extend(functions);
        arms.push((signature.tag, operations));
    }
    let mut otherwise = vec![Operation::Exit(crate::ir::ExitCodeExpr::I32(
        I32Expr::Literal(101),
    ))];
    for (tag, operations) in arms.into_iter().rev() {
        otherwise = vec![Operation::If {
            condition: ConditionExpr::I32 {
                kind: crate::ir::ComparisonKind::Eq,
                lhs: I32Expr::HeapLoadI32 {
                    heap_slot,
                    byte_offset: 0,
                },
                rhs: I32Expr::Literal(tag),
            },
            then_operations: operations,
            else_operations: otherwise,
        }];
    }
    program.operations.extend(otherwise);
    result.ok_or_else(unsupported)
}
