//! Loop state and results are ordinary values stored in backend slots, not Felis references.
use std::{cell::RefCell, collections::HashSet, rc::Rc};

use super::{LoweringState, lower_statement, pure::lower_pure_value, validate_value_against_type};
use crate::{
    Error, Result,
    effect::Value,
    ir::{
        ConditionExpr, F32Expr, I32Expr, I64Expr, LoweredProgram, Operation, StructFieldValue,
        StructValue, U8Expr,
    },
};
use neco_rs_parser::{LoopStatement, Term};

#[derive(Clone)]
pub(super) struct LoopContext {
    parameters: Vec<(Term, Value)>,
    result: Option<Value>,
}

pub(super) fn sync_slots(state: &mut LoweringState, program: &LoweredProgram) {
    state.next_array_slot = state.next_array_slot.max(
        program
            .arrays
            .iter()
            .map(|array| array.slot + 1)
            .max()
            .unwrap_or(0),
    );
    state.next_i32_slot = state.next_i32_slot.max(program.i32_slots);
    state.next_i64_slot = state.next_i64_slot.max(program.i64_slots);
    state.next_f32_slot = state.next_f32_slot.max(program.f32_slots);
    state.next_u8_slot = state.next_u8_slot.max(program.u8_slots);
    state.next_bool_slot = state.next_bool_slot.max(program.bool_slots);
}

pub(crate) fn publish_slots(state: &LoweringState, program: &mut LoweredProgram) {
    program.i32_slots = program.i32_slots.max(state.next_i32_slot);
    program.i64_slots = program.i64_slots.max(state.next_i64_slot);
    program.f32_slots = program.f32_slots.max(state.next_f32_slot);
    program.u8_slots = program.u8_slots.max(state.next_u8_slot);
    program.bool_slots = program.bool_slots.max(state.next_bool_slot);
}

/// Allocate a stable representation for a value. References and resource-bearing
/// aggregates need additional lifetime/representation support and are diagnosed.
pub(super) fn new_storage(
    value: &Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    sync_slots(state, program);
    let storage = match value {
        Value::CopyAdt { ty, value } => Value::CopyAdt { ty: ty.clone(), value: Box::new(new_storage(value, state, program)?) },
        Value::Rc { payload, .. } => Value::Rc { payload: payload.clone(), heap_slot: super::allocate_heap_slot(program) },
        Value::StaticBytes { .. } => Value::StaticBytes { slot: state.allocate_array(crate::ir::ArrayElementType::U8, crate::ir::ArrayKind::Dynamic, 0, program) },
        Value::Array { slot, element_type, kind } if state.owned_values => {
            let len=program.arrays.iter().find(|a|a.slot==*slot).unwrap().len;
            let slot=state.allocate_array(*element_type,*kind,len,program);
            Value::Array {slot,element_type:*element_type,kind:*kind}
        }
        Value::StoredAdt{ty,..} if state.owned_values => Value::StoredAdt{ty:ty.clone(),heap_slot:super::allocate_heap_slot(program)},
        Value::Unit => Value::Unit,
        Value::Tuple(values) => Value::Tuple(values.iter().map(|value| new_storage(value, state, program)).collect::<Result<_>>()?),
        Value::FileDescriptor(_) => Value::FileDescriptor(I32Expr::Local(state.allocate_i32_slot())),
        Value::I32(_) => Value::I32(I32Expr::Local(state.allocate_i32_slot())),
        Value::I64(_) => Value::I64(I64Expr::Local(state.allocate_i64_slot())),
        Value::F32(_) => Value::F32(F32Expr::Local(state.allocate_f32_slot())),
        Value::U8(_) => Value::U8(U8Expr::Local(state.allocate_u8_slot())),
        Value::Bool(_) => Value::Bool(ConditionExpr::Local(state.allocate_bool_slot())),
        Value::Struct(value) => {
            if !state.owned_values { validate_struct_layout(&value.type_name, &state.structs)?; }
            let mut fields = Vec::new();
            for field in &value.fields {
                fields.push(StructFieldValue {
                    name: field.name.clone(),
                    value: new_storage(&field.value, state, program)?,
                });
            }
            Value::Struct(StructValue { type_name: value.type_name.clone(), heap_slot: None, fields })
        }
        _ => return Err(Error::Unsupported("loop-carried values and results currently support only (), i32, i64, f32, u8, bool, tuples, and resource-free structs".to_string())),
    };
    publish_slots(state, program);
    Ok(storage)
}

pub(super) fn store(storage: &Value, value: Value, program: &mut LoweredProgram) -> Result<()> {
    let operation = match (storage, value) {
        (
            Value::CopyAdt { ty, value: target },
            Value::CopyAdt {
                ty: other,
                value: source,
            },
        ) if super::typecheck::same_type(ty, &other) => return store(target, *source, program),
        (
            Value::Rc {
                payload: a,
                heap_slot: dest,
            },
            Value::Rc {
                payload: b,
                heap_slot: source,
            },
        ) if super::typecheck::same_type(a, &b) => Operation::HeapSlotReplace {
            dest_heap_slot: *dest,
            source_heap_slot: source,
        },
        (Value::StaticBytes { slot: dest }, Value::StaticBytes { slot: source }) => {
            Operation::ArrayReplace {
                dest_slot: *dest,
                source_slot: source,
            }
        }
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
        ) if *a == b && *ak == bk => Operation::ArrayReplace {
            dest_slot: *dest,
            source_slot: source,
        },
        (
            Value::StoredAdt {
                ty,
                heap_slot: dest,
            },
            Value::StoredAdt {
                ty: other,
                heap_slot: source,
            },
        ) if super::typecheck::same_type(ty, &other) => Operation::HeapSlotReplace {
            dest_heap_slot: *dest,
            source_heap_slot: source,
        },
        (Value::Unit, Value::Unit) => return Ok(()),
        (Value::Tuple(target), Value::Tuple(source)) if target.len() == source.len() => {
            for (target, source) in target.iter().zip(source) {
                store(target, source, program)?;
            }
            return Ok(());
        }
        (Value::Struct(target), Value::Struct(source))
            if target.type_name == source.type_name
                && source.heap_slot.is_none()
                && target.fields.len() == source.fields.len() =>
        {
            for (target, source) in target.fields.iter().zip(source.fields) {
                if target.name != source.name {
                    return Err(Error::Unsupported(
                        "struct control-flow field mismatch".into(),
                    ));
                }
                store(&target.value, source.value, program)?;
            }
            return Ok(());
        }
        (Value::FileDescriptor(I32Expr::Local(slot)), Value::FileDescriptor(value))
        | (Value::I32(I32Expr::Local(slot)), Value::I32(value)) => {
            Operation::StoreI32 { slot: *slot, value }
        }
        (Value::I64(I64Expr::Local(slot)), Value::I64(value)) => {
            Operation::StoreI64 { slot: *slot, value }
        }
        (Value::F32(F32Expr::Local(slot)), Value::F32(value)) => {
            Operation::StoreF32 { slot: *slot, value }
        }
        (Value::U8(U8Expr::Local(slot)), Value::U8(value)) => {
            Operation::StoreU8 { slot: *slot, value }
        }
        (Value::Bool(ConditionExpr::Local(slot)), Value::Bool(condition)) => Operation::StoreBool {
            slot: *slot,
            condition,
        },
        _ => {
            return Err(Error::Unsupported(
                "all #break values must have the same loop result type".to_string(),
            ));
        }
    };
    program.operations.push(operation);
    Ok(())
}

fn snapshot(
    value: Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let storage = new_storage(&value, state, program)?;
    store(&storage, value, program)?;
    Ok(storage)
}

pub(super) fn lower_loop_value(
    loop_expr: &LoopStatement,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    super::reject_control_flow_block_tail(loop_expr.body.tail.as_deref(), "#loop")?;
    let mut names = HashSet::new();
    let mut parameters = Vec::new();
    // Do not bind any parameters until all initial values have been evaluated.
    for parameter in &loop_expr.parameters {
        if !names.insert(&parameter.binder.name) {
            return Err(Error::Unsupported(format!(
                "duplicate loop parameter `{}`",
                parameter.binder.name
            )));
        }
        let ty = super::pure::substitute_type_bindings(
            &parameter.binder.ty,
            &super::type_bindings_from_environment(&state.environment),
        );
        if !state.owned_values {
            validate_state_layout(&ty, &state.structs)?;
        }
        super::ensure_no_nested_io_effects(&parameter.initial, state)?;
        let value = lower_pure_value(&parameter.initial, state, program)?;
        validate_value_against_type(&value, &ty, program)?;
        let value = snapshot(value, state, program)?;
        parameters.push((ty, value));
    }
    let context = Rc::new(RefCell::new(LoopContext {
        parameters: parameters.clone(),
        result: None,
    }));
    let mut loop_state = state.child_scope();
    loop_state.loop_context = Some(context.clone());
    for (parameter, (_, value)) in loop_expr.parameters.iter().zip(parameters) {
        loop_state
            .environment
            .insert(parameter.binder.name.clone(), value);
    }
    let operation_start = program.operations.len();
    let mut terminated = false;
    for statement in &loop_expr.body.statements {
        if terminated {
            return Err(super::statements_after_termination_error(
                &program.operations,
            ));
        }
        terminated = lower_statement(statement, &mut loop_state, program)?;
    }
    if !loop_expr.parameters.is_empty() && !terminated {
        return Err(Error::Unsupported("loop with state parameters must end every path with #continue, #break, or a non-returning operation".to_string()));
    }
    let mut body_operations = program.operations.split_off(operation_start);
    let internal_functions = super::take_internal_functions(&mut body_operations);
    program.operations.extend(internal_functions);
    program.operations.push(Operation::Loop { body_operations });
    state.merge_allocations_from(&loop_state);
    publish_slots(state, program);
    // As in the existing unit-only loop, no break yields (). There is no implicit
    // coercion of a non-returning loop to an arbitrary expected type.
    Ok(context.borrow().result.clone().unwrap_or(Value::Unit))
}

pub(super) fn lower_break(
    term: Option<&Term>,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let context = state.loop_context.clone().ok_or_else(|| {
        Error::Unsupported("`#break` is only supported inside `#loop`".to_string())
    })?;
    let value = if let Some(term) = term {
        super::ensure_no_nested_io_effects(term, state)?;
        lower_pure_value(term, state, program)?
    } else {
        Value::Unit
    };
    let existing = context.borrow().result.clone();
    let storage = match existing {
        Some(storage) => storage,
        None => {
            let storage = new_storage(&value, state, program)?;
            context.borrow_mut().result = Some(storage.clone());
            storage
        }
    };
    store(&storage, value, program)?;
    program.operations.push(Operation::Break);
    Ok(true)
}

pub(super) fn lower_continue(
    arguments: &[Term],
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let context = state.loop_context.clone().ok_or_else(|| {
        Error::Unsupported("`#continue` is only supported inside `#loop`".to_string())
    })?;
    let parameters = context.borrow().parameters.clone();
    let arguments = super::normalize_numeric_literal_arguments(arguments);
    if parameters.len() != arguments.len() {
        return Err(Error::Unsupported(format!(
            "#continue requires {} state arguments, got {}",
            parameters.len(),
            arguments.len()
        )));
    }
    let mut values = Vec::new();
    for ((ty, _), argument) in parameters.iter().zip(&arguments) {
        super::ensure_no_nested_io_effects(argument, state)?;
        let value = lower_pure_value(argument, state, program)?;
        validate_value_against_type(&value, ty, program)?;
        // Materialize each argument now, before evaluating the following argument
        // or updating any parameter. This also preserves effect evaluation order.
        values.push(snapshot(value, state, program)?);
    }
    for ((_, storage), value) in parameters.iter().zip(values) {
        store(storage, value, program)?;
    }
    program.operations.push(Operation::Continue);
    Ok(true)
}

/// The same finite, resource-free layout boundary is used by both backends.
pub(super) fn validate_struct_layout(
    name: &str,
    structs: &std::collections::HashMap<String, super::declarations::StructSignature>,
) -> Result<()> {
    fn visit(
        name: &str,
        structs: &std::collections::HashMap<String, super::declarations::StructSignature>,
        active: &mut HashSet<String>,
    ) -> Result<()> {
        let invalid = |detail: &str| {
            Error::Unsupported(format!("struct control-flow type `{name}`: {detail}"))
        };
        let signature = structs
            .get(name)
            .ok_or_else(|| invalid("unresolved type"))?;
        if signature.is_rc {
            return Err(invalid("struct(rc) is not supported"));
        }
        if !active.insert(name.to_owned()) {
            return Err(invalid("cyclic value layout"));
        }
        for field in &signature.fields {
            let result = visit_type(&field.ty, structs, active);
            result.map_err(|error| {
                Error::Unsupported(format!("struct field `{name}.{}`: {error}", field.name))
            })?;
        }
        active.remove(name);
        Ok(())
    }
    fn visit_type(
        ty: &Term,
        structs: &std::collections::HashMap<String, super::declarations::StructSignature>,
        active: &mut HashSet<String>,
    ) -> Result<()> {
        match super::ungroup(ty) {
            Term::Unit => Ok(()),
            Term::Tuple(elements) => {
                for element in elements {
                    visit_type(element, structs, active)?;
                }
                Ok(())
            }
            Term::Path(path) if path.token_keyword_package.is_none() && path.segments.len() == 1 => {
                let name = &path.segments[0].lexeme;
                if matches!(name.as_str(), "i32" | "i64" | "f32" | "u8" | "bool") {
                    Ok(())
                } else {
                    visit(name, structs, active)
                }
            }
            _ => Err(Error::Unsupported("tuple/struct layout supports only unit, numeric scalars, bool, tuples, and resource-free structs".into())),
        }
    }
    visit(name, structs, &mut HashSet::new())
}

// Check declared state layouts before constructing their initial values, so a
// cyclic declaration is diagnosed without trying to materialize an infinite value.
pub(super) fn validate_state_layout(
    ty: &Term,
    structs: &std::collections::HashMap<String, super::declarations::StructSignature>,
) -> Result<()> {
    if let Term::Tuple(elements) = super::ungroup(ty) {
        for element in elements {
            validate_state_layout(element, structs)?;
        }
    }
    if let Term::Path(path) = super::ungroup(ty)
        && path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && structs.contains_key(&path.segments[0].lexeme)
    {
        validate_struct_layout(&path.segments[0].lexeme, structs)?;
    }
    Ok(())
}
