//! Explicit immutable RC. No retain/release is inserted for a source-level move.
use super::{LoweringState, aggregate_storage as storage, loops, pure, typecheck};
use crate::{Error, Result, effect::Value, ir::*};
use neco_rs_parser::Term;

pub(super) fn payload_type(ty: &Term) -> Option<&Term> {
    let Term::Application { callee, arguments } = super::ungroup(ty) else {
        return None;
    };
    let Term::Path(p) = super::ungroup(callee) else {
        return None;
    };
    (p.segments.len() == 1 && p.segments[0].lexeme == "Rc" && arguments.len() == 1)
        .then(|| &arguments[0])
}
fn error() -> Error {
    Error::Unsupported("invalid explicit RC operation".into())
}
fn snapshot(
    value: Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let target = loops::new_storage(&value, state, program)?;
    loops::store(&target, value, program)?;
    Ok(target)
}
pub(super) fn lower(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    if !state.owned_values {
        return Ok(None);
    }
    let Term::Application { callee, arguments } = super::ungroup(term) else {
        return Ok(None);
    };
    let Term::Path(path) = super::ungroup(callee) else {
        return Ok(None);
    };
    if path.segments.len() != 1 {
        return Ok(None);
    }
    let name = &path.segments[0].lexeme;
    if state.statement_functions.contains_key(name) {
        return Ok(None);
    }
    let id = state.resolve_builtin_alias(name);
    if !matches!(id, "rc_new" | "rc_share" | "rc_read" | "rc_release")
        && !id.starts_with("rc_read:")
    {
        return Ok(None);
    }
    let arguments = super::normalize_numeric_literal_arguments(arguments);
    let mut scoped = state.child_scope();
    if id == "rc_new" {
        let [ty, source] = arguments.as_slice() else {
            return Err(error());
        };
        let ty = pure::substitute_type_bindings(
            ty,
            &super::type_bindings_from_environment(&state.environment),
        );
        let value = pure::lower_pure_value(source, state, program)?;
        let slot = super::allocate_heap_slot(program);
        program.operations.push(Operation::Mmap {
            len: I32Expr::Literal(8 + 8 * storage::cell_count(&ty, state) as i32),
            result_slot: slot,
        });
        program.operations.push(Operation::HeapStoreI32 {
            heap_slot: slot,
            byte_offset: 0,
            value: I32Expr::Literal(1),
        });
        storage::save_field(value, &ty, slot, 8, &mut scoped, program)?;
        return Ok(Some(Value::Rc {
            payload: ty,
            heap_slot: slot,
        }));
    }
    let source = arguments.last().ok_or_else(error)?;
    let owner = pure::lower_pure_value(source, state, program)?;
    let Value::Rc { payload, heap_slot } = &owner else {
        return Err(error());
    };
    let value = match id {
        "rc_share" => {
            program.operations.push(Operation::RcRetainChecked {
                heap_slot: *heap_slot,
            });
            Value::Tuple(vec![
                snapshot(owner.clone(), &mut scoped, program)?,
                snapshot(owner, &mut scoped, program)?,
            ])
        }
        "rc_release" => {
            release(*heap_slot, payload, &mut scoped, program)?;
            Value::Unit
        }
        _ => {
            let value = storage::load_field(payload, *heap_slot, 8, &mut scoped, program)?;
            let value = transform(value, payload, true, &mut scoped, program)?;
            Value::Tuple(vec![owner, value])
        }
    };
    Ok(Some(value))
}
fn exists(name: &str, program: &LoweredProgram) -> bool {
    program
        .operations
        .iter()
        .any(|op| matches!(op, Operation::InternalFunction { name: n, .. } if n == name))
}
fn finish(
    index: usize,
    start: usize,
    name: String,
    parameters: Vec<InternalAbiValue>,
    program: &mut LoweredProgram,
) {
    let mut body_operations = program.operations.split_off(start);
    let functions = pure::take_internal_functions(&mut body_operations);
    program.operations.extend(functions);
    program.operations[index] = Operation::InternalFunction {
        name,
        parameters,
        body_operations,
    };
}
fn release(
    slot: usize,
    payload: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<()> {
    let name = format!("@owned:release:{}", typecheck::render_term(payload));
    if !exists(&name, program) {
        let parameter = super::allocate_heap_slot(program);
        let index = program.operations.len();
        program.operations.push(Operation::InternalFunction {
            name: name.clone(),
            parameters: vec![],
            body_operations: vec![],
        });
        let start = program.operations.len();
        program.operations.push(Operation::HeapAddI32 {
            heap_slot: parameter,
            byte_offset: 0,
            value: -1,
        });
        let body_start = program.operations.len();
        let value = storage::load_field(payload, parameter, 8, state, program)?;
        transform(value, payload, false, state, program)?;
        program.operations.push(Operation::OwnedHeapFree {
            heap_slot: parameter,
            len: 8 + 8 * storage::cell_count(payload, state) as i32,
        });
        let mut then_operations = program.operations.split_off(body_start);
        let functions = pure::take_internal_functions(&mut then_operations);
        program.operations.extend(functions);
        program.operations.push(Operation::If {
            condition: ConditionExpr::I32 {
                kind: ComparisonKind::Eq,
                lhs: I32Expr::HeapLoadI32 {
                    heap_slot: parameter,
                    byte_offset: 0,
                },
                rhs: I32Expr::Literal(0),
            },
            then_operations,
            else_operations: vec![],
        });
        program
            .operations
            .push(Operation::ReturnInternal { value: None });
        finish(
            index,
            start,
            name.clone(),
            vec![InternalAbiValue::HeapPtr(parameter)],
            program,
        );
    }
    program.operations.push(Operation::CallInternal {
        name,
        arguments: vec![InternalCallArgument::HeapPtr(slot)],
        result: None,
    });
    Ok(())
}
// Clone creates a new ordinary payload value and explicitly retains child Rc
// handles. Drop destroys ordinary boxes and releases child handles recursively.
fn transform(
    value: Value,
    ty: &Term,
    clone: bool,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    match value {
        Value::Rc {
            ref payload,
            heap_slot,
        } => {
            if clone {
                program
                    .operations
                    .push(Operation::RcRetainChecked { heap_slot });
                snapshot(value, state, program)
            } else {
                release(heap_slot, payload, state, program)?;
                Ok(Value::Unit)
            }
        }
        Value::Tuple(values) => {
            let Term::Tuple(types) = super::ungroup(ty) else {
                return Err(error());
            };
            let mut out = Vec::new();
            for (v, t) in values.into_iter().zip(types) {
                out.push(transform(v, t, clone, state, program)?);
            }
            Ok(if clone {
                Value::Tuple(out)
            } else {
                Value::Unit
            })
        }
        Value::Struct(mut s) => {
            let types = state
                .structs
                .get(&s.type_name)
                .ok_or_else(error)?
                .fields
                .clone();
            for (v, t) in s.fields.iter_mut().zip(types) {
                v.value = transform(v.value.clone(), &t.ty, clone, state, program)?;
            }
            Ok(if clone { Value::Struct(s) } else { Value::Unit })
        }
        Value::StoredAdt { heap_slot, .. } => transform_adt(heap_slot, ty, clone, state, program),
        // Constructor values with copyable fields can remain compile-time values.
        Value::Constructor(c) => {
            let boxed = storage::box_constructor(c, ty, state, program)?;
            transform(boxed, ty, clone, state, program)
        }
        value => {
            if clone {
                snapshot(value, state, program)
            } else {
                Ok(Value::Unit)
            }
        }
    }
}
fn transform_adt(
    slot: usize,
    ty: &Term,
    clone: bool,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let name = format!(
        "@owned:{}:{}",
        if clone { "read" } else { "drop" },
        typecheck::render_term(ty)
    );
    if !exists(&name, program) {
        let parameter = super::allocate_heap_slot(program);
        let result_slot = super::allocate_heap_slot(program);
        let index = program.operations.len();
        program.operations.push(Operation::InternalFunction {
            name: name.clone(),
            parameters: vec![],
            body_operations: vec![],
        });
        let start = program.operations.len();
        let (type_name, _) = storage::nominal(ty)?;
        let mut signatures: Vec<_> = state
            .constructors
            .values()
            .filter(|c| c.type_name == type_name)
            .cloned()
            .collect();
        signatures.sort_by_key(|c| c.tag);
        let mut arms = Vec::new();
        for signature in signatures {
            let arm_start = program.operations.len();
            let types = storage::fields(&signature, ty)?;
            let mut offset = 8;
            let mut fields = Vec::new();
            for t in types {
                let value = storage::load_field(&t, parameter, offset, state, program)?;
                fields.push(transform(value, &t, clone, state, program)?);
                offset += 8 * storage::cell_count(&t, state) as i32;
            }
            if clone {
                let value = storage::box_constructor(
                    ConstructorValue {
                        value_type: Some(ty.clone()),
                        type_name: signature.type_name.clone(),
                        constructor_name: signature.constructor_name.clone(),
                        fields,
                        heap_slot: None,
                        runtime_tag: false,
                    },
                    ty,
                    state,
                    program,
                )?;
                let Value::StoredAdt { heap_slot, .. } = value else {
                    return Err(error());
                };
                program.operations.push(Operation::HeapSlotReplace {
                    dest_heap_slot: result_slot,
                    source_heap_slot: heap_slot,
                });
            } else {
                program.operations.push(Operation::OwnedHeapFree {
                    heap_slot: parameter,
                    len: offset,
                });
            }
            let mut ops = program.operations.split_off(arm_start);
            let functions = pure::take_internal_functions(&mut ops);
            program.operations.extend(functions);
            arms.push((signature.tag, ops));
        }
        let mut otherwise = vec![Operation::Exit(ExitCodeExpr::I32(I32Expr::Literal(101)))];
        for (tag, ops) in arms.into_iter().rev() {
            otherwise = vec![Operation::If {
                condition: ConditionExpr::I32 {
                    kind: ComparisonKind::Eq,
                    lhs: I32Expr::HeapLoadI32 {
                        heap_slot: parameter,
                        byte_offset: 0,
                    },
                    rhs: I32Expr::Literal(tag),
                },
                then_operations: ops,
                else_operations: otherwise,
            }];
        }
        program.operations.extend(otherwise);
        program.operations.push(Operation::ReturnInternal {
            value: clone.then_some(InternalCallArgument::HeapPtr(result_slot)),
        });
        finish(
            index,
            start,
            name.clone(),
            vec![InternalAbiValue::HeapPtr(parameter)],
            program,
        );
    }
    let result_slot = super::allocate_heap_slot(program);
    program.operations.push(Operation::CallInternal {
        name,
        arguments: vec![InternalCallArgument::HeapPtr(slot)],
        result: clone.then_some(InternalAbiValue::HeapPtr(result_slot)),
    });
    Ok(if clone {
        Value::StoredAdt {
            ty: ty.clone(),
            heap_slot: result_slot,
        }
    } else {
        Value::Unit
    })
}
