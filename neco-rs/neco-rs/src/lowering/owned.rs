//! CPU owned-array operations. The source checker runs before any evaluation.
use super::{LoweringState, loops, pure::lower_pure_value};
use crate::{Error, Result, effect::Value, ir::*};
use neco_rs_parser::Term;

pub(super) fn builtin<'a>(term: &Term, state: &'a LoweringState) -> Option<&'a str> {
    if !state.owned_values {
        return None;
    }
    let Term::Application { callee, .. } = super::ungroup(term) else {
        return None;
    };
    let Term::Path(path) = callee.as_ref() else {
        return None;
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return None;
    }
    let name = &path.segments[0].lexeme;
    // Return stable IDs, never classify a user function by its spelling.
    if state.functions.contains_key(name) || state.statement_functions.contains_key(name) {
        return None;
    }
    match state.resolve_builtin_alias(name) {
        "file_descriptor_code" => Some("file_descriptor_code"),
        "static_bytes_len" => Some("static_bytes_len"),
        "static_bytes_get" => Some("static_bytes_get"),
        "array_new" => Some("array_new"),
        "arrayvl_new" => Some("arrayvl_new"),
        "array_get" => Some("array_get"),
        "array_set" => Some("array_set"),
        "array_len" => Some("array_len"),
        "array_clone" => Some("array_clone"),
        "array_free" => Some("array_free"),
        "arrayvl_resize" => Some("arrayvl_resize"),
        _ => None,
    }
}
fn error(message: &str) -> Error {
    Error::Unsupported(format!("owned memory: {message}"))
}
fn snapshot(
    value: Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let storage = loops::new_storage(&value, state, program)?;
    loops::store(&storage, value, program)?;
    Ok(storage)
}
fn allocate(
    element_type: ArrayElementType,
    kind: ArrayKind,
    len: usize,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Value {
    loops::sync_slots(state, program);
    let slot = state.allocate_array(element_type, kind, len, program);
    Value::Array {
        slot,
        element_type,
        kind,
    }
}
pub(super) fn lower(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Some(id) = builtin(term, state) else {
        return Ok(None);
    };
    let Term::Application { arguments, .. } = super::ungroup(term) else {
        unreachable!()
    };
    let args = super::normalize_numeric_literal_arguments(arguments);
    let mut scoped = state.child_scope();
    if id == "file_descriptor_code" {
        let Value::FileDescriptor(fd) = lower_pure_value(&args[0], state, program)? else {
            return Err(error("expected FileDescriptor"));
        };
        return Ok(Some(snapshot(Value::I32(fd), &mut scoped, program)?));
    }
    if matches!(id, "static_bytes_len" | "static_bytes_get") {
        let Value::StaticBytes { slot } = lower_pure_value(&args[0], state, program)? else {
            return Err(error("expected StaticBytes"));
        };
        let value = if id == "static_bytes_len" {
            Value::I32(I32Expr::ArrayLen { array_slot: slot })
        } else {
            let Value::I32(index) = lower_pure_value(&args[1], state, program)? else {
                return Err(error("expected i32 index"));
            };
            let index = I64Expr::FromI32(Box::new(index));
            program.operations.push(Operation::OwnedArrayCheck {
                array_slot: slot,
                index: index.clone(),
            });
            Value::U8(U8Expr::ArrayGet {
                array_slot: slot,
                index: Box::new(index),
            })
        };
        return Ok(Some(snapshot(value, &mut scoped, program)?));
    }
    if matches!(id, "array_new" | "arrayvl_new") {
        let [ty, len] = args.as_slice() else {
            return Err(error("new requires an element type and i32 length"));
        };
        let ty = super::pure::substitute_type_bindings(
            ty,
            &super::type_bindings_from_environment(&state.environment),
        );
        let Term::Path(path) = super::ungroup(&ty) else {
            return Err(error("unsupported element type"));
        };
        let Some(name) = path.segments.last() else {
            return Err(error("missing element type"));
        };
        let element_type = match state.resolve_builtin_alias(&name.lexeme) {
            "i32" => ArrayElementType::I32,
            "i64" => ArrayElementType::I64,
            "f32" => ArrayElementType::F32,
            "u8" => ArrayElementType::U8,
            _ => return Err(error("element must be i32, i64, f32 or u8")),
        };
        let Value::I32(length) = lower_pure_value(len, state, program)? else {
            return Err(error("length must be i32"));
        };
        if matches!(length,I32Expr::Literal(n) if n<0) {
            return Err(error("negative array length"));
        }
        let fixed = if id == "array_new" {
            match length {
                I32Expr::Literal(n) => n as usize,
                _ => return Err(error("fixed length must be constant")),
            }
        } else {
            0
        };
        let kind = if id == "array_new" {
            ArrayKind::Fixed
        } else {
            ArrayKind::Dynamic
        };
        let value = allocate(element_type, kind, fixed, &mut scoped, program);
        let Value::Array { slot, .. } = value else {
            unreachable!()
        };
        program.operations.push(Operation::OwnedArrayAlloc {
            array_slot: slot,
            len: length,
        });
        return Ok(Some(value));
    }
    let Some(first) = args.first() else {
        return Err(error("missing owner"));
    };
    let owner = lower_pure_value(first, state, program)?;
    let Value::Array {
        slot,
        element_type,
        kind,
    } = owner
    else {
        return Err(error("expected an owned CPU array"));
    };
    let expected = match id {
        "array_set" => 3,
        "array_get" | "arrayvl_resize" => 2,
        _ => 1,
    };
    if args.len() != expected {
        return Err(error("wrong argument count"));
    }
    let value = match id {
        "array_free" => {
            program
                .operations
                .push(Operation::OwnedArrayFree { array_slot: slot });
            Value::Unit
        }
        "array_len" => {
            let len = snapshot(
                Value::I32(I32Expr::ArrayLen { array_slot: slot }),
                &mut scoped,
                program,
            )?;
            Value::Tuple(vec![owner, len])
        }
        "array_clone" | "arrayvl_resize" => {
            if id == "arrayvl_resize" && kind != ArrayKind::Dynamic {
                return Err(error("resize requires ArrayVL"));
            }
            let len = if id == "array_clone" {
                I32Expr::ArrayLen { array_slot: slot }
            } else {
                let Value::I32(len) = lower_pure_value(&args[1], state, program)? else {
                    return Err(error("length must be i32"));
                };
                if matches!(len,I32Expr::Literal(n) if n<0) {
                    return Err(error("negative array length"));
                }
                len
            };
            let fixed = program.arrays.iter().find(|a| a.slot == slot).unwrap().len;
            let next = allocate(element_type, kind, fixed, &mut scoped, program);
            let Value::Array { slot: dest, .. } = next else {
                unreachable!()
            };
            program.operations.push(Operation::OwnedArrayAlloc {
                array_slot: dest,
                len,
            });
            program
                .operations
                .push(Operation::OwnedArrayCopy { dest, source: slot });
            if id == "array_clone" {
                Value::Tuple(vec![owner, next])
            } else {
                program
                    .operations
                    .push(Operation::OwnedArrayFree { array_slot: slot });
                next
            }
        }
        "array_get" | "array_set" => {
            let index_value = lower_pure_value(&args[1], state, program)?;
            let index = match index_value {
                Value::I32(v) => I64Expr::FromI32(Box::new(v)),
                Value::I64(v) => v,
                _ => return Err(error("index must be i32 or i64")),
            };
            let literal = match &index {
                I64Expr::Literal(v) => Some(*v),
                I64Expr::FromI32(v) => match v.as_ref() {
                    I32Expr::Literal(v) => Some(*v as i64),
                    _ => None,
                },
                _ => None,
            };
            let length = program.arrays.iter().find(|a| a.slot == slot).unwrap().len;
            if literal
                .is_some_and(|i| i < 0 || (kind == ArrayKind::Fixed && i as u64 >= length as u64))
            {
                return Err(error("index is statically out of bounds"));
            }
            let Value::I64(index) = snapshot(Value::I64(index), &mut scoped, program)? else {
                unreachable!()
            };
            // Evaluate the value argument before performing the operation/trap.
            let rhs = if id == "array_set" {
                Some(lower_pure_value(&args[2], state, program)?)
            } else {
                None
            };
            program.operations.push(Operation::OwnedArrayCheck {
                array_slot: slot,
                index: index.clone(),
            });
            if let Some(rhs) = rhs {
                let op = match (element_type, rhs) {
                    (ArrayElementType::I32, Value::I32(value)) => Operation::ArraySetI32 {
                        array_slot: slot,
                        index,
                        value,
                    },
                    (ArrayElementType::I64, Value::I64(value)) => Operation::ArraySetI64 {
                        array_slot: slot,
                        index,
                        value,
                    },
                    (ArrayElementType::F32, Value::F32(value)) => Operation::ArraySetF32 {
                        array_slot: slot,
                        index,
                        value,
                    },
                    (ArrayElementType::U8, Value::U8(value)) => Operation::ArraySetU8 {
                        array_slot: slot,
                        index,
                        value,
                    },
                    _ => return Err(error("element type mismatch")),
                };
                program.operations.push(op);
                owner
            } else {
                let index = Box::new(index);
                let scalar = match element_type {
                    ArrayElementType::I32 => Value::I32(I32Expr::ArrayGet {
                        array_slot: slot,
                        index,
                    }),
                    ArrayElementType::I64 => Value::I64(I64Expr::ArrayGet {
                        array_slot: slot,
                        index,
                    }),
                    ArrayElementType::F32 => Value::F32(F32Expr::ArrayGet {
                        array_slot: slot,
                        index,
                    }),
                    ArrayElementType::U8 => Value::U8(U8Expr::ArrayGet {
                        array_slot: slot,
                        index,
                    }),
                };
                Value::Tuple(vec![owner, snapshot(scalar, &mut scoped, program)?])
            }
        }
        _ => unreachable!(),
    };
    Ok(Some(value))
}

pub(super) fn array_type(
    ty: &Term,
    state: &LoweringState,
) -> Result<Option<(ArrayElementType, ArrayKind, usize)>> {
    let Term::Application { callee, arguments } = super::ungroup(ty) else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    let Some(n) = path.segments.last() else {
        return Ok(None);
    };
    let kind = match state.resolve_builtin_alias(&n.lexeme) {
        "Array" => ArrayKind::Fixed,
        "ArrayVL" => ArrayKind::Dynamic,
        "ArrayVLPTX" => ArrayKind::DeviceDynamic,
        _ => return Ok(None),
    };
    let args = super::normalize_numeric_literal_arguments(arguments);
    let Some(Term::Path(p)) = args.first() else {
        return Err(error("invalid element type"));
    };
    let e = match state.resolve_builtin_alias(&p.segments[0].lexeme) {
        "i32" => ArrayElementType::I32,
        "i64" => ArrayElementType::I64,
        "f32" => ArrayElementType::F32,
        "u8" => ArrayElementType::U8,
        _ => return Err(error("invalid element type")),
    };
    let len = if kind == ArrayKind::Fixed {
        match super::lower_i32_expr(&args[1], state)? {
            I32Expr::Literal(n) if n >= 0 => n as usize,
            _ => return Err(error("invalid fixed length")),
        }
    } else {
        0
    };
    Ok(Some((e, kind, len)))
}
