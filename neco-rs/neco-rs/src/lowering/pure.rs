use std::collections::HashMap;

use neco_rs_parser::{
    ArrowParameter, ArrowTerm, Block, ForallTerm, MatchExpression, PathExpression, Pattern,
    Statement, Term, TypedBinder,
};

use crate::effect::{Value, bind_pattern, resolve_value};
use crate::ir::{
    ComparisonKind, ConditionExpr, ConstructorValue, F32Expr, I32Expr, I64Expr, InternalAbiValue,
    InternalCallArgument, LoweredProgram, Operation, StructFieldValue, StructValue, U8Expr,
    intern_data,
};
use crate::{Error, Result};

use super::declarations::{
    ConstructorSignature, StatementFunction, StatementFunctionParameter, constructor_key,
};
use super::typecheck::{
    is_type_universe_annotation, nul_terminated_bytes, validate_value_against_type,
};
use super::{
    LoweringState, allocate_heap_slot, ensure_io_effect_allowed, lower_statement,
    normalize_numeric_literal_arguments,
};

fn simple_builtin_path_name(
    path: &PathExpression,
    state: &LoweringState,
    kind: &str,
    known_names: &[&str],
) -> Result<Option<String>> {
    if path.token_keyword_package.is_none() && path.segments.len() == 1 {
        return Ok(Some(
            state
                .resolve_builtin_alias(&path.segments[0].lexeme)
                .to_string(),
        ));
    }
    if let Some(name) = path.segments.last().map(|segment| segment.lexeme.as_str())
        && known_names.contains(&state.resolve_builtin_alias(name))
    {
        return Err(Error::Unsupported(format!(
            "`{kind}` builtin call must use a simple builtin path, got `{}`",
            render_path(path)
        )));
    }
    Ok(None)
}

fn render_path(path: &PathExpression) -> String {
    path.segments
        .iter()
        .map(|segment| segment.lexeme.as_str())
        .collect::<Vec<_>>()
        .join("::")
}

pub(super) fn lower_pure_value(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let value = lower_pure_value_inner(term, state, program)?;
    if state.owned_values
        && let Value::Constructor(c) = &value
        && let Some(ty) = &c.value_type
        && super::ownership::linear_type(ty, state)?
    {
        return super::aggregate_storage::snapshot(
            value.clone(),
            ty,
            &mut state.child_scope(),
            program,
        );
    }
    if state.owned_values
        && let Value::Constructor(c) = &value
        && let Some(ty) = &c.value_type
        && super::copy_adt::supported(ty, state)
    {
        return super::copy_adt::constructor(c.clone(), ty, state, program);
    }
    Ok(value)
}

fn lower_pure_value_inner(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if let Some(value) = super::owned_rc::lower(term, state, program)? {
        return Ok(value);
    }
    if let Some(value) = super::owned::lower(term, state, program)? {
        return Ok(value);
    }
    match term {
        Term::Unit => Ok(Value::Unit),
        Term::Tuple(elements) => {
            let mut scoped = state.child_scope();
            let mut values = Vec::new();
            for element in elements {
                let value = lower_pure_value(element, &scoped, program)?;
                let storage = super::loops::new_storage(&value, &mut scoped, program)?;
                super::loops::store(&storage, value, program)?;
                values.push(storage);
            }
            Ok(Value::Tuple(values))
        }
        Term::Group(inner) => lower_pure_value(inner, state, program),
        Term::If(branch) => {
            super::if_values::lower_if_value(branch, &mut state.child_scope(), program)
        }
        Term::Loop(loop_expr) => {
            super::loops::lower_loop_value(loop_expr, &mut state.child_scope(), program)
        }
        Term::Block(block) => lower_pure_block_value(block, state, program),
        Term::Match(match_expr) => lower_match_value(match_expr, state, program),
        Term::StructLiteral { path, fields } => {
            lower_struct_literal_value(path, fields, state, program)
        }
        Term::StringLiteral(literal) => {
            let data_index = intern_data(program, nul_terminated_bytes(literal));
            let len = i32::try_from(literal.len()).map_err(|_| {
                Error::Unsupported("string literal is too long for `ArrayVL u8` length".to_string())
            })?;
            if state.owned_values {
                let mut scoped = state.child_scope();
                super::loops::sync_slots(&mut scoped, program);
                let slot = scoped.allocate_array(
                    crate::ir::ArrayElementType::U8,
                    crate::ir::ArrayKind::Dynamic,
                    0,
                    program,
                );
                program.operations.push(Operation::StaticBytesInit {
                    array_slot: slot,
                    data_index,
                    len,
                });
                Ok(Value::StaticBytes { slot })
            } else {
                Ok(Value::StaticSlice { data_index, len })
            }
        }
        Term::CharLiteral(_) => {
            if let Ok(expr) = super::lower_u8_expr(term, state) {
                return Ok(Value::U8(expr));
            }
            Err(Error::Unsupported(format!(
                "unsupported pure expression in entrypoint body: {term:?}"
            )))
        }
        Term::IntegerLiteral(_) | Term::Application { .. } | Term::MethodCall { .. } => {
            reject_io_expression_builtin_without_effect(term, state)?;
            if let Term::Application { callee, arguments } = term
                && let Some(value) =
                    lower_constructor_application(callee.as_ref(), arguments, state, program)?
            {
                return Ok(value);
            }
            if let Some(value) = lower_numeric_conversion_value(term, state, program)? {
                return Ok(value);
            }
            if let Some(value) = lower_i32_primitive_value(term, state, program)? {
                return Ok(value);
            }
            if let Some(value) = lower_f32_primitive_value(term, state, program)? {
                return Ok(value);
            }
            if let Some(value) = lower_pure_function_call(term, state, program)? {
                return Ok(value);
            }
            if let Some(value) = lower_io_function_call_value(term, state, program)? {
                return Ok(value);
            }
            if let Ok(condition) = super::lower_bool_expr(term, state) {
                return Ok(Value::Bool(condition));
            }
            if let Ok(expr) = super::lower_i32_expr(term, state) {
                return Ok(Value::I32(expr));
            }
            if let Ok(expr) = super::lower_i64_expr(term, state) {
                return Ok(Value::I64(expr));
            }
            if let Ok(expr) = super::lower_f32_expr(term, state) {
                return Ok(Value::F32(expr));
            }
            if let Ok(expr) = super::lower_u8_expr(term, state) {
                return Ok(Value::U8(expr));
            }
            Err(Error::Unsupported(format!(
                "unsupported pure expression in entrypoint body: {term:?}"
            )))
        }
        Term::FieldAccess { .. } => resolve_value(term, &state.environment),
        Term::Path(path) => lower_path_value(path, state, program),
        _ => Err(Error::Unsupported(format!(
            "unsupported pure expression in entrypoint body: {term:?}"
        ))),
    }
}

fn reject_io_expression_builtin_without_effect(term: &Term, state: &LoweringState) -> Result<()> {
    if state.owned_values {
        return Ok(());
    }
    let Term::Application { callee, .. } = term else {
        return Ok(());
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(());
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return Ok(());
    }
    match path.segments[0].lexeme.as_str() {
        "array_get" => ensure_io_effect_allowed(state, "array_get"),
        "array_len" => ensure_io_effect_allowed(state, "array_len"),
        _ => Ok(()),
    }
}

fn lower_numeric_conversion_value(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    let Some(primitive) = simple_builtin_path_name(
        path,
        state,
        "numeric conversion",
        &[
            "i32_from_u8",
            "i32_from_i64",
            "i64_from_i32",
            "i64_from_u8",
            "f32_from_i32",
            "f32_from_i64",
            "f32_from_u8",
            "u8_from_i32",
            "u8_from_i64",
            "u8_from_f32",
            "i32_from_f32",
            "i64_from_f32",
        ],
    )?
    else {
        return Ok(None);
    };
    if !matches!(
        primitive.as_str(),
        "i32_from_u8"
            | "i32_from_i64"
            | "i64_from_i32"
            | "i64_from_u8"
            | "f32_from_i32"
            | "f32_from_i64"
            | "f32_from_u8"
            | "u8_from_i32"
            | "u8_from_i64"
            | "u8_from_f32"
            | "i32_from_f32"
            | "i64_from_f32"
    ) {
        return Ok(None);
    }

    let normalized = normalize_numeric_literal_arguments(arguments);
    let [value] = normalized.as_slice() else {
        return Err(Error::Unsupported(format!(
            "`{primitive}` must receive exactly one argument"
        )));
    };

    Ok(Some(match primitive.as_str() {
        "i32_from_u8" => Value::I32(I32Expr::FromU8(Box::new(lower_pure_u8_argument(
            value, state, program,
        )?))),
        "i32_from_i64" => Value::I32(I32Expr::FromI64(Box::new(lower_pure_i64_argument(
            value, state, program,
        )?))),
        "i32_from_f32" => Value::I32(I32Expr::FromF32(Box::new(lower_pure_f32_argument(
            value, state, program,
        )?))),
        "i64_from_i32" => Value::I64(I64Expr::FromI32(Box::new(lower_pure_i32_argument(
            value, state, program,
        )?))),
        "i64_from_u8" => Value::I64(I64Expr::FromU8(Box::new(lower_pure_u8_argument(
            value, state, program,
        )?))),
        "i64_from_f32" => Value::I64(I64Expr::FromF32(Box::new(lower_pure_f32_argument(
            value, state, program,
        )?))),
        "f32_from_i32" => Value::F32(F32Expr::FromI32(Box::new(lower_pure_i32_argument(
            value, state, program,
        )?))),
        "f32_from_i64" => Value::F32(F32Expr::FromI64(Box::new(lower_pure_i64_argument(
            value, state, program,
        )?))),
        "f32_from_u8" => Value::F32(F32Expr::FromU8(Box::new(lower_pure_u8_argument(
            value, state, program,
        )?))),
        "u8_from_i32" => Value::U8(U8Expr::FromI32(Box::new(lower_pure_i32_argument(
            value, state, program,
        )?))),
        "u8_from_i64" => Value::U8(U8Expr::FromI64(Box::new(lower_pure_i64_argument(
            value, state, program,
        )?))),
        "u8_from_f32" => Value::U8(U8Expr::FromF32(Box::new(lower_pure_f32_argument(
            value, state, program,
        )?))),
        _ => unreachable!("checked above"),
    }))
}

fn lower_f32_primitive_value(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    let Some(primitive) = simple_builtin_path_name(
        path,
        state,
        "f32 primitive",
        &["f32_add", "f32_sub", "f32_mul", "f32_div", "f32_sqrt"],
    )?
    else {
        return Ok(None);
    };
    if !matches!(
        primitive.as_str(),
        "f32_add" | "f32_sub" | "f32_mul" | "f32_div" | "f32_sqrt"
    ) {
        return Ok(None);
    }

    let normalized = normalize_numeric_literal_arguments(arguments);
    if primitive == "f32_sqrt" {
        let [value] = normalized.as_slice() else {
            return Err(Error::Unsupported(format!(
                "`{primitive}` must receive exactly one argument"
            )));
        };
        return Ok(Some(Value::F32(F32Expr::Sqrt(Box::new(
            lower_pure_f32_argument(value, state, program)?,
        )))));
    }

    let [lhs, rhs] = normalized.as_slice() else {
        return Err(Error::Unsupported(format!(
            "`{primitive}` must receive exactly two arguments"
        )));
    };
    let lhs = Box::new(lower_pure_f32_argument(lhs, state, program)?);
    let rhs = Box::new(lower_pure_f32_argument(rhs, state, program)?);

    Ok(Some(Value::F32(match primitive.as_str() {
        "f32_add" => F32Expr::Add(lhs, rhs),
        "f32_sub" => F32Expr::Sub(lhs, rhs),
        "f32_mul" => F32Expr::Mul(lhs, rhs),
        "f32_div" => F32Expr::Div(lhs, rhs),
        _ => unreachable!("checked above"),
    })))
}

fn lower_i32_primitive_value(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    let Some(primitive) = simple_builtin_path_name(
        path,
        state,
        "i32 primitive",
        &[
            "i32_add", "i32_sub", "i32_mul", "i32_div", "i32_mod", "i32_xor", "i32_shl", "i32_shr",
        ],
    )?
    else {
        return Ok(None);
    };
    if !matches!(
        primitive.as_str(),
        "i32_add"
            | "i32_sub"
            | "i32_mul"
            | "i32_div"
            | "i32_mod"
            | "i32_xor"
            | "i32_shl"
            | "i32_shr"
    ) {
        return Ok(None);
    }

    let normalized = normalize_numeric_literal_arguments(arguments);
    let [lhs, rhs] = normalized.as_slice() else {
        return Err(Error::Unsupported(format!(
            "`{primitive}` must receive exactly two arguments"
        )));
    };
    let lhs = Box::new(lower_pure_i32_argument(lhs, state, program)?);
    let rhs = Box::new(lower_pure_i32_argument(rhs, state, program)?);

    Ok(Some(Value::I32(match primitive.as_str() {
        "i32_add" => I32Expr::Add(lhs, rhs),
        "i32_sub" => I32Expr::Sub(lhs, rhs),
        "i32_mul" => I32Expr::Mul(lhs, rhs),
        "i32_div" => I32Expr::Div(lhs, rhs),
        "i32_mod" => I32Expr::Mod(lhs, rhs),
        "i32_xor" => I32Expr::Xor(lhs, rhs),
        "i32_shl" => I32Expr::Shl(lhs, rhs),
        "i32_shr" => I32Expr::Shr(lhs, rhs),
        _ => unreachable!("checked above"),
    })))
}

fn lower_pure_i32_argument(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<I32Expr> {
    match lower_pure_value(term, state, program)? {
        Value::I32(expr) => Ok(expr),
        other => Err(Error::Unsupported(format!(
            "expected an `i32` value, got {other:?}"
        ))),
    }
}

fn lower_pure_i64_argument(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<I64Expr> {
    match lower_pure_value(term, state, program)? {
        Value::I64(expr) => Ok(expr),
        other => Err(Error::Unsupported(format!(
            "expected an `i64` value, got {other:?}"
        ))),
    }
}

fn lower_pure_u8_argument(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<U8Expr> {
    match lower_pure_value(term, state, program)? {
        Value::U8(expr) => Ok(expr),
        other => Err(Error::Unsupported(format!(
            "expected a `u8` value, got {other:?}"
        ))),
    }
}

fn lower_pure_f32_argument(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<F32Expr> {
    match lower_pure_value(term, state, program)? {
        Value::F32(expr) => Ok(expr),
        other => Err(Error::Unsupported(format!(
            "expected an `f32` value, got {other:?}"
        ))),
    }
}

fn lower_path_value(
    path: &PathExpression,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if path.token_keyword_package.is_none() && path.segments.len() == 1 {
        let name = path.segments[0].lexeme.as_str();
        if let Some(value) = state.environment.get(name) {
            return Ok(value.clone());
        }
        match name {
            "true" => return Ok(Value::Bool(crate::ir::ConditionExpr::Literal(true))),
            "false" => return Ok(Value::Bool(crate::ir::ConditionExpr::Literal(false))),
            _ => {}
        }
        return Err(Error::Unsupported(format!(
            "unknown entrypoint local `{name}`"
        )));
    }

    let signature = lower_constructor_value(path, &state.constructors)?;
    if !signature.parameters.is_empty() {
        return Err(Error::Unsupported(format!(
            "constructor `{}::{}` requires {} arguments",
            signature.type_name,
            signature.constructor_name,
            signature.parameters.len()
        )));
    }
    if signature.is_rc {
        let heap_slot = allocate_heap_slot(program);
        program.operations.push(Operation::Mmap {
            len: I32Expr::Literal(8),
            result_slot: heap_slot,
        });
        program.operations.push(Operation::HeapStoreI32 {
            heap_slot,
            byte_offset: 0,
            value: I32Expr::Literal(signature.tag),
        });
        program.operations.push(Operation::HeapStoreI32 {
            heap_slot,
            byte_offset: 4,
            value: I32Expr::Literal(1),
        });
        return Ok(Value::Constructor(ConstructorValue {
            value_type: Some(Term::Path(PathExpression {
                token_keyword_package: None,
                segments: vec![path.segments[0].clone()],
            })),
            type_name: signature.type_name,
            constructor_name: signature.constructor_name,
            heap_slot: Some(heap_slot),
            runtime_tag: false,
            fields: Vec::new(),
        }));
    }

    Ok(Value::Constructor(ConstructorValue {
        value_type: Some(Term::Path(PathExpression {
            token_keyword_package: None,
            segments: vec![path.segments[0].clone()],
        })),
        type_name: signature.type_name,
        constructor_name: signature.constructor_name,
        heap_slot: None,
        runtime_tag: false,
        fields: Vec::new(),
    }))
}

fn lower_struct_literal_value(
    path: &PathExpression,
    fields: &[neco_rs_parser::StructLiteralField],
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return Err(Error::Unsupported(
            "only simple struct literal paths are supported in entrypoint lowering".to_string(),
        ));
    }

    let type_name = path.segments[0].lexeme.as_str();
    let Some(signature) = state.structs.get(type_name) else {
        return Err(Error::Unsupported(format!("unknown struct `{type_name}`")));
    };
    let mut values = HashMap::new();
    for field in fields {
        if values.contains_key(&field.name) {
            return Err(Error::Unsupported(format!(
                "duplicate field `{}` in struct literal `{type_name}`",
                field.name
            )));
        }
        values.insert(
            field.name.clone(),
            lower_pure_value(&field.value, state, program)?,
        );
    }

    let mut struct_fields = Vec::with_capacity(signature.fields.len());
    for field in &signature.fields {
        let Some(value) = values.remove(&field.name) else {
            return Err(Error::Unsupported(format!(
                "missing field `{}` in struct literal `{type_name}`",
                field.name
            )));
        };
        validate_value_against_type(&value, &field.ty, program)?;
        struct_fields.push(StructFieldValue {
            name: field.name.clone(),
            value,
        });
    }
    if let Some(extra) = values.keys().next() {
        return Err(Error::Unsupported(format!(
            "unknown field `{extra}` in struct literal `{type_name}`"
        )));
    }

    let heap_slot = if signature.is_rc {
        Some(lower_rc_struct_allocation(&struct_fields, program)?)
    } else {
        None
    };

    Ok(Value::Struct(StructValue {
        type_name: signature.type_name.clone(),
        heap_slot,
        fields: struct_fields,
    }))
}

fn lower_rc_struct_allocation(
    fields: &[StructFieldValue],
    program: &mut LoweredProgram,
) -> Result<usize> {
    let heap_slot = allocate_heap_slot(program);
    let object_len = 8 + fields
        .iter()
        .map(|field| rc_struct_field_size(&field.value))
        .collect::<Result<Vec<_>>>()?
        .into_iter()
        .sum::<i32>();

    program.operations.push(Operation::Mmap {
        len: I32Expr::Literal(object_len),
        result_slot: heap_slot,
    });
    program.operations.push(Operation::HeapStoreI32 {
        heap_slot,
        byte_offset: 0,
        value: I32Expr::Literal(0),
    });
    program.operations.push(Operation::HeapStoreI32 {
        heap_slot,
        byte_offset: 4,
        value: I32Expr::Literal(1),
    });

    let mut byte_offset = 8;
    for field in fields {
        lower_rc_struct_field_store(heap_slot, byte_offset, &field.value, program)?;
        byte_offset += rc_struct_field_size(&field.value)?;
    }

    Ok(heap_slot)
}

fn rc_struct_field_size(value: &Value) -> Result<i32> {
    match value {
        Value::I32(_) => Ok(4),
        Value::I64(_) => Ok(8),
        Value::Constructor(ConstructorValue {
            heap_slot: Some(_), ..
        })
        | Value::Struct(StructValue {
            heap_slot: Some(_), ..
        }) => Ok(8),
        _ => Err(Error::Unsupported(
            "`struct(rc)` currently supports only integer and nested rc payload fields".to_string(),
        )),
    }
}

fn lower_rc_struct_field_store(
    heap_slot: usize,
    byte_offset: i32,
    value: &Value,
    program: &mut LoweredProgram,
) -> Result<()> {
    match value {
        Value::I32(value) => {
            program.operations.push(Operation::HeapStoreI32 {
                heap_slot,
                byte_offset,
                value: value.clone(),
            });
            Ok(())
        }
        Value::I64(value) => {
            program.operations.push(Operation::HeapStoreI64 {
                heap_slot,
                byte_offset,
                value: value.clone(),
            });
            Ok(())
        }
        Value::F32(_) => Err(Error::Unsupported(
            "`struct(rc)` currently supports only integer and nested rc payload fields".to_string(),
        )),
        Value::Constructor(ConstructorValue {
            heap_slot: Some(source_heap_slot),
            ..
        })
        | Value::Struct(StructValue {
            heap_slot: Some(source_heap_slot),
            ..
        }) => {
            retain_rc_heap_slot(*source_heap_slot, program);
            program.operations.push(Operation::HeapStorePtr {
                heap_slot,
                byte_offset,
                source_heap_slot: *source_heap_slot,
            });
            Ok(())
        }
        _ => Err(Error::Unsupported(
            "`struct(rc)` currently supports only integer and nested rc payload fields".to_string(),
        )),
    }
}

fn retain_rc_heap_slot(heap_slot: usize, program: &mut LoweredProgram) {
    program.operations.push(Operation::HeapAddI32 {
        heap_slot,
        byte_offset: 4,
        value: 1,
    });
}

pub(super) fn lower_constructor_value(
    path: &PathExpression,
    constructors: &HashMap<String, ConstructorSignature>,
) -> Result<ConstructorSignature> {
    if path.token_keyword_package.is_some() {
        return Err(Error::Unsupported(
            "package-qualified constructor paths are not supported in entrypoint lowering"
                .to_string(),
        ));
    }
    if path.segments.len() != 2 {
        return Err(Error::Unsupported(
            "only simple `Type::constructor` paths are supported in entrypoint lowering"
                .to_string(),
        ));
    }

    let key = constructor_key(&path.segments[0].lexeme, &path.segments[1].lexeme);
    constructors
        .get(&key)
        .cloned()
        .ok_or_else(|| Error::Unsupported(format!("unknown constructor `{key}`")))
}

fn lower_match_value(
    match_expr: &MatchExpression,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let scrutinee = lower_pure_value(match_expr.scrutinee.as_ref(), state, program)?;
    if let Value::CopyAdt { ty, value } = &scrutinee {
        return super::copy_adt::lower_match(match_expr, ty, value, state, program);
    }
    if let Value::StoredAdt { ty, heap_slot } = &scrutinee {
        return super::aggregate_storage::lower_match(match_expr, ty, *heap_slot, state, program);
    }
    if let Value::Constructor(constructor) = &scrutinee
        && constructor.runtime_tag
        && let Some(heap_slot) = constructor.heap_slot
    {
        return lower_dynamic_rc_match_value(match_expr, constructor, heap_slot, state, program);
    }
    for arm in &match_expr.arms {
        if let Some(bindings) =
            pattern_match_bindings(&arm.pattern, &scrutinee, &state.constructors)?
        {
            let mut scoped_state = state.child_scope();
            scoped_state.environment.extend(bindings);
            return lower_pure_value(arm.result.as_ref(), &scoped_state, program);
        }
    }

    Err(Error::Unsupported(
        "`#match` did not match any constructor arm".to_string(),
    ))
}

fn lower_dynamic_rc_match_value(
    match_expr: &MatchExpression,
    constructor: &ConstructorValue,
    heap_slot: usize,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let result_heap_slot = allocate_heap_slot(program);

    let mut arms = Vec::new();
    for arm in &match_expr.arms {
        let mut arm_program = program.clone();
        let arm_operation_start = arm_program.operations.len();
        let (tag, bindings) = dynamic_rc_constructor_pattern_bindings(
            &arm.pattern,
            constructor,
            heap_slot,
            state,
            &mut arm_program,
        )?;
        let mut scoped_state = state.child_scope();
        scoped_state.environment.extend(bindings);
        let value = lower_pure_value(arm.result.as_ref(), &scoped_state, &mut arm_program)?;
        let result = DynamicRcMatchArmResult::from_value(value)?;
        let mut arm_operations = arm_program.operations.split_off(arm_operation_start);
        let internal_functions = take_internal_functions(&mut arm_operations);
        program.data = arm_program.data;
        program.compiled_ptx = arm_program.compiled_ptx;
        program.arrays = arm_program.arrays;
        program.heap_slots = program.heap_slots.max(arm_program.heap_slots);
        program.i32_slots = program.i32_slots.max(arm_program.i32_slots);
        program.i64_slots = program.i64_slots.max(arm_program.i64_slots);
        program.f32_slots = program.f32_slots.max(arm_program.f32_slots);
        program.u8_slots = program.u8_slots.max(arm_program.u8_slots);
        program.bool_slots = program.bool_slots.max(arm_program.bool_slots);
        program.requires_argv |= arm_program.requires_argv;
        program.operations.extend(internal_functions);
        arms.push((tag, arm_operations, result));
    }

    let Some(first_result) = arms.first().map(|(_, _, result)| result.clone()) else {
        return Err(Error::Unsupported(
            "`#match` must contain at least one constructor arm".to_string(),
        ));
    };
    first_result.prepare_result_slot(result_heap_slot, program)?;
    for (_, _, result) in &arms {
        first_result.validate_same_kind(result)?;
    }

    let Some((_, mut else_operations, else_result)) = arms.pop() else {
        unreachable!("empty arms handled above");
    };
    else_result.push_store(result_heap_slot, &mut else_operations);
    while let Some((tag, mut then_operations, then_result)) = arms.pop() {
        then_result.push_store(result_heap_slot, &mut then_operations);
        else_operations = vec![Operation::If {
            condition: ConditionExpr::I32 {
                kind: ComparisonKind::Eq,
                lhs: I32Expr::HeapLoadI32 {
                    heap_slot,
                    byte_offset: 0,
                },
                rhs: I32Expr::Literal(tag),
            },
            then_operations,
            else_operations,
        }];
    }
    program.operations.extend(else_operations);
    first_result.result_value(result_heap_slot)
}

pub(super) fn take_internal_functions(operations: &mut Vec<Operation>) -> Vec<Operation> {
    let mut internal_functions = Vec::new();
    let mut retained = Vec::with_capacity(operations.len());
    for operation in operations.drain(..) {
        match operation {
            Operation::InternalFunction { .. } => internal_functions.push(operation),
            operation => retained.push(operation),
        }
    }
    *operations = retained;
    internal_functions
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum DynamicRcMatchArmResult {
    I32(I32Expr),
    Constructor {
        type_name: String,
        heap_slot: usize,
        value_type: Option<Term>,
    },
}

impl DynamicRcMatchArmResult {
    fn from_value(value: Value) -> Result<Self> {
        match value {
            Value::I32(expr) => Ok(Self::I32(expr)),
            Value::Constructor(ConstructorValue {
                type_name,
                value_type,
                heap_slot: Some(heap_slot),
                ..
            }) => Ok(Self::Constructor {
                type_name,
                heap_slot,
                value_type,
            }),
            _ => Err(Error::Unsupported(
                "runtime `type(rc)` matches currently support only `i32` and `type(rc)` result expressions"
                    .to_string(),
            )),
        }
    }

    fn prepare_result_slot(
        &self,
        result_heap_slot: usize,
        program: &mut LoweredProgram,
    ) -> Result<()> {
        if matches!(self, Self::I32(_)) {
            program.operations.push(Operation::Mmap {
                len: I32Expr::Literal(4),
                result_slot: result_heap_slot,
            });
        }
        Ok(())
    }

    fn validate_same_kind(&self, other: &Self) -> Result<()> {
        match (self, other) {
            (Self::I32(_), Self::I32(_)) => Ok(()),
            (
                Self::Constructor {
                    type_name,
                    value_type,
                    ..
                },
                Self::Constructor {
                    type_name: other_type,
                    value_type: other_value_type,
                    ..
                },
            ) if type_name == other_type
                && match (value_type, other_value_type) {
                    (Some(a), Some(b)) => super::typecheck::same_type(a, b),
                    (None, None) => true,
                    _ => false,
                } =>
            {
                Ok(())
            }
            _ => Err(Error::Unsupported(
                "runtime `type(rc)` match arms must return the same result kind".to_string(),
            )),
        }
    }

    fn push_store(&self, result_heap_slot: usize, operations: &mut Vec<Operation>) {
        match self {
            Self::I32(expr) => operations.push(Operation::HeapStoreI32 {
                heap_slot: result_heap_slot,
                byte_offset: 0,
                value: expr.clone(),
            }),
            Self::Constructor { heap_slot, .. } => operations.push(Operation::HeapSlotReplace {
                dest_heap_slot: result_heap_slot,
                source_heap_slot: *heap_slot,
            }),
        }
    }

    fn result_value(&self, result_heap_slot: usize) -> Result<Value> {
        match self {
            Self::I32(_) => Ok(Value::I32(I32Expr::HeapLoadI32 {
                heap_slot: result_heap_slot,
                byte_offset: 0,
            })),
            Self::Constructor {
                type_name,
                value_type,
                ..
            } => Ok(Value::Constructor(ConstructorValue {
                value_type: value_type.clone(),
                type_name: type_name.clone(),
                constructor_name: String::new(),
                heap_slot: Some(result_heap_slot),
                runtime_tag: true,
                fields: Vec::new(),
            })),
        }
    }
}

pub(super) fn dynamic_rc_constructor_pattern_bindings(
    pattern: &Pattern,
    constructor: &ConstructorValue,
    heap_slot: usize,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<(i32, HashMap<String, Value>)> {
    let Pattern::Constructor { path, subpatterns } = pattern else {
        return Err(Error::Unsupported(
            "runtime `type(rc)` matches require constructor arms".to_string(),
        ));
    };
    let expected = lower_constructor_value(path, &state.constructors)?;
    if !expected.is_rc || expected.type_name != constructor.type_name {
        return Err(Error::Unsupported(format!(
            "runtime match expected a `{}` constructor arm",
            constructor.type_name
        )));
    }

    let mut bindings = HashMap::new();
    let mut byte_offset = 8;
    let resolved = if let Some(ty) = &constructor.value_type {
        super::aggregate_storage::fields(&expected, ty)?
    } else {
        expected
            .parameters
            .iter()
            .filter(|p| !is_type_universe_annotation(&p.ty))
            .map(|p| p.ty.clone())
            .collect()
    };
    let mut resolved = resolved.iter();
    let mut subpattern_iter = subpatterns.iter();
    for parameter in &expected.parameters {
        let Some(subpattern) = subpattern_iter.next() else {
            return Err(Error::Unsupported(format!(
                "constructor `{}::{}` pattern has too few fields",
                expected.type_name, expected.constructor_name
            )));
        };
        if is_type_universe_annotation(&parameter.ty) {
            if !matches!(subpattern, Pattern::Wildcard) {
                return Err(Error::Unsupported(
                    "constructor type parameters in match patterns currently support only `_`"
                        .to_string(),
                ));
            }
            continue;
        }
        let ty = resolved
            .next()
            .ok_or_else(|| Error::Unsupported("missing RC field type".into()))?;
        let value = dynamic_rc_field_value(ty, heap_slot, byte_offset, state, program)?;
        byte_offset += dynamic_rc_field_size(ty, state)?;
        match subpattern {
            Pattern::Wildcard => {}
            Pattern::Bind(name) => {
                bindings.insert(name.clone(), value);
            }
            Pattern::Constructor { .. } => {
                return Err(Error::Unsupported(
                    "nested runtime constructor patterns are not supported".to_string(),
                ));
            }
        }
    }
    if subpattern_iter.next().is_some() {
        return Err(Error::Unsupported(format!(
            "constructor `{}::{}` pattern has too many fields",
            expected.type_name, expected.constructor_name
        )));
    }
    Ok((expected.tag, bindings))
}

fn dynamic_rc_field_value(
    ty: &Term,
    heap_slot: usize,
    byte_offset: i32,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    if is_simple_term_path(ty, "i64") {
        return super::aggregate_storage::load_field(
            ty,
            heap_slot,
            byte_offset,
            &mut state.child_scope(),
            program,
        );
    }
    if is_simple_term_path(ty, "i32") {
        return Ok(Value::I32(I32Expr::HeapLoadI32 {
            heap_slot,
            byte_offset,
        }));
    }
    if let Some(type_name) = runtime_rc_type_name(ty, state) {
        let field_heap_slot = allocate_heap_slot(program);
        program.operations.push(Operation::HeapLoadPtr {
            dest_heap_slot: field_heap_slot,
            source_heap_slot: heap_slot,
            byte_offset,
        });
        return Ok(Value::Constructor(ConstructorValue {
            value_type: Some(ty.clone()),
            type_name,
            constructor_name: String::new(),
            heap_slot: Some(field_heap_slot),
            runtime_tag: true,
            fields: Vec::new(),
        }));
    }
    Err(Error::Unsupported(
        "runtime `type(rc)` matches currently support integer and nested RC payload fields"
            .to_string(),
    ))
}

fn dynamic_rc_field_size(ty: &Term, state: &LoweringState) -> Result<i32> {
    if is_simple_term_path(ty, "i64") {
        return Ok(8);
    }
    if is_simple_term_path(ty, "i32") {
        return Ok(4);
    }
    if runtime_rc_type_name(ty, state).is_some() {
        return Ok(8);
    }
    Err(Error::Unsupported(
        "runtime `type(rc)` matches currently support integer and nested RC payload fields"
            .to_string(),
    ))
}

fn runtime_rc_type_name(ty: &Term, state: &LoweringState) -> Option<String> {
    let (type_name, _) = super::aggregate_storage::nominal(ty).ok()?;
    state
        .constructors
        .values()
        .any(|constructor| constructor.is_rc && constructor.type_name == type_name)
        .then(|| type_name.to_string())
}

fn simple_nominal_type_name(term: &Term) -> Option<&str> {
    match term {
        Term::Path(path)
            if path.token_keyword_package.is_none()
                && path.segments.len() == 1
                && !is_simple_term_path(term, "i32") =>
        {
            Some(path.segments[0].lexeme.as_str())
        }
        _ => None,
    }
}

fn is_simple_term_path(term: &Term, expected: &str) -> bool {
    matches!(
        term,
        Term::Path(path)
            if path.token_keyword_package.is_none()
                && path.segments.len() == 1
                && path.segments[0].lexeme == expected
    )
}

pub(super) fn pattern_match_bindings(
    pattern: &Pattern,
    value: &Value,
    constructors: &HashMap<String, ConstructorSignature>,
) -> Result<Option<HashMap<String, Value>>> {
    match pattern {
        Pattern::Wildcard => Ok(Some(HashMap::new())),
        Pattern::Bind(name) => {
            let mut bindings = HashMap::new();
            bindings.insert(name.clone(), value.clone());
            Ok(Some(bindings))
        }
        Pattern::Constructor { path, subpatterns } => {
            let expected = lower_constructor_value(path, constructors)?;
            let Value::Constructor(actual) = value else {
                return Ok(None);
            };

            if actual.type_name != expected.type_name
                || actual.constructor_name != expected.constructor_name
            {
                return Ok(None);
            }

            let mut bindings = HashMap::new();
            let mut subpattern_iter = subpatterns.iter();
            let mut field_iter = actual.fields.iter();
            for parameter in &expected.parameters {
                if is_type_universe_annotation(&parameter.ty) {
                    let Some(subpattern) = subpattern_iter.next() else {
                        return Ok(None);
                    };
                    if !matches!(subpattern, Pattern::Wildcard) {
                        return Err(Error::Unsupported(
                            "constructor type parameters in match patterns currently support only `_`"
                                .to_string(),
                        ));
                    }
                    continue;
                }

                let Some(subpattern) = subpattern_iter.next() else {
                    return Ok(None);
                };
                let Some(field) = field_iter.next() else {
                    return Ok(None);
                };
                let _ = actual.heap_slot;
                let field_value: Value = field.clone();
                let Some(sub_bindings) =
                    pattern_match_bindings(subpattern, &field_value, constructors)?
                else {
                    return Ok(None);
                };
                bindings.extend(sub_bindings);
            }
            if subpattern_iter.next().is_some() || field_iter.next().is_some() {
                return Ok(None);
            }
            Ok(Some(bindings))
        }
    }
}

fn lower_constructor_application(
    callee: &Term,
    arguments: &[Term],
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Term::Path(path) = callee else {
        return Ok(None);
    };
    let signature = match lower_constructor_value(path, &state.constructors) {
        Ok(signature) => signature,
        Err(Error::Unsupported(_)) => return Ok(None),
        Err(error) => return Err(error),
    };

    let normalized_arguments = normalize_numeric_literal_arguments(arguments);
    if signature.parameters.len() != normalized_arguments.len() {
        return Err(Error::Unsupported(format!(
            "constructor `{}::{}` must receive exactly {} arguments",
            signature.type_name,
            signature.constructor_name,
            signature.parameters.len()
        )));
    }

    let mut fields = Vec::with_capacity(normalized_arguments.len());
    let mut type_bindings = HashMap::new();
    for (parameter, argument) in signature.parameters.iter().zip(normalized_arguments.iter()) {
        let parameter_ty = substitute_type_bindings(&parameter.ty, &type_bindings);
        let value = if is_type_universe_annotation(&parameter_ty) {
            Value::Type(resolve_type_argument(argument, state))
        } else {
            lower_pure_value(argument, state, program)?
        };
        validate_value_against_type(&value, &parameter_ty, program)?;
        if let (Some(name), Value::Type(ty)) = (&parameter.name, &value) {
            type_bindings.insert(name.clone(), ty.clone());
        }
        if !matches!(value, Value::Type(_)) {
            fields.push(value);
        }
    }

    let base_type = Term::Path(PathExpression {
        token_keyword_package: None,
        segments: vec![path.segments[0].clone()],
    });
    let arguments: Vec<_> = signature
        .parameters
        .iter()
        .filter(|p| is_type_universe_annotation(&p.ty))
        .filter_map(|p| {
            p.name
                .as_ref()
                .and_then(|name| type_bindings.get(name))
                .cloned()
        })
        .collect();
    let value_type = if arguments.is_empty() {
        base_type
    } else {
        Term::Application {
            callee: Box::new(base_type),
            arguments,
        }
    };
    if signature.is_rc {
        let heap_slot = allocate_heap_slot(program);
        let object_len = 8 + fields
            .iter()
            .map(|field| match field {
                Value::I32(_) => Ok(4),
                Value::I64(_) => Ok(8),
                Value::Constructor(ConstructorValue {
                    heap_slot: Some(_), ..
                })
                | Value::Struct(StructValue {
                    heap_slot: Some(_), ..
                }) => Ok(8),
                Value::Constructor(ConstructorValue {
                    heap_slot: None, ..
                })
                | Value::Struct(StructValue {
                    heap_slot: None, ..
                }) => Ok(0),
                _ => Err(Error::Unsupported(
                    "`type(rc)` currently supports only integer, nested `type(rc)`, and compile-time constructor payload fields"
                        .to_string(),
                )),
            })
            .collect::<Result<Vec<_>>>()?
            .into_iter()
            .sum::<i32>();
        program.operations.push(Operation::Mmap {
            len: I32Expr::Literal(object_len),
            result_slot: heap_slot,
        });
        program.operations.push(Operation::HeapStoreI32 {
            heap_slot,
            byte_offset: 0,
            value: I32Expr::Literal(signature.tag),
        });
        program.operations.push(Operation::HeapStoreI32 {
            heap_slot,
            byte_offset: 4,
            value: I32Expr::Literal(1),
        });
        let mut byte_offset = 8;
        for field in &fields {
            match field {
                Value::I32(value) => {
                    program.operations.push(Operation::HeapStoreI32 {
                        heap_slot,
                        byte_offset,
                        value: value.clone(),
                    });
                    byte_offset += 4;
                }
                Value::I64(value) => {
                    program.operations.push(Operation::HeapStoreI64 {
                        heap_slot,
                        byte_offset,
                        value: value.clone(),
                    });
                    byte_offset += 8;
                }
                Value::Constructor(ConstructorValue {
                    heap_slot: Some(source_heap_slot),
                    ..
                })
                | Value::Struct(StructValue {
                    heap_slot: Some(source_heap_slot),
                    ..
                }) => {
                    retain_rc_heap_slot(*source_heap_slot, program);
                    program.operations.push(Operation::HeapStorePtr {
                        heap_slot,
                        byte_offset,
                        source_heap_slot: *source_heap_slot,
                    });
                    byte_offset += 8;
                }
                Value::Constructor(ConstructorValue {
                    heap_slot: None, ..
                })
                | Value::Struct(StructValue {
                    heap_slot: None, ..
                }) => {}
                _ => {
                    return Err(Error::Unsupported(
                        "`type(rc)` currently supports only integer, nested `type(rc)`, and compile-time constructor payload fields"
                            .to_string(),
                    ));
                }
            }
        }

        return Ok(Some(Value::Constructor(ConstructorValue {
            value_type: Some(value_type),
            type_name: signature.type_name,
            constructor_name: signature.constructor_name,
            heap_slot: Some(heap_slot),
            runtime_tag: false,
            fields,
        })));
    }

    Ok(Some(Value::Constructor(ConstructorValue {
        value_type: Some(value_type),
        type_name: signature.type_name,
        constructor_name: signature.constructor_name,
        heap_slot: None,
        runtime_tag: false,
        fields,
    })))
}

fn lower_pure_function_call(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return Ok(None);
    }

    let name = path.segments[0].lexeme.as_str();
    let Some(function) = state.functions.get(name).cloned() else {
        return Ok(None);
    };
    if state.environment.contains_key(name) {
        return Ok(None);
    }
    let normalized_arguments = normalize_numeric_literal_arguments(arguments);
    if function.parameters.len() != normalized_arguments.len() {
        return Err(Error::Unsupported(format!(
            "pure function `{name}` must receive exactly {} arguments",
            function.parameters.len()
        )));
    }

    let mut scoped_state = state.child_scope();
    scoped_state.loop_context = None;
    scoped_state.io_effect_allowed = false;
    scoped_state.pure_function_call_stack.push(name.to_string());
    let mut type_bindings = HashMap::new();
    for (parameter, argument) in function.parameters.iter().zip(normalized_arguments.iter()) {
        let parameter_ty = substitute_type_bindings(&parameter.ty, &type_bindings);
        let value = if is_type_universe_annotation(&parameter_ty) {
            Value::Type(resolve_type_argument(argument, state))
        } else {
            lower_pure_value(argument, state, program)?
        };
        validate_value_against_type(&value, &parameter_ty, program)?;
        if let Value::Type(ty) = &value {
            type_bindings.insert(parameter.name.clone(), ty.clone());
        }
        scoped_state
            .environment
            .insert(parameter.name.clone(), value);
    }
    if state
        .pure_function_call_stack
        .iter()
        .any(|active| active == name)
        && !recursive_call_is_structurally_smaller(&function.parameters, state, &scoped_state)
    {
        return lower_runtime_pure_function_call(
            name,
            &function,
            &scoped_state,
            state,
            program,
            &type_bindings,
        );
    }

    let value = lower_pure_block_value(&function.body, &scoped_state, program)?;
    let result_ty = substitute_type_bindings(&function.result_ty, &type_bindings);
    validate_value_against_type(&value, &result_ty, program)
        .map_err(|e| Error::Unsupported(format!("function `{name}` result: {e}")))?;
    Ok(Some(value))
}

fn lower_runtime_pure_function_call(
    name: &str,
    function: &super::declarations::PureFunction,
    bound_state: &LoweringState,
    state: &LoweringState,
    program: &mut LoweredProgram,
    type_bindings: &HashMap<String, Term>,
) -> Result<Option<Value>> {
    // Reuse the arguments already evaluated for this call. Re-lowering here
    // would execute tuple element computations twice on the recursive path.
    let arguments = function
        .parameters
        .iter()
        .map(|parameter| {
            if is_type_universe_annotation(&parameter.ty) {
                return Err(Error::Unsupported(
                    "runtime recursive pure functions with type parameters are not supported"
                        .into(),
                ));
            }
            internal_call_argument(&bound_state.environment[&parameter.name])
        })
        .collect::<Result<Vec<_>>>()?;
    ensure_internal_pure_function(name, function, state, program, type_bindings)?;

    let result_ty = substitute_type_bindings(&function.result_ty, type_bindings);
    let (result, value) = internal_parameter_slot(&result_ty, state, program)?;
    program.operations.push(Operation::CallInternal {
        name: name.to_string(),
        arguments,
        result: Some(result),
    });
    Ok(Some(value))
}

fn ensure_internal_pure_function(
    name: &str,
    function: &super::declarations::PureFunction,
    state: &LoweringState,
    program: &mut LoweredProgram,
    type_bindings: &HashMap<String, Term>,
) -> Result<()> {
    if program
        .operations
        .iter()
        .any(|operation| matches!(operation, Operation::InternalFunction { name: existing, .. } if existing == name))
    {
        return Ok(());
    }

    let placeholder_index = program.operations.len();
    program.operations.push(Operation::InternalFunction {
        name: name.to_string(),
        parameters: Vec::new(),
        body_operations: Vec::new(),
    });

    let mut scoped_state = state.child_scope();
    scoped_state.loop_context = None;
    scoped_state.io_effect_allowed = false;
    scoped_state.pure_function_call_stack.push(name.to_string());
    let parameters = bind_internal_parameters(&function.parameters, &mut scoped_state, program)?;

    let operation_start = program.operations.len();
    let value = lower_pure_block_value(&function.body, &scoped_state, program)?;
    let result_ty = substitute_type_bindings(&function.result_ty, type_bindings);
    validate_value_against_type(&value, &result_ty, program)
        .map_err(|e| Error::Unsupported(format!("function `{name}` result: {e}")))?;
    let return_value = internal_return_argument(&value)?;
    let mut body_operations = program.operations.split_off(operation_start);
    let functions = take_internal_functions(&mut body_operations);
    program.operations.extend(functions);
    body_operations.push(Operation::ReturnInternal {
        value: Some(return_value),
    });
    program.operations[placeholder_index] = Operation::InternalFunction {
        name: name.to_string(),
        parameters,
        body_operations,
    };
    Ok(())
}

fn bind_internal_parameters(
    parameters: &[super::declarations::PureFunctionParameter],
    scoped_state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Vec<InternalAbiValue>> {
    let mut lowered = Vec::with_capacity(parameters.len());
    for parameter in parameters {
        if is_type_universe_annotation(&parameter.ty) {
            return Err(Error::Unsupported(
                "runtime recursive pure functions with type parameters are not supported"
                    .to_string(),
            ));
        }
        let (abi, value) = internal_parameter_slot(&parameter.ty, scoped_state, program)?;
        scoped_state
            .environment
            .insert(parameter.name.clone(), value);
        lowered.push(abi);
    }
    Ok(lowered)
}

pub(super) fn internal_parameter_slot(
    ty: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<(InternalAbiValue, Value)> {
    let ty = super::ungroup(ty);
    if super::copy_adt::supported(ty, state) {
        return super::copy_adt::slots(ty, state, program);
    }
    if let Some(payload) = super::owned_rc::payload_type(ty) {
        let heap_slot = allocate_heap_slot(program);
        return Ok((
            InternalAbiValue::HeapPtr(heap_slot),
            Value::Rc {
                payload: payload.clone(),
                heap_slot,
            },
        ));
    }
    if matches!(ty, Term::Unit) {
        return Ok((InternalAbiValue::Aggregate(vec![]), Value::Unit));
    }
    if let Term::Tuple(elements) = ty {
        let mut abi = Vec::new();
        let mut values = Vec::new();
        for ty in elements {
            let (a, v) = internal_parameter_slot(ty, state, program)?;
            abi.push(a);
            values.push(v);
        }
        return Ok((InternalAbiValue::Aggregate(abi), Value::Tuple(values)));
    }
    if let Some(name) = simple_nominal_type_name(ty) {
        if let Some(signature) = state.structs.get(name) {
            if !signature.is_rc {
                if !state.owned_values {
                    super::loops::validate_struct_layout(name, &state.structs)?;
                }
                let mut abi = Vec::new();
                let mut fields = Vec::new();
                for field in &signature.fields {
                    let (a, value) = internal_parameter_slot(&field.ty, state, program)?;
                    abi.push(a);
                    fields.push(crate::ir::StructFieldValue {
                        name: field.name.clone(),
                        value,
                    });
                }
                return Ok((
                    InternalAbiValue::Aggregate(abi),
                    Value::Struct(StructValue {
                        type_name: name.into(),
                        heap_slot: None,
                        fields,
                    }),
                ));
            }
        }
    }
    if state.owned_values
        && let Some((element_type, kind, len)) = super::owned::array_type(ty, state)?
    {
        let mut scoped = state.child_scope();
        super::loops::sync_slots(&mut scoped, program);
        let slot = scoped.allocate_array(element_type, kind, len, program);
        return Ok((
            InternalAbiValue::Aggregate(vec![
                InternalAbiValue::ArrayField { slot, offset: 0 },
                InternalAbiValue::ArrayField { slot, offset: 8 },
            ]),
            Value::Array {
                slot,
                element_type,
                kind,
            },
        ));
    }
    if state.owned_values && is_simple_term_path(ty, "StaticBytes") {
        let mut scoped = state.child_scope();
        super::loops::sync_slots(&mut scoped, program);
        let slot = scoped.allocate_array(
            crate::ir::ArrayElementType::U8,
            crate::ir::ArrayKind::Dynamic,
            0,
            program,
        );
        return Ok((
            InternalAbiValue::Aggregate(vec![
                InternalAbiValue::ArrayField { slot, offset: 0 },
                InternalAbiValue::ArrayField { slot, offset: 8 },
            ]),
            Value::StaticBytes { slot },
        ));
    }
    if is_simple_term_path(ty, "f32") {
        let slot = program.f32_slots;
        program.f32_slots += 1;
        return Ok((
            InternalAbiValue::F32(slot),
            Value::F32(F32Expr::Local(slot)),
        ));
    }
    if is_simple_term_path(ty, "FileDescriptor") {
        let slot = program.i32_slots;
        program.i32_slots += 1;
        return Ok((
            InternalAbiValue::I32(slot),
            Value::FileDescriptor(I32Expr::Local(slot)),
        ));
    }
    if is_simple_term_path(ty, "i32") {
        let slot = program.i32_slots;
        program.i32_slots += 1;
        return Ok((
            InternalAbiValue::I32(slot),
            Value::I32(I32Expr::Local(slot)),
        ));
    }
    if is_simple_term_path(ty, "i64") {
        let slot = program.i64_slots;
        program.i64_slots += 1;
        return Ok((
            InternalAbiValue::I64(slot),
            Value::I64(I64Expr::Local(slot)),
        ));
    }
    if is_simple_term_path(ty, "u8") {
        let slot = program.u8_slots;
        program.u8_slots += 1;
        return Ok((InternalAbiValue::U8(slot), Value::U8(U8Expr::Local(slot))));
    }
    if is_simple_term_path(ty, "bool") {
        let slot = program.bool_slots;
        program.bool_slots += 1;
        return Ok((
            InternalAbiValue::Bool(slot),
            Value::Bool(ConditionExpr::Local(slot)),
        ));
    }
    if let Ok((name, _)) = super::aggregate_storage::nominal(ty)
        && state.constructors.values().any(|c| c.type_name == name)
        && !super::aggregate_storage::uses_native_rc(ty, state)
    {
        let heap_slot = allocate_heap_slot(program);
        return Ok((
            InternalAbiValue::HeapPtr(heap_slot),
            Value::StoredAdt {
                ty: ty.clone(),
                heap_slot,
            },
        ));
    }
    let heap_slot = allocate_heap_slot(program);
    Ok((
        InternalAbiValue::HeapPtr(heap_slot),
        Value::Constructor(ConstructorValue {
            value_type: Some(ty.clone()),
            type_name: simple_nominal_type_name(ty).unwrap_or("").to_string(),
            constructor_name: String::new(),
            heap_slot: Some(heap_slot),
            runtime_tag: true,
            fields: Vec::new(),
        }),
    ))
}

pub(super) fn internal_call_argument(value: &Value) -> Result<InternalCallArgument> {
    match value {
        Value::CopyAdt { value, .. } => internal_call_argument(value),
        Value::StaticBytes { slot } | Value::Array { slot, .. } => {
            Ok(InternalCallArgument::Aggregate(vec![
                InternalCallArgument::ArrayField {
                    slot: *slot,
                    offset: 0,
                },
                InternalCallArgument::ArrayField {
                    slot: *slot,
                    offset: 8,
                },
            ]))
        }
        Value::Rc { heap_slot, .. } | Value::StoredAdt { heap_slot, .. } => {
            Ok(InternalCallArgument::HeapPtr(*heap_slot))
        }

        Value::Unit => Ok(InternalCallArgument::Aggregate(vec![])),
        Value::Tuple(values) => Ok(InternalCallArgument::Aggregate(
            values
                .iter()
                .map(internal_call_argument)
                .collect::<Result<_>>()?,
        )),
        Value::Struct(value) if value.heap_slot.is_none() => Ok(InternalCallArgument::Aggregate(
            value
                .fields
                .iter()
                .map(|field| internal_call_argument(&field.value))
                .collect::<Result<_>>()?,
        )),
        Value::F32(expr) => Ok(InternalCallArgument::F32(expr.clone())),
        Value::FileDescriptor(expr) | Value::I32(expr) => {
            Ok(InternalCallArgument::I32(expr.clone()))
        }
        Value::I64(expr) => Ok(InternalCallArgument::I64(expr.clone())),
        Value::U8(expr) => Ok(InternalCallArgument::U8(expr.clone())),
        Value::Bool(expr) => Ok(InternalCallArgument::Bool(expr.clone())),
        Value::Constructor(ConstructorValue {
            heap_slot: Some(slot),
            ..
        })
        | Value::Struct(StructValue {
            heap_slot: Some(slot),
            ..
        }) => Ok(InternalCallArgument::HeapPtr(*slot)),
        _ => Err(Error::Unsupported(
            "runtime recursive pure functions support only scalar and `type(rc)` arguments"
                .to_string(),
        )),
    }
}

fn internal_return_argument(value: &Value) -> Result<InternalCallArgument> {
    internal_call_argument(value)
}

fn recursive_call_is_structurally_smaller(
    parameters: &[super::declarations::PureFunctionParameter],
    caller_state: &LoweringState,
    callee_state: &LoweringState,
) -> bool {
    parameters.iter().any(|parameter| {
        let Some(caller_value) = caller_state.environment.get(&parameter.name) else {
            return false;
        };
        let Some(callee_value) = callee_state.environment.get(&parameter.name) else {
            return false;
        };
        match (
            finite_static_constructor_size(caller_value),
            finite_static_constructor_size(callee_value),
        ) {
            (Some(caller_size), Some(callee_size)) => callee_size < caller_size,
            _ => false,
        }
    })
}

fn finite_static_constructor_size(value: &Value) -> Option<usize> {
    match value {
        Value::Constructor(constructor) => {
            if constructor.runtime_tag {
                return None;
            }
            let mut size = 1;
            for field in &constructor.fields {
                size += finite_static_value_size(field)?;
            }
            Some(size)
        }
        Value::Struct(struct_value) => {
            let mut size = 1;
            for field in &struct_value.fields {
                size += finite_static_value_size(&field.value)?;
            }
            Some(size)
        }
        _ => None,
    }
}

fn finite_static_value_size(value: &Value) -> Option<usize> {
    match value {
        Value::I32(_)
        | Value::I64(_)
        | Value::F32(_)
        | Value::U8(_)
        | Value::Bool(_)
        | Value::Unit
        | Value::Type(_)
        | Value::StaticSlice { .. } => Some(1),
        Value::Constructor(_) | Value::Struct(_) => finite_static_constructor_size(value),
        _ => None,
    }
}

fn lower_io_function_call_value(
    term: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    if !state.io_effect_allowed {
        return Ok(None);
    }

    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return Ok(None);
    }

    let name = path.segments[0].lexeme.as_str();
    if state.environment.contains_key(name) {
        return Ok(None);
    }
    let Some(function) = state.statement_functions.get(name).cloned() else {
        return Ok(None);
    };
    if !statement_function_has_io_effect(&function) {
        return Ok(None);
    }

    let normalized_arguments = normalize_numeric_literal_arguments(arguments);
    if function.parameters.len() != normalized_arguments.len() {
        return Err(Error::Unsupported(format!(
            "function `{name}` must receive exactly {} arguments",
            function.parameters.len()
        )));
    }

    let mut scoped_state = state.child_scope();
    scoped_state.loop_context = None;
    scoped_state.io_effect_allowed = true;
    push_statement_function_call(&mut scoped_state, name)?;
    let mut type_bindings = HashMap::new();
    for (parameter, argument) in function.parameters.iter().zip(normalized_arguments.iter()) {
        let parameter_ty = substitute_type_bindings(&parameter.ty, &type_bindings);
        let value = if is_type_universe_annotation(&parameter_ty) {
            Value::Type(resolve_type_argument(argument, state))
        } else {
            lower_pure_value(argument, state, program)?
        };
        validate_value_against_type(&value, &parameter_ty, program)?;
        if let Value::Type(ty) = &value {
            type_bindings.insert(parameter.name.clone(), ty.clone());
        }
        scoped_state
            .environment
            .insert(parameter.name.clone(), value);
    }

    let value = lower_pure_block_value(&function.body, &scoped_state, program)?;
    let result_ty = substitute_type_bindings(&function.result_ty, &type_bindings);
    validate_value_against_type(&value, &result_ty, program)
        .map_err(|e| Error::Unsupported(format!("function `{name}` result: {e}")))?;
    Ok(Some(value))
}

fn resolve_type_argument(term: &Term, state: &LoweringState) -> Term {
    let Term::Path(path) = term else {
        return term.clone();
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return term.clone();
    }
    match state.environment.get(&path.segments[0].lexeme) {
        Some(Value::Type(bound)) => bound.clone(),
        _ => term.clone(),
    }
}

pub(super) fn substitute_type_bindings(term: &Term, type_bindings: &HashMap<String, Term>) -> Term {
    match term {
        Term::Path(path)
            if path.token_keyword_package.is_none()
                && path.segments.len() == 1
                && type_bindings.contains_key(&path.segments[0].lexeme) =>
        {
            type_bindings[&path.segments[0].lexeme].clone()
        }
        Term::Tuple(elements) => Term::Tuple(
            elements
                .iter()
                .map(|element| substitute_type_bindings(element, type_bindings))
                .collect(),
        ),
        Term::Group(inner) => Term::Group(Box::new(substitute_type_bindings(inner, type_bindings))),
        Term::Application { callee, arguments } => Term::Application {
            callee: Box::new(substitute_type_bindings(callee, type_bindings)),
            arguments: arguments
                .iter()
                .map(|argument| substitute_type_bindings(argument, type_bindings))
                .collect(),
        },
        Term::Arrow(arrow) => Term::Arrow(ArrowTerm {
            parameter: match &arrow.parameter {
                ArrowParameter::Binder(binder) => ArrowParameter::Binder(TypedBinder {
                    name: binder.name.clone(),
                    ty: Box::new(substitute_type_bindings(&binder.ty, type_bindings)),
                }),
                ArrowParameter::Domain(domain) => ArrowParameter::Domain(Box::new(
                    substitute_type_bindings(domain, type_bindings),
                )),
            },
            result: Box::new(substitute_type_bindings(&arrow.result, type_bindings)),
        }),
        Term::Forall(forall) => Term::Forall(ForallTerm {
            binder: TypedBinder {
                name: forall.binder.name.clone(),
                ty: Box::new(substitute_type_bindings(&forall.binder.ty, type_bindings)),
            },
            body: Box::new(substitute_type_bindings(&forall.body, type_bindings)),
        }),
        _ => term.clone(),
    }
}

pub(super) fn lower_pure_block_value(
    block: &Block,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let (value, _) = lower_value_block(block, state, program, false)?;
    Ok(value)
}

pub(super) fn lower_value_block(
    block: &Block,
    state: &LoweringState,
    program: &mut LoweredProgram,
    if_branch: bool,
) -> Result<(Value, bool)> {
    let mut scoped_state = state.child_scope();

    let mut terminated = false;
    for statement in &block.statements {
        if terminated {
            return Err(super::statements_after_termination_error(
                &program.operations,
            ));
        }
        if let Statement::Let(binding) = statement
            && binding.operator == neco_rs_parser::LetOperator::Equals
        {
            // Retain pure-call lowering (including runtime recursion) rather than
            // routing these calls through the statement-function inliner.
            if matches!(
                super::ungroup(&binding.value),
                Term::If(_) | Term::Loop(_) | Term::Block(_) | Term::Tuple(_)
            ) {
                super::ensure_not_effectful_let_value(&binding.value, &scoped_state)?;
            }
            super::ensure_no_nested_io_effects(&binding.value, &scoped_state)?;
            let start = program.operations.len();
            let value = lower_pure_value(&binding.value, &scoped_state, program)?;
            terminated = super::if_values::operations_terminate(&program.operations[start..]);
            let ty = substitute_type_bindings(
                &binding.ty,
                &super::type_bindings_from_environment(&scoped_state.environment),
            );
            if !binding.inferred {
                validate_value_against_type(&value, &ty, program)?;
            }
            bind_pattern(&binding.binder, value, &mut scoped_state.environment)?;
        } else {
            let start = program.operations.len();
            terminated = lower_statement(statement, &mut scoped_state, program)?;
            if if_branch {
                terminated |= super::if_values::operations_terminate(&program.operations[start..]);
            }
        }
    }
    if terminated {
        if if_branch {
            if block.tail.is_some() {
                return Err(super::statements_after_termination_error(
                    &program.operations,
                ));
            }
            return Ok((Value::Unit, true));
        }
        return Err(Error::Unsupported(
            "value block must return a value rather than exit its enclosing loop".to_string(),
        ));
    }
    let Some(tail) = block.tail.as_deref() else {
        if if_branch {
            return Ok((Value::Unit, false));
        }
        return Err(Error::Unsupported(
            "pure function bodies must end with a value expression".to_string(),
        ));
    };
    let start = program.operations.len();
    let value = if if_branch && let Term::Block(block) = super::ungroup(tail) {
        lower_value_block(block, &scoped_state, program, true)?.0
    } else {
        lower_pure_value(tail, &scoped_state, program)?
    };
    Ok((
        value,
        super::if_values::operations_terminate(&program.operations[start..]),
    ))
}

pub(super) fn lower_function_call_statement(
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<bool>> {
    let Some((function, normalized_arguments, name)) = resolve_function_call(term, state)? else {
        return Ok(None);
    };
    ensure_function_effect_allowed(&function, name, state)?;
    if state.owned_values && function.effect.is_none() {
        let value = lower_pure_function_call(term, state, program)?
            .ok_or_else(|| Error::Unsupported("expected pure function".into()))?;
        validate_value_against_type(&value, &Term::Unit, program)?;
        return Ok(Some(false));
    }

    let (mut scoped_state, type_bindings) =
        bind_function_arguments(&function.parameters, &normalized_arguments, state, program)?;
    scoped_state.loop_context = None;
    scoped_state.io_effect_allowed = statement_function_has_io_effect(&function);
    push_statement_function_call(&mut scoped_state, name)?;

    let mut terminated =
        lower_function_body_statements(&function.body, &mut scoped_state, program)?;
    if let Some(tail) = function.body.tail.as_deref()
        && matches!(super::ungroup(tail), Term::If(_))
    {
        if terminated {
            return Err(super::statements_after_termination_error(
                &program.operations,
            ));
        }
        super::ensure_no_nested_io_effects(tail, &scoped_state)?;
        let start = program.operations.len();
        let value = lower_pure_value(tail, &scoped_state, program)?;
        validate_value_against_type(
            &value,
            &substitute_type_bindings(&function.result_ty, &type_bindings),
            program,
        )?;
        terminated = super::if_values::operations_terminate(&program.operations[start..]);
    }
    state.merge_allocations_from(&scoped_state);

    Ok(Some(terminated))
}

pub(super) fn lower_function_call_value(
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let Some((function, normalized_arguments, name)) = resolve_function_call(term, state)? else {
        return Ok(None);
    };
    ensure_function_effect_allowed(&function, name, state)?;
    if state.owned_values && function.effect.is_none() {
        return lower_pure_function_call(term, state, program);
    }

    let (mut scoped_state, type_bindings) =
        bind_function_arguments(&function.parameters, &normalized_arguments, state, program)?;
    scoped_state.loop_context = None;
    scoped_state.io_effect_allowed = statement_function_has_io_effect(&function);
    push_statement_function_call(&mut scoped_state, name)?;

    let terminated = lower_function_body_statements(&function.body, &mut scoped_state, program)?;
    if terminated {
        return Err(Error::Unsupported(format!(
            "function `{name}` used as a value cannot terminate before returning"
        )));
    }

    let Some(tail) = function.body.tail.as_deref() else {
        return Err(Error::Unsupported(format!(
            "function `{name}` body must end with a value expression"
        )));
    };
    super::ensure_no_nested_io_effects(tail, &scoped_state)?;
    let value = lower_pure_value(tail, &scoped_state, program)?;
    let result_ty = substitute_type_bindings(&function.result_ty, &type_bindings);
    validate_value_against_type(&value, &result_ty, program)
        .map_err(|e| Error::Unsupported(format!("function `{name}` result: {e}")))?;
    state.merge_allocations_from(&scoped_state);

    Ok(Some(value))
}

fn ensure_function_effect_allowed(
    function: &StatementFunction,
    name: &str,
    state: &LoweringState,
) -> Result<()> {
    if !statement_function_has_io_effect(function) || state.io_effect_allowed {
        return Ok(());
    }
    Err(Error::Unsupported(format!(
        "function `{name}` requires `#with IO`"
    )))
}

fn statement_function_has_io_effect(function: &StatementFunction) -> bool {
    function.effect.as_deref() == Some("IO")
}

fn push_statement_function_call(state: &mut LoweringState, name: &str) -> Result<()> {
    if let Some(start) = state
        .statement_function_call_stack
        .iter()
        .position(|active| active == name)
    {
        let mut cycle = state.statement_function_call_stack[start..].to_vec();
        cycle.push(name.to_string());
        return Err(Error::Unsupported(format!(
            "recursive statement function calls are not supported: {}",
            cycle.join(" -> ")
        )));
    }
    state.statement_function_call_stack.push(name.to_string());
    Ok(())
}

fn resolve_function_call<'a>(
    term: &'a Term,
    state: &LoweringState,
) -> Result<Option<(StatementFunction, Vec<Term>, &'a str)>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return Ok(None);
    }

    let name = path.segments[0].lexeme.as_str();
    if state.environment.contains_key(name) {
        return Ok(None);
    }
    let Some(function) = state.statement_functions.get(name).cloned() else {
        return Ok(None);
    };

    let normalized_arguments = normalize_numeric_literal_arguments(arguments);
    if function.parameters.len() != normalized_arguments.len() {
        return Err(Error::Unsupported(format!(
            "function `{name}` must receive exactly {} arguments",
            function.parameters.len()
        )));
    }

    Ok(Some((function, normalized_arguments, name)))
}

fn bind_function_arguments(
    parameters: &[StatementFunctionParameter],
    normalized_arguments: &[Term],
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<(LoweringState, HashMap<String, Term>)> {
    let mut scoped_state = state.child_scope();
    scoped_state.loop_context = None;
    let mut type_bindings = HashMap::new();
    for (parameter, argument) in parameters.iter().zip(normalized_arguments.iter()) {
        let parameter_ty = substitute_type_bindings(&parameter.ty, &type_bindings);
        let value = if is_type_universe_annotation(&parameter_ty) {
            Value::Type(resolve_type_argument(argument, state))
        } else {
            lower_pure_value(argument, state, program)?
        };
        validate_value_against_type(&value, &parameter_ty, program)?;
        if let Value::Type(ty) = &value {
            type_bindings.insert(parameter.name.clone(), ty.clone());
        }
        scoped_state
            .environment
            .insert(parameter.name.clone(), value);
    }
    Ok((scoped_state, type_bindings))
}

fn lower_function_body_statements(
    body: &Block,
    scoped_state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let mut terminated = false;
    for statement in &body.statements {
        if terminated {
            return Err(Error::Unsupported(
                "statements after `IO::sys_exit` are not supported".to_string(),
            ));
        }
        terminated = lower_statement(statement, scoped_state, program)?;
    }
    Ok(terminated)
}
