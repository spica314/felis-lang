//! Copyable ADTs use a tag and inline variant fields, never a shared owned box.
use super::{LoweringState, aggregate_storage as storage, loops, pure, typecheck};
use crate::{Error, Result, effect::Value, ir::*};
use neco_rs_parser::{MatchExpression, Term};

pub(super) fn supported(ty: &Term, state: &LoweringState) -> bool {
    state.owned_values
        && storage::nominal(ty)
            .is_ok_and(|(n, _)| state.constructors.values().any(|c| c.type_name == n))
        && super::ownership::linear_type(ty, state).is_ok_and(|linear| !linear)
}
fn signatures(
    ty: &Term,
    state: &LoweringState,
) -> Result<Vec<super::declarations::ConstructorSignature>> {
    let (name, _) = storage::nominal(ty)?;
    let mut values: Vec<_> = state
        .constructors
        .values()
        .filter(|c| c.type_name == name)
        .cloned()
        .collect();
    values.sort_by_key(|c| c.tag);
    Ok(values)
}
pub(super) fn layout(ty: &Term, state: &LoweringState) -> Result<Term> {
    let mut t = super::ungroup(ty);
    if let Term::Application { callee, .. } = t {
        t = super::ungroup(callee);
    }
    let Term::Path(path) = t else {
        return Err(Error::Unsupported("invalid copy ADT type".into()));
    };
    let mut path = path.clone();
    let mut token = path.segments.last().unwrap().clone();
    token.lexeme = "i32".into();
    path.segments = vec![token];
    path.token_keyword_package = None;
    let mut fields = vec![Term::Path(path)];
    for c in signatures(ty, state)? {
        fields.push(Term::Tuple(storage::fields(&c, ty)?));
    }
    Ok(Term::Tuple(fields))
}
pub(super) fn slots(
    ty: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<(InternalAbiValue, Value)> {
    let (abi, value) = pure::internal_parameter_slot(&layout(ty, state)?, state, program)?;
    Ok((
        abi,
        Value::CopyAdt {
            ty: ty.clone(),
            value: Box::new(value),
        },
    ))
}
fn initialize(value: &Value, program: &mut LoweredProgram) -> Result<()> {
    match value {
        Value::Tuple(values) => {
            for value in values {
                initialize(value, program)?;
            }
        }
        Value::Struct(s) => {
            for f in &s.fields {
                initialize(&f.value, program)?;
            }
        }
        Value::CopyAdt { value, .. } => initialize(value, program)?,
        Value::StaticBytes { slot } => {
            let data_index = intern_data(program, vec![0]);
            program.operations.push(Operation::StaticBytesInit {
                array_slot: *slot,
                data_index,
                len: 0,
            });
        }
        _ => {
            let zero = match value {
                Value::Unit => Value::Unit,
                Value::FileDescriptor(_) => Value::FileDescriptor(I32Expr::Literal(0)),
                Value::I32(_) => Value::I32(I32Expr::Literal(0)),
                Value::I64(_) => Value::I64(I64Expr::Literal(0)),
                Value::F32(_) => Value::F32(F32Expr::LiteralBits(0)),
                Value::U8(_) => Value::U8(U8Expr::Literal(0)),
                Value::Bool(_) => Value::Bool(ConditionExpr::Literal(false)),
                _ => return Err(Error::Unsupported("invalid copy ADT storage".into())),
            };
            loops::store(value, zero, program)?;
        }
    }
    Ok(())
}
pub(super) fn constructor(
    c: ConstructorValue,
    ty: &Term,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let (_, out) = slots(ty, state, program)?;
    let Value::CopyAdt { value, .. } = &out else {
        unreachable!()
    };
    initialize(value, program)?;
    let Value::Tuple(values) = value.as_ref() else {
        unreachable!()
    };
    let signatures = signatures(ty, state)?;
    let (index, signature) = signatures
        .iter()
        .enumerate()
        .find(|(_, s)| s.constructor_name == c.constructor_name)
        .ok_or_else(|| Error::Unsupported("unknown copy ADT constructor".into()))?;
    loops::store(
        &values[0],
        Value::I32(I32Expr::Literal(signature.tag)),
        program,
    )?;
    loops::store(&values[index + 1], Value::Tuple(c.fields), program)?;
    Ok(out)
}
pub(super) fn lower_match(
    expr: &MatchExpression,
    ty: &Term,
    value: &Value,
    state: &LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let Value::Tuple(values) = value else {
        unreachable!()
    };
    let Value::I32(tag) = &values[0] else {
        unreachable!()
    };
    let signatures = signatures(ty, state)?;
    let mut arms = Vec::new();
    let mut result = None;
    let mut scoped_storage = state.child_scope();
    for arm in &expr.arms {
        for (i, c) in signatures.iter().enumerate() {
            let Value::Tuple(fields) = &values[i + 1] else {
                unreachable!()
            };
            let cvalue = Value::Constructor(ConstructorValue {
                type_name: c.type_name.clone(),
                constructor_name: c.constructor_name.clone(),
                fields: fields.clone(),
                value_type: Some(ty.clone()),
                heap_slot: None,
                runtime_tag: false,
            });
            let Some(bindings) =
                pure::pattern_match_bindings(&arm.pattern, &cvalue, &state.constructors)?
            else {
                continue;
            };
            let start = program.operations.len();
            let mut scoped = state.child_scope();
            scoped.environment.extend(bindings);
            let value = pure::lower_pure_value(&arm.result, &scoped, program)?;
            if result.is_none() {
                result = Some(loops::new_storage(&value, &mut scoped_storage, program)?);
            }
            loops::store(result.as_ref().unwrap(), value, program)?;
            let mut ops = program.operations.split_off(start);
            let functions = pure::take_internal_functions(&mut ops);
            program.operations.extend(functions);
            arms.push((c.tag, ops));
        }
    }
    let mut otherwise = vec![Operation::Exit(ExitCodeExpr::I32(I32Expr::Literal(101)))];
    for (expected, ops) in arms.into_iter().rev() {
        otherwise = vec![Operation::If {
            condition: ConditionExpr::I32 {
                kind: ComparisonKind::Eq,
                lhs: tag.clone(),
                rhs: I32Expr::Literal(expected),
            },
            then_operations: ops,
            else_operations: otherwise,
        }];
    }
    program.operations.extend(otherwise);
    result.ok_or_else(|| {
        Error::Unsupported(format!("empty match for {}", typecheck::render_term(ty)))
    })
}
