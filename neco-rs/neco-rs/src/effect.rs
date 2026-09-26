use std::collections::HashMap;

use neco_rs_parser::{BindingPattern, PathExpression, Term};

use crate::ir::{
    ArrayElementType, ArrayKind, ConditionExpr, ConstructorValue, F32Expr, I32Expr, I64Expr,
    LoweredProgram, StructValue, U8Expr,
};
use crate::lowering::LoweringState;
use crate::{Error, Result};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Value {
    Unit,
    Tuple(Vec<Value>),
    Type(Term),
    // Ordinary ADTs materialized for runtime replacement and matching.
    StoredAdt {
        ty: Term,
        heap_slot: usize,
    },
    Constructor(ConstructorValue),
    Struct(StructValue),
    FileDescriptor(I32Expr),
    CopyAdt {
        ty: Term,
        value: Box<Value>,
    },
    Rc {
        payload: Term,
        heap_slot: usize,
    },
    StaticBytes {
        slot: usize,
    },
    StaticSlice {
        data_index: usize,
        len: i32,
    },
    RuntimeArg(I32Expr),
    PathBuf {
        slot: usize,
    },
    I32(I32Expr),
    I64(I64Expr),
    F32(F32Expr),
    U8(U8Expr),
    Bool(ConditionExpr),
    Array {
        slot: usize,
        element_type: ArrayElementType,
        kind: ArrayKind,
    },
}

pub(crate) fn lower_effect(
    binder: &BindingPattern,
    _ty: &Term,
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let Some(value) = crate::lowering::owned_io::lower(term, state, program)? else {
        return Err(Error::Unsupported(format!(
            "unsupported effectful expression in entrypoint body: {term:?}"
        )));
    };
    bind_pattern(binder, value, &mut state.environment)?;
    Ok(matches!(
        program.operations.last(),
        Some(crate::ir::Operation::Exit(_))
    ))
}

pub(crate) fn bind_pattern(
    pattern: &BindingPattern,
    value: Value,
    environment: &mut HashMap<String, Value>,
) -> Result<()> {
    fn collect(
        pattern: &BindingPattern,
        value: Value,
        bindings: &mut HashMap<String, Value>,
    ) -> Result<()> {
        match (pattern, value) {
            (BindingPattern::Name(name), value) => {
                if bindings.insert(name.clone(), value).is_some() {
                    return Err(Error::Unsupported(format!(
                        "duplicate binding name `{name}`"
                    )));
                }
            }
            (BindingPattern::Wildcard, _) => {}
            (BindingPattern::Struct { name, fields }, Value::Struct(mut value))
                if *name == value.type_name && fields.len() == value.fields.len() =>
            {
                for (name, pattern) in fields {
                    let index = value
                        .fields
                        .iter()
                        .position(|f| f.name == *name)
                        .ok_or_else(|| {
                            Error::Unsupported("unknown or repeated struct binding field".into())
                        })?;
                    collect(pattern, value.fields.remove(index).value, bindings)?;
                }
            }
            (BindingPattern::Tuple(patterns), Value::Tuple(values))
                if patterns.len() == values.len() =>
            {
                for (pattern, value) in patterns.iter().zip(values) {
                    collect(pattern, value, bindings)?;
                }
            }
            _ => {
                return Err(Error::Unsupported(
                    "tuple binding pattern does not match value shape".into(),
                ));
            }
        }
        Ok(())
    }
    let mut bindings = HashMap::new();
    collect(pattern, value, &mut bindings)?;
    environment.extend(bindings);
    Ok(())
}

pub(crate) fn resolve_value(term: &Term, environment: &HashMap<String, Value>) -> Result<Value> {
    match term {
        Term::Group(inner) => return resolve_value(inner, environment),
        Term::FieldAccess { receiver, field } => {
            let value = resolve_value(receiver, environment)?;
            let struct_value = match value {
                Value::Struct(struct_value) => struct_value,
                other => {
                    return Err(Error::Unsupported(format!(
                        "`.{field}` expects a struct value, got {other:?}"
                    )));
                }
            };
            return struct_value
                .fields
                .into_iter()
                .find(|candidate| candidate.name == *field)
                .map(|candidate| candidate.value)
                .ok_or_else(|| {
                    Error::Unsupported(format!(
                        "struct `{}` has no field `{field}`",
                        struct_value.type_name
                    ))
                });
        }
        Term::Path(path) => {
            let segments = path_segments(path)?;
            let [name] = segments.as_slice() else {
                return Err(Error::Unsupported(
                    "only simple local variable references are supported here".to_string(),
                ));
            };

            return environment
                .get(*name)
                .cloned()
                .ok_or_else(|| Error::Unsupported(format!("unknown entrypoint local `{name}`")));
        }
        _ => {}
    }

    Err(Error::Unsupported(format!(
        "expected a variable reference, got {term:?}"
    )))
}

fn path_segments(path: &PathExpression) -> Result<Vec<&str>> {
    if path.token_keyword_package.is_some() {
        return Err(Error::Unsupported(
            "package-qualified paths are not supported in entrypoint lowering".to_string(),
        ));
    }

    Ok(path
        .segments
        .iter()
        .map(|segment| segment.lexeme.as_str())
        .collect())
}
