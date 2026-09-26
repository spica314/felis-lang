//! Ownership-preserving external IO. Raw addresses remain in backend operations.
use super::*;
use crate::ir::*;

pub(crate) fn lower(
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let value = lower_inner(term, state, program)?;
    loops::publish_slots(state, program);
    Ok(value)
}
fn lower_inner(
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Option<Value>> {
    let (callee, args) = match ungroup(term) {
        Term::Application { callee, arguments } => (
            ungroup(callee),
            normalize_numeric_literal_arguments(arguments),
        ),
        t => (t, vec![]),
    };
    let Term::Path(path) = callee else {
        return Ok(None);
    };
    let name = path
        .segments
        .iter()
        .map(|s| s.lexeme.as_str())
        .collect::<Vec<_>>()
        .join("::");
    let name = state.resolve_builtin_alias(&name).to_string();
    if let Some(fd) = match name.as_str() {
        "IO::stdin" => Some(0),
        "IO::stdout" => Some(1),
        "IO::stderr" => Some(2),
        _ => None,
    } {
        return Ok(Some(Value::FileDescriptor(I32Expr::Literal(fd))));
    }
    if let Some(value) = owned_cuda::lower(&name, &args, state, program)? {
        return Ok(Some(value));
    }
    if name == "IO::arg" {
        let Value::I32(index) = pure::lower_pure_value(&args[0], state, program)? else {
            return Err(Error::Unsupported("arg index".into()));
        };
        loops::sync_slots(state, program);
        let slot = state.allocate_array(ArrayElementType::U8, ArrayKind::Dynamic, 0, program);
        program.requires_argv = true;
        program.operations.push(Operation::OwnedArg {
            array_slot: slot,
            index,
        });
        let owner = Value::Array {
            slot,
            element_type: ArrayElementType::U8,
            kind: ArrayKind::Dynamic,
        };
        let value = library_call("string_from_arrayvl", owner, path, state, program)?;
        return Ok(Some(value));
    }
    if name == "IO::sys_open" {
        let owner = pure::lower_pure_value(&args[0], state, program)?;
        let fields = fields(&owner, state, program)?;
        let Value::Array { slot, .. } = fields[0] else {
            return Err(Error::Unsupported("path bytes".into()));
        };
        let Value::I32(length) = fields[1].clone() else {
            return Err(Error::Unsupported("path length".into()));
        };
        // Public constructors cannot bypass the bounds/NUL invariant at the ABI boundary.
        program.operations.push(Operation::OwnedArrayCheck {
            array_slot: slot,
            index: I64Expr::FromI32(Box::new(length.clone())),
        });
        program.operations.push(Operation::ArraySetU8 {
            array_slot: slot,
            index: I64Expr::FromI32(Box::new(length)),
            value: U8Expr::Literal(0),
        });
        let Value::I32(flags) = pure::lower_pure_value(&args[1], state, program)? else {
            return Err(Error::Unsupported("open flags".into()));
        };
        let Value::I32(mode) = pure::lower_pure_value(&args[2], state, program)? else {
            return Err(Error::Unsupported("open mode".into()));
        };
        loops::sync_slots(state, program);
        let result_slot = state.allocate_i32_slot();
        program.operations.push(Operation::OwnedOpen {
            array_slot: slot,
            flags,
            mode,
            result_slot,
        });
        return Ok(Some(Value::Tuple(vec![
            owner,
            Value::FileDescriptor(I32Expr::Local(result_slot)),
        ])));
    }
    if name == "IO::panic" {
        let message = pure::lower_pure_value(&args[0], state, program)?;
        let (slot, len) = match message {
            Value::StaticBytes { slot } => (slot, I32Expr::ArrayLen { array_slot: slot }),
            _ => {
                let string = fields(&message, state, program)?;
                let vector = fields(&string[0], state, program)?;
                let Value::Array { slot, .. } = vector[0] else {
                    return Err(Error::Unsupported("string bytes".into()));
                };
                let Value::I32(len) = vector[1].clone() else {
                    return Err(Error::Unsupported("string length".into()));
                };
                (slot, len)
            }
        };
        loops::sync_slots(state, program);
        let result_slot = state.allocate_i32_slot();
        program.operations.push(Operation::OwnedIoLength {
            array_slot: slot,
            len: len.clone(),
        });
        program.operations.push(Operation::OwnedWrite {
            fd: I32Expr::Literal(2),
            array_slot: slot,
            len,
            result_slot,
        });
        program
            .operations
            .push(Operation::Exit(ExitCodeExpr::I32(I32Expr::Literal(101))));
        return Ok(Some(Value::Unit));
    }
    if name == "IO::sys_exit" {
        let Value::I32(code) = pure::lower_pure_value(&args[0], state, program)? else {
            return Err(Error::Unsupported("expected exit i32".into()));
        };
        program
            .operations
            .push(Operation::Exit(ExitCodeExpr::I32(code)));
        return Ok(Some(Value::Unit));
    }
    if !matches!(
        name.as_str(),
        "IO::sys_read" | "IO::sys_write" | "IO::sys_close"
    ) {
        return Ok(None);
    }
    let Value::FileDescriptor(fd) = pure::lower_pure_value(&args[0], state, program)? else {
        return Err(Error::Unsupported("expected FileDescriptor".into()));
    };
    if name == "IO::sys_close" {
        program.operations.push(Operation::Close { fd });
        return Ok(Some(Value::Unit));
    }
    let owner = pure::lower_pure_value(&args[1], state, program)?;
    let slot = match &owner {
        Value::Array {
            slot,
            element_type: ArrayElementType::U8,
            kind: ArrayKind::Fixed | ArrayKind::Dynamic,
        } => *slot,
        Value::StaticBytes { slot } if name == "IO::sys_write" => *slot,
        _ => return Err(Error::Unsupported("expected byte owner".into())),
    };
    let Value::I32(len) = pure::lower_pure_value(&args[2], state, program)? else {
        return Err(Error::Unsupported("expected i32 length".into()));
    };
    loops::sync_slots(state, program);
    let result_slot = state.allocate_i32_slot();
    program.operations.push(Operation::OwnedIoLength {
        array_slot: slot,
        len: len.clone(),
    });
    program.operations.push(if name == "IO::sys_read" {
        Operation::Read {
            fd,
            array_slot: slot,
            len,
            result_slot,
        }
    } else {
        Operation::OwnedWrite {
            fd,
            array_slot: slot,
            len,
            result_slot,
        }
    });
    let result = Value::I32(I32Expr::Local(result_slot));
    Ok(Some(if matches!(owner, Value::StaticBytes { .. }) {
        result
    } else {
        Value::Tuple(vec![owner, result])
    }))
}

fn library_call(
    name: &str,
    value: Value,
    template: &neco_rs_parser::PathExpression,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    let mut scoped = state.child_scope();
    if let Value::Array { slot, .. } = &value {
        scoped.environment.insert(
            "@io:length".into(),
            Value::I32(I32Expr::ArrayLen { array_slot: *slot }),
        );
    }
    scoped.environment.insert("@io:argument".into(), value);
    let path = |name: &str| {
        let mut token = template.segments[0].clone();
        token.lexeme = name.into();
        Term::Path(neco_rs_parser::PathExpression {
            token_keyword_package: None,
            segments: vec![token],
        })
    };
    pure::lower_pure_value(
        &Term::Application {
            callee: Box::new(path(name)),
            arguments: vec![path("@io:argument"), path("@io:length")],
        },
        &scoped,
        program,
    )
}

fn fields(
    value: &Value,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Vec<Value>> {
    match value {
        Value::Constructor(c) => Ok(c.fields.clone()),
        Value::StoredAdt { ty, heap_slot } => {
            let (name, _) = aggregate_storage::nominal(ty)?;
            let signature = state
                .constructors
                .values()
                .find(|c| c.type_name == name)
                .ok_or_else(|| Error::Unsupported("owned IO payload".into()))?;
            let types = aggregate_storage::fields(signature, ty)?;
            let mut offset = 8;
            let mut result = vec![];
            for ty in types {
                result.push(aggregate_storage::load_field(
                    &ty, *heap_slot, offset, state, program,
                )?);
                offset += 8 * aggregate_storage::cell_count(&ty, state) as i32;
            }
            Ok(result)
        }
        _ => Err(Error::Unsupported(
            "owned IO expects a library value".into(),
        )),
    }
}
