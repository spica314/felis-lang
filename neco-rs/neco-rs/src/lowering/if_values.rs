//! Value-producing branches share stable result slots and lexical loop context.
use super::{LoweringState, loops, pure};
use crate::{
    Error, Result,
    effect::Value,
    ir::{LoweredProgram, Operation},
};
use neco_rs_parser::{ElseBranch, IfStatement};

pub(super) fn operations_terminate(operations: &[Operation]) -> bool {
    operations.iter().any(|operation| match operation {
        Operation::Exit(_) | Operation::Break | Operation::Continue => true,
        Operation::If {
            then_operations,
            else_operations,
            ..
        } => operations_terminate(then_operations) && operations_terminate(else_operations),
        _ => false,
    })
}

pub(super) fn lower_if_value(
    branch: &IfStatement,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<Value> {
    super::ensure_no_io_effects(&branch.condition, state)?;
    let condition = super::lower_condition_expr(&branch.condition, state, program)?;
    loops::sync_slots(state, program);
    let start = program.operations.len();
    let mut then_state = state.child_scope();
    let (then_value, then_terminated) =
        pure::lower_value_block(&branch.then_block, &then_state, program, true)?;
    let mut then_operations = program.operations.split_off(start);
    loops::sync_slots(&mut then_state, program);
    state.merge_allocations_from(&then_state);
    let mut else_state = state.child_scope();
    let (else_value, else_terminated) = match &branch.else_branch {
        Some(ElseBranch::Block(block)) => {
            pure::lower_value_block(block, &else_state, program, true)?
        }
        Some(ElseBranch::If(branch)) => {
            let value = lower_if_value(branch, &mut else_state, program)?;
            (value, operations_terminate(&program.operations[start..]))
        }
        None => {
            return Err(Error::Unsupported(
                "if expression requires #else".to_string(),
            ));
        }
    };
    let mut else_operations = program.operations.split_off(start);
    loops::sync_slots(&mut else_state, program);
    state.merge_allocations_from(&else_state);
    let value = if !then_terminated {
        &then_value
    } else if !else_terminated {
        &else_value
    } else {
        &Value::Unit
    };
    let storage = loops::new_storage(value, state, program).map_err(|error| {
        Error::Unsupported(format!("if expression results currently support only unit, scalars, and resource-free structs: {error}"))
    })?;
    for (value, terminated, operations) in [
        (then_value, then_terminated, &mut then_operations),
        (else_value, else_terminated, &mut else_operations),
    ] {
        if !terminated {
            loops::store(&storage, value, program).map_err(|_| {
                Error::Unsupported(
                    "if expression branches must have the same result type".to_string(),
                )
            })?;
            operations.extend(program.operations.split_off(start));
        }
    }
    program
        .operations
        .extend(super::take_internal_functions(&mut then_operations));
    program
        .operations
        .extend(super::take_internal_functions(&mut else_operations));
    program.operations.push(Operation::If {
        condition,
        then_operations,
        else_operations,
    });
    Ok(storage)
}
