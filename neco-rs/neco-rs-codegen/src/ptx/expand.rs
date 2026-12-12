use crate::{Result, core_ir as c};
use std::collections::{BTreeMap, BTreeSet};

use super::error;

pub fn inline_module(
    verified: &c::VerifiedModule<'_>,
    entry: c::FunctionId,
) -> Result<c::Module> {
    let mut module = verified.module().clone();
    check_calls(&module, entry, &mut BTreeSet::new(), &mut BTreeSet::new())?;
    inline_calls(&mut module, entry)?;
    order_blocks(&mut module.functions[entry.0]);
    Ok(module)
}
/// Expansion appends blocks. Place them in reverse postorder before common
/// verification/emission; IDs on every edge follow the new table positions.
fn order_blocks(f: &mut c::Function) {
    let mut seen = BTreeSet::new();
    let mut postorder = vec![];
    let mut stack = vec![(f.entry.index, false)];
    while let Some((block, finish)) = stack.pop() {
        if finish {
            postorder.push(block);
            continue;
        }
        if !seen.insert(block) {
            continue;
        }
        stack.push((block, true));
        if let Some(term) = &f.blocks[block].terminator {
            for edge in term.edges().into_iter().rev() {
                stack.push((edge.block.index, false));
            }
        }
    }
    postorder.reverse();
    let mut positions = vec![0; f.blocks.len()];
    for (new, old) in postorder.iter().enumerate() {
        positions[*old] = new;
    }
    let old = std::mem::take(&mut f.blocks);
    f.blocks = postorder.into_iter().map(|i| old[i].clone()).collect();
    f.entry.index = positions[f.entry.index];
    for block in &mut f.blocks {
        let remap = |e: &mut c::Edge| {
            e.block.index = positions[e.block.index];
        };
        match block.terminator.as_mut().unwrap() {
            c::Terminator::Br(e) => remap(e),
            c::Terminator::CondBr { yes, no, .. } => {
                remap(yes);
                remap(no);
            }
            _ => (),
        }
    }
}
fn check_calls(
    m: &c::Module,
    f: c::FunctionId,
    active: &mut BTreeSet<c::FunctionId>,
    done: &mut BTreeSet<c::FunctionId>,
) -> Result<()> {
    if active.contains(&f) {
        return Err(error(format!(
            "recursive helper `{}` at {:?}",
            m.functions[f.0].name, m.functions[f.0].origin
        )));
    }
    if done.contains(&f) {
        return Ok(());
    }
    if m.functions[f.0].target != c::Target::Ptx {
        return Err(error("cross-target call"));
    }
    active.insert(f);
    for b in &m.functions[f.0].blocks {
        for i in &b.instructions {
            if let c::Operation::Call { function, .. } = &i.operation {
                check_calls(m, *function, active, done)?;
            }
        }
    }
    active.remove(&f);
    done.insert(f);
    Ok(())
}
fn remap_terminator_values(t: &mut c::Terminator, map: &BTreeMap<c::ValueId, c::ValueId>) {
    let edge = |e: &mut c::Edge| {
        for v in &mut e.arguments {
            *v = map[v];
        }
    };
    match t {
        c::Terminator::Br(e) => edge(e),
        c::Terminator::CondBr { condition, yes, no } => {
            *condition = map[condition];
            edge(yes);
            edge(no);
        }
        c::Terminator::Return { value, .. } => *value = map[value],
        _ => (),
    }
}
fn remap_operation(
    op: &c::Operation,
    v: &BTreeMap<c::ValueId, c::ValueId>,
) -> Result<c::Operation> {
    use c::Operation as O;
    let get = |id: &c::ValueId| {
        v.get(id)
            .copied()
            .ok_or_else(|| error("inline operand mapping"))
    };
    let list = |xs: &[c::ValueId]| xs.iter().map(get).collect::<Result<Vec<_>>>();
    Ok(match op {
        O::Constant(k) => O::Constant(*k),
        O::Binary { op, lhs, rhs } => O::Binary {
            op: *op,
            lhs: get(lhs)?,
            rhs: get(rhs)?,
        },
        O::Compare { op, lhs, rhs } => O::Compare {
            op: *op,
            lhs: get(lhs)?,
            rhs: get(rhs)?,
        },
        O::Sqrt(x) => O::Sqrt(get(x)?),
        O::Convert(x) => O::Convert(get(x)?),
        O::Bitcast(x) => O::Bitcast(get(x)?),
        O::Aggregate(xs) => O::Aggregate(list(xs)?),
        O::Project { aggregate, field } => O::Project {
            aggregate: get(aggregate)?,
            field: *field,
        },
        O::Call {
            function,
            arguments,
        } => O::Call {
            function: *function,
            arguments: list(arguments)?,
        },
        O::Intrinsic {
            intrinsic,
            arguments,
        } => O::Intrinsic {
            intrinsic: *intrinsic,
            arguments: list(arguments)?,
        },
        _ => return Err(error(format!("unsupported helper operation {op:?}"))),
    })
}
/// Split the caller at each call, clone the helper CFG with fresh IDs, and join
/// every return through one continuation argument. Actuals are evaluated once.
fn inline_calls(m: &mut c::Module, f: c::FunctionId) -> Result<()> {
    let mut scan_block = 0;
    let mut next_value = m.functions[f.0]
        .blocks
        .iter()
        .flat_map(|b| {
            b.parameters
                .iter()
                .chain(b.instructions.iter().map(|i| &i.result))
        })
        .map(|v| v.id.index)
        .max()
        .unwrap_or(0)
        + 1;
    loop {
        let found = m.functions[f.0]
            .blocks
            .iter()
            .enumerate()
            .skip(scan_block)
            .find_map(|(b, block)| {
                block.instructions.iter().enumerate().find_map(|(i, ins)| {
                    matches!(ins.operation, c::Operation::Call { .. }).then_some((b, i))
                })
            });
        let Some((block, index)) = found else {
            return Ok(());
        };
        scan_block = block;
        let call = m.functions[f.0].blocks[block].instructions[index].clone();
        let c::Operation::Call {
            function,
            arguments,
        } = call.operation
        else {
            unreachable!()
        };
        let callee = m.functions[function.0].clone();
        let linear = |v: &c::Value| m.ownership(v.ty) == c::Ownership::Linear;
        let prefix = &m.functions[f.0].blocks[block];
        let mut live: BTreeMap<_, _> = prefix
            .parameters
            .iter()
            .filter(|v| linear(v))
            .map(|v| (v.id, v.ty))
            .collect();
        for ins in prefix.instructions.iter().take(index) {
            for operand in ins.operation.operands() {
                live.remove(&operand);
            }
            if linear(&ins.result) {
                live.insert(ins.result.id, ins.result.ty);
            }
        }
        for arg in &arguments {
            live.remove(arg);
        }
        let carried: Vec<_> = live.into_iter().collect();
        let caller = &mut m.functions[f.0];
        let next = next_value;
        let continuation = c::BlockId {
            function: f,
            index: caller.blocks.len(),
        };
        let mut next = next;
        let mut continuation_values = vec![call.result.clone()];
        let mut continuation_map = BTreeMap::new();
        for (old, ty) in &carried {
            let id = c::ValueId {
                function: f,
                index: next,
            };
            next += 1;
            continuation_map.insert(*old, id);
            continuation_values.push(c::Value { id, ty: *ty });
        }
        let mut tail = caller.blocks[block].instructions.split_off(index + 1);
        caller.blocks[block].instructions.pop();
        let mut term = caller.blocks[block].terminator.take();
        // Only carried owners change IDs in the continuation. All other
        // caller definitions continue to dominate the expanded call.
        let mut tail_map = BTreeMap::new();
        for ins in &tail {
            for v in ins.operation.operands() {
                tail_map.insert(v, v);
            }
        }
        if let Some(t) = &term {
            for v in t.operands() {
                tail_map.insert(v, v);
            }
        }
        tail_map.extend(continuation_map);
        for ins in &mut tail {
            ins.operation = remap_operation(&ins.operation, &tail_map)?;
        }
        if let Some(t) = &mut term {
            remap_terminator_values(t, &tail_map);
        }
        caller.blocks.push(c::Block {
            parameters: continuation_values,
            instructions: tail,
            terminator: term,
            origin: call.origin.clone(),
        });
        let base = caller.blocks.len();
        let mut values = BTreeMap::new();
        let captures: Vec<Vec<c::Value>> = callee
            .blocks
            .iter()
            .map(|_| {
                carried
                    .iter()
                    .map(|(_, ty)| {
                        let id = c::ValueId {
                            function: f,
                            index: next,
                        };
                        next += 1;
                        c::Value { id, ty: *ty }
                    })
                    .collect()
            })
            .collect();
        for b in &callee.blocks {
            for val in b
                .parameters
                .iter()
                .chain(b.instructions.iter().map(|i| &i.result))
            {
                values.insert(
                    val.id,
                    c::ValueId {
                        function: f,
                        index: next,
                    },
                );
                next += 1;
            }
        }
        let block_id = |b: c::BlockId| c::BlockId {
            function: f,
            index: base + b.index,
        };
        let edge = |e: &c::Edge, index: usize| -> Result<c::Edge> {
            if !e.end_regions.is_empty() {
                return Err(error("PTX region edge"));
            }
            Ok(c::Edge {
                block: block_id(e.block),
                arguments: e
                    .arguments
                    .iter()
                    .map(|v| values.get(v).copied().ok_or_else(|| error("inline edge")))
                    .chain(captures[index].iter().map(|v| Ok(v.id)))
                    .collect::<Result<_>>()?,
                end_regions: vec![],
            })
        };
        for (index, b) in callee.blocks.iter().enumerate() {
            let value = |v: &c::Value| c::Value {
                id: values[&v.id],
                ty: v.ty,
            };
            let instructions = b
                .instructions
                .iter()
                .map(|i| {
                    Ok(c::Instruction {
                        result: value(&i.result),
                        operation: remap_operation(&i.operation, &values)?,
                        origin: i.origin.clone(),
                    })
                })
                .collect::<Result<_>>()?;
            let terminator = match b
                .terminator
                .as_ref()
                .ok_or_else(|| error("unterminated helper"))?
            {
                c::Terminator::Br(e) => c::Terminator::Br(edge(e, index)?),
                c::Terminator::CondBr { condition, yes, no } => c::Terminator::CondBr {
                    condition: values[condition],
                    yes: edge(yes, index)?,
                    no: edge(no, index)?,
                },
                c::Terminator::Return { value, end_regions } if end_regions.is_empty() => {
                    c::Terminator::Br(c::Edge {
                        block: continuation,
                        arguments: std::iter::once(values[value])
                            .chain(captures[index].iter().map(|v| v.id))
                            .collect(),
                        end_regions: vec![],
                    })
                }
                c::Terminator::Trap { end_regions } if end_regions.is_empty() => {
                    c::Terminator::Trap {
                        end_regions: vec![],
                    }
                }
                _ => return Err(error("unsupported helper terminator")),
            };
            caller.blocks.push(c::Block {
                parameters: b
                    .parameters
                    .iter()
                    .map(value)
                    .chain(captures[index].iter().cloned())
                    .collect(),
                instructions,
                terminator: Some(terminator),
                origin: b.origin.clone(),
            });
        }
        caller.blocks[block].terminator = Some(c::Terminator::Br(c::Edge {
            block: block_id(callee.entry),
            arguments: arguments
                .into_iter()
                .chain(carried.iter().map(|(v, _)| *v))
                .collect(),
            end_regions: vec![],
        }));
        next_value = next;
    }
}
