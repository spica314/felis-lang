use crate::core_ir::*;
use std::collections::{BTreeMap, BTreeSet};

use super::intrinsics::check_intrinsic_call;
use super::operations::verify_operation;
use super::regions::verify_regions;
use super::types::{signature, ty, type_target};
use super::{Diagnostic, ErrorKind, Result, require};

#[derive(Clone, Copy)]
pub(super) struct Definition {
    pub(super) ty: TypeId,
    block: usize,
    position: Option<usize>,
}
pub(super) type Definitions = BTreeMap<ValueId, Definition>;
fn block_index(f: &Function, id: FunctionId, b: BlockId) -> Result<usize> {
    require(
        b.function == id && b.index < f.blocks.len(),
        ErrorKind::Id,
        "unknown or foreign block",
    )?;
    Ok(b.index)
}
pub(super) fn region_index(f: &Function, id: FunctionId, r: RegionId) -> Result<usize> {
    require(
        r.function == id && r.index < f.regions.len(),
        ErrorKind::Region,
        "unknown or foreign region",
    )?;
    Ok(r.index)
}
pub(super) fn context(
    mut e: Diagnostic,
    id: FunctionId,
    b: usize,
    i: Option<usize>,
    origin: &Origin,
) -> Diagnostic {
    e.block = Some(BlockId {
        function: id,
        index: b,
    });
    e.instruction = i;
    e.origin = Some(origin.clone());
    e
}
pub(super) fn verify_function(m: &Module, id: FunctionId, f: &Function) -> Result<()> {
    signature(m, &f.signature)?;
    require(
        !matches!(ty(m, f.signature.result)?, Type::PayloadView { .. }),
        ErrorKind::Type,
        "function cannot return a payload view",
    )?;
    for t in f
        .signature
        .parameters
        .iter()
        .chain(std::iter::once(&f.signature.result))
    {
        type_target(m, *t, f.target, &mut BTreeSet::new())?;
    }
    let entry = block_index(f, id, f.entry)?;
    require(
        f.blocks[entry]
            .parameters
            .iter()
            .map(|v| v.ty)
            .collect::<Vec<_>>()
            == f.signature.parameters,
        ErrorKind::Signature,
        "entry parameters differ from signature",
    )?;
    for r in &f.regions {
        ty(m, r.ty)?;
        require(
            f.target == Target::Cpu,
            ErrorKind::Target,
            "local regions are CPU-only",
        )?;
    }
    let mut defs = Definitions::new();
    let mut predecessors = vec![vec![]; f.blocks.len()];
    for (b, block) in f.blocks.iter().enumerate() {
        let result = (|| {
            for (v, position) in block.parameters.iter().map(|v| (v, None)).chain(
                block
                    .instructions
                    .iter()
                    .enumerate()
                    .map(|(i, ins)| (&ins.result, Some(i))),
            ) {
                let result = (|| {
                    require(
                        ty(m, v.ty)? != &Type::Never,
                        ErrorKind::Type,
                        "never has no SSA value",
                    )?;
                    type_target(m, v.ty, f.target, &mut BTreeSet::new())?;
                    require(
                        v.id.function == id,
                        ErrorKind::Id,
                        "foreign value definition",
                    )?;
                    require(
                        defs.insert(
                            v.id,
                            Definition {
                                ty: v.ty,
                                block: b,
                                position,
                            },
                        )
                        .is_none(),
                        ErrorKind::Definition,
                        "duplicate value definition",
                    )
                })();
                result.map_err(|e| {
                    context(
                        e,
                        id,
                        b,
                        position,
                        position.map_or(&block.origin, |i| &block.instructions[i].origin),
                    )
                })?;
            }
            let term = block
                .terminator
                .as_ref()
                .ok_or_else(|| Diagnostic::new(ErrorKind::ControlFlow, "missing terminator"))?;
            for edge in term.edges() {
                let dest = block_index(f, id, edge.block)?;
                require(dest != entry, ErrorKind::ControlFlow, "branch to entry")?;
                predecessors[dest].push(b);
            }
            Ok(())
        })();
        result.map_err(|e: Diagnostic| {
            if e.block.is_some() {
                e
            } else {
                context(e, id, b, None, &block.origin)
            }
        })?;
    }
    let mut reachable = BTreeSet::new();
    let mut pending = vec![entry];
    while let Some(b) = pending.pop() {
        if reachable.insert(b) {
            for edge in f.blocks[b].terminator.as_ref().unwrap().edges() {
                pending.push(edge.block.index);
            }
        }
    }
    if let Some(b) = (0..f.blocks.len()).find(|b| !reachable.contains(b)) {
        return Err(context(
            Diagnostic::new(ErrorKind::ControlFlow, "unreachable block"),
            id,
            b,
            None,
            &f.blocks[b].origin,
        ));
    }
    let mut dom = vec![reachable.clone(); f.blocks.len()];
    dom[entry] = BTreeSet::from([entry]);
    loop {
        let mut changed = false;
        for b in 0..f.blocks.len() {
            if b == entry {
                continue;
            }
            let mut set = reachable.clone();
            for p in &predecessors[b] {
                set = set.intersection(&dom[*p]).copied().collect();
            }
            set.insert(b);
            if set != dom[b] {
                dom[b] = set;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    for (b, block) in f.blocks.iter().enumerate() {
        let use_value = |v: ValueId, position: usize| -> Result<()> {
            let def = defs
                .get(&v)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "undefined or foreign value"))?;
            require(
                dom[b].contains(&def.block)
                    && (def.block != b || def.position.is_none_or(|p| p < position)),
                ErrorKind::Dominance,
                "value does not dominate use / use before definition",
            )
        };
        for (i, ins) in block.instructions.iter().enumerate() {
            (|| {
                for v in ins.operation.operands() {
                    use_value(v, i)?;
                }
                verify_operation(m, id, f, &defs, ins)
            })()
            .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
        }
        let term = block.terminator.as_ref().unwrap();
        (|| {
            for v in term.operands() {
                use_value(v, block.instructions.len())?;
            }
            for edge in term.edges() {
                check_arguments(
                    &defs,
                    &edge.arguments,
                    &f.blocks[edge.block.index]
                        .parameters
                        .iter()
                        .map(|v| v.ty)
                        .collect::<Vec<_>>(),
                )?;
            }
            match term {
                Terminator::CondBr { condition, .. } => require(
                    ty(m, defs[condition].ty)? == &Type::Bool,
                    ErrorKind::Type,
                    "branch condition is not bool",
                ),
                Terminator::Return { value, .. } => require(
                    defs[value].ty == f.signature.result,
                    ErrorKind::Signature,
                    "return type mismatch",
                ),
                Terminator::CallNever {
                    function,
                    arguments,
                    ..
                } => {
                    let callee = m.functions.get(function.0).ok_or_else(|| {
                        Diagnostic::new(ErrorKind::Id, "unknown non-returning callee")
                    })?;
                    require(
                        f.target == Target::Cpu && callee.target == f.target,
                        ErrorKind::Target,
                        "non-returning function calls are CPU-only",
                    )?;
                    require(
                        ty(m, callee.signature.result)? == &Type::Never,
                        ErrorKind::Signature,
                        "non-returning call requires never result",
                    )?;
                    check_arguments(&defs, arguments, &callee.signature.parameters)
                }
                Terminator::NonReturning {
                    intrinsic,
                    arguments,
                    ..
                } => {
                    check_intrinsic_call(m, f, &defs, *intrinsic, arguments, true)?;
                    Ok(())
                }
                _ => Ok(()),
            }
        })()
        .map_err(|e| context(e, id, b, None, &block.origin))?;
    }
    verify_regions(id, f)
}
pub(super) fn check_arguments(
    defs: &Definitions,
    args: &[ValueId],
    types: &[TypeId],
) -> Result<()> {
    require(
        args.len() == types.len()
            && args
                .iter()
                .zip(types)
                .all(|(v, t)| defs.get(v).is_some_and(|d| d.ty == *t)),
        ErrorKind::Signature,
        "argument count/type mismatch",
    )
}
