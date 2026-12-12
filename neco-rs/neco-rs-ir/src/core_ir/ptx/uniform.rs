//! Conservative, finite uniform-value and reconvergence analysis. No iteration cap.
use super::*;
use std::collections::{BTreeMap, BTreeSet};

type Facts = BTreeMap<ValueId, bool>;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Scope {
    Block,
    Warp,
}

impl Scope {
    fn collective(self, name: Option<&str>) -> bool {
        name.is_some_and(|name| match self {
            Self::Block => block_collective(name),
            Self::Warp => warp_collective(name),
        })
    }

    fn uniform_index(self, name: Option<&str>) -> bool {
        name.is_some_and(|name| {
            name.starts_with("ctaid_")
                || name.starts_with("ntid_")
                || (self == Self::Warp && name == "warp_index")
        })
    }
}

pub(super) fn check(m: &Module, entry: FunctionId) -> Option<Origin> {
    // Most PTX modules contain no collective; preserve their cheap intrinsic
    // precheck rather than walking every helper once per PTX function.
    if !m.intrinsics.iter().any(|d| super::collective(decode(m, d))) {
        return None;
    }
    check_scope(m, entry, Scope::Block).or_else(|| check_scope(m, entry, Scope::Warp))
}

fn check_scope(m: &Module, entry: FunctionId, scope: Scope) -> Option<Origin> {
    let mut collective = BTreeSet::new();
    loop {
        let before = collective.len();
        for (i, f) in m.functions.iter().enumerate() {
            if f.blocks
                .iter()
                .flat_map(|b| &b.instructions)
                .any(|i| match &i.operation {
                    Operation::Intrinsic { intrinsic, .. } => m
                        .intrinsics
                        .get(intrinsic.0)
                        .is_some_and(|d| scope.collective(decode(m, d))),
                    Operation::Call { function, .. } => collective.contains(function),
                    _ => false,
                })
            {
                collective.insert(FunctionId(i));
            }
        }
        if before == collective.len() {
            break;
        }
    }
    if !collective.contains(&entry) {
        return None;
    }
    let f = m.functions.get(entry.0)?;
    let inputs = f
        .signature
        .parameters
        .iter()
        .map(|t| scalar(m, *t))
        .collect();
    Analysis {
        m,
        scope,
        collective,
        active: BTreeSet::new(),
        cache: BTreeMap::new(),
    }
    .function(entry, inputs)
    .err()
}
fn scalar(m: &Module, t: TypeId) -> bool {
    matches!(
        m.types.get(t.0),
        Some(
            Type::Bool
                | Type::I32
                | Type::I64
                | Type::U32
                | Type::U64
                | Type::U8
                | Type::F32
                | Type::Unit
        )
    )
}
struct Analysis<'a> {
    m: &'a Module,
    scope: Scope,
    collective: BTreeSet<FunctionId>,
    active: BTreeSet<FunctionId>,
    cache: BTreeMap<(FunctionId, Vec<bool>), bool>,
}
impl Analysis<'_> {
    fn origin(&self, id: FunctionId, index: usize) -> Origin {
        let f = &self.m.functions[id.0];
        self.m
            .source_origins
            .get(&SourceSubject::Terminator(BlockId {
                function: id,
                index,
            }))
            .filter(|o| o.span.is_some())
            .map(|o| o.legacy(&self.m.source_map, "PTX collective control"))
            .unwrap_or_else(|| f.blocks[index].origin.clone())
    }
    fn function(&mut self, id: FunctionId, inputs: Vec<bool>) -> std::result::Result<bool, Origin> {
        let f = &self.m.functions[id.0];
        let key = (id, inputs.clone());
        if let Some(result) = self.cache.get(&key) {
            return Ok(*result);
        }
        if !self.active.insert(id) {
            return Err(f.origin.clone());
        }
        // Optimistic uniform facts only decrease. Backedge equations therefore
        // preserve induction variables without inventing uniform device loads.
        let mut facts: Facts = f
            .blocks
            .iter()
            .flat_map(|b| {
                b.parameters
                    .iter()
                    .chain(b.instructions.iter().map(|i| &i.result))
            })
            .map(|v| (v.id, true))
            .collect();
        for (v, uniform) in f.blocks[f.entry.index].parameters.iter().zip(inputs) {
            facts.insert(v.id, uniform);
        }
        let mut divergences = vec![None; f.blocks.len()];
        loop {
            let before = facts.clone();
            for (index, b) in f.blocks.iter().enumerate() {
                for i in &b.instructions {
                    let all = i
                        .operation
                        .operands()
                        .iter()
                        .all(|v| facts.get(v) == Some(&true));
                    let uniform = match &i.operation {
                        Operation::Constant(_) => true,
                        Operation::Binary { .. }
                        | Operation::Compare { .. }
                        | Operation::Sqrt(_)
                        | Operation::Convert(_)
                        | Operation::Bitcast(_)
                        | Operation::Aggregate(_)
                        | Operation::Project { .. } => all,
                        Operation::Intrinsic { intrinsic, .. } => self
                            .scope
                            .uniform_index(decode(self.m, &self.m.intrinsics[intrinsic.0])),
                        Operation::Call {
                            function,
                            arguments,
                        } => self.function(
                            *function,
                            arguments
                                .iter()
                                .map(|v| facts.get(v) == Some(&true))
                                .collect(),
                        )?,
                        _ => false,
                    };
                    if !uniform {
                        facts.insert(i.result.id, false);
                    }
                }
                let Some(term) = &b.terminator else {
                    return Err(self.origin(id, index));
                };
                for e in term.edges() {
                    for (p, v) in f.blocks[e.block.index].parameters.iter().zip(&e.arguments) {
                        if facts.get(v) != Some(&true) {
                            facts.insert(p.id, false);
                        }
                    }
                }
                if let Terminator::CondBr { condition, yes, no } = term
                    && facts.get(condition) != Some(&true)
                {
                    if divergences[index].is_none() {
                        divergences[index] = Some(
                            reconvergence(f, yes.block.index, no.block.index)
                                .ok_or_else(|| self.origin(id, index))?,
                        );
                    }
                    let (merge, region) = divergences[index].as_ref().unwrap();
                    // A varying choice between different uniform values is varying.
                    // Include the split's direct edges (an empty arm is legal).
                    let sources: BTreeSet<_> = region.iter().copied().chain([index]).collect();
                    for join in region.iter().copied().chain([*merge]) {
                        for (slot, p) in f.blocks[join].parameters.iter().enumerate() {
                            let values: BTreeSet<_> = sources
                                .iter()
                                .flat_map(|s| {
                                    f.blocks[*s]
                                        .terminator
                                        .as_ref()
                                        .into_iter()
                                        .flat_map(|t| t.edges())
                                })
                                .filter(|e| e.block.index == join)
                                .filter_map(|e| e.arguments.get(slot))
                                .collect();
                            if values.len() > 1 {
                                facts.insert(p.id, false);
                            }
                        }
                    }
                }
            }
            if facts == before {
                break;
            }
        }
        for (index, b) in f.blocks.iter().enumerate() {
            // Explicit traps remain outside the subset, even in uniform control.
            if matches!(
                b.terminator,
                Some(Terminator::Trap { .. } | Terminator::NonReturning { .. })
            ) {
                return Err(self.origin(id, index));
            }
            // PTX unsigned division emits a conditional trap. It cannot silently
            // remove one lane, even when its result is unused.
            for i in &b.instructions {
                if i.operation.effects(self.m).may_trap
                    && !matches!(
                        i.operation,
                        Operation::Intrinsic { .. } | Operation::Call { .. }
                    )
                {
                    return Err(i.origin.clone());
                }
            }
            if let Some((_, region)) = &divergences[index] {
                for block in region {
                    for i in &f.blocks[*block].instructions {
                        match &i.operation {
                            Operation::Intrinsic { intrinsic, .. }
                                if self.scope.collective(decode(
                                    self.m,
                                    &self.m.intrinsics[intrinsic.0],
                                )) =>
                            {
                                return Err(self.origin(id, index));
                            }
                            Operation::Call { function, .. }
                                if !self.finite_helper(*function, &mut BTreeSet::new()) =>
                            {
                                return Err(self.origin(id, index));
                            }
                            _ => (),
                        }
                    }
                }
            }
        }
        let result = f.blocks.iter().all(|b| match &b.terminator {
            Some(Terminator::Return { value, .. }) => facts.get(value) == Some(&true),
            _ => true,
        });
        self.active.remove(&id);
        self.cache.insert(key, result);
        Ok(result)
    }
    /// Divergent regions may call only finite acyclic helpers without collectives at this scope.
    fn finite_helper(&self, id: FunctionId, active: &mut BTreeSet<FunctionId>) -> bool {
        if self.collective.contains(&id) || !active.insert(id) {
            return false;
        }
        let f = &self.m.functions[id.0];
        let mut visiting = BTreeSet::new();
        let mut done = BTreeSet::new();
        fn visit(
            f: &Function,
            b: usize,
            visiting: &mut BTreeSet<usize>,
            done: &mut BTreeSet<usize>,
        ) -> bool {
            if done.contains(&b) {
                return true;
            }
            if !visiting.insert(b) {
                return false;
            }
            let valid = match &f.blocks[b].terminator {
                Some(Terminator::Return { .. }) => true,
                Some(Terminator::Br(_) | Terminator::CondBr { .. }) => f.blocks[b]
                    .terminator
                    .as_ref()
                    .unwrap()
                    .edges()
                    .iter()
                    .all(|e| visit(f, e.block.index, visiting, done)),
                _ => false,
            };
            visiting.remove(&b);
            done.insert(b);
            valid
        }
        let valid = visit(f, f.entry.index, &mut visiting, &mut done)
            && f.blocks
                .iter()
                .flat_map(|b| &b.instructions)
                .all(|i| match &i.operation {
                    Operation::Call { function, .. } => self.finite_helper(*function, active),
                    _ => true,
                });
        active.remove(&id);
        valid
    }
}
/// Find a common merge reached on every path in finitely many CFG edges.
/// Cycles, returns and traps before that merge cannot prove reconvergence.
fn reconvergence(f: &Function, yes: usize, no: usize) -> Option<(usize, BTreeSet<usize>)> {
    fn visit(
        f: &Function,
        b: usize,
        merge: usize,
        active: &mut BTreeSet<usize>,
        done: &mut BTreeSet<usize>,
        limit: usize,
    ) -> bool {
        if b == merge || done.contains(&b) {
            return true;
        }
        if active.len() + done.len() == limit || !active.insert(b) {
            return false;
        }
        let valid = match &f.blocks[b].terminator {
            Some(Terminator::Br(_) | Terminator::CondBr { .. }) => f.blocks[b]
                .terminator
                .as_ref()
                .unwrap()
                .edges()
                .iter()
                .all(|e| visit(f, e.block.index, merge, active, done, limit)),
            _ => false,
        };
        active.remove(&b);
        done.insert(b);
        valid
    }
    // A valid merge lies on every path, so only consider blocks on one
    // successor walk. Reaching its nth block already requires n distinct
    // region blocks. Grow the bound only when no smaller proof exists.
    let mut limit = f.blocks.len().min(4);
    loop {
        let mut best: Option<(usize, BTreeSet<usize>)> = None;
        let mut seen = BTreeSet::new();
        let mut merge = yes;
        while seen.len() <= limit
            && best
                .as_ref()
                .is_none_or(|(_, region)| seen.len() <= region.len())
            && seen.insert(merge)
        {
            let mut region = BTreeSet::new();
            let mut active = BTreeSet::new();
            let bound = best.as_ref().map_or(limit, |(_, region)| region.len());
            if visit(f, yes, merge, &mut active, &mut region, bound)
                && visit(f, no, merge, &mut active, &mut region, bound)
                && best.as_ref().is_none_or(|(other, previous)| {
                    (region.len(), merge) < (previous.len(), *other)
                })
            {
                best = Some((merge, region));
            }
            let Some(next) = f.blocks[merge]
                .terminator
                .as_ref()
                .and_then(|t| t.edges().into_iter().next())
            else {
                break;
            };
            merge = next.block.index;
        }
        if best.is_some() || limit == f.blocks.len() {
            return best;
        }
        limit = limit.saturating_mul(2).min(f.blocks.len());
    }
}
