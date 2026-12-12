use crate::core_ir::*;
use std::collections::{BTreeMap, BTreeSet, VecDeque};

use super::functions::{context, region_index};
use super::{ErrorKind, Result, require};

pub(super) fn verify_regions(id: FunctionId, f: &Function) -> Result<()> {
    let mut sites = BTreeMap::new();
    let mut references = BTreeMap::new();
    for (b, block) in f.blocks.iter().enumerate() {
        for (i, ins) in block.instructions.iter().enumerate() {
            if let Operation::LocalAllocInit { region, .. } = ins.operation {
                require(
                    sites.insert(region, (b, i)).is_none(),
                    ErrorKind::Region,
                    "multiple allocation sites for region",
                )
                .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
                references.insert(ins.result.id, region);
            }
        }
    }
    require(
        sites.len() == f.regions.len(),
        ErrorKind::Region,
        "region has no allocation site",
    )?;
    // Exact live sets must agree at joins. Ending the old dynamic instance on
    // a backedge permits executing the same allocation site in the next iteration.
    let mut incoming: Vec<Option<BTreeSet<RegionId>>> = vec![None; f.blocks.len()];
    incoming[f.entry.index] = Some(BTreeSet::new());
    let mut queue = VecDeque::from([f.entry.index]);
    while let Some(b) = queue.pop_front() {
        let block = &f.blocks[b];
        let mut live = incoming[b].clone().unwrap();
        let check_use = |operands: Vec<ValueId>, live: &BTreeSet<RegionId>| -> Result<()> {
            for v in operands {
                if let Some(r) = references.get(&v) {
                    require(
                        live.contains(r),
                        ErrorKind::Region,
                        "use after explicit region end",
                    )?;
                }
            }
            Ok(())
        };
        for (i, ins) in block.instructions.iter().enumerate() {
            (|| {
                check_use(ins.operation.operands(), &live)?;
                if let Operation::LocalAllocInit { region, .. } = ins.operation {
                    require(
                        live.insert(region),
                        ErrorKind::Region,
                        "region reallocated while still live",
                    )?;
                }
                Ok(())
            })()
            .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
        }
        let end = |regions: &[RegionId]| -> Result<BTreeSet<RegionId>> {
            let mut out = live.clone();
            for r in regions {
                region_index(f, id, *r)?;
                require(
                    out.remove(r),
                    ErrorKind::Region,
                    "ending inactive/duplicate region",
                )?;
            }
            Ok(out)
        };
        let term = block.terminator.as_ref().unwrap();
        (|| {
            check_use(term.operands(), &live)?;
            match term {
                Terminator::Trap { end_regions }
                | Terminator::Return { end_regions, .. }
                | Terminator::CallNever { end_regions, .. }
                | Terminator::NonReturning { end_regions, .. } => {
                    require(
                        end(end_regions)?.is_empty(),
                        ErrorKind::Region,
                        "live region at function exit",
                    )?;
                }
                _ => {
                    for edge in term.edges() {
                        let out = end(&edge.end_regions)?;
                        check_use(edge.arguments.clone(), &out)?;
                        let dest = edge.block.index;
                        if let Some(existing) = &incoming[dest] {
                            require(
                                existing == &out,
                                ErrorKind::Region,
                                "inconsistent live regions at join/backedge",
                            )?;
                        } else {
                            incoming[dest] = Some(out);
                            queue.push_back(dest);
                        }
                    }
                }
            }
            Ok(())
        })()
        .map_err(|e| context(e, id, b, None, &block.origin))?;
    }
    Ok(())
}
