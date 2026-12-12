//! Exact free variables projected onto a small set of potential capture names.
use super::Expr;
use std::{collections::HashMap, sync::Arc};

pub(super) fn any_free(value: &Expr, targets: &mut [u64]) -> Option<bool> {
    debug_assert!(targets.len() <= 64);
    targets.sort_unstable();
    ProjectedFree::new(targets, 4096)
        .expression(value, 256)
        .map(|mask| mask != 0)
}

struct ProjectedFree<'a> {
    targets: &'a [u64],
    // A node reports free names relative to itself. A parent binder removes
    // its own bit after looking up the body, so cache keys need no scope.
    seen: HashMap<*const Expr, u64>,
    remaining: usize,
    #[cfg(test)]
    visits: usize,
}

impl<'a> ProjectedFree<'a> {
    fn new(targets: &'a [u64], remaining: usize) -> Self {
        Self {
            targets,
            seen: HashMap::new(),
            remaining,
            #[cfg(test)]
            visits: 0,
        }
    }

    fn bit(&self, binder: u64) -> u64 {
        self.targets
            .binary_search(&binder)
            .map_or(0, |index| 1 << index)
    }

    fn shared(&mut self, term: &Arc<Expr>, depth: usize) -> Option<u64> {
        if !term.has_scoped_children() || Arc::strong_count(term) == 1 {
            return self.expression(term, depth);
        }
        let address = Arc::as_ptr(term);
        if let Some(&mask) = self.seen.get(&address) {
            return Some(mask);
        }
        let mask = self.expression(term, depth)?;
        self.seen.insert(address, mask);
        Some(mask)
    }

    fn expression(&mut self, term: &Expr, depth: usize) -> Option<u64> {
        self.remaining = self.remaining.checked_sub(1)?;
        #[cfg(test)]
        {
            self.visits += 1;
        }
        let depth = depth.checked_sub(1)?;
        Some(match term {
            Expr::Var(id) => self.bit(*id),
            Expr::Product(terms) | Expr::Tuple(terms) => terms
                .iter()
                .try_fold(0, |mask, term| Some(mask | self.expression(term, depth)?))?,
            Expr::Project(term, _) | Expr::LeanProject(term, ..) => self.expression(term, depth)?,
            Expr::Eliminate(elimination) => elimination
                .terms()
                .into_iter()
                .try_fold(0, |mask, term| Some(mask | self.expression(term, depth)?))?,
            Expr::Apply(function, argument) => {
                self.shared(function, depth)? | self.shared(argument, depth)?
            }
            Expr::Lambda(id, domain, body)
            | Expr::Pi(id, domain, body)
            | Expr::Fix(id, domain, body) => {
                self.shared(domain, depth)? | (self.shared(body, depth)? & !self.bit(*id))
            }
            Expr::Let(id, domain, value, body) => {
                self.expression(domain, depth)?
                    | self.expression(value, depth)?
                    | (self.expression(body, depth)? & !self.bit(*id))
            }
            _ => 0,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lowering::proofs::kernel::{Level, Sort, apply};

    #[test]
    fn projected_capture_search_does_not_rescan_bound_name_false_positives() {
        let targets: Vec<_> = (1..=32).collect();
        let unrelated = (0..120).fold(Expr::Var(1000), |term, index| {
            apply(Expr::Var(1001 + index), term)
        });
        let mut branches = vec![unrelated];
        let annotation = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        branches.extend(
            targets
                .iter()
                .map(|&id| Expr::Lambda(id, annotation.clone(), Arc::new(Expr::Var(id)))),
        );
        let value = Expr::Tuple(branches);
        let hints = super::super::variable_candidates(&value).expect("bounded coarse candidates");
        assert!(targets.iter().all(|id| hints.contains(id)));
        let mut combined = ProjectedFree::new(&targets, 4096);
        assert_eq!(combined.expression(&value, 256), Some(0));
        let repeated: usize = targets
            .iter()
            .map(|id| {
                let one = [*id];
                let mut individual = ProjectedFree::new(&one, 4096);
                assert_eq!(individual.expression(&value, 256), Some(0));
                individual.visits
            })
            .sum();
        eprintln!(
            "coarse false positives: {repeated} individual visits vs {} projected",
            combined.visits
        );
        assert_eq!(repeated, combined.visits * targets.len());
    }

    #[test]
    fn projected_capture_search_respects_binding_and_budget() {
        let targets = [1, 2, 3];
        let value = Expr::Let(
            2,
            Box::new(Expr::Var(2)),
            Box::new(Expr::Var(1)),
            Box::new(apply(Expr::Var(2), Expr::Var(3))),
        );
        let mut projection = ProjectedFree::new(&targets, 64);
        assert_eq!(projection.expression(&value, 64), Some(0b111));
        let mut projection = ProjectedFree::new(&targets, 2);
        assert_eq!(projection.expression(&value, 64), None);
        let mut projection = ProjectedFree::new(&targets, 64);
        assert_eq!(projection.expression(&value, 1), None);
    }
}
