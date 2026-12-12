//! Conservative variable membership for repeated capture checks.
use super::Expr;
use std::sync::{Arc, Weak};

#[derive(Clone, Copy)]
struct Footprint {
    minimum: u64,
    maximum: u64,
    // Two words keep the slot the same size after adding the identifier bound.
    mask: [u64; 2],
    maximum_identifier: u64,
}

impl Footprint {
    const EMPTY: Self = Self {
        minimum: u64::MAX,
        maximum: 0,
        mask: [0; 2],
        maximum_identifier: 0,
    };

    fn bit(id: u64) -> (usize, u64) {
        let hash = id.wrapping_mul(0x9e37_79b9_7f4a_7c15) >> 57;
        ((hash >> 6) as usize, 1 << (hash & 63))
    }

    fn one(id: u64) -> Self {
        let mut mask = [0; 2];
        let (word, bit) = Self::bit(id);
        mask[word] = bit;
        Self {
            minimum: id,
            maximum: id,
            mask,
            maximum_identifier: id,
        }
    }

    fn include_binder(mut self, id: u64) -> Self {
        self.maximum_identifier = self.maximum_identifier.max(id);
        self
    }

    fn union(self, other: Self) -> Self {
        Self {
            minimum: self.minimum.min(other.minimum),
            maximum: self.maximum.max(other.maximum),
            mask: [self.mask[0] | other.mask[0], self.mask[1] | other.mask[1]],
            maximum_identifier: self.maximum_identifier.max(other.maximum_identifier),
        }
    }

    fn could_contain(self, id: u64) -> bool {
        if id < self.minimum || id > self.maximum {
            return false;
        }
        let (word, bit) = Self::bit(id);
        self.mask[word] & bit != 0
    }
}

/// Entries summarize immutable allocations independently of the surrounding
/// binders and the name being tested. A weak owner prevents address reuse
/// without retaining the expression graph.
#[derive(Default)]
pub(super) struct CaptureFootprints {
    slots: Vec<Option<(Weak<Expr>, Footprint)>>,
    #[cfg(test)]
    visits: usize,
}

impl CaptureFootprints {
    const CAPACITY: usize = 1 << 18;
    const MAX_VISITS: usize = 32_768;
    const MAX_DEPTH: usize = 768;

    pub(super) fn absent(&mut self, value: &Arc<Expr>, id: u64) -> bool {
        if self.slots.is_empty() {
            self.slots.resize_with(Self::CAPACITY, || None);
        }
        // An incomplete traversal never certifies absence.
        let mut remaining = Self::MAX_VISITS;
        self.shared(value, Self::MAX_DEPTH, &mut remaining)
            .is_some_and(|footprint| !footprint.could_contain(id))
    }

    fn index(pointer: *const Expr) -> usize {
        let address = pointer as usize;
        ((address >> 4).wrapping_mul(0x9e37_79b1) ^ (address >> 25))
            & (Self::CAPACITY - 1)
    }

    /// Consult only a completed footprint. A miss leaves the caller to its
    /// usual exact walk.
    pub(super) fn known_absent(&self, term: &Arc<Expr>, id: u64) -> bool {
        let pointer = Arc::as_ptr(term);
        self.slots
            .get(Self::index(pointer))
            .and_then(Option::as_ref)
            .is_some_and(|(owner, footprint)| {
                owner.as_ptr() == pointer && !footprint.could_contain(id)
            })
    }

    /// Exact maximum of variable and binder IDs in the already summarized term.
    pub(super) fn known_maximum(&self, term: &Arc<Expr>) -> Option<u64> {
        let pointer = Arc::as_ptr(term);
        let (owner, footprint) = self.slots.get(Self::index(pointer))?.as_ref()?;
        (owner.as_ptr() == pointer).then_some(footprint.maximum_identifier)
    }

    fn shared(
        &mut self,
        term: &Arc<Expr>,
        depth: usize,
        remaining: &mut usize,
    ) -> Option<Footprint> {
        if !term.has_scoped_children() || Arc::strong_count(term) == 1 {
            return self.expression(term, depth, remaining);
        }
        let pointer = Arc::as_ptr(term);
        let index = Self::index(pointer);
        if let Some((owner, footprint)) = &self.slots[index]
            && owner.as_ptr() == pointer
        {
            return Some(*footprint);
        }
        let footprint = self.expression(term, depth, remaining)?;
        self.slots[index] = Some((Arc::downgrade(term), footprint));
        Some(footprint)
    }

    fn expression(&mut self, term: &Expr, depth: usize, remaining: &mut usize) -> Option<Footprint> {
        let depth = depth.checked_sub(1)?;
        *remaining = remaining.checked_sub(1)?;
        #[cfg(test)]
        {
            self.visits += 1;
        }
        Some(match term {
            Expr::Var(id) => Footprint::one(*id),
            Expr::Product(terms) | Expr::Tuple(terms) => terms.iter().try_fold(
                Footprint::EMPTY,
                |prior, child| Some(prior.union(self.expression(child, depth, remaining)?)),
            )?,
            Expr::Project(child, _) | Expr::LeanProject(child, ..) => {
                self.expression(child, depth, remaining)?
            }
            Expr::Eliminate(elimination) => elimination.terms().into_iter().try_fold(
                Footprint::EMPTY,
                |prior, child| Some(prior.union(self.expression(child, depth, remaining)?)),
            )?,
            // Keeping bound occurrences makes the summary conservative.
            Expr::Fix(id, a, b) | Expr::Pi(id, a, b) | Expr::Lambda(id, a, b) => {
                self.shared(a, depth, remaining)?.union(self.shared(b, depth, remaining)?)
                    .include_binder(*id)
            }
            Expr::Apply(a, b) => {
                self.shared(a, depth, remaining)?.union(self.shared(b, depth, remaining)?)
            }
            Expr::Let(id, ty, value, body) => self.expression(ty, depth, remaining)?
                .union(self.expression(value, depth, remaining)?)
                .union(self.expression(body, depth, remaining)?)
                .include_binder(*id),
            // Like the exact lexical walk, do not open closed global payloads.
            Expr::Global(..)
            | Expr::Sort(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(_)
            | Expr::LeanUniverseInstance(_)
            | Expr::LeanQuotElim(..)
            | Expr::LeanNestedRec(..) => Footprint::EMPTY,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lowering::proofs::kernel::{Sort, free};

    #[test]
    fn capture_footprint_reuses_a_dag_across_names() {
        let mut root = Arc::new(Expr::Lambda(
            3,
            Arc::new(Expr::Sort(Sort::Prop)),
            Arc::new(Expr::Var(3)),
        ));
        for _ in 0..17 {
            root = Arc::new(Expr::Apply(root.clone(), root));
        }
        let retained = root.clone();
        let mut footprints = CaptureFootprints::default();
        assert!(footprints.absent(&root, 4));
        let first_visits = footprints.visits;
        assert!(first_visits < 64);
        for id in 4..1028 {
            assert!(footprints.absent(&root, id));
        }
        assert_eq!(first_visits, footprints.visits);
        assert!(!footprints.absent(&root, 3));
        assert!(!free(&root, 3));
        assert_eq!(Arc::strong_count(&retained), 2);
    }

    #[test]
    fn capture_footprint_ignores_incomplete_scans() {
        let root = Arc::new(Expr::Apply(
            Arc::new(Expr::Var(u64::MAX)),
            Arc::new(Expr::Var(0)),
        ));
        let mut footprints = CaptureFootprints::default();
        assert!(footprints.expression(&root, 2, &mut 1).is_none());
        assert!(!footprints.absent(&root, u64::MAX));
        assert!(!footprints.absent(&root, 0));
    }
}
