//! Bounded alpha comparison and reuse of shared syntax.
use super::{Expr, LeanSharedSyntaxStats};
use std::{
    collections::{HashMap, HashSet},
    sync::{Arc, Weak},
};

#[derive(Default)]
pub(super) struct SharedSyntaxMemo {
    nodes: HashMap<(*const Expr, *const Expr), SharedSyntaxEntry>,
    pub(super) activity: Option<LeanSharedSyntaxStats>,
    admissions_until_sweep: usize,
}

struct SharedSyntaxEntry {
    owners: [Weak<Expr>; 2],
    equal: bool,
}

impl SharedSyntaxMemo {
    pub(super) fn new(collect: bool) -> Self {
        Self {
            activity: collect.then(LeanSharedSyntaxStats::default),
            ..Self::default()
        }
    }

    const CAPACITY: usize = 16_384;
    const MIN_REUSABLE_VISITS: usize = 32;
    const SWEEP_INTERVAL: usize = 4096;

    fn remember(
        &mut self,
        key: (*const Expr, *const Expr),
        left: &Arc<Expr>,
        right: &Arc<Expr>,
        equal: bool,
    ) {
        self.admissions_until_sweep = self.admissions_until_sweep.saturating_sub(1);
        if self.nodes.len() == Self::CAPACITY {
            if self.admissions_until_sweep != 0 {
                return;
            }
            // A pair with a dropped endpoint cannot match any future query.
            // Keep both weak owners for entries that still have live endpoints.
            self.nodes
                .retain(|_, entry| entry.owners.iter().all(|owner| owner.strong_count() != 0));
            self.admissions_until_sweep = Self::SWEEP_INTERVAL;
            if let Some(activity) = &mut self.activity {
                activity.reclaim_sweeps += 1;
                activity.reclaimed_pairs += Self::CAPACITY - self.nodes.len();
            }
            if self.nodes.len() == Self::CAPACITY {
                return;
            }
        }

        self.nodes.insert(
            key,
            SharedSyntaxEntry {
                owners: [Arc::downgrade(left), Arc::downgrade(right)],
                equal,
            },
        );
        if let Some(activity) = &mut self.activity {
            activity.peak_entries = activity.peak_entries.max(self.nodes.len());
        }
    }

    fn lookup(&mut self, key: &(*const Expr, *const Expr)) -> Option<bool> {
        let result = self.nodes.get(key).map(|entry| entry.equal);
        if let Some(activity) = &mut self.activity {
            activity.lookups += 1;
            activity.hits += usize::from(result.is_some());
            activity.mismatch_hits += usize::from(result == Some(false));
        }
        result
    }
}

#[derive(Default)]
pub(super) struct SyntaxMemo {
    equivalent: HashSet<(*const Expr, *const Expr, usize)>,
    scope: usize,
    next_scope: usize,
}

#[derive(Default)]
struct SyntaxBindingIndex {
    positions: [HashMap<u64, usize>; 2],
    shadowed: Vec<[Option<usize>; 2]>,
}

impl SyntaxBindingIndex {
    fn push(&mut self, names: [u64; 2]) {
        let depth = self.shadowed.len();
        self.shadowed.push(std::array::from_fn(|side| {
            self.positions[side].insert(names[side], depth)
        }));
    }

    fn pop(&mut self, names: [u64; 2]) {
        let shadowed = self.shadowed.pop().expect("binding from this comparison");
        for ((positions, name), previous) in self.positions.iter_mut().zip(names).zip(shadowed) {
            if let Some(previous) = previous {
                positions.insert(name, previous);
            } else {
                positions.remove(&name);
            }
        }
    }
}

/// Recognize alpha-equivalent checked syntax before unfolding either side.
/// A miss only selects the ordinary conversion path.
pub(super) struct SyntaxComparison<'cache> {
    pub(super) shared_memo: Option<&'cache mut SharedSyntaxMemo>,
    memo: Option<SyntaxMemo>,
    pub(super) remaining: usize,
    binders: Vec<(u64, u64)>,
    binding_index: Option<Box<SyntaxBindingIndex>>,
    deep_variable_lookups: u8,
    renamed_binders: usize,
}
impl SyntaxComparison<'_> {
    pub(super) fn new(remaining: usize, memo: Option<SyntaxMemo>) -> Self {
        Self {
            shared_memo: None,
            memo,
            remaining,
            binders: Vec::new(),
            binding_index: None,
            deep_variable_lookups: 0,
            renamed_binders: 0,
        }
    }

    pub(super) fn equal(&mut self, left: &Expr, right: &Expr) -> bool {
        self.equal_mode::<false>(left, right)
    }

    pub(super) fn equal_mode<const EXACT_PAYLOADS: bool>(
        &mut self,
        left: &Expr,
        right: &Expr,
    ) -> bool {
        let Some(remaining) = self.remaining.checked_sub(1) else {
            return false;
        };
        self.remaining = remaining;
        // Shared terms can still mention variables bound outside the term.
        // Identical bindings interpret those references alike.
        if std::ptr::eq(left, right) && self.renamed_binders == 0 {
            return true;
        }
        match (left, right) {
            (Expr::Var(a), Expr::Var(b)) if self.renamed_binders != 0 => {
                self.equal_bound_variables(*a, *b)
            }
            (Expr::Var(a), Expr::Var(b)) => a == b,
            (Expr::Sort(a), Expr::Sort(b)) => a == b,
            (Expr::LeanNat(a, ai), Expr::LeanNat(b, bi)) => {
                a == b && (!EXACT_PAYLOADS || Arc::ptr_eq(ai, bi))
            }
            (Expr::LeanString(a, at), Expr::LeanString(b, bt)) => {
                a == b && (!EXACT_PAYLOADS || self.equal_mode::<EXACT_PAYLOADS>(at, bt))
            }
            (Expr::LeanNatOperation(a), Expr::LeanNatOperation(b)) => Arc::ptr_eq(a, b),
            (Expr::LeanUniverseInstance(a), Expr::LeanUniverseInstance(b)) => {
                Arc::ptr_eq(a, b) || (Arc::ptr_eq(&a.template, &b.template) && a.levels == b.levels)
            }
            (Expr::LeanQuotElim(a, ctor_a, ls_a, ta), Expr::LeanQuotElim(b, ctor_b, ls_b, tb)) => {
                a == b
                    && ctor_a == ctor_b
                    && ls_a == ls_b
                    && (!EXACT_PAYLOADS || self.equal_mode::<EXACT_PAYLOADS>(ta, tb))
            }
            (Expr::LeanNestedRec(group, member, level), Expr::LeanNestedRec(other, m, l)) => {
                Arc::ptr_eq(group, other) && member == m && level == l
            }
            (Expr::Global(a, al, at, ab), Expr::Global(b, bl, bt, bb)) => {
                a == b
                    && al == bl
                    && (!EXACT_PAYLOADS
                        || (self.equal_mode::<EXACT_PAYLOADS>(at, bt)
                            && match (ab, bb) {
                                (Some(a), Some(b)) => self.equal_mode::<EXACT_PAYLOADS>(a, b),
                                (None, None) => true,
                                _ => false,
                            }))
            }
            (Expr::Apply(f, a), Expr::Apply(g, b)) => {
                self.equal_shared::<EXACT_PAYLOADS>(f, g)
                    && self.equal_shared::<EXACT_PAYLOADS>(a, b)
            }
            (Expr::Eliminate(a), Expr::Eliminate(b)) => {
                a.same_shape(b)
                    && a.terms()
                        .into_iter()
                        .zip(b.terms())
                        .all(|(left, right)| self.equal_mode::<EXACT_PAYLOADS>(left, right))
            }
            (Expr::Project(a, i), Expr::Project(b, j)) => {
                i == j && self.equal_mode::<EXACT_PAYLOADS>(a, b)
            }
            (Expr::LeanProject(a, i, p), Expr::LeanProject(b, j, q)) => {
                i == j
                    && (if EXACT_PAYLOADS {
                        Arc::ptr_eq(p, q)
                    } else {
                        p.family == q.family
                    })
                    && self.equal_mode::<EXACT_PAYLOADS>(a, b)
            }
            (Expr::Pi(x, a, c), Expr::Pi(y, b, d))
            | (Expr::Lambda(x, a, c), Expr::Lambda(y, b, d)) => {
                self.equal_mode::<EXACT_PAYLOADS>(a, b)
                    && self.under::<EXACT_PAYLOADS>(*x, c, *y, d)
            }
            (Expr::Fix(x, a, c), Expr::Fix(y, b, d)) => {
                self.equal_mode::<EXACT_PAYLOADS>(a, b)
                    && self.under::<EXACT_PAYLOADS>(*x, c, *y, d)
            }
            (Expr::Let(x, a, v, c), Expr::Let(y, b, w, d)) => {
                self.equal_mode::<EXACT_PAYLOADS>(a, b)
                    && self.equal_mode::<EXACT_PAYLOADS>(v, w)
                    && self.under::<EXACT_PAYLOADS>(*x, c, *y, d)
            }
            _ => false,
        }
    }

    fn equal_shared<const EXACT_PAYLOADS: bool>(
        &mut self,
        left: &Arc<Expr>,
        right: &Arc<Expr>,
    ) -> bool {
        if Arc::ptr_eq(left, right)
            || !matches!(
                (left.as_ref(), right.as_ref()),
                (Expr::Apply(..), Expr::Apply(..))
            )
        {
            return self.equal_mode::<EXACT_PAYLOADS>(left, right);
        }
        let Some(memo) = &self.memo else {
            return self.equal_mode::<EXACT_PAYLOADS>(left, right);
        };
        // The source terms own these nodes throughout this comparison.
        // Reuse a pair only under the same correspondence of binders.
        let key = (Arc::as_ptr(left), Arc::as_ptr(right), memo.scope);
        if memo.equivalent.contains(&key) {
            let Some(remaining) = self.remaining.checked_sub(1) else {
                return false;
            };
            self.remaining = remaining;
            return true;
        }
        // With no renamed enclosing binders, both sides attach every free
        // identifier to the same outer binding. Another probe can reuse the
        // result without carrying this pass's binder stack.
        let reusable = !EXACT_PAYLOADS && self.renamed_binders == 0;
        let shared_key = (key.0, key.1);
        if reusable
            && let Some(shared_memo) = &mut self.shared_memo
            && let Some(equal) = shared_memo.lookup(&shared_key)
        {
            let Some(remaining) = self.remaining.checked_sub(1) else {
                return false;
            };
            self.remaining = remaining;
            return equal;
        }
        let initial = self.remaining;
        let equal = self.equal_mode::<EXACT_PAYLOADS>(left, right);
        let visits = initial - self.remaining;
        if equal
            && visits >= 8
            && let Some(memo) = &mut self.memo
        {
            memo.equivalent.insert(key);
        }
        // A comparison that still has fuel finished at a syntactic mismatch.
        // This only skips the syntax probe. Conversion can still unfold terms.
        if reusable
            && visits >= SharedSyntaxMemo::MIN_REUSABLE_VISITS
            && (equal || self.remaining > 0)
            && let Some(shared_memo) = &mut self.shared_memo
        {
            shared_memo.remember(shared_key, left, right, equal);
        }
        equal
    }

    fn equal_bound_variables(&mut self, left: u64, right: u64) -> bool {
        // A few lookups in a deep scope are cheaper than building an index.
        if self.binding_index.is_none() && self.binders.len() > 16 {
            self.deep_variable_lookups += 1;
            if self.deep_variable_lookups == 8 {
                let mut index = Box::<SyntaxBindingIndex>::default();
                for &(x, y) in &self.binders {
                    index.push([x, y]);
                }
                self.binding_index = Some(index);
            }
        }
        if let Some(index) = &self.binding_index {
            match (
                index.positions[0].get(&left),
                index.positions[1].get(&right),
            ) {
                (None, None) => left == right,
                (left, right) => left == right,
            }
        } else {
            // The first matching binder must bind both variables.
            match self
                .binders
                .iter()
                .rev()
                .find(|&&(x, y)| x == left || y == right)
            {
                Some(&(x, y)) => x == left && y == right,
                None => left == right,
            }
        }
    }

    fn under<const EXACT_PAYLOADS: bool>(
        &mut self,
        x: u64,
        left: &Expr,
        y: u64,
        right: &Expr,
    ) -> bool {
        if let Some(index) = &mut self.binding_index {
            index.push([x, y]);
        }
        self.binders.push((x, y));
        let renamed = usize::from(x != y);
        self.renamed_binders += renamed;
        let outer_scope = self.memo.as_mut().map(|memo| {
            memo.next_scope += 1;
            std::mem::replace(&mut memo.scope, memo.next_scope)
        });
        let equal = self.equal_mode::<EXACT_PAYLOADS>(left, right);
        if let (Some(scope), Some(memo)) = (outer_scope, &mut self.memo) {
            memo.scope = scope;
        }
        self.binders.pop();
        if let Some(index) = &mut self.binding_index {
            index.pop([x, y]);
        }
        self.renamed_binders -= renamed;
        equal
    }
}

#[cfg(test)]
mod tests;
