//! Canonical universe levels, ordering and memoized level transforms.
use super::KResult;
use std::{
    cmp::Ordering,
    collections::{BTreeMap, HashMap, HashSet},
    hash::{DefaultHasher, Hash, Hasher},
    sync::{Arc, OnceLock},
};

/// Max of a constant, symbolic variables and unresolved imax terms with offsets.
/// Variables range over u64; overflow at instantiation is an error.
#[derive(Clone, Debug)]
pub(in crate::lowering::proofs) struct Level {
    constant: u64,
    // Numeric levels have no allocation. Symbolic terms are immutable
    // until a universe operation needs an updated normal form.
    terms: Option<Arc<LevelTerms>>,
}

type ComparedLevelTerms = HashSet<(*const LevelTerms, *const LevelTerms)>;

impl Ord for Level {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, &mut None)
    }
}

impl PartialEq for Level {
    fn eq(&self, other: &Self) -> bool {
        if self.constant != other.constant {
            return false;
        }
        match (&self.terms, &other.terms) {
            (None, None) => true,
            (Some(left), Some(right)) if Arc::ptr_eq(left, right) => true,
            (Some(left), Some(right)) => {
                left.variables == right.variables
                    && left.conditional.len() == right.conditional.len()
                    && LevelTerms::compare_conditional(left, right, &mut None).is_eq()
            }
            _ => false,
        }
    }
}

impl Eq for Level {}

impl Hash for Level {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.constant.hash(state);
        self.terms.hash(state);
    }
}

impl Level {
    fn cmp_with(&self, other: &Self, compared: &mut Option<ComparedLevelTerms>) -> Ordering {
        self.constant
            .cmp(&other.constant)
            .then_with(|| match (&self.terms, &other.terms) {
                (None, None) => Ordering::Equal,
                (None, Some(_)) => Ordering::Less,
                (Some(_), None) => Ordering::Greater,
                (Some(left), Some(right)) if Arc::ptr_eq(left, right) => Ordering::Equal,
                (Some(left), Some(right)) => left
                    .variables
                    .cmp(&right.variables)
                    .then_with(|| LevelTerms::compare_conditional(left, right, compared)),
            })
    }
}

impl PartialOrd for Level {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

#[derive(Clone)]
struct LevelTerms {
    variables: BTreeMap<String, u64>,
    conditional: BTreeMap<(Level, Level), u64>,
    conditional_hash: OnceLock<u64>,
    max_offset: Option<u64>,
}

impl LevelTerms {
    fn compare_conditional(
        left: &Arc<Self>,
        right: &Arc<Self>,
        compared: &mut Option<ComparedLevelTerms>,
    ) -> Ordering {
        if left.conditional.is_empty() || right.conditional.is_empty() {
            return left.conditional.len().cmp(&right.conditional.len());
        }
        // Both input graphs keep these term maps alive. Constants and
        // variable maps have already been compared by the caller.
        let key = (Arc::strong_count(left) > 1 && Arc::strong_count(right) > 1)
            .then_some((Arc::as_ptr(left), Arc::as_ptr(right)));
        if let Some(key) = key
            && compared.as_ref().is_some_and(|seen| seen.contains(&key))
        {
            return Ordering::Equal;
        }
        for (((a, b), offset), ((c, d), other_offset)) in
            left.conditional.iter().zip(&right.conditional)
        {
            let order = a
                .cmp_with(c, compared)
                .then_with(|| b.cmp_with(d, compared))
                .then_with(|| offset.cmp(other_offset));
            if !order.is_eq() {
                return order;
            }
        }
        let order = left.conditional.len().cmp(&right.conditional.len());
        if order.is_eq()
            && let Some(key) = key
        {
            let seen = compared.get_or_insert_with(HashSet::new);
            if seen.len() < 16_384 {
                seen.insert(key);
            }
        }
        order
    }

    fn new(variables: BTreeMap<String, u64>, conditional: BTreeMap<(Level, Level), u64>) -> Self {
        let max_offset = variables
            .values()
            .chain(conditional.values())
            .copied()
            .max();
        Self {
            variables,
            conditional,
            conditional_hash: OnceLock::new(),
            max_offset,
        }
    }

    fn make_mut(terms: &mut Arc<Self>) -> &mut Self {
        let terms = Arc::make_mut(terms);
        terms.conditional_hash.take();
        terms
    }
}

impl std::fmt::Debug for LevelTerms {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LevelTerms")
            .field("variables", &self.variables)
            .field("conditional", &self.conditional)
            .finish()
    }
}

impl Hash for LevelTerms {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.variables.hash(state);
        if self.conditional.is_empty() {
            self.conditional.hash(state);
        } else {
            // The cached digest depends only on structure. Equality still
            // compares the maps and does not depend on their allocation.
            self.conditional_hash
                .get_or_init(|| {
                    let mut hasher = DefaultHasher::new();
                    self.conditional.hash(&mut hasher);
                    hasher.finish()
                })
                .hash(state);
        }
    }
}

#[derive(Default)]
pub(super) struct LevelTransformCache {
    results: HashMap<(u64, *const LevelTerms), Level>,
    term_slots: usize,
}

impl Level {
    pub(super) fn is_numeric(&self) -> bool {
        self.terms.is_none()
    }

    pub fn number(constant: u64) -> Self {
        Self {
            constant,
            terms: None,
        }
    }

    pub fn variable(name: String) -> Self {
        Self {
            constant: 0,
            terms: Some(Arc::new(LevelTerms::new(
                BTreeMap::from([(name, 0)]),
                BTreeMap::new(),
            ))),
        }
    }

    pub fn successor(&self) -> KResult<Self> {
        self.offset(1)
    }

    fn offset(&self, by: u64) -> KResult<Self> {
        if by == 0 {
            return Ok(self.clone());
        }
        let mut result = self.clone();
        result.constant = result.constant.checked_add(by).ok_or("universe overflow")?;
        if let Some(terms) = &mut result.terms {
            let terms = LevelTerms::make_mut(terms);
            if let Some(max_offset) = &mut terms.max_offset {
                *max_offset = max_offset
                    .checked_add(by)
                    .ok_or("universe offset overflow")?;
            }
            for offset in terms
                .variables
                .values_mut()
                .chain(terms.conditional.values_mut())
            {
                // The largest offset was checked before updating the table.
                *offset += by;
            }
        }
        Ok(result.canonical())
    }

    fn max_offset(&self) -> Option<u64> {
        self.terms.as_ref().and_then(|terms| terms.max_offset)
    }

    pub(super) fn canonical(mut self) -> Self {
        // max(u+k,c) = u+k when k >= c, since u is nonnegative.
        if self
            .max_offset()
            .is_some_and(|offset| offset >= self.constant)
        {
            self.constant = 0;
        }
        self
    }

    pub fn maximum(&self, other: &Self) -> Self {
        let mut result = self.clone();
        result.accumulate_maximum(other);
        result.canonical()
    }

    pub(in crate::lowering::proofs) fn into_maximum(mut self, mut other: Self) -> Self {
        let term_count = |level: &Self| {
            level
                .terms
                .as_ref()
                .map_or(0, |terms| terms.variables.len() + terms.conditional.len())
        };
        // Retain the larger table when both operands have already been built.
        if term_count(&self) < term_count(&other) {
            std::mem::swap(&mut self, &mut other);
        }
        self.accumulate_maximum(&other);
        self.canonical()
    }

    // Accumulators can merge several maxima before discarding a
    // dominated constant. Keep the owned term maps across merges.
    pub(super) fn accumulate_maximum(&mut self, other: &Self) {
        self.constant = self.constant.max(other.constant);
        match (&mut self.terms, &other.terms) {
            (slot @ None, Some(terms)) => *slot = Some(terms.clone()),
            (Some(terms), Some(other)) if !Arc::ptr_eq(terms, other) => {
                let terms = LevelTerms::make_mut(terms);
                terms.max_offset = terms.max_offset.max(other.max_offset);
                for (name, offset) in &other.variables {
                    terms
                        .variables
                        .entry(name.clone())
                        .and_modify(|current| *current = (*current).max(*offset))
                        .or_insert(*offset);
                }
                for (term, offset) in &other.conditional {
                    terms
                        .conditional
                        .entry(term.clone())
                        .and_modify(|current| *current = (*current).max(*offset))
                        .or_insert(*offset);
                }
            }
            _ => {}
        }
    }

    pub(in crate::lowering::proofs) fn maximum_matches_bound(&self, bound: &Self) -> bool {
        // A merge can match the bound only when it adds no stronger term.
        if let Some(terms) = &self.terms {
            let Some(allowed) = &bound.terms else {
                return false;
            };
            if !Arc::ptr_eq(terms, allowed) {
                let variables_match = terms.variables.iter().all(|(name, offset)| {
                    allowed
                        .variables
                        .get(name)
                        .is_some_and(|limit| offset <= limit)
                });
                if !variables_match
                    || !terms.conditional.iter().all(|(condition, offset)| {
                        allowed
                            .conditional
                            .get(condition)
                            .is_some_and(|limit| offset <= limit)
                    })
                {
                    return false;
                }
            }
        }
        let constant = self.constant.max(bound.constant);
        let canonical = if bound.max_offset().is_some_and(|offset| offset >= constant) {
            0
        } else {
            constant
        };
        canonical == bound.constant
    }

    /// Prove a universe upper bound by comparing normalized max terms.
    /// Dropping an imax guard gives a sound upper bound on its contribution.
    pub(in crate::lowering::proofs) fn bounded_by(&self, bound: &Self) -> KResult<bool> {
        if self.maximum_matches_bound(bound) {
            return Ok(true);
        }
        if self
            .terms
            .as_ref()
            .is_none_or(|terms| terms.conditional.is_empty())
        {
            return Ok(false);
        }
        Ok(self
            .unconditional_upper_bound()?
            .maximum_matches_bound(bound))
    }

    fn unconditional_upper_bound(&self) -> KResult<Self> {
        self.unconditional_upper_bound_in(&mut None)
    }

    fn unconditional_upper_bound_in(
        &self,
        memo: &mut Option<LevelTransformCache>,
    ) -> KResult<Self> {
        self.transform_shared_terms(memo, |terms, memo| {
            let mut upper = Self::number(self.constant);
            if !terms.variables.is_empty() {
                upper.terms = Some(Arc::new(LevelTerms::new(
                    terms.variables.clone(),
                    BTreeMap::new(),
                )));
            }
            for ((left, right), offset) in &terms.conditional {
                let max = left
                    .unconditional_upper_bound_in(memo)?
                    .into_maximum(right.unconditional_upper_bound_in(memo)?);
                upper.accumulate_maximum(&max.offset(*offset)?);
            }
            Ok(upper)
        })
    }

    pub fn is_positive(&self) -> bool {
        self.constant > 0 || self.max_offset().is_some_and(|offset| offset > 0)
    }

    pub fn imax(&self, other: &Self) -> Self {
        if *other == Self::number(0) {
            return Self::number(0);
        }
        if other.is_positive() {
            return self.maximum(other);
        }
        // A positive right-hand level is at least one. A zero
        // right-hand level makes imax zero regardless of the left operand.
        if self == other || *self == Self::number(0) || *self == Self::number(1) {
            return other.clone();
        }
        // Both sides are zero when the innermost right operand is zero.
        // Otherwise both sides are the maximum of the three operands.
        if other.constant == 0
            && let Some(terms) = &other.terms
            && terms.variables.is_empty()
            && terms.conditional.len() == 1
            && let Some(((left, right), 0)) = terms.conditional.first_key_value()
        {
            return self.maximum(left).imax(right);
        }
        Self {
            constant: 0,
            terms: Some(Arc::new(LevelTerms::new(
                BTreeMap::new(),
                BTreeMap::from([((self.clone(), other.clone()), 0)]),
            ))),
        }
    }

    #[cfg(test)]
    pub(super) fn instantiate(&self, levels: &BTreeMap<String, Level>) -> KResult<Self> {
        self.instantiate_in(levels, &mut None)
    }

    pub(super) fn instantiate_in(
        &self,
        levels: &BTreeMap<String, Level>,
        memo: &mut Option<LevelTransformCache>,
    ) -> KResult<Self> {
        self.transform_shared_terms(memo, |terms, memo| {
            let mut result = Self::number(self.constant);
            for (name, offset) in &terms.variables {
                let value = levels
                    .get(name)
                    .cloned()
                    .unwrap_or_else(|| Self::variable(name.clone()));
                result.accumulate_maximum(&value.offset(*offset)?);
            }
            for ((left, right), offset) in &terms.conditional {
                // Resolve the guard first: an imax with a zero right-hand level
                // discards its left-hand level.
                let right = right.instantiate_in(levels, memo)?;
                let value = if right == Self::number(0) {
                    right
                } else {
                    left.instantiate_in(levels, memo)?.imax(&right)
                };
                result.accumulate_maximum(&value.offset(*offset)?);
            }
            Ok(result)
        })
    }

    fn transform_shared_terms(
        &self,
        memo: &mut Option<LevelTransformCache>,
        transform: impl FnOnce(&LevelTerms, &mut Option<LevelTransformCache>) -> KResult<Self>,
    ) -> KResult<Self> {
        let Some(terms) = &self.terms else {
            return Ok(self.clone());
        };
        // A level can use the same terms with a different constant.
        // The source graph keeps their allocations alive during this walk.
        let key = (!terms.conditional.is_empty() && Arc::strong_count(terms) > 1)
            .then_some((self.constant, Arc::as_ptr(terms)));
        if let Some(key) = key
            && let Some(value) = memo.as_ref().and_then(|memo| memo.results.get(&key))
        {
            return Ok(value.clone());
        }
        let result = transform(terms, memo)?.canonical();
        if let Some(key) = key {
            const MAX_SHARED_LEVELS: usize = 16_384;
            const MAX_TERM_SLOTS: usize = 262_144;
            let slots = result
                .terms
                .as_ref()
                .map_or(0, |terms| terms.variables.len() + terms.conditional.len());
            let memo = memo.get_or_insert_with(LevelTransformCache::default);
            if memo.results.len() < MAX_SHARED_LEVELS && slots <= MAX_TERM_SLOTS - memo.term_slots {
                memo.term_slots += slots;
                memo.results.insert(key, result.clone());
            }
        }
        Ok(result)
    }
}

#[cfg(test)]
mod tests;
