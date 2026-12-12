//! Small predicative logical kernel. Source names never identify bound variables.
//! Not a runtime interpreter: only checked finite lambda terms are reduced.
use std::{
    borrow::Cow,
    cell::Cell,
    cmp::{Ordering, Reverse},
    collections::{BTreeMap, BTreeSet, BinaryHeap, HashMap, HashSet, VecDeque},
    hash::{BuildHasherDefault, DefaultHasher, Hash, Hasher},
    sync::{Arc, Mutex, OnceLock, Weak},
};

mod cache_diagnostics;
mod canonical_shape;
mod capture_footprint;
mod large_naturals;
mod natural_reduction;
mod projected_free;
mod shape_cache;
mod substitution;

use cache_diagnostics::{CacheKind, CacheTracker, ConversionWork, HeadWorkKind, MissOperands};
pub use cache_diagnostics::{
    LeanCacheActivity, LeanCheckFailure, LeanCheckingAdmissionRepeat, LeanCheckingAdmissionSample,
    LeanCheckingFuelCall, LeanCheckingFuelFrame, LeanCheckingFuelTrace, LeanComposedKeyRejections,
    LeanConversionDepthSample, LeanConversionDepthStats, LeanConversionDepthTrace,
    LeanConversionHead, LeanConversionOperand, LeanConversionProbeStats, LeanConversionProbes,
    LeanExactConversionStats, LeanHeadWorkSample, LeanHeadWorkStats, LeanHeadWorkSummary,
    LeanJudgmentKeyStats, LeanNaturalComparisonStats, LeanNormalizationCall,
    LeanNormalizationDepthCalls, LeanNormalizationDepthFrame, LeanNormalizationDepthTrace,
    LeanNormalizationStorage, LeanRepeatedConversion, LeanRepeatedConversionPattern,
    LeanRepeatedNormalization, LeanReplayCacheStats, LeanSharedSyntaxStats,
    LeanSubstitutionAbsenceActivity, LeanUniverseSpecializationStats,
};
use capture_footprint::CaptureFootprints;
use shape_cache::ShapeConversions;
pub(super) use substitution::substitute;
use substitution::{AbsentVariables, Substitution};

pub(super) type KResult<T> = Result<T, String>;

/// Shared bound for importing and specializing deep checked Lean expressions.
pub(super) const MAX_CHECKED_LEAN_TERM_DEPTH: usize = 2_048;

/// Types of the local binders visible to the kernel.
#[derive(Clone, Debug, Default)]
pub(super) struct KernelContext {
    types: BTreeMap<u64, Expr>,
    // The largest binder identity in the keys and local types. Compute it
    // only when a fresh binder is needed, then extend it with each new binding.
    maximum_binding_id: Cell<Option<u64>>,
    // Created only when a judgment is worth remembering. Clones of the
    // same context share it until a binding changes.
    judgment_scope: Option<Arc<u8>>,
    binder_parent: Option<BinderParent>,
    local_definitions: BTreeMap<u64, Arc<Expr>>,
    // Identifies the local values shared by this context and its extensions.
    let_scope: u64,
}

impl KernelContext {
    pub(super) fn new() -> Self {
        Self::default()
    }
}

impl<const N: usize> From<[(u64, Expr); N]> for KernelContext {
    fn from(types: [(u64, Expr); N]) -> Self {
        Self {
            types: types.into(),
            ..Self::default()
        }
    }
}

impl std::ops::Deref for KernelContext {
    type Target = BTreeMap<u64, Expr>;

    fn deref(&self) -> &Self::Target {
        &self.types
    }
}

/// An existing context plus one new binder and no new local value.
#[derive(Clone, Debug)]
struct BinderParent {
    scope: Weak<u8>,
    let_scope: u64,
    introduced: u64,
}

struct PreviousBinding {
    binder_parent: Option<BinderParent>,
    ty: Option<Expr>,
    maximum_binding_id: Option<u64>,
    judgment_scope: Option<Arc<u8>>,
}

impl KernelContext {
    pub(super) fn insert(&mut self, binder: u64, ty: Expr) -> Option<Expr> {
        self.judgment_scope = None;
        self.binder_parent = None;
        self.set_binding_type(binder, ty)
    }

    fn enter_binding(&mut self, binder: u64, ty: Expr) -> PreviousBinding {
        PreviousBinding {
            binder_parent: self.binder_parent.take(),
            maximum_binding_id: self.maximum_binding_id.get(),
            ty: self.set_binding_type(binder, ty),
            judgment_scope: self.judgment_scope.take(),
        }
    }

    fn set_binding_type(&mut self, binder: u64, ty: Expr) -> Option<Expr> {
        use std::collections::btree_map::Entry;
        match self.types.entry(binder) {
            Entry::Occupied(mut entry) => {
                // The shadowed type may have supplied the maximum.
                self.maximum_binding_id.set(None);
                Some(entry.insert(ty))
            }
            Entry::Vacant(entry) => {
                if let Some(maximum) = self.maximum_binding_id.get() {
                    self.maximum_binding_id
                        .set(Some(maximum.max(binder).max(maximum_id(&ty))));
                }
                entry.insert(ty);
                None
            }
        }
    }

    fn leave_binding(&mut self, binder: u64, previous: PreviousBinding) {
        if let Some(ty) = previous.ty {
            self.types.insert(binder, ty);
        } else {
            self.types.remove(&binder);
        }
        self.judgment_scope = previous.judgment_scope;
        self.binder_parent = previous.binder_parent;
        self.maximum_binding_id.set(previous.maximum_binding_id);
    }

    #[cfg(test)]
    fn remove(&mut self, binder: &u64) -> Option<Expr> {
        self.judgment_scope = None;
        self.binder_parent = None;
        self.maximum_binding_id.set(None);
        self.types.remove(binder)
    }
}

/// Max of a constant, symbolic variables and unresolved imax terms with offsets.
/// Variables range over u64; overflow at instantiation is an error.
#[derive(Clone, Debug)]
pub(super) struct Level {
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

    #[expect(
        clippy::mutable_key_type,
        reason = "Level terms cache their structural hash without changing ordering"
    )]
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
struct LevelTransformCache {
    results: HashMap<(u64, *const LevelTerms), Level>,
    term_slots: usize,
}

impl Level {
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

    fn canonical(mut self) -> Self {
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

    pub(super) fn into_maximum(mut self, mut other: Self) -> Self {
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
    fn accumulate_maximum(&mut self, other: &Self) {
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

    pub(super) fn maximum_matches_bound(&self, bound: &Self) -> bool {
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
    pub(super) fn bounded_by(&self, bound: &Self) -> KResult<bool> {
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
    fn instantiate(&self, levels: &BTreeMap<String, Level>) -> KResult<Self> {
        self.instantiate_in(levels, &mut None)
    }

    fn instantiate_in(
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

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum Sort {
    Prop,
    Type(Level),
    // Lean counts Prop as sort zero and Type[0] as sort one.
    // Keep its universe hierarchy distinct from Felis's source sorts.
    Lean(Level),
}
impl Sort {
    fn is_prop(&self) -> bool {
        matches!(self, Self::Prop)
            || matches!(self, Self::Lean(level) if *level == Level::number(0))
    }
}
#[derive(Clone, Debug)]
pub(super) enum Expr {
    Product(Vec<Expr>),
    Tuple(Vec<Expr>),
    Project(Box<Expr>, usize),
    LeanProject(Box<Expr>, usize, Arc<Projection>),
    LeanNat(Arc<str>, Arc<NaturalNumbers>),
    LeanString(Arc<str>, Arc<Expr>),
    LeanNatOperation(Arc<NaturalOperation>),
    LeanUniverseInstance(Arc<UniverseInstance>),
    LeanQuotElim(QuotientElimination, Arc<str>, Vec<Level>, Arc<Expr>),
    LeanNestedRec(Arc<NestedRecursors>, usize, Level),
    Eliminate(Box<Elimination>),
    Fix(u64, Arc<Expr>, Arc<Expr>),
    Sort(Sort),
    Var(u64),
    Pi(u64, Arc<Expr>, Arc<Expr>),
    Lambda(u64, Arc<Expr>, Arc<Expr>),
    Apply(Arc<Expr>, Arc<Expr>),
    Let(u64, Box<Expr>, Box<Expr>, Box<Expr>),
    // Only the source adapter can construct checked global references.
    Global(String, Vec<Level>, Arc<Expr>, Option<Arc<Expr>>),
}
/// Checked constructor-driven equations for a nested data family and the
/// specialized container families it traverses.
#[derive(Debug)]
pub(super) struct NestedRecursors {
    pub motive_universe: String,
    // Motives and their branches precede the major premise in every member.
    pub prefix_arity: usize,
    pub members: Vec<NestedMember>,
}

#[derive(Debug)]
pub(super) struct NestedMember {
    pub ty: Arc<Expr>,
    pub constructors: Vec<NestedConstructor>,
}

#[derive(Debug)]
pub(super) struct NestedConstructor {
    pub name: String,
    pub parameters: usize,
    pub fields: usize,
    pub minor: usize,
    pub recursive_fields: Vec<(usize, usize)>,
}

/// The checked Lean Nat family and its two constructors.
#[derive(Debug)]
pub(super) struct NaturalNumbers {
    pub family: Expr,
    pub zero: Expr,
    pub successor: Expr,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum NaturalFunction {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    ReduceBody,
    Power,
    LessEqual,
    Equal,
}

/// A weak-head form of a checked arithmetic body with two open Nat operands.
#[derive(Clone)]
pub(super) struct ProjectedNaturalOperation {
    operation: Arc<NaturalOperation>,
    projection: Arc<Projection>,
    field: usize,
    receiver_prefix: Arc<Expr>,
    major_is_left: bool,
}

impl ProjectedNaturalOperation {
    fn from_checked_reduction(
        operation: Arc<NaturalOperation>,
        reduced: Expr,
        left: u64,
        right: u64,
    ) -> Option<Self> {
        let Expr::Apply(projected, outer) = reduced else {
            return None;
        };
        let Expr::LeanProject(receiver, field, projection) = projected.as_ref() else {
            return None;
        };
        let Expr::Apply(prefix, major) = receiver.as_ref() else {
            return None;
        };
        let (Expr::Var(outer), Expr::Var(major)) = (outer.as_ref(), major.as_ref()) else {
            return None;
        };
        if projection.proof_only
            || !matches!(application_head(prefix), Expr::Fix(..))
            || !((*outer == left && *major == right) || (*outer == right && *major == left))
        {
            return None;
        }
        // Substituting either operand leaves the entire receiver prefix
        // unchanged, so an exact match is an instance of this reduction.
        let variables = variable_candidates(prefix)?;
        if variables.contains(&left) || variables.contains(&right) {
            return None;
        }
        Some(Self {
            operation,
            projection: projection.clone(),
            field: *field,
            receiver_prefix: prefix.clone(),
            major_is_left: *major == left,
        })
    }

    fn matches(&self, prefix: &Arc<Expr>, projection: &Arc<Projection>, field: usize) -> bool {
        if self.field != field || !Arc::ptr_eq(&self.projection, projection) {
            return false;
        }
        if Arc::ptr_eq(&self.receiver_prefix, prefix) {
            return true;
        }
        let expected = application_head(&self.receiver_prefix);
        let actual = application_head(prefix);
        // Universe specialization may rebuild the Fix and its payloads.
        // Check the reducer and every fixed argument, including their metadata.
        matches!((expected, actual), (Expr::Fix(left, ..), Expr::Fix(right, ..)) if left == right)
            && SyntaxComparison::new(4096, Some(SyntaxMemo::default()))
                .equal_mode::<true>(&self.receiver_prefix, prefix)
    }
}

/// An elaborated numeral's type checked once for a symbolic Nat index.
#[derive(Clone)]
pub(super) struct LeanNumeralType {
    pub projection: Expr,
    pub carrier: Expr,
    pub instance: Expr,
    pub naturals: Arc<NaturalNumbers>,
}

fn same_lean_reference(left: &Expr, right: &Expr) -> bool {
    matches!(
        (left, right),
        (Expr::Global(a, a_levels, ..), Expr::Global(b, b_levels, ..))
            if a == b && a_levels == b_levels
    )
}

/// A checked definition whose equations authorize computation on numerals.
type ClosedNaturalArguments = (Arc<str>, Arc<str>);

#[derive(Debug, Default)]
pub(super) struct ClosedNaturalResults {
    values: HashMap<ClosedNaturalArguments, Arc<str>>,
    bytes: usize,
}

impl ClosedNaturalResults {
    const MAX_ENTRIES: usize = 4096;
    const MAX_BYTES: usize = 1_048_576;

    fn remember(&mut self, arguments: ClosedNaturalArguments, result: Arc<str>) {
        let bytes = arguments.0.len() + arguments.1.len() + result.len();
        if self.values.len() == Self::MAX_ENTRIES || self.bytes + bytes > Self::MAX_BYTES {
            return;
        }
        if let std::collections::hash_map::Entry::Vacant(entry) = self.values.entry(arguments) {
            entry.insert(result);
            self.bytes += bytes;
        }
    }
}

#[derive(Debug)]
pub(super) struct NaturalOperation {
    pub function: NaturalFunction,
    pub naturals: Arc<NaturalNumbers>,
    pub ty: Arc<Expr>,
    pub body: Arc<Expr>,
    pub(super) closed_results: OnceLock<Mutex<ClosedNaturalResults>>,
    pub booleans: Option<(Expr, Expr)>,
}

impl NaturalOperation {
    fn compute(&self, left: &str, right: &str) -> Option<Expr> {
        if let Some((no, yes)) = &self.booleans {
            let result = match self.function {
                NaturalFunction::LessEqual => (left.len(), left) <= (right.len(), right),
                NaturalFunction::Equal => left == right,
                _ => return None,
            };
            return Some(if result { yes.clone() } else { no.clone() });
        }
        let small = (|| {
            let lhs: u128 = left.parse().ok()?;
            let rhs: u128 = right.parse().ok()?;
            match self.function {
                NaturalFunction::Add => lhs.checked_add(rhs),
                NaturalFunction::Subtract => Some(lhs.saturating_sub(rhs)),
                NaturalFunction::Multiply => lhs.checked_mul(rhs),
                NaturalFunction::Divide => Some(lhs.checked_div(rhs).unwrap_or(0)),
                NaturalFunction::Remainder => Some(lhs.checked_rem(rhs).unwrap_or(lhs)),
                NaturalFunction::Power => lhs.checked_pow(u32::try_from(rhs).ok()?),
                _ => None,
            }
        })();
        let digits = small
            .map(|number| number.to_string())
            .or_else(|| large_naturals::compute(self.function, left, right))?;
        Some(Expr::LeanNat(digits.into(), self.naturals.clone()))
    }
}

fn decimal_offset(digits: &Arc<str>, mut offset: usize) -> Arc<str> {
    if offset == 0 {
        return digits.clone();
    }
    let mut output = digits.as_bytes().to_vec();
    for digit in output.iter_mut().rev() {
        let sum = (*digit - b'0') as usize + offset % 10;
        *digit = b'0' + (sum % 10) as u8;
        offset = offset / 10 + sum / 10;
        if offset == 0 {
            break;
        }
    }
    let suffix = std::str::from_utf8(&output).expect("decimal digits");
    if offset == 0 {
        suffix.into()
    } else {
        format!("{offset}{suffix}").into()
    }
}

fn natural_constructor(digits: &str, info: &Arc<NaturalNumbers>) -> Expr {
    if digits == "0" {
        return info.zero.clone();
    }
    let mut predecessor = digits.as_bytes().to_vec();
    for digit in predecessor.iter_mut().rev() {
        if *digit != b'0' {
            *digit -= 1;
            break;
        }
        *digit = b'9';
    }
    let predecessor = std::str::from_utf8(&predecessor).expect("decimal digits");
    let predecessor = predecessor.trim_start_matches('0');
    let predecessor = if predecessor.is_empty() {
        "0"
    } else {
        predecessor
    };
    apply(
        info.successor.clone(),
        Expr::LeanNat(predecessor.into(), info.clone()),
    )
}
/// Closed constructor telescope for a checked nonrecursive, unindexed family.
#[derive(Debug)]
pub(super) struct Projection {
    pub family: String,
    pub constructor: String,
    pub universes: Vec<String>,
    pub parameters: usize,
    pub fields: usize,
    // The projected field and all earlier fields must have proof types.
    pub proof_only: bool,
    pub constructor_type: Expr,
}

/// Recognize a checked fieldless family or a transparent alias applied to all its arguments.
pub(super) fn is_lean_fieldless_type(
    mut term: &Expr,
    type_heads: &BTreeMap<String, usize>,
) -> bool {
    let mut arguments = 0;
    while let Expr::Apply(function, _) = term {
        term = function;
        arguments += 1;
    }
    matches!(term, Expr::Global(name, ..) if type_heads.get(name) == Some(&arguments))
}

/// A finite, checked constructor telescope travels with each eliminator.
#[derive(Clone, Debug)]
pub(super) struct Elimination {
    pub family: Box<Expr>,
    pub parameters: usize,
    pub equality: bool,
    // Pairs of constructor result indices and major-premise indices.
    pub lean_k: Option<Vec<(Expr, Expr)>>,
    // Set by Lean replay after checking the inductive elimination bound.
    pub lean_large_elimination: bool,
    pub constructors: Vec<(String, Expr)>,
    pub motive: Box<Expr>,
    pub scrutinee: Box<Expr>,
    pub branches: Vec<Expr>,
}
impl Elimination {
    fn same_shape(&self, other: &Self) -> bool {
        self.parameters == other.parameters
            && self.equality == other.equality
            && self.lean_k.as_ref().map(Vec::len) == other.lean_k.as_ref().map(Vec::len)
            && self.lean_large_elimination == other.lean_large_elimination
            && self
                .constructors
                .iter()
                .map(|(name, _)| name)
                .eq(other.constructors.iter().map(|(name, _)| name))
            && self.branches.len() == other.branches.len()
    }
    fn map(&self, mut f: impl FnMut(&Expr) -> KResult<Expr>) -> KResult<Self> {
        Ok(Self {
            family: Box::new(f(&self.family)?),
            parameters: self.parameters,
            equality: self.equality,
            lean_large_elimination: self.lean_large_elimination,
            lean_k: self
                .lean_k
                .as_ref()
                .map(|pairs| {
                    pairs
                        .iter()
                        .map(|(left, right)| Ok((f(left)?, f(right)?)))
                        .collect::<KResult<_>>()
                })
                .transpose()?,
            constructors: self
                .constructors
                .iter()
                .map(|(n, t)| Ok((n.clone(), f(t)?)))
                .collect::<KResult<_>>()?,
            motive: Box::new(f(&self.motive)?),
            scrutinee: Box::new(f(&self.scrutinee)?),
            branches: self.branches.iter().map(&mut f).collect::<KResult<_>>()?,
        })
    }
    fn map_changed(&self, mut update: impl FnMut(&Expr) -> Option<Expr>) -> Option<Self> {
        // Match terms() traversal order, including the Lean K indices.
        let family = update(&self.family);
        let motive = update(&self.motive);
        let scrutinee = update(&self.scrutinee);
        let indices = self.lean_k.as_ref().and_then(|pairs| {
            changed_items(pairs, |(left, right)| {
                let left_update = update(left);
                let right_update = update(right);
                if left_update.is_none() && right_update.is_none() {
                    None
                } else {
                    Some((
                        left_update.unwrap_or_else(|| left.clone()),
                        right_update.unwrap_or_else(|| right.clone()),
                    ))
                }
            })
        });
        let constructors = changed_items(&self.constructors, |(name, ty)| {
            update(ty).map(|ty| (name.clone(), ty))
        });
        let branches = changed_items(&self.branches, update);
        if family.is_none()
            && motive.is_none()
            && scrutinee.is_none()
            && indices.is_none()
            && constructors.is_none()
            && branches.is_none()
        {
            return None;
        }
        Some(Self {
            family: family.map_or_else(|| self.family.clone(), Box::new),
            parameters: self.parameters,
            equality: self.equality,
            lean_k: indices.map_or_else(|| self.lean_k.clone(), Some),
            lean_large_elimination: self.lean_large_elimination,
            constructors: constructors.unwrap_or_else(|| self.constructors.clone()),
            motive: motive.map_or_else(|| self.motive.clone(), Box::new),
            scrutinee: scrutinee.map_or_else(|| self.scrutinee.clone(), Box::new),
            branches: branches.unwrap_or_else(|| self.branches.clone()),
        })
    }

    pub(super) fn terms(&self) -> Vec<&Expr> {
        let mut terms = vec![&*self.family, &*self.motive, &*self.scrutinee];
        if let Some(pairs) = &self.lean_k {
            for (left, right) in pairs {
                terms.extend([left, right]);
            }
        }
        terms.extend(self.constructors.iter().map(|(_, t)| t));
        terms.extend(self.branches.iter());
        terms
    }
}
// Delay allocating the result until the first modification, then copy only
// intervals that the traversal leaves unchanged.
fn changed_items<T: Clone>(items: &[T], mut update: impl FnMut(&T) -> Option<T>) -> Option<Vec<T>> {
    let mut changes = items
        .iter()
        .enumerate()
        .filter_map(|(index, item)| update(item).map(|updated| (index, updated)));
    let (first, replacement) = changes.next()?;
    let mut updated = Vec::with_capacity(items.len());
    updated.extend_from_slice(&items[..first]);
    updated.push(replacement);
    let mut next = first + 1;
    for (index, replacement) in changes {
        updated.extend_from_slice(&items[next..index]);
        updated.push(replacement);
        next = index + 1;
    }
    updated.extend_from_slice(&items[next..]);
    Some(updated)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) enum QuotientElimination {
    Lift,
    Induction,
}

pub(super) fn apply(f: Expr, a: Expr) -> Expr {
    Expr::Apply(Arc::new(f), Arc::new(a))
}

fn application_head(mut term: &Expr) -> &Expr {
    while let Expr::Apply(function, _) = term {
        term = function;
    }
    term
}

pub(super) fn spine(term: &Expr) -> (&Expr, Vec<&Expr>) {
    let mut head = term;
    let mut args = vec![];
    while let Expr::Apply(f, a) = head {
        args.push(&**a);
        head = f;
    }
    args.reverse();
    (head, args)
}
fn is_natural_constructor(term: &Expr, info: &NaturalNumbers) -> bool {
    let (head, fields) = spine(term);
    let Expr::Global(name, _, _, None) = head else {
        return false;
    };
    let constructor = match fields.len() {
        0 => &info.zero,
        1 => &info.successor,
        _ => return false,
    };
    matches!(constructor, Expr::Global(expected, _, _, None) if name == expected)
}

/// A closed checked type or definition with a delayed universe substitution.
#[derive(Debug)]
pub(super) struct UniverseInstance {
    pub template: Arc<Expr>,
    levels: Arc<BTreeMap<String, Level>>,
}

impl UniverseInstance {
    fn new(template: Arc<Expr>, levels: Arc<BTreeMap<String, Level>>) -> Self {
        Self { template, levels }
    }

    fn specialize(&self, levels: &BTreeMap<String, Level>) -> KResult<Option<Self>> {
        let mut memo = None;
        let mut replacements = Vec::new();
        for (index, (name, level)) in self.levels.iter().enumerate() {
            let specialized = level.instantiate_in(levels, &mut memo)?;
            if replacements.is_empty() {
                if specialized == *level {
                    continue;
                }
                // Keep the existing map when there is no change. Copy the
                // checked prefix only when the first replacement is needed.
                replacements.reserve_exact(self.levels.len());
                replacements.extend(
                    self.levels
                        .iter()
                        .take(index)
                        .map(|(name, level)| (name.clone(), level.clone())),
                );
            }
            replacements.push((name.clone(), specialized));
        }
        Ok((!replacements.is_empty()).then(|| {
            Self::new(
                self.template.clone(),
                Arc::new(replacements.into_iter().collect()),
            )
        }))
    }
}

impl Expr {
    fn has_scoped_children(&self) -> bool {
        matches!(
            self,
            Self::Product(..)
                | Self::Tuple(..)
                | Self::Project(..)
                | Self::LeanProject(..)
                | Self::Eliminate(..)
                | Self::Fix(..)
                | Self::Pi(..)
                | Self::Lambda(..)
                | Self::Apply(..)
                | Self::Let(..)
        )
    }

    pub fn instantiate(&self, levels: &BTreeMap<String, Level>) -> KResult<Self> {
        self.instantiate_with(levels, &mut |_| Ok(()))
    }

    fn instantiate_with(
        &self,
        levels: &BTreeMap<String, Level>,
        charge: &mut impl FnMut(usize) -> KResult<()>,
    ) -> KResult<Self> {
        UniverseInstantiation {
            levels,
            defer_payloads: None,
            charge,
            level_memo: None,
            payloads: AddressMap::default(),
            deferred_instances: AddressMap::default(),
        }
        .expression(self, 0)
    }

    /// Charge each visited expression. Nested checked global types and bodies
    /// remain delayed until the kernel actually needs them.
    fn instantiate_lean_with(
        &self,
        levels: &Arc<BTreeMap<String, Level>>,
        charge: &mut impl FnMut(usize) -> KResult<()>,
    ) -> KResult<Self> {
        UniverseInstantiation {
            levels,
            defer_payloads: Some(levels.clone()),
            charge,
            level_memo: None,
            payloads: AddressMap::default(),
            deferred_instances: AddressMap::default(),
        }
        .expression(self, 0)
    }

    pub(super) fn defer_lean_instance(
        body: &Arc<Expr>,
        levels: &Arc<BTreeMap<String, Level>>,
    ) -> KResult<Arc<Expr>> {
        if let Self::LeanUniverseInstance(deferred) = body.as_ref() {
            return Ok(match deferred.specialize(levels)? {
                Some(changed) => Arc::new(Self::LeanUniverseInstance(Arc::new(changed))),
                None => body.clone(),
            });
        }
        Ok(Arc::new(Self::LeanUniverseInstance(Arc::new(
            UniverseInstance::new(body.clone(), levels.clone()),
        ))))
    }
}

struct UniverseInstantiation<'a, F> {
    levels: &'a BTreeMap<String, Level>,
    defer_payloads: Option<Arc<BTreeMap<String, Level>>>,
    charge: &'a mut F,
    // All levels visited here come from the same immutable source expression
    // and use the same universe assignment.
    level_memo: Option<LevelTransformCache>,
    payloads: AddressMap<Arc<Expr>>,
    deferred_instances: AddressMap<Arc<Expr>>,
}

impl<F: FnMut(usize) -> KResult<()>> UniverseInstantiation<'_, F> {
    fn payload(&mut self, term: &Arc<Expr>, depth: usize) -> KResult<Arc<Expr>> {
        // The source graph stays alive for the duration of instantiation.
        let key = Arc::as_ptr(term);
        if let Some(shared) = self.payloads.get(&key) {
            return Ok(shared.clone());
        }
        let instantiated = match self.specialize_expression(term, depth)? {
            Some(changed) => Arc::new(changed),
            None => term.clone(),
        };
        self.payloads.insert(key, instantiated.clone());
        Ok(instantiated)
    }

    fn global_payload(&mut self, term: &Arc<Expr>, depth: usize) -> KResult<Arc<Expr>> {
        let Some(substitution) = &self.defer_payloads else {
            return self.payload(term, depth);
        };
        let key = Arc::as_ptr(term);
        if let Some(shared) = self.deferred_instances.get(&key) {
            return Ok(shared.clone());
        }
        let deferred = Expr::defer_lean_instance(term, substitution)?;
        self.deferred_instances.insert(key, deferred.clone());
        Ok(deferred)
    }

    fn expression(&mut self, term: &Expr, depth: usize) -> KResult<Expr> {
        Ok(self
            .specialize_expression(term, depth)?
            .unwrap_or_else(|| term.clone()))
    }

    // None preserves the original allocation when this node is shared.
    fn specialize_expression(&mut self, term: &Expr, depth: usize) -> KResult<Option<Expr>> {
        (self.charge)(depth)?;
        let levels = self.levels;
        let mut recurse = |t: &Expr| self.expression(t, depth + 1);
        let mut e = |t: &Expr| recurse(t).map(Box::new);
        Ok(Some(match term {
            Expr::Product(ts) => {
                Expr::Product(ts.iter().map(&mut recurse).collect::<KResult<_>>()?)
            }
            Expr::Tuple(ts) => Expr::Tuple(ts.iter().map(&mut recurse).collect::<KResult<_>>()?),
            Expr::Project(t, i) => Expr::Project(e(t)?, *i),
            Expr::LeanProject(t, i, info) => Expr::LeanProject(e(t)?, *i, info.clone()),
            Expr::Eliminate(e) => Expr::Eliminate(Box::new(e.map(&mut recurse)?)),
            Expr::Fix(v, t, b) => {
                Expr::Fix(*v, self.payload(t, depth + 1)?, self.payload(b, depth + 1)?)
            }
            Expr::Sort(Sort::Type(level)) => {
                let specialized = level.instantiate_in(levels, &mut self.level_memo)?;
                if specialized == *level {
                    return Ok(None);
                }
                Expr::Sort(Sort::Type(specialized))
            }
            Expr::Sort(Sort::Lean(level)) => {
                let specialized = level.instantiate_in(levels, &mut self.level_memo)?;
                if specialized == *level {
                    return Ok(None);
                }
                Expr::Sort(Sort::Lean(specialized))
            }
            Expr::Sort(Sort::Prop)
            | Expr::Var(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(_) => return Ok(None),
            Expr::LeanUniverseInstance(body) => match body.specialize(levels)? {
                Some(changed) => Expr::LeanUniverseInstance(Arc::new(changed)),
                None => return Ok(None),
            },
            Expr::LeanNestedRec(group, member, level) => Expr::LeanNestedRec(
                group.clone(),
                *member,
                level.instantiate_in(levels, &mut self.level_memo)?,
            ),
            Expr::LeanQuotElim(kind, constructor, args, ty) => {
                let arguments = args
                    .iter()
                    .map(|level| level.instantiate_in(levels, &mut self.level_memo))
                    .collect::<KResult<Vec<_>>>()?;
                if arguments == *args {
                    return Ok(None);
                }
                Expr::LeanQuotElim(
                    *kind,
                    constructor.clone(),
                    arguments,
                    self.payload(ty, depth + 1)?,
                )
            }
            Expr::Pi(v, a, b) | Expr::Lambda(v, a, b) => {
                let domain = self.payload(a, depth + 1)?;
                let body = self.payload(b, depth + 1)?;
                if Arc::ptr_eq(a, &domain) && Arc::ptr_eq(b, &body) {
                    return Ok(None);
                }
                match term {
                    Expr::Pi(..) => Expr::Pi(*v, domain, body),
                    _ => Expr::Lambda(*v, domain, body),
                }
            }
            Expr::Apply(a, b) => {
                let function = self.payload(a, depth + 1)?;
                let argument = self.payload(b, depth + 1)?;
                if Arc::ptr_eq(a, &function) && Arc::ptr_eq(b, &argument) {
                    return Ok(None);
                }
                Expr::Apply(function, argument)
            }
            Expr::Let(v, a, b, c) => Expr::Let(*v, e(a)?, e(b)?, e(c)?),
            Expr::Global(n, ls, t, b) => {
                let arguments = ls
                    .iter()
                    .map(|level| level.instantiate_in(levels, &mut self.level_memo))
                    .collect::<KResult<Vec<_>>>()?;
                // Checked global payloads are closed over their explicit
                // universe arguments. An unchanged instance shares its payload.
                if arguments == *ls {
                    return Ok(None);
                }
                Expr::Global(
                    n.clone(),
                    arguments,
                    self.global_payload(t, depth + 1)?,
                    b.as_ref()
                        .map(|body| self.global_payload(body, depth + 1))
                        .transpose()?,
                )
            }
        }))
    }
}
/// Source binders have distinct IDs. Reduction can instantiate the same checked
/// definition repeatedly, so substitution also alpha-renames a conflicting
/// binder rather than relying on source freshness after beta reduction.
pub(super) fn free(term: &Expr, variable: u64) -> bool {
    free_with_footprints(term, variable, None)
}

fn free_with_footprints(
    term: &Expr,
    variable: u64,
    footprints: Option<&CaptureFootprints>,
) -> bool {
    FreeVariable {
        variable,
        absent: AddressSet::default(),
        footprints,
    }
    .occurs(term)
}

// These tables compare pointers into a borrowed immutable graph. The
// allocator chooses the addresses; names and term values are never keys.
#[derive(Default)]
struct AddressHasher(u64);

impl Hasher for AddressHasher {
    fn finish(&self) -> u64 {
        self.0
    }

    fn write(&mut self, bytes: &[u8]) {
        for &byte in bytes {
            self.0 = (self.0 ^ u64::from(byte)).wrapping_mul(0x1000_0000_01b3);
        }
    }

    fn write_usize(&mut self, value: usize) {
        let value = value as u64;
        let mixed = (value ^ (value >> 23)).wrapping_mul(0x9e37_79b9_7f4a_7c15);
        self.0 = mixed ^ (mixed >> 32);
    }
}

type AddressSet = HashSet<*const Expr, BuildHasherDefault<AddressHasher>>;
type AddressMap<T> = HashMap<*const Expr, T, BuildHasherDefault<AddressHasher>>;

struct FreeVariable<'a> {
    variable: u64,
    absent: AddressSet,
    footprints: Option<&'a CaptureFootprints>,
}

impl FreeVariable<'_> {
    fn occurs_shared(&mut self, term: &Arc<Expr>) -> bool {
        if !term.has_scoped_children() || Arc::strong_count(term) == 1 {
            return self.occurs(term);
        }
        // The input graph owns these nodes for the entire search. A binder
        // for this variable stops the search before visiting its body.
        let key = Arc::as_ptr(term);
        if self.absent.contains(&key)
            || self
                .footprints
                .is_some_and(|cache| cache.known_absent(term, self.variable))
        {
            return false;
        }
        if self.occurs(term) {
            return true;
        }
        self.absent.insert(key);
        false
    }

    fn occurs(&mut self, term: &Expr) -> bool {
        match term {
            Expr::Product(ts) | Expr::Tuple(ts) => ts.iter().any(|t| self.occurs(t)),
            Expr::Project(t, _) | Expr::LeanProject(t, _, _) => self.occurs(t),
            Expr::Eliminate(e) => e.terms().iter().any(|t| self.occurs(t)),
            Expr::Fix(v, t, b) => {
                self.occurs_shared(t) || (*v != self.variable && self.occurs_shared(b))
            }
            Expr::Var(v) => *v == self.variable,
            Expr::Pi(v, a, b) | Expr::Lambda(v, a, b) => {
                self.occurs_shared(a) || (*v != self.variable && self.occurs_shared(b))
            }
            Expr::Apply(a, b) => self.occurs_shared(a) || self.occurs_shared(b),
            Expr::Let(v, a, b, c) => {
                self.occurs(a) || self.occurs(b) || (*v != self.variable && self.occurs(c))
            }
            _ => false,
        }
    }
}
// This set ignores binding structure. Its negative results can skip a
// free-variable check, while possible captures still use the scoped search.
fn variable_candidates<'a>(term: &'a Expr) -> Option<HashSet<u64>> {
    let mut remaining = 4096usize;
    let mut variables = HashSet::new();
    let mut shared = AddressSet::default();
    let mut pending = vec![term];
    while let Some(term) = pending.pop() {
        remaining = remaining.checked_sub(1)?;
        let mut push_shared = |child: &'a Arc<Expr>| {
            if Arc::strong_count(child) == 1 || shared.insert(Arc::as_ptr(child)) {
                pending.push(child.as_ref());
            }
        };
        match term {
            Expr::Var(id) => {
                variables.insert(*id);
            }
            Expr::Product(terms) | Expr::Tuple(terms) => pending.extend(terms),
            Expr::Project(child, _) | Expr::LeanProject(child, ..) => pending.push(child),
            Expr::Eliminate(elimination) => pending.extend(elimination.terms()),
            Expr::Apply(function, argument) | Expr::Fix(_, function, argument) => {
                push_shared(function);
                push_shared(argument);
            }
            Expr::Pi(_, domain, body) | Expr::Lambda(_, domain, body) => {
                push_shared(domain);
                push_shared(body);
            }
            Expr::Let(_, ty, value, body) => {
                pending.extend([ty.as_ref(), value.as_ref(), body.as_ref()]);
            }
            _ => {}
        }
    }
    Some(variables)
}

fn maximum_id(term: &Expr) -> u64 {
    MaximumId::default().expression(term)
}

#[derive(Default)]
struct MaximumId<'cache> {
    shared: AddressMap<u64>,
    footprints: Option<&'cache CaptureFootprints>,
}

impl MaximumId<'_> {
    fn shared(&mut self, term: &Arc<Expr>) -> u64 {
        if (self.footprints.is_some() && !term.has_scoped_children())
            || Arc::strong_count(term) == 1
        {
            return self.expression(term);
        }
        // This search borrows the original graph. The maximum is independent
        // of scope and the source allocation stays alive throughout the search.
        let key = Arc::as_ptr(term);
        if let Some(&maximum) = self.shared.get(&key) {
            return maximum;
        }
        if let Some(maximum) = self.footprints.and_then(|cache| cache.known_maximum(term)) {
            return maximum;
        }
        let maximum = self.expression(term);
        self.shared.insert(key, maximum);
        maximum
    }

    fn expression(&mut self, term: &Expr) -> u64 {
        match term {
            Expr::Product(ts) | Expr::Tuple(ts) => {
                ts.iter().map(|t| self.expression(t)).max().unwrap_or(0)
            }
            Expr::Project(t, _) | Expr::LeanProject(t, _, _) => self.expression(t),
            Expr::Eliminate(e) => e
                .terms()
                .iter()
                .map(|t| self.expression(t))
                .max()
                .unwrap_or(0),
            Expr::Fix(v, t, b) => (*v).max(self.shared(t)).max(self.shared(b)),
            Expr::Var(v) => *v,
            Expr::Pi(v, a, b) | Expr::Lambda(v, a, b) => {
                (*v).max(self.shared(a)).max(self.shared(b))
            }
            Expr::Apply(a, b) => self.shared(a).max(self.shared(b)),
            Expr::Let(v, a, b, c) => (*v)
                .max(self.expression(a))
                .max(self.expression(b))
                .max(self.expression(c)),
            _ => 0,
        }
    }
}

pub(super) fn fresh_for_comparison<'a>(
    terms: impl IntoIterator<Item = &'a Expr>,
    context: &'a KernelContext,
) -> KResult<u64> {
    fresh_with_footprints(terms, context, None)
}

fn fresh_with_footprints<'a>(
    terms: impl IntoIterator<Item = &'a Expr>,
    context: &'a KernelContext,
    footprints: Option<&CaptureFootprints>,
) -> KResult<u64> {
    // The local types and compared terms can share application nodes.
    let mut search = MaximumId {
        footprints,
        ..MaximumId::default()
    };
    let context_maximum = context.maximum_binding_id.get().unwrap_or_else(|| {
        let maximum = context.keys().next_back().copied().unwrap_or(0);
        let maximum = context
            .values()
            .fold(maximum, |maximum, ty| maximum.max(search.expression(ty)));
        context.maximum_binding_id.set(Some(maximum));
        maximum
    });
    terms
        .into_iter()
        .fold(context_maximum, |maximum, term| {
            maximum.max(search.expression(term))
        })
        .checked_add(1)
        .ok_or_else(|| "binder identity overflow".into())
}
fn avoid_shadowing_captured_names<'a>(
    binder: u64,
    domain: &Expr,
    body: &'a Expr,
    context: &KernelContext,
) -> KResult<(u64, Cow<'a, Expr>)> {
    if context.local_definitions.is_empty() || !context.contains_key(&binder) {
        return Ok((binder, Cow::Borrowed(body)));
    }
    // An earlier local definition can refer to the outer binding. Rename
    // the new binder before opening its body in the same context.
    let fresh = fresh_for_comparison([domain, body], context)?;
    Ok((
        fresh,
        Cow::Owned(substitute(body, binder, &Expr::Var(fresh))),
    ))
}

#[derive(Default)]
struct SharedSyntaxMemo {
    nodes: HashMap<(*const Expr, *const Expr), SharedSyntaxEntry>,
    activity: Option<LeanSharedSyntaxStats>,
    admissions_until_sweep: usize,
}

struct SharedSyntaxEntry {
    owners: [Weak<Expr>; 2],
    equal: bool,
}

impl SharedSyntaxMemo {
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
struct SyntaxMemo {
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
struct SyntaxComparison<'cache> {
    shared_memo: Option<&'cache mut SharedSyntaxMemo>,
    memo: Option<SyntaxMemo>,
    remaining: usize,
    binders: Vec<(u64, u64)>,
    binding_index: Option<Box<SyntaxBindingIndex>>,
    deep_variable_lookups: u8,
    renamed_binders: usize,
}
impl SyntaxComparison<'_> {
    fn new(remaining: usize, memo: Option<SyntaxMemo>) -> Self {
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

    fn equal(&mut self, left: &Expr, right: &Expr) -> bool {
        self.equal_mode::<false>(left, right)
    }

    fn equal_mode<const EXACT_PAYLOADS: bool>(&mut self, left: &Expr, right: &Expr) -> bool {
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

enum LocalNames<'a> {
    None,
    Exact(&'a mut BTreeSet<u64>),
    Renamed(&'a mut LocalRenaming),
}

impl LocalNames<'_> {
    fn reference(&mut self, id: u64) -> Option<u64> {
        match self {
            Self::None => None,
            Self::Exact(locals) => {
                locals.insert(id);
                Some(id)
            }
            Self::Renamed(locals) => Some(locals.reference(id)),
        }
    }

    fn has_scope(&self) -> bool {
        !matches!(self, Self::None)
    }
}

#[derive(Default)]
struct LocalRenaming {
    indices: BTreeMap<u64, u64>,
    original_ids: Vec<u64>,
}

impl LocalRenaming {
    fn reference(&mut self, id: u64) -> u64 {
        *self.indices.entry(id).or_insert_with(|| {
            let index = self.original_ids.len() as u64;
            self.original_ids.push(id);
            index
        })
    }
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum ConversionSymbol {
    Lean(u32),
    Other(String),
}

impl ConversionSymbol {
    fn matches(&self, name: &str) -> bool {
        match self {
            Self::Lean(id) => Self::lean_id(name) == Some(*id),
            Self::Other(expected) => expected == name,
        }
    }

    fn new(name: &str) -> Self {
        Self::lean_id(name).map_or_else(|| Self::Other(name.to_owned()), Self::Lean)
    }

    fn lean_id(name: &str) -> Option<u32> {
        // The replay adapter emits a canonical decimal ID for every Lean
        // global. Keep any other spelling distinct in the comparison key.
        if let Some(digits) = name.strip_prefix("lean:")
            && !digits.is_empty()
            && (digits == "0" || !digits.starts_with('0'))
            && digits.bytes().all(|digit| digit.is_ascii_digit())
            && let Ok(id) = digits.parse()
        {
            return Some(id);
        }
        None
    }
}

// Replay globals are closed and their names and universe arguments identify
// checked definitions. Record application nodes explicitly to preserve nesting.
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
enum CallNode {
    Reuse(usize),
    Apply,
    Global(ConversionSymbol, Vec<Level>),
    Local(u64),
    Bound(usize),
    Let,
    Projection(ConversionSymbol, usize),
    Natural(Arc<str>),
    Lambda,
    Pi,
    Sort(Level),
}

// Keep names, universe arguments and other payloads borrowed until the scan
// fits the visit limit. A failed scan only drops these small syntax records.
enum CallNodeView<'a> {
    Apply,
    Pi,
    Lambda,
    Let,
    Local(u64),
    Bound(usize),
    Reuse(usize),
    Payload(&'a Expr),
}

impl CallNodeView<'_> {
    fn into_owned(self) -> CallNode {
        match self {
            Self::Apply => CallNode::Apply,
            Self::Pi => CallNode::Pi,
            Self::Lambda => CallNode::Lambda,
            Self::Let => CallNode::Let,
            Self::Local(id) => CallNode::Local(id),
            Self::Bound(index) => CallNode::Bound(index),
            Self::Reuse(index) => CallNode::Reuse(index),
            Self::Payload(Expr::Global(name, levels, ..)) => {
                CallNode::Global(ConversionSymbol::new(name), levels.clone())
            }
            Self::Payload(Expr::LeanProject(_, field, info)) => {
                CallNode::Projection(ConversionSymbol::new(&info.family), *field)
            }
            Self::Payload(Expr::LeanNat(digits, _)) => CallNode::Natural(digits.clone()),
            Self::Payload(Expr::Sort(Sort::Lean(level))) => CallNode::Sort(level.clone()),
            Self::Payload(_) => unreachable!("only nodes with encoded payloads are borrowed"),
        }
    }
}

impl CallNode {
    fn encode(term: &Expr, remaining: &mut usize, locals: LocalNames<'_>) -> Option<Vec<Self>> {
        Some(
            Self::scan(term, remaining, locals)?
                .into_iter()
                .map(CallNodeView::into_owned)
                .collect(),
        )
    }

    fn scan<'a>(
        term: &'a Expr,
        remaining: &mut usize,
        locals: LocalNames<'_>,
    ) -> Option<Vec<CallNodeView<'a>>> {
        let mut nodes = Vec::new();
        Self::walk(term, remaining, locals, |node| {
            nodes.push(node);
            Some(())
        })?;
        Some(nodes)
    }

    fn walk<'a>(
        term: &'a Expr,
        remaining: &mut usize,
        mut locals: LocalNames<'_>,
        mut emit: impl FnMut(CallNodeView<'a>) -> Option<()>,
    ) -> Option<()> {
        enum Visit<'a> {
            Term(&'a Expr),
            Body(u64, &'a Expr),
            Leave(usize),
        }

        let share = matches!(locals, LocalNames::Renamed(_));
        let mut applications = HashMap::new();
        let mut scope = 0usize;
        let mut scopes = 0usize;
        let mut next_index = 0;
        const BINDER_INDEX_THRESHOLD: usize = 16;
        let mut binders = Vec::new();
        let mut binder_positions = None;
        let mut pending = vec![Visit::Term(term)];
        while let Some(visit) = pending.pop() {
            let term = match visit {
                Visit::Term(term) => term,
                Visit::Body(binder, body) => {
                    if binders.len() == BINDER_INDEX_THRESHOLD && binder_positions.is_none() {
                        let mut positions = HashMap::new();
                        for (depth, (binder, shadowed)) in binders.iter_mut().enumerate() {
                            *shadowed = positions.insert(*binder, depth);
                        }
                        binder_positions = Some(positions);
                    }
                    let shadowed = binder_positions
                        .as_mut()
                        .and_then(|positions| positions.insert(binder, binders.len()));
                    binders.push((binder, shadowed));
                    pending.push(Visit::Leave(scope));
                    scopes += 1;
                    scope = scopes;
                    body
                }
                Visit::Leave(parent) => {
                    scope = parent;
                    let (binder, shadowed) = binders.pop().expect("leaving an open binder");
                    if let Some(positions) = &mut binder_positions {
                        if let Some(depth) = shadowed {
                            positions.insert(binder, depth);
                        } else {
                            positions.remove(&binder);
                        }
                    }
                    continue;
                }
            };
            *remaining = remaining.checked_sub(1)?;
            let index = next_index;
            next_index += 1;
            if share && matches!(term, Expr::Apply(..)) {
                // The input owns these allocations throughout encoding.
                // Reuse only within the same lexical scope, where binder
                // indices have the same meaning.
                let first = *applications
                    .entry((std::ptr::from_ref(term), scope))
                    .or_insert(index);
                if first != index {
                    emit(CallNodeView::Reuse(first))?;
                    continue;
                }
            }
            let node = match term {
                Expr::Apply(function, argument) => {
                    pending.extend([Visit::Term(argument), Visit::Term(function)]);
                    CallNodeView::Apply
                }
                Expr::Global(..) => CallNodeView::Payload(term),
                Expr::Var(id) => {
                    let index = if let Some(positions) = &binder_positions {
                        positions.get(id).map(|&depth| binders.len() - 1 - depth)
                    } else {
                        binders.iter().rev().position(|(binder, _)| binder == id)
                    };
                    if let Some(index) = index {
                        CallNodeView::Bound(index)
                    } else {
                        CallNodeView::Local(locals.reference(*id)?)
                    }
                }
                Expr::Lambda(id, ty, body) | Expr::Pi(id, ty, body) if locals.has_scope() => {
                    pending.extend([Visit::Body(*id, body), Visit::Term(ty)]);
                    if matches!(term, Expr::Lambda(..)) {
                        CallNodeView::Lambda
                    } else {
                        CallNodeView::Pi
                    }
                }
                Expr::Let(id, ty, value, body) if matches!(locals, LocalNames::Renamed(_)) => {
                    pending.extend([Visit::Body(*id, body), Visit::Term(value), Visit::Term(ty)]);
                    CallNodeView::Let
                }
                Expr::LeanProject(receiver, ..) if matches!(locals, LocalNames::Renamed(_)) => {
                    pending.push(Visit::Term(receiver));
                    CallNodeView::Payload(term)
                }
                Expr::LeanNat(..) if matches!(locals, LocalNames::Renamed(_)) => {
                    CallNodeView::Payload(term)
                }
                Expr::Sort(Sort::Lean(_)) if locals.has_scope() => CallNodeView::Payload(term),
                _ => return None,
            };
            emit(node)?;
        }
        Some(())
    }
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct ClosedConversion {
    constant: (String, Vec<Level>),
    application: Vec<CallNode>,
}

impl ClosedConversion {
    fn new(left: &Expr, right: &Expr) -> Option<Self> {
        let (name, levels, application) = match (left, right) {
            (Expr::Global(name, levels, _, Some(_)), application @ Expr::Apply(..))
            | (application @ Expr::Apply(..), Expr::Global(name, levels, _, Some(_))) => {
                (name, levels, application)
            }
            _ => return None,
        };
        Some(Self {
            constant: (name.clone(), levels.clone()),
            application: CallNode::encode(application, &mut 64, LocalNames::None)?,
        })
    }
}

// A checked Lean global has no local dependencies. For a small open
// term, include the transitive local types of all referenced variables
// in its key. Encode internal binders by their indices relative to the node.
#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
struct LocalDependency<T> {
    ty: T,
    value: Option<T>,
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct ScopedConversion {
    let_scope: u64,
    terms: [Vec<CallNode>; 2],
    dependencies: BTreeMap<u64, LocalDependency<Vec<CallNode>>>,
}

impl ScopedConversion {
    fn supported_roots(left: &Expr, right: &Expr) -> bool {
        matches!(
            (left, right),
            (Expr::Apply(..), Expr::Apply(..))
                | (Expr::Lambda(..), Expr::Lambda(..))
                | (Expr::Pi(..), Expr::Pi(..))
        )
    }

    fn new(left: &Expr, right: &Expr, context: &KernelContext) -> Option<Self> {
        if !Self::supported_roots(left, right) {
            return None;
        }
        let mut remaining = 512usize;
        let mut locals = BTreeSet::new();
        let mut left = CallNode::encode(left, &mut remaining, LocalNames::Exact(&mut locals))?;
        let mut right = CallNode::encode(right, &mut remaining, LocalNames::Exact(&mut locals))?;
        if locals.is_empty() {
            return None;
        }
        if left > right {
            std::mem::swap(&mut left, &mut right);
        }
        let mut dependencies = BTreeMap::new();
        while let Some(id) = locals.pop_first() {
            if let std::collections::btree_map::Entry::Vacant(entry) = dependencies.entry(id) {
                let ty = CallNode::encode(
                    context.get(&id)?,
                    &mut remaining,
                    LocalNames::Exact(&mut locals),
                )?;
                let value = match context.local_definitions.get(&id) {
                    Some(value) => Some(CallNode::encode(
                        value,
                        &mut remaining,
                        LocalNames::Exact(&mut locals),
                    )?),
                    None => None,
                };
                entry.insert(LocalDependency { ty, value });
            }
        }
        Some(Self {
            let_scope: context.let_scope,
            terms: [left, right],
            dependencies,
        })
    }
}

#[derive(PartialEq, Eq, PartialOrd, Ord, Hash)]
struct JudgmentNode {
    kind: CallNode,
    children: [usize; 3],
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct JudgmentGraph {
    nodes: Vec<JudgmentNode>,
    root: usize,
}

impl JudgmentGraph {
    // Compare in prefix order to stop at the first differing branch. Earlier
    // occurrences of a shared application have already checked its syntax.
    fn matches(
        &self,
        term: &Expr,
        remaining: &mut usize,
        locals: &mut LocalRenaming,
    ) -> Option<()> {
        let mut pending = vec![self.root];
        let mut visited = Vec::new();
        CallNode::walk(term, remaining, LocalNames::Renamed(locals), |node| {
            let id = pending.pop()?;
            let expected = &self.nodes[id];
            let children = match (node, &expected.kind) {
                (CallNodeView::Reuse(index), _) => {
                    if visited.get(index) != Some(&id) {
                        return None;
                    }
                    0
                }
                (CallNodeView::Apply, CallNode::Apply)
                | (CallNodeView::Pi, CallNode::Pi)
                | (CallNodeView::Lambda, CallNode::Lambda) => 2,
                (CallNodeView::Let, CallNode::Let) => 3,
                (CallNodeView::Local(a), CallNode::Local(b)) if a == *b => 0,
                (CallNodeView::Bound(a), CallNode::Bound(b)) if a == *b => 0,
                (
                    CallNodeView::Payload(Expr::Global(name, levels, ..)),
                    CallNode::Global(symbol, expected_levels),
                ) if levels == expected_levels && symbol.matches(name) => 0,
                (
                    CallNodeView::Payload(Expr::LeanProject(_, field, info)),
                    CallNode::Projection(family, expected_field),
                ) if field == expected_field && family.matches(&info.family) => 1,
                (CallNodeView::Payload(Expr::LeanNat(a, _)), CallNode::Natural(b)) if a == b => 0,
                (CallNodeView::Payload(Expr::Sort(Sort::Lean(a))), CallNode::Sort(b)) if a == b => {
                    0
                }
                _ => return None,
            };
            visited.push(id);
            pending.extend(expected.children[..children].iter().rev().copied());
            Some(())
        })?;
        pending.is_empty().then_some(())
    }

    // Assign indices in postorder by exact syntax. A prefix back-reference
    // only skips nodes already visited in the same lexical scope, so it
    // cannot change the order of first occurrences in the graph.
    #[expect(
        clippy::mutable_key_type,
        reason = "Judgment nodes contain levels whose memoized hashes do not affect key identity"
    )]
    fn from_prefix(prefix: Vec<CallNodeView<'_>>) -> Self {
        struct Frame {
            node: JudgmentNode,
            prefix_index: usize,
            needed: usize,
            filled: usize,
        }
        // The first postorder occurrence assigns the ID. Lookup order does
        // not affect the graph, and exact node equality resolves collisions.
        let mut interned = HashMap::<JudgmentNode, usize>::new();
        let mut ids = vec![0; prefix.len()];
        let mut root = 0;
        let mut frames = Vec::<Frame>::new();
        let mut intern = |node| {
            let index = interned.len();
            *interned.entry(node).or_insert(index)
        };
        for (prefix_index, node) in prefix.into_iter().enumerate() {
            let kind = node.into_owned();
            let needed = match kind {
                CallNode::Apply | CallNode::Pi | CallNode::Lambda => 2,
                CallNode::Let => 3,
                CallNode::Projection(..) => 1,
                CallNode::Reuse(_)
                | CallNode::Global(..)
                | CallNode::Local(_)
                | CallNode::Bound(_)
                | CallNode::Natural(_)
                | CallNode::Sort(_) => 0,
            };
            if needed != 0 {
                frames.push(Frame {
                    node: JudgmentNode {
                        kind,
                        children: [0; 3],
                    },
                    prefix_index,
                    needed,
                    filled: 0,
                });
                continue;
            }
            let mut id = match kind {
                CallNode::Reuse(index) => ids[index],
                kind => intern(JudgmentNode {
                    kind,
                    children: [0; 3],
                }),
            };
            ids[prefix_index] = id;
            loop {
                let Some(frame) = frames.last_mut() else {
                    root = id;
                    break;
                };
                frame.node.children[frame.filled] = id;
                frame.filled += 1;
                if frame.filled != frame.needed {
                    break;
                }
                let frame = frames.pop().expect("just completed");
                id = intern(frame.node);
                ids[frame.prefix_index] = id;
            }
        }
        let mut nodes = Vec::new();
        nodes.resize_with(interned.len(), || None);
        for (node, id) in interned {
            nodes[id] = Some(node);
        }
        Self {
            nodes: nodes.into_iter().map(Option::unwrap).collect(),
            root,
        }
    }
}

/// A directed term/type or conversion pair. Canonical local indices are
/// assigned in occurrence order across both terms and the transitive closure
/// of their referenced local types and local definitions. The graph records
/// syntax independently of which allocations happened to be shared.
#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct ScopedJudgment {
    let_scope: u64,
    terms: [JudgmentGraph; 2],
    dependencies: Vec<LocalDependency<JudgmentGraph>>,
}

impl ScopedJudgment {
    fn matches(
        &self,
        term: &Expr,
        expected: &Expr,
        context: &KernelContext,
        remaining: &mut usize,
    ) -> bool {
        if self.let_scope != context.let_scope {
            return false;
        }
        let mut locals = LocalRenaming::default();
        let matched = (|| {
            self.terms[0].matches(term, remaining, &mut locals)?;
            self.terms[1].matches(expected, remaining, &mut locals)?;
            for (index, dependency) in self.dependencies.iter().enumerate() {
                let id = *locals.original_ids.get(index)?;
                dependency
                    .ty
                    .matches(context.get(&id)?, remaining, &mut locals)?;
                match (&dependency.value, context.local_definitions.get(&id)) {
                    (Some(graph), Some(value)) => graph.matches(value, remaining, &mut locals)?,
                    (None, None) => {}
                    _ => return None,
                }
            }
            Some(())
        })();
        matched.is_some() && locals.original_ids.len() == self.dependencies.len()
    }

    #[cfg(test)]
    fn new(
        term: &Expr,
        expected: &Expr,
        context: &KernelContext,
        max_visits: usize,
    ) -> Option<(Self, usize)> {
        Self::encode(
            term,
            expected,
            context,
            &mut JudgmentScan::new(max_visits),
            &mut ExhaustedScans::default(),
        )
    }

    fn encode(
        term: &Expr,
        expected: &Expr,
        context: &KernelContext,
        scan: &mut JudgmentScan,
        exhausted: &mut ExhaustedScans,
    ) -> Option<(Self, usize)> {
        let mut locals = LocalRenaming::default();
        let initial = scan.remaining;
        let operands = (|| {
            let term = exhausted.scan(term, &mut locals, scan)?;
            let expected = exhausted.scan(expected, &mut locals, scan)?;
            Some((term, expected))
        })();
        scan.operand_visits = initial - scan.remaining - scan.skipped_visits;
        let (term, expected) = operands?;
        scan.reached_local_types = true;
        let mut local_prefixes = Vec::new();
        while let Some(&id) = locals.original_ids.get(local_prefixes.len()) {
            let ty = exhausted.scan(context.get(&id)?, &mut locals, scan)?;
            // A value can refer to other locals beyond those occurring in its
            // type. Include those dependencies in the same renaming.
            let value = match context.local_definitions.get(&id) {
                Some(value) => Some(exhausted.scan(value, &mut locals, scan)?),
                None => None,
            };
            local_prefixes.push((ty, value));
        }
        let dependencies: Vec<_> = local_prefixes
            .into_iter()
            .map(|(ty, value)| LocalDependency {
                ty: JudgmentGraph::from_prefix(ty),
                value: value.map(JudgmentGraph::from_prefix),
            })
            .collect();
        let terms = [
            JudgmentGraph::from_prefix(term),
            JudgmentGraph::from_prefix(expected),
        ];
        // The search limit charges every prefix visit. The memo retains only
        // the nodes in the canonical graphs, including local dependencies.
        let nodes = terms.iter().map(|graph| graph.nodes.len()).sum::<usize>()
            + dependencies
                .iter()
                .map(|entry| {
                    entry.ty.nodes.len() + entry.value.as_ref().map_or(0, |v| v.nodes.len())
                })
                .sum::<usize>();
        Some((
            Self {
                terms,
                dependencies,
                let_scope: context.let_scope,
            },
            nodes,
        ))
    }
}

#[derive(Clone, Copy)]
enum JudgmentKind {
    Conversion,
    Checking,
}

struct JudgmentScan {
    remaining: usize,
    operand_visits: usize,
    reached_local_types: bool,
    reused_exhaustions: usize,
    skipped_visits: usize,
}

impl JudgmentScan {
    fn new(remaining: usize) -> Self {
        Self {
            remaining,
            operand_visits: 0,
            reached_local_types: false,
            reused_exhaustions: 0,
            skipped_visits: 0,
        }
    }
}

type ApplicationIdentity = [*const Expr; 2];

struct ExhaustedApplication {
    _children: [Weak<Expr>; 2],
    allowance: usize,
}

#[derive(Default)]
struct ExhaustedScans {
    applications: HashMap<ApplicationIdentity, ExhaustedApplication>,
    order: VecDeque<ApplicationIdentity>,
}

impl ExhaustedScans {
    fn scan<'a>(
        &mut self,
        term: &'a Expr,
        locals: &mut LocalRenaming,
        scan: &mut JudgmentScan,
    ) -> Option<Vec<CallNodeView<'a>>> {
        const MIN_SAVED_VISITS: usize = 256;
        const CAPACITY: usize = 65_536;
        let allowance = scan.remaining;
        let Expr::Apply(function, argument) = term else {
            return CallNode::scan(term, &mut scan.remaining, LocalNames::Renamed(locals));
        };
        if allowance < MIN_SAVED_VISITS {
            return CallNode::scan(term, &mut scan.remaining, LocalNames::Renamed(locals));
        }
        let children = [function, argument];
        let key = children.map(Arc::as_ptr);
        // The renaming changes labels but not the visits within this root.
        // The root gets a fresh sharing table for every scan.
        if self
            .applications
            .get(&key)
            .is_some_and(|prior| allowance <= prior.allowance)
        {
            scan.reused_exhaustions += 1;
            scan.skipped_visits += allowance;
            scan.remaining = 0;
            return None;
        }
        let result = CallNode::scan(term, &mut scan.remaining, LocalNames::Renamed(locals));
        if result.is_none() && scan.remaining == 0 {
            if let Some(prior) = self.applications.get_mut(&key) {
                prior.allowance = allowance;
            } else {
                if self.applications.len() == CAPACITY {
                    let oldest = self.order.pop_front().expect("full scan memo");
                    self.applications.remove(&oldest);
                }
                self.order.push_back(key);
                self.applications.insert(
                    key,
                    ExhaustedApplication {
                        _children: children.map(Arc::downgrade),
                        allowance,
                    },
                );
            }
        }
        result
    }
}

struct JudgmentKeySearch {
    visit_limit: usize,
    failed_at_limit: Option<usize>,
    activity: Option<Box<[LeanJudgmentKeyStats; 2]>>,
    exhausted: ExhaustedScans,
}

impl JudgmentKeySearch {
    fn find(
        &mut self,
        kind: JudgmentKind,
        term: &Expr,
        expected: &Expr,
        context: &KernelContext,
    ) -> Option<(ScopedJudgment, usize)> {
        const WIDEN_AFTER_FAILURES: usize = 16;
        let visit_limit = self.visit_limit;
        let mut scan = JudgmentScan::new(visit_limit);
        let key = ScopedJudgment::encode(term, expected, context, &mut scan, &mut self.exhausted);
        let exhausted = key.is_none() && scan.remaining == 0;
        if let Some(activity) = self.activity_mut(kind) {
            activity.attempts += 1;
            activity.encoded += usize::from(key.is_some());
            activity.exhausted += usize::from(exhausted);
            activity.local_type_exhaustions += usize::from(exhausted && scan.reached_local_types);
            let visits = visit_limit - scan.remaining - scan.skipped_visits;
            activity.visits = activity.visits.saturating_add(visits);
            activity.operand_visits = activity.operand_visits.saturating_add(scan.operand_visits);
            activity.reused_exhaustions = activity
                .reused_exhaustions
                .saturating_add(scan.reused_exhaustions);
            activity.skipped_visits = activity.skipped_visits.saturating_add(scan.skipped_visits);
        }
        // A wide search is useful when the visit limit repeatedly prevents
        // complete keys. Unsupported syntax alone does not justify it.
        if exhausted && let Some(failures) = &mut self.failed_at_limit {
            *failures += 1;
            if *failures == WIDEN_AFTER_FAILURES {
                self.visit_limit = LARGE_JUDGMENT_KEY_VISITS;
                self.failed_at_limit = None;
            }
        }
        key
    }
    #[expect(
        clippy::mutable_key_type,
        reason = "Judgment ordering uses structural level data, independent of memoized hashes"
    )]
    fn matches_conversion(
        &mut self,
        candidates: &BTreeSet<ScopedJudgment>,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
    ) -> bool {
        let limit = self.visit_limit;
        candidates.iter().any(|candidate| {
            let mut remaining = limit;
            let hit = candidate.matches(left, right, context, &mut remaining);
            if let Some(stats) = self.activity_mut(JudgmentKind::Conversion) {
                stats.candidate_checks += 1;
                stats.candidate_visits = stats.candidate_visits.saturating_add(limit - remaining);
            }
            hit
        })
    }

    fn activity_mut(&mut self, kind: JudgmentKind) -> Option<&mut LeanJudgmentKeyStats> {
        self.activity
            .as_mut()
            .map(|stats| &mut stats[kind as usize])
    }

    fn record_hit(&mut self, kind: JudgmentKind) {
        if let Some(activity) = self.activity_mut(kind) {
            activity.hits += 1;
        }
    }
}

// Equal scoped keys have the same operand syntax after erasing binder IDs
// and expanding shared nodes. This bounded sample ignores both properties.
// A matching signature still requires the full scoped key to match.
fn judgment_signature(left: &Expr, right: &Expr) -> u64 {
    use std::hash::{DefaultHasher, Hash, Hasher};

    fn sample(term: &Expr, remaining: &mut usize, hash: &mut DefaultHasher) {
        let Some(next) = remaining.checked_sub(1) else {
            return;
        };
        *remaining = next;
        std::mem::discriminant(term).hash(hash);
        match term {
            // Sample arguments first to cover leaves of large applicative terms.
            Expr::Apply(f, a) => {
                sample(a, remaining, hash);
                sample(f, remaining, hash);
            }
            Expr::Lambda(_, domain, body) | Expr::Pi(_, domain, body) => {
                sample(domain, remaining, hash);
                sample(body, remaining, hash);
            }
            Expr::Let(_, domain, value, body) => {
                sample(domain, remaining, hash);
                sample(value, remaining, hash);
                sample(body, remaining, hash);
            }
            Expr::Global(name, ..) => name.hash(hash),
            Expr::LeanProject(receiver, field, info) => {
                field.hash(hash);
                info.family.hash(hash);
                sample(receiver, remaining, hash);
            }
            Expr::LeanNat(digits, ..) => digits.hash(hash),
            _ => {}
        }
    }

    fn sample_head(mut term: &Expr, hash: &mut DefaultHasher) {
        // Large arguments can consume the entire syntax sample before the
        // head is reached. Include a bounded walk down the application spine.
        for _ in 0..32 {
            let Expr::Apply(function, _) = term else {
                break;
            };
            term = function;
        }
        sample(term, &mut 1, hash);
    }

    let mut hash = DefaultHasher::new();
    sample_head(left, &mut hash);
    sample_head(right, &mut hash);
    sample(left, &mut 48, &mut hash);
    sample(right, &mut 48, &mut hash);
    hash.finish()
}

enum CanonicalLookup {
    Hit,
    Unobserved(u64),
    Miss {
        signature: u64,
        key: Option<canonical_shape::Judgment>,
    },
}

struct CheckedTerms {
    entries: BTreeSet<ScopedJudgment>,
    remaining_nodes: usize,
    conversions: HashMap<u64, BTreeSet<ScopedJudgment>>,
    conversion_count: usize,
    remaining_conversion_nodes: usize,
    entry_signatures: HashSet<u64>,
}

#[derive(Hash, PartialEq, Eq)]
enum ReductionComparisonHead {
    Global(ConversionSymbol),
    Local(u64),
    Field(ConversionSymbol, usize),
    Other(std::mem::Discriminant<Expr>),
}

#[derive(Hash, PartialEq, Eq)]
struct ReductionCandidateKey(usize, ReductionComparisonHead);

impl ReductionCandidateKey {
    fn new(mut term: &Expr) -> Self {
        let mut arguments = 0;
        while let Expr::Apply(function, _) = term {
            term = function;
            arguments += 1;
        }
        let head = match term {
            Expr::Global(name, ..) => ReductionComparisonHead::Global(ConversionSymbol::new(name)),
            Expr::Var(id) => ReductionComparisonHead::Local(*id),
            Expr::LeanProject(_, field, info) => {
                ReductionComparisonHead::Field(ConversionSymbol::new(&info.family), *field)
            }
            _ => ReductionComparisonHead::Other(std::mem::discriminant(term)),
        };
        Self(arguments, head)
    }
}

#[derive(Default)]
struct ReductionCandidates {
    terms: Vec<Expr>,
    by_head: Option<HashMap<ReductionCandidateKey, Vec<usize>>>,
}

impl ReductionCandidates {
    const DIRECT_CANDIDATES: usize = 8;

    fn new(term: &Expr) -> Self {
        let mut result = Self::default();
        result.push(term.clone());
        result
    }

    fn push(&mut self, term: Expr) {
        let position = self.terms.len();
        if let Some(by_head) = &mut self.by_head {
            by_head
                .entry(ReductionCandidateKey::new(&term))
                .or_default()
                .push(position);
        }
        self.terms.push(term);
        if position == Self::DIRECT_CANDIDATES {
            let mut by_head = HashMap::<_, Vec<usize>>::new();
            for (position, term) in self.terms.iter().enumerate() {
                by_head
                    .entry(ReductionCandidateKey::new(term))
                    .or_default()
                    .push(position);
            }
            self.by_head = Some(by_head);
        }
    }

    fn last(&self) -> &Expr {
        self.terms.last().expect("starts with the input")
    }

    fn matching(&self, term: &Expr) -> Option<&[usize]> {
        Some(
            self.by_head
                .as_ref()?
                .get(&ReductionCandidateKey::new(term))
                .map_or(&[], Vec::as_slice),
        )
    }
}

struct ConversionApplications<'a>([&'a Arc<Expr>; 4]);

impl<'a> ConversionApplications<'a> {
    fn new(left: &'a Expr, right: &'a Expr) -> Option<Self> {
        let (Expr::Apply(lf, la), Expr::Apply(rf, ra)) = (left, right) else {
            return None;
        };
        // Definitional equality is symmetric.
        let operands = if [Arc::as_ptr(lf), Arc::as_ptr(la)] <= [Arc::as_ptr(rf), Arc::as_ptr(ra)] {
            [lf, la, rf, ra]
        } else {
            [rf, ra, lf, la]
        };
        Some(Self(operands))
    }

    fn key(&self, context: &Arc<u8>) -> ExactConversionKey {
        (Arc::as_ptr(context), self.0.map(Arc::as_ptr))
    }
}

type ExactConversionKey = (*const u8, [*const Expr; 4]);

struct ExactConversion {
    // Keep the allocations for the key alive without retaining the
    // expression graphs when their last owners are dropped.
    _context: Arc<u8>,
    _operands: [Weak<Expr>; 4],
}

struct CheckedArgumentPrefix {
    _identity: ExactConversion,
    arguments: usize,
}

type ExactInferenceKey = (*const u8, [*const Expr; 2]);

struct ExactInference {
    _context: Arc<u8>,
    _operands: [Weak<Expr>; 2],
    ty: Expr,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum BindingAnnotation {
    Application([*const Expr; 2]),
    Variable(u64),
}

type BindingScopeKey = (*const u8, u64, BindingAnnotation);
type BinderOccurrenceKey = (*const u8, u64, u64);

struct BindingScope {
    _parent: Arc<u8>,
    _annotation: Option<[Weak<Expr>; 2]>,
    child: Arc<u8>,
}

struct CachedApplication {
    // Keep the allocations alive as long as their addresses are keys.
    _children: [Arc<Expr>; 2],
    whnf: Expr,
    // The map key already includes the local-definition scope. Keep a
    // judgment identity as well when reuse may depend on local types.
    judgment_scope: Option<Arc<u8>>,
    used_conversion: bool,
}

// A reduction that inspected local types is reusable only for closed terms.
// Limit the work of checking closure independently of the kernel budget.
fn is_small_closed_term(term: &Expr) -> bool {
    fn closed(term: &Expr, bound: &mut Vec<u64>, remaining: &mut usize) -> bool {
        let Some(next) = remaining.checked_sub(1) else {
            return false;
        };
        *remaining = next;
        let mut binder = |id, t: &Expr, b: &Expr| {
            if !closed(t, bound, remaining) {
                return false;
            }
            bound.push(id);
            let result = closed(b, bound, remaining);
            bound.pop();
            result
        };
        match term {
            Expr::Apply(a, b) => closed(a, bound, remaining) && closed(b, bound, remaining),
            Expr::LeanProject(t, ..) | Expr::Project(t, ..) => closed(t, bound, remaining),
            Expr::Var(id) => bound.contains(id),
            Expr::Lambda(id, t, b) | Expr::Pi(id, t, b) => binder(*id, t, b),
            Expr::Fix(id, t, b) => binder(*id, t, b),
            Expr::Eliminate(e) => e.terms().iter().all(|t| closed(t, bound, remaining)),
            Expr::Global(..)
            | Expr::Sort(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(..) => true,
            _ => false,
        }
    }
    closed(term, &mut Vec::new(), &mut 512)
}

pub(super) struct ClosedBooleanProgram {
    decision: String,
    constructors: Arc<[String; 2]>,
}

impl ClosedBooleanProgram {
    pub(super) fn new(decision: String, constructors: [String; 2]) -> Self {
        Self {
            decision,
            constructors: Arc::new(constructors),
        }
    }

    pub(super) fn mentions_decision(term: &Expr, decision: &str) -> bool {
        let mut pending = vec![term];
        for _ in 0..SMALL_LEAN_THEOREM_OCCURRENCES {
            let Some(term) = pending.pop() else {
                break;
            };
            if Self::is_decision_application(term, decision) {
                return true;
            }
            match term {
                Expr::Apply(function, argument)
                | Expr::Lambda(_, function, argument)
                | Expr::Pi(_, function, argument)
                | Expr::Fix(_, function, argument) => {
                    pending.extend([function.as_ref(), argument.as_ref()]);
                }
                Expr::Let(_, ty, value, body) => {
                    pending.extend([ty.as_ref(), value.as_ref(), body.as_ref()]);
                }
                Expr::Product(terms) | Expr::Tuple(terms) => pending.extend(terms),
                Expr::Project(receiver, _) | Expr::LeanProject(receiver, ..) => {
                    pending.push(receiver);
                }
                Expr::Eliminate(elimination) => pending.extend(elimination.terms()),
                _ => {}
            }
        }
        false
    }

    fn is_decision_application(term: &Expr, decision: &str) -> bool {
        let Expr::Apply(function, _) = term else {
            return false;
        };
        let Expr::Apply(head, _) = function.as_ref() else {
            return false;
        };
        matches!(head.as_ref(), Expr::Global(name, _, _, Some(_)) if name == decision)
    }
}

struct ClosedBooleanEvaluation {
    program: ClosedBooleanProgram,
    remaining: usize,
}

impl ClosedBooleanEvaluation {
    const LIMIT: usize = 1_000_000_000;
    const MAX_CALL_STEPS: usize = 12_000_000;
}

/// A limit reports incomplete checking; it never establishes (in)equality.
/// It bounds beta work for hostile source, rather than accepting a partial NF.
#[derive(Default)]
struct NaturalPrograms {
    remaining: Option<usize>,
    transitions: usize,
    hits: usize,
}

impl NaturalPrograms {
    const DEFAULT_FUEL: usize = 16_000_000;
    const MAX_CALL_FUEL: usize = 4_000_000;

    fn extra_steps(&self) -> usize {
        self.remaining
            .map_or(0, |remaining| Self::DEFAULT_FUEL - remaining)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum LeanUniverseKey {
    Numeric {
        template: usize,
        levels: Arc<BTreeMap<String, Level>>,
    },
    Instance(usize),
}

impl LeanUniverseKey {
    fn new(instance: &Arc<UniverseInstance>) -> Self {
        // Structural hashing of symbolic levels can revisit shared imax
        // branches. Share their results only when the instance itself matches.
        if instance.levels.len() <= 32
            && instance
                .levels
                .iter()
                .all(|(name, level)| name.len() <= 128 && level.terms.is_none())
        {
            Self::Numeric {
                template: Arc::as_ptr(&instance.template) as usize,
                levels: instance.levels.clone(),
            }
        } else {
            Self::Instance(Arc::as_ptr(instance) as usize)
        }
    }
}

struct CachedLeanUniverse {
    // Retain the allocation identity while its address is a cache key.
    _template: Option<Weak<Expr>>,
    _instance: Option<Weak<UniverseInstance>>,
    value: Arc<Expr>,
    visits: usize,
}

/// Reuse checked closed specializations across declaration checks without
/// retaining them for the lifetime of each delayed instance.
#[derive(Default)]
pub(super) struct LeanUniverseCache {
    entries: HashMap<LeanUniverseKey, CachedLeanUniverse>,
    order: VecDeque<LeanUniverseKey>,
    visits: usize,
}

impl LeanUniverseCache {
    fn remember(
        &mut self,
        key: LeanUniverseKey,
        instance: &Arc<UniverseInstance>,
        value: Arc<Expr>,
        visits: usize,
    ) -> Arc<Expr> {
        const MAX_ITEMS: usize = 4_096;
        const MAX_VISITS: usize = 262_144;
        if let Some(cached) = self.entries.get(&key) {
            return cached.value.clone();
        }
        if visits > MAX_VISITS {
            return value;
        }
        while self.entries.len() == MAX_ITEMS || self.visits + visits > MAX_VISITS {
            let oldest = self.order.pop_front().expect("full Lean universe cache");
            let dropped = self.entries.remove(&oldest).expect("cached Lean universe");
            self.visits -= dropped.visits;
        }
        let numeric = matches!(key, LeanUniverseKey::Numeric { .. });
        self.order.push_back(key.clone());
        self.entries.insert(
            key,
            CachedLeanUniverse {
                _template: numeric.then(|| Arc::downgrade(&instance.template)),
                _instance: (!numeric).then(|| Arc::downgrade(instance)),
                value: value.clone(),
                visits,
            },
        );
        self.visits += visits;
        value
    }
}

/// A fully applied, unindexed eliminator whose branches are its minor premises.
struct TwoBranchRecursor<'a> {
    body: &'a Expr,
    major: &'a Expr,
    minors: [&'a Arc<Expr>; 2],
    constructors: [(&'a str, bool); 2],
}

impl<'a> TwoBranchRecursor<'a> {
    fn from_application(term: &'a Expr) -> Option<Self> {
        let Expr::Apply(function, major) = term else {
            return None;
        };
        let Expr::Apply(function, right) = function.as_ref() else {
            return None;
        };
        let Expr::Apply(function, left) = function.as_ref() else {
            return None;
        };
        let Expr::Apply(function, _) = function.as_ref() else {
            return None;
        };
        let Expr::Global(_, _, _, Some(body)) = function.as_ref() else {
            return None;
        };
        let template = match body.as_ref() {
            Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
            body => body,
        };
        let Expr::Lambda(motive, _, rest) = template else {
            return None;
        };
        let Expr::Lambda(first, _, rest) = rest.as_ref() else {
            return None;
        };
        let Expr::Lambda(second, _, rest) = rest.as_ref() else {
            return None;
        };
        let Expr::Lambda(scrutinee, _, rest) = rest.as_ref() else {
            return None;
        };
        let Expr::Eliminate(elimination) = rest.as_ref() else {
            return None;
        };
        let [Expr::Var(branch1), Expr::Var(branch2)] = elimination.branches.as_slice() else {
            return None;
        };
        let [constructor1, constructor2] = elimination.constructors.as_slice() else {
            return None;
        };
        let Expr::Global(family, _, _, None) = elimination.family.as_ref() else {
            return None;
        };
        if motive == first
            || motive == second
            || motive == scrutinee
            || first == second
            || first == scrutinee
            || second == scrutinee
            || first != branch1
            || second != branch2
            || elimination.parameters != 0
            || elimination.lean_k.is_some()
            || constructor1.0 == constructor2.0
            || !matches!(elimination.motive.as_ref(), Expr::Var(id) if id == motive)
            || !matches!(elimination.scrutinee.as_ref(), Expr::Var(id) if id == scrutinee)
        {
            return None;
        }

        // The supported constructors have zero or one fields and return the
        // bare family. A recognized shape needs no index or parameter rewrite.
        let constructor_field = |ty: &Expr| {
            let (result, field) = match ty {
                Expr::Pi(_, _, result) => (result.as_ref(), true),
                ty => (ty, false),
            };
            matches!(result, Expr::Global(name, _, _, None) if name == family).then_some(field)
        };
        let constructors = [
            (constructor1.0.as_str(), constructor_field(&constructor1.1)?),
            (constructor2.0.as_str(), constructor_field(&constructor2.1)?),
        ];
        Some(Self {
            body,
            major,
            minors: [left, right],
            constructors,
        })
    }

    fn select<'major>(
        &self,
        major: &'major Expr,
    ) -> Option<(&'a Arc<Expr>, Option<&'major Arc<Expr>>)> {
        let (name, field) = match major {
            Expr::Global(name, _, _, None) => (name, None),
            Expr::Apply(head, field) => {
                let Expr::Global(name, _, _, None) = head.as_ref() else {
                    return None;
                };
                (name, Some(field))
            }
            _ => return None,
        };
        let index = self
            .constructors
            .iter()
            .position(|&(constructor, has_field)| {
                constructor == name && has_field == field.is_some()
            })?;
        Some((self.minors[index], field))
    }
}

type FixSubstitutionKey = (u64, *const Expr, *const Expr, bool);

#[derive(Default)]
struct FixSubstitutions {
    entries: HashMap<FixSubstitutionKey, FixSubstitution>,
}

struct FixSubstitution {
    // These keep the allocation identities stable even if the checked input dies.
    _type: Weak<Expr>,
    _body: Weak<Expr>,
    result: Option<(Expr, usize)>,
}

type ProjectionInstances = (Arc<Projection>, HashMap<Vec<Level>, ProjectionTelescope>);

struct ProjectionTelescope {
    term: Expr,
    fields: HashMap<usize, Option<Arc<ProjectionFieldTemplate>>>,
}

enum PreparedProjection {
    Telescope(Expr),
    Field(Arc<ProjectionFieldTemplate>),
}

impl ProjectionTelescope {
    fn prepare_field(
        &mut self,
        field: Option<(usize, usize)>,
        field_plans: &mut usize,
        mut stats: Option<&mut LeanReplayCacheStats>,
    ) -> PreparedProjection {
        const MAX_FIELD_PLANS: usize = 1024;
        let Some((index, prefix)) = field else {
            return PreparedProjection::Telescope(self.term.clone());
        };
        let plan = if let Some(plan) = self.fields.get(&index) {
            if plan.is_some()
                && let Some(stats) = &mut stats
            {
                stats.projection_field_template_hits += 1;
            }
            plan.clone()
        } else if *field_plans < MAX_FIELD_PLANS {
            let plan = ProjectionFieldTemplate::new(&self.term, prefix).map(Arc::new);
            self.fields.insert(index, plan.clone());
            *field_plans += 1;
            plan
        } else {
            None
        };
        if let Some(plan) = plan {
            if let Some(stats) = stats {
                stats.projection_field_substitutions_skipped += plan.omitted_substitutions;
            }
            PreparedProjection::Field(plan)
        } else {
            PreparedProjection::Telescope(self.term.clone())
        }
    }
}

// Keep the target domain and bind the preceding arguments it may use.
// These binder annotations serve only to make substitution capture-avoiding.
struct ProjectionFieldTemplate {
    term: Expr,
    arguments: Vec<usize>,
    omitted_substitutions: usize,
}

impl ProjectionFieldTemplate {
    fn new(telescope: &Expr, prefix: usize) -> Option<Self> {
        let mut binders = Vec::with_capacity(prefix);
        let mut telescope = telescope;
        for _ in 0..prefix {
            let Expr::Pi(binder, _, body) = telescope else {
                return None;
            };
            binders.push(*binder);
            telescope = body;
        }
        let Expr::Pi(_, domain, _) = telescope else {
            return None;
        };
        // An incomplete scan cannot certify that an argument is unused.
        let variables = variable_candidates(domain)?;
        let dummy = Arc::new(Expr::Sort(Sort::Prop));
        let mut term = domain.as_ref().clone();
        let mut arguments = Vec::new();
        for (position, binder) in binders.into_iter().enumerate().rev() {
            if variables.contains(&binder) {
                term = Expr::Pi(binder, dummy.clone(), Arc::new(term));
                arguments.push(position);
            }
        }
        let omitted_substitutions = if is_small_closed_term(domain) {
            0
        } else {
            prefix - arguments.len()
        };
        Some(Self {
            term,
            arguments,
            omitted_substitutions,
        })
    }

    fn instantiate(&self, parameters: &[&Expr], receiver: &Expr, info: &Arc<Projection>) -> Expr {
        let mut term = self.term.clone();
        for &position in self.arguments.iter().rev() {
            let Expr::Pi(binder, _, body) = term else {
                unreachable!("recorded projection argument")
            };
            term = if let Some(parameter) = parameters.get(position) {
                substitute(&body, binder, parameter)
            } else {
                let prior = Expr::LeanProject(
                    Box::new(receiver.clone()),
                    position - parameters.len(),
                    info.clone(),
                );
                substitute(&body, binder, &prior)
            };
        }
        term
    }
}

#[derive(Default)]
struct ProjectionTelescopes {
    instances: HashMap<*const Projection, ProjectionInstances>,
    field_plans: usize,
    entries: usize,
    visits: usize,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SymbolicNaturalComparison {
    Disabled,
    Ready,
    Comparing,
    Reducing,
}

enum NeutralSpine {
    Neutral(usize),
    NeedsNormalization,
    Inconclusive,
}

pub(super) struct Kernel {
    #[cfg(test)]
    neutral_spine_visits: usize,
    remaining: usize,
    checking_budget: usize,
    lean_budget_multiplier: usize,
    reserved_steps: usize,
    cache_stats: Option<Box<CacheTracker>>,
    judgment_key_search: JudgmentKeySearch,
    checked_terms: Option<CheckedTerms>,
    canonical_judgments: Option<Box<canonical_shape::CanonicalJudgments>>,
    closed_conversions: BTreeSet<ClosedConversion>,
    exact_conversions: HashMap<ExactConversionKey, ExactConversion>,
    // Lowest cost first, breaking ties by insertion order.
    costly_exact_conversions: BinaryHeap<Reverse<(usize, usize, ExactConversionKey)>>,
    next_costly_conversion: usize,
    checked_argument_prefixes: HashMap<ExactConversionKey, CheckedArgumentPrefix>,
    specialized_universes: Arc<Mutex<LeanUniverseCache>>,
    absent_in_application_results: Option<AbsentVariables>,
    absent_in_beta_bodies: Option<AbsentVariables>,
    batch_reduction_captures: bool,
    fix_indices: HashMap<(u64, *const Expr), (Weak<Expr>, usize)>,
    fix_substitutions: Option<FixSubstitutions>,
    projection_telescopes: ProjectionTelescopes,
    shaped_conversions: ShapeConversions,
    fix_normalization: FixNormalization,
    exact_inferences: HashMap<ExactInferenceKey, ExactInference>,
    shaped_inferences: Option<Box<shape_cache::ShapeInferences>>,
    inference_order: VecDeque<ExactInferenceKey>,
    binding_scopes: HashMap<BindingScopeKey, BindingScope>,
    binding_scope_order: VecDeque<BindingScopeKey>,
    binder_context_occurrences: HashMap<BinderOccurrenceKey, (Weak<u8>, bool)>,
    scoped_conversions: BTreeSet<ScopedConversion>,
    normalized_applications: HashMap<(usize, usize, u64), CachedApplication>,
    application_order: VecDeque<(usize, usize, u64)>,
    next_let_scope: u64,
    abstract_proof_let_seen: bool,
    in_abstract_proof_let: bool,
    use_proof_let_definitions: bool,
    retrying_composed_proof: bool,
    share_application_result_arguments: bool,
    whnf_depth: usize,
    iterate_lean_structural_guards: bool,
    structural_guard_depth_failures: usize,
    in_natural_probe: bool,
    completed_natural_comparison_extension_steps: usize,
    symbolic_natural_comparison: SymbolicNaturalComparison,
    evaluated_checked_division: bool,
    natural_programs: NaturalPrograms,
    closed_boolean_evaluation: Option<ClosedBooleanEvaluation>,
    whnf_used_conversion: bool,
    conversion_depth: usize,
    shared_syntax: Option<Box<SharedSyntaxMemo>>,
    nested_conversion_steps: usize,
    type_comparison_probes: usize,
    probing_structure_types: bool,
    comparing_lean_global_arguments: bool,
    comparing_applications: bool,
    comparing_lean_aliases: bool,
    prioritized_lean_delta: bool,
    lean_delta_priorities: Option<Arc<HashMap<u32, LeanDeltaPriority>>>,
    probe_nullary_recursor_heads: bool,
    comparing_lean_projections: bool,
    probe_lean_projections: bool,
    remaining_inconclusive_projection_steps: Option<usize>,
    inconclusive_projection_steps: usize,
    comparing_projected_recursors: bool,
    comparing_known_proofs: bool,
    single_argument_known_proofs: bool,
    shorten_lean_probes: bool,
    shorten_dense_projection_probes: bool,
    paired_beta_enabled: bool,
    reduce_two_branch_recursors: bool,
    normalized_application_capacity: usize,
    scoped_normalization_admission: bool,
    lean_structures: Option<Arc<BTreeMap<String, Arc<Projection>>>>,
    lean_numeral_types: Option<Arc<Vec<LeanNumeralType>>>,
    projected_natural_operations: Option<Arc<Vec<ProjectedNaturalOperation>>>,
    lean_fieldless_type_heads: Option<Arc<BTreeMap<String, usize>>>,
    checked_lean_theorems: Option<Arc<HashSet<String>>>,
}

/// A checked definition's hint for the order of speculative delta reduction.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) enum LeanDeltaPriority {
    Opaque,
    Regular(u32),
    Abbrev,
}

#[derive(Clone, Copy)]
pub(super) enum LeanTheoremBudget {
    Deep,
    SharedOrdinary,
    ShallowSharedOrdinary,
    DeepSharedOrdinary,
    DeepCompactOrdinary,
    Dense,
    LargeDense,
}

const WHNF_DEPTH_LIMIT: &str = "logical normalization depth limit: incomplete";
const CHECKING_STEP_LIMIT: &str = "logical checking resource limit: incomplete";
const CONVERSION_DEPTH_LIMIT: &str = "logical conversion depth limit: incomplete";
const LEAN_CHECKING_BUDGET: usize = 3_000_000;
pub(super) const SMALL_LEAN_THEOREM_OCCURRENCES: usize = 65_536;
const MAX_LARGE_LEAN_THEOREM_OCCURRENCES: usize = 131_072;
const LARGE_LEAN_THEOREM_BUDGET: usize = 4_000_000;
const VERY_LARGE_LEAN_THEOREM_BUDGET: usize = 16_000_000;
const SHARED_ORDINARY_LEAN_THEOREM_BUDGET: usize = 48_000_000;
const SHALLOW_SHARED_ORDINARY_LEAN_THEOREM_BUDGET: usize = 256_000_000;
const DEEP_SHARED_ORDINARY_LEAN_THEOREM_BUDGET: usize = 80_000_000;
const DEEP_COMPACT_ORDINARY_LEAN_THEOREM_BUDGET: usize = 128_000_000;
pub(super) const MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES: usize = 268_435_456;
const SHARED_LEAN_THEOREM_BUDGET: usize = 32_000_000;
const DENSE_LEAN_THEOREM_BUDGET: usize = 64_000_000;
const WIDE_LEAN_THEOREM_BUDGET: usize = 100_000_000;
const JUDGMENT_KEY_VISITS: usize = 4096;
const LARGE_JUDGMENT_KEY_VISITS: usize = 16_384;
const LARGE_JUDGMENT_PROOF_OCCURRENCES: usize = 1_048_576;
const MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES: usize = 524_289;
// Small conversion graphs can fill the entry limit well before the node limit.
const CONVERSION_JUDGMENT_ENTRIES: usize = 8192;
const EXACT_CONVERSION_CAPACITY: usize = 65_536;
const COSTLY_EXACT_CONVERSION_CAPACITY: usize = 256;
const MIN_COSTLY_EXACT_CONVERSION_STEPS: usize = 65_536;
const EXACT_INFERENCE_CAPACITY: usize = 8192;
const BINDING_SCOPE_CAPACITY: usize = 8192;
const NORMALIZED_APPLICATION_CAPACITY: usize = 2048;
const LARGE_THEOREM_NORMALIZED_APPLICATION_CAPACITY: usize = 16_384;
const CLOSED_THEOREM_NORMALIZED_APPLICATION_CAPACITY: usize = 16_384;
const SCOPED_NORMALIZED_APPLICATION_CAPACITY: usize = 16_384;
const FIX_NORMALIZATION_START_STEPS: usize = 1_000_000;
const FIX_NORMALIZATION_SHAPES: usize = 393_216;

enum FixNormalization {
    Disabled,
    Pending { lookup_only: bool },
    Active(Box<ShapeConversions>),
}

impl Kernel {
    pub fn new() -> Self {
        Self {
            #[cfg(test)]
            neutral_spine_visits: 0,
            remaining: 200_000,
            closed_conversions: BTreeSet::new(),
            exact_conversions: HashMap::new(),
            costly_exact_conversions: BinaryHeap::new(),
            next_costly_conversion: 0,
            checked_argument_prefixes: HashMap::new(),
            specialized_universes: Arc::default(),
            absent_in_application_results: None,
            absent_in_beta_bodies: None,
            batch_reduction_captures: false,
            fix_indices: HashMap::new(),
            fix_substitutions: None,
            projection_telescopes: ProjectionTelescopes::default(),
            shaped_conversions: ShapeConversions::new(),
            fix_normalization: FixNormalization::Disabled,
            exact_inferences: HashMap::new(),
            shaped_inferences: None,
            inference_order: VecDeque::new(),
            binding_scopes: HashMap::new(),
            binding_scope_order: VecDeque::new(),
            binder_context_occurrences: HashMap::new(),
            scoped_conversions: BTreeSet::new(),
            checking_budget: 200_000,
            lean_budget_multiplier: 1,
            reserved_steps: 0,
            cache_stats: None,
            judgment_key_search: JudgmentKeySearch {
                exhausted: ExhaustedScans::default(),
                visit_limit: JUDGMENT_KEY_VISITS,
                failed_at_limit: None,
                activity: None,
            },
            checked_terms: None,
            canonical_judgments: None,
            normalized_applications: HashMap::new(),
            application_order: VecDeque::new(),
            next_let_scope: 0,
            abstract_proof_let_seen: false,
            in_abstract_proof_let: false,
            use_proof_let_definitions: false,
            retrying_composed_proof: false,
            share_application_result_arguments: true,
            whnf_depth: 192,
            iterate_lean_structural_guards: false,
            structural_guard_depth_failures: 0,
            in_natural_probe: false,
            completed_natural_comparison_extension_steps: 0,
            symbolic_natural_comparison: SymbolicNaturalComparison::Disabled,
            evaluated_checked_division: false,
            natural_programs: NaturalPrograms::default(),
            closed_boolean_evaluation: None,
            whnf_used_conversion: false,
            conversion_depth: 256,
            shared_syntax: None,
            nested_conversion_steps: 0,
            type_comparison_probes: 1,
            probing_structure_types: false,
            comparing_lean_global_arguments: false,
            comparing_applications: false,
            comparing_lean_aliases: false,
            prioritized_lean_delta: false,
            lean_delta_priorities: None,
            probe_nullary_recursor_heads: false,
            comparing_lean_projections: false,
            probe_lean_projections: true,
            remaining_inconclusive_projection_steps: None,
            inconclusive_projection_steps: 0,
            comparing_projected_recursors: false,
            comparing_known_proofs: false,
            single_argument_known_proofs: false,
            shorten_lean_probes: false,
            shorten_dense_projection_probes: false,
            paired_beta_enabled: true,
            reduce_two_branch_recursors: false,
            normalized_application_capacity: NORMALIZED_APPLICATION_CAPACITY,
            scoped_normalization_admission: false,
            lean_structures: None,
            lean_numeral_types: None,
            projected_natural_operations: None,
            lean_fieldless_type_heads: None,
            checked_lean_theorems: None,
        }
    }
    pub(super) fn for_lean(structures: Arc<BTreeMap<String, Arc<Projection>>>) -> Self {
        Self {
            lean_structures: Some(structures),
            // Lean replay checks each declaration on its own bounded stack.
            whnf_depth: 640,
            type_comparison_probes: 6,
            // Exported dependent proofs may inspect several nested transports.
            remaining: LEAN_CHECKING_BUDGET,
            checking_budget: LEAN_CHECKING_BUDGET,
            lean_budget_multiplier: 1,
            ..Self::new()
        }
    }

    pub(super) fn normalization_shapes_at_capacity(&self) -> bool {
        self.shaped_conversions.normalization_shape_limit_reached()
    }

    pub(super) fn enable_lookup_only_normalization_shapes(&mut self) {
        self.shaped_conversions.enable_lookup_only_normalization();
    }

    pub(super) fn enable_scoped_normalization_admission(&mut self) {
        self.scoped_normalization_admission = true;
        self.normalized_application_capacity = SCOPED_NORMALIZED_APPLICATION_CAPACITY;
    }

    pub(super) fn enable_dense_capture_batches(&mut self) {
        self.batch_reduction_captures = true;
    }

    pub(super) fn reused_changed_lean_substitutions(&self) -> bool {
        self.absent_in_application_results
            .iter()
            .chain(&self.absent_in_beta_bodies)
            .any(|cache| cache.reused_changed)
    }

    pub(super) fn disable_changed_lean_substitutions(&mut self) {
        for cache in self
            .absent_in_application_results
            .iter_mut()
            .chain(&mut self.absent_in_beta_bodies)
        {
            cache.disable_changed_cache();
        }
    }

    pub(super) fn configure_lean_declaration(
        &mut self,
        theorem_occurrences: Option<usize>,
        use_default_budget: bool,
    ) {
        // The first costly successful check supplies the key for an empty memo.
        self.natural_programs.remaining =
            use_default_budget.then_some(NaturalPrograms::DEFAULT_FUEL);
        self.probe_nullary_recursor_heads = use_default_budget && theorem_occurrences.is_some();
        self.enable_checked_term_cache();
        let large_theorem = theorem_occurrences
            .is_some_and(|occurrences| occurrences > LARGE_JUDGMENT_PROOF_OCCURRENCES);
        let diagnostic = self.cache_stats.is_some();
        self.absent_in_application_results =
            large_theorem.then(|| AbsentVariables::for_large_lean_proof(diagnostic));
        if large_theorem {
            // Repeated reductions of shared proof terms can revisit the same
            // beta body and can check several binders against one argument.
            self.absent_in_beta_bodies
                .get_or_insert_with(|| AbsentVariables::for_large_lean_proof(diagnostic));
            self.batch_reduction_captures = true;
        }
        // Shared large proofs benefit from composing the syntax of each
        // judgment from already indexed subterms.
        let wider_memos = theorem_occurrences.is_some_and(|occurrences| {
            (MAX_LARGE_LEAN_THEOREM_OCCURRENCES + 1..=LARGE_JUDGMENT_PROOF_OCCURRENCES)
                .contains(&occurrences)
        });
        self.canonical_judgments = (wider_memos || large_theorem)
            .then(|| Box::new(canonical_shape::CanonicalJudgments::wider_memos()));
        // Short probes give ordinary reduction more of the budget on
        // heavily shared proofs. An explicit step ceiling keeps the
        // probe allowance chosen for the same expression size.
        self.shorten_lean_probes =
            theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES);
        self.shaped_inferences = (self.shorten_lean_probes && use_default_budget)
            .then(|| Box::new(shape_cache::ShapeInferences::new()));
        if self.shorten_lean_probes
            && let Some(memo) = &mut self.canonical_judgments
        {
            memo.enable_quotient_shapes();
        }
        self.judgment_key_search.visit_limit = if large_theorem {
            LARGE_JUDGMENT_KEY_VISITS
        } else {
            JUDGMENT_KEY_VISITS
        };
        // On moderately large proofs, compare checked unary applications
        // by type before inspecting their arguments. Larger shared proofs
        // already use the wider judgment search and keep the narrower probe.
        self.single_argument_known_proofs = wider_memos
            && theorem_occurrences
                .is_some_and(|count| count >= MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES);
        self.fix_normalization = FixNormalization::Disabled;
        // Repeated unfolding of the same fixpoint can reuse its substituted body.
        self.fix_substitutions =
            (use_default_budget && wider_memos).then(FixSubstitutions::default);
        let Some(occurrences) = theorem_occurrences.filter(|_| use_default_budget) else {
            return;
        };
        if large_theorem && !self.shorten_lean_probes {
            // Keep more context-independent normal forms on large proofs
            // where repeated normalization would consume the ordinary budget.
            self.normalized_application_capacity = LARGE_THEOREM_NORMALIZED_APPLICATION_CAPACITY;
            self.fix_normalization = FixNormalization::Pending { lookup_only: false };
        }
        let total = match occurrences {
            0..=SMALL_LEAN_THEOREM_OCCURRENCES => LEAN_CHECKING_BUDGET,
            65_537..=MAX_LARGE_LEAN_THEOREM_OCCURRENCES => LARGE_LEAN_THEOREM_BUDGET,
            131_073..=MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES => VERY_LARGE_LEAN_THEOREM_BUDGET,
            _ => SHARED_LEAN_THEOREM_BUDGET,
        };
        let total = self.scaled_lean_budget(total);
        self.remaining += total - self.scaled_lean_budget(LEAN_CHECKING_BUDGET);
        self.checking_budget = total;
    }

    pub(super) fn configure_lean_theorem_normalization(
        &mut self,
        theorem_occurrences: Option<usize>,
        ty: &Expr,
    ) {
        // Small closed checks can spend most of their work evaluating
        // the proposition, even when the exported witness is brief.
        if theorem_occurrences.is_some_and(|count| count <= SMALL_LEAN_THEOREM_OCCURRENCES)
            && !matches!(ty, Expr::Pi(..))
        {
            self.normalized_application_capacity = CLOSED_THEOREM_NORMALIZED_APPLICATION_CAPACITY;
        }
    }

    pub(super) fn set_lean_delta_priorities(
        &mut self,
        priorities: Arc<HashMap<u32, LeanDeltaPriority>>,
    ) {
        self.lean_delta_priorities = Some(priorities);
    }

    pub(super) fn extend_shared_lean_theorem_budget(
        &mut self,
        use_default_budget: bool,
        proof: LeanTheoremBudget,
    ) {
        self.prioritized_lean_delta =
            use_default_budget && matches!(proof, LeanTheoremBudget::ShallowSharedOrdinary);
        let default_large_dense =
            use_default_budget && matches!(proof, LeanTheoremBudget::LargeDense);
        // Early beta comparison on dense imports can spend more on nested
        // conversions than the ordinary reduction of the same terms.
        self.paired_beta_enabled = !default_large_dense;
        if default_large_dense {
            // Dense imports already use their own scoped normalization policy.
            self.fix_normalization = FixNormalization::Disabled;
        }
        self.reduce_two_branch_recursors = default_large_dense;
        let default_very_large_dense = default_large_dense && self.shorten_lean_probes;
        self.shorten_dense_projection_probes = default_very_large_dense;
        if default_very_large_dense {
            self.fix_substitutions = Some(FixSubstitutions::default());
        } else if !use_default_budget {
            self.fix_substitutions = None;
        }
        let budget = match proof {
            LeanTheoremBudget::Deep => SHARED_LEAN_THEOREM_BUDGET,
            LeanTheoremBudget::SharedOrdinary
                if self.checking_budget
                    == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET) =>
            {
                SHARED_ORDINARY_LEAN_THEOREM_BUDGET
            }
            LeanTheoremBudget::ShallowSharedOrdinary
                if self.checking_budget
                    == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET) =>
            {
                SHALLOW_SHARED_ORDINARY_LEAN_THEOREM_BUDGET
            }
            LeanTheoremBudget::SharedOrdinary | LeanTheoremBudget::ShallowSharedOrdinary => return,
            LeanTheoremBudget::DeepSharedOrdinary | LeanTheoremBudget::DeepCompactOrdinary => {
                if use_default_budget {
                    self.enable_lookup_only_normalization_shapes();
                    if let FixNormalization::Pending { lookup_only } = &mut self.fix_normalization {
                        *lookup_only = true;
                    }
                    if matches!(proof, LeanTheoremBudget::DeepCompactOrdinary) {
                        self.fix_substitutions = Some(FixSubstitutions::default());
                    }
                }
                if matches!(proof, LeanTheoremBudget::DeepCompactOrdinary) {
                    DEEP_COMPACT_ORDINARY_LEAN_THEOREM_BUDGET
                } else {
                    DEEP_SHARED_ORDINARY_LEAN_THEOREM_BUDGET
                }
            }
            LeanTheoremBudget::Dense => DENSE_LEAN_THEOREM_BUDGET,
            LeanTheoremBudget::LargeDense => WIDE_LEAN_THEOREM_BUDGET,
        };
        if use_default_budget {
            self.extend_lean_checking_budget(budget);
        }
    }

    pub(super) fn extend_lean_compact_dense_checking_budget(&mut self) {
        const COMPACT_DENSE_CHECKING_BUDGET: usize = 384_000_000;
        self.extend_lean_checking_budget(COMPACT_DENSE_CHECKING_BUDGET);
    }

    pub(super) fn configure_lean_extended_compact_body(&mut self) {
        const EXTENDED_COMPACT_CHECKING_BUDGET: usize = 512_000_000;
        self.extend_lean_checking_budget(EXTENDED_COMPACT_CHECKING_BUDGET);
        if let Some(memo) = &mut self.canonical_judgments {
            // The extended import has already materialized a large scoped graph.
            // Retain completed judgments as new entries are encountered.
            memo.widen_conversion_memo();
            memo.widen_checking_memo();
        }
    }

    pub(super) fn extend_lean_checking_budget(&mut self, budget: usize) {
        let budget = self.scaled_lean_budget(budget);
        if self.checking_budget < budget {
            self.remaining += budget - self.checking_budget;
            self.checking_budget = budget;
        }
    }

    pub(super) fn configure_lean_wide_theorem(&mut self, use_default_budget: bool) {
        self.absent_in_beta_bodies = Some(AbsentVariables::new(self.cache_stats.is_some()));
        if let Some(memo) = &mut self.canonical_judgments {
            memo.enable_recent_checking();
        }
        if use_default_budget {
            self.reduce_two_branch_recursors = true;
            self.set_checking_budget(self.scaled_lean_budget(WIDE_LEAN_THEOREM_BUDGET));
        }
    }

    pub(super) fn memoize_lean_inductive_judgments(&mut self) {
        self.enable_checked_term_cache();
        self.canonical_judgments = Some(Box::default());
    }

    pub(super) fn set_checked_lean_theorems(&mut self, theorems: Arc<HashSet<String>>) {
        self.checked_lean_theorems = Some(theorems);
    }

    pub(super) fn can_retry_lean_shape_slots(&self, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && self
                .canonical_judgments
                .as_ref()
                .is_some_and(|memo| memo.exhausted_shape_slots())
    }

    pub(super) fn widen_lean_shape_slots(&mut self) {
        if let Some(memo) = &mut self.canonical_judgments {
            memo.widen_shape_slots();
        }
    }

    pub(super) fn enable_lean_application_memo_growth(&mut self) {
        if let Some(memo) = &mut self.canonical_judgments {
            memo.enable_application_memo_growth();
        }
    }

    pub(super) fn full_lean_canonical_memos(&self) -> [bool; 2] {
        self.canonical_judgments
            .as_ref()
            .map_or([false; 2], |memo| {
                [
                    !memo.has_room(JudgmentKind::Conversion),
                    !memo.has_room(JudgmentKind::Checking),
                ]
            })
    }

    pub(super) fn configure_lean_conversion_memo_recovery(&mut self) {
        self.limit_lean_projection_search(256_000_000, 12_000_000);
        self.widen_lean_conversion_judgments();
    }

    pub(super) fn widen_lean_conversion_judgments(&mut self) {
        if let Some(memo) = &mut self.canonical_judgments {
            memo.widen_conversion_memo();
            memo.widen_application_memo();
            memo.widen_shape_slots();
            memo.enable_shape_node_recovery();
        }
    }

    pub(super) fn enable_lean_shape_node_recovery(&mut self) {
        if let Some(memo) = &mut self.canonical_judgments {
            memo.enable_shape_node_recovery();
        }
    }

    pub(super) fn set_lean_numeral_types(&mut self, types: &Arc<Vec<LeanNumeralType>>) {
        self.lean_numeral_types = (!types.is_empty()).then(|| types.clone());
    }

    pub(super) fn set_projected_natural_operations(
        &mut self,
        operations: &Arc<Vec<ProjectedNaturalOperation>>,
    ) {
        self.projected_natural_operations = (!operations.is_empty()).then(|| operations.clone());
    }

    pub(super) fn derive_projected_natural_operation(
        &mut self,
        operation: Arc<NaturalOperation>,
        left: u64,
        right: u64,
    ) -> Option<ProjectedNaturalOperation> {
        let applied = apply(
            apply(operation.body.as_ref().clone(), Expr::Var(left)),
            Expr::Var(right),
        );
        let mut context = KernelContext::from([
            (left, operation.naturals.family.clone()),
            (right, operation.naturals.family.clone()),
        ]);
        // A template keeps only the reduction of its checked body. Use
        // Lean's reduction rules without inheriting caller caches or registries.
        let mut normalizer = Self::for_lean(Arc::default());
        normalizer.set_checking_budget(self.remaining.min(2048));
        let reduced = normalizer.whnf_in(&applied, &mut context);
        self.remaining -= normalizer.checking_steps_used();
        ProjectedNaturalOperation::from_checked_reduction(operation, reduced.ok()?, left, right)
    }

    fn lean_numeral_type(&self, function: &Expr, argument: &Expr) -> Option<&Expr> {
        let types = self.lean_numeral_types.as_ref()?;
        let Expr::Apply(instance, instance_index) = argument else {
            return None;
        };
        let Expr::LeanNat(instance_digits, instance_family) = instance_index.as_ref() else {
            return None;
        };
        let Expr::Apply(head, index) = function else {
            return None;
        };
        let Expr::LeanNat(digits, family) = index.as_ref() else {
            return None;
        };
        let Expr::Apply(projection, carrier) = head.as_ref() else {
            return None;
        };
        if digits != instance_digits || !Arc::ptr_eq(family, instance_family) {
            return None;
        }
        types
            .iter()
            .find(|checked| {
                Arc::ptr_eq(family, &checked.naturals)
                    && same_lean_reference(projection, &checked.projection)
                    && same_lean_reference(carrier, &checked.carrier)
                    && same_lean_reference(instance, &checked.instance)
            })
            .map(|checked| &checked.carrier)
    }

    pub(super) fn set_lean_fieldless_type_heads(&mut self, families: Arc<BTreeMap<String, usize>>) {
        self.lean_fieldless_type_heads = Some(families);
    }

    pub(super) fn configure_lean_definition(
        &mut self,
        body_occurrences: usize,
        use_default_budget: bool,
    ) {
        self.judgment_key_search.failed_at_limit = Some(0);
        const LARGE_DEFINITION_OCCURRENCES: usize = 1_048_576;
        const LARGE_DEFINITION_BUDGET: usize = 32_000_000;
        if body_occurrences > LARGE_DEFINITION_OCCURRENCES {
            self.canonical_judgments = Some(Box::default());
            if use_default_budget {
                let total = self.scaled_lean_budget(LARGE_DEFINITION_BUDGET);
                self.remaining += total - self.scaled_lean_budget(LEAN_CHECKING_BUDGET);
                self.checking_budget = total;
            }
        }
    }

    pub(super) fn lean_definition_retry_budget(&self, error: &str) -> Option<usize> {
        const TOTAL_DEFINITION_RETRY_BUDGET: usize = 16_000_000;
        (error == CHECKING_STEP_LIMIT
            && self.checking_budget == self.scaled_lean_budget(LEAN_CHECKING_BUDGET))
        .then(|| {
            self.scaled_lean_budget(TOTAL_DEFINITION_RETRY_BUDGET)
                .saturating_sub(self.replay_checking_steps_used())
        })
        .filter(|&remaining| remaining != 0)
    }

    fn record_natural_computation(&mut self, function: NaturalFunction) {
        self.evaluated_checked_division |= matches!(
            function,
            NaturalFunction::Divide | NaturalFunction::Remainder
        );
    }

    pub(super) fn can_retry_structural_guards(&self, error: &str) -> bool {
        error == WHNF_DEPTH_LIMIT && self.structural_guard_depth_failures >= 64
    }

    pub(super) fn can_retry_natural_comparison_headroom(&self, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && self.checking_budget == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET)
            && self.completed_natural_comparison_extension_steps >= self.checking_budget / 16
    }

    pub(super) fn extend_lean_natural_comparison_headroom(&mut self) {
        self.extend_lean_checking_budget(32_000_000);
    }

    pub(super) fn can_retry_symbolic_naturals(&self) -> bool {
        self.projected_natural_operations
            .as_ref()
            .is_some_and(|ops| !ops.is_empty())
    }

    pub(super) fn retry_lean_symbolic_naturals(&mut self, occurrences: Option<usize>) {
        self.configure_lean_declaration(occurrences, true);
        self.symbolic_natural_comparison = SymbolicNaturalComparison::Ready;
    }

    pub(super) fn retry_lean_structural_guards(&mut self, occurrences: Option<usize>) {
        self.configure_lean_declaration(occurrences, true);
        self.extend_lean_checking_budget(16_000_000);
        self.iterate_lean_structural_guards = true;
    }

    pub(super) fn retry_lean_shared_ordinary_proof(
        &mut self,
        occurrences: Option<usize>,
        retry_steps: usize,
    ) {
        self.configure_lean_declaration(occurrences, true);
        self.extend_lean_checking_budget(retry_steps);
    }

    pub(super) fn limit_lean_projection_search(
        &mut self,
        checking_steps: usize,
        inconclusive_steps: usize,
    ) {
        self.set_checking_budget(self.scaled_lean_budget(checking_steps));
        self.remaining_inconclusive_projection_steps =
            Some(self.scaled_lean_budget(inconclusive_steps));
    }

    pub(super) fn exhausted_lean_projection_search(&self, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT && self.remaining_inconclusive_projection_steps == Some(0)
    }

    pub(super) fn disable_lean_projection_probes(&mut self) {
        self.probe_lean_projections = false;
    }

    pub(super) fn limit_lean_check_without_projection_probes(&mut self, checking_steps: usize) {
        self.set_checking_budget(self.scaled_lean_budget(checking_steps));
        self.disable_lean_projection_probes();
    }

    pub(super) fn can_retry_checked_division(&self, error: &str) -> bool {
        self.evaluated_checked_division && error == WHNF_DEPTH_LIMIT
    }

    pub(super) fn extend_lean_division_normalization_depth(&mut self) {
        // The replay worker has a fixed 64 MiB stack. Leave the usual depth
        // unchanged and use this bound only on one arithmetic retry.
        self.whnf_depth = 768;
    }

    pub(super) fn can_retry_proof_lets(&self, error: &str) -> bool {
        self.abstract_proof_let_seen && error == CHECKING_STEP_LIMIT
    }

    pub(super) fn can_retry_composed_medium_proof(occurrences: Option<usize>, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..=MAX_LARGE_LEAN_THEOREM_OCCURRENCES)
                    .contains(&count)
            })
    }

    pub(super) fn can_retry_short_dense_proof(occurrences: Option<usize>, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| count <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
    }

    pub(super) fn retry_short_lean_proof(
        &mut self,
        occurrences: Option<usize>,
        proof_budget: Option<LeanTheoremBudget>,
    ) {
        self.configure_lean_declaration(occurrences, true);
        if let Some(proof_budget) = proof_budget {
            self.extend_shared_lean_theorem_budget(true, proof_budget);
        }
        // Keep the same per-attempt limit while giving ordinary reduction a
        // larger share of it when the standard probes exhausted the first check.
        self.shorten_lean_probes = true;
    }

    pub(super) fn extend_lean_short_small_proof_budget(&mut self) {
        const EXTENDED_SHORT_SMALL_STEPS: usize = 24_000_000;
        self.extend_lean_checking_budget(EXTENDED_SHORT_SMALL_STEPS);
    }

    pub(super) fn retry_lean_dense_conversion(&mut self, occurrences: Option<usize>) {
        const DEEP_CONVERSION_CHECKING_BUDGET: usize = 256_000_000;
        self.configure_lean_declaration(occurrences, true);
        self.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
        self.enable_lookup_only_normalization_shapes();
        self.extend_lean_checking_budget(DEEP_CONVERSION_CHECKING_BUDGET);
        self.extend_lean_conversion_depth();
    }

    pub(super) fn extend_lean_conversion_depth(&mut self) {
        // Lean replay runs on a dedicated 64 MiB stack.
        self.conversion_depth = 768;
    }

    pub(super) fn retry_composed_medium_proof(&mut self, occurrences: Option<usize>) {
        const MEDIUM_PROOF_RETRY_BUDGET: usize = 100_000_000;
        self.set_checking_budget(self.scaled_lean_budget(MEDIUM_PROOF_RETRY_BUDGET));
        self.configure_lean_declaration(occurrences, false);
        self.canonical_judgments =
            Some(Box::new(canonical_shape::CanonicalJudgments::wider_memos()));
        self.retrying_composed_proof = true;
    }

    pub(super) fn retry_composed_medium_with_normalization_shapes(
        &mut self,
        occurrences: Option<usize>,
    ) {
        const NORMALIZATION_SHAPE_RETRY_STEPS: usize = 24_000_000;
        self.retry_composed_medium_proof(occurrences);
        self.set_checking_budget(self.scaled_lean_budget(NORMALIZATION_SHAPE_RETRY_STEPS));
        self.enable_lookup_only_normalization_shapes();
    }

    pub(super) fn retry_with_checked_proof_lets(&mut self) {
        const RETRY_STEPS: usize = 1_000_000;
        self.set_checking_budget(self.scaled_lean_budget(RETRY_STEPS));
        self.use_proof_let_definitions = true;
    }

    pub(super) fn can_retry_small_proof(occurrences: Option<usize>, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| count <= SMALL_LEAN_THEOREM_OCCURRENCES)
    }

    pub(super) fn retry_composed_small_proof(&mut self) {
        self.canonical_judgments = Some(Box::default());
        self.retrying_composed_proof = true;
        // Preserve the replacement layout used by this recovery path.
        // Sharing the root changes which judgments its caches retain.
        self.share_application_result_arguments = false;
    }

    pub(super) fn can_retry_without_projection_probes(&self, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && self.inconclusive_projection_steps >= self.checking_budget.div_ceil(2)
    }

    pub(super) fn retry_composed_small_proof_lets(&mut self) {
        const RETRY_STEPS: usize = 4_000_000;
        self.set_checking_budget(self.scaled_lean_budget(RETRY_STEPS));
        self.use_proof_let_definitions = true;
        self.canonical_judgments = Some(Box::default());
        self.share_application_result_arguments = false;
    }

    pub(super) fn multiply_lean_checking_budget(&mut self, multiplier: std::num::NonZeroUsize) {
        self.lean_budget_multiplier = multiplier.get();
        self.set_checking_budget(self.scaled_lean_budget(LEAN_CHECKING_BUDGET));
    }

    fn scaled_lean_budget(&self, base: usize) -> usize {
        base.saturating_mul(self.lean_budget_multiplier)
    }

    pub(super) fn set_checking_budget(&mut self, steps: usize) {
        self.checking_budget = steps;
        self.remaining = steps;
        self.inconclusive_projection_steps = 0;
    }

    #[cold]
    fn trace_checking_fuel(
        &mut self,
        call: LeanCheckingFuelCall,
        context: &KernelContext,
        operands: &[&Expr],
    ) {
        // Subprobes can run out of their reservation and resume ordinary
        // checking. Sample calls returning past those reservation boundaries.
        if self.reserved_steps != 0 || self.cache_stats.is_none() {
            return;
        }
        let steps = self.checking_steps_used();
        if let Some(tracker) = &mut self.cache_stats {
            tracker.checking_fuel_returned(call, steps, self.checking_budget, context, operands);
        }
    }

    pub(super) fn finish_lean_checking_attempt(&mut self, attempt: usize, result: &KResult<()>) {
        if let Some(tracker) = &mut self.cache_stats {
            tracker.finish_checking_attempt(
                attempt,
                result
                    .as_ref()
                    .is_err_and(|error| error == CHECKING_STEP_LIMIT),
            );
        }
    }

    pub(super) fn checking_step_limit(&self) -> usize {
        self.checking_budget
    }

    pub(super) fn checking_steps_used(&self) -> usize {
        self.checking_budget - self.reserved_steps - self.remaining
    }

    pub(super) fn replay_checking_steps_used(&self) -> usize {
        self.checking_steps_used()
            .saturating_add(self.natural_programs.extra_steps())
            .saturating_add(self.closed_boolean_steps())
    }

    pub(super) fn closed_boolean_steps(&self) -> usize {
        self.closed_boolean_evaluation
            .as_ref()
            .map_or(0, |evaluation| {
                ClosedBooleanEvaluation::LIMIT - evaluation.remaining
            })
    }

    pub(super) fn replay_checking_step_limit(&self) -> usize {
        if self.closed_boolean_evaluation.is_some() {
            self.checking_step_limit()
                .saturating_add(ClosedBooleanEvaluation::LIMIT)
        } else {
            self.checking_step_limit()
        }
    }

    pub(super) fn retry_closed_boolean_program(&mut self, program: ClosedBooleanProgram) {
        self.extend_lean_checking_budget(24_000_000);
        self.closed_boolean_evaluation = Some(ClosedBooleanEvaluation {
            program,
            remaining: ClosedBooleanEvaluation::LIMIT,
        });
    }

    pub(super) fn with_limited_checking<R>(
        &mut self,
        limit: usize,
        check: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let reserved = self.reserve_checking_steps(self.remaining.min(limit));
        let result = check(self);
        self.release_checking_steps(reserved);
        result
    }

    fn reserve_checking_steps(&mut self, allowance: usize) -> usize {
        let reserved = std::mem::replace(&mut self.remaining, allowance) - allowance;
        self.reserved_steps += reserved;
        reserved
    }

    fn release_checking_steps(&mut self, reserved: usize) {
        self.remaining += reserved;
        self.reserved_steps -= reserved;
    }

    pub(super) fn enable_cache_stats(&mut self) {
        self.cache_stats = Some(Box::default());
        self.judgment_key_search.activity = Some(Box::default());
        for cache in [
            &mut self.absent_in_application_results,
            &mut self.absent_in_beta_bodies,
        ]
        .into_iter()
        .flatten()
        {
            cache
                .activity
                .get_or_insert_with(LeanSubstitutionAbsenceActivity::default);
        }
    }

    pub(super) fn cache_stats(&self) -> Option<LeanReplayCacheStats> {
        let mut stats = self.cache_stats.as_ref()?.snapshot();
        stats.natural_program_steps = self.natural_programs.transitions;
        stats.natural_program_hits = self.natural_programs.hits;
        stats.exact_conversion_entries = self.exact_conversions.len();
        stats.normalization_storage.application_entries = self.normalized_applications.len();
        stats.normalization_storage.application_capacity = self.normalized_application_capacity;
        (
            stats.normalization_storage.shape_nodes,
            stats.normalization_storage.shape_results,
        ) = self.shaped_conversions.normalization_occupancy();
        stats.normalization_storage.shape_limit_reached =
            self.shaped_conversions.normalization_shape_limit_reached();
        if let FixNormalization::Active(cache) = &self.fix_normalization {
            (
                stats.fix_normalization_shapes,
                stats.fix_normalization_entries,
            ) = cache.normalization_occupancy();
        }
        if let Some(memo) = &self.shared_syntax
            && let Some(activity) = memo.activity
        {
            stats.shared_syntax = activity;
        }
        stats.substitution_absence_hits = self
            .absent_in_application_results
            .as_ref()
            .map_or(0, |cache| cache.hits);
        stats.beta_substitution_absence_hits = self
            .absent_in_beta_bodies
            .as_ref()
            .map_or(0, |cache| cache.hits);
        stats.substitution_absence_activity = self
            .absent_in_application_results
            .as_ref()
            .and_then(|cache| cache.activity)
            .unwrap_or_default();
        stats.beta_substitution_absence_activity = self
            .absent_in_beta_bodies
            .as_ref()
            .and_then(|cache| cache.activity)
            .unwrap_or_default();
        if self.use_proof_let_definitions {
            stats.proof_let_retry_steps = self.checking_steps_used();
        }
        if self.retrying_composed_proof {
            stats.composed_proof_retry_steps = self.checking_steps_used();
        }
        if let Some(keys) = &self.judgment_key_search.activity {
            stats.conversion_keys = keys[JudgmentKind::Conversion as usize];
            stats.checking_keys = keys[JudgmentKind::Checking as usize];
            if let Some(memo) = &self.canonical_judgments {
                // Both kinds of judgment share one table.
                let (nodes, limit) = memo.shape_nodes();
                stats.conversion_keys.composed_nodes = nodes;
                let (entries, application_limit, sweeps) = memo.application_memo_stats();
                stats.conversion_keys.composed_peak_application_entries = entries;
                stats.conversion_keys.composed_application_limit_at_peak = application_limit;
                stats.conversion_keys.composed_application_memo_sweeps = sweeps;
                stats.conversion_keys.composed_peak_shape_nodes = nodes;
                stats.conversion_keys.composed_shape_node_limit_at_peak = limit;
                (
                    stats.conversion_keys.composed_peak_shape_slots,
                    stats.conversion_keys.composed_shape_slot_limit_at_peak,
                ) = memo.shape_slots();
                stats.conversion_keys.composed_entries =
                    memo.judgment_count(JudgmentKind::Conversion);
                stats.checking_keys.composed_entries = memo.judgment_count(JudgmentKind::Checking);
                stats.conversion_keys.composed_entry_limit_at_peak =
                    memo.entry_limit(JudgmentKind::Conversion);
                stats.checking_keys.composed_entry_limit_at_peak =
                    memo.entry_limit(JudgmentKind::Checking);
                if let Some((entries, hits, evictions)) = memo.recent_checking_stats() {
                    stats.checking_keys.composed_recent_entries = entries;
                    stats.checking_keys.composed_recent_hits = hits;
                    stats.checking_keys.composed_recent_evictions = evictions;
                }
            }
        }
        Some(stats)
    }

    fn record_cache_hit(&mut self, kind: CacheKind, structural: bool) {
        if let Some(tracker) = &mut self.cache_stats {
            tracker.hit(kind, structural);
        }
    }

    fn record_cache_miss<'a>(
        &mut self,
        kind: CacheKind,
        steps: usize,
        successful: bool,
        scope: Option<&'a Arc<u8>>,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        if let Some(tracker) = &mut self.cache_stats {
            tracker.miss(kind, steps, successful, scope, operands);
        }
    }

    fn conversion_probe_start(&self) -> Option<usize> {
        self.cache_stats
            .as_ref()
            .map(|tracker| tracker.conversion_probe_steps())
    }

    fn record_conversion_probe(
        &mut self,
        started: Option<usize>,
        select: impl FnOnce(&mut LeanConversionProbes) -> &mut LeanConversionProbeStats,
        steps: usize,
        success: bool,
    ) {
        if let Some((tracker, started)) = self.cache_stats.as_mut().zip(started) {
            tracker.conversion_probe_finished(started, select, steps, success);
        }
    }

    fn tick(&mut self) -> KResult<()> {
        self.remaining = self.remaining.checked_sub(1).ok_or(CHECKING_STEP_LIMIT)?;
        Ok(())
    }
    pub fn whnf(&mut self, term: &Expr) -> KResult<Expr> {
        self.whnf_in(term, &mut KernelContext::new())
    }
    pub(super) fn whnf_in(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Expr> {
        self.whnf_from(term, context, LeanNormalizationCall::Other)
    }

    fn whnf_from(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        call: LeanNormalizationCall,
    ) -> KResult<Expr> {
        self.whnf_from_prefix(term, context, call, false)
    }

    fn whnf_from_prefix(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        call: LeanNormalizationCall,
        non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let Some(depth) = self.whnf_depth.checked_sub(1) else {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.cache_stats {
                tracker.normalization_depth_exhausted(steps, context, term, call);
            }
            return Err(WHNF_DEPTH_LIMIT.into());
        };
        self.whnf_depth = depth;
        let result = self.whnf_cached(term, context, non_neutral_spine);
        self.whnf_depth += 1;
        if matches!(call, LeanNormalizationCall::FixGuard { .. })
            && result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT)
        {
            self.structural_guard_depth_failures += 1;
        }
        if let Some(tracker) = &mut self.cache_stats
            && tracker.normalization_depth_pending(self.whnf_depth)
        {
            let steps = self.checking_budget - self.reserved_steps - self.remaining;
            let failed = result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT);
            tracker.normalization_depth_returned(
                self.whnf_depth,
                steps,
                failed,
                context,
                term,
                call,
            );
        }
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Normalize(call), context, &[term]);
        }
        result
    }

    fn whnf_cached(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let Expr::Apply(function, argument) = term else {
            return self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        };
        // The comparison probe may stop above a real weak head. Do not
        // publish that intermediate term to the normalization caches.
        if self.lean_structures.is_none()
            || self.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing
        {
            return self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        }

        let key = (
            Arc::as_ptr(function) as usize,
            Arc::as_ptr(argument) as usize,
            context.let_scope,
        );
        if let Some(cached) = self.normalized_applications.get(&key)
            && cached.judgment_scope.as_ref().is_none_or(|scope| {
                context
                    .judgment_scope
                    .as_ref()
                    .is_some_and(|current| Arc::ptr_eq(scope, current))
            })
        {
            let whnf = cached.whnf.clone();
            self.whnf_used_conversion |= cached.used_conversion;
            if cached.judgment_scope.is_some()
                && let Some(tracker) = &mut self.cache_stats
            {
                tracker.stats.scoped_normalization_hits += 1;
            }
            self.tick()?;
            self.record_cache_hit(CacheKind::Normalization, false);
            return Ok(whnf);
        }

        let shape = self.shaped_conversions.prepare_whnf(term);
        if let Some(tracker) = &mut self.cache_stats
            && let Some(shape) = &shape
        {
            tracker.stats.normalization_storage.shape_lookup_rejections +=
                usize::from(shape.rejected_encoding());
            tracker.stats.normalization_storage.shape_lookup_misses +=
                usize::from(shape.missed_shape());
        }
        if let Some(shape) = &shape
            && let Some((result, used_conversion)) = self.shaped_conversions.normalized(
                shape,
                context.judgment_scope.as_ref(),
                context.let_scope,
            )
        {
            let whnf = result.clone();
            self.whnf_used_conversion |= used_conversion;
            self.tick()?;
            self.record_cache_hit(CacheKind::Normalization, true);
            return Ok(whnf);
        }

        let initial = self.remaining;
        let outer_used_conversion = std::mem::take(&mut self.whnf_used_conversion);
        let outer_normalization = self
            .cache_stats
            .as_mut()
            .map(|tracker| tracker.begin_normalization_miss());
        let result = self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        let used_conversion = self.whnf_used_conversion;
        self.whnf_used_conversion |= outer_used_conversion;
        let cost = initial - self.remaining;
        if let Some((tracker, enclosing_steps)) = self.cache_stats.as_mut().zip(outer_normalization)
        {
            tracker.normalization_miss(
                cost,
                enclosing_steps,
                result.is_ok(),
                context,
                term,
                || {
                    Some(
                        shape
                            .as_ref()
                            .and_then(|query| query.node())
                            .map_or(MissOperands::Application([function, argument]), |node| {
                                MissOperands::Shapes([node, 0])
                            }),
                    )
                },
            );
        }
        let whnf = result?;
        let shareable = cost >= 12
            && match application_head(&whnf) {
                // Conversion can inspect the types of free variables. A head
                // computed without conversion depends only on the expression.
                Expr::Sort(_) | Expr::LeanNat(..) | Expr::Global(_, _, _, None) => {
                    !used_conversion || (cost >= 32 && is_small_closed_term(term))
                }
                Expr::Var(_) | Expr::LeanProject(..) => !used_conversion,
                _ => false,
            };
        // Expensive results excluded from the ordinary application cache can
        // still be reused under the exact same local types and values.
        let scope = if self.scoped_normalization_admission && !shareable && cost >= 128 {
            context.judgment_scope.clone()
        } else {
            None
        };
        if (shareable || scope.is_some()) && !self.normalized_applications.contains_key(&key) {
            if self.normalized_applications.len() == self.normalized_application_capacity {
                let oldest = self
                    .application_order
                    .pop_front()
                    .expect("full application cache");
                self.normalized_applications.remove(&oldest);
                if let Some(tracker) = &mut self.cache_stats {
                    tracker.stats.normalization_storage.application_evictions += 1;
                }
            }
            self.application_order.push_back(key);
            self.normalized_applications.insert(
                key,
                CachedApplication {
                    _children: [function.clone(), argument.clone()],
                    whnf: whnf.clone(),
                    used_conversion: scope.is_some() && used_conversion,
                    judgment_scope: scope,
                },
            );
        }
        if cost >= 128
            && let Some(shape) = shape
        {
            self.shaped_conversions.remember_whnf(
                shape,
                term,
                &mut context.judgment_scope,
                context.let_scope,
                whnf.clone(),
                used_conversion,
            );
        }
        Ok(whnf)
    }

    pub(super) fn set_lean_universe_cache(&mut self, cache: Arc<Mutex<LeanUniverseCache>>) {
        self.specialized_universes = cache;
    }

    fn specialize_lean_instance(&mut self, body: &Arc<UniverseInstance>) -> KResult<Arc<Expr>> {
        let key = LeanUniverseKey::new(body);
        {
            let cache = self
                .specialized_universes
                .lock()
                .expect("Lean universe cache");
            let cached = cache.entries.get(&key);
            if let Some(tracker) = &mut self.cache_stats {
                let stats = &mut tracker.stats.universe_specialization;
                stats.identity_lookups += usize::from(matches!(key, LeanUniverseKey::Instance(_)));
                stats.hits += usize::from(cached.is_some());
                stats.misses += usize::from(cached.is_none());
                stats.observe_cache(cache.entries.len(), cache.visits);
            }
            if let Some(cached) = cached {
                return Ok(cached.value.clone());
            }
        }
        let before = self.remaining;
        let value = body
            .template
            .instantiate_lean_with(&body.levels, &mut |depth| {
                // Delayed instances can contain a deep, shared transparent body
                // that replay has already checked.
                if depth >= MAX_CHECKED_LEAN_TERM_DEPTH {
                    return Err(WHNF_DEPTH_LIMIT.into());
                }
                self.tick()
            });
        let visits = before - self.remaining;
        if let Some(tracker) = &mut self.cache_stats {
            let stats = &mut tracker.stats.universe_specialization;
            stats.instantiation_steps += visits;
            stats.instantiation_failures += usize::from(value.is_err());
        }
        let value = Arc::new(value?);
        let mut cache = self
            .specialized_universes
            .lock()
            .expect("Lean universe cache");
        let value = cache.remember(key, body, value, visits);
        if let Some(tracker) = &mut self.cache_stats {
            tracker
                .stats
                .universe_specialization
                .observe_cache(cache.entries.len(), cache.visits);
        }
        Ok(value)
    }

    // A raw opaque global or an undefined local cannot take a head step.
    // Inspect the spine once without rebuilding all of its left prefixes.
    fn neutral_whnf_spine(&mut self, mut head: &Expr, context: &KernelContext) -> NeutralSpine {
        let mut width = 0;
        while let Expr::Apply(function, _) = head {
            width += 1;
            if width > self.whnf_depth || width > self.remaining {
                #[cfg(test)]
                {
                    self.neutral_spine_visits += width;
                }
                return NeutralSpine::Inconclusive;
            }
            head = function;
        }
        #[cfg(test)]
        {
            self.neutral_spine_visits += width;
        }
        if width < 8 {
            return NeutralSpine::Inconclusive;
        }
        match head {
            Expr::Global(_, _, _, None) => NeutralSpine::Neutral(width),
            Expr::Var(id) if !context.local_definitions.contains_key(id) => {
                NeutralSpine::Neutral(width)
            }
            _ => NeutralSpine::NeedsNormalization,
        }
    }

    fn whnf_step_or_guard(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        suspend_fix: Option<&mut bool>,
        mut non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let mut current = Cow::Borrowed(term);
        loop {
            let known_prefix = std::mem::take(&mut non_neutral_spine);
            let mut term = current.as_ref();
            self.tick()?;
            while let Expr::Global(_, _, _, Some(body)) = term {
                self.tick()?;
                term = body;
            }
            if self.closed_boolean_evaluation.is_some()
                && let Some(value) = self.evaluate_closed_boolean_program(term)
            {
                return Ok(value);
            }
            if self.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing {
                if let Some((operation, left, right)) = self.projected_natural_call(term, true) {
                    return self.symbolic_natural_application(operation, left, right, context);
                }
            } else if self.projected_natural_operations.is_some()
                && let Some(value) = self.compute_projected_natural_value(term, context)?
            {
                return Ok(value);
            }
            let mut normalized_major = None;
            if self.reduce_two_branch_recursors
                && let Some(recursor) = TwoBranchRecursor::from_application(term)
            {
                // Even when the motive is discarded, validate the delayed
                // universe substitution as the ordinary head reduction does.
                if let Expr::LeanUniverseInstance(instance) = recursor.body {
                    self.specialize_lean_instance(instance)?;
                }
                let major = self.whnf_from(
                    recursor.major,
                    context,
                    LeanNormalizationCall::EliminatorMajor,
                )?;
                if let Some((branch, field)) = recursor.select(&major) {
                    if let Some(field) = field {
                        let applied = Expr::Apply(branch.clone(), field.clone());
                        return self.whnf_from(
                            &applied,
                            context,
                            LeanNormalizationCall::EliminatorBranch,
                        );
                    }
                    return self.whnf_from(
                        branch,
                        context,
                        LeanNormalizationCall::EliminatorBranch,
                    );
                }
                // An unresolved major still uses ordinary β/ι reduction.
                // Reuse its WHNF in the same context rather than repeating it.
                normalized_major = Some(Arc::new(major));
            }
            return match term {
                Expr::Var(id) if let Some(value) = context.local_definitions.get(id).cloned() => {
                    self.whnf_in(&value, context)
                }
                Expr::LeanUniverseInstance(body) => {
                    let instantiated = self.specialize_lean_instance(body)?;
                    self.whnf_in(&instantiated, context)
                }
                Expr::Project(t, i) => {
                    let t =
                        self.whnf_from(t, context, LeanNormalizationCall::ProjectionReceiver)?;
                    if let Expr::Tuple(ts) = &t {
                        self.whnf_in(ts.get(*i).ok_or("tuple projection out of bounds")?, context)
                    } else {
                        Ok(Expr::Project(Box::new(t), *i))
                    }
                }
                // Proof-only projections support elimination into Prop. Leave
                // them opaque during reduction, even before inference runs.
                Expr::LeanProject(_, _, info) if info.proof_only => Ok(term.clone()),
                Expr::LeanProject(t, field, info) => {
                    let t =
                        self.whnf_from(t, context, LeanNormalizationCall::ProjectionReceiver)?;
                    let (head, args) = spine(&t);
                    if matches!(head, Expr::Global(name, _, _, None) if *name == info.constructor)
                        && args.len() == info.parameters + info.fields
                        && *field < info.fields
                    {
                        return self.whnf_in(args[info.parameters + field], context);
                    }
                    Ok(Expr::LeanProject(Box::new(t), *field, info.clone()))
                }
                Expr::Eliminate(e) => {
                    let scrutinee = self.whnf_from(
                        &e.scrutinee,
                        context,
                        LeanNormalizationCall::EliminatorMajor,
                    )?;
                    let (head, args) = spine(&scrutinee);
                    let expanded;
                    let (head, args) = if let Expr::LeanNat(digits, info) = &scrutinee {
                        expanded = natural_constructor(digits, info);
                        spine(&expanded)
                    } else {
                        (head, args)
                    };
                    if let Expr::Global(name, _, _, None) = head
                        && let Some(index) = e.constructors.iter().position(|(n, _)| n == name)
                    {
                        let mut branch = e
                            .branches
                            .get(index)
                            .ok_or("missing elimination branch")?
                            .clone();
                        for arg in args.iter().skip(e.parameters) {
                            branch = apply(branch, (*arg).clone());
                        }
                        if self.lean_structures.is_some() {
                            // Selection has finished. Keep normalizing its
                            // head in the current frame just as after beta.
                            current = Cow::Owned(branch);
                            continue;
                        }
                        return self.whnf_from(
                            &branch,
                            context,
                            LeanNormalizationCall::EliminatorBranch,
                        );
                    }
                    if let Some(branch) = self.lean_structure_branch(e, &scrutinee) {
                        current = Cow::Owned(branch);
                        continue;
                    }
                    // Matching indices make the major premise convertible to
                    // the fieldless constructor by proof irrelevance.
                    if let Some(pairs) = &e.lean_k {
                        let mut matches = true;
                        for (constructor_index, major_index) in pairs {
                            if !self.equal_in(constructor_index, major_index, context)? {
                                matches = false;
                                break;
                            }
                        }
                        if matches {
                            let [branch] = e.branches.as_slice() else {
                                return Err("invalid Lean K elimination branch".into());
                            };
                            current = Cow::Owned(branch.clone());
                            continue;
                        }
                    }
                    let mut e = (**e).clone();
                    e.scrutinee = Box::new(scrutinee);
                    Ok(Expr::Eliminate(Box::new(e)))
                }
                Expr::Let(v, _, value, body) => {
                    let reduced = self.substitute_for_reduction(body, *v, value);
                    self.whnf_in(&reduced, context)
                }
                Expr::Apply(f, a) => {
                    let a = normalized_major.as_ref().unwrap_or(a);
                    let non_neutral_prefix = if known_prefix {
                        // The left prefixes have the same head in this context.
                        true
                    } else if self.lean_structures.is_some()
                        && matches!(f.as_ref(), Expr::Apply(..))
                    {
                        match self.neutral_whnf_spine(term, context) {
                            NeutralSpine::Neutral(width) => {
                                // The initial visit was charged above. Each left
                                // edge replaces one ordinary nested WHNF visit.
                                self.remaining -= width;
                                return Ok(term.clone());
                            }
                            NeutralSpine::NeedsNormalization => true,
                            NeutralSpine::Inconclusive => false,
                        }
                    } else {
                        false
                    };
                    let f = self.whnf_from_prefix(
                        f,
                        context,
                        LeanNormalizationCall::ApplicationFunction,
                        non_neutral_prefix,
                    )?;
                    if let Expr::Lambda(v, _, body) = f {
                        // Continue head reduction in the same frame after beta.
                        current = Cow::Owned(match &mut self.absent_in_beta_bodies {
                            Some(absent) => {
                                absent.substitute(body, v, a, self.batch_reduction_captures)
                            }
                            None => Substitution::<false>::new_shared(v, a, false, None)
                                .batch_captures(self.batch_reduction_captures)
                                .run(&body)
                                .unwrap_or_else(|| body.as_ref().clone()),
                        });
                        continue;
                    } else {
                        let app = Expr::Apply(Arc::new(f), a.clone());
                        let (head, args) = spine(&app);
                        if let Expr::LeanNatOperation(info) = head
                            && let [left, right] = args.as_slice()
                        {
                            if self.symbolic_natural_comparison
                                == SymbolicNaturalComparison::Reducing
                                && matches!(
                                    info.function,
                                    NaturalFunction::Add
                                        | NaturalFunction::Subtract
                                        | NaturalFunction::Multiply
                                )
                            {
                                return self.symbolic_natural_application(
                                    info.clone(),
                                    left,
                                    right,
                                    context,
                                );
                            }
                            if info.function == NaturalFunction::ReduceBody {
                                if let Some(value) =
                                    self.evaluate_natural_program(left, right, info, context)
                                {
                                    return Ok(value);
                                }
                            } else if let Some(value) =
                                self.compute_natural_values(left, right, info, context)?
                            {
                                self.record_natural_computation(info.function);
                                return Ok(value);
                            }
                            let ordinary = apply(
                                apply(info.body.as_ref().clone(), (*left).clone()),
                                (*right).clone(),
                            );
                            return self.whnf_in(&ordinary, context);
                        }
                        if let Expr::LeanQuotElim(kind, constructor, _, _) = head {
                            let minor_major = match (kind, args.as_slice()) {
                                (QuotientElimination::Lift, [_, _, _, minor, _, major])
                                | (QuotientElimination::Induction, [_, _, _, minor, major]) => {
                                    Some((*minor, *major))
                                }
                                _ => None,
                            };
                            if let Some((minor, major)) = minor_major {
                                let major = self.whnf_in(major, context)?;
                                let (head, fields) = spine(&major);
                                if matches!(head, Expr::Global(name, _, _, None) if name == &**constructor)
                                    && let [_, _, representative] = fields.as_slice()
                                {
                                    return self.whnf_in(
                                        &apply(minor.clone(), (*representative).clone()),
                                        context,
                                    );
                                }
                            }
                        }
                        if let Expr::LeanNestedRec(group, member, level) = head
                            && let Some(reduced) =
                                self.reduce_nested(group, *member, level, &args, context)?
                        {
                            return self.whnf_in(&reduced, context);
                        }
                        if let Expr::Fix(..) = head {
                            if let Some(suspend) = suspend_fix {
                                *suspend = true;
                                return Ok(app);
                            }
                            let reduced = self.whnf_inner_fix(&app, head, args, context)?;
                            return Ok(reduced.unwrap_or(app));
                        }
                        Ok(app)
                    }
                }
                _ => Ok(term.clone()),
            };
        }
    }
    fn whnf_inner_fix(
        &mut self,
        application: &Expr,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        if self.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing {
            return self.unfold_inner_fix(head, args, context);
        }
        if let FixNormalization::Pending { lookup_only } = self.fix_normalization
            && self.checking_steps_used() >= FIX_NORMALIZATION_START_STEPS
        {
            let mut cache = ShapeConversions::with_node_limit(FIX_NORMALIZATION_SHAPES);
            if lookup_only {
                cache.enable_lookup_only_normalization();
            }
            self.fix_normalization = FixNormalization::Active(Box::new(cache));
        }
        let FixNormalization::Active(cache) = &mut self.fix_normalization else {
            return self.unfold_inner_fix(head, args, context);
        };
        // This is the exact application after its function exposed a Fix.
        // The outer application cache saw the original function expression.
        let query = cache.prepare_whnf(application);
        if let Some(stats) = &mut self.cache_stats {
            stats.stats.fix_normalization_queries += 1;
        }
        if let Some(query) = &query
            && let Some((value, used_conversion)) =
                cache.normalized(query, context.judgment_scope.as_ref(), context.let_scope)
        {
            let value = value.clone();
            self.tick()?;
            self.whnf_used_conversion |= used_conversion;
            if let Some(stats) = &mut self.cache_stats {
                stats.stats.fix_normalization_hits += 1;
            }
            return Ok(Some(value));
        }

        let initial = self.remaining;
        let enclosing_conversion = std::mem::take(&mut self.whnf_used_conversion);
        let result = self.unfold_inner_fix(head, args, context);
        let used_conversion = self.whnf_used_conversion;
        self.whnf_used_conversion |= enclosing_conversion;
        if let Ok(Some(value)) = &result
            && initial - self.remaining >= 128
            && let Some(query) = query
            && let FixNormalization::Active(cache) = &mut self.fix_normalization
        {
            cache.remember_whnf(
                query,
                application,
                &mut context.judgment_scope,
                context.let_scope,
                value.clone(),
                used_conversion,
            );
        }
        result
    }

    fn unfold_inner_fix(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Expr::Fix(binder, _, body) = head else {
            unreachable!("structural application has a fixpoint head");
        };
        let index = self.checked_structural_index(*binder, body)?;
        let Some(argument) = args.get(index) else {
            return Ok(None);
        };
        let argument = if self.iterate_lean_structural_guards {
            self.whnf_structural_guard(argument, context)?
        } else {
            self.whnf_from(
                argument,
                context,
                LeanNormalizationCall::FixGuard {
                    binder: *binder,
                    argument: index,
                },
            )?
        };
        self.unfold_with_guard(head, args, index, argument, context)
    }

    // Only the chain of structural guard calls moves to the worklist.
    // Other recursive normalization still uses the normal depth budget.
    fn whnf_structural_guard(
        &mut self,
        argument: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.whnf_depth = self.whnf_depth.checked_sub(1).ok_or(WHNF_DEPTH_LIMIT)?;
        let result = self.whnf_structural_guard_chain(argument, context);
        self.whnf_depth += 1;
        result
    }

    fn whnf_structural_guard_chain(
        &mut self,
        argument: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        const MAX_PENDING_GUARDS: usize = 8_192;
        let mut pending = Vec::new();
        let mut suspend = false;
        let mut head = self.whnf_step_or_guard(argument, context, Some(&mut suspend), false)?;
        while suspend {
            let (fix, args) = spine(&head);
            let Expr::Fix(binder, _, body) = fix else {
                unreachable!("suspended a fixpoint application");
            };
            let index = self.checked_structural_index(*binder, body)?;
            let Some(guard) = args.get(index) else {
                break;
            };
            let guard = (*guard).clone();
            if pending.len() == MAX_PENDING_GUARDS {
                return Err(WHNF_DEPTH_LIMIT.into());
            }
            pending.push((head, index));
            suspend = false;
            head = self.whnf_step_or_guard(&guard, context, Some(&mut suspend), false)?;
        }

        while let Some((application, index)) = pending.pop() {
            let (fix, args) = spine(&application);
            head = self
                .unfold_with_guard(fix, args, index, head, context)?
                .unwrap_or(application);
        }
        Ok(head)
    }

    fn unfold_with_guard(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        index: usize,
        argument: Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Expr::Fix(_, _, body) = head else {
            unreachable!("structural application has a fixpoint head");
        };
        if !self.can_unfold_fix(index, body, &argument) {
            return Ok(None);
        }
        let mut value = self.substitute_fix(head, self.batch_reduction_captures);
        for (position, parameter) in args.into_iter().enumerate() {
            let parameter = if position == index {
                argument.clone()
            } else {
                parameter.clone()
            };
            value = apply(value, parameter);
        }
        self.whnf_from(&value, context, LeanNormalizationCall::UnfoldedFix)
            .map(Some)
    }

    fn substitute_fix(&mut self, head: &Expr, batch_captures: bool) -> Expr {
        let Expr::Fix(variable, ty, body) = head else {
            unreachable!("structural unfolding starts at a fixpoint");
        };
        let variable = *variable;
        let ordinary = || {
            Substitution::<false>::new(variable, head, false, None)
                .batch_captures(batch_captures)
                .run(body)
                .unwrap_or_else(|| body.as_ref().clone())
        };
        let Some(cache) = &mut self.fix_substitutions else {
            return ordinary();
        };
        let key = (variable, Arc::as_ptr(ty), Arc::as_ptr(body), batch_captures);
        if let Some(saved) = cache.entries.get(&key) {
            if let Some((result, visits)) = &saved.result {
                if let Some(tracker) = &mut self.cache_stats {
                    tracker.stats.fix_substitution_hits += 1;
                    tracker.stats.fix_substitution_skipped_visits = tracker
                        .stats
                        .fix_substitution_skipped_visits
                        .saturating_add(*visits);
                }
                return result.clone();
            }
            return ordinary();
        }
        if cache.entries.len() == 32 {
            return ordinary();
        }

        // Count actual substitution visits, with no absence-cache behavior.
        let mut substitution =
            Substitution::<true>::new(variable, head, false, None).batch_captures(batch_captures);
        let result = substitution
            .run(body)
            .unwrap_or_else(|| body.as_ref().clone());
        // The existing bounded scan walks at most 4096 syntax nodes. Record a
        // negative entry for outsize results to avoid repeating this scan.
        let saved = variable_candidates(&result)
            .is_some()
            .then(|| (result.clone(), substitution.visits));
        if let Some(tracker) = &mut self.cache_stats {
            tracker.stats.fix_substitution_admitted += usize::from(saved.is_some());
            tracker.stats.fix_substitution_oversize += usize::from(saved.is_none());
        }
        cache.entries.insert(
            key,
            FixSubstitution {
                _type: Arc::downgrade(ty),
                _body: Arc::downgrade(body),
                result: saved,
            },
        );
        result
    }

    fn substitute_for_reduction(&self, term: &Expr, variable: u64, value: &Expr) -> Expr {
        self.substitute_with_capture_footprints(
            term,
            variable,
            value,
            self.batch_reduction_captures,
        )
    }

    fn substitute_with_capture_footprints(
        &self,
        term: &Expr,
        variable: u64,
        value: &Expr,
        batch: bool,
    ) -> Expr {
        let mut substitution =
            Substitution::<false>::new(variable, value, false, None).batch_captures(batch);
        substitution.capture_footprints = self
            .absent_in_beta_bodies
            .as_ref()
            .map(|cache| &cache.capture_footprints);
        substitution.run(term).unwrap_or_else(|| term.clone())
    }

    fn checked_structural_index(&mut self, binder: u64, body: &Arc<Expr>) -> KResult<usize> {
        const CAPACITY: usize = 1024;
        let key = (binder, Arc::as_ptr(body));
        if let Some((_, index)) = self.fix_indices.get(&key) {
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.structural_guard_reuses += 1;
            }
            return Ok(*index);
        }
        if let Some(tracker) = &mut self.cache_stats {
            tracker.stats.structural_guard_checks += 1;
        }
        let index = structural_index(binder, body)?;
        if self.fix_indices.len() < CAPACITY {
            // Retain the allocation identity if the body is later dropped.
            // The guard only depends on the binder and the immutable body.
            self.fix_indices.insert(key, (Arc::downgrade(body), index));
        }
        Ok(index)
    }

    fn can_unfold_fix(&self, index: usize, mut body: &Expr, major: &Expr) -> bool {
        let head = application_head(major);
        if !matches!(head, Expr::Global(_, _, _, None) | Expr::LeanNat(..)) {
            return false;
        }
        if self.lean_structures.is_none() {
            return true;
        }

        // A replay-derived recursor can compute only on a constructor of its
        // major premise. Opaque proofs can be convertible to neutral proofs,
        // so unfolding just because an opaque head is a global is too eager.
        let mut binder = None;
        let mut position = 0;
        while let Expr::Lambda(id, _, rest) = body {
            if position == index {
                binder = Some(*id);
            }
            position += 1;
            body = rest;
        }
        let Expr::Eliminate(elimination) = body else {
            return true;
        };
        if !matches!(elimination.scrutinee.as_ref(), Expr::Var(id) if Some(*id) == binder) {
            return true;
        }
        match head {
            Expr::Global(name, _, _, None) => elimination
                .constructors
                .iter()
                .any(|(ctor, _)| ctor == name),
            Expr::LeanNat(_, info) => {
                matches!((&info.family, elimination.family.as_ref()),
                    (Expr::Global(name, _, _, _), Expr::Global(family, _, _, _)) if name == family)
            }
            _ => unreachable!("possible constructor head"),
        }
    }

    fn lean_structure_branch(&self, elimination: &Elimination, scrutinee: &Expr) -> Option<Expr> {
        let [(constructor, _)] = elimination.constructors.as_slice() else {
            return None;
        };
        let [branch] = elimination.branches.as_slice() else {
            return None;
        };
        let Expr::Global(family, levels, _, None) = elimination.family.as_ref() else {
            return None;
        };
        let info = self.lean_structures.as_ref()?.get(constructor)?;
        if info.family != *family
            || info.universes.len() != levels.len()
            || info.parameters != elimination.parameters
        {
            return None;
        }

        // A checked data structure is definitionally equal to its constructor
        // applied to the projections, even when the scrutinee is neutral.
        Some((0..info.fields).fold(branch.clone(), |branch, index| {
            apply(
                branch,
                Expr::LeanProject(Box::new(scrutinee.clone()), index, info.clone()),
            )
        }))
    }

    fn evaluate_closed_boolean_program(&mut self, term: &Expr) -> Option<Expr> {
        let evaluation = self.closed_boolean_evaluation.as_ref()?;
        if self.remaining < 32
            || !ClosedBooleanProgram::is_decision_application(term, &evaluation.program.decision)
        {
            return None;
        }
        let allowance = evaluation
            .remaining
            .min(ClosedBooleanEvaluation::MAX_CALL_STEPS);
        if allowance == 0 {
            return None;
        }

        // The closure evaluator neither consults the local context nor
        // caches a partial result. A forced free variable leaves this probe
        // incomplete and ordinary weak-head normalization can continue.
        let constructors = evaluation.program.constructors.clone();
        let previous = std::mem::replace(&mut self.remaining, allowance);
        let value = natural_reduction::boolean_value(self, term, &constructors);
        let spent = allowance - self.remaining;
        self.remaining = previous;
        self.closed_boolean_evaluation
            .as_mut()
            .expect("active Boolean evaluation")
            .remaining -= spent;
        self.tick().ok()?;
        value
    }

    fn evaluate_natural_program(
        &mut self,
        left: &Expr,
        right: &Expr,
        info: &Arc<NaturalOperation>,
        context: &mut KernelContext,
    ) -> Option<Expr> {
        // Close the operands using ordinary normalization. Only the checked
        // program and these numerals go into the closure evaluator.
        let operand_budget = (self.remaining / 8).min(1024);
        let reserved = self.reserve_checking_steps(operand_budget);
        let operands = (|| {
            let left = self.natural_digits(left, &info.naturals, context).ok()??;
            let right = self.natural_digits(right, &info.naturals, context).ok()??;
            Some((left, right))
        })();
        self.release_checking_steps(reserved);
        let (left, right) = operands?;
        let inputs = (left, right);
        let results = info.closed_results.get_or_init(Mutex::default);
        let cached = results
            .lock()
            .expect("natural program results")
            .values
            .get(&inputs)
            .cloned();
        if let Some(digits) = cached {
            self.tick().ok()?;
            self.natural_programs.hits += 1;
            return Some(Expr::LeanNat(digits, info.naturals.clone()));
        }

        // Explicit replay budgets still bound all transitions. Under a
        // default budget, use a separate finite allowance for this evaluator,
        // which counts variable and application transitions as well as reductions.
        let ordinary_fuel = self.remaining.saturating_sub(1024);
        if ordinary_fuel == 0 {
            return None;
        }
        let allowance = self
            .natural_programs
            .remaining
            .unwrap_or(ordinary_fuel)
            .min(NaturalPrograms::MAX_CALL_FUEL);
        if allowance == 0 {
            return None;
        }
        let numeric = |digits: &Arc<str>| Expr::LeanNat(digits.clone(), info.naturals.clone());
        let term = apply(
            apply(info.body.as_ref().clone(), numeric(&inputs.0)),
            numeric(&inputs.1),
        );
        let previous = std::mem::replace(&mut self.remaining, allowance);
        let result = natural_reduction::natural_value(self, &term, info.naturals.clone());
        let used = allowance - self.remaining;
        self.remaining = previous;
        self.natural_programs.transitions += used;
        if let Some(pool) = &mut self.natural_programs.remaining {
            *pool -= used;
            self.tick().ok()?;
        } else {
            self.remaining -= used;
        }
        if let Some(Expr::LeanNat(digits, _)) = &result {
            results
                .lock()
                .expect("natural program results")
                .remember(inputs, digits.clone());
        }
        result
    }

    fn unfold_partial_natural_program(term: &Expr) -> Option<Expr> {
        let (head, argument) = match term {
            Expr::Apply(function, argument) => (function.as_ref(), Some(argument.as_ref())),
            head => (head, None),
        };
        let Expr::LeanNatOperation(info) = head else {
            return None;
        };
        if !matches!(
            info.function,
            NaturalFunction::ReduceBody | NaturalFunction::Divide | NaturalFunction::Remainder
        ) {
            return None;
        }
        let body = info.body.as_ref().clone();
        Some(match argument {
            Some(argument) => apply(body, argument.clone()),
            None => body,
        })
    }

    fn projected_natural_call<'a>(
        &self,
        term: &'a Expr,
        symbolic: bool,
    ) -> Option<(Arc<NaturalOperation>, &'a Expr, &'a Expr)> {
        let Expr::Apply(projected, outer) = term else {
            return None;
        };
        let Expr::LeanProject(receiver, field, projection) = projected.as_ref() else {
            return None;
        };
        let Expr::Apply(prefix, major) = receiver.as_ref() else {
            return None;
        };
        let family = if symbolic {
            None
        } else if let Expr::LeanNat(digits, family) = major.as_ref()
            && digits.len() >= 4
        {
            Some(family)
        } else {
            return None;
        };
        let pattern = self
            .projected_natural_operations
            .as_ref()?
            .iter()
            .find(|pattern| {
                family.is_none_or(|family| Arc::ptr_eq(family, &pattern.operation.naturals))
                    && pattern.matches(prefix, projection, *field)
            })?;
        Some(if pattern.major_is_left {
            (pattern.operation.clone(), major, outer)
        } else {
            (pattern.operation.clone(), outer, major)
        })
    }

    fn compute_projected_natural_value(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Some((operation, left, right)) = self.projected_natural_call(term, false) else {
            return Ok(None);
        };
        self.compute_natural_values(left, right, &operation, context)
    }

    fn symbolic_natural_application(
        &mut self,
        operation: Arc<NaturalOperation>,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        let left = self.whnf_in(left, context)?;
        let right = self.whnf_in(right, context)?;
        let right_digits =
            self.natural_digits_from_head(Cow::Borrowed(&right), &operation.naturals, context)?;
        // Lean replay verifies these two equations before registering the
        // operations. Keeping the other open applications also preserves
        // their defining body for ordinary reduction.
        if matches!(
            operation.function,
            NaturalFunction::Add | NaturalFunction::Subtract
        ) && right_digits.as_deref() == Some("0")
        {
            return Ok(left);
        }
        if let Some(right_digits) = right_digits
            && let Some(left_digits) =
                self.natural_digits_from_head(Cow::Borrowed(&left), &operation.naturals, context)?
            && let Some(value) = operation.compute(&left_digits, &right_digits)
        {
            return Ok(value);
        }
        Ok(apply(apply(Expr::LeanNatOperation(operation), left), right))
    }

    fn compare_symbolic_naturals(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        self.symbolic_natural_comparison = SymbolicNaturalComparison::Reducing;
        let normalized = self
            .whnf_in(a, context)
            .and_then(|a| Ok((a, self.whnf_in(b, context)?)));
        self.symbolic_natural_comparison = SymbolicNaturalComparison::Comparing;
        let (a, b) = normalized?;
        const SYNTAX_LIMIT: usize = 512;
        let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
        let identical = syntax.equal(&a, &b);
        self.remaining = self
            .remaining
            .checked_sub(SYNTAX_LIMIT - syntax.remaining)
            .ok_or(CHECKING_STEP_LIMIT)?;
        if identical {
            return Ok(true);
        }
        let (left, la) = spine(&a);
        let (right, ra) = spine(&b);
        if let (Expr::LeanNatOperation(left), Expr::LeanNatOperation(right), [a, b], [c, d]) =
            (left, right, la.as_slice(), ra.as_slice())
            && Arc::ptr_eq(left, right)
        {
            // Congruence of the same checked operation requires convertible
            // operands, even when all of the arguments are open.
            return Ok(self.equal_in(a, c, context)? && self.equal_in(b, d, context)?);
        }
        self.equal_in(&a, &b, context)
    }

    fn compute_natural_values(
        &mut self,
        left: &Expr,
        right: &Expr,
        info: &NaturalOperation,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        // Preserve fuel for ordinary reduction when an operand is open.
        const WIDE_COMPARISON_PROBE: usize = 16_384;
        let shared_operand = info.function == NaturalFunction::Equal && std::ptr::eq(left, right);
        let nested = self.in_natural_probe;
        let allowance = if nested {
            // An enclosing arithmetic probe already reserved the outside fuel.
            self.remaining
        } else {
            let cap = if shared_operand {
                WIDE_COMPARISON_PROBE
            } else {
                1024
            };
            (self.remaining / 8).min(cap)
        };
        if allowance == 0 {
            return Ok(None);
        }

        let mut left_digits = None;
        let mut reused_left = false;
        let mut compute = |kernel: &mut Self| -> KResult<Option<Expr>> {
            reused_left = left_digits.is_some();
            if !reused_left {
                left_digits = kernel.natural_digits(left, &info.naturals, context)?;
            }
            let Some(left) = left_digits.as_deref() else {
                return Ok(None);
            };
            if shared_operand {
                return Ok(info.compute(left, left));
            }
            if info.function == NaturalFunction::LessEqual && left == "0" {
                return Ok(info.booleans.as_ref().map(|(_, yes)| yes.clone()));
            }
            let Some(right) = kernel.natural_digits(right, &info.naturals, context)? else {
                return Ok(None);
            };
            Ok(info.compute(left, &right))
        };
        self.in_natural_probe = true;
        let result = self.with_limited_checking(allowance, &mut compute);
        let wider = (self.remaining / 8).min(WIDE_COMPARISON_PROBE);
        // The shorter probe ran out of fuel while recognizing a numeral.
        // Keep the same checked comparison and reuse a completed left operand.
        let result = if !nested
            && wider > allowance
            && self.natural_programs.remaining.is_some()
            && matches!(
                info.function,
                NaturalFunction::Equal | NaturalFunction::LessEqual
            )
            && result
                .as_ref()
                .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            let before = self.remaining;
            let result = self.with_limited_checking(wider, compute);
            let completed = matches!(&result, Ok(Some(_)));
            let steps = before - self.remaining;
            if completed {
                self.completed_natural_comparison_extension_steps += steps;
            }
            if let Some(tracker) = &mut self.cache_stats {
                tracker
                    .stats
                    .natural_comparisons
                    .record_extension(completed, reused_left, steps);
            }
            result
        } else {
            result
        };
        self.in_natural_probe = nested;
        match result {
            Err(error)
                if error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT
                    || error == CHECKING_STEP_LIMIT =>
            {
                Ok(None)
            }
            other => other,
        }
    }

    fn natural_digits(
        &mut self,
        term: &Expr,
        info: &NaturalNumbers,
        context: &mut KernelContext,
    ) -> KResult<Option<Arc<str>>> {
        let head = self.whnf_from(term, context, LeanNormalizationCall::NaturalOperand)?;
        self.natural_digits_from_head(Cow::Owned(head), info, context)
    }

    fn natural_digits_from_head(
        &mut self,
        mut term: Cow<'_, Expr>,
        info: &NaturalNumbers,
        context: &mut KernelContext,
    ) -> KResult<Option<Arc<str>>> {
        let mut offset = 0;
        loop {
            if let Expr::LeanNat(digits, _) = term.as_ref() {
                return Ok(Some(decimal_offset(digits, offset)));
            }
            if !is_natural_constructor(&term, info) {
                return Ok(None);
            }
            let (_, args) = spine(&term);
            let [predecessor] = args.as_slice() else {
                return Ok(Some(offset.to_string().into()));
            };
            offset += 1;
            term = Cow::Owned(self.whnf_from(
                predecessor,
                context,
                LeanNormalizationCall::NaturalOperand,
            )?);
        }
    }

    fn compare_natural_constructor_spine(
        &mut self,
        literal: &str,
        naturals: &NaturalNumbers,
        constructor: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<bool>> {
        // This is a shortcut for a numeral represented by many successors.
        // Leave enough fuel for the ordinary comparison if the tail is open.
        let allowance = (self.remaining / 8).min(65_536);
        let reserved = self.reserve_checking_steps(allowance);
        let result = self.natural_digits_from_head(Cow::Borrowed(constructor), naturals, context);
        self.release_checking_steps(reserved);
        match result {
            Ok(digits) => Ok(digits.map(|digits| digits.as_ref() == literal)),
            Err(error)
                if matches!(
                    error.as_str(),
                    WHNF_DEPTH_LIMIT | CONVERSION_DEPTH_LIMIT | CHECKING_STEP_LIMIT
                ) =>
            {
                Ok(None)
            }
            Err(error) => Err(error),
        }
    }

    fn reduce_nested(
        &mut self,
        group: &Arc<NestedRecursors>,
        member: usize,
        level: &Level,
        args: &[&Expr],
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Some(major) = args.get(group.prefix_arity) else {
            return Ok(None);
        };
        let major = self.whnf_in(major, context)?;
        let (head, fields) = spine(&major);
        let Expr::Global(name, _, _, None) = head else {
            return Ok(None);
        };
        let member = group
            .members
            .get(member)
            .ok_or("invalid nested recursor member")?;
        let Some(rule) = member.constructors.iter().find(|rule| &rule.name == name) else {
            return Ok(None);
        };
        if fields.len() != rule.parameters + rule.fields {
            return Ok(None);
        }
        let fields = &fields[rule.parameters..];
        let mut body = args[rule.minor].clone();
        for field in fields {
            body = apply(body, (*field).clone());
        }
        // The only recursive calls in the derived rules use constructor
        // fields. Their target member is fixed by the field's checked type.
        for &(field, target) in &rule.recursive_fields {
            let mut recurrence = Expr::LeanNestedRec(group.clone(), target, level.clone());
            for argument in &args[..group.prefix_arity] {
                recurrence = apply(recurrence, (*argument).clone());
            }
            body = apply(body, apply(recurrence, fields[field].clone()));
        }
        for argument in &args[group.prefix_arity + 1..] {
            body = apply(body, (*argument).clone());
        }
        Ok(Some(body))
    }

    pub fn equal(&mut self, a: &Expr, b: &Expr) -> KResult<bool> {
        self.equal_in(a, b, &mut KernelContext::new())
    }
    pub(super) fn equal_in(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        self.whnf_used_conversion = true;
        let Some(depth) = self.conversion_depth.checked_sub(1) else {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.cache_stats {
                tracker.conversion_depth_exhausted(
                    self.comparing_applications,
                    steps,
                    context,
                    [a, b],
                );
            }
            return Err(CONVERSION_DEPTH_LIMIT.into());
        };
        self.conversion_depth = depth;
        let result = self.measure_conversion(|kernel| kernel.equal_step(a, b, context));
        self.conversion_depth += 1;
        if self.symbolic_natural_comparison == SymbolicNaturalComparison::Ready
            && result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT)
        {
            // A guarded natural operation can enumerate a large literal
            // while discovering that its other operand is open. Retry just
            // this comparison before restarting the enclosing theorem.
            self.symbolic_natural_comparison = SymbolicNaturalComparison::Comparing;
            let probe = self.with_limited_checking(65_536, |kernel| {
                kernel.compare_symbolic_naturals(a, b, context)
            });
            self.symbolic_natural_comparison = SymbolicNaturalComparison::Ready;
            if matches!(probe, Ok(true)) {
                return Ok(true);
            }
        }
        if self.cache_stats.is_some()
            && result
                .as_ref()
                .is_err_and(|error| error == CONVERSION_DEPTH_LIMIT)
        {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.cache_stats {
                tracker.conversion_depth_propagated(self.conversion_depth, steps, context, [a, b]);
            }
        }
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Compare, context, &[a, b]);
        }
        result
    }

    fn measure_conversion(
        &mut self,
        compare: impl FnOnce(&mut Self) -> KResult<bool>,
    ) -> KResult<bool> {
        if self.cache_stats.is_none() {
            return compare(self);
        }
        // Give the nested comparison its own tally, then charge its
        // entire work to its parent once it returns.
        let previous = std::mem::take(&mut self.nested_conversion_steps);
        let initial = self.remaining;
        let result = compare(self);
        self.nested_conversion_steps = previous + (initial - self.remaining);
        result
    }

    fn equal_step(&mut self, a: &Expr, b: &Expr, context: &mut KernelContext) -> KResult<bool> {
        let operands = if self.lean_structures.is_some() {
            ConversionApplications::new(a, b)
        } else {
            None
        };
        if let Some(operands) = &operands
            && let Some(scope) = &context.judgment_scope
            && self.exact_conversions.contains_key(&operands.key(scope))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.exact_conversion.hits += 1;
            }
            return Ok(true);
        }
        const SYNTAX_LIMIT: usize = 256;
        let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
        if syntax.equal(a, b) {
            let steps = SYNTAX_LIMIT - syntax.remaining;
            self.remaining = self
                .remaining
                .checked_sub(steps)
                .ok_or(CHECKING_STEP_LIMIT)?;
            if let Some(tracker) = &mut self.cache_stats {
                tracker.record_head_work(HeadWorkKind::SyntaxSuccess, steps, a, Some(b));
            }
            return Ok(true);
        }
        if syntax.remaining == 0 && self.lean_structures.is_some() {
            const LARGE_SYNTAX_LIMIT: usize = 4096;
            let mut deep = SyntaxComparison::new(LARGE_SYNTAX_LIMIT, Some(SyntaxMemo::default()));
            // The tighter composed retry for small proofs keeps its
            // established search after the initial budget is exhausted.
            let small_composed_retry = self.retrying_composed_proof
                && self.checking_budget == self.scaled_lean_budget(LEAN_CHECKING_BUDGET);
            if self.shorten_lean_probes
                || (!small_composed_retry && Self::share_projection_syntax(a, b))
            {
                let collect = self.cache_stats.is_some();
                deep.shared_memo = Some(self.shared_syntax.get_or_insert_with(|| {
                    Box::new(SharedSyntaxMemo {
                        activity: collect.then(LeanSharedSyntaxStats::default),
                        ..SharedSyntaxMemo::default()
                    })
                }));
            }
            if deep.equal(a, b) {
                let steps = LARGE_SYNTAX_LIMIT - deep.remaining;
                self.remaining = self
                    .remaining
                    .checked_sub(steps)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                if let Some(tracker) = &mut self.cache_stats {
                    tracker.record_head_work(HeadWorkKind::SyntaxSuccess, steps, a, Some(b));
                }
                return Ok(true);
            }
        }
        let compared_shape = operands
            .as_ref()
            .and_then(|_| self.shaped_conversions.prepare(a, b));
        if compared_shape.as_ref().is_some_and(|shape| {
            self.shaped_conversions
                .proved(shape, context.judgment_scope.as_ref(), true)
        }) {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, true);
            return Ok(true);
        }
        let key = if self.lean_structures.is_some() {
            ClosedConversion::new(a, b)
        } else {
            None
        };
        if key
            .as_ref()
            .is_some_and(|key| self.closed_conversions.contains(key))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let cache_judgment = self.checked_terms.is_some()
            && self.remaining >= 128
            && ScopedConversion::supported_roots(a, b);
        let canonical = if cache_judgment {
            self.lookup_canonical_judgment(JudgmentKind::Conversion, a, b, context)
        } else {
            None
        };
        if matches!(canonical, Some(CanonicalLookup::Hit)) {
            self.tick()?;
            self.judgment_key_search
                .record_hit(JudgmentKind::Conversion);
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let signature = (cache_judgment
            && canonical.is_none()
            && self
                .checked_terms
                .as_ref()
                .is_some_and(|cache| !cache.conversions.is_empty()))
        .then(|| judgment_signature(a, b));
        let candidates = signature
            .and_then(|signature| self.checked_terms.as_ref()?.conversions.get(&signature));
        // Compare a short list in place. For a crowded bucket, construct and
        // look up the query once. Retain full searches while the visit limit
        // is adaptive so repeated exhaustion still widens it.
        const MAX_DIRECT_CANDIDATES: usize = 4;
        let searched = signature.is_some()
            && (self.judgment_key_search.failed_at_limit.is_some()
                || candidates.is_some_and(|keys| keys.len() > MAX_DIRECT_CANDIDATES));
        let judgment_key = searched
            .then(|| {
                self.judgment_key_search
                    .find(JudgmentKind::Conversion, a, b, context)
            })
            .flatten();
        let hit = if searched {
            judgment_key
                .as_ref()
                .is_some_and(|(key, _)| candidates.is_some_and(|keys| keys.contains(key)))
        } else if let Some(candidates) = candidates {
            self.judgment_key_search
                .matches_conversion(candidates, a, b, context)
        } else {
            if signature.is_some()
                && let Some(stats) = self
                    .judgment_key_search
                    .activity_mut(JudgmentKind::Conversion)
            {
                stats.filtered += 1;
            }
            false
        };
        if hit {
            self.tick()?;
            self.judgment_key_search
                .record_hit(JudgmentKind::Conversion);
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let scoped = self.lean_structures.is_some()
            && self.checked_terms.is_none()
            && self.remaining >= 128
            && ScopedConversion::supported_roots(a, b);
        let had_scoped_entries = !self.scoped_conversions.is_empty();
        let scoped_key = if scoped && had_scoped_entries {
            ScopedConversion::new(a, b, context)
        } else {
            None
        };
        if scoped_key
            .as_ref()
            .is_some_and(|key| self.scoped_conversions.contains(key))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let initial = self.remaining;
        let nested = self.nested_conversion_steps;
        let equal = self.equal_convertible(a, b, context);
        let finished_at = self.checking_steps_used();
        if (operands.is_some() || key.is_some() || cache_judgment || scoped)
            && let Some(tracker) = &mut self.cache_stats
        {
            tracker.conversion_miss(
                CacheKind::Conversion,
                ConversionWork {
                    steps: initial - self.remaining,
                    exclusive_steps: (initial - self.remaining)
                        - (self.nested_conversion_steps - nested),
                    finished_at,
                    exact_entries: self.exact_conversions.len(),
                },
                matches!(equal, Ok(true)),
                context,
                [a, b],
                || {
                    compared_shape
                        .as_ref()
                        .and_then(|shape| shape.nodes())
                        .map(MissOperands::Shapes)
                        .or_else(|| operands.as_ref().map(|op| MissOperands::Pair(op.0)))
                },
            );
        }
        let equal = equal?;
        if equal
            && initial - self.remaining >= 1024
            && let Some(shape) = compared_shape
        {
            self.shaped_conversions
                .remember(shape, a, b, &mut context.judgment_scope);
        }
        let cost = initial - self.remaining;
        if equal
            && cost >= 256
            && let Some(operands) = operands
        {
            self.remember_exact_conversion(operands, context, cost);
        }
        if equal
            && initial - self.remaining >= 128
            && self.closed_conversions.len() < 2048
            && let Some(key) = key
        {
            self.closed_conversions.insert(key);
        }
        if scoped
            && equal
            && initial - self.remaining >= 128
            && self.scoped_conversions.len() < 2048
            && let Some(key) = if had_scoped_entries {
                scoped_key
            } else {
                ScopedConversion::new(a, b, context)
            }
        {
            self.scoped_conversions.insert(key);
        }
        if equal
            && cost >= 128
            && let Some(query) = canonical
        {
            self.remember_canonical_judgment(JudgmentKind::Conversion, a, b, context, query, cost);
            return Ok(equal);
        }
        if cache_judgment
            && equal
            && initial - self.remaining >= 128
            && let Some(cache) = &mut self.checked_terms
            && cache.conversion_count < CONVERSION_JUDGMENT_ENTRIES
            && let Some((key, nodes)) = if searched {
                judgment_key
            } else {
                self.judgment_key_search
                    .find(JudgmentKind::Conversion, a, b, context)
            }
            && nodes <= cache.remaining_conversion_nodes
        {
            #[expect(
                clippy::mutable_key_type,
                reason = "Judgment keys retain stable ordering when level hashes are memoized"
            )]
            let bucket = cache
                .conversions
                .entry(signature.unwrap_or_else(|| judgment_signature(a, b)))
                .or_default();
            if bucket.insert(key) {
                cache.remaining_conversion_nodes -= nodes;
                cache.conversion_count += 1;
            }
        }
        Ok(equal)
    }

    fn lookup_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
    ) -> Option<CanonicalLookup> {
        let memo = self.canonical_judgments.as_ref()?;
        let signature = judgment_signature(left, right);
        let searched = memo.observed(kind, signature);
        if !searched {
            if let Some(stats) = self.judgment_key_search.activity_mut(kind) {
                stats.filtered += 1;
            }
            return Some(CanonicalLookup::Unobserved(signature));
        }
        let key = self.encode_canonical_judgment(kind, left, right, context);
        if let Some(other_scope) = key
            .as_ref()
            .and_then(|key| self.canonical_judgments.as_ref()?.reuse(kind, key, context))
        {
            if other_scope && let Some(stats) = self.judgment_key_search.activity_mut(kind) {
                stats.composed_hits_across_scopes += 1;
            }
            Some(CanonicalLookup::Hit)
        } else {
            Some(CanonicalLookup::Miss { signature, key })
        }
    }

    fn remember_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
        query: CanonicalLookup,
        steps: usize,
    ) {
        if !self
            .canonical_judgments
            .as_ref()
            .is_some_and(|memo| memo.can_remember(kind))
        {
            if let Some(stats) = self.judgment_key_search.activity_mut(kind) {
                stats.composed_admission_limited += 1;
            }
            if matches!(kind, JudgmentKind::Checking)
                && let Some(tracker) = &mut self.cache_stats
            {
                let signature = match &query {
                    CanonicalLookup::Unobserved(signature)
                    | CanonicalLookup::Miss { signature, .. } => *signature,
                    CanonicalLookup::Hit => return,
                };
                tracker.sample_checking_admission(
                    cache_diagnostics::CheckingAdmission::Blocked,
                    signature,
                    left,
                    right,
                    context,
                    steps,
                );
            }
            return;
        }
        let (signature, key) = match query {
            CanonicalLookup::Hit => return,
            CanonicalLookup::Unobserved(signature) => (
                signature,
                self.encode_canonical_judgment(kind, left, right, context),
            ),
            CanonicalLookup::Miss { signature, key } => (signature, key),
        };
        if let Some(key) = key
            && let Some(memo) = &mut self.canonical_judgments
            && memo.remember(
                kind,
                signature,
                key,
                self.cache_stats.is_some().then_some(context),
            )
            && let Some(tracker) = &mut self.cache_stats
        {
            tracker.sample_checking_admission(
                cache_diagnostics::CheckingAdmission::Recent,
                signature,
                left,
                right,
                context,
                steps,
            );
        }
    }

    fn encode_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
    ) -> Option<canonical_shape::Judgment> {
        let memo = self.canonical_judgments.as_mut()?;
        let allowance = self.judgment_key_search.visit_limit;
        let mut scan = canonical_shape::Scan::new(allowance);
        let key = memo.encode(left, right, context, &mut scan);
        if let Some(stats) = self.judgment_key_search.activity_mut(kind) {
            stats.attempts += 1;
            stats.visits = stats.visits.saturating_add(allowance - scan.remaining);
            stats.operand_visits = stats.operand_visits.saturating_add(scan.operand_visits);
            stats.composed_dependency_hits += scan.dependency_hits;
            stats.composed_application_hits += scan.hits;
            stats.composed_binder_hits += scan.binder_hits;
            use canonical_shape::Rejection;
            let exhausted = scan.rejection == Some(Rejection::Visits);
            stats.encoded += usize::from(key.is_some());
            stats.exhausted += usize::from(exhausted);
            stats.local_type_exhaustions += usize::from(exhausted && scan.reached_local_types);
            let rejected = &mut stats.composed_rejections;
            match scan.rejection {
                Some(Rejection::Depth) => rejected.depth += 1,
                Some(Rejection::Fixpoint) => rejected.fixpoints += 1,
                Some(Rejection::Elimination) => rejected.eliminations += 1,
                Some(Rejection::OtherSyntax) => rejected.other_syntax += 1,
                Some(Rejection::Imports) => rejected.imports += 1,
                Some(
                    reason @ (Rejection::ShapeNodes
                    | Rejection::ShapeSlots
                    | Rejection::FixpointShapes
                    | Rejection::QuotientTypes
                    | Rejection::LocalDependencyGraphs
                    | Rejection::LocalDependencySlots),
                ) => {
                    rejected.capacity += 1;
                    match reason {
                        Rejection::ShapeNodes => rejected.shape_nodes += 1,
                        Rejection::ShapeSlots => rejected.shape_slots += 1,
                        Rejection::FixpointShapes => rejected.fixpoint_shapes += 1,
                        Rejection::QuotientTypes => rejected.quotient_types += 1,
                        Rejection::LocalDependencyGraphs => rejected.local_dependency_graphs += 1,
                        Rejection::LocalDependencySlots => rejected.local_dependency_slots += 1,
                        _ => unreachable!(),
                    }
                }
                Some(Rejection::MissingLocal) => rejected.missing_local += 1,
                Some(Rejection::Visits) | None => {}
            }
        }
        key
    }

    fn remember_exact_conversion(
        &mut self,
        operands: ConversionApplications<'_>,
        context: &mut KernelContext,
        cost: usize,
    ) {
        let at_capacity = self.exact_conversions.len() >= EXACT_CONVERSION_CAPACITY;
        let costly_capacity_reached =
            self.costly_exact_conversions.len() == COSTLY_EXACT_CONVERSION_CAPACITY;
        let admitted = !at_capacity
            || (cost >= MIN_COSTLY_EXACT_CONVERSION_STEPS
                && (!costly_capacity_reached
                    || self
                        .costly_exact_conversions
                        .peek()
                        .is_some_and(|&Reverse((saved_cost, _, _))| cost > saved_cost)));
        if let Some(tracker) = &mut self.cache_stats {
            tracker
                .stats
                .exact_conversion
                .record_admission(cost, admitted);
        }
        if !admitted {
            return;
        }

        let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
        let key = operands.key(scope);
        if at_capacity && !self.exact_conversions.contains_key(&key) {
            if costly_capacity_reached {
                let Reverse((_, _, evicted)) = self
                    .costly_exact_conversions
                    .pop()
                    .expect("full costly conversion cache");
                self.exact_conversions.remove(&evicted);
                if let Some(tracker) = &mut self.cache_stats {
                    tracker.stats.exact_conversion.priority_evictions += 1;
                }
            }
            self.costly_exact_conversions
                .push(Reverse((cost, self.next_costly_conversion, key)));
            self.next_costly_conversion += 1;
        }
        self.exact_conversions.insert(
            key,
            ExactConversion {
                _context: scope.clone(),
                _operands: operands.0.map(Arc::downgrade),
            },
        );
    }

    fn same_data_projection(left: &Expr, right: &Expr) -> bool {
        matches!(
            (application_head(left), application_head(right)),
            (Expr::LeanProject(_, li, lp), Expr::LeanProject(_, ri, rp))
                if li == ri && Arc::ptr_eq(lp, rp) && !lp.proof_only
        )
    }

    // A common transparent prefix whose last argument is a projected value
    // can be cheaper to compare than to unfold, even with depth available.
    fn shared_projection_argument(left: &Expr, right: &Expr) -> bool {
        let (Expr::Apply(lf, la), Expr::Apply(rf, ra)) = (left, right) else {
            return false;
        };
        let projected = Self::same_data_projection(la, ra)
            || matches!((la.as_ref(), ra.as_ref()), (Expr::Apply(lh, l), Expr::Apply(rh, r))
                if matches!(lh.as_ref(), Expr::Global(_, _, _, None))
                    && matches!(rh.as_ref(), Expr::Global(_, _, _, None))
                    && same_lean_reference(lh, rh)
                    && Self::same_data_projection(l, r));
        projected
            && matches!(application_head(lf), Expr::Global(_, _, _, Some(_)))
            && SyntaxComparison::new(64, None).equal(lf, rf)
    }

    // Congruence can compare application children and projection receivers
    // without spending a recursive frame for each edge.
    fn compare_deep_congruence(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if self.lean_structures.is_none()
            || self.comparing_applications
            || (self.conversion_depth > 16
                && (self.shorten_lean_probes || !Self::shared_projection_argument(left, right)))
        {
            return false;
        }
        let allowance = (self.remaining / 4).min(2_000_000);
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_applications = true;
        let result = self.run_deep_congruence(left, right, context);
        self.comparing_applications = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.deep_applications,
            allowance - self.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    fn run_deep_congruence(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        const CAPACITY: usize = 4096;
        const SYNTAX_LIMIT: usize = 256;
        enum Frame {
            Compare(Arc<Expr>, Arc<Expr>, bool),
            Proved(Arc<Expr>, Arc<Expr>),
        }

        let mut pending = vec![Frame::Compare(
            Arc::new(left.clone()),
            Arc::new(right.clone()),
            true,
        )];
        // All queued comparisons use this context. A weak reference keeps
        // each address unique without keeping the underlying term alive.
        let mut proved = HashMap::new();
        while let Some(frame) = pending.pop() {
            let (left, right, normalized) = match frame {
                Frame::Compare(left, right, normalized) => (left, right, normalized),
                Frame::Proved(left, right) => {
                    if proved.len() < CAPACITY {
                        proved.insert(
                            (Arc::as_ptr(&left), Arc::as_ptr(&right)),
                            (Arc::downgrade(&left), Arc::downgrade(&right)),
                        );
                    }
                    continue;
                }
            };
            let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
            if proved.contains_key(&key) {
                self.tick()?;
                continue;
            }
            let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
            if syntax.equal(&left, &right) {
                let steps = SYNTAX_LIMIT - syntax.remaining;
                self.remaining = self
                    .remaining
                    .checked_sub(steps)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                if steps >= 8 && proved.len() < CAPACITY {
                    proved.insert(key, (Arc::downgrade(&left), Arc::downgrade(&right)));
                }
                continue;
            }

            // Congruence can succeed even when normalization would unfold
            // these heads. A failed attempt falls back to ordinary conversion.
            let keep_heads = match (left.as_ref(), right.as_ref()) {
                (Expr::Apply(..), Expr::Apply(..)) if !normalized => {
                    (!self.shorten_lean_probes && Self::same_data_projection(&left, &right))
                        || SyntaxComparison::new(64, None)
                            .equal(application_head(&left), application_head(&right))
                }
                (Expr::LeanProject(_, i, lhs), Expr::LeanProject(_, j, rhs)) => {
                    i == j && lhs.family == rhs.family
                }
                _ => false,
            };
            let reduced;
            let (a, b) = if normalized || keep_heads {
                (left.as_ref(), right.as_ref())
            } else {
                reduced = (
                    self.whnf_in(&left, context)?,
                    self.whnf_in(&right, context)?,
                );
                (&reduced.0, &reduced.1)
            };
            match (a, b) {
                (Expr::Apply(f, a), Expr::Apply(g, b)) => {
                    if pending.len() + 3 > CAPACITY {
                        return Ok(false);
                    }
                    self.tick()?;
                    let function = Frame::Compare(f.clone(), g.clone(), true);
                    let argument = Frame::Compare(a.clone(), b.clone(), false);
                    pending.push(Frame::Proved(left, right));
                    pending.push(argument);
                    pending.push(function);
                }
                (Expr::LeanProject(a, i, lhs), Expr::LeanProject(b, j, rhs))
                    if i == j && lhs.family == rhs.family =>
                {
                    if pending.len() + 2 > CAPACITY {
                        return Ok(false);
                    }
                    self.tick()?;
                    let receiver = Frame::Compare(
                        Arc::new(a.as_ref().clone()),
                        Arc::new(b.as_ref().clone()),
                        false,
                    );
                    pending.push(Frame::Proved(left, right));
                    pending.push(receiver);
                }
                _ => {
                    if !self.equal_in(a, b, context)? {
                        return Ok(false);
                    }
                    if proved.len() < CAPACITY {
                        proved.insert(key, (Arc::downgrade(&left), Arc::downgrade(&right)));
                    }
                }
            }
        }
        Ok(true)
    }

    // Expose matching lambda heads before weak-head normalization could
    // force either body. Either lambda may discard its first argument.
    fn compare_beta_heads(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        let (Expr::Apply(lf, la), Expr::Apply(rf, ra)) = (left, right) else {
            return false;
        };
        let (lf, la, rf, ra, tails) = match (lf.as_ref(), rf.as_ref()) {
            (Expr::Apply(lf, first_left), Expr::Apply(rf, first_right))
                if matches!(
                    (lf.as_ref(), rf.as_ref()),
                    (Expr::Lambda(..), Expr::Lambda(..))
                ) && SyntaxComparison::new(64, None).equal(la, ra) =>
            {
                (lf, first_left, rf, first_right, Some((la, ra)))
            }
            _ => (lf, la, rf, ra, None),
        };
        let (Expr::Lambda(lv, lt, lb), Expr::Lambda(rv, rt, rb)) = (lf.as_ref(), rf.as_ref())
        else {
            return false;
        };
        if self.lean_structures.is_none()
            || !SyntaxComparison::new(64, None).equal(lt, rt)
            || (tails.is_none() && !SyntaxComparison::new(64, None).equal(la, ra))
        {
            return false;
        }
        let allowance = (self.remaining / 4).min(262_144);
        if allowance < 64 {
            return false;
        }
        let probe_start = self.conversion_probe_start();
        let initial = self.remaining;
        let equal = matches!(
            self.with_limited_checking(allowance, |kernel| {
                kernel.tick()?;
                let left = kernel.substitute_for_reduction(lb, *lv, la);
                let right = kernel.substitute_for_reduction(rb, *rv, ra);
                let (left, right) = if let Some((last_left, last_right)) = tails {
                    match (&left, &right) {
                        (Expr::Lambda(lv, _, lb), Expr::Lambda(rv, _, rb)) => {
                            kernel.tick()?;
                            (
                                kernel.substitute_for_reduction(lb, *lv, last_left),
                                kernel.substitute_for_reduction(rb, *rv, last_right),
                            )
                        }
                        _ => (
                            Expr::Apply(Arc::new(left), last_left.clone()),
                            Expr::Apply(Arc::new(right), last_right.clone()),
                        ),
                    }
                } else {
                    (left, right)
                };
                kernel.equal_in(&left, &right, context)
            }),
            Ok(true)
        );
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.paired_beta,
            initial - self.remaining,
            equal,
        );
        equal
    }

    fn equal_convertible(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let paired_projection = self.comparing_lean_aliases
            && matches!((application_head(a), application_head(b)),
                (Expr::LeanProject(_, i, left), Expr::LeanProject(_, j, right))
                if i == j && left.family == right.family);
        if paired_projection && self.compare_paired_recursive_heads(a, b, context) {
            return Ok(true);
        }
        let try_early_congruence = !self.shorten_lean_probes;
        if self.compare_projected_recursors(a, b, context)
            || (try_early_congruence
                && self.conversion_depth <= 16
                && Self::same_data_projection(a, b)
                && self.compare_deep_congruence(a, b, context))
            || self.compare_lean_projections(a, b, context)
        {
            return Ok(true);
        }
        if self.compare_known_proofs(a, b, context) {
            return Ok(true);
        }
        if let Some(same) = self.equal_neutral_applications(a, b, context)? {
            return if same {
                Ok(true)
            } else {
                self.equal_by_type(a, b, context)
            };
        }
        if (try_early_congruence
            && ((self.paired_beta_enabled && self.compare_beta_heads(a, b, context))
                || (Self::shared_projection_argument(a, b)
                    && self.compare_deep_congruence(a, b, context))))
            || self.equal_global_arguments(a, b, context)
            || self.compare_lean_aliases(a, b, context)
        {
            return Ok(true);
        }
        // A recursive child exposed by the alias probe shares its allowance.
        // Ordinary alias reentrancy stays disabled.
        if self.comparing_lean_aliases {
            for (from, target) in [(a, b), (b, a)] {
                if matches!(application_head(from), Expr::Fix(..))
                    && matches!(application_head(target), Expr::Global(..))
                    && matches!(
                        self.compare_exposed_recursor_head(from.clone(), target, context),
                        Ok(true)
                    )
                {
                    return Ok(true);
                }
            }
        }
        if !paired_projection && self.compare_paired_recursive_heads(a, b, context) {
            return Ok(true);
        }
        let a = self.whnf_in(a, context)?;
        let b = self.whnf_in(b, context)?;
        if let Some(unfolded) = Self::unfold_partial_natural_program(&a) {
            return self.equal_in(&unfolded, &b, context);
        }
        if let Some(unfolded) = Self::unfold_partial_natural_program(&b) {
            return self.equal_in(&a, &unfolded, context);
        }
        let structurally_equal = match (&a, &b) {
            (Expr::Fix(x, a, c), Expr::Fix(y, b, d)) => {
                if !self.equal_in(a, b, context)? {
                    false
                } else {
                    self.equal_under_binder(*x, a, c, *y, d, context)?
                }
            }
            (Expr::Eliminate(a), Expr::Eliminate(b)) => {
                if !a.same_shape(b) {
                    false
                } else {
                    let mut same = true;
                    for (x, y) in a.terms().into_iter().zip(b.terms()) {
                        if !self.equal_in(x, y, context)? {
                            same = false;
                            break;
                        }
                    }
                    same
                }
            }
            (Expr::Product(a), Expr::Product(b)) | (Expr::Tuple(a), Expr::Tuple(b)) => {
                if a.len() != b.len() {
                    false
                } else {
                    let mut same = true;
                    for (x, y) in a.iter().zip(b) {
                        same &= self.equal_in(x, y, context)?;
                    }
                    same
                }
            }
            (Expr::Project(a, i), Expr::Project(b, j)) => i == j && self.equal_in(a, b, context)?,
            (Expr::LeanProject(left, i, lhs), Expr::LeanProject(right, j, rhs)) => {
                i == j
                    && lhs.family == rhs.family
                    && (self.compare_deep_congruence(&a, &b, context)
                        || self.equal_in(left, right, context)?)
            }

            (Expr::LeanNat(left, _), Expr::LeanNat(right, _))
            | (Expr::LeanString(left, _), Expr::LeanString(right, _)) => left == right,
            (Expr::LeanNatOperation(a), Expr::LeanNatOperation(b)) => Arc::ptr_eq(a, b),
            (Expr::LeanUniverseInstance(a), Expr::LeanUniverseInstance(b)) => {
                Arc::ptr_eq(a, b) || (Arc::ptr_eq(&a.template, &b.template) && a.levels == b.levels)
            }
            (Expr::LeanQuotElim(a, ctor_a, ls_a, _), Expr::LeanQuotElim(b, ctor_b, ls_b, _)) => {
                a == b && ctor_a == ctor_b && ls_a == ls_b
            }
            (Expr::LeanNestedRec(group, member, level), Expr::LeanNestedRec(other, m, l)) => {
                Arc::ptr_eq(group, other) && member == m && level == l
            }
            (Expr::LeanNat(digits, info), other) if is_natural_constructor(other, info) => {
                match self.compare_natural_constructor_spine(digits, info, other, context)? {
                    Some(equal) => equal,
                    None => self.equal_in(&natural_constructor(digits, info), other, context)?,
                }
            }
            (other, Expr::LeanNat(digits, info)) if is_natural_constructor(other, info) => {
                match self.compare_natural_constructor_spine(digits, info, other, context)? {
                    Some(equal) => equal,
                    None => self.equal_in(other, &natural_constructor(digits, info), context)?,
                }
            }
            (Expr::Sort(a), Expr::Sort(b)) => a == b,
            (Expr::Var(a), Expr::Var(b)) => a == b,
            (Expr::Pi(x, a, c), Expr::Pi(y, b, d))
            | (Expr::Lambda(x, a, c), Expr::Lambda(y, b, d)) => {
                if !self.equal_in(a, b, context)? {
                    false
                } else {
                    self.equal_under_binder(*x, a, c, *y, d, context)?
                }
            }
            (Expr::Lambda(v, domain, body), other) => {
                self.equal_function_body(*v, domain, body, other, context, true)?
            }
            (other, Expr::Lambda(v, domain, body)) => {
                self.equal_function_body(*v, domain, body, other, context, false)?
            }
            (Expr::Apply(f, la), Expr::Apply(g, ra)) => {
                self.compare_deep_congruence(&a, &b, context)
                    || (self.equal_in(f, g, context)? && self.equal_in(la, ra, context)?)
            }
            (Expr::Global(a, al, _, None), Expr::Global(b, bl, _, None)) => a == b && al == bl,
            _ => false,
        };
        if structurally_equal
            || self.equal_structure_eta(&a, &b, context)?
            || self.equal_structure_eta(&b, &a, context)?
        {
            return Ok(true);
        }
        self.equal_by_type(&a, &b, context)
    }
    // A variable or an opaque constant cannot reduce at the head.
    // Compare all arguments without normalizing each partially applied prefix.
    fn equal_neutral_applications(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<bool>> {
        if !matches!((a, b), (Expr::Apply(..), Expr::Apply(..))) {
            return Ok(None);
        }
        let operands = if self.lean_structures.is_some() {
            ConversionApplications::new(a, b)
        } else {
            None
        };
        let same_head = match (application_head(a), application_head(b)) {
            (Expr::Global(a, al, _, None), Expr::Global(b, bl, _, None)) => a == b && al == bl,
            (Expr::Var(a), Expr::Var(b)) => a == b && !context.local_definitions.contains_key(a),
            _ => false,
        };
        if !same_head {
            return Ok(None);
        }
        let (_, a_args) = spine(a);
        let (_, b_args) = spine(b);
        if a_args.len() != b_args.len() {
            return Ok(None);
        }
        self.tick()?;
        self.equal_argument_spines(a_args, b_args, operands.as_ref(), context)
            .map(Some)
    }

    fn equal_argument_spines(
        &mut self,
        left: Vec<&Expr>,
        right: Vec<&Expr>,
        operands: Option<&ConversionApplications<'_>>,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        // A failed application comparison can still establish some argument
        // equalities. Reuse only those successful equalities in the same scope.
        let operands = operands.filter(|_| left.len() > 1);
        let known = operands
            .zip(context.judgment_scope.as_ref())
            .and_then(|(operands, scope)| self.checked_argument_prefixes.get(&operands.key(scope)))
            .map_or(0, |entry| entry.arguments);
        let initial = self.remaining;
        let mut passed = known;
        let mut prefix_cost = 0;
        let result = (|| {
            if known != 0 {
                self.tick()?;
                self.whnf_used_conversion = true;
                if let Some(tracker) = &mut self.cache_stats {
                    tracker.stats.argument_prefix_hits += 1;
                    tracker.stats.arguments_reused += known;
                }
            }
            for (left, right) in left.into_iter().zip(right).skip(known) {
                if !self.equal_in(left, right, context)? {
                    return Ok(false);
                }
                passed += 1;
                prefix_cost = initial - self.remaining;
            }
            Ok(true)
        })();
        if !matches!(result, Ok(true))
            && passed > known
            && (prefix_cost >= 128 || known != 0)
            && let Some(operands) = operands
        {
            let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
            let key = operands.key(scope);
            if let Some(entry) = self.checked_argument_prefixes.get_mut(&key) {
                entry.arguments = entry.arguments.max(passed);
            } else if self.checked_argument_prefixes.len() < 4096 {
                self.checked_argument_prefixes.insert(
                    key,
                    CheckedArgumentPrefix {
                        _identity: ExactConversion {
                            _context: scope.clone(),
                            _operands: operands.0.map(Arc::downgrade),
                        },
                        arguments: passed,
                    },
                );
            }
        }
        result
    }

    // Global identity and convertible arguments suffice by congruence.
    // Try this before unfolding a shared definition whose body can be large.
    fn equal_global_arguments(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if !matches!((left, right), (Expr::Apply(..), Expr::Apply(..))) {
            return false;
        }
        let lean = self.lean_structures.is_some();
        let operands = if lean {
            ConversionApplications::new(left, right)
        } else {
            None
        };
        if !matches!((application_head(left), application_head(right)),
            (Expr::Global(left, ls, _, Some(_)), Expr::Global(right, rs, _, Some(_)))
            if left == right && ls == rs)
        {
            return false;
        }
        let (_, left_args) = spine(left);
        let (_, right_args) = spine(right);
        if left_args.len() != right_args.len() {
            return false;
        }

        // A definition may discard arguments, so failure here is
        // inconclusive. Reserve most fuel for ordinary conversion.
        let nested = self.comparing_lean_global_arguments;
        let allowance = if nested {
            // All nested Lean comparisons draw from the same allowance.
            self.remaining
        } else {
            // Deeply shared proofs can revisit the same speculative
            // comparison through many branches. Let ordinary reduction
            // take over sooner in those proofs.
            let cap = match (lean, self.shorten_lean_probes) {
                (true, true) => 8192,
                (true, false) => 65_536,
                (false, _) => 4096,
            };
            (self.remaining / 4).min(cap)
        };
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_lean_global_arguments = lean;
        let equal = matches!(
            self.equal_argument_spines(left_args, right_args, operands.as_ref(), context),
            Ok(true)
        );
        self.comparing_lean_global_arguments = nested;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.global_congruence,
            allowance - self.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    // The same checked recursor applied to convertible arguments has
    // convertible projections. Their applications also agree if the outer
    // arguments are convertible. Compare both spines without counting down.
    fn compare_projected_recursors(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if self.lean_structures.is_none() || self.comparing_projected_recursors {
            return false;
        }
        let (Expr::LeanProject(lr, i, lp), Expr::LeanProject(rr, j, rp)) =
            (application_head(left), application_head(right))
        else {
            return false;
        };
        if i != j || lp.family != rp.family || lp.proof_only || rp.proof_only {
            return false;
        }
        let (Expr::Fix(lv, lt, lb), Expr::Fix(rv, rt, rb)) =
            (application_head(lr), application_head(rr))
        else {
            return false;
        };
        if lv != rv || !Arc::ptr_eq(lt, rt) || !Arc::ptr_eq(lb, rb) {
            return false;
        }
        let allowance = (self.remaining / 16).min(65_536);
        if allowance < 64 {
            return false;
        }
        let Ok(major) = self.checked_structural_index(*lv, lb) else {
            return false;
        };
        let (_, left_args) = spine(lr);
        let (_, right_args) = spine(rr);
        if left_args.len() != right_args.len()
            || !matches!((left_args.get(major), right_args.get(major)),
                (Some(Expr::LeanNat(left, ln)), Some(Expr::LeanNat(right, rn)))
                    if left.len() >= 4 && left == right && Arc::ptr_eq(ln, rn))
        {
            return false;
        }
        let (_, left_outer) = spine(left);
        let (_, right_outer) = spine(right);
        if left_outer.len() != right_outer.len() {
            return false;
        }

        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_projected_recursors = true;
        let result = (|| -> KResult<bool> {
            self.tick()?;
            if !self.equal_argument_spines(left_args, right_args, None, context)? {
                return Ok(false);
            }
            if left_outer.is_empty() {
                return Ok(true);
            }
            self.equal_argument_spines(left_outer, right_outer, None, context)
        })();
        self.comparing_projected_recursors = false;
        let equal = matches!(result, Ok(true));
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.projected_recursors,
            allowance - self.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    // A saturated projection wrapper can contain large, repeatedly compared
    // arguments. Keep its successful syntax comparisons within this checker.
    fn share_projection_syntax(left: &Expr, right: &Expr) -> bool {
        let (mut head, mut available) = (left, 0_usize);
        while let Expr::Apply(function, _) = head {
            head = function;
            available += 1;
        }
        let (
            Expr::Global(left_name, left_levels, _, Some(body)),
            Expr::Global(right_name, right_levels, _, Some(_)),
        ) = (head, application_head(right))
        else {
            return false;
        };
        if left_name != right_name || left_levels != right_levels {
            return false;
        }

        let body = match body.as_ref() {
            Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
            body => body,
        };
        let mut result = body;
        while let Expr::Lambda(_, _, next) = result {
            let Some(remaining) = available.checked_sub(1) else {
                return false;
            };
            available = remaining;
            result = next;
        }
        let Expr::LeanProject(receiver, _, info) = result else {
            return false;
        };
        let Expr::Var(receiver) = receiver.as_ref() else {
            return false;
        };
        if info.proof_only {
            return false;
        }

        let mut parameter = body;
        while let Expr::Lambda(binder, _, next) = parameter {
            if binder == receiver {
                return true;
            }
            parameter = next;
        }
        false
    }

    fn exposes_projection(term: &Expr) -> bool {
        let head = application_head(term);
        let mut term = match head {
            Expr::Global(_, _, _, Some(body)) => body.as_ref(),
            _ => head,
        };
        if let Expr::LeanUniverseInstance(instance) = term {
            term = &instance.template;
        }
        while let Expr::Lambda(_, _, body) = term {
            term = body;
        }
        matches!(term, Expr::LeanProject(..))
    }

    fn compare_lean_projections(&mut self, a: &Expr, b: &Expr, ctx: &mut KernelContext) -> bool {
        if self.lean_structures.is_none()
            || !self.probe_lean_projections
            || self.remaining_inconclusive_projection_steps == Some(0)
            || self.comparing_lean_projections
            || !(Self::exposes_projection(a) || Self::exposes_projection(b))
        {
            return false;
        }
        let cap = if self.shorten_dense_projection_probes {
            256
        } else if self.shorten_lean_probes {
            2048
        } else {
            8192
        };
        let allowance = (self.remaining / 8).min(cap).min(
            self.remaining_inconclusive_projection_steps
                .unwrap_or(usize::MAX),
        );
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_lean_projections = true;
        let result: KResult<bool> = (|| {
            let mut left = ReductionCandidates::new(a);
            let mut right = ReductionCandidates::new(b);
            for _ in 0..32 {
                let next_left = self.lean_projection_step(left.last(), 24)?;
                let next_right = self.lean_projection_step(right.last(), 24)?;
                if next_left.is_none() && next_right.is_none() {
                    break;
                }
                if let Some(new) = next_left {
                    if self.compare_projection_candidates(&new, &right, ctx)? {
                        return Ok(true);
                    }
                    left.push(new);
                }
                if let Some(new) = next_right {
                    if self.compare_projection_candidates(&new, &left, ctx)? {
                        return Ok(true);
                    }
                    right.push(new);
                }
            }
            Ok(false)
        })();
        self.comparing_lean_projections = false;
        let equal = matches!(result, Ok(true));
        let spent = allowance - self.remaining;
        if !equal {
            self.inconclusive_projection_steps =
                self.inconclusive_projection_steps.saturating_add(spent);
            if let Some(remaining) = &mut self.remaining_inconclusive_projection_steps {
                *remaining -= spent;
            }
        }
        self.record_conversion_probe(probe_start, |probes| &mut probes.projections, spent, equal);
        self.release_checking_steps(reserved);
        equal
    }

    fn compare_projection_candidates(
        &mut self,
        term: &Expr,
        candidates: &ReductionCandidates,
        ctx: &mut KernelContext,
    ) -> KResult<bool> {
        self.compare_reduction_candidates(term, candidates, |kernel, other| {
            let mut syntax = SyntaxComparison::new(256, None);
            if syntax.equal(term, other) {
                kernel.remaining = kernel
                    .remaining
                    .checked_sub(256 - syntax.remaining)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                return Ok(true);
            }
            if kernel.equal_global_arguments(term, other, ctx) {
                return Ok(true);
            }
            if let (Expr::LeanProject(a, i, lhs), Expr::LeanProject(b, j, rhs)) = (term, other)
                && i == j
                && lhs.family == rhs.family
            {
                let allowance = (kernel.remaining / 8).min(2048);
                let reserved = kernel.reserve_checking_steps(allowance);
                let result = kernel.equal_in(a, b, ctx);
                kernel.release_checking_steps(reserved);
                return Ok(matches!(result, Ok(true)));
            }
            Ok(false)
        })
    }

    fn compare_reduction_candidates(
        &mut self,
        term: &Expr,
        candidates: &ReductionCandidates,
        mut compare: impl FnMut(&mut Self, &Expr) -> KResult<bool>,
    ) -> KResult<bool> {
        // Both callers require a compatible head and spine length.
        // Preserve newest-first order and the charge for skipped pairs.
        let mut end = candidates.terms.len();
        let mut matching = candidates
            .matching(term)
            .map(|indices| indices.iter().rev());
        while let Some(index) = match &mut matching {
            Some(indices) => indices.next().copied(),
            None => end.checked_sub(1),
        } {
            self.charge_reduction_candidates(end - index)?;
            end = index;
            if compare(self, &candidates.terms[index])? {
                return Ok(true);
            }
        }
        self.charge_reduction_candidates(end)?;
        Ok(false)
    }

    fn charge_reduction_candidates(&mut self, candidates: usize) -> KResult<()> {
        if candidates > self.remaining {
            self.remaining = 0;
            return Err(CHECKING_STEP_LIMIT.into());
        }
        self.remaining -= candidates;
        Ok(())
    }

    fn lean_projection_step(&mut self, term: &Expr, depth: usize) -> KResult<Option<Expr>> {
        if depth == 0 {
            return Ok(None);
        }
        self.tick()?;
        Ok(match term {
            Expr::LeanUniverseInstance(instance) => {
                Some(self.specialize_lean_instance(instance)?.as_ref().clone())
            }
            Expr::Global(_, _, _, Some(body)) => Some(body.as_ref().clone()),
            Expr::Let(v, _, value, body) => {
                Some(self.substitute_with_capture_footprints(body, *v, value, false))
            }
            Expr::Apply(f, a) => match f.as_ref() {
                Expr::Lambda(v, _, body) => {
                    Some(self.substitute_with_capture_footprints(body, *v, a, false))
                }
                _ => self
                    .lean_projection_step(f, depth - 1)?
                    .map(|f| Expr::Apply(Arc::new(f), a.clone())),
            },
            Expr::LeanProject(term, field, info) if !info.proof_only => {
                let (head, args) = spine(term);
                if matches!(head, Expr::Global(name, _, _, None) if name == &info.constructor)
                    && args.len() == info.parameters + info.fields
                    && *field < info.fields
                {
                    Some(args[info.parameters + field].clone())
                } else {
                    self.lean_projection_step(term, depth - 1)?
                        .map(|t| Expr::LeanProject(Box::new(t), *field, info.clone()))
                }
            }
            Expr::Eliminate(e) => self.lean_structure_branch(e, &e.scrutinee),
            _ => None,
        })
    }

    fn compare_lean_aliases(&mut self, a: &Expr, b: &Expr, context: &mut KernelContext) -> bool {
        if self.lean_structures.is_none() || self.comparing_lean_aliases {
            return false;
        }
        if !matches!((application_head(a), application_head(b)),
            (Expr::Global(a, ..), Expr::Global(b, ..)) if a != b)
        {
            return false;
        }
        // Allow a larger speculative check only when the checked alias
        // exposes a recursive definition. No symbol names participate.
        fn template(term: &Expr) -> &Expr {
            match term {
                Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
                other => other,
            }
        }
        fn recursive_alias(term: &Expr) -> bool {
            let Expr::Global(_, _, _, Some(body)) = application_head(term) else {
                return false;
            };
            let mut tail = template(body);
            while let Expr::Lambda(_, _, body) = tail {
                tail = body;
            }
            matches!(application_head(tail), Expr::Global(_, _, _, Some(body)) if matches!(template(body), Expr::Fix(..)))
        }
        let cap = if recursive_alias(a) || recursive_alias(b) {
            65_536
        } else {
            2048
        };
        let allowance = (self.remaining / 8).min(cap);
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_lean_aliases = true;
        let result: KResult<bool> = (|| {
            if self.prioritized_lean_delta && self.compare_by_lean_delta_priority(a, b, context)? {
                if let Some(stats) = &mut self.cache_stats {
                    stats.stats.conversion_probes.priority_delta_successes += 1;
                }
                return Ok(true);
            }
            for (from, target) in [(a, b), (b, a)] {
                let (Expr::Global(target_name, target_levels, _, _), target_args) = spine(target)
                else {
                    unreachable!("checked global head");
                };
                let mut current = from.clone();
                for _ in 0..4 {
                    let Some(next) = self.unfold_head_alias(&current)? else {
                        break;
                    };
                    let (head, args) = spine(&next);
                    if matches!(head, Expr::Global(name, levels, _, _) if name == target_name && levels == target_levels)
                        && args.len() == target_args.len()
                    {
                        let mut same = true;
                        for (left, right) in args.into_iter().zip(&target_args) {
                            if !self.equal_in(left, right, context)? {
                                same = false;
                                break;
                            }
                        }
                        if same {
                            return Ok(true);
                        }
                    }
                    // A checked recursor at the alias head can expose a
                    // matching operator before eager normalization.
                    if let Expr::Global(_, _, _, Some(body)) = head
                        && matches!(template(body), Expr::Fix(..))
                        && self.compare_exposed_recursor_head(next.clone(), target, context)?
                    {
                        return Ok(true);
                    }
                    current = next;
                }
            }
            Ok(false)
        })();
        self.comparing_lean_aliases = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.aliases,
            allowance - self.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    fn lean_delta_priority(&self, head: &Expr) -> Option<LeanDeltaPriority> {
        let Expr::Global(name, _, _, Some(_)) = head else {
            return None;
        };
        let id = name.strip_prefix("lean:")?.parse().ok()?;
        self.lean_delta_priorities.as_ref()?.get(&id).copied()
    }

    fn compare_by_lean_delta_priority(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.lean_delta_priority(application_head(a)).is_none()
            || self.lean_delta_priority(application_head(b)).is_none()
        {
            return Ok(false);
        }
        let mut left = a.clone();
        let mut right = b.clone();
        for _ in 0..8 {
            let (left_head, left_args) = spine(&left);
            let (right_head, right_args) = spine(&right);
            if matches!((left_head, right_head),
                (Expr::Global(a, a_levels, ..), Expr::Global(b, b_levels, ..))
                    if a == b && a_levels == b_levels)
                && left_args.len() == right_args.len()
                && self.equal_argument_spines(left_args, right_args, None, context)?
            {
                return Ok(true);
            }
            let lhs = self.lean_delta_priority(left_head);
            let rhs = self.lean_delta_priority(right_head);
            if lhs.is_none() && rhs.is_none() {
                return self.equal_in(&left, &right, context);
            }
            if lhs >= rhs {
                let Some(next) = self.unfold_head_definition(&left, false)? else {
                    break;
                };
                left = next;
            }
            if rhs >= lhs {
                let Some(next) = self.unfold_head_definition(&right, false)? else {
                    break;
                };
                right = next;
            }
        }
        Ok(false)
    }

    // Follow one side until a head matches. Delta, beta, guarded fix and
    // constructor selection are the same reductions used by weak-head
    // normalization, but the children can remain unnormalized.
    fn compare_exposed_recursor_head(
        &mut self,
        mut current: Expr,
        target: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let (target_head, target_args) = spine(target);
        for _ in 0..8 {
            let (head, args) = spine(&current);
            if args.len() == target_args.len()
                && SyntaxComparison::new(128, None).equal(head, target_head)
            {
                return self.equal_argument_spines(args, target_args, None, context);
            }
            let Some(next) = self.step_exposed_recursor(head, args, context, 24, false)? else {
                return Ok(false);
            };
            current = next;
        }
        Ok(false)
    }

    // Advance a single checked head rule. In a projection or case split,
    // expose the receiver first and leave all other fields unnormalized.
    fn step_exposed_recursor(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
        depth: usize,
        probe_nullary: bool,
    ) -> KResult<Option<Expr>> {
        let Some(depth) = depth.checked_sub(1) else {
            return Ok(None);
        };
        let mut reduced_major = None;
        let mut body = match head {
            Expr::Global(_, _, _, Some(body)) => match body.as_ref() {
                Expr::LeanUniverseInstance(instance) => {
                    self.specialize_lean_instance(instance)?.as_ref().clone()
                }
                body => body.clone(),
            },
            Expr::Fix(v, _, value) => {
                let index = self.checked_structural_index(*v, value)?;
                let Some(major) = args.get(index) else {
                    return Ok(None);
                };
                let mut major = Cow::Borrowed(*major);
                for _ in 0..8 {
                    if self.can_unfold_fix(index, value, &major) {
                        break;
                    }
                    let next = match major.as_ref() {
                        Expr::Var(id) => {
                            self.tick()?;
                            context
                                .local_definitions
                                .get(id)
                                .map(|value| value.as_ref().clone())
                        }
                        _ => self.lean_projection_step(&major, 24)?,
                    };
                    let Some(next) = next else {
                        return Ok(None);
                    };
                    major = Cow::Owned(next);
                }
                if !self.can_unfold_fix(index, value, &major) {
                    return Ok(None);
                }
                if let Cow::Owned(major) = major {
                    reduced_major = Some((index, major));
                }
                self.substitute_fix(head, false)
            }
            Expr::Eliminate(e) => {
                let (major_head, fields) = spine(&e.scrutinee);
                let branch = match major_head {
                    Expr::Global(name, _, _, None) => e
                        .constructors
                        .iter()
                        .position(|(candidate, _)| candidate == name)
                        .and_then(|index| e.branches.get(index)),
                    _ => None,
                };
                if let Some(branch) = branch {
                    let mut branch = branch.clone();
                    for field in fields.into_iter().skip(e.parameters) {
                        self.tick()?;
                        branch = if let Expr::Lambda(id, _, rest) = branch {
                            substitute(&rest, id, field)
                        } else {
                            apply(branch, field.clone())
                        };
                    }
                    branch
                } else {
                    let exposed = self.step_exposed_recursor(
                        major_head,
                        fields,
                        context,
                        depth,
                        probe_nullary,
                    )?;
                    let branch = if probe_nullary
                        && e.parameters == 0
                        && !e.equality
                        && e.lean_k.is_none()
                        && e.constructors.len() == 2
                        && e.constructors
                            .iter()
                            .all(|(_, ty)| same_lean_reference(ty, &e.family))
                        && !matches!(exposed.as_ref(), Some(Expr::Global(_, _, _, None)))
                    {
                        // A checked nullary decision can expose the arithmetic
                        // head without evaluating the branch arguments.
                        let target = exposed.as_ref().unwrap_or(&e.scrutinee);
                        self.with_limited_checking(256, |kernel| kernel.whnf_in(target, context))
                            .ok()
                            .and_then(|major| match major {
                                Expr::Global(name, _, _, None) => e
                                    .constructors
                                    .iter()
                                    .position(|(constructor, _)| *constructor == name)
                                    .and_then(|index| e.branches.get(index)),
                                _ => None,
                            })
                    } else {
                        None
                    };
                    if let Some(branch) = branch {
                        branch.clone()
                    } else {
                        let Some(major) = exposed else {
                            return Ok(None);
                        };
                        let mut e = (**e).clone();
                        e.scrutinee = Box::new(major);
                        Expr::Eliminate(Box::new(e))
                    }
                }
            }
            Expr::Lambda(..) if !args.is_empty() => head.clone(),
            Expr::Let(id, _, value, rest) => substitute(rest, *id, value),
            Expr::Var(id) => {
                let Some(value) = context.local_definitions.get(id) else {
                    return Ok(None);
                };
                value.as_ref().clone()
            }
            Expr::LeanProject(receiver, field, info) if !info.proof_only => {
                let (receiver_head, receiver_args) = spine(receiver);
                if matches!(receiver_head, Expr::Global(name, _, _, None) if name == &info.constructor)
                    && receiver_args.len() == info.parameters + info.fields
                    && *field < info.fields
                {
                    receiver_args[info.parameters + field].clone()
                } else {
                    let Some(receiver) = self.step_exposed_recursor(
                        receiver_head,
                        receiver_args,
                        context,
                        depth,
                        probe_nullary,
                    )?
                    else {
                        return Ok(None);
                    };
                    Expr::LeanProject(Box::new(receiver), *field, info.clone())
                }
            }
            _ => return Ok(None),
        };
        self.tick()?;
        for (index, arg) in args.into_iter().enumerate() {
            self.tick()?;
            let arg = reduced_major
                .as_ref()
                .filter(|(position, _)| *position == index)
                .map_or(arg, |(_, value)| value);
            body = if let Expr::Lambda(id, _, rest) = body {
                substitute(&rest, id, arg)
            } else {
                apply(body, arg.clone())
            };
        }
        Ok(Some(body))
    }

    // Different recursors can expose a common operator. Keep a bounded
    // set of earlier heads so that one side can reach it before the other.
    fn compare_paired_recursive_heads(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        fn starts_recursion(term: &Expr) -> bool {
            let mut head = application_head(term);
            for _ in 0..12 {
                head = match head {
                    Expr::Global(_, _, _, Some(body)) => body.as_ref(),
                    Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
                    Expr::Lambda(_, _, tail) => tail,
                    Expr::Apply(..) => application_head(head),
                    Expr::LeanProject(receiver, _, info) if !info.proof_only => receiver,
                    Expr::Fix(..) | Expr::Eliminate(_) => return true,
                    _ => break,
                };
                while let Expr::Lambda(_, _, tail) = head {
                    head = tail;
                }
                head = application_head(head);
            }
            false
        }

        if self.lean_structures.is_none() {
            return false;
        }
        let mut projected = None;
        let compatible = match (application_head(a), application_head(b)) {
            (Expr::Global(left, ..), Expr::Global(right, ..)) if left != right => {
                let left_recursive = starts_recursion(a);
                if left_recursive && starts_recursion(b) {
                    true
                } else if self.comparing_lean_aliases {
                    false
                } else if left_recursive && Self::exposes_projection(b) {
                    projected = Some(1);
                    true
                } else if !left_recursive && Self::exposes_projection(a) && starts_recursion(b) {
                    projected = Some(0);
                    true
                } else {
                    false
                }
            }
            (Expr::LeanProject(_, i, left), Expr::LeanProject(_, j, right)) => {
                self.comparing_lean_aliases
                    && i == j
                    && left.family == right.family
                    && (starts_recursion(a) || starts_recursion(b))
            }
            _ => false,
        };
        if !compatible {
            return false;
        }
        let nested = self.comparing_lean_aliases;
        let shared = nested || self.comparing_lean_global_arguments;
        // A common head may still have nested dependent arguments. Give
        // that congruence a bounded allowance without partitioning it again
        // inside an existing congruence or alias probe.
        let allowance = if shared {
            self.remaining
        } else {
            (self.remaining / 8).min(262_144)
        };
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_lean_aliases = true;
        let result = (|| -> KResult<bool> {
            let mut candidates = [ReductionCandidates::new(a), ReductionCandidates::new(b)];
            let mut active = [true, true];
            if let Some(side) = projected {
                // A class field can forward to a checked Nat operation.
                // Keep the heads before that tag, since the recursive side
                // can reach the same operator without expanding its args.
                let preflight_reserve = self.reserve_checking_steps(self.remaining.min(8_192));
                let reached_natural = (|| -> KResult<bool> {
                    for _ in 0..8 {
                        let (head, args) = spine(candidates[side].last());
                        let Some(next) =
                            self.step_exposed_recursor(head, args, context, 24, false)?
                        else {
                            return Ok(false);
                        };
                        let (head, args) = spine(&next);
                        let natural = matches!(head, Expr::LeanNatOperation(..)) && args.len() == 2;
                        candidates[side].push(next);
                        if natural {
                            return Ok(true);
                        }
                    }
                    Ok(false)
                })();
                self.release_checking_steps(preflight_reserve);
                if !reached_natural? {
                    return Ok(false);
                }
                active[side] = false;
            }
            for _ in 0..24 {
                for i in 0..2 {
                    if !active[i] {
                        continue;
                    }
                    let (head, args) = spine(candidates[i].last());
                    let Some(next) = self.step_exposed_recursor(
                        head,
                        args,
                        context,
                        24,
                        self.probe_nullary_recursor_heads,
                    )?
                    else {
                        active[i] = false;
                        continue;
                    };
                    let (next_head, next_args) = spine(&next);
                    let equal = self.compare_reduction_candidates(
                        &next,
                        &candidates[1 - i],
                        |kernel, other| {
                            let (other_head, other_args) = spine(other);
                            if next_args.len() != other_args.len()
                                || !SyntaxComparison::new(128, None).equal(next_head, other_head)
                            {
                                return Ok(false);
                            }
                            kernel.equal_argument_spines(
                                next_args.clone(),
                                other_args,
                                None,
                                context,
                            )
                        },
                    )?;
                    if equal {
                        return Ok(true);
                    }
                    candidates[i].push(next);
                }
                if active == [false, false] {
                    break;
                }
            }
            Ok(false)
        })();
        self.comparing_lean_aliases = nested;
        self.record_conversion_probe(
            probe_start,
            |probes| {
                if projected.is_some() {
                    &mut probes.projected_natural_heads
                } else {
                    &mut probes.aliases
                }
            },
            allowance - self.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    fn unfold_head_alias(&mut self, term: &Expr) -> KResult<Option<Expr>> {
        self.unfold_head_definition(term, true)
    }

    fn unfold_head_definition(
        &mut self,
        term: &Expr,
        require_global_result: bool,
    ) -> KResult<Option<Expr>> {
        let (head, args) = spine(term);
        let Expr::Global(_, _, _, Some(body)) = head else {
            return Ok(None);
        };
        let instantiated;
        let body = if let Expr::LeanUniverseInstance(info) = body.as_ref() {
            instantiated = self.specialize_lean_instance(info)?;
            instantiated.as_ref()
        } else {
            body.as_ref()
        };
        let mut tail = body;
        for _ in 0..args.len() {
            if let Expr::Lambda(_, _, next) = tail {
                tail = next
            } else {
                break;
            }
        }
        if require_global_result && !matches!(application_head(tail), Expr::Global(..)) {
            return Ok(None);
        }
        self.tick()?;
        let mut result = body.clone();
        for arg in args {
            self.tick()?;
            result = if let Expr::Lambda(binder, _, body) = result {
                self.substitute_with_capture_footprints(&body, binder, arg, false)
            } else {
                apply(result, arg.clone())
            };
        }
        Ok(Some(result))
    }

    fn equal_structure_eta(
        &mut self,
        constructed: &Expr,
        other: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let Some(structures) = &self.lean_structures else {
            return Ok(false);
        };
        if self.probing_structure_types {
            return Ok(false);
        }
        let (head, args) = spine(constructed);
        let Expr::Global(constructor, levels, _, None) = head else {
            return Ok(false);
        };
        let Some(info) = structures.get(constructor).cloned() else {
            return Ok(false);
        };
        if args.len() != info.parameters + info.fields
            || matches!(application_head(other), Expr::Global(name, _, _, None) if name == constructor)
        {
            return Ok(false);
        }

        // The checked constructor returns its family at exactly these
        // parameters. Infer the other side without re-entering eta inference.
        self.probing_structure_types = true;
        let other_type = self
            .infer(other, context)
            .and_then(|ty| self.whnf_in(&ty, context));
        self.probing_structure_types = false;
        let other_type = match other_type {
            Ok(ty) => ty,
            Err(error)
                if error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT
                    || error == CHECKING_STEP_LIMIT =>
            {
                return Err(error);
            }
            Err(_) => return Ok(false),
        };
        let (family, parameters) = spine(&other_type);
        if !matches!(family, Expr::Global(name, other_levels, _, None) if *name == info.family && levels == other_levels)
            || parameters.len() != info.parameters
        {
            return Ok(false);
        }
        for (left, right) in args.iter().zip(parameters) {
            if !self.equal_in(left, right, context)? {
                return Ok(false);
            }
        }
        for (index, field) in args[info.parameters..].iter().enumerate() {
            let projection = Expr::LeanProject(Box::new(other.clone()), index, info.clone());
            if !self.equal_in(field, &projection, context)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    fn is_checked_lean_theorem_application(&self, term: &Expr) -> bool {
        let Some(theorems) = &self.checked_lean_theorems else {
            return false;
        };
        matches!(application_head(term), Expr::Global(name, _, _, None) if theorems.contains(name))
    }

    fn compare_known_proofs(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        let allow_single = self.single_argument_known_proofs;
        let has_enough_arguments = |term: &Expr| {
            matches!(term, Expr::Apply(function, _)
                if allow_single || matches!(function.as_ref(), Expr::Apply(..)))
        };
        let allowance = (self.remaining / 8).min(8192);
        if self.comparing_known_proofs
            || allowance < 64
            || !has_enough_arguments(left)
            || !has_enough_arguments(right)
            || !self.is_checked_lean_theorem_application(left)
            || !self.is_checked_lean_theorem_application(right)
        {
            return false;
        }
        // Compare the result types before comparing potentially expensive
        // arguments. Inference still checks each application.
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.comparing_known_proofs = true;
        let equal = matches!(self.equal_by_type(left, right, context), Ok(true));
        self.comparing_known_proofs = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.known_proofs,
            allowance - self.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    fn equal_by_type(&mut self, a: &Expr, b: &Expr, context: &mut KernelContext) -> KResult<bool> {
        self.measure_conversion(|kernel| kernel.equal_by_type_step(a, b, context))
    }

    fn checked_data_constructor_application(&self, mut term: &Expr) -> bool {
        let Some(structures) = &self.lean_structures else {
            return false;
        };
        let mut arguments = 0;
        while let Expr::Apply(head, _) = term {
            arguments += 1;
            term = head;
        }
        let Expr::Global(constructor, _, _, None) = term else {
            return false;
        };
        // Lean replay registers structure constructors with fields only
        // when their result family has a universally positive sort. Any
        // unapplied arguments keep that sort positive by the Pi rule.
        structures.get(constructor).is_some_and(|info| {
            info.fields != 0 && !info.proof_only && arguments <= info.parameters + info.fields
        })
    }

    fn equal_by_type_step(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.type_comparison_probes == 0 {
            return Ok(false);
        }
        // Sorts and type formers cannot inhabit these types.
        let could_inhabit = |term: &Expr| {
            !matches!(
                term,
                Expr::Sort(_) | Expr::Pi(..) | Expr::Product(_) | Expr::Tuple(_)
            )
        };
        if !could_inhabit(a) || !could_inhabit(b) {
            return Ok(false);
        }
        let lean = self.lean_structures.is_some();
        let compared_shape = if lean {
            self.shaped_conversions.prepare(a, b)
        } else {
            None
        };
        if compared_shape.as_ref().is_some_and(|shape| {
            self.shaped_conversions
                .proved(shape, context.judgment_scope.as_ref(), false)
        }) {
            self.tick()?;
            self.record_cache_hit(CacheKind::ConversionByType, true);
            return Ok(true);
        }
        if matches!(a, Expr::Apply(..)) && self.checked_data_constructor_application(a) {
            return Ok(false);
        }
        let probe_start = self.conversion_probe_start();
        let initial = self.remaining;
        let nested = self.nested_conversion_steps;
        // Conversion can examine neutral subterms and eta applications.
        // Their inferred types may require further proof comparisons while
        // checking dependent arguments. Bound that nesting independently.
        // Lean's inference and conversion restore each temporary binding.
        // Keep their checked judgments available to the calling comparison.
        let mut scoped;
        let context = if lean {
            context
        } else {
            scoped = context.clone();
            &mut scoped
        };
        self.type_comparison_probes -= 1;
        let types = (|| {
            let left = self.infer(a, context)?;
            if self
                .lean_fieldless_type_heads
                .as_ref()
                .is_some_and(|heads| is_lean_fieldless_type(&left, heads))
            {
                // The checked structure has just one constructor and no
                // fields or indices. Compare the two inferred types below.
                let right = self.infer(b, context)?;
                return Ok(Some((left, right)));
            }
            // A well-typed application of a checked theorem still has a
            // propositional type. Inference checks the arguments above.
            if !self.is_checked_lean_theorem_application(a) && !self.sort(&left, context)?.is_prop()
            {
                // A local's type may expose a checked singleton only after
                // reducing its projections or applying a type-level lambda.
                if !matches!(a, Expr::Var(_)) && !matches!(b, Expr::Var(_)) {
                    return Ok(None);
                }
                let Some(heads) = self
                    .lean_fieldless_type_heads
                    .as_ref()
                    .filter(|heads| !heads.is_empty())
                    .map(Arc::clone)
                else {
                    return Ok(None);
                };
                if !matches!(
                    left,
                    Expr::Apply(..)
                        | Expr::LeanProject(..)
                        | Expr::Global(_, _, _, Some(_))
                        | Expr::LeanUniverseInstance(_)
                ) {
                    return Ok(None);
                }
                let allowance = (self.remaining / 8).min(2_048);
                let reduced =
                    self.with_limited_checking(allowance, |kernel| kernel.whnf_in(&left, context));
                return match reduced {
                    Ok(reduced) if is_lean_fieldless_type(&reduced, &heads) => {
                        Ok(Some((reduced, self.infer(b, context)?)))
                    }
                    _ => Ok(None),
                };
            }
            let right = self.infer(b, context)?;
            if !self.is_checked_lean_theorem_application(b)
                && !self.sort(&right, context)?.is_prop()
            {
                return Ok(None);
            }
            Ok::<_, String>(Some((left, right)))
        })();
        self.type_comparison_probes += 1;
        let equal = match types {
            Ok(Some((left, right))) => self.equal_in(&left, &right, context),
            Ok(None) => Ok(false),
            // A batched charge can exceed the remaining steps without
            // zeroing the budget. Preserve that resource error as well.
            Err(error)
                if self.remaining == 0
                    || error == CHECKING_STEP_LIMIT
                    || error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT =>
            {
                Err(error)
            }
            Err(_) => Ok(false),
        };
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.by_type,
            initial - self.remaining,
            matches!(equal, Ok(true)),
        );
        let finished_at = self.checking_steps_used();
        if let Some(shape) = &compared_shape
            && let Some(tracker) = &mut self.cache_stats
        {
            tracker.conversion_miss(
                CacheKind::ConversionByType,
                ConversionWork {
                    steps: initial - self.remaining,
                    exclusive_steps: (initial - self.remaining)
                        - (self.nested_conversion_steps - nested),
                    finished_at,
                    exact_entries: self.exact_conversions.len(),
                },
                matches!(equal, Ok(true)),
                context,
                [a, b],
                || shape.nodes().map(MissOperands::Shapes),
            );
        }
        if matches!(equal, Ok(true))
            && initial - self.remaining >= 1024
            && let Some(shape) = compared_shape
        {
            self.shaped_conversions
                .remember(shape, a, b, &mut context.judgment_scope);
        }
        equal
    }
    fn fresh_binder<'a>(
        &self,
        terms: impl IntoIterator<Item = &'a Expr>,
        context: &'a KernelContext,
    ) -> KResult<u64> {
        let footprints = self
            .absent_in_beta_bodies
            .as_ref()
            .map(|cache| &cache.capture_footprints);
        fresh_with_footprints(terms, context, footprints)
    }

    fn equal_under_binder(
        &mut self,
        left_binder: u64,
        domain: &Expr,
        left_body: &Expr,
        right_binder: u64,
        right_body: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.lean_structures.is_some()
            && left_binder == right_binder
            && !context.contains_key(&left_binder)
            && !self.opening_binder_captures(left_binder, domain, context)
        {
            return self.equal_with_binder(left_body, right_body, left_binder, domain, context);
        }
        let fresh = self.fresh_binder([left_body, right_body, domain], context)?;
        let variable = Expr::Var(fresh);
        let left = substitute(left_body, left_binder, &variable);
        let right = substitute(right_body, right_binder, &variable);
        self.equal_with_binder(&left, &right, fresh, domain, context)
    }

    fn opening_binder_captures(
        &mut self,
        binder: u64,
        domain: &Expr,
        context: &KernelContext,
    ) -> bool {
        let mut occurrence = FreeVariable {
            variable: binder,
            absent: AddressSet::default(),
            footprints: self
                .absent_in_beta_bodies
                .as_ref()
                .map(|cache| &cache.capture_footprints),
        };
        // The domain can change between comparisons in the same context.
        if occurrence.occurs(domain) {
            return true;
        }
        let scope = context
            .judgment_scope
            .as_ref()
            .filter(|_| context.len() >= 8);
        let key = scope.map(|scope| (Arc::as_ptr(scope), context.let_scope, binder));
        if let Some((_, found)) = key.and_then(|key| self.binder_context_occurrences.get(&key)) {
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.binder_context_cache_hits += 1;
            }
            return *found;
        }

        let inherited = context
            .binder_parent
            .as_ref()
            .filter(|parent| parent.let_scope == context.let_scope)
            .and_then(|parent| {
                let key = (parent.scope.as_ptr(), parent.let_scope, binder);
                let (_, found) = self.binder_context_occurrences.get(&key)?;
                Some((parent.introduced, *found))
            });
        let mut scanned = 0;
        let found = if let Some((introduced, found)) = inherited {
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.binder_parent_cache_hits += 1;
            }
            if found {
                true
            } else {
                scanned = 1;
                occurrence.occurs(&context[&introduced])
            }
        } else {
            context
                .values()
                .chain(context.local_definitions.values().map(Arc::as_ref))
                .any(|term| {
                    scanned += 1;
                    occurrence.occurs(term)
                })
        };
        if let Some(tracker) = &mut self.cache_stats {
            tracker.stats.binder_context_terms_scanned += scanned;
        }
        if self.binder_context_occurrences.len() < 65_536
            && let Some((key, scope)) = key.zip(scope)
        {
            // The weak owner preserves identity even after the scope exits.
            self.binder_context_occurrences
                .insert(key, (Arc::downgrade(scope), found));
        }
        found
    }

    // A binder without a local value is determined by its parent scope,
    // identifier and immutable annotation. Local definitions enter a new
    // scope separately because their value also affects judgment results.
    fn enter_checked_binding(
        &mut self,
        context: &mut KernelContext,
        binder: u64,
        ty: &Expr,
    ) -> PreviousBinding {
        if self.lean_structures.is_none() {
            return context.enter_binding(binder, ty.clone());
        }
        let (annotation, children) = match ty {
            Expr::Var(id) => (BindingAnnotation::Variable(*id), None),
            Expr::Apply(f, a) => (
                BindingAnnotation::Application([Arc::as_ptr(f), Arc::as_ptr(a)]),
                Some([f, a]),
            ),
            _ => return context.enter_binding(binder, ty.clone()),
        };

        let parent = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
        let key = (Arc::as_ptr(parent), binder, annotation);
        let child = if let Some(scope) = self.binding_scopes.get(&key) {
            scope.child.clone()
        } else {
            let child = Arc::new(0);
            if self.binding_scopes.len() == BINDING_SCOPE_CAPACITY {
                let oldest = self
                    .binding_scope_order
                    .pop_front()
                    .expect("full scope cache");
                self.binding_scopes.remove(&oldest);
            }
            self.binding_scope_order.push_back(key);
            self.binding_scopes.insert(
                key,
                BindingScope {
                    _parent: parent.clone(),
                    _annotation: children.map(|children| children.map(Arc::downgrade)),
                    child: child.clone(),
                },
            );
            child
        };

        let previous = context.enter_binding(binder, ty.clone());
        context.judgment_scope = Some(child);
        if previous.ty.is_none()
            && context.len() > 8
            && let Some(parent) = previous.judgment_scope.as_ref()
        {
            context.binder_parent = Some(BinderParent {
                scope: Arc::downgrade(parent),
                let_scope: context.let_scope,
                introduced: binder,
            });
        }
        previous
    }

    fn equal_with_binder(
        &mut self,
        left: &Expr,
        right: &Expr,
        binder: u64,
        domain: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let previous = self.enter_checked_binding(context, binder, domain);
        let equal = self.equal_in(left, right, context);
        context.leave_binding(binder, previous);
        equal
    }
    fn equal_function_body(
        &mut self,
        binder: u64,
        domain: &Expr,
        body: &Expr,
        other: &Expr,
        context: &mut KernelContext,
        lambda_on_left: bool,
    ) -> KResult<bool> {
        // Conversion compares checked terms. Apply the neutral side to a
        // fresh variable so that existing references cannot become bound.
        let fresh = self.fresh_binder([body, other, domain], context)?;
        let body = substitute(body, binder, &Expr::Var(fresh));
        let applied = apply(other.clone(), Expr::Var(fresh));
        if lambda_on_left {
            self.equal_with_binder(&body, &applied, fresh, domain, context)
        } else {
            self.equal_with_binder(&applied, &body, fresh, domain, context)
        }
    }
    pub fn sort(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Sort> {
        let ty = self.infer(term, context)?;
        match self.whnf_in(&ty, context)? {
            Expr::Sort(s) => Ok(s),
            _ => Err("expected a type or proposition (sort mismatch)".into()),
        }
    }
    fn enable_checked_term_cache(&mut self) {
        self.checked_terms = Some(CheckedTerms {
            entries: BTreeSet::new(),
            remaining_nodes: 1_048_576,
            conversions: HashMap::new(),
            conversion_count: 0,
            remaining_conversion_nodes: 2_097_152,
            entry_signatures: HashSet::new(),
        });
    }

    pub fn check(&mut self, term: &Expr, ty: &Expr, context: &mut KernelContext) -> KResult<()> {
        let result = self.check_with_cache(term, ty, context);
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Check, context, &[term, ty]);
        }
        result
    }

    fn check_with_cache(
        &mut self,
        term: &Expr,
        ty: &Expr,
        context: &mut KernelContext,
    ) -> KResult<()> {
        if self.checked_terms.is_none() || !matches!(term, Expr::Apply(..) | Expr::Lambda(..)) {
            return self.check_inner(term, ty, context);
        }
        let canonical = self.lookup_canonical_judgment(JudgmentKind::Checking, term, ty, context);
        if matches!(canonical, Some(CanonicalLookup::Hit)) {
            self.tick()?;
            self.judgment_key_search.record_hit(JudgmentKind::Checking);
            self.record_cache_hit(CacheKind::Checking, false);
            return Ok(());
        }
        let had_entries = canonical.is_none()
            && self
                .checked_terms
                .as_ref()
                .is_some_and(|cache| !cache.entries.is_empty());
        // Let adaptive searches see every lookup until their visit budget settles.
        let signature = (had_entries && self.judgment_key_search.failed_at_limit.is_none())
            .then(|| judgment_signature(term, ty));
        let searched = had_entries
            && signature.is_none_or(|signature| {
                self.checked_terms
                    .as_ref()
                    .is_some_and(|cache| cache.entry_signatures.contains(&signature))
            });
        if signature.is_some()
            && !searched
            && let Some(stats) = self
                .judgment_key_search
                .activity_mut(JudgmentKind::Checking)
        {
            stats.filtered += 1;
        }
        let key = if searched {
            self.judgment_key_search
                .find(JudgmentKind::Checking, term, ty, context)
        } else {
            None
        };
        if let Some((key, _)) = &key
            && self
                .checked_terms
                .as_ref()
                .is_some_and(|cache| cache.entries.contains(key))
        {
            self.tick()?;
            self.judgment_key_search.record_hit(JudgmentKind::Checking);
            self.record_cache_hit(CacheKind::Checking, false);
            return Ok(());
        }
        let initial = self.remaining;
        let result = self.check_inner(term, ty, context);
        self.record_cache_miss(
            CacheKind::Checking,
            initial - self.remaining,
            result.is_ok(),
            context.judgment_scope.as_ref(),
            || match (term, ty) {
                (Expr::Apply(lf, la), Expr::Apply(rf, ra)) => {
                    Some(MissOperands::Pair([lf, la, rf, ra]))
                }
                _ => None,
            },
        );
        result?;
        if let Some(query) = canonical {
            if initial - self.remaining >= 128 {
                self.remember_canonical_judgment(
                    JudgmentKind::Checking,
                    term,
                    ty,
                    context,
                    query,
                    initial - self.remaining,
                );
            }
            return Ok(());
        }
        if initial - self.remaining >= 128
            && let Some(cache) = &mut self.checked_terms
            && cache.entries.len() < 8192
            && let Some((key, nodes)) = if searched {
                key
            } else {
                self.judgment_key_search
                    .find(JudgmentKind::Checking, term, ty, context)
            }
            && nodes <= cache.remaining_nodes
            && cache.entries.insert(key)
        {
            cache.remaining_nodes -= nodes;
            cache
                .entry_signatures
                .insert(signature.unwrap_or_else(|| judgment_signature(term, ty)));
        }
        Ok(())
    }

    fn check_inner(&mut self, term: &Expr, ty: &Expr, context: &mut KernelContext) -> KResult<()> {
        // The source adapter supplies explicit lambda annotations. Check them
        // bidirectionally against the expected dependent Pi, then its body.
        if let Expr::Lambda(v, a, body) = term {
            self.sort(a, context)?;
            if let Expr::Pi(w, domain, result) = self.whnf_in(ty, context)? {
                if !self.equal_in(a, &domain, context)? {
                    return Err("lambda domain mismatch".into());
                }
                let (binder, body) = avoid_shadowing_captured_names(*v, a, body, context)?;
                let previous = self.enter_checked_binding(context, binder, a);
                let checked =
                    self.check(&body, &substitute(&result, w, &Expr::Var(binder)), context);
                context.leave_binding(binder, previous);
                return checked;
            }
        }
        let actual = self.infer(term, context)?;
        if self.equal_in(&actual, ty, context)? {
            Ok(())
        } else {
            Err("logical term type mismatch".into())
        }
    }
    fn infer_elimination(&mut self, e: &Elimination, context: &mut KernelContext) -> KResult<Expr> {
        let scrutinee_ty = self.infer(&e.scrutinee, context)?;
        let scrutinee_ty = self.whnf_in(&scrutinee_ty, context)?;
        let (head, args) = spine(&scrutinee_ty);
        if !self.equal(head, &e.family)? {
            return Err("elimination scrutinee family mismatch".into());
        }
        if args.len() < e.parameters || e.branches.len() != e.constructors.len() {
            return Err("elimination arity mismatch".into());
        }
        let mut motive_application = (*e.motive).clone();
        for arg in args.iter().skip(e.parameters) {
            motive_application = apply(motive_application, (*arg).clone());
        }
        let result = apply(motive_application, (*e.scrutinee).clone());
        let result_sort = self.sort(&result, context)?;
        let mut family_sort = self.infer(&scrutinee_ty, context)?;
        family_sort = self.whnf_in(&family_sort, context)?;
        if e.lean_k.is_some()
            && (!matches!(&family_sort, Expr::Sort(Sort::Lean(level)) if *level == Level::number(0))
                || e.constructors.len() != 1)
        {
            return Err("Lean K elimination requires a singleton proposition".into());
        }
        if matches!(&family_sort, Expr::Sort(Sort::Lean(level)) if !level.is_positive())
            && !result_sort.is_prop()
            && !e.lean_large_elimination
            && e.lean_k.is_none()
        {
            return Err("Lean proposition elimination requires a propositional motive".into());
        }
        if matches!(family_sort, Expr::Sort(Sort::Prop)) && !result_sort.is_prop() && !e.equality {
            return Err("general Prop elimination into Type is unsupported".into());
        }
        let Expr::Global(_, levels, _, None) = &*e.family else {
            return Err("invalid elimination family".into());
        };
        let mut first_field = None;
        for ((name, ctor_ty), branch) in e.constructors.iter().zip(&e.branches) {
            let mut ty = ctor_ty.clone();
            let mut ctor = Expr::Global(name.clone(), levels.clone(), Arc::new(ty.clone()), None);
            for arg in args.iter().take(e.parameters) {
                let Expr::Pi(v, _, rest) = self.whnf_in(&ty, context)? else {
                    return Err("missing constructor parameter".into());
                };
                ty = substitute(&rest, v, arg);
                ctor = apply(ctor, (*arg).clone());
            }
            if e.lean_k.is_some() && matches!(ty, Expr::Pi(..)) {
                return Err("Lean K elimination requires a constructor without fields".into());
            }
            let mut fields = vec![];
            // Every branch starts in the same outer scope. Compute its fresh
            // range once, sharing the search across constructor telescopes.
            let mut fresh = match first_field {
                Some(first) => first,
                None => {
                    let first = self.fresh_binder(e.terms(), context)?;
                    first_field = Some(first);
                    first
                }
            };
            while let Expr::Pi(old, a, b) = ty {
                let v = fresh;
                fresh = fresh.checked_add(1).ok_or("binder identity overflow")?;
                fields.push((v, Arc::unwrap_or_clone(a)));
                ctor = apply(ctor, Expr::Var(v));
                ty = substitute(&b, old, &Expr::Var(v));
            }
            let (ctor_head, ctor_args) = spine(&ty);
            if !self.equal(ctor_head, &e.family)? || ctor_args.len() != args.len() {
                return Err("constructor result family mismatch".into());
            }
            let mut expected = (*e.motive).clone();
            for arg in ctor_args.iter().skip(e.parameters) {
                expected = apply(expected, (*arg).clone());
            }
            expected = apply(expected, ctor);

            // These field IDs are fresh in the outer context. Pop them and
            // restore the judgment scope before checking the branch itself.
            let outer_scope = context.judgment_scope.take();
            let outer_binder_parent = context.binder_parent.take();
            let outer_maximum = context.maximum_binding_id.get();
            for (field, ty) in &fields {
                context.set_binding_type(*field, ty.clone());
            }
            let check_fields = (|| {
                if let Some(pairs) = &e.lean_k {
                    if pairs.len() != args.len() - e.parameters {
                        return Err("Lean K elimination index arity mismatch".into());
                    }
                    let actual_indices = ctor_args.iter().zip(&args).skip(e.parameters);
                    for ((left, right), (ctor_index, major_index)) in
                        pairs.iter().zip(actual_indices)
                    {
                        if !self.equal_in(left, ctor_index, context)?
                            || !self.equal_in(right, major_index, context)?
                        {
                            return Err("Lean K elimination indices mismatch".into());
                        }
                    }
                }
                self.sort(&expected, context)
            })();
            for (field, _) in &fields {
                context.types.remove(field);
            }
            context.judgment_scope = outer_scope;
            context.binder_parent = outer_binder_parent;
            context.maximum_binding_id.set(outer_maximum);
            check_fields?;
            for (v, a) in fields.into_iter().rev() {
                expected = Expr::Pi(v, Arc::new(a), Arc::new(expected));
            }
            self.check(branch, &expected, context)?;
        }
        Ok(result)
    }
    fn specialize_projection_telescope(
        &mut self,
        info: &Arc<Projection>,
        levels: &[Level],
        field: Option<(usize, usize)>,
    ) -> KResult<PreparedProjection> {
        const MAX_ENTRIES: usize = 128;
        const MAX_RETAINED_VISITS: usize = 65_536;
        let key = Arc::as_ptr(info);
        let cache = &mut self.projection_telescopes;
        if let Some((_, instances)) = cache.instances.get_mut(&key)
            && let Some(telescope) = instances.get_mut(levels)
        {
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.projection_telescope_hits += 1;
            }
            return Ok(telescope.prepare_field(
                field,
                &mut cache.field_plans,
                self.cache_stats.as_mut().map(|tracker| &mut tracker.stats),
            ));
        }
        let mut visits = 0;
        let telescope = info.constructor_type.instantiate_with(
            &info
                .universes
                .iter()
                .cloned()
                .zip(levels.iter().cloned())
                .collect(),
            &mut |_| {
                visits += 1;
                Ok(())
            },
        )?;
        if let Some(tracker) = &mut self.cache_stats {
            tracker.stats.projection_telescope_instantiations += 1;
        }
        if cache.entries == MAX_ENTRIES || visits > MAX_RETAINED_VISITS - cache.visits {
            return Ok(PreparedProjection::Telescope(telescope));
        }
        // The constructor telescope is closed in term variables. The
        // receiver and parameters are substituted at each use.
        let mut telescope = ProjectionTelescope {
            term: telescope,
            fields: HashMap::new(),
        };
        let result = telescope.prepare_field(
            field,
            &mut cache.field_plans,
            self.cache_stats.as_mut().map(|tracker| &mut tracker.stats),
        );
        let (_, instances) = cache
            .instances
            .entry(key)
            .or_insert_with(|| (info.clone(), HashMap::new()));
        instances.insert(levels.to_vec(), telescope);
        cache.entries += 1;
        cache.visits += visits;
        Ok(result)
    }

    fn infer_lean_projection(
        &mut self,
        t: &Expr,
        field: usize,
        info: &Arc<Projection>,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        if field >= info.fields {
            return Err("Lean projection field out of range".into());
        }
        let ty = self.infer(t, context)?;
        let ty = self.whnf_in(&ty, context)?;
        let (head, parameters) = spine(&ty);
        let Expr::Global(name, levels, _, None) = head else {
            return Err("Lean projection requires a structure".into());
        };
        if *name != info.family
            || parameters.len() != info.parameters
            || levels.len() != info.universes.len()
        {
            return Err("Lean projection structure type mismatch".into());
        }
        let focus = info
            .parameters
            .checked_add(field)
            .filter(|prefix| !info.proof_only && (2..=128).contains(prefix))
            .map(|prefix| (field, prefix));
        let mut telescope = match self.specialize_projection_telescope(info, levels, focus)? {
            PreparedProjection::Field(plan) => return Ok(plan.instantiate(&parameters, t, info)),
            PreparedProjection::Telescope(telescope) => telescope,
        };
        if !info.proof_only && (!parameters.is_empty() || field != 0) {
            // A closed field domain does not need any of the preceding
            // arguments. Look through the telescope once without copying or
            // substituting into its suffix after each binder.
            let field_type =
                (0..parameters.len() + field).try_fold(&telescope, |tail, _| match tail {
                    Expr::Pi(_, _, body) => Some(body.as_ref()),
                    _ => None,
                });
            if let Some(Expr::Pi(_, domain, _)) = field_type
                && is_small_closed_term(domain)
            {
                return Ok(domain.as_ref().clone());
            }
        }
        for parameter in parameters {
            let Expr::Pi(binder, _, body) = telescope else {
                return Err("incomplete Lean projection parameter telescope".into());
            };
            telescope = substitute(&body, binder, parameter);
        }
        for index in 0..field {
            let Expr::Pi(binder, ty, body) = telescope else {
                return Err("incomplete Lean projection field telescope".into());
            };
            // Proof irrelevance permits the preceding projections to stand
            // for the corresponding constructor arguments in a Prop motive.
            if info.proof_only && !self.sort(&ty, context)?.is_prop() {
                return Err("Lean propositional projection requires a proof-valued prefix".into());
            }
            let prior = Expr::LeanProject(Box::new(t.clone()), index, info.clone());
            telescope = substitute(&body, binder, &prior);
        }
        let Expr::Pi(_, ty, _) = telescope else {
            return Err("incomplete Lean projection field telescope".into());
        };
        if info.proof_only && !self.sort(&ty, context)?.is_prop() {
            return Err("Lean propositional projection field is not a proof".into());
        }
        Ok(Arc::unwrap_or_clone(ty))
    }

    pub fn infer(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Expr> {
        let result = self.infer_with_cache(term, context);
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Infer, context, &[term]);
        }
        result
    }

    fn infer_with_cache(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Expr> {
        let Expr::Apply(function, argument) = term else {
            return self.infer_inner(term, context);
        };
        if self.lean_structures.is_none() {
            return self.infer_inner(term, context);
        }
        if let Some(ty) = self.lean_numeral_type(function, argument).cloned() {
            self.tick()?;
            if let Some(tracker) = &mut self.cache_stats {
                tracker.stats.certified_numeral_type_hits += 1;
            }
            return Ok(ty);
        }
        let operands = [function, argument];
        let roots = operands.map(Arc::as_ptr);
        if let Some(scope) = &context.judgment_scope
            && let Some(entry) = self.exact_inferences.get(&(Arc::as_ptr(scope), roots))
        {
            // Inference may have used conversion while checking arguments.
            // A WHNF that consumes this result must respect that dependency.
            let ty = entry.ty.clone();
            self.whnf_used_conversion = true;
            self.tick()?;
            self.record_cache_hit(CacheKind::Inference, false);
            return Ok(ty);
        }
        if let Some(scope) = &context.judgment_scope
            && let Some(ty) = self
                .shaped_inferences
                .as_deref_mut()
                .and_then(|memo| memo.inferred(term, scope))
                .cloned()
        {
            self.whnf_used_conversion = true;
            self.tick()?;
            self.record_cache_hit(CacheKind::Inference, true);
            return Ok(ty);
        }
        let initial = self.remaining;
        let ty = self.infer_inner(term, context);
        self.record_cache_miss(
            CacheKind::Inference,
            initial - self.remaining,
            ty.is_ok(),
            context.judgment_scope.as_ref(),
            || Some(MissOperands::Application(operands)),
        );
        let ty = ty?;
        if initial - self.remaining >= 64 {
            let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
            if let Some(memo) = &mut self.shaped_inferences {
                memo.remember(term, scope, &ty);
            }
            let key = (Arc::as_ptr(scope), roots);
            if !self.exact_inferences.contains_key(&key) {
                if self.exact_inferences.len() == EXACT_INFERENCE_CAPACITY {
                    let oldest = self
                        .inference_order
                        .pop_front()
                        .expect("full inference cache");
                    self.exact_inferences.remove(&oldest);
                }
                self.inference_order.push_back(key);
                self.exact_inferences.insert(
                    key,
                    ExactInference {
                        _context: scope.clone(),
                        _operands: operands.map(Arc::downgrade),
                        ty: ty.clone(),
                    },
                );
            }
        }
        Ok(ty)
    }

    fn infer_lambda_chain(
        &mut self,
        id: u64,
        domain: &Expr,
        body: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.sort(domain, context)?;
        let (binder, body) = avoid_shadowing_captured_names(id, domain, body, context)?;
        let previous = self.enter_checked_binding(context, binder, domain);
        let result = match body.as_ref() {
            Expr::Lambda(id, domain, body) => self
                .tick()
                .and_then(|()| self.infer_lambda_chain(*id, domain, body, context)),
            body => self.infer(body, context),
        };
        context.leave_binding(binder, previous);
        Ok(Expr::Pi(
            binder,
            Arc::new(domain.clone()),
            Arc::new(result?),
        ))
    }

    fn substitute_application_result(
        &mut self,
        result: Arc<Expr>,
        variable: u64,
        value: &Arc<Expr>,
    ) -> Expr {
        let Some(absent) = &mut self.absent_in_application_results else {
            let updated = if self.share_application_result_arguments {
                Substitution::<false>::new_shared(variable, value, false, None)
                    .batch_captures(self.batch_reduction_captures)
                    .run(&result)
            } else {
                Substitution::<false>::new(variable, value, false, None)
                    .batch_captures(self.batch_reduction_captures)
                    .run(&result)
            };
            return updated.unwrap_or_else(|| Arc::unwrap_or_clone(result));
        };
        absent.substitute(result, variable, value, self.batch_reduction_captures)
    }

    fn infer_inner(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Expr> {
        self.tick()?;
        match term {
            Expr::Product(ts) => {
                let mut level = Level::number(0);
                for t in ts {
                    let Sort::Type(l) = self.sort(t, context)? else {
                        return Err("logical tuple fields must be Type, not Prop".into());
                    };
                    level.accumulate_maximum(&l);
                }
                Ok(Expr::Sort(Sort::Type(level.canonical())))
            }
            Expr::Tuple(ts) => {
                let ty = Expr::Product(
                    ts.iter()
                        .map(|t| self.infer(t, context))
                        .collect::<KResult<_>>()?,
                );
                self.sort(&ty, context)?;
                Ok(ty)
            }
            Expr::Project(t, i) => {
                let ty = self.infer(t, context)?;
                let Expr::Product(ts) = self.whnf_in(&ty, context)? else {
                    return Err("logical projection requires a tuple".into());
                };
                ts.get(*i)
                    .cloned()
                    .ok_or("tuple projection out of bounds".into())
            }
            Expr::LeanProject(t, field, info) => {
                self.infer_lean_projection(t, *field, info, context)
            }
            Expr::Eliminate(e) => self.infer_elimination(e, context),
            Expr::Fix(v, ty, body) => {
                self.sort(ty, context)?;
                let (binder, opened) = avoid_shadowing_captured_names(*v, ty, body, context)?;
                let previous = self.enter_checked_binding(context, binder, ty);
                let checked = self.check(&opened, ty, context);
                context.leave_binding(binder, previous);
                checked?;
                self.checked_structural_index(*v, body)?;
                Ok(ty.as_ref().clone())
            }
            Expr::Sort(Sort::Prop) => Ok(Expr::Sort(Sort::Type(Level::number(1)))),
            Expr::Sort(Sort::Type(l)) => Ok(Expr::Sort(Sort::Type(l.successor()?))),
            Expr::Sort(Sort::Lean(l)) => Ok(Expr::Sort(Sort::Lean(l.successor()?))),
            Expr::Var(v) => context
                .get(v)
                .cloned()
                .ok_or("unbound kernel variable".into()),
            Expr::Global(_, _, ty, _) => Ok((**ty).clone()),
            Expr::LeanNat(_, info) => Ok(info.family.clone()),
            Expr::LeanString(_, ty) => Ok(ty.as_ref().clone()),
            Expr::LeanNatOperation(info) => Ok(info.ty.as_ref().clone()),
            Expr::LeanUniverseInstance(body) => {
                let instantiated = self.specialize_lean_instance(body)?;
                self.infer(&instantiated, context)
            }
            Expr::LeanQuotElim(_, _, _, ty) => Ok(ty.as_ref().clone()),
            Expr::LeanNestedRec(group, member, level) => {
                let member = group
                    .members
                    .get(*member)
                    .ok_or("invalid nested recursor member")?;
                member.ty.instantiate(&BTreeMap::from([(
                    group.motive_universe.clone(),
                    level.clone(),
                )]))
            }
            Expr::Pi(v, a, b) => {
                let domain = self.sort(a, context)?;
                let (binder, body) = avoid_shadowing_captured_names(*v, a, b, context)?;
                let previous = self.enter_checked_binding(context, binder, a);
                let result = self.sort(&body, context);
                context.leave_binding(binder, previous);
                let result = result?;
                let sort = match (domain, result) {
                    (Sort::Lean(a), Sort::Lean(b)) => Sort::Lean(a.imax(&b)),
                    (Sort::Lean(_), _) | (_, Sort::Lean(_)) => {
                        return Err("mixed Felis and Lean sorts in a function type".into());
                    }
                    (_, Sort::Prop) => Sort::Prop,
                    // Forming a function type over proofs is not eliminating
                    // a proof. Elimination itself enforces the Prop boundary.
                    (Sort::Prop, Sort::Type(b)) => Sort::Type(b),
                    (Sort::Type(a), Sort::Type(b)) => Sort::Type(a.into_maximum(b)),
                };
                Ok(Expr::Sort(sort))
            }
            Expr::Lambda(v, a, b) => {
                let pi = self.infer_lambda_chain(*v, a, b, context)?;
                // Sorting the full inferred telescope checks every resulting
                // function type once, including the innermost result type.
                self.sort(&pi, context)?;
                Ok(pi)
            }
            Expr::Apply(f, a) => {
                let ft = match self.infer(f, context)? {
                    pi @ Expr::Pi(..) => {
                        // A Pi is already in weak-head normal form. Charge
                        // that visit and keep its owned domain and result.
                        if self.whnf_depth == 0 {
                            return Err(WHNF_DEPTH_LIMIT.into());
                        }
                        self.tick()?;
                        pi
                    }
                    other => self.whnf_in(&other, context)?,
                };
                let Expr::Pi(v, domain, result) = ft else {
                    return Err("application of a non-function logical term".into());
                };
                self.check(a, &domain, context)?;
                Ok(self.substitute_application_result(result, v, a))
            }
            Expr::Let(v, ty, value, body) => {
                let sort = self.sort(ty, context)?;
                self.check(value, ty, context)?;
                if self.lean_structures.is_some()
                    && sort.is_prop()
                    && !self.use_proof_let_definitions
                {
                    self.abstract_proof_let_seen = true;
                    // A body that typechecks with an abstract proof remains
                    // valid after substitution. This avoids rechecking the
                    // proof at every use of the let-bound variable.
                    let (binder, opened) = avoid_shadowing_captured_names(*v, ty, body, context)?;
                    let previous = context.enter_binding(binder, ty.as_ref().clone());
                    let nested = std::mem::replace(&mut self.in_abstract_proof_let, true);
                    // Nested proof lets already draw from the outer probe.
                    // Reserve its fallback share only once.
                    let allowance = if nested {
                        self.remaining
                    } else if self.single_argument_known_proofs {
                        // In the wider memo range, let the abstract search
                        // reuse more judgments before trying substitution.
                        self.remaining - self.remaining / 16
                    } else {
                        self.remaining - self.remaining / 4
                    };
                    let reserved = self.reserve_checking_steps(allowance);
                    let inferred = self.infer(&opened, context);
                    self.release_checking_steps(reserved);
                    self.in_abstract_proof_let = nested;
                    context.leave_binding(binder, previous);
                    if let Ok(ty) = inferred {
                        return Ok(substitute(&ty, binder, value));
                    }
                    // Some terms need to compute with the actual witness.
                }
                if self.lean_structures.is_some()
                    && (!sort.is_prop() || self.use_proof_let_definitions)
                {
                    // The value was checked in the outer context. Rename a
                    // shadowing binder so that its value still sees the outer
                    // binding. Otherwise the existing body can be borrowed.
                    let (binder, opened) = if context.contains_key(v) {
                        let binder = self
                            .fresh_binder([ty.as_ref(), value.as_ref(), body.as_ref()], context)?;
                        (binder, Cow::Owned(substitute(body, *v, &Expr::Var(binder))))
                    } else {
                        (*v, Cow::Borrowed(body.as_ref()))
                    };
                    let scope = self
                        .next_let_scope
                        .checked_add(1)
                        .ok_or("local definition scope overflow")?;
                    self.next_let_scope = scope;
                    let previous_scope = std::mem::replace(&mut context.let_scope, scope);
                    let previous = context.enter_binding(binder, ty.as_ref().clone());
                    context
                        .local_definitions
                        .insert(binder, Arc::new(value.as_ref().clone()));
                    let inferred = self.infer(&opened, context);
                    context.local_definitions.remove(&binder);
                    context.leave_binding(binder, previous);
                    context.let_scope = previous_scope;
                    return Ok(substitute(&inferred?, binder, value));
                }
                self.infer(&substitute(body, *v, value), context)
            }
        }
    }
}

fn structural_index(rec: u64, body: &Expr) -> KResult<usize> {
    let mut parameters = vec![];
    let mut term = body;
    while let Expr::Lambda(v, _, b) = term {
        parameters.push(*v);
        term = b;
    }
    for (index, root) in parameters.iter().enumerate() {
        if RecursionGuard::new(rec, index).visit(
            body,
            &BTreeSet::from([*root]),
            &BTreeMap::new(),
            0,
        ) {
            return Ok(index);
        }
    }
    Err("recursive logical definition is not structurally decreasing".into())
}
fn is_smaller(term: &Expr, smaller: &BTreeMap<u64, usize>) -> bool {
    let (head, arguments) = spine(term);
    matches!(head, Expr::Var(id) if smaller.get(id) == Some(&arguments.len()))
}

// Retain verified pieces of the immutable input DAG within one decreasing
// argument check. Branch fields and let aliases can change that judgment.
struct RecursionGuard {
    recursor: u64,
    argument: usize,
    next_scope: usize,
    checked: HashSet<(*const Expr, usize)>,
    #[cfg(test)]
    visited: usize,
}

impl RecursionGuard {
    fn new(recursor: u64, argument: usize) -> Self {
        Self {
            recursor,
            argument,
            next_scope: 0,
            checked: HashSet::new(),
            #[cfg(test)]
            visited: 0,
        }
    }

    fn scope(&mut self) -> usize {
        self.next_scope += 1;
        self.next_scope
    }

    fn shared(
        &mut self,
        term: &Arc<Expr>,
        known: &BTreeSet<u64>,
        smaller: &BTreeMap<u64, usize>,
        scope: usize,
    ) -> bool {
        if Arc::strong_count(term) == 1 || !term.has_scoped_children() {
            return self.visit(term, known, smaller, scope);
        }
        let key = (Arc::as_ptr(term), scope);
        if self.checked.contains(&key) {
            return true;
        }
        if !self.visit(term, known, smaller, scope) {
            return false;
        }
        // The root owns these allocations until the check finishes.
        // Further shared nodes can still be checked if the memo is full.
        if self.checked.len() < 65_536 {
            self.checked.insert(key);
        }
        true
    }

    fn visit(
        &mut self,
        term: &Expr,
        known: &BTreeSet<u64>,
        smaller: &BTreeMap<u64, usize>,
        scope: usize,
    ) -> bool {
        #[cfg(test)]
        {
            self.visited += 1;
        }
        match term {
            Expr::Product(ts) | Expr::Tuple(ts) => {
                ts.iter().all(|t| self.visit(t, known, smaller, scope))
            }
            Expr::Project(t, _) | Expr::LeanProject(t, _, _) => {
                self.visit(t, known, smaller, scope)
            }
            Expr::Var(v) => *v != self.recursor,
            Expr::Apply(..) => {
                let mut head = term;
                let mut args = Vec::new();
                while let Expr::Apply(function, argument) = head {
                    args.push(argument);
                    head = function;
                }
                args.reverse();
                // Visiting every function prefix would collect the same
                // spine repeatedly as its length grows.
                let allowed = if matches!(head, Expr::Var(v) if *v == self.recursor) {
                    args.get(self.argument)
                        .is_some_and(|arg| is_smaller(arg, smaller))
                } else {
                    self.visit(head, known, smaller, scope)
                };
                allowed
                    && args
                        .into_iter()
                        .all(|arg| self.shared(arg, known, smaller, scope))
            }
            Expr::Pi(_, a, b) | Expr::Lambda(_, a, b) | Expr::Fix(_, a, b) => {
                self.shared(a, known, smaller, scope) && self.shared(b, known, smaller, scope)
            }
            Expr::Let(v, t, a, b) => {
                if !self.visit(t, known, smaller, scope) || !self.visit(a, known, smaller, scope) {
                    return false;
                }
                if let Expr::Var(x) = &**a {
                    let known_alias = known.contains(x) && !known.contains(v);
                    let smaller_arity = smaller
                        .get(x)
                        .filter(|arity| smaller.get(v) != Some(*arity));
                    if known_alias || smaller_arity.is_some() {
                        let mut known = known.clone();
                        let mut smaller = smaller.clone();
                        if known_alias {
                            known.insert(*v);
                        }
                        if let Some(arity) = smaller_arity {
                            smaller.insert(*v, *arity);
                        }
                        let scope = self.scope();
                        return self.visit(b, &known, &smaller, scope);
                    }
                }
                self.visit(b, known, smaller, scope)
            }
            Expr::Eliminate(e) => {
                if !self.visit(&e.motive, known, smaller, scope)
                    || !self.visit(&e.scrutinee, known, smaller, scope)
                    || e.lean_k.as_ref().is_some_and(|pairs| {
                        pairs.iter().any(|(left, right)| {
                            !self.visit(left, known, smaller, scope)
                                || !self.visit(right, known, smaller, scope)
                        })
                    })
                {
                    return false;
                }
                let matched = matches!(&*e.scrutinee, Expr::Var(v) if known.contains(v))
                    || is_smaller(&e.scrutinee, smaller);
                for ((_, ct), branch) in e.constructors.iter().zip(&e.branches) {
                    let mut ty = ct;
                    for _ in 0..e.parameters {
                        let Expr::Pi(_, _, b) = ty else {
                            return false;
                        };
                        ty = b;
                    }
                    let mut b = branch;
                    let mut branch_smaller = Cow::Borrowed(smaller);
                    while let Expr::Pi(_, field, rest) = ty {
                        let Expr::Lambda(v, _, body) = b else {
                            return false;
                        };
                        if matched {
                            let mut arity = 0;
                            let mut result = &**field;
                            while let Expr::Pi(_, _, body) = result {
                                arity += 1;
                                result = body;
                            }
                            let head = application_head(result);
                            if matches!(head, Expr::Global(name, _, _, _)
                                if matches!(&*e.family, Expr::Global(family, _, _, _) if name == family))
                                && branch_smaller.get(v) != Some(&arity)
                            {
                                branch_smaller.to_mut().insert(*v, arity);
                            }
                        }
                        ty = rest;
                        b = body;
                    }
                    let branch_scope = if matches!(branch_smaller, Cow::Owned(_)) {
                        self.scope()
                    } else {
                        scope
                    };
                    if !self.visit(b, known, &branch_smaller, branch_scope) {
                        return false;
                    }
                }
                true
            }
            _ => true,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn structural_guard_checks_shared_arguments_once_per_scope() {
        let head = Arc::new(Expr::Var(100));
        for layers in [8, 16, 24] {
            let mut term = Arc::new(Expr::Apply(head.clone(), Arc::new(Expr::Var(7))));
            for _ in 0..layers {
                let prefix = Arc::new(Expr::Apply(head.clone(), term.clone()));
                term = Arc::new(Expr::Apply(prefix, term));
            }
            let mut guard = RecursionGuard::new(9, 0);
            assert!(guard.visit(&term, &BTreeSet::new(), &BTreeMap::new(), 0));
            assert_eq!(guard.visited, 2 * layers + 3);
        }

        let call = Arc::new(Expr::Apply(Arc::new(Expr::Var(9)), Arc::new(Expr::Var(3))));
        let alias = Expr::Let(
            3,
            Box::new(Expr::Sort(Sort::Prop)),
            Box::new(Expr::Var(2)),
            Box::new(Expr::Apply(head.clone(), call.clone())),
        );
        let term = Expr::Tuple(vec![alias.clone(), Expr::Apply(head, call)]);
        let known = BTreeSet::new();
        let smaller = BTreeMap::from([(2, 0)]);
        assert!(RecursionGuard::new(9, 0).visit(&alias, &known, &smaller, 0));
        assert!(!RecursionGuard::new(9, 0).visit(&term, &known, &smaller, 0));
    }

    #[test]
    fn cached_maximum_preserves_fresh_names_and_overflow() {
        let ty = Arc::new(Expr::Sort(Sort::Prop));
        let compatible = |identifier, sibling| {
            let term = Arc::new(Expr::Let(
                91,
                Box::new(Expr::Var(1)),
                Box::new(Expr::Var(2)),
                Box::new(Expr::Lambda(
                    identifier,
                    ty.clone(),
                    Arc::new(Expr::Lambda(identifier, ty.clone(), Arc::new(Expr::Var(3)))),
                )),
            ));
            let combined = Expr::Apply(term.clone(), Arc::new(Expr::Var(sibling)));
            let mut footprints = CaptureFootprints::default();
            assert!(footprints.absent(&term, 4));
            assert_eq!(footprints.known_maximum(&term), Some(identifier));
            let context = KernelContext::from([(1, Expr::Var(102))]);
            let direct = fresh_for_comparison([&combined], &context);
            let cached = fresh_with_footprints([&combined], &context, Some(&footprints));
            assert_eq!(cached, direct);
            cached
        };
        assert_eq!(compatible(100, 6).unwrap(), 103);
        assert_eq!(compatible(120, 6).unwrap(), 121);
        assert_eq!(compatible(120, 700).unwrap(), 701);
        assert_eq!(
            compatible(u64::MAX, 6).unwrap_err(),
            "binder identity overflow"
        );
    }

    #[test]
    fn fresh_name_context_maximum_tracks_binding_updates_and_shadowing() {
        let mut context = KernelContext::from([(3, Expr::Var(70)), (5, Expr::Var(31))]);
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 71);

        let added = context.enter_binding(40, Expr::Var(100));
        assert_eq!(context.maximum_binding_id.get(), Some(100));
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 101);

        let shadowed = context.enter_binding(40, Expr::Var(9));
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 71);
        context.leave_binding(40, shadowed);
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 101);
        context.leave_binding(40, added);
        assert_eq!(
            fresh_for_comparison([&Expr::Var(90)], &context).unwrap(),
            91
        );

        context.insert(3, Expr::Var(20));
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 32);
        context.remove(&5);
        assert_eq!(fresh_for_comparison([], &context).unwrap(), 21);
    }

    #[test]
    fn substitution_reuses_a_completed_capture_footprint_for_another_name() {
        let term = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
        let retained = term.clone();
        let mut cache = AbsentVariables::new(true);
        assert!(!cache.contains(&term, 99));
        assert!(cache.capture_footprints.absent(&term, 98));
        assert!(cache.contains(&term, 99));
        assert!(!cache.contains(&term, 1));
        assert_eq!(cache.hits, 0);
        assert_eq!(cache.activity.unwrap().footprint_hits, 1);
        assert_eq!(Arc::strong_count(&retained), 2);
    }

    #[test]
    fn lexical_scan_reuses_a_child_footprint_without_losing_free_names() {
        let ty = Arc::new(Expr::Sort(Sort::Prop));
        let child = Arc::new(apply(Expr::Var(4), Expr::Var(7)));
        let wrapped = Expr::Apply(ty.clone(), child.clone());
        let mut footprints = CaptureFootprints::default();
        assert!(footprints.absent(&child, 8));
        assert!(footprints.known_absent(&child, 8));
        assert!(!free_with_footprints(&wrapped, 8, Some(&footprints)));
        assert!(free_with_footprints(&wrapped, 7, Some(&footprints)));

        let shadowed = Expr::Lambda(7, ty.clone(), Arc::new(wrapped.clone()));
        assert!(!free_with_footprints(&shadowed, 7, Some(&footprints)));
        let body = Expr::Lambda(7, ty, Arc::new(Expr::Var(1)));
        let mut substitution = Substitution::<false>::new(1, &wrapped, false, None);
        substitution.capture_footprints = Some(&footprints);
        let changed = substitution.run(&body).unwrap();
        assert!(matches!(&changed, Expr::Lambda(binder, ..) if *binder != 7));
        assert!(free(&changed, 7));
    }

    #[test]
    fn plain_substitution_reuses_a_completed_body_footprint() {
        let body = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
        let root = Expr::Apply(body.clone(), Arc::new(Expr::Var(3)));
        let replacement = Expr::Var(4);
        let mut footprints = CaptureFootprints::default();
        assert!(footprints.absent(&body, 3));

        let mut substitution = Substitution::<false>::new(3, &replacement, false, None);
        substitution.capture_footprints = Some(&footprints);
        let Some(Expr::Apply(unchanged, updated)) = substitution.run(&root) else {
            panic!("substitution should replace the free variable");
        };
        assert!(Arc::ptr_eq(&unchanged, &body));
        assert!(matches!(updated.as_ref(), Expr::Var(4)));
        assert!(substitution.shared_cache_is_empty());

        let mut substitution = Substitution::<false>::new(2, &replacement, false, None);
        substitution.capture_footprints = Some(&footprints);
        assert!(substitution.run(&root).is_some());
    }

    #[test]
    fn capture_footprint_does_not_skip_a_genuine_capture() {
        let body = Arc::new(Expr::Lambda(
            3,
            Arc::new(Expr::Sort(Sort::Prop)),
            Arc::new(Expr::Var(1)),
        ));
        let replacement = Arc::new(apply(Expr::Var(3), Expr::Var(4)));
        let changed = AbsentVariables::default().substitute(body, 1, &replacement, true);
        assert!(matches!(&changed, Expr::Lambda(name, ..) if *name != 3));
        assert!(free(&changed, 3));
    }
    fn prop() -> Expr {
        Expr::Sort(Sort::Prop)
    }
    fn var(v: u64) -> Box<Expr> {
        Box::new(Expr::Var(v))
    }

    fn shared_var(v: u64) -> Arc<Expr> {
        Arc::new(Expr::Var(v))
    }
    #[test]
    fn reduction_candidates_preserve_order_and_charge_skipped_pairs() {
        let left = Expr::Var(1);
        let first = apply(Expr::Var(2), Expr::Var(3));
        let other_arity = apply(first.clone(), Expr::Var(4));
        let other_head = apply(Expr::Var(5), Expr::Var(3));
        let query = apply(Expr::Var(2), Expr::Var(6));
        let mut candidates = ReductionCandidates::new(&left);
        assert_eq!(candidates.matching(&query), None);
        for id in 10..20 {
            candidates.push(Expr::Var(id));
        }
        let start = candidates.terms.len();
        for term in [first.clone(), other_arity, query.clone(), other_head] {
            candidates.push(term);
        }
        assert_eq!(candidates.matching(&query), Some(&[start, start + 2][..]),);

        let mut kernel = Kernel::new();
        let mut context = KernelContext::new();
        kernel.set_checking_budget(5);
        assert!(
            kernel
                .compare_projection_candidates(&query, &candidates, &mut context)
                .unwrap()
        );
        assert_eq!(kernel.remaining, 0);

        let mut compared = Vec::new();
        kernel.set_checking_budget(candidates.terms.len());
        assert!(
            !kernel
                .compare_reduction_candidates(&query, &candidates, |_, term| {
                    let (_, arguments) = spine(term);
                    let [Expr::Var(argument)] = arguments.as_slice() else {
                        panic!("expected the matching unary application");
                    };
                    compared.push(*argument);
                    Ok(false)
                })
                .unwrap()
        );
        assert_eq!(compared, [6, 3]);
        assert_eq!(kernel.remaining, 0);

        kernel.set_checking_budget(candidates.terms.len() - 1);
        assert_eq!(
            kernel.compare_projection_candidates(&Expr::Var(9), &candidates, &mut context),
            Err(CHECKING_STEP_LIMIT.into()),
        );
        assert_eq!(kernel.remaining, 0);
    }

    #[test]
    fn opaque_heads_compare_arguments_without_rewalking_each_prefix() {
        let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
        let q = Expr::Global("q".into(), vec![], Arc::new(prop()), None);
        let alias = Expr::Global(
            "alias".into(),
            vec![],
            Arc::new(prop()),
            Some(Arc::new(p.clone())),
        );
        let function_type = (0..16).fold(prop(), |ty, id| {
            Expr::Pi(id, Arc::new(prop()), Arc::new(ty))
        });
        let head = Expr::Global("function".into(), vec![], Arc::new(function_type), None);
        let prefix = (0..15).fold(head, |term, _| apply(term, p.clone()));
        let left = apply(prefix.clone(), p);
        let right = apply(prefix.clone(), alias);
        let mut kernel = Kernel::new();
        kernel.remaining = 70;
        assert!(kernel.equal(&left, &right).unwrap());

        let different = apply(prefix, q);
        assert!(!Kernel::new().equal(&left, &different).unwrap());
    }

    #[test]
    fn proof_type_probe_preserves_fuel_error_with_steps_left() {
        let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let carrier = Arc::new(Expr::Global("Carrier".into(), vec![], universe, None));
        let predicate_type = Arc::new(Expr::Pi(1, carrier.clone(), Arc::new(prop())));
        let predicate = Expr::Global("predicate".into(), vec![], predicate_type, None);
        let index = Expr::Global("index".into(), vec![], carrier.clone(), None);
        let proposition = || Arc::new(apply(predicate.clone(), index.clone()));
        let witness = Expr::Global("witness".into(), vec![], proposition(), None);
        let function_type = Arc::new(Expr::Pi(2, proposition(), carrier));
        let function = Expr::Global("function".into(), vec![], function_type, None);
        let application = apply(function, witness);
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(6);

        assert_eq!(
            kernel.equal_by_type(&application, &index, &mut KernelContext::new()),
            Err(CHECKING_STEP_LIMIT.into()),
        );
        // The syntax comparison needed three visits and its charge is atomic.
        assert_eq!(kernel.remaining, 2);

        kernel.set_checking_budget(128);
        assert_eq!(
            kernel.equal_by_type(&application, &index, &mut KernelContext::new()),
            Ok(false),
        );
    }

    #[test]
    fn lean_proof_let_inference_reuses_the_checked_witness_type() {
        let proposition = Expr::Var(1);
        let proof = Expr::Var(2);
        let unary = Expr::Pi(5, shared_var(1), shared_var(1));
        let binary = Expr::Pi(
            5,
            shared_var(1),
            Arc::new(Expr::Pi(6, shared_var(1), shared_var(1))),
        );
        let mut context = KernelContext::from([
            (1, Expr::Sort(Sort::Lean(Level::number(0)))),
            (2, proposition.clone()),
            (3, unary),
            (4, binary),
        ]);
        let expensive = (0..40).fold(proof, |term, _| apply(Expr::Var(3), term));
        let body = apply(apply(Expr::Var(4), Expr::Var(7)), Expr::Var(7));
        let term = Expr::Let(
            7,
            Box::new(proposition.clone()),
            Box::new(expensive),
            Box::new(body),
        );

        let mut native = Kernel::new();
        let native_before = native.remaining;
        let expected = native.infer(&term, &mut context).unwrap();
        let mut lean = Kernel::for_lean(Arc::new(BTreeMap::new()));
        let lean_before = lean.remaining;
        let actual = lean.infer(&term, &mut context).unwrap();
        assert!(lean.equal_in(&actual, &expected, &mut context).unwrap());
        assert!(lean_before - lean.remaining < native_before - native.remaining);
    }

    #[test]
    fn comparisons_of_checked_lean_theorem_applications_still_check_result_types_and_arguments() {
        let prop_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        let proposition = |name: &str| Expr::Global(name.into(), vec![], prop_sort.clone(), None);
        let p = proposition("P");
        let q = proposition("Q");
        let proof = |name: &str, ty| Expr::Global(name.into(), vec![], Arc::new(ty), None);
        let witness = proof("witness", p.clone());
        let other_witness = proof("otherWitness", q.clone());
        let lemma = |name, result| {
            proof(
                name,
                Expr::Pi(
                    1,
                    Arc::new(p.clone()),
                    Arc::new(Expr::Pi(2, Arc::new(p.clone()), Arc::new(result))),
                ),
            )
        };
        let left_partial = apply(lemma("left", p.clone()), witness.clone());
        let same_partial = apply(lemma("same", p.clone()), witness.clone());
        let left = apply(left_partial.clone(), witness.clone());
        let same = apply(same_partial.clone(), witness.clone());
        let different = apply(apply(lemma("different", q), witness.clone()), witness);
        let invalid = apply(same_partial.clone(), other_witness.clone());
        let invalid_partial = apply(lemma("same", p.clone()), other_witness);

        let mut kernel = Kernel::for_lean(Arc::default());
        let checked_theorems = Arc::new(
            ["left", "same", "different"]
                .into_iter()
                .map(str::to_owned)
                .collect(),
        );
        kernel.set_checked_lean_theorems(Arc::clone(&checked_theorems));
        kernel.enable_cache_stats();
        assert!(kernel.equal(&left_partial, &same_partial).unwrap());
        assert_eq!(
            kernel
                .cache_stats()
                .unwrap()
                .conversion_probes
                .known_proofs
                .attempts,
            0
        );

        let mut large = Kernel::for_lean(Arc::default());
        large.set_checked_lean_theorems(checked_theorems);
        large.configure_lean_declaration(Some(MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES), false);
        large.enable_cache_stats();
        assert!(large.equal(&left_partial, &same_partial).unwrap());
        assert_eq!(
            large
                .cache_stats()
                .unwrap()
                .conversion_probes
                .known_proofs
                .successes,
            1
        );
        assert!(!large.compare_known_proofs(
            &left_partial,
            &invalid_partial,
            &mut KernelContext::new()
        ));

        assert!(kernel.equal(&left, &same).unwrap());
        assert_eq!(
            kernel
                .cache_stats()
                .unwrap()
                .conversion_probes
                .known_proofs
                .successes,
            1
        );
        assert!(!kernel.equal(&left, &different).unwrap());
        assert!(!kernel.compare_known_proofs(&left, &invalid, &mut KernelContext::new()));
    }

    #[test]
    fn lambda_inference_checks_a_dependent_telescope_in_linear_steps() {
        let proposition = Expr::Sort(Sort::Lean(Level::number(0)));
        let mut term = Expr::Var(128);
        let mut expected = Expr::Var(1);
        for id in (2..=128).rev() {
            term = Expr::Lambda(id, shared_var(1), Arc::new(term));
            expected = Expr::Pi(id, shared_var(1), Arc::new(expected));
        }
        term = Expr::Lambda(1, Arc::new(proposition.clone()), Arc::new(term));
        expected = Expr::Pi(1, Arc::new(proposition), Arc::new(expected));

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(2_000);
        let mut context = KernelContext::new();
        let inferred = kernel.infer(&term, &mut context).unwrap();
        assert!(kernel.equal(&inferred, &expected).unwrap());
        assert!(context.is_empty());

        kernel.set_checking_budget(2_000);
        let mixed = Expr::Lambda(
            129,
            Arc::new(Expr::Sort(Sort::Type(Level::number(0)))),
            Arc::new(term),
        );
        let error = kernel.infer(&mixed, &mut context).unwrap_err();
        assert!(error.contains("mixed Felis and Lean sorts"), "{error}");
        assert!(context.is_empty());
    }

    #[test]
    fn a_proof_let_can_be_rechecked_as_a_local_definition_after_exhaustion() {
        let proposition = Expr::Var(1);
        let proof = Expr::Var(2);
        let unary = Expr::Pi(4, shared_var(1), shared_var(1));
        let original = KernelContext::from([
            (1, Expr::Sort(Sort::Lean(Level::number(0)))),
            (2, proposition.clone()),
            (3, unary),
        ]);
        let body = (0..40).fold(Expr::Var(5), |term, _| apply(Expr::Var(3), term));
        let term = Expr::Let(
            5,
            Box::new(proposition.clone()),
            Box::new(proof),
            Box::new(body),
        );

        let mut limited = Kernel::for_lean(Arc::default());
        limited.set_checking_budget(20);
        let error = limited.infer(&term, &mut original.clone()).unwrap_err();
        assert!(limited.can_retry_proof_lets(&error));
        assert!(!limited.can_retry_proof_lets("unbound logical variable"));

        let mut checked = Kernel::for_lean(Arc::default());
        checked.enable_cache_stats();
        checked.retry_with_checked_proof_lets();
        let mut context = original;
        checked.check(&term, &proposition, &mut context).unwrap();
        assert!(context.local_definitions.is_empty());
        assert_eq!(context.let_scope, 0);
        assert_eq!(context.keys().copied().collect::<Vec<_>>(), [1, 2, 3]);
        assert!(checked.cache_stats().unwrap().proof_let_retry_steps > 0);
    }

    #[test]
    fn checked_lean_lets_keep_captured_binders_and_isolate_conversion_results() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let carrier = Expr::Global("A".into(), vec![], Arc::new(sort.clone()), None);
        let pi =
            |binder, domain: Expr, body: Expr| Expr::Pi(binder, Arc::new(domain), Arc::new(body));
        let family = Expr::Global(
            "F".into(),
            vec![],
            Arc::new(pi(10, carrier.clone(), sort)),
            None,
        );
        let consumer = Expr::Global(
            "consume".into(),
            vec![],
            Arc::new(pi(
                11,
                carrier.clone(),
                pi(12, apply(family.clone(), Expr::Var(11)), carrier.clone()),
            )),
            None,
        );
        let mut context = KernelContext::from([
            (1, carrier.clone()),
            (2, apply(family, Expr::Var(1))),
            (4, carrier.clone()),
        ]);
        let term = |value, argument| {
            Expr::Let(
                3,
                Box::new(carrier.clone()),
                Box::new(value),
                Box::new(Expr::Lambda(
                    1,
                    Arc::new(carrier.clone()),
                    Arc::new(apply(apply(consumer.clone(), argument), Expr::Var(2))),
                )),
            )
        };

        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        kernel.enable_checked_term_cache();
        kernel
            .infer(&term(Expr::Var(1), Expr::Var(3)), &mut context)
            .unwrap();
        assert!(
            kernel
                .infer(&term(Expr::Var(4), Expr::Var(3)), &mut context)
                .is_err()
        );
        assert!(
            kernel
                .infer(&term(Expr::Var(1), Expr::Var(1)), &mut context)
                .is_err()
        );
        let shadow = Expr::Let(
            1,
            Box::new(carrier),
            var(1),
            Box::new(apply(apply(consumer, Expr::Var(1)), Expr::Var(2))),
        );
        kernel.infer(&shadow, &mut context).unwrap();
        assert!(context.local_definitions.is_empty());
        assert_eq!(context.let_scope, 0);
        assert_eq!(context.keys().copied().collect::<Vec<_>>(), [1, 2, 4]);
    }

    #[test]
    fn lean_application_cache_distinguishes_local_definition_scopes() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let carrier = Expr::Global("A".into(), vec![], Arc::new(sort), None);
        let function_type = Expr::Pi(8, Arc::new(carrier.clone()), Arc::new(carrier.clone()));
        let value = |result| {
            let body = (10..30).fold(Expr::Var(result), |body, binder| {
                Expr::Let(
                    binder,
                    Box::new(carrier.clone()),
                    Box::new(Expr::Var(2)),
                    Box::new(body),
                )
            });
            Arc::new(Expr::Lambda(9, Arc::new(carrier.clone()), Arc::new(body)))
        };
        let mut first = KernelContext::from([
            (1, function_type),
            (2, carrier.clone()),
            (3, carrier.clone()),
        ]);
        first.let_scope = 1;
        first.local_definitions.insert(1, value(2));
        let mut second = first.clone();
        second.let_scope = 2;
        second.local_definitions.insert(1, value(3));

        let term = apply(Expr::Var(1), Expr::Var(2));
        let first_key = ScopedJudgment::new(&term, &term, &first, JUDGMENT_KEY_VISITS).unwrap();
        let second_key = ScopedJudgment::new(&term, &term, &second, JUDGMENT_KEY_VISITS).unwrap();
        assert!(first_key.0 != second_key.0);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        assert!(matches!(
            kernel.whnf_in(&term, &mut first).unwrap(),
            Expr::Var(2)
        ));
        assert_eq!(kernel.normalized_applications.len(), 1);
        assert!(matches!(
            kernel.whnf_in(&term, &mut second).unwrap(),
            Expr::Var(3)
        ));
        assert!(matches!(
            kernel.whnf_in(&term, &mut first).unwrap(),
            Expr::Var(2)
        ));
    }

    #[test]
    fn universe_instantiation_keeps_unchanged_shared_terms() {
        let stable = Arc::new(apply(
            Expr::Sort(Sort::Lean(Level::number(1))),
            Expr::Var(7),
        ));
        let argument = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
        let template = Expr::Apply(stable.clone(), argument.clone());
        let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
        let mut visited = Vec::new();
        let Expr::Apply(function, changed) = template
            .instantiate_lean_with(&levels, &mut |depth| {
                visited.push(depth);
                Ok(())
            })
            .unwrap()
        else {
            panic!("expected an application");
        };
        assert!(Arc::ptr_eq(&function, &stable));
        assert!(!Arc::ptr_eq(&changed, &argument));
        assert!(
            matches!(changed.as_ref(), Expr::Sort(Sort::Lean(level)) if *level == Level::number(3))
        );
        assert_eq!(visited, [0, 1, 2, 2, 1]);

        let repeated = Expr::Apply(argument.clone(), argument);
        visited.clear();
        let Expr::Apply(left, right) = repeated
            .instantiate_lean_with(&levels, &mut |depth| {
                visited.push(depth);
                Ok(())
            })
            .unwrap()
        else {
            panic!("expected a shared application");
        };
        assert!(Arc::ptr_eq(&left, &right));
        assert_eq!(visited, [0, 1]);
    }

    fn cached_lean_universe(kernel: &Kernel, instance: &Arc<UniverseInstance>) -> bool {
        kernel
            .specialized_universes
            .lock()
            .unwrap()
            .entries
            .contains_key(&LeanUniverseKey::new(instance))
    }

    #[test]
    fn replay_specializations_reuse_exact_template_and_universe_arguments() {
        let template = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
        let instance = |value| {
            Arc::new(UniverseInstance::new(
                template.clone(),
                Arc::new(BTreeMap::from([("u".into(), Level::number(value))])),
            ))
        };
        let cache: Arc<Mutex<LeanUniverseCache>> = Arc::default();
        let mut first = Kernel::new();
        first.enable_cache_stats();
        first.set_lean_universe_cache(cache.clone());
        let original = first.specialize_lean_instance(&instance(3)).unwrap();
        assert_eq!(first.checking_steps_used(), 1);
        let first_stats = first.cache_stats().unwrap().universe_specialization;
        assert_eq!((first_stats.hits, first_stats.misses), (0, 1));
        assert_eq!(first_stats.instantiation_steps, 1);

        let mut second = Kernel::new();
        second.enable_cache_stats();
        second.set_lean_universe_cache(cache);
        let reused = second.specialize_lean_instance(&instance(3)).unwrap();
        assert!(Arc::ptr_eq(&original, &reused));
        assert_eq!(second.checking_steps_used(), 0);
        let different = second.specialize_lean_instance(&instance(4)).unwrap();
        assert!(matches!(
            different.as_ref(),
            Expr::Sort(Sort::Lean(level)) if *level == Level::number(4)
        ));
        assert_eq!(second.checking_steps_used(), 1);
        let second_stats = second.cache_stats().unwrap().universe_specialization;
        assert_eq!((second_stats.hits, second_stats.misses), (1, 1));
        assert_eq!(second_stats.instantiation_steps, 1);
        assert_eq!(second_stats.peak_entries, 2);
        assert_eq!(second_stats.peak_cached_steps, 2);
    }

    #[test]
    fn symbolic_specializations_reuse_only_the_same_instance() {
        let template = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
        let instance = || {
            Arc::new(UniverseInstance::new(
                template.clone(),
                Arc::new(BTreeMap::from([("u".into(), Level::variable("v".into()))])),
            ))
        };
        let first_instance = instance();
        let cache: Arc<Mutex<LeanUniverseCache>> = Arc::default();
        let mut first = Kernel::new();
        first.set_lean_universe_cache(cache.clone());
        let original = first.specialize_lean_instance(&first_instance).unwrap();

        let mut second = Kernel::new();
        second.set_lean_universe_cache(cache);
        let reused = second.specialize_lean_instance(&first_instance).unwrap();
        assert!(Arc::ptr_eq(&original, &reused));
        assert_eq!(second.checking_steps_used(), 0);

        let independent = second.specialize_lean_instance(&instance()).unwrap();
        assert!(!Arc::ptr_eq(&original, &independent));
        assert!(matches!(
            independent.as_ref(),
            Expr::Sort(Sort::Lean(level)) if *level == Level::variable("v".into())
        ));
        assert_eq!(second.checking_steps_used(), 1);
    }

    #[test]
    fn specializes_a_deep_checked_lean_template() {
        std::thread::Builder::new()
            .stack_size(64 * 1024 * 1024)
            .spawn(|| {
                let variable = Expr::Sort(Sort::Lean(Level::variable("u".into())));
                let annotation = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
                let body = (0..768).rev().fold(variable, |body, binder| {
                    Expr::Lambda(binder, annotation.clone(), Arc::new(body))
                });
                let instance = Arc::new(UniverseInstance::new(
                    Arc::new(body),
                    Arc::new(BTreeMap::from([("u".into(), Level::number(2))])),
                ));
                let mut kernel = Kernel::for_lean(Arc::default());
                let reduced = kernel.specialize_lean_instance(&instance).unwrap();
                let mut head = reduced.as_ref();
                for expected in 0..768 {
                    let Expr::Lambda(binder, _, body) = head else {
                        panic!("expected the next lambda");
                    };
                    assert_eq!(*binder, expected);
                    head = body;
                }
                assert!(matches!(
                    head,
                    Expr::Sort(Sort::Lean(level)) if level == &Level::number(2)
                ));
            })
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn an_instantiated_global_keeps_its_nested_type_delayed_until_needed() {
        let u = Level::variable("u".into());
        let nested_type = Arc::new(Expr::Sort(Sort::Lean(u.clone())));
        let template = Arc::new(Expr::Global("nested".into(), vec![u], nested_type, None));
        let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
        let outer = Expr::defer_lean_instance(&template, &levels).unwrap();
        let mut kernel = Kernel::new();
        let term = kernel.whnf(&outer).unwrap();
        let Expr::Global(_, _, ty, _) = &term else {
            panic!("expected a global");
        };
        let Expr::LeanUniverseInstance(ty) = ty.as_ref() else {
            panic!("expected a delayed type");
        };
        assert!(!cached_lean_universe(&kernel, ty));
        let inferred = kernel.infer(&term, &mut KernelContext::new()).unwrap();
        assert!(
            matches!(kernel.whnf(&inferred).unwrap(), Expr::Sort(Sort::Lean(level)) if level == Level::number(3))
        );
        assert!(cached_lean_universe(&kernel, ty));
    }

    #[test]
    fn direct_universe_bound_agrees_with_canonical_maximum() {
        let x = Level::variable("x".into());
        let y = Level::variable("y".into());
        let seeds = [
            Level::number(0),
            Level::number(1),
            Level::number(2),
            x.clone(),
            y.clone(),
            Level::variable("z".into()),
            x.offset(1).unwrap(),
            y.offset(2).unwrap(),
        ];
        let mut cases = seeds.to_vec();
        for left in &seeds {
            for right in &seeds {
                cases.push(left.maximum(right));
                cases.push(left.imax(right));
                cases.push(left.imax(right).offset(2).unwrap());
            }
        }
        let mut noncanonical = seeds[6].clone();
        noncanonical.constant = 1;
        cases.push(noncanonical);
        for left in &cases {
            for right in &cases {
                assert_eq!(
                    left.maximum_matches_bound(right),
                    left.maximum(right) == *right
                );
            }
        }
    }

    #[test]
    fn universe_max_offset_tracks_guarded_and_variable_terms() {
        let x = Level::variable("x".into());
        let guarded = x.imax(&Level::variable("guard".into()));
        let shifted = guarded.offset(5).unwrap();
        let larger = x.offset(8).unwrap().maximum(&shifted);
        let intermediate = Level::number(6).into_maximum(shifted.clone());
        assert_eq!(shifted.max_offset(), Some(5));
        assert_eq!(intermediate.constant, 6);
        assert_eq!(larger.max_offset(), Some(8));
        let combined = intermediate.into_maximum(larger);
        assert_eq!(combined.constant, 0);
        assert_eq!(combined.max_offset(), Some(8));
        assert_eq!(combined.successor().unwrap().max_offset(), Some(9));
        assert!(combined.is_positive());
        assert!(!guarded.is_positive());
        assert_eq!(Level::number(0).max_offset(), None);
        assert_eq!(
            guarded.offset(u64::MAX).unwrap().successor(),
            Err("universe offset overflow".into())
        );
        assert_eq!(
            Level::number(u64::MAX).successor(),
            Err("universe overflow".into())
        );
    }

    #[test]
    fn owned_maximum_reuses_larger_term_table_on_either_side() {
        let large = || {
            let x = Level::variable("x".into()).successor().unwrap();
            let y = Level::variable("y".into());
            Level::number(2)
                .maximum(&x)
                .maximum(&y.imax(&Level::variable("guard".into())))
        };
        let small = || Level::variable("x".into()).offset(3).unwrap();
        for reverse in [false, true] {
            let (large, small) = (large(), small());
            let table = Arc::as_ptr(large.terms.as_ref().unwrap());
            let expected = large.maximum(&small);
            let combined = if reverse {
                small.into_maximum(large)
            } else {
                large.into_maximum(small)
            };
            assert_eq!(combined, expected);
            assert_eq!(Arc::as_ptr(combined.terms.as_ref().unwrap()), table);
        }
    }

    #[test]
    fn shared_universe_hash_ignores_allocation_and_is_invalidated_on_mutation() {
        let hash = |level: &Level| {
            let mut state = DefaultHasher::new();
            level.hash(&mut state);
            state.finish()
        };
        let guarded = Level::variable("u".into()).imax(&Level::variable("v".into()));
        let original = hash(&guarded);
        assert!(
            guarded
                .terms
                .as_ref()
                .unwrap()
                .conditional_hash
                .get()
                .is_some()
        );
        let independent = Level::variable("u".into()).imax(&Level::variable("v".into()));
        assert_eq!(guarded, independent);
        assert_eq!(original, hash(&independent));

        let shifted = guarded.offset(2).unwrap();
        let shifted_fresh = Level::variable("u".into())
            .imax(&Level::variable("v".into()))
            .offset(2)
            .unwrap();
        assert_eq!(shifted, shifted_fresh);
        assert_eq!(hash(&shifted), hash(&shifted_fresh));
        assert_eq!(original, hash(&guarded));

        let extra = Level::variable("u".into()).imax(&Level::variable("w".into()));
        let combined = guarded.maximum(&extra);
        assert_eq!(combined, extra.maximum(&independent));
        assert_eq!(hash(&combined), hash(&extra.maximum(&independent)));
        assert_eq!(original, hash(&guarded));
    }

    #[test]
    fn hashing_a_deep_shared_imax_reuses_descendant_hashes() {
        let mut level = Level::variable("root".into());
        for layer in 0..30 {
            let guard = Level::variable(format!("guard{layer}"));
            level = level.imax(&level.maximum(&guard));
        }
        let terms = level.terms.as_ref().unwrap();
        assert!(terms.conditional_hash.get().is_none());
        level.hash(&mut DefaultHasher::new());
        let ((left, right), _) = terms.conditional.first_key_value().unwrap();
        for level in [&level, left, right] {
            assert!(
                level
                    .terms
                    .as_ref()
                    .unwrap()
                    .conditional_hash
                    .get()
                    .is_some()
            );
        }
    }

    #[test]
    fn universe_comparison_reuses_equal_pairs_across_distinct_shared_graphs() {
        let build = |root: &str| {
            let mut level = Level::variable(root.into());
            for layer in 0..30 {
                let guard = Level::variable(format!("guard{layer}"));
                level = level.imax(&level.maximum(&guard));
            }
            level
        };
        let left = build("left");
        let equivalent = build("left");
        let different = build("right");
        assert!(!Arc::ptr_eq(
            left.terms.as_ref().unwrap(),
            equivalent.terms.as_ref().unwrap()
        ));
        let mut pairs = None;
        assert_eq!(left.cmp_with(&equivalent, &mut pairs), Ordering::Equal);
        assert!((30..=60).contains(&pairs.unwrap().len()));
        assert_eq!(left, equivalent);
        assert_eq!(left.cmp(&different), Ordering::Less);
        assert_eq!(different.cmp(&left), Ordering::Greater);
        assert_ne!(left, different);
        assert_eq!(left.cmp(&equivalent.successor().unwrap()), Ordering::Less);
    }

    #[test]
    fn universe_order_handles_shared_descendants_and_distinct_constants() {
        let mut level = Level::variable("root".into());
        for layer in 0..30 {
            let guard = Level::variable(format!("guard{layer}"));
            level = level.imax(&level.maximum(&guard));
        }
        let rebuilt = Level {
            constant: level.constant,
            terms: Some(Arc::new((**level.terms.as_ref().unwrap()).clone())),
        };
        assert!(!Arc::ptr_eq(
            level.terms.as_ref().unwrap(),
            rebuilt.terms.as_ref().unwrap()
        ));
        assert_eq!(level.cmp(&rebuilt), Ordering::Equal);
        assert_eq!(level.partial_cmp(&rebuilt), Some(Ordering::Equal));

        let raised = level.maximum(&Level::number(1));
        assert!(Arc::ptr_eq(
            level.terms.as_ref().unwrap(),
            raised.terms.as_ref().unwrap()
        ));
        assert_eq!(level.cmp(&raised), Ordering::Less);
        assert_eq!(raised.cmp(&level), Ordering::Greater);
        assert_eq!(Level::number(0).cmp(&level), Ordering::Less);
        assert_eq!(
            level.cmp(&level.maximum(&Level::variable("z".into()))),
            Ordering::Less
        );
    }

    #[test]
    fn upper_bound_reuses_shared_imax_sublevels() {
        let depth = 20;
        let mut level = Level::variable("root".into());
        let mut bound = level.clone();
        for layer in 0..depth {
            let guard = Level::variable(format!("guard{layer}"));
            level = level.imax(&level.maximum(&guard));
            bound.accumulate_maximum(&guard);
        }
        let bound = bound.canonical();
        assert!(!level.maximum_matches_bound(&bound));
        let mut memo = None;
        assert_eq!(
            level.unconditional_upper_bound_in(&mut memo).unwrap(),
            bound
        );
        let entries = memo.unwrap().results.len();
        assert!((depth - 2..=2 * depth).contains(&entries), "{entries}");
        assert!(level.bounded_by(&bound).unwrap());
    }

    #[test]
    fn composing_universe_assignments_reuses_shared_guards_and_the_unchanged_prefix() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let guarded = u.imax(&v);
        let raised = guarded.maximum(&Level::number(2));
        let template = Arc::new(Expr::Sort(Sort::Prop));
        let instance = UniverseInstance::new(
            template.clone(),
            Arc::new(BTreeMap::from([
                ("a".into(), Level::number(3)),
                ("b".into(), guarded.clone()),
                ("c".into(), raised.clone()),
                ("d".into(), guarded.clone()),
            ])),
        );
        assert!(instance.specialize(&BTreeMap::new()).unwrap().is_none());
        let levels = BTreeMap::from([("u".into(), Level::variable("x".into()))]);
        let changed = instance.specialize(&levels).unwrap().unwrap();
        assert!(Arc::ptr_eq(&template, &changed.template));
        assert_eq!(changed.levels["a"], Level::number(3));
        assert_eq!(changed.levels["b"], guarded.instantiate(&levels).unwrap());
        assert_eq!(changed.levels["c"], raised.instantiate(&levels).unwrap());
        assert!(Arc::ptr_eq(
            changed.levels["b"].terms.as_ref().unwrap(),
            changed.levels["d"].terms.as_ref().unwrap(),
        ));
    }

    #[test]
    fn universe_instantiation_reuses_levels_across_distinct_sort_nodes() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let guarded = u.imax(&v);
        let raised = guarded.maximum(&Level::number(2));
        let term = Expr::Product(vec![
            Expr::Sort(Sort::Lean(guarded.clone())),
            Expr::Sort(Sort::Lean(raised.clone())),
            Expr::Sort(Sort::Lean(guarded.clone())),
        ]);
        let levels = BTreeMap::from([
            ("u".into(), Level::variable("x".into())),
            ("v".into(), Level::variable("y".into())),
        ]);
        let Expr::Product(fields) = term.instantiate(&levels).unwrap() else {
            panic!("expected a product of instantiated sorts");
        };
        let [
            Expr::Sort(Sort::Lean(first)),
            Expr::Sort(Sort::Lean(higher)),
            Expr::Sort(Sort::Lean(last)),
        ] = fields.as_slice()
        else {
            panic!("expected three instantiated Lean levels");
        };
        assert_eq!(*first, guarded.instantiate(&levels).unwrap());
        assert_eq!(*higher, raised.instantiate(&levels).unwrap());
        assert_ne!(first, higher);
        assert!(Arc::ptr_eq(
            first.terms.as_ref().unwrap(),
            last.terms.as_ref().unwrap()
        ));
    }

    #[test]
    fn instantiating_shared_imax_guards_reuses_their_sublevels() {
        let depth = 20;
        let mut level = Level::variable("root".into());
        let mut assignments = BTreeMap::from([("root".into(), Level::number(1))]);
        for layer in 0..depth {
            let name = format!("guard{layer}");
            let right = level.maximum(&Level::variable(name.clone()));
            level = level.imax(&right);
            assignments.insert(name, Level::number(1));
        }
        let mut memo = None;
        assert_eq!(
            level.instantiate_in(&assignments, &mut memo).unwrap(),
            Level::number(1)
        );
        let entries = memo.unwrap().results.len();
        assert!((depth - 2..=2 * depth).contains(&entries), "{entries}");
    }

    #[test]
    fn instantiating_shared_universe_terms_distinguishes_their_constants() {
        let guarded = Level::variable("u".into()).imax(&Level::variable("v".into()));
        let raised = guarded.maximum(&Level::number(2));
        assert!(Arc::ptr_eq(
            guarded.terms.as_ref().unwrap(),
            raised.terms.as_ref().unwrap()
        ));
        let assignments = BTreeMap::from([("v".into(), Level::number(0))]);
        let mut memo = None;
        assert_eq!(
            guarded.instantiate_in(&assignments, &mut memo).unwrap(),
            Level::number(0)
        );
        assert_eq!(
            raised.instantiate_in(&assignments, &mut memo).unwrap(),
            Level::number(2)
        );
        assert_eq!(memo.unwrap().results.len(), 2);
    }

    #[test]
    fn instantiating_a_wide_maximum_canonicalizes_the_accumulated_terms() {
        let level = Level {
            constant: 2,
            terms: Some(Arc::new(LevelTerms::new(
                (0..128).map(|id| (format!("input{id}"), 0)).collect(),
                BTreeMap::new(),
            ))),
        };
        let substitutions = (0..128)
            .map(|id| {
                let value = Level::variable(format!("output{id}"))
                    .offset(id % 4)
                    .unwrap();
                (format!("input{id}"), value)
            })
            .collect();
        let instantiated = level.instantiate(&substitutions).unwrap();
        assert_eq!(instantiated.constant, 0);
        assert_eq!(
            instantiated.terms.unwrap().variables,
            (0..128).map(|id| (format!("output{id}"), id % 4)).collect(),
        );
    }

    #[test]
    fn imax_of_one_is_the_symbolic_right_level() {
        let u = Level::variable("u".into());
        assert_eq!(Level::number(1).imax(&u), u);
        assert_ne!(Level::number(2).imax(&u), u);
    }

    #[test]
    fn a_proof_type_can_require_conversion_of_its_own_proof_arguments() {
        // F takes a proof of P, and g accepts a proof of F at that argument.
        // Checking g p h needs F p = F q before comparing the resulting Q proof.
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let family = |proof| apply(Expr::Var(4), Expr::Var(proof));
        let pi = |id, domain, result| Expr::Pi(id, Arc::new(domain), Arc::new(result));
        let mut context = KernelContext::from([
            (1, prop.clone()), // P
            (2, Expr::Var(1)), // p : P
            (3, Expr::Var(1)), // q : P
            (4, pi(10, Expr::Var(1), prop.clone())),
            (5, family(3)), // h : F q
            (6, prop),      // Q
            (7, Expr::Var(6)),
            (8, pi(11, Expr::Var(1), pi(12, family(11), Expr::Var(6)))),
        ]);
        let proof = apply(apply(Expr::Var(8), Expr::Var(2)), Expr::Var(5));
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        assert!(
            kernel
                .equal_in(&proof, &Expr::Var(7), &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .equal_in(&proof, &Expr::Var(2), &mut context)
                .unwrap()
        );
    }

    #[test]
    fn checked_theorem_applications_still_check_arguments_and_proposition_identity() {
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let p = Expr::Global("P".into(), vec![], Arc::new(prop.clone()), None);
        let q = Expr::Global("Q".into(), vec![], Arc::new(prop.clone()), None);
        let theorem_type = Arc::new(Expr::Pi(1, Arc::new(prop), Arc::new(p.clone())));
        let h = Expr::Global("h".into(), vec![], theorem_type.clone(), None);
        let g = Expr::Global("g".into(), vec![], theorem_type, None);
        let other = Expr::Global("other".into(), vec![], Arc::new(q), None);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        kernel.set_checked_lean_theorems(Arc::new(HashSet::from([
            "h".into(),
            "g".into(),
            "other".into(),
        ])));
        let mut context = KernelContext::new();
        assert!(kernel.equal_by_type(&h, &g, &mut context).unwrap());
        let valid = apply(h.clone(), p.clone());
        assert!(
            kernel
                .equal_by_type(&valid, &apply(g, p), &mut context)
                .unwrap()
        );
        assert!(!kernel.equal_by_type(&valid, &other, &mut context).unwrap());
        let invalid = apply(h, Expr::Sort(Sort::Lean(Level::number(1))));
        assert!(
            !kernel
                .equal_by_type(&valid, &invalid, &mut context)
                .unwrap()
        );
    }

    #[test]
    fn by_type_rejects_data_constructor_applications_after_reusing_proved_pairs() {
        let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family_type = Arc::new(Expr::Pi(1, universe.clone(), universe.clone()));
        let family = Expr::Global("lean:1".into(), vec![], family_type, None);
        let result = apply(family, Expr::Var(1));
        let ty = Expr::Pi(
            1,
            universe.clone(),
            Arc::new(Expr::Pi(2, Arc::new(Expr::Var(1)), Arc::new(result))),
        );
        let constructor = Expr::Global("lean:2".into(), vec![], Arc::new(ty.clone()), None);
        let metadata = Arc::new(Projection {
            family: "lean:1".into(),
            constructor: "lean:2".into(),
            universes: vec![],
            parameters: 1,
            fields: 1,
            proof_only: false,
            constructor_type: ty,
        });
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::from([("lean:2".into(), metadata)])));
        let mut context = KernelContext::from([(3, (*universe).clone()), (4, Expr::Var(3))]);
        let partial = apply(constructor, Expr::Var(3));
        let full = apply(partial.clone(), Expr::Var(4));
        assert!(kernel.checked_data_constructor_application(&partial));
        assert!(kernel.checked_data_constructor_application(&full));
        assert!(!kernel.checked_data_constructor_application(&apply(full.clone(), Expr::Var(4))));
        let before = kernel.checking_steps_used();
        assert!(!kernel.equal_by_type(&full, &full, &mut context).unwrap());
        assert_eq!(kernel.checking_steps_used(), before);

        // This cache also holds exact ordinary conversions on data.
        let shape = kernel.shaped_conversions.prepare(&full, &full).unwrap();
        kernel
            .shaped_conversions
            .remember(shape, &full, &full, &mut context.judgment_scope);
        assert!(kernel.equal_by_type(&full, &full, &mut context).unwrap());

        let ill_typed = apply(partial, (*universe).clone());
        assert!(kernel.infer(&ill_typed, &mut context).is_err());
    }

    #[test]
    fn fieldless_lean_conversion_checks_family_parameters() {
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let family_type = Expr::Pi(1, Arc::new(ty.clone()), Arc::new(ty.clone()));
        let family = Expr::Global("unit".into(), vec![], Arc::new(family_type), None);
        let first = apply(family.clone(), Expr::Var(2));
        let second = apply(family, Expr::Var(3));
        let mut context = KernelContext::from([
            (2, ty.clone()),
            (3, ty),
            (4, first.clone()),
            (5, first),
            (6, second),
        ]);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        kernel.set_lean_fieldless_type_heads(Arc::new(BTreeMap::from([("unit".into(), 1)])));
        assert!(
            kernel
                .equal_in(&Expr::Var(4), &Expr::Var(5), &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .equal_in(&Expr::Var(4), &Expr::Var(6), &mut context)
                .unwrap()
        );
    }

    #[test]
    fn fieldless_lean_conversion_normalizes_a_local_type() {
        let universe = Expr::Sort(Sort::Lean(Level::number(1)));
        let family_type = Expr::Pi(1, Arc::new(universe.clone()), Arc::new(universe.clone()));
        let family = Expr::Global("unit".into(), vec![], Arc::new(family_type), None);
        let delayed_type = apply(
            Expr::Lambda(
                2,
                Arc::new(universe.clone()),
                Arc::new(apply(family.clone(), Expr::Var(2))),
            ),
            Expr::Var(3),
        );
        let mut context = KernelContext::from([
            (3, universe.clone()),
            (4, universe),
            (5, delayed_type),
            (6, apply(family.clone(), Expr::Var(3))),
            (7, apply(family, Expr::Var(4))),
        ]);
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_lean_fieldless_type_heads(Arc::new(BTreeMap::from([("unit".into(), 1)])));
        assert!(
            kernel
                .equal_in(&Expr::Var(5), &Expr::Var(6), &mut context)
                .unwrap()
        );
        assert!(
            kernel
                .equal_in(&Expr::Var(6), &Expr::Var(5), &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .equal_in(&Expr::Var(5), &Expr::Var(7), &mut context)
                .unwrap()
        );
    }

    #[test]
    fn imax_field_bound_preserves_offsets_and_all_possible_contributions() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let field = u.imax(&v).successor().unwrap();
        assert!(
            field
                .bounded_by(&u.maximum(&v).successor().unwrap())
                .unwrap()
        );
        assert!(!field.bounded_by(&u.successor().unwrap()).unwrap());
        assert!(!field.bounded_by(&u.maximum(&v)).unwrap());
    }

    #[test]
    fn shared_universe_terms_keep_the_original_offsets() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let original = u.imax(&v);
        let raised = original.clone().successor().unwrap();
        let levels = BTreeMap::from([
            ("u".into(), Level::number(4)),
            ("v".into(), Level::number(0)),
        ]);
        assert_eq!(original.instantiate(&levels).unwrap(), Level::number(0));
        assert_eq!(raised.instantiate(&levels).unwrap(), Level::number(1));
        let levels = BTreeMap::from([
            ("u".into(), Level::number(4)),
            ("v".into(), Level::number(2)),
        ]);
        assert_eq!(original.instantiate(&levels).unwrap(), Level::number(4));
        assert_eq!(raised.instantiate(&levels).unwrap(), Level::number(5));
    }

    #[test]
    fn deferred_lean_bodies_compose_universe_arguments_before_unfolding() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let template = Arc::new(Expr::Sort(Sort::Lean(u)));
        let levels = Arc::new(BTreeMap::from([("u".into(), v.successor().unwrap())]));
        let deferred = Expr::defer_lean_instance(&template, &levels).unwrap();
        let substitution = Arc::new(BTreeMap::from([("v".into(), Level::number(2))]));
        let concrete = Expr::defer_lean_instance(&deferred, &substitution).unwrap();
        let Expr::LeanUniverseInstance(body) = concrete.as_ref() else {
            panic!("expected a deferred body");
        };
        assert!(Arc::ptr_eq(&template, &body.template));
        let mut kernel = Kernel::new();
        assert!(!cached_lean_universe(&kernel, body));
        let result = kernel.whnf(&concrete).unwrap();
        assert!(matches!(result, Expr::Sort(Sort::Lean(level)) if level == Level::number(3)));
        assert!(cached_lean_universe(&kernel, body));
        let Expr::LeanUniverseInstance(symbolic) = deferred.as_ref() else {
            panic!("expected the original deferred body");
        };
        assert!(!cached_lean_universe(&kernel, symbolic));
    }

    #[test]
    fn deferred_lean_bodies_specialize_deep_binders() {
        let u = Level::variable("u".into());
        let sort = Expr::Sort(Sort::Lean(u));
        let template = (0..160).fold(sort.clone(), |body, binder| {
            Expr::Pi(binder, Arc::new(sort.clone()), Arc::new(body))
        });
        let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
        let deferred = Expr::defer_lean_instance(&Arc::new(template), &levels).unwrap();
        let mut kernel = Kernel::new();
        let specialized = kernel.whnf(&deferred).unwrap();
        let mut body = &specialized;
        for _ in 0..160 {
            let Expr::Pi(_, domain, next) = body else {
                panic!("expected a dependent function type");
            };
            assert!(matches!(domain.as_ref(), Expr::Sort(Sort::Lean(l)) if l == &Level::number(3)));
            body = next;
        }
        assert!(matches!(body, Expr::Sort(Sort::Lean(l)) if l == &Level::number(3)));
    }

    #[test]
    fn convertible_global_arguments_avoid_unfolding_the_shared_body() {
        let proposition =
            |name: &str, body| Expr::Global(name.into(), vec![], Arc::new(prop()), body);
        let p = proposition("p", None);
        let alias = proposition("alias", Some(Arc::new(p.clone())));
        let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
        let mut expensive = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
        for i in 0..96 {
            expensive = Expr::Global(
                format!("identity{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(expensive)),
            );
        }
        let mut kernel = Kernel::new();
        kernel.remaining = 32;
        assert!(
            kernel
                .equal(
                    &apply(expensive.clone(), p.clone()),
                    &apply(expensive, alias)
                )
                .unwrap()
        );

        let constant = Expr::Global(
            "constant".into(),
            vec![],
            ty,
            Some(Arc::new(Expr::Lambda(
                1,
                Arc::new(prop()),
                Arc::new(p.clone()),
            ))),
        );
        let q = proposition("q", None);
        // Unequal inputs to a constant function still yield equal results.
        assert!(
            Kernel::new()
                .equal(&apply(constant.clone(), p), &apply(constant, q))
                .unwrap()
        );
    }

    #[test]
    fn nested_lean_congruence_uses_one_speculative_allowance() {
        let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
        let mut alias = p.clone();
        for i in 0..15 {
            alias = Expr::Global(
                format!("alias{i}"),
                vec![],
                Arc::new(prop()),
                Some(Arc::new(alias)),
            );
        }

        let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
        let mut identity_body = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
        for i in 0..256 {
            identity_body = Expr::Global(
                format!("identity{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(identity_body)),
            );
        }
        let mut left = p;
        let mut right = alias;
        for _ in 0..4 {
            left = apply(identity_body.clone(), left);
            right = apply(identity_body.clone(), right);
        }

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.remaining = 192;
        assert!(kernel.equal(&left, &right).unwrap());
        assert!(!kernel.comparing_lean_global_arguments);
    }

    #[test]
    fn exposing_a_recursor_head_requires_the_constructor_and_matching_result() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let family = Expr::Global("family".into(), vec![], Arc::new(sort), None);
        let zero = Expr::Global("zero".into(), vec![], Arc::new(family.clone()), None);
        let result = Expr::Global("result".into(), vec![], Arc::new(family.clone()), None);
        let different = Expr::Global("different".into(), vec![], Arc::new(family.clone()), None);
        let ty = Expr::Pi(1, Arc::new(family.clone()), Arc::new(family.clone()));
        let closure = Expr::Lambda(
            1,
            Arc::new(family.clone()),
            Arc::new(Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family.clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![("zero".into(), family.clone())],
                motive: Box::new(Expr::Lambda(
                    2,
                    Arc::new(family.clone()),
                    Arc::new(family.clone()),
                )),
                scrutinee: var(1),
                branches: vec![result.clone()],
            }))),
        );
        let fix = Expr::Fix(3, Arc::new(ty), Arc::new(closure));
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(4, family)]);
        assert!(
            kernel
                .compare_exposed_recursor_head(
                    apply(fix.clone(), zero.clone()),
                    &result,
                    &mut context
                )
                .unwrap()
        );
        assert!(
            !kernel
                .compare_exposed_recursor_head(apply(fix.clone(), zero), &different, &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .compare_exposed_recursor_head(apply(fix, Expr::Var(4)), &result, &mut context)
                .unwrap()
        );
    }

    #[test]
    fn exact_fix_substitution_retains_the_capture_avoiding_result_and_distinguishes_types() {
        let type_a = Arc::new(Expr::Var(1));
        let type_b = Arc::new(Expr::Var(2));
        let body = Arc::new(Expr::Lambda(
            1,
            Arc::new(prop()),
            Arc::new(apply(Expr::Var(200), Expr::Var(1))),
        ));
        let weak_body = Arc::downgrade(&body);
        let head_a = Expr::Fix(200, type_a.clone(), body.clone());
        let head_b = Expr::Fix(200, type_b.clone(), body.clone());
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        kernel.fix_substitutions = Some(FixSubstitutions::default());

        let first = kernel.substitute_fix(&head_a, true);
        let second = kernel.substitute_fix(&head_a, true);
        let other = kernel.substitute_fix(&head_b, true);
        let Expr::Lambda(first_binder, _, first_body) = &first else {
            panic!("lambda expected")
        };
        let Expr::Lambda(second_binder, _, second_body) = &second else {
            panic!("lambda expected")
        };
        let Expr::Lambda(other_binder, _, _) = &other else {
            panic!("lambda expected")
        };
        assert_eq!(first_binder, second_binder);
        assert_ne!(*first_binder, 1);
        assert_eq!(*other_binder, 1);
        assert!(Arc::ptr_eq(first_body, second_body));
        let expected = substitute(&body, 200, &head_a);
        assert!(SyntaxComparison::new(256, None).equal(&first, &expected));

        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.fix_substitution_hits, 1);
        assert_eq!(stats.fix_substitution_admitted, 2);
        assert!(stats.fix_substitution_skipped_visits > 0);
        drop((first, second, other, expected, head_a, head_b, body));
        assert!(weak_body.upgrade().is_some());
        drop(kernel);
        assert!(weak_body.upgrade().is_none());
    }

    #[test]
    fn exposed_head_projection_requires_the_checked_slot_and_constructor() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family = Expr::Global("Record".into(), vec![], sort.clone(), None);
        let value_type = Expr::Global("Value".into(), vec![], sort, None);
        let constructor_type = Expr::Pi(
            1,
            Arc::new(value_type.clone()),
            Arc::new(Expr::Pi(2, Arc::new(value_type.clone()), Arc::new(family))),
        );
        let constructor = Expr::Global(
            "Record.mk".into(),
            vec![],
            Arc::new(constructor_type.clone()),
            None,
        );
        let value =
            |name: &str| Expr::Global(name.into(), vec![], Arc::new(value_type.clone()), None);
        let left = value("left");
        let right = value("right");
        let receiver = apply(apply(constructor, left.clone()), right);
        let projection = |constructor: &str, field| {
            Expr::LeanProject(
                Box::new(receiver.clone()),
                field,
                Arc::new(Projection {
                    family: "Record".into(),
                    constructor: constructor.into(),
                    universes: vec![],
                    parameters: 0,
                    fields: 2,
                    proof_only: false,
                    constructor_type: constructor_type.clone(),
                }),
            )
        };
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        assert!(
            kernel
                .compare_exposed_recursor_head(projection("Record.mk", 0), &left, &mut context,)
                .unwrap()
        );
        assert!(
            !kernel
                .compare_exposed_recursor_head(projection("Record.mk", 1), &left, &mut context,)
                .unwrap()
        );
        assert!(
            !kernel
                .compare_exposed_recursor_head(projection("Record.other", 0), &left, &mut context,)
                .unwrap()
        );
        assert!(
            !kernel
                .compare_exposed_recursor_head(projection("Record.mk", 2), &left, &mut context,)
                .unwrap()
        );
    }

    #[test]
    fn lean_delta_priority_aligns_two_checked_definition_heads() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let constant = |id| Expr::Global(format!("lean:{id}"), vec![], sort.clone(), None);
        let definition = |id, body| {
            Expr::Global(
                format!("lean:{id}"),
                vec![],
                sort.clone(),
                Some(Arc::new(body)),
            )
        };
        let common = definition(0, constant(4));
        let left = definition(1, common.clone());
        let right = definition(2, common);
        let unequal = definition(3, constant(5));
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::ShallowSharedOrdinary);
        kernel.set_lean_delta_priorities(Arc::new(HashMap::from([
            (0, LeanDeltaPriority::Regular(1)),
            (1, LeanDeltaPriority::Abbrev),
            (2, LeanDeltaPriority::Regular(5)),
            (3, LeanDeltaPriority::Regular(5)),
        ])));
        kernel.enable_cache_stats();
        let mut context = KernelContext::new();
        assert!(kernel.compare_lean_aliases(&left, &right, &mut context));
        assert!(!kernel.equal_in(&left, &unequal, &mut context).unwrap());
        assert_eq!(
            kernel
                .cache_stats
                .as_ref()
                .unwrap()
                .stats
                .conversion_probes
                .priority_delta_successes,
            1,
        );
    }

    #[test]
    fn paired_beta_can_discard_different_first_arguments() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let nat = Arc::new(Expr::Global("Nat".into(), vec![], sort, None));
        let zero = Expr::Global("Nat.zero".into(), vec![], nat.clone(), None);
        let successor = Expr::Global(
            "Nat.succ".into(),
            vec![],
            Arc::new(Expr::Pi(1, nat.clone(), nat.clone())),
            None,
        );
        let application = |body, first| {
            apply(
                apply(
                    Expr::Lambda(
                        2,
                        nat.clone(),
                        Arc::new(Expr::Lambda(3, nat.clone(), Arc::new(body))),
                    ),
                    first,
                ),
                Expr::Var(4),
            )
        };
        let left = application(Expr::Var(3), zero.clone());
        let different_first = apply(successor, zero);
        let same_result = application(Expr::Var(3), different_first.clone());
        let different_result = application(Expr::Var(2), different_first);
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(4, nat.as_ref().clone())]);
        let before = kernel.checking_steps_used();
        assert!(kernel.compare_beta_heads(&left, &same_result, &mut context));
        assert_eq!(kernel.checking_steps_used() - before, 3);
        assert!(!kernel.compare_beta_heads(&left, &different_result, &mut context));
    }

    #[test]
    fn recursive_heads_align_with_a_checked_natural_operation_exposed_by_a_projection() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let nat = Arc::new(Expr::Global("Nat".into(), vec![], sort.clone(), None));
        let zero = Expr::Global("zero".into(), vec![], nat.clone(), None);
        let successor_type = Expr::Pi(1, nat.clone(), nat.clone());
        let naturals = Arc::new(NaturalNumbers {
            family: nat.as_ref().clone(),
            zero: zero.clone(),
            successor: Expr::Global("succ".into(), vec![], Arc::new(successor_type), None),
        });
        let binary_type = Arc::new(Expr::Pi(
            1,
            nat.clone(),
            Arc::new(Expr::Pi(2, nat.clone(), nat.clone())),
        ));
        let implementation = Arc::new(Expr::Global(
            "multiply_body".into(),
            vec![],
            binary_type.clone(),
            None,
        ));
        let operation = Expr::LeanNatOperation(Arc::new(NaturalOperation {
            function: NaturalFunction::Multiply,
            naturals: naturals.clone(),
            ty: binary_type.clone(),
            body: implementation,
            closed_results: OnceLock::new(),
            booleans: None,
        }));
        let multiply = Expr::Global(
            "multiply".into(),
            vec![],
            binary_type.clone(),
            Some(Arc::new(operation)),
        );
        let record = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
        let constructor_type = Expr::Pi(4, binary_type.clone(), record);
        let constructor = Expr::Global(
            "Record.mk".into(),
            vec![],
            Arc::new(constructor_type.clone()),
            None,
        );
        let projection = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type,
        });
        let heads = |operator: Expr| {
            let eliminate = Expr::Eliminate(Box::new(Elimination {
                family: Box::new(nat.as_ref().clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![("zero".into(), nat.as_ref().clone())],
                motive: Box::new(Expr::Lambda(3, nat.clone(), binary_type.clone())),
                scrutinee: Box::new(zero.clone()),
                branches: vec![operator.clone()],
            }));
            let project = Expr::LeanProject(
                Box::new(apply(constructor.clone(), operator)),
                0,
                projection.clone(),
            );
            (
                Expr::Global(
                    "recursive".into(),
                    vec![],
                    binary_type.clone(),
                    Some(Arc::new(eliminate)),
                ),
                Expr::Global(
                    "projected".into(),
                    vec![],
                    binary_type.clone(),
                    Some(Arc::new(project)),
                ),
            )
        };
        let call = |head, digits: &str| {
            apply(
                apply(head, Expr::LeanNat(digits.into(), naturals.clone())),
                Expr::LeanNat("2".into(), naturals.clone()),
            )
        };
        let (recursive, projected) = heads(multiply);
        let left = call(recursive, "4");
        let right = call(projected.clone(), "4");
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        assert!(kernel.compare_paired_recursive_heads(&left, &right, &mut context));
        assert!(kernel.compare_paired_recursive_heads(&right, &left, &mut context));
        assert!(!kernel.compare_paired_recursive_heads(&left, &call(projected, "5"), &mut context));

        let opaque = Expr::Global("opaque".into(), vec![], binary_type.clone(), None);
        let (recursive, projected) = heads(opaque);
        assert!(!kernel.compare_paired_recursive_heads(
            &call(recursive, "4"),
            &call(projected, "4"),
            &mut context,
        ));
    }

    #[test]
    fn paired_recursive_aliases_require_a_constructor_and_matching_result() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family = Expr::Global("Family".into(), vec![], sort, None);
        let value = |name: &str| Expr::Global(name.into(), vec![], Arc::new(family.clone()), None);
        let ty = Arc::new(Expr::Pi(
            1,
            Arc::new(family.clone()),
            Arc::new(family.clone()),
        ));
        let alias = |name: &str, branch: &str| {
            let body = Expr::Lambda(
                1,
                Arc::new(family.clone()),
                Arc::new(Expr::Eliminate(Box::new(Elimination {
                    family: Box::new(family.clone()),
                    parameters: 0,
                    equality: false,
                    lean_k: None,
                    lean_large_elimination: true,
                    constructors: vec![("zero".into(), family.clone())],
                    motive: Box::new(Expr::Lambda(
                        2,
                        Arc::new(family.clone()),
                        Arc::new(family.clone()),
                    )),
                    scrutinee: var(1),
                    branches: vec![value(branch)],
                }))),
            );
            Expr::Global(
                name.into(),
                vec![],
                ty.clone(),
                Some(Arc::new(Expr::Fix(3, ty.clone(), Arc::new(body)))),
            )
        };
        let left = alias("leftRecursor", "result");
        let same = alias("sameRecursor", "result");
        let different = alias("differentRecursor", "different");
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(4, family.clone())]);
        assert!(kernel.compare_paired_recursive_heads(
            &apply(left.clone(), value("zero")),
            &apply(same, value("zero")),
            &mut context,
        ));
        assert!(!kernel.compare_paired_recursive_heads(
            &apply(left.clone(), value("zero")),
            &apply(different.clone(), value("zero")),
            &mut context,
        ));
        assert!(!kernel.compare_paired_recursive_heads(
            &apply(left, Expr::Var(4)),
            &apply(different, Expr::Var(4)),
            &mut context,
        ));
        assert!(!kernel.comparing_lean_aliases);
    }

    #[test]
    fn lean_string_literal_preserves_unicode_and_compares_contents() {
        let ty = Arc::new(Expr::Global(
            "String".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
            None,
        ));
        let literal = |text: &str| Expr::LeanString(text.into(), ty.clone());
        let mut kernel = Kernel::new();
        let text = literal("日本語\n𝒜");
        assert!(kernel.equal(&text, &literal("日本語\n𝒜")).unwrap());
        assert!(!kernel.equal(&text, &literal("日本語\nA")).unwrap());
        let inferred = kernel.infer(&text, &mut KernelContext::new()).unwrap();
        assert!(kernel.equal(&inferred, &ty).unwrap());
    }

    #[test]
    fn alpha_equal_eliminators_compare_renamed_branch_binders_directly() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let family = Expr::Global("Choice".into(), vec![], Arc::new(sort), None);
        let ctor_ty = Expr::Pi(100, Arc::new(family.clone()), Arc::new(family.clone()));
        let constructor = Expr::Global(
            "Choice.some".into(),
            vec![],
            Arc::new(ctor_ty.clone()),
            None,
        );
        let different_value = Expr::Global("value".into(), vec![], Arc::new(family.clone()), None);
        let case = |binder, body| {
            Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family.clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![("Choice.some".into(), ctor_ty.clone())],
                motive: Box::new(Expr::Lambda(
                    binder,
                    Arc::new(family.clone()),
                    Arc::new(family.clone()),
                )),
                scrutinee: var(99),
                branches: vec![Expr::Lambda(
                    binder,
                    Arc::new(family.clone()),
                    Arc::new(body),
                )],
            }))
        };
        let make_body = |binder| {
            apply(
                constructor.clone(),
                apply(constructor.clone(), Expr::Var(binder)),
            )
        };
        let left = case(1, make_body(1));
        let right = case(2, make_body(2));
        let unequal = case(2, different_value);
        let mut context = KernelContext::from([(99, family)]);
        let mut kernel = Kernel {
            conversion_depth: 1,
            ..Kernel::for_lean(Arc::default())
        };
        assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
        assert!(
            !Kernel::for_lean(Arc::default())
                .equal_in(&left, &unequal, &mut context)
                .unwrap()
        );
    }

    #[test]
    fn failed_constructor_motive_check_keeps_the_outer_context() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let family = Expr::Global("family".into(), vec![], Arc::new(sort.clone()), None);
        let invalid_constructor = Expr::Pi(2, Arc::new(family.clone()), Arc::new(sort));
        let eliminate = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(family.clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![("constructor".into(), invalid_constructor)],
            motive: Box::new(Expr::Lambda(
                3,
                Arc::new(family.clone()),
                Arc::new(family.clone()),
            )),
            scrutinee: var(1),
            branches: vec![Expr::Var(1)],
        }));
        let mut context = KernelContext::from([(1, family)]);
        let mut kernel = Kernel::for_lean(Arc::default());
        assert_eq!(
            kernel.infer(&eliminate, &mut context).unwrap_err(),
            "constructor result family mismatch"
        );
        assert_eq!(context.len(), 1);
        assert!(context.contains_key(&1));
    }

    #[test]
    fn lean_reuses_successful_closed_conversions_across_allocations() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Arc::new(Expr::Global("A".into(), vec![], Arc::new(sort), None));
        let value = Expr::Global("value".into(), vec![], ty.clone(), None);
        let alias = Expr::Global(
            "alias".into(),
            vec![],
            ty.clone(),
            Some(Arc::new(value.clone())),
        );
        let function_type = Arc::new(Expr::Pi(
            1,
            Arc::new(ty.as_ref().clone()),
            Arc::new(ty.as_ref().clone()),
        ));
        let mut function = Expr::Lambda(1, Arc::new(ty.as_ref().clone()), shared_var(1));
        for i in 0..160 {
            function = Expr::Global(
                format!("identity{i}"),
                vec![],
                function_type.clone(),
                Some(Arc::new(function)),
            );
        }
        let call = |arg| apply(function.clone(), arg);
        let mut kernel = Kernel::for_lean(Arc::default());
        assert!(kernel.equal(&alias, &call(value.clone())).unwrap());
        assert_eq!(kernel.closed_conversions.len(), 1);
        kernel.remaining = 1;
        assert!(kernel.equal(&call(value), &alias).unwrap());

        let different = Expr::Global("different".into(), vec![], ty, None);
        kernel.remaining = 1000;
        assert!(!kernel.equal(&alias, &call(different)).unwrap());
        assert_eq!(kernel.closed_conversions.len(), 1);
    }

    #[test]
    fn lean_reuses_open_application_conversions_under_the_same_types() {
        let ty = Expr::Global(
            "A".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
            None,
        );
        let function_type = Arc::new(Expr::Pi(1, Arc::new(ty.clone()), Arc::new(ty.clone())));
        let mut identity = Expr::Lambda(1, Arc::new(ty.clone()), shared_var(1));
        let fast = Expr::Global(
            "identity".into(),
            vec![],
            function_type.clone(),
            Some(Arc::new(identity.clone())),
        );
        for i in 0..160 {
            identity = Expr::Global(
                format!("identityAlias{i}"),
                vec![],
                function_type.clone(),
                Some(Arc::new(identity)),
            );
        }
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(10, ty.clone())]);
        let slow_call = || apply(identity.clone(), Expr::Var(10));
        let fast_call = || apply(fast.clone(), Expr::Var(10));
        assert!(
            kernel
                .equal_in(&slow_call(), &fast_call(), &mut context)
                .unwrap()
        );
        assert_eq!(kernel.scoped_conversions.len(), 1);

        context.insert(11, ty);
        kernel.remaining = 128;
        assert!(
            kernel
                .equal_in(&fast_call(), &slow_call(), &mut context)
                .unwrap()
        );
        assert_eq!(kernel.remaining, 127);
    }

    #[test]
    fn open_conversion_keys_include_types_of_transitive_dependencies() {
        let head = Expr::Global(
            "family".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
            None,
        );
        let left = apply(head.clone(), Expr::Var(1));
        let right = apply(head, Expr::Var(2));
        let mut context = KernelContext::from([
            (1, Expr::Var(3)),
            (2, Expr::Var(3)),
            (3, Expr::Sort(Sort::Lean(Level::number(0)))),
        ]);
        let proof_key = ScopedConversion::new(&left, &right, &context).unwrap();
        context.insert(3, Expr::Sort(Sort::Lean(Level::number(1))));
        let data_key = ScopedConversion::new(&left, &right, &context).unwrap();
        assert!(proof_key != data_key);
        context.remove(&3);
        assert!(ScopedConversion::new(&left, &right, &context).is_none());
    }

    #[test]
    fn lean_syntax_comparison_can_reuse_separately_allocated_application_trees() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Expr::Global("T".into(), vec![], Arc::new(sort), None);
        let domain = Arc::new(ty.clone());
        let function_ty = Expr::Pi(
            1,
            Arc::new(ty.clone()),
            Arc::new(Expr::Pi(2, Arc::new(ty.clone()), Arc::new(ty))),
        );
        let function = Arc::new(Expr::Global(
            "combine".into(),
            vec![],
            Arc::new(function_ty),
            None,
        ));
        let tree = |leaf: &str| {
            let mut shared = Arc::new(Expr::Global(leaf.into(), vec![], domain.clone(), None));
            for _ in 0..12 {
                let partial = Arc::new(Expr::Apply(function.clone(), shared.clone()));
                shared = Arc::new(Expr::Apply(partial, shared));
            }
            shared
        };
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.remaining = 150;
        assert!(kernel.equal(&tree("x"), &tree("x")).unwrap());

        let mut syntax = SyntaxComparison::new(4096, Some(SyntaxMemo::default()));
        assert!(!syntax.equal(&tree("x"), &tree("y")));
    }

    #[test]
    fn syntax_cache_reuses_only_unrenamed_outer_bindings_and_anchors_allocations() {
        let tree = || {
            let mut body = Arc::new(Expr::Var(1));
            for _ in 0..48 {
                body = Arc::new(Expr::Apply(body, Arc::new(Expr::Var(8))));
            }
            body
        };
        let left = tree();
        let right = tree();
        let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
        let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
        let outer = |id, body| lambda(id, Expr::Apply(Arc::new(Expr::Var(9)), body));
        fn compare(
            cache: &mut SharedSyntaxMemo,
            left: &Expr,
            right: &Expr,
            remaining: usize,
        ) -> bool {
            let mut syntax = SyntaxComparison::new(remaining, Some(SyntaxMemo::default()));
            syntax.shared_memo = Some(cache);
            syntax.equal(left, right)
        }
        let mut cache = SharedSyntaxMemo {
            activity: Some(LeanSharedSyntaxStats::default()),
            ..SharedSyntaxMemo::default()
        };
        assert!(compare(
            &mut cache,
            &outer(20, left.clone()),
            &outer(20, right.clone()),
            256
        ));
        assert!(cache.nodes.contains_key(&key));
        let initial = cache.activity.unwrap();

        // Fill the memo with pairs whose first endpoint has been dropped.
        // The live endpoint and both live trees must survive the sweep.
        let live = Arc::new(Expr::Var(0));
        let mut dead_key = None;
        while cache.nodes.len() < SharedSyntaxMemo::CAPACITY {
            let stale = Arc::new(Expr::Var(0));
            let stale_key = (Arc::as_ptr(&stale), Arc::as_ptr(&live));
            cache.nodes.insert(
                stale_key,
                SharedSyntaxEntry {
                    owners: [Arc::downgrade(&stale), Arc::downgrade(&live)],
                    equal: true,
                },
            );
            dead_key = Some(stale_key);
        }
        let new = Arc::new(Expr::Var(0));
        let new_key = (Arc::as_ptr(&new), Arc::as_ptr(&live));
        cache.remember(new_key, &new, &live, true);
        assert!(!cache.nodes.contains_key(&dead_key.unwrap()));
        assert!(cache.nodes.contains_key(&new_key));
        assert!(cache.nodes.contains_key(&key));
        assert_eq!(cache.activity.unwrap().reclaim_sweeps, 1);

        // The cached free variables refer to the innermost of two matching
        // binders. The same result is valid even with only a few probe visits.
        let matching = |body| lambda(1, outer(1, body));
        assert!(compare(
            &mut cache,
            &matching(left.clone()),
            &matching(right.clone()),
            8
        ));

        let matched = cache.activity.unwrap();
        assert!(matched.lookups > initial.lookups);
        assert_eq!(matched.hits, initial.hits + 1);

        // A distinct right-hand binder makes the left variable captured and
        // the right variable free. The preceding cache entry cannot apply.
        assert!(!compare(
            &mut cache,
            &outer(1, left.clone()),
            &outer(2, right.clone()),
            256
        ));

        assert_eq!(cache.activity.unwrap().hits, matched.hits);
        drop(left);
        drop(right);
        let [left, right] = &cache.nodes[&key].owners;
        assert_eq!((left.as_ptr(), right.as_ptr()), key);
        assert!(left.upgrade().is_none());
        assert!(right.upgrade().is_none());
    }

    #[test]
    fn syntax_mismatch_reuse_requires_fuel_and_preserves_alpha_renaming() {
        let head = Arc::new(Expr::Var(8));
        let tree = |id| {
            let mut term = Arc::new(Expr::Var(id));
            for _ in 0..64 {
                term = Arc::new(Expr::Apply(head.clone(), term));
            }
            term
        };
        let left = tree(1);
        let right = tree(2);
        let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
        let outer = |id, body| {
            Expr::Lambda(
                id,
                Arc::new(prop()),
                Arc::new(Expr::Apply(head.clone(), body)),
            )
        };
        let left = outer(1, left);
        let identical_binder = outer(1, right.clone());
        let renamed_binder = outer(2, right);
        let compare = |cache: &mut SharedSyntaxMemo, right: &Expr, budget| {
            let mut syntax = SyntaxComparison::new(budget, Some(SyntaxMemo::default()));
            syntax.shared_memo = Some(cache);
            let equal = syntax.equal(&left, right);
            (equal, budget - syntax.remaining)
        };
        let mut cache = SharedSyntaxMemo {
            activity: Some(LeanSharedSyntaxStats::default()),
            ..SharedSyntaxMemo::default()
        };
        assert_eq!(compare(&mut cache, &identical_binder, 32), (false, 32));
        assert!(!cache.nodes.contains_key(&key));

        let (equal, first_visits) = compare(&mut cache, &identical_binder, 256);
        assert!(!equal);
        assert!(first_visits >= 128);
        assert!(!cache.nodes[&key].equal);
        let (equal, repeat_visits) = compare(&mut cache, &identical_binder, 256);
        assert!(!equal);
        assert!(repeat_visits < 8);

        assert!(compare(&mut cache, &renamed_binder, 256).0);
        assert_eq!(cache.activity.unwrap().mismatch_hits, 1);
    }

    #[test]
    fn lean_projection_wrappers_reuse_deep_syntax_without_widening_admission() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let record = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
        let metadata = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type: record.as_ref().clone(),
        });
        let wrap = |name: &str, body| {
            Expr::Global(
                name.into(),
                vec![],
                Arc::new(Expr::Pi(1, record.clone(), record.clone())),
                Some(Arc::new(Expr::Lambda(1, record.clone(), Arc::new(body)))),
            )
        };
        let projection = wrap(
            "project",
            Expr::LeanProject(Box::new(Expr::Var(1)), 0, metadata),
        );
        let identity = wrap("identity", Expr::Var(1));
        let argument = || {
            let mut term = Expr::Var(8);
            for _ in 0..144 {
                term = apply(term, Expr::Var(9));
            }
            term
        };

        let left = apply(projection.clone(), argument());
        let right = apply(projection.clone(), argument());
        let mut kernel = Kernel::for_lean(Arc::default());
        assert!(kernel.equal(&left, &right).unwrap());
        assert!(
            kernel
                .shared_syntax
                .as_ref()
                .is_some_and(|memo| !memo.nodes.is_empty())
        );
        let first = kernel.checking_steps_used();
        assert!(kernel.equal(&left, &right).unwrap());
        assert!(kernel.checking_steps_used() - first < first);

        let mut retry = Kernel::for_lean(Arc::default());
        retry.retry_composed_small_proof();
        assert!(retry.equal(&left, &right).unwrap());
        assert!(retry.shared_syntax.is_none());

        let mut wider_retry = Kernel::for_lean(Arc::default());
        wider_retry.retry_composed_medium_proof(Some(65_537));
        assert!(wider_retry.equal(&left, &right).unwrap());
        assert!(wider_retry.shared_syntax.is_some());

        let left = apply(identity.clone(), argument());
        let right = apply(identity, argument());
        let mut kernel = Kernel::for_lean(Arc::default());
        assert!(kernel.equal(&left, &right).unwrap());
        assert!(kernel.shared_syntax.is_none());
        assert!(!Kernel::share_projection_syntax(&projection, &projection));
    }

    #[test]
    fn syntax_pairs_do_not_reuse_success_across_different_binders() {
        let tree = |id| {
            let mut shared = Arc::new(Expr::Var(id));
            for _ in 0..5 {
                shared = Arc::new(Expr::Apply(shared.clone(), shared));
            }
            shared
        };
        let left = tree(1);
        let right = tree(2);
        let lambda = |id, argument: Arc<Expr>| {
            Expr::Lambda(
                id,
                Arc::new(prop()),
                Arc::new(Expr::Apply(Arc::new(Expr::Var(4)), argument)),
            )
        };
        let left = apply(lambda(1, left.clone()), lambda(3, left));
        let right = apply(lambda(2, right.clone()), lambda(2, right));
        let mut syntax = SyntaxComparison::new(4096, Some(SyntaxMemo::default()));
        assert!(!syntax.equal(&left, &right));
    }

    #[test]
    fn indexed_syntax_binders_restore_shadowed_positions() {
        let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
        let deep = |outer, inner, variable| {
            let mut term = Expr::Var(variable);
            for _ in 0..12 {
                term = apply(term, Expr::Var(variable));
            }
            let mut body = lambda(inner, term);
            for id in (10..50).rev() {
                body = lambda(id, body);
            }
            lambda(outer, body)
        };
        let left = apply(deep(1, 3, 3), lambda(1, Expr::Var(1)));
        let right = apply(deep(2, 2, 2), lambda(2, Expr::Var(2)));
        let mut syntax = SyntaxComparison::new(1024, None);
        assert!(syntax.equal(&left, &right));
        let index = syntax.binding_index.as_ref().unwrap();
        assert!(index.positions.iter().all(HashMap::is_empty));
        assert!(index.shadowed.is_empty());
        assert!(!syntax.equal(&deep(1, 3, 1), &deep(2, 2, 2)));
        assert!(syntax.equal(&deep(1, 3, 1), &deep(2, 4, 2)));
    }

    #[test]
    fn syntax_comparison_uses_the_nearest_binder_on_either_side() {
        let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
        let left = lambda(1, lambda(3, Expr::Var(1)));
        let right = lambda(2, lambda(2, Expr::Var(2)));
        let mut syntax = SyntaxComparison::new(64, None);
        assert!(!syntax.equal(&left, &right));
        assert!(syntax.equal(&lambda(1, lambda(3, Expr::Var(3))), &right));
        assert!(!syntax.equal(&Expr::Var(1), &Expr::Var(2)));
        assert!(syntax.equal(&Expr::Var(1), &Expr::Var(1)));
    }

    #[test]
    fn exhausted_scans_only_skip_known_insufficient_allowances() {
        fn tree(depth: usize, id: u64) -> Expr {
            if depth == 0 {
                Expr::Var(id)
            } else {
                apply(tree(depth - 1, id), tree(depth - 1, id))
            }
        }

        let term = tree(8, 4);
        let unrelated = tree(8, 5);
        let mut memo = ExhaustedScans::default();
        let mut run = |term: &Expr, allowance| {
            let mut locals = LocalRenaming::default();
            let mut scan = JudgmentScan::new(allowance);
            let encoded = memo.scan(term, &mut locals, &mut scan).is_some();
            (encoded, scan.reused_exhaustions, allowance - scan.remaining)
        };
        assert_eq!(run(&term, 300), (false, 0, 300));
        assert_eq!(run(&term.clone(), 256), (false, 1, 256));
        assert_eq!(run(&unrelated, 256), (false, 0, 256));
        assert_eq!(run(&term, 400), (false, 0, 400));
        assert_eq!(run(&term, 400), (false, 1, 400));
        assert_eq!(run(&term, 512), (true, 0, 511));
    }

    #[test]
    fn deep_judgment_walk_restores_shadowed_binder_indices() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        let outer_variable = Arc::new(Expr::Var(1));
        let mut nested = Expr::Pi(1, outer_variable.clone(), outer_variable.clone());
        for binder in (2..=21).rev() {
            nested = Expr::Pi(binder, sort.clone(), Arc::new(nested));
        }
        let term = Expr::Pi(
            1,
            sort,
            Arc::new(Expr::Apply(Arc::new(nested), outer_variable)),
        );
        let mut renaming = LocalRenaming::default();
        let nodes = CallNode::encode(&term, &mut 128, LocalNames::Renamed(&mut renaming))
            .expect("the binder telescope fits the syntax scan");
        let bound_indices: Vec<_> = nodes
            .into_iter()
            .filter_map(|node| match node {
                CallNode::Bound(index) => Some(index),
                _ => None,
            })
            .collect();
        assert_eq!(bound_indices, [20, 0, 0]);
        assert!(renaming.original_ids.is_empty());
    }

    #[test]
    fn scoped_judgments_compress_shared_applications() {
        fn shared_tree(leaf: Expr, depth: usize) -> Expr {
            let mut tree = Arc::new(leaf);
            for _ in 0..depth {
                tree = Arc::new(Expr::Apply(tree.clone(), tree));
            }
            tree.as_ref().clone()
        }

        fn unshared_tree(leaf: &Expr, depth: usize) -> Expr {
            if depth == 0 {
                leaf.clone()
            } else {
                apply(
                    unshared_tree(leaf, depth - 1),
                    unshared_tree(leaf, depth - 1),
                )
            }
        }

        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let data = Expr::Sort(Sort::Lean(Level::number(1)));
        let context = KernelContext::new();
        let encode = |term: &Expr| ScopedJudgment::new(term, &prop, &context, JUDGMENT_KEY_VISITS);
        let (key, nodes) = encode(&shared_tree(prop.clone(), 14)).unwrap();
        let (same, _) = encode(&shared_tree(prop.clone(), 14)).unwrap();
        let (different, _) = encode(&shared_tree(data, 14)).unwrap();
        assert!(nodes < 100);
        assert!(key == same);
        assert!(key != different);

        let shared_term = shared_tree(prop.clone(), 7);
        let unshared_term = unshared_tree(&prop, 7);
        let (shared, shared_nodes) = encode(&shared_term).unwrap();
        let (unshared, unshared_nodes) = encode(&unshared_term).unwrap();
        assert_eq!(
            judgment_signature(&shared_term, &prop),
            judgment_signature(&unshared_term, &prop),
        );
        assert_eq!(shared_nodes, unshared_nodes);
        assert!(shared == unshared);
        assert!(shared.matches(&unshared_term, &prop, &context, &mut 4096));
        assert!(unshared.matches(&shared_term, &prop, &context, &mut 4096));
        assert!(!shared.matches(&shared_term, &prop, &context, &mut 1));

        // The same large argument fills the bounded argument sample.
        // Distinct application heads must still filter independently.
        let global =
            |name: &str| Expr::Global(name.into(), Vec::new(), Arc::new(prop.clone()), None);
        let argument = shared_tree(prop.clone(), 10);
        assert_ne!(
            judgment_signature(&apply(global("lean:123"), argument.clone()), &prop),
            judgment_signature(&apply(global("lean:456"), argument), &prop),
        );

        let broad = unshared_tree(&prop, 12);
        assert!(encode(&broad).is_none());
        assert!(ScopedJudgment::new(&broad, &prop, &context, LARGE_JUDGMENT_KEY_VISITS).is_some());

        let mut adaptive = JudgmentKeySearch {
            exhausted: ExhaustedScans::default(),
            visit_limit: JUDGMENT_KEY_VISITS,
            failed_at_limit: Some(0),
            activity: Some(Box::default()),
        };
        let unsupported = Expr::Product(Vec::new());
        for _ in 0..16 {
            assert!(
                adaptive
                    .find(JudgmentKind::Conversion, &unsupported, &prop, &context)
                    .is_none()
            );
        }
        assert_eq!(adaptive.failed_at_limit, Some(0));
        for _ in 0..15 {
            assert!(
                adaptive
                    .find(JudgmentKind::Conversion, &broad, &prop, &context)
                    .is_none()
            );
        }
        assert_eq!(adaptive.visit_limit, JUDGMENT_KEY_VISITS);
        assert!(
            adaptive
                .find(JudgmentKind::Conversion, &broad, &prop, &context)
                .is_none()
        );
        assert_eq!(adaptive.visit_limit, LARGE_JUDGMENT_KEY_VISITS);
        assert!(
            adaptive
                .find(JudgmentKind::Conversion, &broad, &prop, &context)
                .is_some()
        );
        let activity = adaptive.activity_mut(JudgmentKind::Conversion).unwrap();
        assert_eq!(activity.attempts, 33);
        assert_eq!(activity.encoded, 1);
        assert_eq!(activity.exhausted, 16);
    }

    #[test]
    fn lean_binder_comparison_does_not_capture_values_from_an_outer_binding() {
        let domain = Expr::Sort(Sort::Lean(Level::number(0)));
        let mut context = KernelContext::from([(1, domain.clone()), (2, domain.clone())]);
        context.local_definitions.insert(2, Arc::new(Expr::Var(1)));
        let mut kernel = Kernel::for_lean(Arc::default());

        // The left body refers to the outer proposition through a local
        // definition. The right body refers to the binder being compared.
        assert!(
            !kernel
                .equal_under_binder(1, &domain, &Expr::Var(2), 1, &Expr::Var(1), &mut context)
                .unwrap()
        );
        assert!(matches!(context.get(&1), Some(Expr::Sort(Sort::Lean(_)))));
        assert!(matches!(
            kernel.whnf_in(&Expr::Var(2), &mut context).unwrap(),
            Expr::Var(1)
        ));
    }

    #[test]
    fn lean_argument_prefix_reuses_only_proved_equalities_in_the_same_scope() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Arc::new(sort.clone());
        let global = |name: &str| Expr::Global(name.into(), vec![], ty.clone(), None);
        let left_argument = global("left");
        let mut right_argument = left_argument.clone();
        for i in 0..160 {
            right_argument = Expr::Global(
                format!("argumentAlias{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(right_argument)),
            );
        }
        let function = Expr::Global(
            "binary".into(),
            vec![],
            Arc::new(Expr::Pi(
                1,
                Arc::new(sort.clone()),
                Arc::new(Expr::Pi(2, Arc::new(sort.clone()), Arc::new(sort.clone()))),
            )),
            None,
        );
        let left = apply(apply(function.clone(), left_argument), global("otherLeft"));
        let right = apply(apply(function, right_argument), global("otherRight"));
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        kernel.enable_cache_stats();

        assert_eq!(
            kernel.equal_neutral_applications(&left, &right, &mut context),
            Ok(Some(false))
        );
        assert_eq!(kernel.checked_argument_prefixes.len(), 1);
        assert_eq!(
            kernel.equal_neutral_applications(&right, &left, &mut context),
            Ok(Some(false))
        );
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.argument_prefix_hits, 1);
        assert_eq!(stats.arguments_reused, 1);

        context.insert(10, sort);
        assert_eq!(
            kernel.equal_neutral_applications(&left, &right, &mut context),
            Ok(Some(false))
        );
        assert_eq!(kernel.cache_stats().unwrap().argument_prefix_hits, 1);
    }

    #[test]
    fn scoped_judgments_do_not_reuse_applications_across_binders() {
        let sort = Expr::Sort(Sort::Lean(Level::number(0)));
        let shared = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
        let under = |binder| {
            Expr::Lambda(
                binder,
                Arc::new(sort.clone()),
                Arc::new(Expr::Apply(Arc::new(Expr::Var(3)), shared.clone())),
            )
        };
        let same_binding = apply(under(1), under(1));
        let different_binding = apply(under(1), under(2));
        let context =
            KernelContext::from([(1, sort.clone()), (2, sort.clone()), (3, sort.clone())]);
        let (same, _) =
            ScopedJudgment::new(&same_binding, &sort, &context, JUDGMENT_KEY_VISITS).unwrap();
        let (different, _) =
            ScopedJudgment::new(&different_binding, &sort, &context, JUDGMENT_KEY_VISITS).unwrap();
        assert!(same != different);
        assert!(same.matches(&same_binding, &sort, &context, &mut 4096));
        assert!(!same.matches(&different_binding, &sort, &context, &mut 4096));
    }

    #[test]
    fn composed_proof_retry_selects_only_exhausted_medium_theorems() {
        for (occurrences, expected) in [
            (None, false),
            (Some(65_536), false),
            (Some(65_537), true),
            (Some(131_072), true),
            (Some(131_073), false),
        ] {
            assert_eq!(
                Kernel::can_retry_composed_medium_proof(occurrences, CHECKING_STEP_LIMIT),
                expected
            );
            assert!(!Kernel::can_retry_composed_medium_proof(
                occurrences,
                "logical term type mismatch"
            ));
        }
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        kernel.retry_composed_medium_proof(Some(65_537));
        assert_eq!(kernel.remaining, 100_000_000);
        assert!(kernel.canonical_judgments.is_some());
        kernel.tick().unwrap();
        assert_eq!(kernel.cache_stats().unwrap().composed_proof_retry_steps, 1);
    }

    #[test]
    fn nested_abstract_proof_lets_share_one_budget() {
        for count in [24, 160] {
            let mut body = Expr::Var(2);
            for id in (3..3 + count).rev() {
                body = Expr::Let(
                    id,
                    Box::new(Expr::Var(1)),
                    Box::new(Expr::Var(2)),
                    Box::new(body),
                );
            }
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.set_checking_budget(4000);
            let mut context = KernelContext::from([
                (1, Expr::Sort(Sort::Lean(Level::number(0)))),
                (2, Expr::Var(1)),
            ]);
            let scope = Arc::new(0);
            context.judgment_scope = Some(scope.clone());
            assert!(matches!(
                kernel.infer(&body, &mut context).unwrap(),
                Expr::Var(1)
            ));
            assert_eq!(kernel.checking_steps_used(), 5 * count as usize + 1);
            assert_eq!(context.len(), 2);
            assert!(matches!(context.get(&2), Some(Expr::Var(1))));
            assert!(Arc::ptr_eq(
                context.judgment_scope.as_ref().unwrap(),
                &scope
            ));
        }
    }

    #[test]
    fn scoped_conversion_does_not_rename_away_local_values() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Expr::Global("lean:70".into(), vec![], Arc::new(sort), None);
        let f = Expr::Global(
            "lean:71".into(),
            vec![],
            Arc::new(Expr::Pi(20, Arc::new(ty.clone()), Arc::new(ty.clone()))),
            None,
        );
        let wrap = |id| (0..160).fold(Expr::Var(id), |value, _| apply(f.clone(), value));
        let mut context =
            KernelContext::from([(1, ty.clone()), (2, ty.clone()), (3, ty.clone()), (4, ty)]);
        // The outer local definition refers to local 1 only through local 3.
        context.local_definitions.insert(3, Arc::new(Expr::Var(1)));
        context.local_definitions.insert(4, Arc::new(Expr::Var(3)));
        context.let_scope = 1;

        let from_definition = wrap(4);
        let same_value = wrap(1);
        let different_value = wrap(2);
        for composed in [false, true] {
            let mut kernel = Kernel::for_lean(Arc::default());
            if composed {
                kernel.configure_lean_declaration(Some(LARGE_JUDGMENT_PROOF_OCCURRENCES + 1), true);
            } else {
                kernel.enable_checked_term_cache();
            }
            assert!(
                kernel
                    .equal_in(&from_definition, &same_value, &mut context)
                    .unwrap()
            );
            if let Some(memo) = &kernel.canonical_judgments {
                assert!(memo.observed(
                    JudgmentKind::Conversion,
                    judgment_signature(&from_definition, &same_value)
                ));
            } else {
                assert!(
                    !kernel
                        .checked_terms
                        .as_ref()
                        .unwrap()
                        .conversions
                        .is_empty()
                );
            }
            assert!(
                !kernel
                    .equal_in(&from_definition, &different_value, &mut context)
                    .unwrap()
            );
        }
    }

    #[test]
    fn scoped_keys_preserve_binder_structure_and_free_domains() {
        let term = |outer, inner, reference| {
            Expr::Lambda(
                outer,
                Arc::new(Expr::Var(90)),
                Arc::new(Expr::Lambda(
                    inner,
                    Arc::new(Expr::Var(outer)),
                    Arc::new(Expr::Var(reference)),
                )),
            )
        };
        let context = KernelContext::from([(90, Expr::Sort(Sort::Lean(Level::number(1))))]);
        // The outer binder may shadow a free variable from its own domain.
        let original = term(90, 91, 91);
        let renamed = term(92, 93, 93);
        let other_binding = term(92, 93, 92);
        let key = ScopedConversion::new(&original, &original, &context).unwrap();
        assert!(Some(&key) == ScopedConversion::new(&renamed, &original, &context).as_ref());
        assert!(Some(&key) != ScopedConversion::new(&renamed, &other_binding, &context).as_ref());
        assert!(ScopedConversion::new(&original, &renamed, &KernelContext::new()).is_none());

        let sort = |level| Expr::Sort(Sort::Lean(Level::number(level)));
        let dependent = KernelContext::from([(90, Expr::Var(94)), (94, sort(0))]);
        let renamed_context = KernelContext::from([(90, Expr::Var(95)), (95, sort(0))]);
        let changed = KernelContext::from([(90, Expr::Var(95)), (95, sort(1))]);
        let missing = KernelContext::from([(90, Expr::Var(95))]);
        let mut other_let_scope = renamed_context.clone();
        other_let_scope.let_scope = 1;
        let (key, _) = ScopedJudgment::new(&original, &original, &dependent, 4096).unwrap();
        assert!(key.matches(&renamed, &original, &renamed_context, &mut 4096));
        assert!(!key.matches(&renamed, &original, &changed, &mut 4096));
        assert!(!key.matches(&renamed, &original, &missing, &mut 4096));
        assert!(!key.matches(&renamed, &original, &other_let_scope, &mut 4096));
    }

    #[test]
    fn large_proof_checks_reuse_only_the_same_scoped_typing_judgment() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let mut function_type = Expr::Pi(
            1,
            Arc::new(sort.clone()),
            Arc::new(Expr::Pi(2, shared_var(1), shared_var(1))),
        );
        let function_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(2))));
        for index in 0..160 {
            function_type = Expr::Global(
                format!("dependentTypeAlias{index}"),
                vec![],
                function_sort.clone(),
                Some(Arc::new(function_type)),
            );
        }
        let function_type = Arc::new(function_type);
        let function = Expr::Global("f".into(), vec![], function_type.clone(), None);
        let term = |ty, value| apply(apply(function.clone(), Expr::Var(ty)), Expr::Var(value));
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_checked_term_cache();
        kernel.enable_cache_stats();
        let mut original = KernelContext::from([(10, sort.clone()), (11, Expr::Var(10))]);
        kernel
            .check(&term(10, 11), &Expr::Var(10), &mut original)
            .unwrap();

        let other_function = Expr::Global("g".into(), vec![], function_type, None);
        let other_term = apply(apply(other_function, Expr::Var(10)), Expr::Var(11));
        kernel
            .check(&other_term, &Expr::Var(10), &mut original)
            .unwrap();
        assert!(kernel.cache_stats().unwrap().checking_keys.filtered > 0);
        kernel.remaining = 1;
        kernel
            .check(&other_term, &Expr::Var(10), &mut original)
            .unwrap();
        assert_eq!(kernel.remaining, 0);

        let mut renamed = KernelContext::from([(20, sort.clone()), (21, Expr::Var(20))]);
        kernel.remaining = 1;
        kernel
            .check(&term(20, 21), &Expr::Var(20), &mut renamed)
            .unwrap();
        assert_eq!(kernel.remaining, 0);

        // The argument still mentions the same local type, but its sort
        // changed. Using the cached judgment would miss this dependency.
        renamed.insert(20, Expr::Sort(Sort::Lean(Level::number(2))));
        kernel.remaining = 10_000;
        assert!(
            kernel
                .check(&term(20, 21), &Expr::Var(20), &mut renamed)
                .is_err()
        );

        renamed.insert(20, sort.clone());
        renamed.insert(22, sort);
        kernel.remaining = 10_000;
        assert!(
            kernel
                .check(&term(20, 21), &Expr::Var(22), &mut renamed)
                .is_err()
        );
    }

    #[test]
    fn lean_whnf_reuses_open_applications_without_conversion() {
        let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
        let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
        let mut function = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
        for i in 0..40 {
            function = Expr::Global(
                format!("identity{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(function)),
            );
        }

        let mut kernel = Kernel::for_lean(Arc::default());
        let closed = apply(function.clone(), p);
        assert!(matches!(kernel.whnf(&closed).unwrap(), Expr::Global(..)));
        kernel.remaining = 1;
        assert!(matches!(
            kernel.whnf(&closed.clone()).unwrap(),
            Expr::Global(..)
        ));
        assert_eq!(kernel.remaining, 0);

        let open = apply(function, Expr::Var(2));
        let mut context = KernelContext::from([(2, prop())]);
        kernel.remaining = 100;
        assert!(matches!(
            kernel.whnf_in(&open, &mut context).unwrap(),
            Expr::Var(2)
        ));
        kernel.remaining = 1;
        assert!(matches!(kernel.whnf(&open).unwrap(), Expr::Var(2)));
        assert_eq!(kernel.remaining, 0);
    }

    #[test]
    fn lean_whnf_does_not_cache_open_reductions_that_use_conversion() {
        let proposition = |name: &str| Expr::Global(name.into(), vec![], Arc::new(prop()), None);
        let p = proposition("P");
        let q = proposition("Q");
        let output = Expr::Sort(Sort::Type(Level::number(0)));
        let checked = Expr::Global("checked".into(), vec![], Arc::new(output.clone()), None);
        let body = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(p.clone()),
            parameters: 0,
            equality: false,
            lean_k: Some(vec![(Expr::Var(1), Expr::Var(5))]),
            lean_large_elimination: false,
            constructors: vec![("k".into(), p.clone())],
            motive: Box::new(p.clone()),
            scrutinee: var(1),
            branches: vec![Expr::Tuple(vec![checked])],
        }));
        let tuple_type = Expr::Product(vec![output]);
        let ty = Arc::new(Expr::Pi(
            1,
            Arc::new(p.clone()),
            Arc::new(Expr::Pi(
                5,
                Arc::new(p.clone()),
                Arc::new(tuple_type.clone()),
            )),
        ));
        let mut function = Expr::Lambda(
            1,
            Arc::new(p.clone()),
            Arc::new(Expr::Lambda(5, Arc::new(p.clone()), Arc::new(body))),
        );
        for i in 0..40 {
            function = Expr::Global(
                format!("case{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(function)),
            );
        }
        let open = apply(apply(function, Expr::Var(2)), Expr::Var(3));
        let projection = Expr::Lambda(4, Arc::new(tuple_type), Arc::new(Expr::Project(var(4), 0)));
        let nested = apply(projection, open);
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut same = KernelContext::from([(2, p.clone()), (3, p.clone())]);
        assert!(matches!(
            kernel.whnf_in(&nested, &mut same).unwrap(),
            Expr::Global(name, ..) if name == "checked"
        ));
        let mut different = KernelContext::from([(2, p), (3, q)]);
        assert!(matches!(
            kernel.whnf_in(&nested, &mut different).unwrap(),
            Expr::Project(..)
        ));
    }

    #[test]
    fn nested_checking_allowances_preserve_the_global_step_count() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(100);
        let outer = kernel.reserve_checking_steps(60);
        assert_eq!(kernel.checking_steps_used(), 0);

        kernel.tick().unwrap();
        let inner = kernel.reserve_checking_steps(10);
        assert_eq!(kernel.checking_steps_used(), 1);
        kernel.tick().unwrap();
        assert_eq!(kernel.checking_steps_used(), 2);
        kernel.release_checking_steps(inner);
        assert_eq!(kernel.checking_steps_used(), 2);
        kernel.release_checking_steps(outer);
        assert_eq!(kernel.checking_steps_used(), 2);
        assert_eq!(kernel.remaining, 98);
    }

    #[test]
    fn composed_small_proof_let_retry_requires_exhaustion_and_uses_checked_lets() {
        for (occurrences, allowed) in [
            (None, false),
            (Some(SMALL_LEAN_THEOREM_OCCURRENCES), true),
            (Some(SMALL_LEAN_THEOREM_OCCURRENCES + 1), false),
        ] {
            assert_eq!(
                Kernel::can_retry_small_proof(occurrences, CHECKING_STEP_LIMIT),
                allowed,
            );
            assert!(!Kernel::can_retry_small_proof(
                occurrences,
                "logical term type mismatch",
            ));
        }
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(5007), false);
        kernel.retry_composed_small_proof_lets();
        assert!(kernel.use_proof_let_definitions);
        assert!(kernel.canonical_judgments.is_some());
        assert_eq!(kernel.remaining, 4_000_000);
    }

    #[test]
    fn extending_deep_lean_theorem_budget_preserves_spent_steps() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(4_461_972), true);
        kernel.tick().unwrap();
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Deep);
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Deep);
        assert_eq!(kernel.remaining, SHARED_LEAN_THEOREM_BUDGET - 1);
        assert_eq!(kernel.checking_steps_used(), 1);
    }

    #[test]
    fn shared_ordinary_lean_theorem_budget_extends_only_the_default_ordinary_tier() {
        for (proof, occurrences, explicit, expected) in [
            (
                LeanTheoremBudget::SharedOrdinary,
                21_049_334,
                false,
                SHARED_ORDINARY_LEAN_THEOREM_BUDGET,
            ),
            (
                LeanTheoremBudget::SharedOrdinary,
                21_049_334,
                true,
                VERY_LARGE_LEAN_THEOREM_BUDGET,
            ),
            (
                LeanTheoremBudget::SharedOrdinary,
                MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1,
                false,
                SHARED_LEAN_THEOREM_BUDGET,
            ),
            (
                LeanTheoremBudget::DeepSharedOrdinary,
                195_841_437,
                false,
                DEEP_SHARED_ORDINARY_LEAN_THEOREM_BUDGET,
            ),
            (
                LeanTheoremBudget::DeepSharedOrdinary,
                195_841_437,
                true,
                VERY_LARGE_LEAN_THEOREM_BUDGET,
            ),
        ] {
            let mut kernel = Kernel::for_lean(Arc::default());
            if explicit {
                kernel.set_checking_budget(VERY_LARGE_LEAN_THEOREM_BUDGET);
            }
            kernel.configure_lean_declaration(Some(occurrences), !explicit);
            kernel.tick().unwrap();
            kernel.extend_shared_lean_theorem_budget(!explicit, proof);
            assert_eq!(kernel.checking_step_limit(), expected);
            assert_eq!(kernel.checking_steps_used(), 1);
            let lookup_only = !explicit && matches!(proof, LeanTheoremBudget::DeepSharedOrdinary);
            assert_eq!(
                kernel
                    .shaped_conversions
                    .lookup_only_normalization_enabled(),
                lookup_only
            );
            assert_eq!(
                matches!(
                    kernel.fix_normalization,
                    FixNormalization::Pending { lookup_only: true }
                ),
                lookup_only,
            );
        }
    }

    #[test]
    fn lean_large_definitions_respect_explicit_checking_steps() {
        for (occurrences, limit, default, wanted) in [
            (1_048_576, LEAN_CHECKING_BUDGET, true, LEAN_CHECKING_BUDGET),
            (1_048_577, LEAN_CHECKING_BUDGET, true, 32_000_000),
            (1_048_577, 9, false, 9),
        ] {
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.set_checking_budget(limit);
            kernel.tick().unwrap();
            kernel.configure_lean_declaration(None, default);
            kernel.configure_lean_definition(occurrences, default);
            assert_eq!(kernel.remaining, wanted - 1);
            assert_eq!(kernel.checking_steps_used(), 1);
            assert_eq!(
                kernel.canonical_judgments.is_some(),
                occurrences > 1_048_576
            );
        }
    }

    #[test]
    fn exact_normalization_admission_respects_type_and_value_scopes() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        assert_eq!(
            kernel.normalized_application_capacity,
            NORMALIZED_APPLICATION_CAPACITY
        );
        kernel.enable_scoped_normalization_admission();
        assert_eq!(
            kernel.normalized_application_capacity,
            SCOPED_NORMALIZED_APPLICATION_CAPACITY,
        );

        let body = (100..240).fold(
            Expr::Lambda(20, Arc::new(prop()), shared_var(20)),
            |body, id| Expr::Let(id, Box::new(prop()), Box::new(prop()), Box::new(body)),
        );
        let term = apply(Expr::Lambda(10, Arc::new(prop()), Arc::new(body)), prop());
        let Expr::Apply(function, argument) = &term else {
            unreachable!()
        };
        let mut context = KernelContext::new();
        context.judgment_scope = Some(Arc::new(0));
        assert!(matches!(
            kernel.whnf_in(&term, &mut context).unwrap(),
            Expr::Lambda(..)
        ));

        let key = (
            Arc::as_ptr(function) as usize,
            Arc::as_ptr(argument) as usize,
            0,
        );
        let entry = kernel
            .normalized_applications
            .get_mut(&key)
            .expect("scoped normalization");
        assert!(Arc::ptr_eq(
            entry.judgment_scope.as_ref().unwrap(),
            context.judgment_scope.as_ref().unwrap(),
        ));
        // Exercise the dependency bookkeeping for an admitted result that
        // needed conversion, independently of the long neutral reduction.
        entry.used_conversion = true;
        let initial = kernel.checking_steps_used();
        kernel.whnf_in(&term, &mut context).unwrap();
        assert_eq!(kernel.checking_steps_used() - initial, 1);
        assert!(kernel.whnf_used_conversion);
        assert_eq!(
            kernel
                .cache_stats
                .as_ref()
                .unwrap()
                .stats
                .scoped_normalization_hits,
            1
        );

        let mut other_value = context.clone();
        other_value.let_scope = 12;
        let mut other_type = context.clone();
        other_type.insert(3, prop());
        other_type.judgment_scope = Some(Arc::new(0));
        for other in [&mut other_type, &mut other_value] {
            kernel.whnf_used_conversion = false;
            kernel.whnf_in(&term, other).unwrap();
            assert!(!kernel.whnf_used_conversion);
        }
        assert_eq!(
            kernel
                .cache_stats
                .as_ref()
                .unwrap()
                .stats
                .scoped_normalization_hits,
            1
        );
    }

    #[test]
    fn shared_theorem_budget_extension_preserves_an_explicit_limit() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(62_000_000), true);
        assert_eq!(kernel.checking_budget, VERY_LARGE_LEAN_THEOREM_BUDGET);
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
        assert_eq!(kernel.checking_budget, DENSE_LEAN_THEOREM_BUDGET);
        assert!(!kernel.reduce_two_branch_recursors);
        kernel.tick().unwrap();
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::LargeDense);
        assert_eq!(kernel.checking_budget, WIDE_LEAN_THEOREM_BUDGET);
        assert_eq!(kernel.checking_steps_used(), 1);
        assert!(kernel.reduce_two_branch_recursors);

        kernel.set_checking_budget(17);
        kernel.extend_shared_lean_theorem_budget(false, LeanTheoremBudget::LargeDense);
        assert_eq!(kernel.checking_budget, 17);
        assert_eq!(kernel.remaining, 17);
        assert!(!kernel.reduce_two_branch_recursors);
        kernel.configure_lean_wide_theorem(false);
        assert_eq!(kernel.remaining, 17);
        assert!(!kernel.reduce_two_branch_recursors);
        kernel.configure_lean_wide_theorem(true);
        assert_eq!(kernel.remaining, WIDE_LEAN_THEOREM_BUDGET);
        assert!(kernel.reduce_two_branch_recursors);
    }

    #[test]
    fn normalization_depth_diagnostics_sample_the_failing_call_and_its_callers() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        kernel.whnf_depth = 3;
        let term = (0..3).fold(Expr::Var(42), |inner, _| Expr::Project(Box::new(inner), 0));
        let mut context = KernelContext::from([(42, prop())]);

        assert_eq!(
            kernel.whnf_in(&term, &mut context).unwrap_err(),
            WHNF_DEPTH_LIMIT
        );
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.normalization_depth_exhaustions, 1);
        let trace = stats.last_normalization_depth_trace.unwrap();
        assert_eq!(trace.steps, 3);
        assert_eq!(trace.leaf.local_bindings, 1);
        assert_eq!(trace.leaf.call, LeanNormalizationCall::ProjectionReceiver);
        assert_eq!(trace.calls_by_kind.projection_receiver, 2);
        assert_eq!(trace.calls_by_kind.other, 1);
        assert_eq!(
            trace.callers[0].unwrap().call,
            LeanNormalizationCall::ProjectionReceiver
        );
        assert_eq!(trace.propagated_calls, 3);
        assert!(trace.callers[0].is_some());
        assert!(trace.callers[1].is_some());
        assert!(trace.callers[2].is_none());
    }

    #[test]
    fn large_dense_projection_budget_retains_explicit_probe_policy() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(553_807_627), true);
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::LargeDense);
        assert!(kernel.shorten_dense_projection_probes);
        assert!(!kernel.paired_beta_enabled);
        assert!(kernel.fix_substitutions.is_some());

        kernel.set_checking_budget(17);
        kernel.configure_lean_declaration(Some(553_807_627), false);
        kernel.extend_shared_lean_theorem_budget(false, LeanTheoremBudget::LargeDense);
        assert!(kernel.shorten_lean_probes);
        assert!(!kernel.shorten_dense_projection_probes);
        assert!(kernel.paired_beta_enabled);
        assert!(kernel.fix_substitutions.is_none());
        assert_eq!(kernel.remaining, 17);
    }

    #[test]
    fn short_dense_retry_requires_fuel_exhaustion_with_standard_probes() {
        let occurrences = Some(19_672_894);
        assert!(Kernel::can_retry_short_dense_proof(
            occurrences,
            CHECKING_STEP_LIMIT
        ));
        assert!(!Kernel::can_retry_short_dense_proof(
            occurrences,
            CONVERSION_DEPTH_LIMIT
        ));
        assert!(!Kernel::can_retry_short_dense_proof(
            Some(MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1),
            CHECKING_STEP_LIMIT,
        ));

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.retry_short_lean_proof(occurrences, Some(LeanTheoremBudget::Dense));
        assert!(kernel.shorten_lean_probes);
        assert!(!kernel.shorten_dense_projection_probes);
        assert_eq!(kernel.checking_step_limit(), DENSE_LEAN_THEOREM_BUDGET);
        assert_eq!(kernel.checking_steps_used(), 0);
    }

    #[test]
    fn lean_eliminator_branch_chain_uses_one_normalization_frame() {
        let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family = Arc::new(Expr::Global(
            "Family".into(),
            vec![],
            universe.clone(),
            None,
        ));
        let constructor = Expr::Global("Family.mk".into(), vec![], family.clone(), None);
        let mut term = prop();
        let length = 1024;
        for index in 0..length {
            let continuation = Expr::Global(
                format!("branch{index}"),
                vec![],
                universe.clone(),
                Some(Arc::new(term)),
            );
            term = Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family.as_ref().clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: false,
                constructors: vec![("Family.mk".into(), family.as_ref().clone())],
                motive: Box::new(prop()),
                scrutinee: Box::new(constructor.clone()),
                branches: vec![continuation],
            }));
        }
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.whnf_depth = 8;
        let result = kernel.whnf(&term).unwrap();
        assert!(matches!(result, Expr::Sort(sort) if sort.is_prop()));
        assert!(kernel.checking_steps_used() < 5 * length);
    }

    #[test]
    fn compact_dense_import_extends_only_the_initial_check() {
        let occurrences = Some(62_758_919);
        let mut initial = Kernel::for_lean(Arc::default());
        initial.configure_lean_declaration(occurrences, true);
        initial.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
        initial.tick().unwrap();
        initial.extend_lean_compact_dense_checking_budget();
        assert_eq!(initial.checking_step_limit(), 384_000_000);
        assert_eq!(initial.replay_checking_steps_used(), 1);

        let mut retry = Kernel::for_lean(Arc::default());
        retry.retry_short_lean_proof(occurrences, Some(LeanTheoremBudget::Dense));
        assert_eq!(retry.checking_step_limit(), DENSE_LEAN_THEOREM_BUDGET);
    }

    #[test]
    fn short_small_retry_keeps_the_ordinary_checking_budget() {
        let occurrences = Some(SMALL_LEAN_THEOREM_OCCURRENCES);
        assert!(Kernel::can_retry_small_proof(
            occurrences,
            CHECKING_STEP_LIMIT
        ));
        assert!(!Kernel::can_retry_small_proof(
            occurrences,
            WHNF_DEPTH_LIMIT
        ));
        assert!(!Kernel::can_retry_small_proof(
            Some(SMALL_LEAN_THEOREM_OCCURRENCES + 1),
            CHECKING_STEP_LIMIT,
        ));

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.retry_short_lean_proof(occurrences, None);
        assert!(kernel.shorten_lean_probes);
        assert_eq!(kernel.checking_step_limit(), LEAN_CHECKING_BUDGET);
        assert_eq!(kernel.checking_steps_used(), 0);
    }

    #[test]
    fn lean_definition_retry_charges_the_initial_steps_against_the_total_budget() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_definition(1024, true);
        assert_eq!(
            kernel.lean_definition_retry_budget(CONVERSION_DEPTH_LIMIT),
            None
        );
        kernel.remaining = 3;
        assert_eq!(
            kernel.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
            Some(13_000_003)
        );
        kernel.natural_programs.remaining = Some(0);
        assert_eq!(
            kernel.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
            None
        );

        let mut large = Kernel::for_lean(Arc::default());
        large.configure_lean_definition(1_048_577, true);
        assert_eq!(
            large.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
            None
        );
    }

    #[test]
    fn lean_theorem_budget_tracks_expanded_occurrence_boundaries() {
        for (occurrences, total, unary_probe) in [
            (65_536, 3_000_000, false),
            (65_537, 4_000_000, false),
            (131_072, 4_000_000, false),
            (131_073, 16_000_000, false),
            (MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES - 1, 16_000_000, false),
            (MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES, 16_000_000, true),
            (LARGE_JUDGMENT_PROOF_OCCURRENCES, 16_000_000, true),
            (LARGE_JUDGMENT_PROOF_OCCURRENCES + 1, 16_000_000, false),
            (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, 16_000_000, false),
            (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1, 32_000_000, false),
        ] {
            let large = occurrences > LARGE_JUDGMENT_PROOF_OCCURRENCES;
            let key_visits = if large {
                LARGE_JUDGMENT_KEY_VISITS
            } else {
                JUDGMENT_KEY_VISITS
            };
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.tick().unwrap();
            kernel.configure_lean_declaration(Some(occurrences), true);
            assert_eq!(kernel.remaining, total - 1);
            assert!(kernel.checked_terms.is_some());
            assert_eq!(
                kernel.canonical_judgments.is_some(),
                occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES,
            );
            assert_eq!(kernel.judgment_key_search.visit_limit, key_visits);
            assert_eq!(kernel.absent_in_beta_bodies.is_some(), large);
            assert_eq!(kernel.batch_reduction_captures, large);
            assert_eq!(
                kernel.shorten_lean_probes,
                occurrences > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
            );
            assert_eq!(kernel.single_argument_known_proofs, unary_probe);
            assert_eq!(
                kernel.fix_substitutions.is_some(),
                occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES && !large,
            );
            assert_eq!(
                kernel.normalized_application_capacity,
                if large && occurrences <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES {
                    LARGE_THEOREM_NORMALIZED_APPLICATION_CAPACITY
                } else {
                    NORMALIZED_APPLICATION_CAPACITY
                },
            );
            assert_eq!(
                matches!(
                    kernel.fix_normalization,
                    FixNormalization::Pending { lookup_only: false }
                ),
                large && occurrences <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
            );

            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.set_checking_budget(98_765);
            kernel.tick().unwrap();
            kernel.configure_lean_declaration(Some(occurrences), false);
            assert_eq!(kernel.remaining, 98_764);
            assert_eq!(kernel.checking_steps_used(), 1);
            assert!(kernel.fix_substitutions.is_none());
            assert!(kernel.checked_terms.is_some());
            assert_eq!(
                kernel.canonical_judgments.is_some(),
                occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES,
            );
            assert_eq!(kernel.judgment_key_search.visit_limit, key_visits);
            assert_eq!(kernel.absent_in_beta_bodies.is_some(), large);
            assert_eq!(kernel.batch_reduction_captures, large);
            assert_eq!(
                kernel.shorten_lean_probes,
                occurrences > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
            );
            assert_eq!(kernel.single_argument_known_proofs, unary_probe);
            assert_eq!(
                kernel.normalized_application_capacity,
                NORMALIZED_APPLICATION_CAPACITY
            );
            assert!(matches!(
                kernel.fix_normalization,
                FixNormalization::Disabled
            ));
        }
        for (occurrences, shorten) in [
            (LARGE_JUDGMENT_PROOF_OCCURRENCES + 1, false),
            (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, false),
            (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1, true),
        ] {
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.set_checking_budget(1_000_000_000);
            kernel.configure_lean_declaration(Some(occurrences), false);
            assert_eq!(kernel.shorten_lean_probes, shorten);
            assert_eq!(kernel.remaining, 1_000_000_000);
        }
    }

    #[test]
    fn small_lean_theorems_without_outer_binders_retain_more_normal_forms() {
        let bound = SMALL_LEAN_THEOREM_OCCURRENCES;
        let forall = Expr::Pi(1, Arc::new(prop()), Arc::new(prop()));
        for (size, ty, expected) in [
            (
                Some(bound),
                prop(),
                CLOSED_THEOREM_NORMALIZED_APPLICATION_CAPACITY,
            ),
            (Some(bound + 1), prop(), NORMALIZED_APPLICATION_CAPACITY),
            (Some(bound), forall, NORMALIZED_APPLICATION_CAPACITY),
            (None, prop(), NORMALIZED_APPLICATION_CAPACITY),
        ] {
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.configure_lean_theorem_normalization(size, &ty);
            assert_eq!(kernel.normalized_application_capacity, expected);
        }
    }

    #[test]
    fn lean_whnf_cache_admits_new_results_after_reaching_capacity() {
        let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
        let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
        let mut function = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
        for i in 0..40 {
            function = Expr::Global(
                format!("identity{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(function)),
            );
        }

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        let oldest = apply(function.clone(), p.clone());
        kernel.whnf(&oldest).unwrap();
        let mut newest = oldest.clone();
        for _ in 0..NORMALIZED_APPLICATION_CAPACITY {
            newest = apply(function.clone(), p.clone());
            kernel.whnf(&newest).unwrap();
        }

        assert_eq!(
            kernel.normalized_applications.len(),
            NORMALIZED_APPLICATION_CAPACITY
        );
        let storage = kernel.cache_stats().unwrap().normalization_storage;
        assert_eq!(
            storage.application_capacity,
            NORMALIZED_APPLICATION_CAPACITY
        );
        assert_eq!(storage.application_entries, NORMALIZED_APPLICATION_CAPACITY);
        assert_eq!(storage.application_evictions, 1);
        kernel.remaining = 1;
        assert!(matches!(kernel.whnf(&newest).unwrap(), Expr::Global(..)));
        kernel.remaining = 1;
        assert_eq!(
            kernel.whnf(&oldest).unwrap_err(),
            "logical checking resource limit: incomplete"
        );
    }

    #[test]
    fn fix_normalization_reuses_only_completed_unfolding() {
        let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let function = Expr::Fix(
            1,
            Arc::new(Expr::Pi(2, ty.clone(), ty.clone())),
            Arc::new(Expr::Lambda(2, ty.clone(), shared_var(2))),
        );
        let alias = |result| {
            (0..180).fold(result, |body, id| {
                Expr::Global(
                    format!("alias{id}"),
                    vec![],
                    ty.clone(),
                    Some(Arc::new(body)),
                )
            })
        };
        let mut kernel = Kernel::new();
        kernel.enable_cache_stats();
        kernel.fix_normalization = FixNormalization::Active(Box::new(ShapeConversions::new()));
        kernel.whnf_used_conversion = true;
        let neutral = apply(function.clone(), alias(Expr::Var(7)));
        assert!(matches!(kernel.whnf(&neutral).unwrap(), Expr::Apply(..)));
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 0);
        assert!(kernel.whnf_used_conversion);

        let constructor = Expr::Global("constructor".into(), vec![], ty.clone(), None);
        let argument = alias(constructor);
        let expensive = apply(function.clone(), argument.clone());
        kernel.set_checking_budget(3);
        assert_eq!(kernel.whnf(&expensive).unwrap_err(), CHECKING_STEP_LIMIT);
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 0);
        assert!(kernel.whnf_used_conversion);

        kernel.set_checking_budget(512);
        assert!(
            matches!(kernel.whnf(&expensive).unwrap(), Expr::Global(name, ..) if name == "constructor")
        );
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.fix_normalization_entries, 1);
        assert_eq!(stats.fix_normalization_hits, 0);

        let invalid = Expr::Fix(
            20,
            Arc::new(Expr::Pi(21, ty.clone(), ty.clone())),
            Arc::new(Expr::Lambda(
                21,
                ty.clone(),
                Arc::new(apply(Expr::Var(20), Expr::Var(21))),
            )),
        );
        kernel.set_checking_budget(512);
        assert!(kernel.whnf(&apply(invalid, argument.clone())).is_err());
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 1);

        let independently_wrapped = apply(function, argument);
        kernel.set_checking_budget(8);
        assert!(
            matches!(kernel.whnf(&independently_wrapped).unwrap(), Expr::Global(name, ..) if name == "constructor")
        );
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
        assert!(kernel.whnf_used_conversion);
    }

    #[test]
    fn lean_structural_guard_worklist_reduces_deep_constructor_chains() {
        std::thread::Builder::new()
            .stack_size(64 * 1024 * 1024)
            .spawn(check_lean_structural_guard_chain)
            .unwrap()
            .join()
            .unwrap();
    }

    fn check_lean_structural_guard_chain() {
        let ty = Arc::new(Expr::Sort(Sort::Type(Level::number(0))));
        let fix = Expr::Fix(
            20,
            Arc::new(Expr::Pi(21, ty.clone(), ty.clone())),
            Arc::new(Expr::Lambda(21, ty.clone(), shared_var(21))),
        );
        let constructor = Expr::Global("constructor".into(), vec![], ty, None);
        let nested = (0..1_024).fold(constructor, |argument, _| apply(fix.clone(), argument));

        let mut ordinary = Kernel::for_lean(Arc::default());
        ordinary.whnf_depth = 128;
        let error = ordinary.whnf(&nested).unwrap_err();
        assert!(ordinary.can_retry_structural_guards(&error));

        let mut worklist = Kernel::for_lean(Arc::default());
        worklist.retry_lean_structural_guards(None);
        assert!(matches!(
            worklist.whnf(&nested).unwrap(),
            Expr::Global(name, ..) if name == "constructor"
        ));
        assert_eq!(worklist.whnf_depth, 640);

        let neutral = apply(fix, Expr::Var(99));
        assert!(matches!(
            worklist.whnf(&neutral).unwrap(),
            Expr::Apply(function, argument)
                if matches!(function.as_ref(), Expr::Fix(..))
                    && matches!(argument.as_ref(), Expr::Var(99))
        ));
    }

    #[test]
    fn inner_fix_memo_respects_conversion_scope_in_the_guard() {
        let proposition = |name: &str| Expr::Global(name.into(), vec![], Arc::new(prop()), None);
        let p = proposition("P");
        let q = proposition("Q");
        let argument_type = Arc::new(Expr::Sort(Sort::Type(Level::number(0))));
        let checked = Expr::Global("checked".into(), vec![], argument_type.clone(), None);
        let elimination = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(p.clone()),
            parameters: 0,
            equality: false,
            lean_k: Some(vec![(Expr::Var(1), Expr::Var(5))]),
            lean_large_elimination: false,
            constructors: vec![("k".into(), p.clone())],
            motive: Box::new(p.clone()),
            scrutinee: var(1),
            branches: vec![checked],
        }));
        let p_type = Arc::new(p.clone());
        let case_type = Arc::new(Expr::Pi(
            1,
            p_type.clone(),
            Arc::new(Expr::Pi(5, p_type.clone(), argument_type.clone())),
        ));
        let mut case = Expr::Lambda(
            1,
            p_type.clone(),
            Arc::new(Expr::Lambda(5, p_type, Arc::new(elimination))),
        );
        for i in 0..180 {
            case = Expr::Global(
                format!("case{i}"),
                vec![],
                case_type.clone(),
                Some(Arc::new(case)),
            );
        }
        let guard = apply(apply(case, Expr::Var(2)), Expr::Var(3));
        let fix = Expr::Fix(
            20,
            Arc::new(Expr::Pi(21, argument_type.clone(), argument_type.clone())),
            Arc::new(Expr::Lambda(21, argument_type, shared_var(21))),
        );
        let application = apply(fix.clone(), guard.clone());

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        kernel.configure_lean_declaration(Some(195_841_437), true);
        kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::DeepSharedOrdinary);
        kernel.remaining -= FIX_NORMALIZATION_START_STEPS;
        let mut same = KernelContext::from([(2, p.clone()), (3, p.clone())]);
        assert!(matches!(
            kernel.whnf_inner_fix(&application, &fix, vec![&guard], &mut same).unwrap(),
            Some(Expr::Global(name, ..)) if name == "checked"
        ));
        assert!(matches!(
            &kernel.fix_normalization,
            FixNormalization::Active(cache) if cache.lookup_only_normalization_enabled(),
        ));
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 1);
        assert!(kernel.whnf_used_conversion);

        kernel.whnf_used_conversion = false;
        assert!(matches!(
            kernel.whnf_inner_fix(&application, &fix, vec![&guard], &mut same).unwrap(),
            Some(Expr::Global(name, ..)) if name == "checked"
        ));
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
        assert!(kernel.whnf_used_conversion);

        let mut different = KernelContext::from([(2, p), (3, q)]);
        assert_eq!(same.let_scope, different.let_scope);
        assert!(
            kernel
                .whnf_inner_fix(&application, &fix, vec![&guard], &mut different)
                .unwrap()
                .is_none()
        );
        assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
    }

    #[test]
    fn fixpoint_unfolding_reuses_the_normalized_major_argument() {
        let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let mut argument = Expr::Global("constructor".into(), vec![], ty.clone(), None);
        for index in 0..60 {
            argument = Expr::Global(
                format!("constructorAlias{index}"),
                vec![],
                ty.clone(),
                Some(Arc::new(argument)),
            );
        }
        let body = Expr::Lambda(2, Arc::new(ty.as_ref().clone()), shared_var(2));
        let signature = Expr::Pi(
            2,
            Arc::new(ty.as_ref().clone()),
            Arc::new(ty.as_ref().clone()),
        );
        let function = Expr::Fix(1, Arc::new(signature), Arc::new(body));
        let mut kernel = Kernel::new();
        kernel.set_checking_budget(80);
        let result = kernel.whnf(&apply(function, argument)).unwrap();
        assert!(matches!(result, Expr::Global(name, ..) if name == "constructor"));
    }

    #[test]
    fn lean_compares_deep_neutral_application_trees_at_a_shallow_conversion_depth() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let element = Expr::Global("Element".into(), vec![], sort.clone(), None);
        let operator = Expr::Global("Operator".into(), vec![], sort, None);
        let method_type = Expr::Pi(
            1,
            Arc::new(element.clone()),
            Arc::new(Expr::Pi(
                2,
                Arc::new(element.clone()),
                Arc::new(element.clone()),
            )),
        );
        let field = Arc::new(Projection {
            family: "Operator".into(),
            constructor: "Operator.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type: Expr::Pi(3, Arc::new(method_type), Arc::new(operator.clone())),
        });
        let receiver = Expr::Global("operator".into(), vec![], Arc::new(operator), None);
        let method = Expr::LeanProject(Box::new(receiver), 0, field);
        let element = Arc::new(element);
        let zero = Expr::Global("zero".into(), vec![], element.clone(), None);
        let one = Expr::Global("one".into(), vec![], element, None);
        let chain = |leaf| {
            (0..300).fold(leaf, |tail, _| {
                apply(apply(method.clone(), zero.clone()), tail)
            })
        };
        let left = chain(zero.clone());
        let same = chain(zero.clone());
        let different = chain(one);
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.conversion_depth = 8;
        assert!(kernel.equal(&left, &same).unwrap());
        assert_eq!(kernel.conversion_depth, 8);
        assert!(!matches!(kernel.equal(&left, &different), Ok(true)));
        assert_eq!(kernel.conversion_depth, 8);
    }

    #[test]
    fn projected_recursors_compare_convertible_arguments_without_counting_down() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family = |name: &str| Arc::new(Expr::Global(name.into(), vec![], sort.clone(), None));
        let nat = family("Nat");
        let atom = family("Atom");
        let element = Arc::new(Expr::Pi(7, atom.clone(), atom.clone()));
        let record = family("Record");
        let successor_ty = Expr::Pi(3, nat.clone(), nat.clone());
        let naturals = Arc::new(NaturalNumbers {
            family: nat.as_ref().clone(),
            zero: Expr::Global("zero".into(), vec![], nat.clone(), None),
            successor: Expr::Global("succ".into(), vec![], Arc::new(successor_ty.clone()), None),
        });
        let constructor_ty = Expr::Pi(2, element.clone(), record.clone());
        let constructor = Expr::Global(
            "Record.mk".into(),
            vec![],
            Arc::new(constructor_ty.clone()),
            None,
        );
        let field = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type: constructor_ty.clone(),
        });
        let eliminate = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(nat.as_ref().clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![
                ("zero".into(), nat.as_ref().clone()),
                ("succ".into(), successor_ty),
            ],
            motive: Box::new(Expr::Lambda(4, nat.clone(), record)),
            scrutinee: var(1),
            branches: vec![
                apply(constructor, Expr::Var(2)),
                Expr::Lambda(
                    5,
                    nat.clone(),
                    Arc::new(apply(apply(Expr::Var(6), Expr::Var(5)), Expr::Var(2))),
                ),
            ],
        }));
        let recursor = Expr::Fix(
            6,
            Arc::new(Expr::Pi(1, nat.clone(), Arc::new(constructor_ty))),
            Arc::new(Expr::Lambda(
                1,
                nat,
                Arc::new(Expr::Lambda(2, element.clone(), Arc::new(eliminate))),
            )),
        );
        let value = Expr::Global("value".into(), vec![], element.clone(), None);
        let alias = Expr::Global(
            "alias".into(),
            vec![],
            element.clone(),
            Some(Arc::new(value.clone())),
        );
        let other = Expr::Global("other".into(), vec![], element, None);
        let project = |digits: &str, argument: Expr| {
            let major = Expr::LeanNat(digits.into(), naturals.clone());
            let applied = apply(apply(recursor.clone(), major), argument);
            Expr::LeanProject(Box::new(applied), 0, field.clone())
        };
        let outer = Expr::Global("outer".into(), vec![], atom.clone(), None);
        let outer_alias = Expr::Global(
            "outerAlias".into(),
            vec![],
            atom.clone(),
            Some(Arc::new(outer.clone())),
        );
        let outer_other = Expr::Global("outerOther".into(), vec![], atom, None);
        let compare = |digits| {
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.whnf_depth = 16;
            kernel.enable_cache_stats();
            assert!(
                kernel
                    .equal(
                        &project(digits, value.clone()),
                        &project(digits, alias.clone())
                    )
                    .unwrap()
            );
            let stats = kernel.cache_stats().unwrap();
            assert_eq!(stats.conversion_probes.projected_recursors.successes, 1);
            let steps = kernel.checking_steps_used();
            assert!(!matches!(
                kernel.equal(
                    &project(digits, value.clone()),
                    &project(digits, other.clone())
                ),
                Ok(true)
            ));
            assert_eq!(kernel.reserved_steps, 0);
            assert!(!kernel.comparing_projected_recursors);

            let remaining = kernel.remaining;
            assert!(!kernel.compare_projected_recursors(
                &project(digits, value.clone()),
                &project("9999", alias.clone()),
                &mut KernelContext::new(),
            ));
            assert_eq!(kernel.remaining, remaining);

            let applied_left = apply(project(digits, value.clone()), outer.clone());
            let applied_right = apply(project(digits, alias.clone()), outer_alias.clone());
            let applied_other = apply(project(digits, alias.clone()), outer_other.clone());
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.whnf_depth = 16;
            kernel.enable_cache_stats();
            assert!(kernel.equal(&applied_left, &applied_right).unwrap());
            assert_eq!(
                kernel
                    .cache_stats()
                    .unwrap()
                    .conversion_probes
                    .projected_recursors
                    .successes,
                1
            );
            let applied_steps = kernel.checking_steps_used();
            assert!(!kernel.compare_projected_recursors(
                &applied_left,
                &applied_other,
                &mut KernelContext::new(),
            ));
            assert!(!matches!(
                kernel.equal(&applied_left, &applied_other),
                Ok(true)
            ));
            let remaining = kernel.remaining;
            assert!(!kernel.compare_projected_recursors(
                &applied_left,
                &project(digits, alias.clone()),
                &mut KernelContext::new(),
            ));
            assert_eq!(kernel.remaining, remaining);
            assert_eq!(kernel.reserved_steps, 0);
            assert!(!kernel.comparing_projected_recursors);
            (steps, applied_steps)
        };
        assert_eq!(compare("1024"), compare("999999999999"));
    }

    #[test]
    fn lean_congruence_reuses_branches_in_a_shared_projection_tree() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let element = Arc::new(Expr::Global("Element".into(), vec![], sort.clone(), None));
        let family = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
        let record_type = Expr::Pi(1, element.clone(), family.clone());
        let field = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type: record_type.clone(),
        });
        let combine = Arc::new(Expr::Global(
            "combine".into(),
            vec![],
            Arc::new(Expr::Pi(2, element.clone(), Arc::new(record_type))),
            None,
        ));
        let value = Expr::Global("value".into(), vec![], element.clone(), None);
        let alias = Expr::Global(
            "alias".into(),
            vec![],
            element.clone(),
            Some(Arc::new(value.clone())),
        );
        let different = Expr::Global("different".into(), vec![], element, None);
        let tree = |leaf: Expr, depth: usize| {
            (0..depth).fold(leaf, |child, _| {
                let child = Arc::new(child);
                let prefix = Arc::new(Expr::Apply(combine.clone(), child.clone()));
                Expr::LeanProject(Box::new(Expr::Apply(prefix, child)), 0, field.clone())
            })
        };
        let compare = |depth| {
            let mut kernel = Kernel::for_lean(Arc::default());
            kernel.conversion_depth = 8;
            let left = tree(value.clone(), depth);
            let right = tree(alias.clone(), depth);
            assert!(kernel.equal(&left, &right).unwrap());
            let steps = kernel.checking_steps_used();
            assert_eq!(kernel.conversion_depth, 8);
            assert!(!matches!(
                kernel.equal(&left, &tree(different.clone(), depth)),
                Ok(true)
            ));
            assert_eq!(kernel.conversion_depth, 8);
            steps
        };
        let small = compare(16);
        let large = compare(32);
        assert!(large <= 3 * small, "{small} steps grew to {large}");
    }

    #[test]
    fn sequential_beta_steps_use_fuel_without_accumulating_depth() {
        let identity = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
        let mut term = prop();
        for _ in 0..24 {
            term = apply(identity.clone(), term);
        }

        let mut kernel = Kernel::new();
        kernel.whnf_depth = 2;
        assert!(matches!(
            kernel.whnf(&term).unwrap(),
            Expr::Sort(Sort::Prop)
        ));
        assert_eq!(kernel.whnf_depth, 2);

        kernel.remaining = 8;
        assert_eq!(
            kernel.whnf(&term).unwrap_err(),
            "logical checking resource limit: incomplete"
        );
        assert_eq!(kernel.whnf_depth, 2);
    }

    #[test]
    fn conversion_reports_depth_exhaustion_and_restores_the_limit() {
        let mut term = Expr::Sort(Sort::Type(Level::number(0)));
        for _ in 0..5 {
            term = Expr::Product(vec![term]);
        }
        let other = term.clone();
        let mut kernel = Kernel::new();
        kernel.conversion_depth = 3;
        kernel.enable_cache_stats();
        assert_eq!(
            kernel.equal(&term, &other).unwrap_err(),
            CONVERSION_DEPTH_LIMIT
        );
        assert_eq!(kernel.conversion_depth, 3);
        let first = kernel.cache_stats().unwrap().conversion_depth;
        assert_eq!(first.outside_worklist, 1);
        assert!(first.first_outside_worklist.is_some());
        assert_eq!(first.in_worklist, 0);
        let trace = first.last_outside_worklist_trace.unwrap();
        assert_eq!(Some(trace.leaf), first.first_outside_worklist);
        assert_eq!(trace.propagated_calls, 3);
        assert!(trace.callers[0].is_some());
        assert!(trace.callers[1].is_some());
        assert!(trace.callers[2].is_none());

        kernel.comparing_applications = true;
        assert_eq!(
            kernel.equal(&term, &other).unwrap_err(),
            CONVERSION_DEPTH_LIMIT
        );
        let summary = kernel.cache_stats().unwrap().conversion_depth;
        assert_eq!(summary.outside_worklist, 1);
        assert_eq!(summary.first_outside_worklist, first.first_outside_worklist);
        assert_eq!(summary.in_worklist, 1);
        assert!(summary.first_in_worklist.is_some());
        assert_eq!(summary.last_outside_worklist_trace, Some(trace));
        assert!(kernel.equal(&prop(), &prop()).unwrap());
    }

    #[test]
    fn a_forwarding_lean_definition_can_match_its_target_without_evaluating_it() {
        let proposition = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
        let domain = Box::new(prop());
        let ty = Arc::new(Expr::Pi(1, domain.clone().into(), domain.clone().into()));
        let mut target = Expr::Lambda(1, domain.clone().into(), shared_var(1));
        for i in 0..96 {
            target = Expr::Global(
                format!("target{i}"),
                vec![],
                ty.clone(),
                Some(Arc::new(target)),
            );
        }
        let alias = Expr::Global(
            "forward".into(),
            vec![],
            ty,
            Some(Arc::new(Expr::Lambda(
                2,
                domain.into(),
                Arc::new(apply(target.clone(), Expr::Var(2))),
            ))),
        );
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.remaining = 64;
        assert!(
            kernel
                .equal(
                    &apply(alias, proposition.clone()),
                    &apply(target, proposition)
                )
                .unwrap()
        );
    }

    #[test]
    fn nested_normalization_reports_depth_exhaustion_and_restores_budget() {
        let mut term = prop();
        for binder in 1..=4 {
            term = Expr::Let(binder, Box::new(prop()), Box::new(prop()), Box::new(term));
        }
        let mut kernel = Kernel {
            whnf_depth: 2,
            ..Kernel::new()
        };
        assert_eq!(kernel.whnf(&term).unwrap_err(), WHNF_DEPTH_LIMIT);
        assert!(kernel.whnf(&prop()).is_ok());
    }

    #[test]
    fn exact_lean_conversion_is_reused_only_in_its_binding_context() {
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let step = Expr::Pi(10, Arc::new(ty.clone()), Arc::new(ty.clone()));
        let mut domain = Expr::Var(2);
        for _ in 0..96 {
            domain = apply(Expr::Var(1), domain);
        }
        let proof_function = |proposition| {
            Expr::Pi(
                10,
                Arc::new(domain.clone()),
                Arc::new(Expr::Var(proposition)),
            )
        };
        let mut context = KernelContext::from([
            (1, step),
            (2, ty),
            (3, prop.clone()),
            (4, prop),
            (5, proof_function(3)),
            (6, proof_function(3)),
            (7, domain.clone()),
        ]);
        let left = apply(Expr::Var(5), Expr::Var(7));
        let right = apply(Expr::Var(6), Expr::Var(7));
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));

        kernel.enable_cache_stats();
        assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
        let steps = kernel.checking_steps_used();
        assert!(steps >= 256);
        let previous_stats = kernel.cache_stats().unwrap();
        let previous_activity = previous_stats.conversion;
        assert!(previous_stats.exact_conversion.admitted > 0);
        assert_eq!(previous_stats.exact_conversion.rejected_at_capacity, 0);
        assert!(previous_activity.inclusive_miss_steps >= steps);
        assert!(kernel.equal_in(&right, &left, &mut context).unwrap());
        let stats = kernel.cache_stats().unwrap();
        let activity = stats.conversion;
        assert_eq!(
            stats.exact_conversion.hits,
            previous_stats.exact_conversion.hits + 1
        );
        assert_eq!(
            stats.exact_conversion.admitted,
            previous_stats.exact_conversion.admitted
        );
        assert_eq!(activity.hits, previous_activity.hits + 1);
        assert_eq!(activity.structural_hits, previous_activity.structural_hits);
        assert_eq!(
            activity.inclusive_miss_steps,
            previous_activity.inclusive_miss_steps
        );
        assert_eq!(kernel.checking_steps_used() - steps, 1);

        let previous = context.enter_binding(6, proof_function(4));
        assert!(!kernel.equal_in(&left, &right, &mut context).unwrap());
        context.leave_binding(6, previous);
        let steps = kernel.checking_steps_used();
        assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
        assert_eq!(kernel.checking_steps_used() - steps, 1);
    }

    #[test]
    fn costly_exact_conversions_replace_cheaper_overflow_entries_only() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        let term = Arc::new(Expr::Var(1));
        let operands = || ConversionApplications([&term; 4]);
        let comparison = |scope: &Arc<u8>| ExactConversion {
            _context: scope.clone(),
            _operands: std::array::from_fn(|_| Arc::downgrade(&term)),
        };
        let primary = Arc::new(0);
        kernel
            .exact_conversions
            .insert(operands().key(&primary), comparison(&primary));
        for _ in 1..EXACT_CONVERSION_CAPACITY {
            let scope = Arc::new(0);
            kernel
                .exact_conversions
                .insert(operands().key(&scope), comparison(&scope));
        }

        let cost = MIN_COSTLY_EXACT_CONVERSION_STEPS;
        let mut first = KernelContext::new();
        kernel.remember_exact_conversion(operands(), &mut first, cost);
        let first_key = operands().key(first.judgment_scope.as_ref().unwrap());
        for _ in 1..COSTLY_EXACT_CONVERSION_CAPACITY {
            kernel.remember_exact_conversion(operands(), &mut KernelContext::new(), cost);
        }
        let mut tied = KernelContext::new();
        kernel.remember_exact_conversion(operands(), &mut tied, cost);
        assert!(tied.judgment_scope.is_none());
        assert!(kernel.exact_conversions.contains_key(&first_key));

        let mut expensive = KernelContext::new();
        kernel.remember_exact_conversion(operands(), &mut expensive, cost + 1);
        assert!(!kernel.exact_conversions.contains_key(&first_key));
        assert!(
            kernel
                .exact_conversions
                .contains_key(&operands().key(&primary))
        );
        assert!(
            kernel
                .exact_conversions
                .contains_key(&operands().key(expensive.judgment_scope.as_ref().unwrap()))
        );
        assert_eq!(
            kernel.exact_conversions.len(),
            EXACT_CONVERSION_CAPACITY + COSTLY_EXACT_CONVERSION_CAPACITY
        );
        let stats = kernel.cache_stats().unwrap().exact_conversion;
        assert_eq!(stats.rejected_at_capacity, 1);
        assert_eq!(stats.priority_evictions, 1);
    }

    #[test]
    fn conversion_symbols_preserve_noncanonical_spellings() {
        assert_eq!(ConversionSymbol::new("lean:1"), ConversionSymbol::Lean(1));
        assert_eq!(ConversionSymbol::new("lean:0"), ConversionSymbol::Lean(0));
        for name in ["lean:01", "lean:+1", "lean:4294967296", "native"] {
            assert_eq!(
                ConversionSymbol::new(name),
                ConversionSymbol::Other(name.into())
            );
        }
    }

    #[test]
    fn deferred_capture_renames_each_capturing_binder_and_matches_the_expected_tree() {
        let domain = Arc::new(prop());
        let lambda = |id, body| Expr::Lambda(id, domain.clone(), Arc::new(body));
        let replacement = Arc::new(apply(
            apply(Expr::Var(2), Expr::Var(4)),
            apply(lambda(3, Expr::Var(3)), Expr::Var(8000)),
        ));
        let labels = [6u64, 7, 3, 2, 4, 0];
        let original = Expr::Tuple(
            labels
                .into_iter()
                .map(|id| lambda(id, apply(Expr::Var(0), Expr::Var(id))))
                .collect(),
        );
        let expected: Vec<_> = labels
            .into_iter()
            .map(|id| {
                if id == 0 {
                    lambda(id, apply(Expr::Var(0), Expr::Var(0)))
                } else {
                    let binder = if matches!(id, 2 | 4) { 8001 } else { id };
                    lambda(binder, Expr::Apply(replacement.clone(), shared_var(binder)))
                }
            })
            .collect();
        let coarse = variable_candidates(&replacement).unwrap();
        assert!(coarse.contains(&3));
        assert!(!free(&replacement, 3));
        assert!(free(&replacement, 2) && free(&replacement, 4));
        let mut optimized =
            Substitution::<true>::new_shared(0, &replacement, false, None).batch_captures(true);
        let Expr::Tuple(actual) = optimized.run(&original).unwrap() else {
            panic!("tuple")
        };
        for (want, got) in expected.iter().zip(&actual) {
            let (Expr::Lambda(want_id, _, _), Expr::Lambda(got_id, _, _)) = (want, got) else {
                panic!("lambda")
            };
            assert_eq!(*want_id, *got_id);
            assert!(SyntaxComparison::new(256, None).equal(want, got));
        }
        assert_eq!(expected.len(), actual.len());
    }

    #[test]
    fn substitution_preserves_sharing_across_thousands_of_applications() {
        let terms = (2..3002)
            .map(|id| {
                let term = Arc::new(apply(Expr::Var(1), Expr::Var(id)));
                Expr::Apply(term.clone(), term)
            })
            .collect();
        let replaced = substitute(&Expr::Tuple(terms), 1, &Expr::Var(4000));
        let Expr::Tuple(terms) = replaced else {
            panic!("expected the substituted tuple");
        };
        for (id, term) in (2..).zip(terms) {
            let Expr::Apply(left, right) = term else {
                panic!("expected a shared application");
            };
            assert!(Arc::ptr_eq(&left, &right), "application {id}");
            assert!(matches!(
                left.as_ref(),
                Expr::Apply(function, argument)
                    if matches!(function.as_ref(), Expr::Var(4000))
                        && matches!(argument.as_ref(), Expr::Var(actual) if *actual == id)
            ));
        }
    }

    #[test]
    fn a_structural_guard_is_reused_only_for_its_recursive_binder() {
        let spine = (0..1024).fold(Expr::Var(7), |function, _| apply(function, Expr::Var(1)));
        let body = Arc::new(Expr::Lambda(1, Arc::new(prop()), Arc::new(spine)));
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        assert_eq!(kernel.checked_structural_index(9, &body).unwrap(), 0);
        assert_eq!(kernel.checked_structural_index(9, &body).unwrap(), 0);
        assert!(kernel.checked_structural_index(7, &body).is_err());
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.structural_guard_checks, 2);
        assert_eq!(stats.structural_guard_reuses, 1);
    }

    #[test]
    fn free_variable_search_and_substitution_reuse_shared_lambdas() {
        const DEPTH: u64 = 32;
        let variable = DEPTH + 1;
        let replacement = variable + 1;
        let mut graph = Arc::new(Expr::Var(variable));
        for binder in 1..=DEPTH {
            graph = Arc::new(Expr::Lambda(
                binder,
                Arc::new(prop()),
                Arc::new(Expr::Apply(graph.clone(), graph)),
            ));
        }
        let mut search = FreeVariable {
            footprints: None,
            variable: replacement,
            absent: AddressSet::default(),
        };
        assert!(!search.occurs(&graph));
        assert_eq!(search.absent.len(), DEPTH as usize - 1);

        let changed = substitute(&graph, variable, &Expr::Var(replacement));
        let mut term = &changed;
        for binder in (1..=DEPTH).rev() {
            let Expr::Lambda(actual, _, body) = term else {
                panic!("expected the substituted lambda");
            };
            assert_eq!(*actual, binder);
            let Expr::Apply(left, right) = body.as_ref() else {
                panic!("expected a shared body");
            };
            assert!(Arc::ptr_eq(left, right));
            term = left;
        }
        assert!(matches!(term, Expr::Var(id) if *id == replacement));
    }

    #[test]
    fn revisiting_a_lean_binder_reuses_only_the_same_checked_scope() {
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        let mut context = KernelContext::new();
        let annotation = apply(Expr::Var(1), Expr::Var(2));
        let previous = kernel.enter_checked_binding(&mut context, 3, &annotation);
        let identity = context.judgment_scope.clone().unwrap();
        context.leave_binding(3, previous);

        let previous = kernel.enter_checked_binding(&mut context, 3, &annotation);
        assert!(Arc::ptr_eq(
            &identity,
            context.judgment_scope.as_ref().unwrap()
        ));
        context.leave_binding(3, previous);

        let other_annotation = apply(Expr::Var(1), Expr::Var(4));
        let previous = kernel.enter_checked_binding(&mut context, 3, &other_annotation);
        assert!(!Arc::ptr_eq(
            &identity,
            context.judgment_scope.as_ref().unwrap()
        ));
        context.leave_binding(3, previous);

        context.insert(2, Expr::Sort(Sort::Lean(Level::number(0))));
        kernel.enter_checked_binding(&mut context, 3, &annotation);
        assert!(!Arc::ptr_eq(
            &identity,
            context.judgment_scope.as_ref().unwrap()
        ));
    }

    #[test]
    fn binder_occurrence_cache_respects_the_domain_and_local_context() {
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        kernel.enable_cache_stats();
        let sort = Expr::Sort(Sort::Lean(Level::number(0)));
        let mut context = KernelContext::new();
        for binder in 1..=8 {
            context.insert(binder, sort.clone());
        }
        let previous = kernel.enter_checked_binding(&mut context, 9, &Expr::Var(1));
        assert!(!kernel.opening_binder_captures(20, &sort, &context));
        assert!(!kernel.opening_binder_captures(20, &sort, &context));
        assert!(kernel.opening_binder_captures(20, &Expr::Var(20), &context));

        context.let_scope = 1;
        context.local_definitions.insert(9, Arc::new(Expr::Var(20)));
        assert!(kernel.opening_binder_captures(20, &sort, &context));
        context.local_definitions.remove(&9);
        context.let_scope = 0;
        assert!(!kernel.opening_binder_captures(20, &sort, &context));
        context.leave_binding(9, previous);

        kernel.enter_checked_binding(&mut context, 9, &Expr::Var(20));
        assert!(kernel.opening_binder_captures(20, &sort, &context));
        let diagnostics = kernel.cache_stats().unwrap();
        assert_eq!(diagnostics.binder_context_cache_hits, 2);
        assert_eq!(diagnostics.binder_context_terms_scanned, 28);
    }

    #[test]
    fn binder_occurrence_cache_reuses_only_unshadowed_parent_contexts() {
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        kernel.enable_cache_stats();
        let sort = Expr::Sort(Sort::Lean(Level::number(0)));
        let mut context = KernelContext::new();
        for binder in 1..=8 {
            context.insert(binder, sort.clone());
        }
        kernel.enter_checked_binding(&mut context, 9, &Expr::Var(1));
        assert!(!kernel.opening_binder_captures(20, &sort, &context));

        kernel.enter_checked_binding(&mut context, 10, &Expr::Var(20));
        assert!(kernel.opening_binder_captures(20, &sort, &context));
        let previous = kernel.enter_checked_binding(&mut context, 11, &Expr::Var(1));
        assert!(kernel.opening_binder_captures(20, &sort, &context));
        context.leave_binding(11, previous);

        kernel.enter_checked_binding(&mut context, 10, &Expr::Var(1));
        assert!(!kernel.opening_binder_captures(20, &sort, &context));
        let diagnostics = kernel.cache_stats().unwrap();
        assert_eq!(diagnostics.binder_parent_cache_hits, 2);
        assert_eq!(diagnostics.binder_context_terms_scanned, 20);
    }

    #[test]
    fn exact_lean_application_inference_respects_the_binding_context() {
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let function = |result| Expr::Pi(10, Arc::new(ty.clone()), Arc::new(result));
        let mut argument = Expr::Var(2);
        for _ in 0..32 {
            argument = apply(Expr::Var(1), argument);
        }
        let term = apply(Expr::Var(3), argument);
        let mut context = KernelContext::from([
            (1, function(ty.clone())),
            (2, ty.clone()),
            (3, function(prop)),
        ]);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));

        assert!(
            matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
        );
        let steps = kernel.checking_steps_used();
        assert!(steps >= 64);
        kernel.whnf_used_conversion = false;
        assert!(
            matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
        );
        assert_eq!(kernel.checking_steps_used() - steps, 1);
        assert!(kernel.whnf_used_conversion);

        let previous = context.enter_binding(3, function(ty.clone()));
        assert!(
            matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if !sort.is_prop())
        );
        context.leave_binding(3, previous);
        let steps = kernel.checking_steps_used();
        assert!(
            matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
        );
        assert_eq!(kernel.checking_steps_used() - steps, 1);
    }

    #[test]
    fn alpha_comparison_reuses_shared_syntax_under_identical_binders() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Expr::Global("A".into(), vec![], Arc::new(sort), None);
        let combine_type = Expr::Pi(
            3,
            Arc::new(ty.clone()),
            Arc::new(Expr::Pi(4, Arc::new(ty.clone()), Arc::new(ty.clone()))),
        );
        let combine = Arc::new(Expr::Global(
            "combine".into(),
            vec![],
            Arc::new(combine_type),
            None,
        ));
        let variable = Arc::new(Expr::Var(1));
        let pair = |value: Arc<Expr>| {
            Expr::Apply(Arc::new(Expr::Apply(combine.clone(), value.clone())), value)
        };
        let mut shared = variable.clone();
        for _ in 0..12 {
            shared = Arc::new(pair(shared));
        }
        let term = || Expr::Lambda(1, Arc::new(ty.clone()), Arc::new(shared.as_ref().clone()));
        let mut kernel = Kernel {
            remaining: 8,
            ..Kernel::new()
        };
        assert!(kernel.equal(&term(), &term()).unwrap());

        let body = pair(variable);
        let term = |outer, inner| {
            Expr::Lambda(
                outer,
                Arc::new(ty.clone()),
                Arc::new(Expr::Lambda(
                    inner,
                    Arc::new(ty.clone()),
                    Arc::new(body.clone()),
                )),
            )
        };
        assert!(!Kernel::new().equal(&term(1, 2), &term(2, 1)).unwrap());
    }

    #[test]
    fn alpha_equal_calls_do_not_unfold_transparent_alias_chains() {
        let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
        let ty = Arc::new(Expr::Pi(10, Arc::new(p.clone()), Arc::new(p.clone())));
        let mut function = Expr::Lambda(10, Arc::new(p.clone()), shared_var(10));
        for alias in 0..48 {
            function = Expr::Global(
                format!("alias{alias}"),
                vec![],
                ty.clone(),
                Some(Arc::new(function)),
            );
        }
        let left = Expr::Lambda(
            19,
            Arc::new(p.clone()),
            Arc::new(apply(function.clone(), Expr::Var(19))),
        );
        let right = Expr::Lambda(20, Arc::new(p), Arc::new(apply(function, Expr::Var(20))));
        let mut kernel = Kernel {
            remaining: 16,
            ..Kernel::new()
        };
        assert!(kernel.equal(&left, &right).unwrap());
    }

    #[test]
    fn lean_paired_beta_preserves_free_arguments_and_compares_the_results() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let ty = Expr::Global("Data".into(), vec![], Arc::new(sort), None);
        let ty = Arc::new(ty);
        let left = apply(Expr::Lambda(10, ty.clone(), shared_var(10)), Expr::Var(2));
        let right = |result| {
            apply(
                Expr::Lambda(11, ty.clone(), shared_var(result)),
                Expr::Var(2),
            )
        };
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(2, ty.as_ref().clone()), (3, ty.as_ref().clone())]);
        assert!(kernel.compare_beta_heads(&left, &right(2), &mut context));
        assert!(!kernel.compare_beta_heads(&left, &right(3), &mut context));
    }

    #[test]
    fn lean_projection_congruence_compares_receivers_after_a_shared_prefix() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let data = Expr::Global("Data".into(), vec![], sort.clone(), None);
        let record = Expr::Global("Record".into(), vec![], sort, None);
        let data = Arc::new(data);
        let constructor_type = Expr::Pi(1, data.clone(), Arc::new(record.clone()));
        let metadata = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type,
        });
        let project = |term| Expr::LeanProject(Box::new(term), 0, metadata.clone());
        let prefix = Expr::Global(
            "identity".into(),
            vec![],
            Arc::new(Expr::Pi(4, data.clone(), data.clone())),
            Some(Arc::new(Expr::Lambda(4, data, shared_var(4)))),
        );
        let left = apply(prefix.clone(), project(Expr::Var(2)));
        let right = |receiver| apply(prefix.clone(), project(receiver));
        let alias = Expr::Let(5, Box::new(record.clone()), var(2), var(5));
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::from([(2, record.clone()), (3, record)]);
        let equal = right(alias);
        let unequal = right(Expr::Var(3));
        assert!(Kernel::shared_projection_argument(&left, &equal));
        assert!(kernel.compare_deep_congruence(&left, &equal, &mut context));
        assert!(!kernel.compare_deep_congruence(&left, &unequal, &mut context));
    }

    #[test]
    fn lean_projection_compares_a_selected_field_before_unfolding_it() {
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let family = Expr::Global("Record".into(), vec![], Arc::new(ty.clone()), None);
        let field_type = Expr::Global("A".into(), vec![], Arc::new(ty), None);
        let constructor_type = Expr::Pi(1, Arc::new(field_type.clone()), Arc::new(family));
        let constructor = Expr::Global(
            "Record.mk".into(),
            vec![],
            Arc::new(constructor_type.clone()),
            None,
        );
        let value = Expr::Global("value".into(), vec![], Arc::new(field_type.clone()), None);
        let mut field = value;
        for alias in 0..192 {
            field = Expr::Global(
                format!("field{alias}"),
                vec![],
                Arc::new(field_type.clone()),
                Some(Arc::new(field)),
            );
        }
        let info = Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type,
        });
        let projected = Expr::LeanProject(Box::new(apply(constructor, field.clone())), 0, info);
        let mut kernel = Kernel {
            remaining: 128,
            ..Kernel::for_lean(Arc::default())
        };
        assert!(kernel.equal(&projected, &field).unwrap());
        let different = Expr::Global("different".into(), vec![], Arc::new(field_type), None);
        assert!(
            !Kernel::for_lean(Arc::default())
                .equal(&projected, &different)
                .unwrap()
        );
    }

    #[test]
    fn composed_small_proof_retry_uses_the_ordinary_budget() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(5_000), false);
        assert!(kernel.canonical_judgments.is_none());
        kernel.retry_composed_small_proof();
        assert!(kernel.canonical_judgments.is_some());
        assert_eq!(kernel.remaining, LEAN_CHECKING_BUDGET);
        assert!(!kernel.use_proof_let_definitions);
    }

    #[test]
    fn normalization_retry_requires_computed_checked_division() {
        let mut kernel = Kernel::for_lean(Arc::default());
        assert!(!kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));
        kernel.record_natural_computation(NaturalFunction::Multiply);
        assert!(!kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));

        kernel.record_natural_computation(NaturalFunction::Remainder);
        assert!(!kernel.can_retry_checked_division(CHECKING_STEP_LIMIT));
        assert!(!kernel.can_retry_checked_division(CONVERSION_DEPTH_LIMIT));
        assert!(kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));
        assert_eq!(kernel.whnf_depth, 640);
        kernel.extend_lean_division_normalization_depth();
        assert_eq!(kernel.whnf_depth, 768);
    }

    #[test]
    fn projected_natural_operation_requires_the_confirmed_receiver_and_field() {
        let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let nat = Expr::Global("Nat".into(), vec![], sort.clone(), None);
        let nat_type = Arc::new(nat.clone());
        let naturals = Arc::new(NaturalNumbers {
            family: nat,
            zero: Expr::Global("Nat.zero".into(), vec![], nat_type.clone(), None),
            successor: Expr::Global(
                "Nat.succ".into(),
                vec![],
                Arc::new(Expr::Pi(1, nat_type.clone(), nat_type.clone())),
                None,
            ),
        });
        let ty = Arc::new(Expr::Pi(
            1,
            nat_type.clone(),
            Arc::new(Expr::Pi(2, nat_type.clone(), nat_type.clone())),
        ));
        let opaque = Expr::Global("opaqueMul".into(), vec![], ty.clone(), None);
        let operation = Arc::new(NaturalOperation {
            function: NaturalFunction::Multiply,
            naturals: naturals.clone(),
            ty,
            body: Arc::new(opaque),
            closed_results: OnceLock::new(),
            booleans: None,
        });
        let mut kernel = Kernel::for_lean(Arc::default());
        let left = 30;
        let right = 31;
        assert!(
            kernel
                .derive_projected_natural_operation(operation.clone(), left, right)
                .is_none()
        );

        let projection = Arc::new(Projection {
            family: "PProd".into(),
            constructor: "PProd.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 2,
            proof_only: false,
            constructor_type: sort.as_ref().clone(),
        });
        let fix = Expr::Fix(9, nat_type.clone(), Arc::new(Expr::Var(9)));
        let numeral = |digits: &str| Expr::LeanNat(digits.into(), naturals.clone());
        let captured_argument = |projection, digits| {
            Expr::LeanProject(
                Box::new(Expr::Global(
                    "captured".into(),
                    vec![],
                    nat_type.clone(),
                    Some(Arc::new(numeral(digits))),
                )),
                0,
                projection,
            )
        };
        let prefix = Arc::new(apply(
            fix.clone(),
            captured_argument(projection.clone(), "2"),
        ));
        let projected = |prefix: Arc<Expr>, field, major, outer| {
            apply(
                Expr::LeanProject(
                    Box::new(Expr::Apply(prefix, Arc::new(major))),
                    field,
                    projection.clone(),
                ),
                outer,
            )
        };
        let wrongly_captured = projected(
            Arc::new(apply(fix.clone(), Expr::Var(left))),
            0,
            Expr::Var(right),
            Expr::Var(left),
        );
        assert!(
            ProjectedNaturalOperation::from_checked_reduction(
                operation.clone(),
                wrongly_captured,
                left,
                right,
            )
            .is_none()
        );
        let template = projected(prefix.clone(), 0, Expr::Var(right), Expr::Var(left));
        let pattern =
            ProjectedNaturalOperation::from_checked_reduction(operation, template, left, right)
                .expect("the operands occur only in the major and outer argument");
        kernel.set_projected_natural_operations(&Arc::new(vec![pattern]));
        let mut context = KernelContext::new();
        let good = projected(prefix.clone(), 0, numeral("64201"), numeral("2"));
        let correct = kernel
            .compute_projected_natural_value(&good, &mut context)
            .unwrap();
        assert!(matches!(correct, Some(Expr::LeanNat(digits, _)) if &*digits == "128402"));
        let rebuilt_fix = Expr::Fix(
            9,
            Arc::new(nat_type.as_ref().clone()),
            Arc::new(Expr::Var(9)),
        );
        let rebuilt_prefix = Arc::new(apply(
            rebuilt_fix,
            captured_argument(projection.clone(), "2"),
        ));
        let rebuilt = projected(rebuilt_prefix, 0, numeral("64201"), numeral("2"));
        let rebuilt_result = kernel
            .compute_projected_natural_value(&rebuilt, &mut context)
            .unwrap();
        assert!(matches!(rebuilt_result, Some(Expr::LeanNat(digits, _)) if &*digits == "128402"));

        let other_field = projected(prefix.clone(), 1, numeral("64201"), numeral("2"));
        let other_prefix = projected(
            Arc::new(apply(
                fix.clone(),
                captured_argument(projection.clone(), "3"),
            )),
            0,
            numeral("64201"),
            numeral("2"),
        );
        let different_projection = Arc::new(Projection {
            family: projection.family.clone(),
            constructor: "differentConstructor".into(),
            universes: vec![],
            parameters: 0,
            fields: 2,
            proof_only: false,
            constructor_type: projection.constructor_type.clone(),
        });
        let other_projection = projected(
            Arc::new(apply(
                fix.clone(),
                captured_argument(different_projection, "2"),
            )),
            0,
            numeral("64201"),
            numeral("2"),
        );
        let Expr::Fix(binder, fix_type, _) = fix else {
            unreachable!("the fixture prefix starts at a fixpoint");
        };
        let other_reducer = projected(
            Arc::new(apply(
                Expr::Fix(binder, fix_type, Arc::new(Expr::Var(10))),
                captured_argument(projection.clone(), "2"),
            )),
            0,
            numeral("64201"),
            numeral("2"),
        );
        let foreign_family = Arc::new(NaturalNumbers {
            family: Expr::Global(
                "ForeignNat".into(),
                vec![],
                Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
                None,
            ),
            zero: naturals.zero.clone(),
            successor: naturals.successor.clone(),
        });
        let other_natural = projected(
            prefix,
            0,
            Expr::LeanNat("64201".into(), foreign_family),
            numeral("2"),
        );
        for term in [
            other_field,
            other_prefix,
            other_projection,
            other_reducer,
            other_natural,
        ] {
            assert!(
                kernel
                    .compute_projected_natural_value(&term, &mut context)
                    .unwrap()
                    .is_none()
            );
        }
    }

    #[test]
    fn checked_natural_programs_reuse_results_by_body_and_unfold_partial_calls() {
        let nat = Expr::Global("nat".into(), vec![], Arc::new(prop()), None);
        let zero = Expr::Global("zero".into(), vec![], Arc::new(nat.clone()), None);
        let successor_type = Expr::Pi(3, Arc::new(nat.clone()), Arc::new(nat.clone()));
        let successor = Expr::Global("succ".into(), vec![], Arc::new(successor_type), None);
        let naturals = Arc::new(NaturalNumbers {
            family: nat.clone(),
            zero,
            successor,
        });
        let ty = Expr::Pi(
            1,
            Arc::new(nat.clone()),
            Arc::new(Expr::Pi(2, Arc::new(nat.clone()), Arc::new(nat.clone()))),
        );
        let program = |variable| {
            let body = Arc::new(Expr::Lambda(
                1,
                Arc::new(nat.clone()),
                Arc::new(Expr::Lambda(
                    2,
                    Arc::new(nat.clone()),
                    Arc::new(Expr::Var(variable)),
                )),
            ));
            Arc::new(NaturalOperation {
                function: NaturalFunction::ReduceBody,
                naturals: naturals.clone(),
                ty: Arc::new(ty.clone()),
                body,
                closed_results: OnceLock::new(),
                booleans: None,
            })
        };
        let first = program(1);
        let second = program(2);
        let left = Expr::LeanNat("18480".into(), naturals.clone());
        let right = Expr::LeanNat("3".into(), naturals);
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        kernel.configure_lean_declaration(None, true);
        let evaluate = |kernel: &mut Kernel, context: &mut KernelContext, program| {
            kernel
                .evaluate_natural_program(&left, &right, program, context)
                .unwrap()
        };
        assert!(
            matches!(evaluate(&mut kernel, &mut context, &first), Expr::LeanNat(digits, _) if &*digits == "18480")
        );
        let transitions = kernel.natural_programs.transitions;
        assert!(transitions > 0);
        assert!(
            matches!(evaluate(&mut kernel, &mut context, &first), Expr::LeanNat(digits, _) if &*digits == "18480")
        );
        assert_eq!(kernel.natural_programs.hits, 1);
        assert_eq!(kernel.natural_programs.transitions, transitions);
        assert!(
            matches!(evaluate(&mut kernel, &mut context, &second), Expr::LeanNat(digits, _) if &*digits == "3")
        );

        let mut next = Kernel::for_lean(Arc::default());
        let mut next_context = KernelContext::new();
        next.configure_lean_declaration(None, true);
        assert!(matches!(
            evaluate(&mut next, &mut next_context, &first),
            Expr::LeanNat(digits, _) if &*digits == "18480"
        ));
        assert_eq!(next.natural_programs.hits, 1);
        assert_eq!(next.natural_programs.transitions, 0);

        let partial = apply(Expr::LeanNatOperation(first.clone()), left.clone());
        let plain = apply(first.body.as_ref().clone(), left);
        assert!(kernel.equal(&partial, &plain).unwrap());
    }

    #[test]
    fn wider_natural_probe_still_requires_both_operands_to_be_numerals() {
        let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let nat = Expr::Global("Nat".into(), vec![], ty.clone(), None);
        let nat_type = Arc::new(nat.clone());
        let naturals = Arc::new(NaturalNumbers {
            family: nat.clone(),
            zero: Expr::Global("Nat.zero".into(), vec![], nat_type.clone(), None),
            successor: Expr::Global(
                "Nat.succ".into(),
                vec![],
                Arc::new(Expr::Pi(1, Arc::new(nat.clone()), Arc::new(nat))),
                None,
            ),
        });
        let boolean = Arc::new(Expr::Global("Bool".into(), vec![], ty, None));
        let no = Expr::Global("Bool.false".into(), vec![], boolean.clone(), None);
        let yes = Expr::Global("Bool.true".into(), vec![], boolean.clone(), None);
        let eq_type = Arc::new(Expr::Pi(
            1,
            Arc::new(nat_type.as_ref().clone()),
            Arc::new(Expr::Pi(
                2,
                Arc::new(nat_type.as_ref().clone()),
                Arc::new(boolean.as_ref().clone()),
            )),
        ));
        let operation = NaturalOperation {
            function: NaturalFunction::Equal,
            naturals: naturals.clone(),
            ty: eq_type.clone(),
            body: Arc::new(Expr::Global("fallbackBeq".into(), vec![], eq_type, None)),
            closed_results: OnceLock::new(),
            booleans: Some((no, yes)),
        };
        let numeral = |value: &str| Expr::LeanNat(value.into(), naturals.clone());
        let long_closed = (0..11_000).fold(numeral("2"), |body, i| {
            Expr::Global(
                format!("alias{i}"),
                vec![],
                nat_type.clone(),
                Some(Arc::new(body)),
            )
        });
        let opaque = Expr::Global("opaqueNat".into(), vec![], nat_type, None);
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();

        let result = kernel
            .compute_natural_values(&long_closed, &long_closed, &operation, &mut context)
            .unwrap()
            .expect("closed reflexive comparison can normalize the shared operand");
        assert!(matches!(result, Expr::Global(name, ..) if name == "Bool.true"));
        assert!(kernel.checking_steps_used() > 8_192);

        let result = kernel
            .compute_natural_values(&numeral("2"), &numeral("3"), &operation, &mut context)
            .unwrap()
            .expect("ordinary comparison can normalize both different numerals");
        assert!(matches!(result, Expr::Global(name, ..) if name == "Bool.false"));

        assert!(
            kernel
                .compute_natural_values(&opaque, &opaque, &operation, &mut context)
                .unwrap()
                .is_none()
        );

        let (no, yes) = operation.booleans.as_ref().unwrap().clone();
        let operation = Expr::LeanNatOperation(Arc::new(operation));
        let guard = |left, right| {
            Expr::Eliminate(Box::new(Elimination {
                family: Box::new(boolean.as_ref().clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![
                    ("Bool.false".into(), boolean.as_ref().clone()),
                    ("Bool.true".into(), boolean.as_ref().clone()),
                ],
                motive: Box::new(Expr::Lambda(3, boolean.clone(), boolean.clone())),
                scrutinee: Box::new(apply(apply(operation.clone(), left), right)),
                branches: vec![no.clone(), yes.clone()],
            }))
        };
        let equal = guard(numeral("2"), numeral("2"));
        assert!(
            kernel
                .step_exposed_recursor(&equal, vec![], &mut context, 24, false)
                .unwrap()
                .is_none()
        );
        assert!(matches!(
            kernel.step_exposed_recursor(&equal, vec![], &mut context, 24, true).unwrap(),
            Some(Expr::Global(name, ..)) if name == "Bool.true"
        ));
        let unequal = guard(numeral("2"), numeral("3"));
        assert!(matches!(
            kernel.step_exposed_recursor(&unequal, vec![], &mut context, 24, true).unwrap(),
            Some(Expr::Global(name, ..)) if name == "Bool.false"
        ));
        let unresolved = guard(opaque.clone(), opaque);
        assert!(
            kernel
                .step_exposed_recursor(&unresolved, vec![], &mut context, 24, true)
                .unwrap()
                .is_none()
        );
    }

    #[test]
    fn long_whnf_spine_skips_only_neutral_heads_and_preserves_limits() {
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let result = Expr::Sort(Sort::Lean(Level::number(2)));
        let prefix = |head| (0..8).fold(head, |term, _| apply(term, ty.clone()));
        let callable = (1..=8).rev().fold(result.clone(), |body, id| {
            Expr::Lambda(id, Arc::new(ty.clone()), Arc::new(body))
        });
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        assert!(matches!(
            kernel
                .whnf_in(&prefix(Expr::Var(11)), &mut context)
                .unwrap(),
            Expr::Apply(..)
        ));
        let opaque = Expr::Global("opaque".into(), vec![], Arc::new(ty.clone()), None);
        let term = prefix(opaque);
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.whnf_depth = 8;
        assert_eq!(kernel.whnf(&term).unwrap_err(), WHNF_DEPTH_LIMIT);
        kernel.whnf_depth = 9;
        assert!(matches!(kernel.whnf(&term).unwrap(), Expr::Apply(..)));
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.remaining = 8;
        assert_eq!(kernel.whnf(&term).unwrap_err(), CHECKING_STEP_LIMIT);
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.remaining = 9;
        assert!(matches!(kernel.whnf(&term).unwrap(), Expr::Apply(..)));
        assert_eq!(kernel.remaining, 0);

        let projection = Arc::new(Projection {
            family: "Structure".into(),
            constructor: "Structure.mk".into(),
            universes: vec![],
            parameters: 0,
            fields: 8,
            proof_only: false,
            constructor_type: ty.clone(),
        });
        let constructor = Expr::Global(
            projection.constructor.clone(),
            vec![],
            Arc::new(ty.clone()),
            None,
        );
        let structure = prefix(constructor);
        let projected = Expr::LeanProject(Box::new(structure), 7, projection);
        let mut kernel = Kernel::for_lean(Arc::default());
        let normalized = kernel.whnf(&projected).unwrap();
        assert!(SyntaxComparison::new(32, None).equal(&normalized, &ty));

        let mut kernel = Kernel::for_lean(Arc::default());
        context
            .local_definitions
            .insert(12, Arc::new(callable.clone()));
        let normalized = kernel
            .whnf_in(&prefix(Expr::Var(12)), &mut context)
            .unwrap();
        assert!(SyntaxComparison::new(32, None).equal(&normalized, &result));

        let transparent = Expr::Global(
            "transparent".into(),
            vec![],
            Arc::new(ty.clone()),
            Some(Arc::new(callable)),
        );
        let normalized = kernel.whnf(&prefix(transparent)).unwrap();
        assert!(SyntaxComparison::new(32, None).equal(&normalized, &result));
    }

    #[test]
    fn natural_literal_conversion_uses_checked_constructor_heads() {
        let global = |name: &str, ty| Expr::Global(name.into(), vec![], Arc::new(ty), None);
        let family = global("Nat", Expr::Sort(Sort::Lean(Level::number(1))));
        let info = Arc::new(NaturalNumbers {
            family: family.clone(),
            zero: global("Nat.zero", family.clone()),
            successor: global(
                "Nat.succ",
                Expr::Pi(1, Arc::new(family.clone()), Arc::new(family)),
            ),
        });
        let literal = |digits: &str| Expr::LeanNat(digits.into(), info.clone());
        let mut kernel = Kernel::new();
        assert!(kernel.equal(&literal("0"), &info.zero).unwrap());
        let successor = |digits| apply(info.successor.clone(), literal(digits));
        assert!(kernel.equal(&literal("1000"), &successor("999")).unwrap());
        assert!(!kernel.equal(&successor("998"), &literal("1000")).unwrap());

        // A long chain can compare at the same recursion depth as a short one.
        let mut chain = literal("1100");
        for _ in 0..1024 {
            chain = apply(info.successor.clone(), chain);
        }
        kernel.conversion_depth = 4;
        assert!(kernel.equal(&literal("2124"), &chain).unwrap());
        assert!(kernel.equal(&chain, &literal("2124")).unwrap());
        assert!(!kernel.equal(&literal("2123"), &chain).unwrap());
    }

    #[test]
    fn products_check_fields_universes_and_neutral_projection() {
        let ty = Expr::Sort(Sort::Type(Level::number(0)));
        let a = Expr::Global("A".into(), vec![], Arc::new(ty.clone()), None);
        let x = Expr::Global("x".into(), vec![], Arc::new(a.clone()), None);
        let pair = Expr::Tuple(vec![x.clone(), x.clone()]);
        let product = Expr::Product(vec![a.clone(), a.clone()]);
        let mut k = Kernel::new();
        k.check(&pair, &product, &mut KernelContext::new()).unwrap();
        assert!(
            k.equal(&Expr::Project(Box::new(pair.clone()), 1), &x)
                .unwrap()
        );
        assert!(
            k.infer(&Expr::Project(Box::new(pair), 2), &mut KernelContext::new())
                .is_err()
        );
        let context = &mut KernelContext::from([(20, product.clone())]);
        let projected_ty = k.infer(&Expr::Project(var(20), 0), context).unwrap();
        assert!(k.equal(&projected_ty, &a).unwrap());
        assert!(
            k.check(&Expr::Tuple(vec![x]), &product, &mut KernelContext::new())
                .is_err()
        );
        assert!(
            k.sort(&Expr::Product(vec![prop()]), &mut KernelContext::new())
                .is_ok()
        );
        // Prop itself is in Type[1], but a proposition is not a Type field.
        let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
        assert!(
            k.sort(&Expr::Product(vec![p]), &mut KernelContext::new())
                .is_err()
        );
        let high = Expr::Product(vec![ty]);
        assert_eq!(
            k.sort(&high, &mut KernelContext::new()).unwrap(),
            Sort::Type(Level::number(1))
        );
        // Product/projection traversal participates in capture avoidance.
        let body = Expr::Tuple(vec![Expr::Lambda(2, Arc::new(a), shared_var(1))]);
        let replaced = substitute(&body, 1, &Expr::Var(2));
        assert!(free(&replaced, 2));
        assert!(!free(&replaced, 1));
    }
    #[test]
    fn substitution_shares_a_value_inserted_in_distinct_application_children() {
        let source = apply(Expr::Var(1), Expr::Var(1));
        let value = Expr::Lambda(2, Arc::new(prop()), Arc::new(Expr::Var(2)));
        let Expr::Apply(function, argument) = substitute(&source, 1, &value) else {
            panic!("expected an application");
        };
        assert!(Arc::ptr_eq(&function, &argument));
        assert!(SyntaxComparison::new(16, None).equal(&function, &value));
    }

    #[test]
    fn substitution_shares_the_changed_result_of_a_shared_application() {
        let shared = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
        let application = Expr::Apply(shared.clone(), shared.clone());
        let Expr::Apply(function, argument) = substitute(&application, 1, &Expr::Var(2)) else {
            panic!("expected an application");
        };
        assert!(Arc::ptr_eq(&function, &argument));
        assert!(!Arc::ptr_eq(&function, &shared));
        assert!(matches!(
            function.as_ref(),
            Expr::Apply(_, argument) if matches!(argument.as_ref(), Expr::Var(2))
        ));
    }

    #[test]
    fn substituting_a_fixpoint_preserves_unchanged_shared_payloads() {
        let ty = Arc::new(prop());
        let body = Arc::new(Expr::Var(2));
        let fixed = Expr::Fix(1, ty.clone(), body.clone());
        let Expr::Fix(_, unchanged_ty, unchanged_body) = substitute(&fixed, 1, &Expr::Var(3))
        else {
            panic!("expected a fixpoint");
        };
        assert!(Arc::ptr_eq(&ty, &unchanged_ty));
        assert!(Arc::ptr_eq(&body, &unchanged_body));

        let Expr::Fix(_, unchanged_ty, updated_body) = substitute(&fixed, 2, &Expr::Var(3)) else {
            panic!("expected a fixpoint");
        };
        assert!(Arc::ptr_eq(&ty, &unchanged_ty));
        assert!(matches!(updated_body.as_ref(), Expr::Var(3)));
    }

    #[test]
    fn substitution_keeps_an_unchanged_function_domain_shared() {
        let sort = Arc::new(Expr::Sort(Sort::Prop));
        let domain = Arc::new(Expr::Pi(2, sort.clone(), sort));
        let ty = Expr::Pi(3, domain.clone(), Arc::new(Expr::Var(1)));
        let Expr::Pi(3, specialized_domain, specialized_result) = substitute(&ty, 1, &Expr::Var(4))
        else {
            panic!("expected the original function binder");
        };
        assert!(Arc::ptr_eq(&domain, &specialized_domain));
        assert!(matches!(specialized_result.as_ref(), Expr::Var(4)));
    }

    #[test]
    fn application_substitution_reuses_absence_only_for_the_same_root_and_variable() {
        let domain = Arc::new((0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9))));
        let shadowed = Arc::new(Expr::Lambda(1, domain, shared_var(1)));
        let mut kernel = Kernel::new();
        kernel.absent_in_application_results = Some(AbsentVariables::new(true));
        let first = kernel.substitute_application_result(shadowed.clone(), 1, &shared_var(2));
        let again = kernel.substitute_application_result(shadowed.clone(), 1, &shared_var(7));
        assert!(matches!(first, Expr::Lambda(1, ..)));
        assert!(matches!(again, Expr::Lambda(1, ..)));
        let cache = kernel.absent_in_application_results.as_mut().unwrap();
        assert!(cache.hits > 0);
        let activity = cache.activity.unwrap();
        assert_eq!(activity.root_hits, 1);
        assert_eq!(activity.traversals, 1);
        assert_eq!(activity.traversal_visits, activity.largest_traversal);
        assert!(activity.traversal_visits >= AbsentVariables::MIN_VISITS);
        assert_eq!(activity.capture_restarts, 0);
        assert!(activity.lookups > activity.root_hits);
        assert!(activity.admissions > 0);
        assert_eq!(activity.live_displacements, 0);
        let colliding_variable = 1 + AbsentVariables::CAPACITY as u64;
        cache.remember(&shadowed, colliding_variable);
        assert_eq!(cache.activity.unwrap().live_displacements, 1);
        assert!(!cache.contains(&shadowed, 1));
        assert!(cache.contains(&shadowed, colliding_variable));
        assert!(!cache.contains(&shadowed, 9));
        let another = Arc::new(shadowed.as_ref().clone());
        drop(shadowed);
        assert!(!cache.contains(&another, 1));
        let updated = kernel.substitute_application_result(another, 9, &shared_var(7));
        assert!(free(&updated, 7));
        assert!(!free(&updated, 9));
    }

    #[test]
    fn application_substitution_does_not_save_an_aborted_capture_walk() {
        let unrelated_prefix = (0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9)));
        let lambda = Expr::Lambda(2, shared_var(9), shared_var(1));
        let affected = Arc::new(apply(unrelated_prefix, lambda));
        let wrapper = Arc::new(Expr::Apply(affected.clone(), shared_var(9)));
        let mut kernel = Kernel::new();
        kernel.absent_in_application_results = Some(AbsentVariables::new(true));
        let result = kernel.substitute_application_result(wrapper.clone(), 1, &shared_var(2));
        assert!(free(&result, 2));
        let activity = kernel
            .absent_in_application_results
            .as_ref()
            .unwrap()
            .activity
            .unwrap();
        assert_eq!(activity.traversals, 1);
        assert_eq!(activity.capture_restarts, 1);
        assert!(!free(&result, 1));
        assert!(
            !kernel
                .absent_in_application_results
                .as_mut()
                .unwrap()
                .contains(&affected, 1)
        );
        let result = kernel.substitute_application_result(wrapper, 1, &shared_var(3));
        assert!(free(&result, 3));
        assert!(!free(&result, 1));
    }

    #[test]
    fn changed_substitution_reuses_the_capture_avoiding_result_for_identical_operands() {
        let prefix = (0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9)));
        let lambda = Expr::Lambda(2, shared_var(9), shared_var(1));
        let body = Arc::new(apply(prefix, lambda));
        let argument = shared_var(2);
        let mut cache = AbsentVariables::for_large_lean_proof(true);
        let first = cache.substitute(body.clone(), 1, &argument, true);
        assert!(!cache.reused_changed);
        let again = cache.substitute(body.clone(), 1, &argument, true);
        assert!(cache.reused_changed);
        assert!(SyntaxComparison::new(256, None).equal(&first, &again));
        assert!(free(&again, 2));
        assert!(!free(&again, 1));
        let stats = cache.activity.unwrap();
        assert_eq!(stats.changed_admissions, 1);
        assert_eq!(stats.changed_hits, 1);
        assert_eq!(stats.changed_skipped_visits, stats.traversal_visits);

        let other = cache.substitute(body, 1, &shared_var(3), true);
        assert!(free(&other, 3));
        assert!(!free(&other, 2));
        assert_eq!(cache.activity.unwrap().changed_hits, 1);
    }

    #[test]
    fn shared_argument_substitution_reuses_argument_after_capture_avoidance() {
        let argument = shared_var(2);
        let body = Arc::new(Expr::Lambda(
            2,
            Arc::new(prop()),
            Arc::new(apply(Expr::Var(9), Expr::Var(1))),
        ));
        let expected = substitute(&body, 1, &argument);
        let mut kernel = Kernel::for_lean(Arc::default());
        for absent in [None, Some(AbsentVariables::default())] {
            kernel.absent_in_application_results = absent;
            let result = kernel.substitute_application_result(body.clone(), 1, &argument);
            assert!(SyntaxComparison::new(128, None).equal(&result, &expected));
            let Expr::Lambda(binder, _, body) = &result else {
                panic!("capture-avoiding lambda");
            };
            assert_ne!(*binder, 2);
            let Expr::Apply(_, replacement) = body.as_ref() else {
                panic!("substituted application");
            };
            assert!(Arc::ptr_eq(replacement, &argument));
        }
    }

    #[test]
    fn composed_small_proof_retries_use_fresh_application_result_arguments() {
        let argument = shared_var(2);
        let result = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
        let retries: [fn(&mut Kernel); 2] = [
            Kernel::retry_composed_small_proof,
            Kernel::retry_composed_small_proof_lets,
        ];
        for retry in retries {
            let mut kernel = Kernel::for_lean(Arc::default());
            retry(&mut kernel);
            let updated = kernel.substitute_application_result(result.clone(), 1, &argument);
            let Expr::Apply(_, replacement) = updated else {
                panic!("substituted application");
            };
            assert!(matches!(replacement.as_ref(), Expr::Var(2)));
            assert!(!Arc::ptr_eq(&replacement, &argument));
        }
    }

    #[test]
    fn closed_boolean_replay_uses_only_a_completed_constructor_and_charges_the_work() {
        let boolean = Arc::new(Expr::Global(
            "Bool".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
            None,
        ));
        let proposition_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let decide = Arc::new(Expr::Global(
            "decide".into(),
            vec![],
            Arc::new(Expr::Pi(
                1,
                proposition_sort.clone(),
                Arc::new(Expr::Pi(2, boolean.clone(), boolean.clone())),
            )),
            Some(Arc::new(Expr::Lambda(
                1,
                proposition_sort,
                Arc::new(Expr::Lambda(2, boolean.clone(), Arc::new(Expr::Var(2)))),
            ))),
        ));
        let constructor = Expr::Global("no".into(), vec![], boolean, None);
        let prefix = Expr::Apply(decide, Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))));
        let decided = apply(prefix.clone(), constructor);
        let undecided = apply(prefix, Expr::Var(99));

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.retry_closed_boolean_program(ClosedBooleanProgram::new(
            "decide".into(),
            ["no".into(), "yes".into()],
        ));
        let result = kernel.evaluate_closed_boolean_program(&decided).unwrap();
        assert!(matches!(result, Expr::Global(name, _, _, None) if name == "no"));
        let completed = kernel.closed_boolean_steps();
        assert!(completed > 0);
        assert!(kernel.evaluate_closed_boolean_program(&undecided).is_none());
        assert!(kernel.closed_boolean_steps() > completed);
        assert!(kernel.replay_checking_steps_used() > kernel.closed_boolean_steps());
    }

    #[test]
    fn natural_comparison_headroom_requires_completed_extended_probes_and_exhaustion() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_declaration(Some(MAX_LARGE_LEAN_THEOREM_OCCURRENCES + 1), true);
        let steps = kernel.checking_step_limit();
        let minimum = steps / 16;
        kernel.completed_natural_comparison_extension_steps = minimum - 1;
        assert!(!kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
        kernel.completed_natural_comparison_extension_steps = minimum;
        assert!(kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
        assert!(!kernel.can_retry_natural_comparison_headroom(WHNF_DEPTH_LIMIT));
        kernel.extend_lean_natural_comparison_headroom();
        assert_eq!(kernel.checking_step_limit(), 32_000_000);
        assert!(!kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
    }

    #[test]
    fn substitution_reuses_a_body_shared_by_distinct_binders() {
        const LEVELS: usize = 16;
        let replacement = Expr::Var(1);
        let mut body = Arc::new(Expr::Var(0));
        let ty = Arc::new(prop());
        for depth in 0..LEVELS {
            let id = (2 + 2 * depth) as u64;
            body = Arc::new(Expr::Tuple(vec![
                Expr::Lambda(id, ty.clone(), body.clone()),
                Expr::Lambda(id + 1, ty.clone(), body),
            ]));
        }

        let mut substitution = Substitution::<true>::new(0, &replacement, false, None);
        let changed = substitution.run(&body).unwrap();
        assert!(substitution.visits < 8 * LEVELS);

        let mut node = &changed;
        for _ in 0..LEVELS {
            let Expr::Tuple(branches) = node else {
                panic!("expected pair");
            };
            let [Expr::Lambda(_, _, left), Expr::Lambda(_, _, right)] = branches.as_slice() else {
                panic!("expected two binders");
            };
            assert!(Arc::ptr_eq(left, right));
            node = left;
        }
        assert!(matches!(node, Expr::Var(1)));
    }

    #[test]
    fn checking_fuel_trace_samples_the_failing_inference_and_its_callers() {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        kernel.set_checking_budget(1);
        let mut context = KernelContext::new();
        let term = apply(prop(), Expr::Var(0));

        let limited =
            kernel.with_limited_checking(0, |kernel| kernel.infer(&term, &mut context).map(|_| ()));
        assert_eq!(limited.as_ref().unwrap_err(), CHECKING_STEP_LIMIT);
        kernel.finish_lean_checking_attempt(1, &limited);
        assert!(
            kernel
                .cache_stats()
                .unwrap()
                .last_checking_fuel_trace
                .is_none()
        );

        let result = kernel.check(&term, &prop(), &mut context);
        assert_eq!(result.as_ref().unwrap_err(), CHECKING_STEP_LIMIT);
        kernel.finish_lean_checking_attempt(2, &result);
        let trace = kernel
            .cache_stats()
            .unwrap()
            .last_checking_fuel_trace
            .unwrap();
        assert_eq!(trace.attempt, 2);
        assert_eq!(trace.steps, 1);
        assert_eq!(trace.checking_step_limit, 1);
        assert_eq!(trace.leaf.call, LeanCheckingFuelCall::Infer);
        assert!(
            trace
                .callers
                .iter()
                .flatten()
                .any(|caller| caller.call == LeanCheckingFuelCall::Check)
        );
    }

    #[test]
    fn projection_field_template_skips_unused_arguments_and_avoids_capture() {
        let sort = Arc::new(prop());
        let domain = Expr::Product(vec![Expr::Var(10), Expr::Var(20)]);
        let telescope = Expr::Pi(
            10,
            sort.clone(),
            Arc::new(Expr::Pi(
                20,
                sort.clone(),
                Arc::new(Expr::Pi(
                    30,
                    sort.clone(),
                    Arc::new(Expr::Pi(40, Arc::new(domain), sort)),
                )),
            )),
        );
        let info = Arc::new(Projection {
            family: "Example".into(),
            constructor: "Example.mk".into(),
            universes: vec![],
            parameters: 3,
            fields: 1,
            proof_only: false,
            constructor_type: telescope.clone(),
        });

        let template = ProjectionFieldTemplate::new(&telescope, 3).unwrap();
        assert_eq!(template.arguments, [1, 0]);
        assert_eq!(template.omitted_substitutions, 1);
        // Replacing the first parameter introduces a free occurrence of
        // the next binder's name. Only the original occurrence is replaced.
        let result = template.instantiate(
            &[&Expr::Var(20), &Expr::Var(99), &Expr::Var(110)],
            &Expr::Var(120),
            &info,
        );
        assert!(matches!(result, Expr::Product(terms)
            if matches!(terms.as_slice(), [Expr::Var(20), Expr::Var(99)])));
    }

    #[test]
    fn transparent_application_normalization_scans_each_left_edge_once() {
        for width in [32, 64, 128] {
            let mut kernel = Kernel::for_lean(Arc::default());
            let domain = Arc::new(prop());
            let mut body = prop();
            for binder in 0..width {
                body = Expr::Lambda(binder, domain.clone(), Arc::new(body));
            }
            for _ in 0..width {
                body = apply(body, Expr::Var(width + 1));
            }

            let result = kernel.whnf(&body).unwrap();
            assert!(matches!(result, Expr::Sort(Sort::Prop)));
            let width = width as usize;
            assert_eq!(kernel.neutral_spine_visits, width);
            assert_eq!(kernel.checking_steps_used(), 2 * width + 1);
        }
    }

    #[test]
    fn beta_reduction_keeps_the_shared_application_argument() {
        let body = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
        let lambda = Arc::new(Expr::Lambda(1, Arc::new(prop()), body));
        let argument = shared_var(2);
        let term = Expr::Apply(lambda, argument.clone());
        let mut kernel = Kernel::for_lean(Arc::default());
        for absent in [None, Some(AbsentVariables::default())] {
            kernel.absent_in_beta_bodies = absent;
            let result = kernel.whnf(&term).unwrap();
            let Expr::Apply(_, replacement) = result else {
                panic!("normal application");
            };
            assert!(Arc::ptr_eq(&replacement, &argument));
        }
    }

    #[test]
    fn substitution_keeps_unchanged_application_children_shared() {
        let closed = Arc::new(apply(
            Expr::Lambda(9, Arc::new(prop()), shared_var(9)),
            prop(),
        ));
        let application = Expr::Apply(closed.clone(), Arc::new(Expr::Var(1)));
        let Expr::Apply(function, argument) = substitute(&application, 1, &Expr::Var(2)) else {
            panic!("expected an application");
        };
        assert!(Arc::ptr_eq(&closed, &function));
        assert!(matches!(argument.as_ref(), Expr::Var(2)));

        let Expr::Apply(function, argument) = substitute(&application, 3, &Expr::Var(2)) else {
            panic!("expected the original application");
        };
        assert!(Arc::ptr_eq(&closed, &function));
        assert!(matches!(argument.as_ref(), Expr::Var(1)));
    }

    #[test]
    fn lean_projection_specialization_reuses_the_same_descriptor_and_levels() {
        let projection = |level| {
            Arc::new(Projection {
                family: "Record".into(),
                constructor: "Record.mk".into(),
                universes: vec!["u".into()],
                parameters: 0,
                fields: 1,
                proof_only: false,
                constructor_type: Expr::Sort(Sort::Lean(level)),
            })
        };
        let generic = projection(Level::variable("u".into()));
        let other = projection(Level::number(0));
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.enable_cache_stats();
        for (info, level, expected) in [
            (&generic, 1, 1),
            (&generic, 1, 1),
            (&generic, 2, 2),
            (&other, 1, 0),
        ] {
            let result = kernel
                .specialize_projection_telescope(info, &[Level::number(level)], None)
                .unwrap();
            assert!(matches!(
                result,
                PreparedProjection::Telescope(Expr::Sort(Sort::Lean(found))) if found == Level::number(expected)
            ));
        }
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.projection_telescope_hits, 1);
        assert_eq!(stats.projection_telescope_instantiations, 3);
    }

    #[test]
    fn lean_projection_peels_a_wide_telescope_for_a_closed_domain() {
        let sort = Expr::Sort(Sort::Lean(Level::number(1)));
        let closed = Expr::Global("A".into(), vec![], Arc::new(sort.clone()), None);
        let parameter = Expr::Global("B".into(), vec![], Arc::new(sort.clone()), None);
        let pi = |binder, domain, result| Expr::Pi(binder, Arc::new(domain), Arc::new(result));
        let family = Expr::Global(
            "Wide".into(),
            vec![],
            Arc::new(pi(200, sort.clone(), sort.clone())),
            None,
        );
        let result = apply(family.clone(), Expr::Var(1));
        let fields = pi(130, closed.clone(), pi(131, Expr::Var(1), result));
        let fields = (2..130)
            .rev()
            .fold(fields, |tail, binder| pi(binder, Expr::Var(1), tail));
        let projection = Arc::new(Projection {
            family: "Wide".into(),
            constructor: "Wide.mk".into(),
            universes: vec![],
            parameters: 1,
            fields: 130,
            proof_only: false,
            constructor_type: pi(1, sort, fields),
        });
        let receiver = Expr::Global(
            "value".into(),
            vec![],
            Arc::new(apply(family, parameter.clone())),
            None,
        );
        let mut kernel = Kernel::for_lean(Arc::default());
        let mut context = KernelContext::new();
        assert!(matches!(
            kernel.infer_lean_projection(&receiver, 128, &projection, &mut context).unwrap(),
            Expr::Global(name, ..) if name == "A"
        ));
        assert!(matches!(
            kernel.infer_lean_projection(&receiver, 129, &projection, &mut context).unwrap(),
            Expr::Global(name, ..) if name == "B"
        ));
    }

    #[test]
    fn propositional_first_projection_requires_a_proof_and_stays_opaque() {
        let proposition = |name: &str| {
            Expr::Global(
                name.into(),
                Vec::new(),
                Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))),
                None,
            )
        };
        let family = proposition("P");
        let field = proposition("Q");
        let projection = |field_type| {
            Arc::new(Projection {
                family: "P".into(),
                constructor: "intro".into(),
                universes: Vec::new(),
                parameters: 0,
                fields: 1,
                proof_only: true,
                constructor_type: Expr::Pi(2, Arc::new(field_type), Arc::new(family.clone())),
            })
        };
        let mut context = KernelContext::from([(1, family.clone())]);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        let proof_projection =
            Expr::LeanProject(Box::new(Expr::Var(1)), 0, projection(field.clone()));
        assert!(
            matches!(kernel.infer(&proof_projection, &mut context), Ok(Expr::Global(name, ..))
            if name == "Q")
        );

        let data = projection(Expr::Sort(Sort::Lean(Level::number(0))));
        let data_projection = Expr::LeanProject(Box::new(Expr::Var(1)), 0, data.clone());
        assert_eq!(
            kernel.infer(&data_projection, &mut context).unwrap_err(),
            "Lean propositional projection field is not a proof",
        );
        let constructor = Expr::Global(
            "intro".into(),
            Vec::new(),
            Arc::new(data.constructor_type.clone()),
            None,
        );
        let unchecked = Expr::LeanProject(Box::new(apply(constructor, Expr::Var(3))), 0, data);
        assert!(matches!(
            kernel.whnf_in(&unchecked, &mut context).unwrap(),
            Expr::LeanProject(..)
        ));
        assert!(
            kernel
                .lean_projection_step(&unchecked, 16)
                .unwrap()
                .is_none()
        );
    }

    #[test]
    fn propositional_projection_checks_the_dependent_proof_prefix() {
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let family = Expr::Global("P".into(), vec![], Arc::new(prop.clone()), None);
        let predicate = Expr::Global(
            "Q".into(),
            vec![],
            Arc::new(Expr::Pi(
                5,
                Arc::new(family.clone()),
                Arc::new(prop.clone()),
            )),
            None,
        );
        let projection = |first, second| {
            Arc::new(Projection {
                family: "P".into(),
                constructor: "intro".into(),
                universes: vec![],
                parameters: 0,
                fields: 2,
                proof_only: true,
                constructor_type: Expr::Pi(
                    2,
                    Arc::new(first),
                    Arc::new(Expr::Pi(3, Arc::new(second), Arc::new(family.clone()))),
                ),
            })
        };
        let mut context = KernelContext::from([(1, family.clone())]);
        let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
        let major = Box::new(Expr::Var(1));
        let proof = projection(family.clone(), apply(predicate, Expr::Var(2)));
        let later = Expr::LeanProject(major.clone(), 1, proof);
        let Expr::Apply(_, earlier) = kernel.infer(&later, &mut context).unwrap() else {
            panic!("expected the dependent field type");
        };
        assert!(matches!(earlier.as_ref(), Expr::LeanProject(_, 0, _)));

        let data = projection(prop, family.clone());
        let invalid = Expr::LeanProject(major, 1, data);
        assert_eq!(
            kernel.infer(&invalid, &mut context).unwrap_err(),
            "Lean propositional projection requires a proof-valued prefix",
        );
    }

    #[test]
    fn substitution_updates_elimination_fields_without_capturing_branch_variables() {
        let elimination = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(prop()),
            parameters: 0,
            equality: false,
            lean_k: Some(vec![(Expr::Var(1), Expr::Var(3))]),
            lean_large_elimination: false,
            constructors: vec![("ctor".into(), Expr::Var(1))],
            motive: Box::new(prop()),
            scrutinee: var(1),
            branches: vec![
                Expr::Lambda(2, Arc::new(prop()), shared_var(1)),
                Expr::Lambda(1, Arc::new(prop()), shared_var(1)),
            ],
        }));
        let Expr::Eliminate(updated) = substitute(&elimination, 1, &Expr::Var(2)) else {
            panic!("expected elimination");
        };
        assert!(matches!(updated.scrutinee.as_ref(), Expr::Var(2)));
        assert!(matches!(
            updated.lean_k.as_deref(),
            Some([(Expr::Var(2), Expr::Var(3))])
        ));
        assert!(matches!(
            updated.constructors.as_slice(),
            [(_, Expr::Var(2))]
        ));
        assert!(free(&updated.branches[0], 2));
        assert!(!free(&updated.branches[0], 1));
        assert!(
            matches!(&updated.branches[1], Expr::Lambda(1, _, body) if matches!(body.as_ref(), Expr::Var(1)))
        );
    }

    #[test]
    fn substitution_avoids_capture_and_respects_shadowing() {
        // (lambda y. x)[x := y] must leave the inserted y free.
        for x in 0..12 {
            for y in 12..24 {
                let lambda = Expr::Lambda(y, Arc::new(prop()), shared_var(x));
                let result = substitute(&lambda, x, &Expr::Var(y));
                assert!(free(&result, y));
                assert!(!free(&result, x));
                let expected = Expr::Lambda(100, Arc::new(prop()), shared_var(y));
                assert!(Kernel::new().equal(&result, &expected).unwrap());
                let shadow = Expr::Lambda(x, Arc::new(prop()), shared_var(x));
                assert!(
                    Kernel::new()
                        .equal(&shadow, &substitute(&shadow, x, &Expr::Var(y)))
                        .unwrap()
                );
                // Weakening by an unrelated binder preserves free substitution.
                let pi = Expr::Pi(80, Arc::new(prop()), Arc::new(lambda));
                let substituted = substitute(&pi, x, &Expr::Var(y));
                assert!(free(&substituted, y));
                assert!(!free(&substituted, x));
            }
        }
    }

    #[test]
    fn indexed_capture_check_respects_free_and_bound_replacement_variables() {
        let replacement = apply(
            Expr::Var(1),
            Expr::Lambda(2, Arc::new(prop()), shared_var(2)),
        );
        let term = (1..=24).rev().fold(Expr::Var(0), |body, id| {
            Expr::Lambda(id, Arc::new(prop()), Arc::new(body))
        });
        let substituted = substitute(&term, 0, &replacement);
        assert!(free(&substituted, 1));
        assert!(!free(&substituted, 2));
        assert!(!free(&substituted, 0));
        let Expr::Lambda(fresh, _, body) = substituted else {
            panic!("expected lambda");
        };
        assert_ne!(fresh, 1);
        assert!(matches!(*body, Expr::Lambda(2, ..)));
    }

    #[test]
    fn substitution_does_not_capture_any_of_many_conflicting_binders() {
        let depth = 48;
        let mut term = Expr::Var(1);
        let replacement = Expr::Tuple((2..=depth + 1).map(Expr::Var).collect());
        for binder in (2..=depth + 1).rev() {
            term = Expr::Lambda(binder, Arc::new(Expr::Sort(Sort::Prop)), Arc::new(term));
        }
        let result = substitute(&term, 1, &replacement);
        let mut body = &result;
        for _ in 0..depth {
            let Expr::Lambda(id, _, rest) = body else {
                panic!("expected a lambda");
            };
            assert!(*id > depth + 1);
            body = rest;
        }
        let Expr::Tuple(values) = body else {
            panic!("expected the replacement tuple");
        };
        assert_eq!(values.len() as u64, depth);
        for (value, id) in values.iter().zip(2..=depth + 1) {
            assert!(matches!(value, Expr::Var(actual) if *actual == id));
        }
        assert!(!free(&result, 1));
    }

    #[test]
    fn substitution_finds_a_fresh_id_in_a_deeply_shared_application() {
        let mut tail = Arc::new(Expr::Var(99));
        for _ in 0..64 {
            tail = Arc::new(Expr::Apply(tail.clone(), tail));
        }
        let lambda = Expr::Lambda(
            2,
            Arc::new(Expr::Sort(Sort::Prop)),
            Arc::new(Expr::Apply(Arc::new(Expr::Var(1)), tail.clone())),
        );
        let Expr::Lambda(fresh, _, body) = substitute(&lambda, 1, &Expr::Var(2)) else {
            panic!("expected substituted lambda");
        };
        assert_eq!(fresh, 100);
        let Expr::Apply(replacement, shared_tail) = body.as_ref() else {
            panic!("expected substituted application");
        };
        assert!(matches!(&**replacement, Expr::Var(2)));
        assert!(Arc::ptr_eq(shared_tail, &tail));
    }
    #[test]
    fn lean_sort_successor_and_dependent_pi_use_lean_levels() {
        let u = Level::variable("u".into());
        let sort = Expr::Sort(Sort::Lean(u.clone()));
        let mut kernel = Kernel::new();
        assert_eq!(
            kernel.sort(&sort, &mut KernelContext::new()).unwrap(),
            Sort::Lean(u.successor().unwrap())
        );
        for level in [0, 1] {
            let instantiated = sort
                .instantiate(&BTreeMap::from([("u".into(), Level::number(level))]))
                .unwrap();
            let Expr::Sort(instantiated) = instantiated else {
                panic!("expected a sort");
            };
            assert_eq!(instantiated, Sort::Lean(Level::number(level)));
            assert_eq!(instantiated.is_prop(), level == 0);
        }
        let pi = Expr::Pi(3, Arc::new(sort), shared_var(3));
        let mut context = KernelContext::new();
        assert_eq!(
            kernel.sort(&pi, &mut context).unwrap(),
            Sort::Lean(u.successor().unwrap().imax(&u))
        );
        for (level, expected) in [(0, 0), (1, 2)] {
            let concrete = pi
                .instantiate(&BTreeMap::from([("u".into(), Level::number(level))]))
                .unwrap();
            assert_eq!(
                kernel.sort(&concrete, &mut context).unwrap(),
                Sort::Lean(Level::number(expected))
            );
        }
    }
    #[test]
    fn imax_resolves_guards_and_preserves_nested_offsets() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let imax = u.imax(&v);
        for right in [0, 2, 12] {
            let levels = BTreeMap::from([
                ("u".into(), Level::number(7)),
                ("v".into(), Level::number(right)),
            ]);
            let expected = if right == 0 { 0 } else { right.max(7) };
            assert_eq!(imax.instantiate(&levels).unwrap(), Level::number(expected));
            assert_eq!(
                u.imax(&imax)
                    .successor()
                    .unwrap()
                    .instantiate(&levels)
                    .unwrap(),
                Level::number(expected + 1)
            );
        }
        assert_eq!(
            u.successor()
                .unwrap()
                .imax(&v)
                .instantiate(&BTreeMap::from([
                    ("u".into(), Level::number(u64::MAX)),
                    ("v".into(), Level::number(0)),
                ]))
                .unwrap(),
            Level::number(0)
        );
    }

    #[test]
    fn nested_imax_with_a_symbolic_guard_compares_definitionally() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        let w = Level::variable("w".into());
        let nested = Expr::Sort(Sort::Lean(u.imax(&v.imax(&w))));
        let flat = Expr::Sort(Sort::Lean(u.maximum(&v).imax(&w)));
        assert!(Kernel::new().equal(&nested, &flat).unwrap());
        let wrong = Expr::Sort(Sort::Lean(u.maximum(&w).imax(&v)));
        assert!(!Kernel::new().equal(&nested, &wrong).unwrap());
        for (guard, expected) in [(0, 0), (2, 7), (9, 9)] {
            let levels = BTreeMap::from([
                ("u".into(), Level::number(7)),
                ("v".into(), Level::number(5)),
                ("w".into(), Level::number(guard)),
            ]);
            let expected = Expr::Sort(Sort::Lean(Level::number(expected)));
            assert!(
                Kernel::new()
                    .equal(&nested.instantiate(&levels).unwrap(), &expected)
                    .unwrap()
            );
        }
    }
    #[test]
    fn proof_irrelevance_checks_the_proposition_in_context() {
        let mut context = KernelContext::from([
            (1, prop()),
            (2, prop()),
            (3, Expr::Var(1)),
            (4, Expr::Var(1)),
            (5, Expr::Var(2)),
        ]);
        let mut kernel = Kernel::new();
        assert!(
            kernel
                .equal_in(&Expr::Var(3), &Expr::Var(4), &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .equal_in(&Expr::Var(3), &Expr::Var(5), &mut context)
                .unwrap()
        );
        assert!(
            !kernel
                .equal_in(&Expr::Var(1), &Expr::Var(2), &mut context)
                .unwrap()
        );
    }
    #[test]
    fn alpha_equivalence_preserves_binding_order_not_spelling() {
        for x in 0..12 {
            for y in 20..32 {
                let a = Expr::Pi(
                    x,
                    Arc::new(prop()),
                    Arc::new(Expr::Pi(x + 1, shared_var(x), shared_var(x + 1))),
                );
                let b = Expr::Pi(
                    y,
                    Arc::new(prop()),
                    Arc::new(Expr::Pi(y + 1, shared_var(y), shared_var(y + 1))),
                );
                assert!(Kernel::new().equal(&a, &b).unwrap());
                let wrong = Expr::Pi(
                    y,
                    Arc::new(prop()),
                    Arc::new(Expr::Pi(y + 1, shared_var(y), shared_var(y))),
                );
                assert!(!Kernel::new().equal(&a, &wrong).unwrap());
            }
        }
    }
    #[test]
    fn structural_two_branch_selection_agrees_with_checked_reduction() {
        let ty_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
        let family = Expr::Global("Choice".into(), vec![], ty_sort.clone(), None);
        let field_ty = Expr::Global("Field".into(), vec![], ty_sort, None);
        let ty = Expr::Pi(11, Arc::new(field_ty.clone()), Arc::new(family.clone()));
        let element = Expr::Global("element".into(), vec![], Arc::new(field_ty.clone()), None);
        let left = Expr::Global("left".into(), vec![], Arc::new(ty.clone()), None);
        let right = Expr::Global("right".into(), vec![], Arc::new(ty.clone()), None);
        let identity = Expr::Lambda(10, Arc::new(field_ty.clone()), shared_var(10));
        let constant = Expr::Lambda(10, Arc::new(field_ty.clone()), shared_var(42));
        let build = |right_minor| {
            let mut value = Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family.clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![("left".into(), ty.clone()), ("right".into(), ty.clone())],
                motive: var(1),
                scrutinee: var(4),
                branches: vec![Expr::Var(2), Expr::Var(right_minor)],
            }));
            for binder in (1..=4).rev() {
                value = Expr::Lambda(binder, Arc::new(prop()), Arc::new(value));
            }
            Expr::Global(
                "select".into(),
                vec![],
                Arc::new(prop()),
                Some(Arc::new(value)),
            )
        };
        let applied = |constructor, right_minor| {
            let term = apply(
                apply(apply(build(right_minor), prop()), constant.clone()),
                identity.clone(),
            );
            apply(term, apply(constructor, element.clone()))
        };
        for (input, expected_field, expected_selections) in [
            (applied(left, 3), false, 1),
            (applied(right.clone(), 3), true, 1),
            (applied(right, 2), false, 0),
        ] {
            let mut ordinary = Kernel::for_lean(Arc::default());
            let expected = ordinary.whnf(&input).unwrap();
            let mut selected = Kernel::for_lean(Arc::default());
            selected.reduce_two_branch_recursors = true;
            let result = selected.whnf(&input).unwrap();
            assert!(SyntaxComparison::new(64, None).equal(&expected, &result));
            assert_eq!(
                matches!(result, Expr::Global(ref name, ..) if name == "element"),
                expected_field
            );
            let recognized = TwoBranchRecursor::from_application(&input).is_some();
            assert_eq!(recognized, expected_selections != 0);
        }
        let neutral = apply(
            apply(apply(apply(build(3), prop()), constant), identity),
            Expr::Var(30),
        );
        let mut ordinary = Kernel::for_lean(Arc::default());
        let expected = ordinary.whnf(&neutral).unwrap();
        let mut selected = Kernel::for_lean(Arc::default());
        selected.reduce_two_branch_recursors = true;
        let result = selected.whnf(&neutral).unwrap();
        assert!(matches!(result, Expr::Eliminate(..)));
        assert!(SyntaxComparison::new(128, None).equal(&expected, &result));
    }

    #[test]
    fn beta_let_dependent_application_and_bidirectional_lambda() {
        let id = Expr::Lambda(
            0,
            Arc::new(prop()),
            Arc::new(Expr::Lambda(1, shared_var(0), shared_var(1))),
        );
        let ty = Expr::Pi(
            10,
            Arc::new(prop()),
            Arc::new(Expr::Pi(11, shared_var(10), shared_var(10))),
        );
        let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
        let witness = Expr::Global("P::p".into(), vec![], Arc::new(p.clone()), None);
        Kernel::new()
            .check(&id, &ty, &mut KernelContext::new())
            .unwrap();
        let app = apply(apply(id, p.clone()), witness.clone());
        Kernel::new()
            .check(&app, &p, &mut KernelContext::new())
            .unwrap();
        assert!(Kernel::new().equal(&app, &witness).unwrap());
        let let_term = Expr::Let(
            30,
            Box::new(prop()),
            Box::new(p),
            Box::new(Expr::Let(31, var(30), Box::new(witness.clone()), var(31))),
        );
        assert!(Kernel::new().equal(&let_term, &witness).unwrap());
        Kernel::new()
            .infer(&let_term, &mut KernelContext::new())
            .unwrap();
    }
    #[test]
    fn universes_normalize_max_and_check_every_instantiation() {
        let u = Level::variable("u".into());
        let v = Level::variable("v".into());
        assert_eq!(u.maximum(&v), v.maximum(&u));
        assert_eq!(u.maximum(&u.successor().unwrap()), u.successor().unwrap());
        assert_eq!(
            u.successor().unwrap().maximum(&v.successor().unwrap()),
            u.maximum(&v).successor().unwrap()
        );
        for n in 0..16 {
            let map = BTreeMap::from([
                ("u".into(), Level::number(n)),
                ("v".into(), Level::number(9)),
            ]);
            assert_eq!(
                u.maximum(&v)
                    .successor()
                    .unwrap()
                    .instantiate(&map)
                    .unwrap(),
                Level::number(n.max(9) + 1)
            );
        }
        assert!(
            u.successor()
                .unwrap()
                .instantiate(&BTreeMap::from([("u".into(), Level::number(u64::MAX))]))
                .is_err()
        );
        let top = Expr::Sort(Sort::Type(Level::number(u64::MAX)));
        assert!(
            Kernel::new()
                .infer(&top, &mut KernelContext::new())
                .is_err()
        );
        assert!(
            !Kernel::new()
                .equal(
                    &Expr::Sort(Sort::Type(Level::number(0))),
                    &Expr::Sort(Sort::Type(Level::number(1)))
                )
                .unwrap()
        );
    }
    #[test]
    fn opaque_theorems_do_not_delta_reduce_and_exhaustion_is_an_error() {
        let a = Expr::Global("a".into(), vec![], Arc::new(prop()), None);
        let b = Expr::Global("b".into(), vec![], Arc::new(prop()), None);
        assert!(!Kernel::new().equal(&a, &b).unwrap());
        assert!(
            Kernel {
                remaining: 0,
                ..Kernel::new()
            }
            .equal(&a, &a)
            .unwrap_err()
            .contains("incomplete")
        );
        assert!(
            Kernel {
                remaining: 0,
                ..Kernel::new()
            }
            .equal(&a, &b)
            .unwrap_err()
            .contains("incomplete")
        );
    }
}
