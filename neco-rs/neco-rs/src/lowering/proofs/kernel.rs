//! Small predicative logical kernel. Source names never identify bound variables.
//! Not a runtime interpreter: only checked finite lambda terms are reduced.
use std::{
    borrow::Cow,
    cell::Cell,
    cmp::Reverse,
    collections::{BTreeMap, BTreeSet, BinaryHeap, HashMap, HashSet, VecDeque},
    hash::{BuildHasherDefault, Hasher},
    sync::{Arc, Mutex, OnceLock, Weak},
};

// Shared kernel state and syntax stay in this module; behavior is split by phase.
mod cache_diagnostics;
mod canonical_shape;
mod capture_footprint;
mod configuration;
mod conversion;
mod instantiation;
mod judgment;
mod large_naturals;
mod lean_conversion;
mod level;
mod natural_reduction;
mod normalization;
mod projected_free;
mod recursion;
mod shape_cache;
mod substitution;
mod syntax;
#[cfg(test)]
mod tests;
mod typing;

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
pub(super) use instantiation::UniverseInstance;
use judgment::{
    CallNode, ClosedConversion, ConversionSymbol, JudgmentKeySearch, JudgmentKind, LocalDependency,
    LocalRenaming, ScopedConversion, ScopedJudgment, judgment_signature,
};
#[cfg(test)]
use judgment::{ExhaustedScans, JudgmentScan};
pub(super) use level::Level;
use recursion::structural_index;
use shape_cache::ShapeConversions;
pub(super) use substitution::substitute;
use substitution::{AbsentVariables, Substitution};
use syntax::{SharedSyntaxMemo, SyntaxComparison, SyntaxMemo};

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
                .all(|(name, level)| name.len() <= 128 && level.is_numeric())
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

/// Fuel accounting for one checking attempt, including bounded nested probes.
struct CheckingBudget {
    remaining: usize,
    checking_budget: usize,
    lean_budget_multiplier: usize,
    reserved_steps: usize,
}

impl Default for CheckingBudget {
    fn default() -> Self {
        Self {
            remaining: 200_000,
            checking_budget: 200_000,
            lean_budget_multiplier: 1,
            reserved_steps: 0,
        }
    }
}

impl CheckingBudget {
    fn scaled(&self, amount: usize) -> usize {
        amount.saturating_mul(self.lean_budget_multiplier)
    }

    fn set(&mut self, amount: usize) {
        self.checking_budget = amount;
        self.remaining = amount;
    }

    fn extend(&mut self, amount: usize) {
        if self.checking_budget < amount {
            self.remaining += amount - self.checking_budget;
            self.checking_budget = amount;
        }
    }

    fn spent(&self) -> usize {
        self.checking_budget - self.reserved_steps - self.remaining
    }

    fn reserve(&mut self, allowance: usize) -> usize {
        let reserved = std::mem::replace(&mut self.remaining, allowance) - allowance;
        self.reserved_steps += reserved;
        reserved
    }

    fn release(&mut self, reserved: usize) {
        self.remaining += reserved;
        self.reserved_steps -= reserved;
    }
}

/// Memo tables and search structures used to compare and infer expressions.
struct ConversionCaches {
    judgment_key_search: JudgmentKeySearch,
    checked_terms: Option<CheckedTerms>,
    canonical_judgments: Option<Box<canonical_shape::CanonicalJudgments>>,
    closed_conversions: BTreeSet<ClosedConversion>,
    exact_conversions: HashMap<ExactConversionKey, ExactConversion>,
    // Lowest cost first, breaking ties by insertion order.
    costly_exact_conversions: BinaryHeap<Reverse<(usize, usize, ExactConversionKey)>>,
    next_costly_conversion: usize,
    checked_argument_prefixes: HashMap<ExactConversionKey, CheckedArgumentPrefix>,
    shaped_conversions: ShapeConversions,
    exact_inferences: HashMap<ExactInferenceKey, ExactInference>,
    shaped_inferences: Option<Box<shape_cache::ShapeInferences>>,
    inference_order: VecDeque<ExactInferenceKey>,
    binding_scopes: HashMap<BindingScopeKey, BindingScope>,
    binding_scope_order: VecDeque<BindingScopeKey>,
    binder_context_occurrences: HashMap<BinderOccurrenceKey, (Weak<u8>, bool)>,
    scoped_conversions: BTreeSet<ScopedConversion>,
    shared_syntax: Option<Box<SharedSyntaxMemo>>,
    nested_conversion_steps: usize,
    type_comparison_probes: usize,
}

impl ConversionCaches {
    fn new() -> Self {
        Self {
            judgment_key_search: JudgmentKeySearch::new(),
            checked_terms: None,
            canonical_judgments: None,
            closed_conversions: BTreeSet::new(),
            exact_conversions: HashMap::new(),
            costly_exact_conversions: BinaryHeap::new(),
            next_costly_conversion: 0,
            checked_argument_prefixes: HashMap::new(),
            shaped_conversions: ShapeConversions::new(),
            exact_inferences: HashMap::new(),
            shaped_inferences: None,
            inference_order: VecDeque::new(),
            binding_scopes: HashMap::new(),
            binding_scope_order: VecDeque::new(),
            binder_context_occurrences: HashMap::new(),
            scoped_conversions: BTreeSet::new(),
            shared_syntax: None,
            nested_conversion_steps: 0,
            type_comparison_probes: 1,
        }
    }
}

/// Reduction caches, evaluator state, and recursion limits.
struct NormalizationState {
    absent_in_application_results: Option<AbsentVariables>,
    absent_in_beta_bodies: Option<AbsentVariables>,
    batch_reduction_captures: bool,
    fix_indices: HashMap<(u64, *const Expr), (Weak<Expr>, usize)>,
    fix_substitutions: Option<FixSubstitutions>,
    projection_telescopes: ProjectionTelescopes,
    fix_normalization: FixNormalization,
    normalized_applications: HashMap<(usize, usize, u64), CachedApplication>,
    application_order: VecDeque<(usize, usize, u64)>,
    next_let_scope: u64,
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
    normalized_application_capacity: usize,
    scoped_normalization_admission: bool,
}

impl NormalizationState {
    fn new() -> Self {
        Self {
            absent_in_application_results: None,
            absent_in_beta_bodies: None,
            batch_reduction_captures: false,
            fix_indices: HashMap::new(),
            fix_substitutions: None,
            projection_telescopes: ProjectionTelescopes::default(),
            fix_normalization: FixNormalization::Disabled,
            normalized_applications: HashMap::new(),
            application_order: VecDeque::new(),
            next_let_scope: 0,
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
            normalized_application_capacity: NORMALIZED_APPLICATION_CAPACITY,
            scoped_normalization_admission: false,
        }
    }
}

/// Lean-specific registries supplied by replay and accumulated while checking.
#[derive(Default)]
struct LeanEnvironment {
    specialized_universes: Arc<Mutex<LeanUniverseCache>>,
    lean_delta_priorities: Option<Arc<HashMap<u32, LeanDeltaPriority>>>,
    lean_structures: Option<Arc<BTreeMap<String, Arc<Projection>>>>,
    lean_numeral_types: Option<Arc<Vec<LeanNumeralType>>>,
    projected_natural_operations: Option<Arc<Vec<ProjectedNaturalOperation>>>,
    lean_fieldless_type_heads: Option<Arc<BTreeMap<String, usize>>>,
    checked_lean_theorems: Option<Arc<HashSet<String>>>,
}

/// Per-attempt choices controlling speculative Lean conversion routes.
#[derive(Default)]
struct LeanReplayPolicy {
    abstract_proof_let_seen: bool,
    in_abstract_proof_let: bool,
    use_proof_let_definitions: bool,
    retrying_composed_proof: bool,
    share_application_result_arguments: bool,
    probing_structure_types: bool,
    comparing_lean_global_arguments: bool,
    comparing_applications: bool,
    comparing_lean_aliases: bool,
    prioritized_lean_delta: bool,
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
}

impl LeanReplayPolicy {
    fn new() -> Self {
        Self {
            share_application_result_arguments: true,
            probe_lean_projections: true,
            paired_beta_enabled: true,
            ..Self::default()
        }
    }
}

#[derive(Default)]
struct KernelDiagnostics {
    cache_stats: Option<Box<CacheTracker>>,
    #[cfg(test)]
    neutral_spine_visits: usize,
}

pub(super) struct Kernel {
    budget: CheckingBudget,
    conversion: ConversionCaches,
    normalization: NormalizationState,
    lean: LeanEnvironment,
    policy: LeanReplayPolicy,
    diagnostics: KernelDiagnostics,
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
