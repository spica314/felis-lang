//! Exact term graphs for reusing Lean judgments after reduction rebuilds an application.

use super::{ConversionSymbol, Expr, Level, NaturalNumbers, Projection, Sort};
use std::{
    collections::{HashMap, HashSet, VecDeque},
    hash::Hash,
    sync::{Arc, Weak},
};

const SHAPE_LIMIT: usize = 98_304;
const LOOKUP_ONLY_NORMALIZATION_SHAPE_LIMIT: usize = 393_216;
const SHARED_NODE_LIMIT: usize = 131_072;
const PAYLOAD_LIMIT: usize = 65_536;
const COMPARISON_LIMIT: usize = 8192;
const SHAPE_VISITS: usize = 4096;
const SHAPE_DEPTH: usize = 512;

struct Recent<K, V> {
    limit: usize,
    entries: HashMap<K, V>,
    order: VecDeque<K>,
}

impl<K: Copy + Eq + Hash, V> Recent<K, V> {
    fn new(limit: usize) -> Self {
        Self {
            limit,
            entries: HashMap::new(),
            order: VecDeque::new(),
        }
    }

    fn get(&self, key: &K) -> Option<&V> {
        self.entries.get(key)
    }

    fn remember(&mut self, key: K, value: V) {
        if self.entries.contains_key(&key) {
            return;
        }
        if self.entries.len() == self.limit {
            let oldest = self.order.pop_front().expect("full shape cache");
            self.entries.remove(&oldest);
        }
        self.order.push_back(key);
        self.entries.insert(key, value);
    }
}

type NodeId = u32;

#[derive(PartialEq, Eq, Hash)]
enum Node {
    Global(
        ConversionSymbol,
        Vec<Level>,
        *const Expr,
        Option<*const Expr>,
    ),
    Variable(u64),
    Sort(Level),
    Natural(Arc<str>, *const NaturalNumbers),
    Apply(NodeId, NodeId),
    Projection(*const Projection, usize, NodeId),
    Fix(u64, *const Expr, *const Expr),
    Lambda(u64, NodeId, NodeId),
    Pi(u64, NodeId, NodeId),
    Let(u64, NodeId, NodeId, NodeId),
}

struct TermShapes {
    node_limit: usize,
    nodes: HashMap<Node, NodeId>,
    shared: Recent<*const Expr, (Weak<Expr>, NodeId)>,
    term_payloads: HashMap<*const Expr, Weak<Expr>>,
    projections: HashMap<*const Projection, Weak<Projection>>,
    naturals: HashMap<*const NaturalNumbers, Weak<NaturalNumbers>>,
}

// Node IDs live until the end of this declaration. Preserve the allocation
// behind every payload key for that time, without retaining its term graph.
fn payload<T, const ADMIT: bool>(table: &mut HashMap<*const T, Weak<T>>, value: &Arc<T>) -> Option<*const T> {
    let pointer = Arc::as_ptr(value);
    if ADMIT && table.len() < PAYLOAD_LIMIT {
        table
            .entry(pointer)
            .or_insert_with(|| Arc::downgrade(value));
        Some(pointer)
    } else {
        table.contains_key(&pointer).then_some(pointer)
    }
}

impl TermShapes {
    fn new(node_limit: usize) -> Self {
        Self {
            node_limit,
            nodes: HashMap::new(),
            shared: Recent::new(SHARED_NODE_LIMIT),
            term_payloads: HashMap::new(),
            projections: HashMap::new(),
            naturals: HashMap::new(),
        }
    }

    fn shared<const ADMIT: bool>(&mut self, term: &Arc<Expr>, visits: &mut usize, depth: usize) -> Option<NodeId> {
        let pointer = Arc::as_ptr(term);
        if let Some((_, id)) = self.shared.get(&pointer) {
            return Some(*id);
        }
        let id = self.intern::<ADMIT>(term, visits, depth)?;
        if ADMIT {
            self.shared.remember(pointer, (Arc::downgrade(term), id));
        }
        Some(id)
    }

    fn intern<const ADMIT: bool>(&mut self, term: &Expr, visits: &mut usize, depth: usize) -> Option<NodeId> {
        *visits = visits.checked_sub(1)?;
        let depth = depth.checked_sub(1)?;
        let node = match term {
            Expr::Global(name, levels, ty, body) => Node::Global(
                ConversionSymbol::new(name),
                levels.clone(),
                payload::<_, ADMIT>(&mut self.term_payloads, ty)?,
                match body {
                    Some(body) => Some(payload::<_, ADMIT>(&mut self.term_payloads, body)?),
                    None => None,
                },
            ),
            Expr::Var(id) => Node::Variable(*id),
            Expr::Sort(Sort::Lean(level)) => Node::Sort(level.clone()),
            Expr::LeanNat(digits, info) => {
                Node::Natural(digits.clone(), payload::<_, ADMIT>(&mut self.naturals, info)?)
            }
            Expr::Apply(function, argument) => Node::Apply(
                self.shared::<ADMIT>(function, visits, depth)?,
                self.shared::<ADMIT>(argument, visits, depth)?,
            ),
            Expr::LeanProject(term, field, info) => Node::Projection(
                payload::<_, ADMIT>(&mut self.projections, info)?,
                *field,
                self.intern::<ADMIT>(term, visits, depth)?,
            ),
            // Allocation identity covers the immutable fixpoint type and body,
            // including any recursion and elimination syntax inside them.
            Expr::Fix(id, ty, body) => Node::Fix(
                *id,
                payload::<_, ADMIT>(&mut self.term_payloads, ty)?,
                payload::<_, ADMIT>(&mut self.term_payloads, body)?,
            ),
            Expr::Lambda(id, ty, body) | Expr::Pi(id, ty, body) => {
                // This shape records exact syntax. The parent keeps the
                // binder identity, while identical children share a node.
                let domain = self.intern::<ADMIT>(ty, visits, depth)?;
                let body = if Arc::ptr_eq(ty, body) {
                    domain
                } else {
                    self.intern::<ADMIT>(body, visits, depth)?
                };
                if matches!(term, Expr::Pi(..)) {
                    Node::Pi(*id, domain, body)
                } else {
                    Node::Lambda(*id, domain, body)
                }
            }
            Expr::Let(id, ty, value, body) => Node::Let(
                *id,
                self.intern::<ADMIT>(ty, visits, depth)?,
                self.intern::<ADMIT>(value, visits, depth)?,
                self.intern::<ADMIT>(body, visits, depth)?,
            ),
            _ => return None,
        };
        let next = self.nodes.len();
        if ADMIT && next < self.node_limit {
            return Some(*self.nodes.entry(node).or_insert(next as NodeId));
        }
        self.nodes.get(&node).copied()
    }

    fn pair(&mut self, left: &Expr, right: &Expr) -> Option<[NodeId; 2]> {
        let mut visits = SHAPE_VISITS;
        let mut pair = [
            self.intern::<true>(left, &mut visits, SHAPE_DEPTH)?,
            self.intern::<true>(right, &mut visits, SHAPE_DEPTH)?,
        ];
        pair.sort_unstable();
        Some(pair)
    }
}

#[derive(Clone, Copy, Eq, Hash, Ord, PartialEq, PartialOrd)]
enum Head {
    Global(u32),
    Variable,
    Projection,
    Lambda(u64),
    Fix(u64),
}

impl Head {
    fn of(term: &Expr) -> Option<Self> {
        Self::from_term(term, false)
    }

    fn for_normalization(term: &Expr) -> Option<Self> {
        Self::from_term(term, true)
    }

    fn from_term(mut term: &Expr, normalization: bool) -> Option<Self> {
        for _ in 0..32 {
            match term {
                Expr::Apply(function, _) => term = function,
                Expr::Global(name, ..) => {
                    let id = name.strip_prefix("lean:")?.parse().ok()?;
                    return Some(Self::Global(id));
                }
                Expr::Var(_) => return Some(Self::Variable),
                Expr::LeanProject(..) => return Some(Self::Projection),
                Expr::Lambda(id, ..) if normalization => return Some(Self::Lambda(*id)),
                Expr::Fix(id, ..) if normalization => return Some(Self::Fix(*id)),
                _ => return None,
            }
        }
        None
    }
}

type ComparisonKey = (*const u8, [NodeId; 2]);

pub(super) struct Comparison {
    heads: [Head; 2],
    encoded: bool,
    nodes: Option<[NodeId; 2]>,
}

impl Comparison {
    pub(super) fn nodes(&self) -> Option<[NodeId; 2]> {
        self.nodes
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum NormalizationKey {
    JudgmentScope(*const u8, NodeId),
    LocalValues(u64, NodeId),
}

pub(super) struct Normalization {
    head: Head,
    encoded: bool,
    node: Option<NodeId>,
    lookup_only: bool,
}

impl Normalization {
    pub(super) fn node(&self) -> Option<NodeId> {
        self.node
    }

    pub(super) fn rejected_encoding(&self) -> bool {
        !self.lookup_only && self.encoded && self.node.is_none()
    }

    pub(super) fn missed_shape(&self) -> bool {
        self.lookup_only && self.encoded && self.node.is_none()
    }
}

struct Normalized {
    _scope: Option<Arc<u8>>,
    value: Expr,
    used_conversion: bool,
}

pub(super) struct ShapeConversions {
    terms: TermShapes,
    normalization_terms: Option<Box<TermShapes>>,
    proved: Recent<ComparisonKey, Arc<u8>>,
    observed_heads: HashSet<[Head; 2]>,
    normalized: Recent<NormalizationKey, Normalized>,
    normalization_heads: HashSet<Head>,
}

impl ShapeConversions {
    pub(super) fn new() -> Self {
        Self::with_node_limit(SHAPE_LIMIT)
    }

    pub(super) fn enable_lookup_only_normalization(&mut self) {
        // Stored normalization IDs belong to whichever arena was in use
        // when the result was admitted. Pick the arena before any admission.
        debug_assert!(self.normalized.entries.is_empty());
        self.normalization_terms = Some(Box::new(TermShapes::new(LOOKUP_ONLY_NORMALIZATION_SHAPE_LIMIT)));
    }

    #[cfg(test)]
    pub(super) fn lookup_only_normalization_enabled(&self) -> bool {
        self.normalization_terms.is_some()
    }

    fn normalization_shapes(&self) -> &TermShapes {
        self.normalization_terms.as_deref().unwrap_or(&self.terms)
    }

    pub(super) fn normalization_occupancy(&self) -> (usize, usize) {
        (self.normalization_shapes().nodes.len(), self.normalized.entries.len())
    }

    pub(super) fn normalization_shape_limit_reached(&self) -> bool {
        let shapes = self.normalization_shapes();
        shapes.nodes.len() == shapes.node_limit
    }

    pub(super) fn with_node_limit(node_limit: usize) -> Self {
        Self {
            terms: TermShapes::new(node_limit),
            normalization_terms: None,
            proved: Recent::new(COMPARISON_LIMIT),
            observed_heads: HashSet::new(),
            normalized: Recent::new(COMPARISON_LIMIT),
            normalization_heads: HashSet::new(),
        }
    }

    pub(super) fn prepare_whnf(&mut self, term: &Expr) -> Option<Normalization> {
        let head = Head::for_normalization(term)?;
        let encoded = self.normalization_heads.contains(&head);
        let node = if encoded {
            let mut visits = SHAPE_VISITS;
            if let Some(arena) = &mut self.normalization_terms {
                // Only a completed normalization is worth admitting here.
                arena.intern::<false>(term, &mut visits, SHAPE_DEPTH)
            } else {
                self.terms.intern::<true>(term, &mut visits, SHAPE_DEPTH)
            }
        } else {
            None
        };
        Some(Normalization {
            head,
            encoded,
            node,
            lookup_only: self.normalization_terms.is_some(),
        })
    }

    pub(super) fn normalized(
        &self,
        query: &Normalization,
        scope: Option<&Arc<u8>>,
        let_scope: u64,
    ) -> Option<(&Expr, bool)> {
        let node = query.node?;
        let saved = self
            .normalized
            .get(&NormalizationKey::LocalValues(let_scope, node))
            .or_else(|| {
                self.normalized
                    .get(&NormalizationKey::JudgmentScope(Arc::as_ptr(scope?), node))
            })?;
        Some((&saved.value, saved.used_conversion))
    }

    pub(super) fn remember_whnf(
        &mut self,
        query: Normalization,
        term: &Expr,
        scope: &mut Option<Arc<u8>>,
        let_scope: u64,
        value: Expr,
        used_conversion: bool,
    ) {
        if !query.encoded && self.normalization_heads.len() == COMPARISON_LIMIT {
            return;
        }
        let node = if query.node.is_some() || (query.encoded && !query.lookup_only) {
            query.node
        } else {
            let mut visits = SHAPE_VISITS;
            let arena = self.normalization_terms.as_deref_mut().unwrap_or(&mut self.terms);
            arena.intern::<true>(term, &mut visits, SHAPE_DEPTH)
        };
        if let Some(node) = node {
            let scope = scope.get_or_insert_with(|| Arc::new(0));
            self.normalization_heads.insert(query.head);
            // Exact syntax already identifies the free variables. If reduction
            // never consulted their types, only their local values affect it.
            let (key, owner) = if used_conversion {
                (
                    NormalizationKey::JudgmentScope(Arc::as_ptr(scope), node),
                    Some(scope.clone()),
                )
            } else {
                (NormalizationKey::LocalValues(let_scope, node), None)
            };
            self.normalized.remember(
                key,
                Normalized {
                    _scope: owner,
                    value,
                    used_conversion,
                },
            );
        }
    }

    // Only try encoding a pair before conversion after these heads have
    // already yielded a successful comparison worth remembering.
    pub(super) fn prepare(&mut self, left: &Expr, right: &Expr) -> Option<Comparison> {
        let mut heads = [Head::of(left)?, Head::of(right)?];
        heads.sort_unstable();
        let encoded = self.observed_heads.contains(&heads);
        let nodes = if encoded {
            self.terms.pair(left, right)
        } else {
            None
        };
        Some(Comparison {
            heads,
            encoded,
            nodes,
        })
    }

    pub(super) fn proved(
        &self,
        comparison: &Comparison,
        scope: Option<&Arc<u8>>,
        accept_identical: bool,
    ) -> bool {
        comparison.nodes.is_some_and(|nodes| {
            (accept_identical && nodes[0] == nodes[1])
                || scope
                    .is_some_and(|scope| self.proved.get(&(Arc::as_ptr(scope), nodes)).is_some())
        })
    }

    pub(super) fn remember(
        &mut self,
        comparison: Comparison,
        left: &Expr,
        right: &Expr,
        scope: &mut Option<Arc<u8>>,
    ) {
        if !comparison.encoded && self.observed_heads.len() == COMPARISON_LIMIT {
            return;
        }
        let nodes = if comparison.encoded {
            comparison.nodes
        } else {
            self.terms.pair(left, right)
        };
        if let Some(nodes) = nodes {
            let scope = scope.get_or_insert_with(|| Arc::new(0));
            self.observed_heads.insert(comparison.heads);
            self.proved
                .remember((Arc::as_ptr(scope), nodes), scope.clone());
        }
    }
}

pub(super) struct ShapeInferences {
    terms: TermShapes,
    admitted_heads: HashSet<Head>,
    inferred: Recent<(*const u8, NodeId), (Arc<u8>, Expr)>,
}

impl ShapeInferences {
    pub(super) fn new() -> Self {
        Self {
            terms: TermShapes::new(SHAPE_LIMIT),
            admitted_heads: HashSet::new(),
            inferred: Recent::new(COMPARISON_LIMIT),
        }
    }

    pub(super) fn inferred(&mut self, term: &Expr, scope: &Arc<u8>) -> Option<&Expr> {
        let head = Head::of(term)?;
        if !self.admitted_heads.contains(&head) {
            return None;
        }
        let mut visits = SHAPE_VISITS;
        let node = self.terms.intern::<false>(term, &mut visits, SHAPE_DEPTH)?;
        let (_, ty) = self.inferred.get(&(Arc::as_ptr(scope), node))?;
        Some(ty)
    }

    pub(super) fn remember(&mut self, term: &Expr, scope: &Arc<u8>, ty: &Expr) {
        let Some(head) = Head::of(term) else { return };
        if self.admitted_heads.len() == COMPARISON_LIMIT && !self.admitted_heads.contains(&head) {
            return;
        }
        let mut visits = SHAPE_VISITS;
        if let Some(node) = self.terms.intern::<true>(term, &mut visits, SHAPE_DEPTH) {
            self.admitted_heads.insert(head);
            // Exact syntax and the unchanged local context determine the type.
            // Retain the scope allocation for the lifetime of its key.
            self.inferred.remember((Arc::as_ptr(scope), node), (scope.clone(), ty.clone()));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lowering::proofs::kernel::apply;

    #[test]
    fn nested_binders_visit_identical_children_once() {
        let depth = 24;
        let mut shared = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        for id in 0..depth {
            shared = Arc::new(Expr::Pi(id as u64, shared.clone(), shared));
        }
        let mut shapes = TermShapes::new(depth + 2);
        let mut visits = depth + 1;
        let node = shapes.intern::<true>(&shared, &mut visits, SHAPE_DEPTH).unwrap();
        assert_eq!(visits, 0);
        assert_eq!(shapes.nodes.len(), depth + 1);

        let mut visits = depth + 1;
        assert_eq!(shapes.intern::<false>(&shared, &mut visits, SHAPE_DEPTH), Some(node));
        assert_eq!(visits, 0);

        let Expr::Pi(id, domain, body) = shared.as_ref() else { unreachable!() };
        let lambda = Expr::Lambda(*id, domain.clone(), body.clone());
        let mut visits = depth + 1;
        assert_ne!(shapes.intern::<true>(&lambda, &mut visits, SHAPE_DEPTH), Some(node));
        assert_eq!(visits, 0);
        assert_eq!(shapes.nodes.len(), depth + 2);
    }

    #[test]
    fn rebuilt_applications_reuse_a_conversion_only_in_the_same_scope() {
        let terms = || {
            (
                apply(Expr::Var(1), Expr::Var(2)),
                apply(Expr::Var(1), Expr::Var(3)),
            )
        };
        let (left, right) = terms();
        let mut cache = ShapeConversions::new();
        let comparison = cache.prepare(&left, &right).unwrap();
        let mut scope = None;
        cache.remember(comparison, &left, &right, &mut scope);

        let (rebuilt_left, rebuilt_right) = terms();
        let comparison = cache.prepare(&rebuilt_right, &rebuilt_left).unwrap();
        assert!(cache.proved(&comparison, scope.as_ref(), false));
        assert!(!cache.proved(&comparison, Some(&Arc::new(0)), false));

        let changed = apply(Expr::Var(1), Expr::Var(4));
        let comparison = cache.prepare(&rebuilt_right, &changed).unwrap();
        assert!(!cache.proved(&comparison, scope.as_ref(), false));
    }

    #[test]
    fn rebuilt_applications_reuse_inference_only_in_the_same_scope() {
        let term = || apply(Expr::Var(1), Expr::Var(2));
        let scope = Arc::new(0);
        let mut cache = ShapeInferences::new();
        cache.remember(&term(), &scope, &Expr::Var(3));

        assert!(matches!(cache.inferred(&term(), &scope), Some(Expr::Var(3))));
        assert!(cache.inferred(&term(), &Arc::new(0)).is_none());
        let changed = apply(Expr::Var(1), Expr::Var(3));
        assert!(cache.inferred(&changed, &scope).is_none());
    }

    #[test]
    fn rebuilt_lambda_and_fixpoint_applications_reuse_normalization_in_scope() {
        let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        let body = Arc::new(Expr::Var(19));
        let lambda = || {
            apply(
                Expr::Lambda(19, Arc::new(ty.as_ref().clone()), Arc::new(Expr::Var(19))),
                Expr::Var(23),
            )
        };
        let fixpoint = || apply(Expr::Fix(19, ty.clone(), body.clone()), Expr::Var(23));
        for input in [&lambda as &dyn Fn() -> Expr, &fixpoint] {
            let term = input();
            let mut cache = ShapeConversions::new();
            assert!(cache.prepare(&term, &term).is_none());
            let query = cache.prepare_whnf(&term).unwrap();
            let mut scope = None;
            cache.remember_whnf(query, &term, &mut scope, 4, Expr::Var(23), true);

            let rebuilt = input();
            let query = cache.prepare_whnf(&rebuilt).unwrap();
            assert!(matches!(
                cache.normalized(&query, scope.as_ref(), 4),
                Some((Expr::Var(23), true))
            ));
            assert!(cache.normalized(&query, Some(&Arc::new(0)), 4).is_none());
        }
    }

    #[test]
    fn dedicated_normalization_only_interns_admissions_and_reuses_exact_scope() {
        let mut cache = ShapeConversions::new();
        cache.enable_lookup_only_normalization();
        let mut scope = None;
        let initial = apply(Expr::Var(1), Expr::Var(2));
        let query = cache.prepare_whnf(&initial).unwrap();
        cache.remember_whnf(query, &initial, &mut scope, 4, Expr::Var(2), true);
        let initial_occupancy = cache.normalization_occupancy();

        let unseen = apply(Expr::Var(1), Expr::Global(
            "lean:3".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))),
            None,
        ));
        let query = cache.prepare_whnf(&unseen).unwrap();
        assert!(query.missed_shape());
        assert_eq!(cache.normalization_occupancy(), initial_occupancy);
        assert!(cache.normalization_shapes().term_payloads.is_empty());
        assert!(cache.terms.nodes.is_empty());

        cache.remember_whnf(query, &unseen, &mut scope, 4, Expr::Var(3), true);
        let query = cache.prepare_whnf(&unseen).unwrap();
        assert!(matches!(
            cache.normalized(&query, scope.as_ref(), 4),
            Some((Expr::Var(3), true)),
        ));
        assert!(cache.normalized(&query, Some(&Arc::new(0)), 4).is_none());
    }

    #[test]
    fn normalization_records_encoding_failure_after_a_head_was_seen() {
        let mut cache = ShapeConversions::with_node_limit(2);
        let initial = apply(Expr::Var(1), Expr::Var(1));
        let query = cache.prepare_whnf(&initial).unwrap();
        assert!(!query.rejected_encoding());
        let mut scope = None;
        cache.remember_whnf(query, &initial, &mut scope, 0, Expr::Var(1), false);
        assert_eq!(cache.normalization_occupancy(), (2, 1));
        assert!(cache.normalization_shape_limit_reached());

        let changed = apply(Expr::Var(1), Expr::Var(2));
        let query = cache.prepare_whnf(&changed).unwrap();
        assert!(query.rejected_encoding());
        assert!(cache.normalized(&query, scope.as_ref(), 0).is_none());
    }

    #[test]
    fn normalization_keeps_distinct_fixpoint_payloads() {
        let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
        let body = Arc::new(Expr::Var(19));
        let term = apply(Expr::Fix(19, ty.clone(), body.clone()), Expr::Var(23));
        let mut cache = ShapeConversions::new();
        let query = cache.prepare_whnf(&term).unwrap();
        let mut scope = None;
        cache.remember_whnf(query, &term, &mut scope, 4, Expr::Var(23), false);

        for (ty, body) in [
            (ty.clone(), Arc::new(Expr::Var(20))),
            (Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))), body),
        ] {
            let changed = apply(Expr::Fix(19, ty, body), Expr::Var(23));
            let query = cache.prepare_whnf(&changed).unwrap();
            assert!(cache.normalized(&query, scope.as_ref(), 4).is_none());
        }
    }

    #[test]
    fn rebuilt_normalizations_keep_the_original_scope_and_conversion_dependency() {
        let input = || apply(Expr::Var(1), Expr::Var(2));
        let term = input();
        let mut cache = ShapeConversions::new();
        let query = cache.prepare_whnf(&term).unwrap();
        let mut scope = None;
        cache.remember_whnf(query, &term, &mut scope, 4, Expr::Var(7), true);

        let rebuilt = input();
        let query = cache.prepare_whnf(&rebuilt).unwrap();
        assert!(matches!(
            cache.normalized(&query, scope.as_ref(), 4),
            Some((Expr::Var(7), true))
        ));
        assert!(cache.normalized(&query, Some(&Arc::new(0)), 4).is_none());
    }

    #[test]
    fn conversion_free_normalization_reuses_exact_syntax_only_with_the_same_local_values() {
        let input = || apply(Expr::Var(1), Expr::Var(2));
        let term = input();
        let mut cache = ShapeConversions::new();
        let query = cache.prepare_whnf(&term).unwrap();
        let mut scope = None;
        cache.remember_whnf(query, &term, &mut scope, 4, Expr::Var(7), false);

        let rebuilt = input();
        let query = cache.prepare_whnf(&rebuilt).unwrap();
        let other_scope = Arc::new(0);
        assert!(matches!(
            cache.normalized(&query, Some(&other_scope), 4),
            Some((Expr::Var(7), false))
        ));
        assert!(cache.normalized(&query, Some(&other_scope), 5).is_none());
        let changed = apply(Expr::Var(1), Expr::Var(3));
        let query = cache.prepare_whnf(&changed).unwrap();
        assert!(cache.normalized(&query, Some(&other_scope), 4).is_none());
    }

    #[test]
    fn nominally_identical_globals_keep_distinct_checked_payloads() {
        let symbol = |level| {
            Expr::Global(
                "lean:3".into(),
                vec![],
                Arc::new(Expr::Sort(Sort::Lean(Level::number(level)))),
                None,
            )
        };
        let mut terms = TermShapes::new(SHAPE_LIMIT);
        let pair = terms.pair(&symbol(0), &symbol(1)).unwrap();
        assert_ne!(pair[0], pair[1]);
    }
}
