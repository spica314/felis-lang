//! Scoped judgment keys, graph encoding and bounded cache searches.
use super::{
    Expr, JUDGMENT_KEY_VISITS, KernelContext, LARGE_JUDGMENT_KEY_VISITS, LeanJudgmentKeyStats,
    Level, Sort,
};
use std::{
    collections::{BTreeMap, BTreeSet, HashMap, VecDeque},
    sync::{Arc, Weak},
};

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
pub(super) struct LocalRenaming {
    indices: BTreeMap<u64, u64>,
    pub(super) original_ids: Vec<u64>,
}

impl LocalRenaming {
    pub(super) fn reference(&mut self, id: u64) -> u64 {
        *self.indices.entry(id).or_insert_with(|| {
            let index = self.original_ids.len() as u64;
            self.original_ids.push(id);
            index
        })
    }
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum ConversionSymbol {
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

    pub(super) fn new(name: &str) -> Self {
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
pub(super) enum CallNode {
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
pub(super) struct ClosedConversion {
    constant: (String, Vec<Level>),
    application: Vec<CallNode>,
}

impl ClosedConversion {
    pub(super) fn new(left: &Expr, right: &Expr) -> Option<Self> {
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
pub(super) struct LocalDependency<T> {
    pub(super) ty: T,
    pub(super) value: Option<T>,
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct ScopedConversion {
    let_scope: u64,
    terms: [Vec<CallNode>; 2],
    dependencies: BTreeMap<u64, LocalDependency<Vec<CallNode>>>,
}

impl ScopedConversion {
    pub(super) fn supported_roots(left: &Expr, right: &Expr) -> bool {
        matches!(
            (left, right),
            (Expr::Apply(..), Expr::Apply(..))
                | (Expr::Lambda(..), Expr::Lambda(..))
                | (Expr::Pi(..), Expr::Pi(..))
        )
    }

    pub(super) fn new(left: &Expr, right: &Expr, context: &KernelContext) -> Option<Self> {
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
pub(super) struct ScopedJudgment {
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
    pub(super) fn new(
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

    pub(super) fn encode(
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
pub(super) enum JudgmentKind {
    Conversion,
    Checking,
}

pub(super) struct JudgmentScan {
    pub(super) remaining: usize,
    operand_visits: usize,
    reached_local_types: bool,
    reused_exhaustions: usize,
    skipped_visits: usize,
}

impl JudgmentScan {
    pub(super) fn new(remaining: usize) -> Self {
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
pub(super) struct ExhaustedScans {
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

pub(super) struct JudgmentKeySearch {
    pub(super) visit_limit: usize,
    pub(super) failed_at_limit: Option<usize>,
    pub(super) activity: Option<Box<[LeanJudgmentKeyStats; 2]>>,
    exhausted: ExhaustedScans,
}

impl JudgmentKeySearch {
    pub(super) fn new() -> Self {
        Self {
            exhausted: ExhaustedScans::default(),
            visit_limit: JUDGMENT_KEY_VISITS,
            failed_at_limit: None,
            activity: None,
        }
    }

    pub(super) fn find(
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
    pub(super) fn matches_conversion(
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

    pub(super) fn activity_mut(&mut self, kind: JudgmentKind) -> Option<&mut LeanJudgmentKeyStats> {
        self.activity
            .as_mut()
            .map(|stats| &mut stats[kind as usize])
    }

    pub(super) fn record_hit(&mut self, kind: JudgmentKind) {
        if let Some(activity) = self.activity_mut(kind) {
            activity.hits += 1;
        }
    }
}

// Equal scoped keys have the same operand syntax after erasing binder IDs
// and expanding shared nodes. This bounded sample ignores both properties.
// A matching signature still requires the full scoped key to match.
pub(super) fn judgment_signature(left: &Expr, right: &Expr) -> u64 {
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

#[cfg(test)]
mod tests;
