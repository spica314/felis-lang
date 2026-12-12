//! A canonical expression is syntax and its ordered imports. Binding an
//! import at an edge only changes the edge, so a shared child is indexed once.
use super::{
    CallNode, Expr, JudgmentKind, KernelContext, Level, LocalDependency, LocalRenaming,
    QuotientElimination, Sort, is_small_closed_term,
};
use std::{
    cell::Cell,
    collections::{HashMap, HashSet, VecDeque},
    sync::{Arc, Weak},
};

type NodeId = u32;

pub(super) struct Scan {
    pub(super) remaining: usize,
    pub(super) operand_visits: usize,
    pub(super) reached_local_types: bool,
    pub(super) hits: usize,
    pub(super) binder_hits: usize,
    pub(super) dependency_hits: usize,
    pub(super) rejection: Option<Rejection>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Rejection {
    Visits,
    Depth,
    Fixpoint,
    Elimination,
    OtherSyntax,
    Imports,
    ShapeNodes,
    ShapeSlots,
    FixpointShapes,
    QuotientTypes,
    LocalDependencyGraphs,
    LocalDependencySlots,
    MissingLocal,
}

impl Scan {
    pub(super) fn new(remaining: usize) -> Self {
        Self {
            remaining,
            operand_visits: 0,
            reached_local_types: false,
            hits: 0,
            binder_hits: 0,
            dependency_hits: 0,
            rejection: None,
        }
    }

    fn reject<T>(&mut self, reason: Rejection) -> Option<T> {
        self.rejection = Some(reason);
        None
    }
}

#[derive(Clone, Copy, Hash, PartialEq, Eq)]
enum Slot {
    Local(u32),
    Bound,
}

#[derive(Hash, PartialEq, Eq)]
struct Edge {
    node: NodeId,
    imports: Vec<Slot>,
}

impl Edge {
    fn remap(shape: &Shape, binder: Option<u64>, renaming: &mut LocalRenaming) -> Self {
        let imports = shape
            .imports
            .iter()
            .map(|&id| {
                if Some(id) == binder {
                    Slot::Bound
                } else {
                    Slot::Local(renaming.reference(id) as u32)
                }
            })
            .collect();
        Self { node: shape.node, imports }
    }
}

#[derive(Clone, Copy, Hash, PartialEq, Eq)]
struct FixPayload {
    binder: u64,
    ty: *const Expr,
    body: *const Expr,
}

#[derive(Clone, Copy, Hash, PartialEq, Eq)]
struct BinderShapeKey {
    is_pi: bool,
    binder: u64,
    children: [*const Expr; 2],
}

#[derive(Hash, PartialEq, Eq)]
enum NodeKind {
    Syntax(CallNode),
    OrderedApply([NodeId; 2], [u8; 2]),
    // The first child determines the first imports in order. Only the
    // mapping of the second child is stored explicitly in Node::children.
    MappedApply(NodeId, u8),
    MappedBinder { is_pi: bool, domain: NodeId, imports: u8 },
    OrderedBinder {
        is_pi: bool,
        children: [NodeId; 2],
        counts: [u8; 2],
        bound: Option<u8>,
    },
    FixPayload(FixPayload),
    Quotient(QuotientElimination, Arc<str>, Vec<Level>, *const Expr),
}

#[derive(Hash, PartialEq, Eq)]
struct Node {
    kind: NodeKind,
    children: Vec<Edge>,
}

#[derive(Clone)]
struct Shape {
    node: NodeId,
    imports: Arc<[u64]>,
}

fn small_fix_imports(term: &Expr) -> Option<Arc<[u64]>> {
    fn collect(
        term: &Expr,
        bound: &mut Vec<u64>,
        imports: &mut Vec<u64>,
        remaining: &mut usize,
    ) -> Option<()> {
        *remaining = remaining.checked_sub(1)?;
        match term {
            Expr::Var(id) => {
                if !bound.contains(id) && !imports.contains(id) {
                    if imports.len() == 64 {
                        return None;
                    }
                    imports.push(*id);
                }
            }
            Expr::Apply(function, argument) => {
                collect(function, bound, imports, remaining)?;
                collect(argument, bound, imports, remaining)?;
            }
            Expr::Pi(id, ty, body) | Expr::Lambda(id, ty, body) => {
                collect(ty, bound, imports, remaining)?;
                bound.push(*id);
                collect(body, bound, imports, remaining)?;
                bound.pop();
            }
            Expr::Fix(id, ty, body) => {
                collect(ty, bound, imports, remaining)?;
                bound.push(*id);
                collect(body, bound, imports, remaining)?;
                bound.pop();
            }
            Expr::Let(id, ty, value, body) => {
                collect(ty, bound, imports, remaining)?;
                collect(value, bound, imports, remaining)?;
                bound.push(*id);
                collect(body, bound, imports, remaining)?;
                bound.pop();
            }
            Expr::Eliminate(elimination) => {
                for argument in elimination.terms() {
                    collect(argument, bound, imports, remaining)?;
                }
            }
            Expr::LeanProject(major, ..) | Expr::Project(major, ..) => {
                collect(major, bound, imports, remaining)?;
            }
            Expr::Global(..)
            | Expr::Sort(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(..) => {}
            _ => return None,
        }
        Some(())
    }
    let mut imports = Vec::new();
    collect(term, &mut Vec::new(), &mut imports, &mut 2048)?;
    Some(imports.into())
}

#[derive(Default)]
struct Shapes {
    nodes: HashMap<Node, NodeId>,
    node_limit: Option<usize>,
    rejected_nodes: usize,
    recover_node_limit: bool,
    slots: usize,
    larger_slot_limit: usize,
    rejected_slots: usize,
    // An entry belongs to the immutable pair of child allocations even
    // if a reduction clones their application root.
    applications: HashMap<[*const Expr; 2], ([Weak<Expr>; 2], Shape)>,
    attempts_until_reclaim: usize,
    wide_application_memo: bool,
    grow_application_memo: bool,
    application_memo_sweeps: usize,
    application_memo_peak: usize,
    binders: HashMap<BinderShapeKey, ([Weak<Expr>; 2], Shape)>,
    fixes: HashMap<FixPayload, ([Weak<Expr>; 2], Option<Shape>)>,
    quotient_types: Option<HashMap<*const Expr, (Weak<Expr>, bool)>>,
}

impl Shapes {
    const NODE_LIMIT: usize = 262_144;
    const RETRY_NODE_LIMIT: usize = 4 * Self::NODE_LIMIT;
    const SLOT_LIMIT: usize = 1_048_576;
    const RETRY_SLOT_LIMIT: usize = 8 * Self::SLOT_LIMIT;
    const RETRY_MIN_SLOT_REJECTIONS: usize = 1024;
    const RETRY_MIN_NODE_REJECTIONS: usize = 1024;
    const APPLICATION_GROWTH_SWEEPS: usize = 16;
    const BINDER_LIMIT: usize = 65_536;
    const MIN_BINDER_VISITS: usize = 8;

    fn intern(&mut self, term: &Expr, scan: &mut Scan, depth: usize) -> Option<Shape> {
        let Some(remaining) = scan.remaining.checked_sub(1) else {
            return scan.reject(Rejection::Visits);
        };
        scan.remaining = remaining;
        let Some(depth) = depth.checked_sub(1) else {
            return scan.reject(Rejection::Depth);
        };
        if let Expr::Fix(binder, ty, body) = term {
            return self.intern_fix(term, *binder, ty, body, scan);
        }
        if let Expr::LeanQuotElim(kind, constructor, levels, ty) = term {
            return self.intern_quotient(*kind, constructor, levels, ty, scan);
        }

        if let Expr::Apply(function, argument) = term {
            return self.intern_application([function, argument], scan, depth);
        }

        if let Expr::Pi(id, domain, body) | Expr::Lambda(id, domain, body) = term {
            return self.intern_ordered_binder(
                BinderShapeKey {
                    is_pi: matches!(term, Expr::Pi(..)),
                    binder: *id,
                    children: [Arc::as_ptr(domain), Arc::as_ptr(body)],
                },
                [domain, body],
                scan,
                depth,
            );
        }

        let mut children = Vec::new();
        // Enumerate free variables in first-use order across the children.
        // For the body of a binder, resolve that binder locally at the edge.
        let mut renaming = LocalRenaming::default();
        let mut child = |expr, binder| -> Option<()> {
            let shape = self.intern(expr, scan, depth)?;
            children.push(Edge::remap(&shape, binder, &mut renaming));
            Some(())
        };
        let kind = match term {
            Expr::Let(id, ty, value, body) => {
                child(ty, None)?;
                child(value, None)?;
                child(body, Some(*id))?;
                CallNode::Let
            }
            Expr::LeanProject(receiver, field, info) => {
                child(receiver, None)?;
                CallNode::Projection(super::ConversionSymbol::new(&info.family), *field)
            }
            Expr::Global(name, levels, ..) => {
                CallNode::Global(super::ConversionSymbol::new(name), levels.clone())
            }
            Expr::Var(id) => CallNode::Local(renaming.reference(*id)),
            Expr::LeanNat(digits, _) => CallNode::Natural(digits.clone()),
            Expr::Sort(Sort::Lean(level)) => CallNode::Sort(level.clone()),
            Expr::Eliminate(..) => return scan.reject(Rejection::Elimination),
            _ => return scan.reject(Rejection::OtherSyntax),
        };
        if renaming.original_ids.len() > 64 {
            return scan.reject(Rejection::Imports);
        }
        let node = Node {
            kind: NodeKind::Syntax(kind),
            children,
        };
        let id = self.intern_node(node, scan)?;
        let shape = Shape {
            node: id,
            imports: renaming.original_ids.into(),
        };
        Some(shape)
    }

    fn intern_ordered_binder(
        &mut self,
        key: BinderShapeKey,
        children: [&Arc<Expr>; 2],
        scan: &mut Scan,
        depth: usize,
    ) -> Option<Shape> {
        if let Some((_, shape)) = self.binders.get(&key) {
            scan.binder_hits += 1;
            return Some(shape.clone());
        }
        let before = scan.remaining;
        let domain = self.intern(children[0], scan, depth)?;
        let body = self.intern(children[1], scan, depth)?;
        let bound = body.imports.iter().position(|&id| id == key.binder);
        let free_body = || body.imports.iter().copied().filter(|&id| id != key.binder);
        let counts = [domain.imports.len(), body.imports.len() - usize::from(bound.is_some())];
        let ordered = free_body().zip(domain.imports.iter().copied()).all(|(a, b)| a == b);
        let (node, imports) = if ordered {
            // Both free import lists are prefixes of the parent list. The
            // position of the body's bound import completes the edge map.
            let imports = if counts[0] >= counts[1] {
                domain.imports.clone()
            } else if bound.is_none() {
                body.imports.clone()
            } else {
                free_body().collect::<Vec<_>>().into()
            };
            let kind = NodeKind::OrderedBinder {
                is_pi: key.is_pi,
                children: [domain.node, body.node],
                counts: counts.map(|n| n as u8),
                bound: bound.map(|i| i as u8),
            };
            (Node { kind, children: Vec::new() }, imports)
        } else {
            let mut renaming = LocalRenaming::default();
            for &id in &*domain.imports {
                renaming.reference(id);
            }
            let children = vec![Edge::remap(&body, Some(key.binder), &mut renaming)];
            if renaming.original_ids.len() > 64 {
                return scan.reject(Rejection::Imports);
            }
            let kind = NodeKind::MappedBinder {
                is_pi: key.is_pi,
                domain: domain.node,
                imports: domain.imports.len() as u8,
            };
            (Node { kind, children }, renaming.original_ids.into())
        };
        let shape = Shape { node: self.intern_node(node, scan)?, imports };
        if before - scan.remaining >= Self::MIN_BINDER_VISITS
            && self.binders.len() < Self::BINDER_LIMIT
        {
            // Weak owners keep the child addresses unique without retaining terms.
            self.binders.insert(key, (children.map(Arc::downgrade), shape.clone()));
        }
        Some(shape)
    }

    fn intern_application(
        &mut self,
        children: [&Arc<Expr>; 2],
        scan: &mut Scan,
        depth: usize,
    ) -> Option<Shape> {
        let key = children.map(Arc::as_ptr);
        if let Some((_, shape)) = self.applications.get(&key) {
            scan.hits += 1;
            return Some(shape.clone());
        }

        let left = self.intern(children[0], scan, depth)?;
        let right = self.intern(children[1], scan, depth)?;
        let ordered_imports = if left.imports.starts_with(&right.imports) {
            Some(&left.imports)
        } else if right.imports.starts_with(&left.imports) {
            Some(&right.imports)
        } else {
            None
        };
        let (node, imports) = if let Some(imports) = ordered_imports {
            // Each child uses a prefix of these imports in the same order.
            // The child shapes have at most 64 imports each.
            let node = Node {
                kind: NodeKind::OrderedApply(
                    [left.node, right.node],
                    [left.imports.len() as u8, right.imports.len() as u8],
                ),
                children: Vec::new(),
            };
            (node, imports.clone())
        } else {
            let mut renaming = LocalRenaming::default();
            for &id in &*left.imports {
                renaming.reference(id);
            }
            let edges = vec![Edge::remap(&right, None, &mut renaming)];
            if renaming.original_ids.len() > 64 {
                return scan.reject(Rejection::Imports);
            }
            let node = Node {
                kind: NodeKind::MappedApply(left.node, left.imports.len() as u8),
                children: edges,
            };
            (node, renaming.original_ids.into())
        };
        let shape = Shape { node: self.intern_node(node, scan)?, imports };
        self.remember_application(key, children, &shape);
        Some(shape)
    }

    fn intern_node(&mut self, node: Node, scan: &mut Scan) -> Option<NodeId> {
        if let Some(&id) = self.nodes.get(&node) {
            return Some(id);
        }
        let index = self.nodes.len();
        if !self.has_node_room() {
            return scan.reject(Rejection::ShapeNodes);
        }
        // Only explicit import maps occupy retained slots. Compact nodes
        // with inline import counts are still subject to the node limit.
        let slot_count = node.children.iter().map(|edge| edge.imports.len()).sum::<usize>();
        if self.slots + slot_count > self.slot_limit() {
            self.rejected_slots = self.rejected_slots.saturating_add(1);
            return scan.reject(Rejection::ShapeSlots);
        }
        self.slots += slot_count;
        self.nodes.insert(node, index as NodeId);
        Some(index as NodeId)
    }

    fn node_limit(&self) -> usize {
        self.node_limit.unwrap_or(Self::NODE_LIMIT)
    }

    fn has_node_room(&mut self) -> bool {
        if self.nodes.len() < self.node_limit() {
            return true;
        }
        self.rejected_nodes = self.rejected_nodes.saturating_add(1);
        if self.recover_node_limit && self.rejected_nodes >= Self::RETRY_MIN_NODE_REJECTIONS {
            self.node_limit = Some(Self::RETRY_NODE_LIMIT);
            self.recover_node_limit = false;
            return true;
        }
        false
    }

    fn slot_limit(&self) -> usize {
        Self::SLOT_LIMIT.max(self.larger_slot_limit)
    }

    fn intern_quotient(
        &mut self,
        kind: QuotientElimination,
        constructor: &Arc<str>,
        levels: &[Level],
        ty: &Arc<Expr>,
        scan: &mut Scan,
    ) -> Option<Shape> {
        const TYPE_LIMIT: usize = 4096;
        let Some(types) = &mut self.quotient_types else {
            return scan.reject(Rejection::OtherSyntax);
        };
        let key = Arc::as_ptr(ty);
        let closed = if let Some((_, closed)) = types.get(&key) {
            *closed
        } else {
            if types.len() == TYPE_LIMIT {
                return scan.reject(Rejection::QuotientTypes);
            }
            let closed = is_small_closed_term(ty);
            // Keep the address unique for as long as any node key uses it.
            types.insert(key, (Arc::downgrade(ty), closed));
            closed
        };
        if !closed {
            return scan.reject(Rejection::OtherSyntax);
        }
        let node = self.intern_node(
            Node {
                kind: NodeKind::Quotient(kind, constructor.clone(), levels.to_vec(), key),
                children: Vec::new(),
            },
            scan,
        )?;
        Some(Shape { node, imports: Arc::from([]) })
    }

    fn intern_fix(
        &mut self,
        term: &Expr,
        binder: u64,
        ty: &Arc<Expr>,
        body: &Arc<Expr>,
        scan: &mut Scan,
    ) -> Option<Shape> {
        const FIX_LIMIT: usize = 4096;
        let key = FixPayload {
            binder,
            ty: Arc::as_ptr(ty),
            body: Arc::as_ptr(body),
        };
        if let Some((_, shape)) = self.fixes.get(&key) {
            return shape.clone().or_else(|| scan.reject(Rejection::Fixpoint));
        }
        if self.fixes.len() == FIX_LIMIT {
            return scan.reject(Rejection::FixpointShapes);
        }
        if !self.has_node_room() {
            return scan.reject(Rejection::ShapeNodes);
        }

        // Identity describes the immutable payload. The judgment also
        // records each imported binding and its transitive dependencies.
        // The recursion binder scopes over the body alone.
        let imports = if is_small_closed_term(term) {
            Some(Arc::from([]))
        } else {
            small_fix_imports(term)
        };
        let shape = if let Some(imports) = imports {
            let node = self.nodes.len() as NodeId;
            self.nodes.insert(
                Node {
                    kind: NodeKind::FixPayload(key),
                    children: Vec::new(),
                },
                node,
            );
            Some(Shape { node, imports })
        } else {
            None
        };
        // Keep the allocation identity valid even when a payload dies.
        self.fixes.insert(
            key,
            ([Arc::downgrade(ty), Arc::downgrade(body)], shape.clone()),
        );
        shape.or_else(|| scan.reject(Rejection::Fixpoint))
    }

    fn application_limit(&self) -> usize {
        if self.wide_application_memo {
            Self::RETRY_NODE_LIMIT
        } else {
            Self::NODE_LIMIT
        }
    }

    fn remember_application(
        &mut self,
        key: [*const Expr; 2],
        children: [&Arc<Expr>; 2],
        shape: &Shape,
    ) {
        let mut limit = self.application_limit();
        if self.applications.len() == limit {
            limit = self.make_room_for_application(limit);
        }
        if self.applications.len() < limit {
            self.applications
                .insert(key, (children.map(Arc::downgrade), shape.clone()));
        }
    }

    fn make_room_for_application(&mut self, limit: usize) -> usize {
        if self.grow_application_memo
            && !self.wide_application_memo
            && self.application_memo_sweeps >= Self::APPLICATION_GROWTH_SWEEPS
        {
            self.wide_application_memo = true;
            return self.application_limit();
        }
        if self.attempts_until_reclaim == 0 {
            // A dead child means this pair cannot match another lookup.
            // Retained canonical nodes and their IDs are independent.
            self.applications.retain(|_, (children, _)| {
                children.iter().all(|child| child.strong_count() != 0)
            });
            // Amortize a sweep over the next attempts to fill this memo.
            self.attempts_until_reclaim = limit / 4;
            self.application_memo_sweeps = self.application_memo_sweeps.saturating_add(1);
            self.application_memo_peak = self.application_memo_peak.max(limit);
        }
        self.attempts_until_reclaim -= 1;
        limit
    }
}

#[derive(Hash, PartialEq, Eq)]
pub(super) struct Judgment {
    let_scope: u64,
    terms: [Edge; 2],
    local_dependencies: u32,
}

type ScopeIdentity = (*const u8, u64);

struct ScopedDependencies {
    // The weak reference keeps the address unique even after the scope is dead.
    _scope: Weak<u8>,
    by_imports: HashMap<Vec<u64>, u32>,
}

#[derive(Default)]
struct LocalDependencies {
    graphs: HashMap<Vec<LocalDependency<Edge>>, u32>,
    slots: Vec<usize>,
    total_slots: usize,
    scopes: HashMap<ScopeIdentity, ScopedDependencies>,
    scoped_entries: usize,
    scoped_slots: usize,
}

impl LocalDependencies {
    const ENTRY_LIMIT: usize = 65_536;
    const SLOT_LIMIT: usize = 8_388_608;

    fn graph(&self, scope: ScopeIdentity, imports: &[u64]) -> Option<u32> {
        self.scopes.get(&scope)?.by_imports.get(imports).copied()
    }

    fn intern(&mut self, graph: Vec<LocalDependency<Edge>>) -> Result<u32, Rejection> {
        if let Some(&id) = self.graphs.get(&graph) {
            return Ok(id);
        }
        let slots = graph
            .iter()
            .flat_map(|dependency| std::iter::once(&dependency.ty).chain(&dependency.value))
            .map(|edge| 1 + edge.imports.len())
            .sum::<usize>();
        if self.graphs.len() == Self::ENTRY_LIMIT {
            return Err(Rejection::LocalDependencyGraphs);
        }
        if self.total_slots + slots > Self::SLOT_LIMIT {
            return Err(Rejection::LocalDependencySlots);
        }
        let id = self.slots.len() as u32;
        self.graphs.insert(graph, id);
        self.slots.push(slots);
        self.total_slots += slots;
        Ok(id)
    }

    fn remember(&mut self, scope: &Arc<u8>, let_scope: u64, imports: Vec<u64>, graph: u32) {
        let slots = imports.len();
        if self.scoped_entries == Self::ENTRY_LIMIT || self.scoped_slots + slots > Self::SLOT_LIMIT
        {
            return;
        }
        let entry = self
            .scopes
            .entry((Arc::as_ptr(scope), let_scope))
            .or_insert_with(|| ScopedDependencies {
                _scope: Arc::downgrade(scope),
                by_imports: HashMap::new(),
            });
        if entry.by_imports.insert(imports, graph).is_none() {
            self.scoped_entries += 1;
            self.scoped_slots += slots;
        }
    }
}

struct JudgmentOrigin {
    bindings: usize,
    scope: Option<Weak<u8>>,
}

impl JudgmentOrigin {
    fn new(context: &KernelContext) -> Self {
        Self {
            bindings: context.len(),
            scope: context.judgment_scope.as_ref().map(Arc::downgrade),
        }
    }

    fn differs_from(&self, context: &KernelContext) -> bool {
        self.bindings != context.len()
            || self
                .scope
                .as_ref()
                .zip(context.judgment_scope.as_ref())
                .is_some_and(|(old, current)| old.as_ptr() != Arc::as_ptr(current))
    }
}

#[derive(Default)]
struct Memo {
    proved: HashMap<Judgment, Option<JudgmentOrigin>>,
    signatures: HashSet<u64>,
    slots: usize,
}

struct RecentJudgment {
    signature: u64,
    slots: usize,
    origin: Option<JudgmentOrigin>,
}

#[derive(Default)]
struct RecentChecking {
    entries: HashMap<Arc<Judgment>, RecentJudgment>,
    signatures: HashMap<u64, usize>,
    order: VecDeque<Arc<Judgment>>,
    slots: usize,
    hits: Cell<usize>,
    evictions: usize,
}

impl RecentChecking {
    const MAX_ENTRIES: usize = 16_384;
    const MAX_SLOTS: usize = Self::MAX_ENTRIES * 128;

    fn remember(
        &mut self,
        signature: u64,
        judgment: Judgment,
        slots: usize,
        origin: Option<&KernelContext>,
    ) -> bool {
        if slots > Self::MAX_SLOTS || self.entries.contains_key(&judgment) {
            return false;
        }
        while self.entries.len() == Self::MAX_ENTRIES || self.slots + slots > Self::MAX_SLOTS {
            let oldest = self.order.pop_front().expect("full recent checking memo");
            let saved = self.entries.remove(oldest.as_ref()).expect("recent checking entry");
            let count = self.signatures.get_mut(&saved.signature).expect("recent signature");
            *count -= 1;
            if *count == 0 {
                self.signatures.remove(&saved.signature);
            }
            self.slots -= saved.slots;
            self.evictions = self.evictions.saturating_add(1);
        }
        let judgment = Arc::new(judgment);
        self.order.push_back(judgment.clone());
        self.entries.insert(
            judgment,
            RecentJudgment {
                signature,
                slots,
                origin: origin.map(JudgmentOrigin::new),
            },
        );
        *self.signatures.entry(signature).or_default() += 1;
        self.slots += slots;
        true
    }

    fn lookup(&self, judgment: &Judgment) -> Option<&Option<JudgmentOrigin>> {
        let entry = self.entries.get(judgment)?;
        self.hits.set(self.hits.get().saturating_add(1));
        Some(&entry.origin)
    }
}

#[derive(Default)]
pub(super) struct CanonicalJudgments {
    shapes: Shapes,
    local_dependencies: LocalDependencies,
    memos: [Memo; 2],
    recent_checking: Option<RecentChecking>,
    wider_memos: bool,
    wider_conversion_memo: bool,
    wider_checking_memo: bool,
}

impl CanonicalJudgments {
    pub(super) fn wider_memos() -> Self {
        Self {
            wider_memos: true,
            ..Self::default()
        }
    }

    pub(super) fn enable_application_memo_growth(&mut self) {
        self.shapes.grow_application_memo = true;
    }

    pub(super) fn widen_application_memo(&mut self) {
        self.shapes.wide_application_memo = true;
    }

    pub(super) fn application_memo_stats(&self) -> (usize, usize, usize) {
        (
            self.shapes.application_memo_peak.max(self.shapes.applications.len()),
            self.shapes.application_limit(),
            self.shapes.application_memo_sweeps,
        )
    }

    pub(super) fn widen_conversion_memo(&mut self) {
        self.wider_conversion_memo = true;
    }

    pub(super) fn widen_checking_memo(&mut self) {
        self.wider_checking_memo = true;
    }

    pub(super) fn enable_recent_checking(&mut self) {
        self.recent_checking = Some(RecentChecking::default());
    }

    pub(super) fn exhausted_shape_slots(&self) -> bool {
        self.shapes.rejected_slots >= Shapes::RETRY_MIN_SLOT_REJECTIONS
    }

    pub(super) fn enable_shape_node_recovery(&mut self) {
        self.shapes.recover_node_limit = true;
    }

    pub(super) fn widen_shape_slots(&mut self) {
        self.shapes.larger_slot_limit = Shapes::RETRY_SLOT_LIMIT;
    }

    pub(super) fn enable_quotient_shapes(&mut self) {
        self.shapes.quotient_types = Some(HashMap::new());
    }

    pub(super) fn recent_checking_stats(&self) -> Option<(usize, usize, usize)> {
        self.recent_checking
            .as_ref()
            .map(|memo| (memo.entries.len(), memo.hits.get(), memo.evictions))
    }

    pub(super) fn observed(&self, kind: JudgmentKind, signature: u64) -> bool {
        self.memos[kind as usize].signatures.contains(&signature)
            || (matches!(kind, JudgmentKind::Checking)
                && self
                    .recent_checking
                    .as_ref()
                    .is_some_and(|memo| memo.signatures.contains_key(&signature)))
    }

    pub(super) fn shape_nodes(&self) -> (usize, usize) {
        (self.shapes.nodes.len(), self.shapes.node_limit())
    }

    pub(super) fn shape_slots(&self) -> (usize, usize) {
        (self.shapes.slots, self.shapes.slot_limit())
    }

    pub(super) fn encode(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
        scan: &mut Scan,
    ) -> Option<Judgment> {
        self.encode_inner(left, right, context, scan, None)
    }

    pub(super) fn encode_with_imports(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
        scan: &mut Scan,
        imports: &mut Vec<u64>,
    ) -> Option<Judgment> {
        self.encode_inner(left, right, context, scan, Some(imports))
    }

    fn encode_inner(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
        scan: &mut Scan,
        imports_out: Option<&mut Vec<u64>>,
    ) -> Option<Judgment> {
        let mut renaming = LocalRenaming::default();
        let initial = scan.remaining;
        let mut build = |term: &Expr, renaming: &mut LocalRenaming, scan: &mut Scan| {
            let shape = self.shapes.intern(term, scan, 512)?;
            let imports = shape
                .imports
                .iter()
                .map(|&id| Slot::Local(renaming.reference(id) as u32))
                .collect();
            Some(Edge {
                node: shape.node,
                imports,
            })
        };
        let terms = (|| {
            Some([
                build(left, &mut renaming, scan)?,
                build(right, &mut renaming, scan)?,
            ])
        })();
        scan.operand_visits = initial - scan.remaining;
        let terms = terms?;
        if let Some(imports) = imports_out {
            imports.extend_from_slice(&renaming.original_ids);
        }
        scan.reached_local_types = true;
        // This lookup depends on the starting imports. The graph also includes
        // the variables discovered while visiting their types and local values.
        let scope = context.judgment_scope.as_ref();
        if let Some(id) = scope.and_then(|scope| {
            self.local_dependencies.graph(
                (Arc::as_ptr(scope), context.let_scope),
                &renaming.original_ids,
            )
        }) {
            scan.dependency_hits += 1;
            return Some(Judgment {
                let_scope: context.let_scope,
                terms,
                local_dependencies: id,
            });
        }
        let imports = scope.map(|_| renaming.original_ids.clone());
        let mut local_dependencies = Vec::new();
        while let Some(&id) = renaming.original_ids.get(local_dependencies.len()) {
            let Some(ty) = context.get(&id) else {
                return scan.reject(Rejection::MissingLocal);
            };
            let ty = build(ty, &mut renaming, scan)?;
            let value = match context.local_definitions.get(&id) {
                Some(value) => Some(build(value, &mut renaming, scan)?),
                None => None,
            };
            local_dependencies.push(LocalDependency { ty, value });
        }
        let local_dependencies = match self.local_dependencies.intern(local_dependencies) {
            Ok(graph) => graph,
            Err(reason) => return scan.reject(reason),
        };
        if let Some((scope, imports)) = scope.zip(imports) {
            self.local_dependencies
                .remember(scope, context.let_scope, imports, local_dependencies);
        }
        Some(Judgment {
            let_scope: context.let_scope,
            terms,
            local_dependencies,
        })
    }

    /// A hit reports whether the original scope was observably different.
    pub(super) fn reuse(
        &self,
        kind: JudgmentKind,
        judgment: &Judgment,
        context: &KernelContext,
    ) -> Option<bool> {
        let origin = self.memos[kind as usize].proved.get(judgment).or_else(|| {
            if matches!(kind, JudgmentKind::Checking) {
                self.recent_checking.as_ref()?.lookup(judgment)
            } else {
                None
            }
        });
        origin.map(|origin| {
            origin
                .as_ref()
                .is_some_and(|origin| origin.differs_from(context))
        })
    }

    pub(super) fn judgment_count(&self, kind: JudgmentKind) -> usize {
        self.memos[kind as usize].proved.len()
    }

    fn slot_limit(&self, kind: JudgmentKind) -> usize {
        let basic = match kind {
            JudgmentKind::Conversion => 2_097_152,
            JudgmentKind::Checking => 1_048_576,
        };
        basic * self.memo_scale(kind)
    }

    pub(super) fn entry_limit(&self, kind: JudgmentKind) -> usize {
        8192 * self.memo_scale(kind)
    }

    fn memo_scale(&self, kind: JudgmentKind) -> usize {
        let base = if self.wider_memos { 8 } else { 1 };
        let recovery = match kind {
            JudgmentKind::Conversion if self.wider_conversion_memo => 8,
            JudgmentKind::Checking if self.wider_checking_memo => 4,
            _ => 1,
        };
        base * recovery
    }

    pub(super) fn has_room(&self, kind: JudgmentKind) -> bool {
        let memo = &self.memos[kind as usize];
        memo.proved.len() < self.entry_limit(kind) && memo.slots < self.slot_limit(kind)
    }

    pub(super) fn can_remember(&self, kind: JudgmentKind) -> bool {
        self.has_room(kind)
            || (matches!(kind, JudgmentKind::Checking) && self.recent_checking.is_some())
    }

    pub(super) fn remember(
        &mut self,
        kind: JudgmentKind,
        signature: u64,
        judgment: Judgment,
        origin: Option<&KernelContext>,
    ) -> bool {
        let slots = judgment
            .terms
            .iter()
            .map(|e| 1 + e.imports.len())
            .sum::<usize>()
            + self.local_dependencies.slots[judgment.local_dependencies as usize];
        let limit = self.slot_limit(kind);
        if !self.has_room(kind) || self.memos[kind as usize].slots + slots > limit {
            if matches!(kind, JudgmentKind::Checking)
                && let Some(recent) = &mut self.recent_checking
            {
                return recent.remember(signature, judgment, slots, origin);
            }
            return false;
        }
        let memo = &mut self.memos[kind as usize];
        if let std::collections::hash_map::Entry::Vacant(entry) = memo.proved.entry(judgment)
        {
            entry.insert(origin.map(JudgmentOrigin::new));
            memo.slots += slots;
            memo.signatures.insert(signature);
        }
        false
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use crate::lowering::proofs::kernel::{
        ExhaustedScans, JudgmentScan, Level, ScopedJudgment, apply,
    };

    #[test]
    fn application_memo_grows_only_after_repeated_sweeps_when_enabled() {
        let mut cache = CanonicalJudgments::wider_memos();
        let standard = cache.shapes.application_limit();
        cache.shapes.application_memo_sweeps = Shapes::APPLICATION_GROWTH_SWEEPS;
        cache.shapes.attempts_until_reclaim = 3;
        assert_eq!(cache.shapes.make_room_for_application(standard), standard);

        cache.enable_application_memo_growth();
        cache.shapes.application_memo_sweeps -= 1;
        assert_eq!(cache.shapes.make_room_for_application(standard), standard);

        cache.shapes.application_memo_sweeps += 1;
        assert_eq!(cache.shapes.make_room_for_application(standard), 4 * standard);
        assert_eq!(cache.shapes.application_memo_sweeps, Shapes::APPLICATION_GROWTH_SWEEPS);
    }

    #[test]
    fn widening_the_application_memo_preserves_interned_shapes() {
        let mut cache = CanonicalJudgments::wider_memos();
        let left = apply(Expr::Var(1), sort());
        let context = KernelContext::from([(1, sort())]);
        let sizes = (cache.shape_nodes().1, cache.shape_slots().1);
        let mut scan = Scan::new(4096);
        let before = cache.encode(&left, &sort(), &context, &mut scan).unwrap();
        assert_eq!(cache.application_memo_stats(), (1, 262_144, 0));

        cache.widen_application_memo();

        let mut scan = Scan::new(4096);
        let after = cache.encode(&left, &sort(), &context, &mut scan).unwrap();
        assert!(before == after);
        assert_eq!(scan.hits, 1);
        assert_eq!(cache.application_memo_stats(), (1, 1_048_576, 0));
        assert_eq!((cache.shape_nodes().1, cache.shape_slots().1), sizes);
    }

    #[test]
    fn widening_conversion_memo_preserves_the_checking_and_shape_limits() {
        let mut cache = CanonicalJudgments::wider_memos();
        let conversion = JudgmentKind::Conversion;
        let checking = JudgmentKind::Checking;
        let conversion_entries = cache.entry_limit(conversion);
        let conversion_slots = cache.slot_limit(conversion);
        let checking_entries = cache.entry_limit(checking);
        let checking_slots = cache.slot_limit(checking);
        let shapes = (cache.shape_nodes(), cache.shape_slots());
        cache.memos[conversion as usize].slots = conversion_slots;
        assert!(!cache.has_room(conversion));
        assert!(cache.has_room(checking));

        cache.widen_conversion_memo();

        assert!(cache.has_room(conversion));
        assert_eq!(cache.entry_limit(conversion), 8 * conversion_entries);
        assert_eq!(cache.slot_limit(conversion), 8 * conversion_slots);
        assert_eq!(cache.entry_limit(checking), checking_entries);
        assert_eq!(cache.slot_limit(checking), checking_slots);
        assert_eq!((cache.shape_nodes(), cache.shape_slots()), shapes);
    }
    #[test]
    fn widening_checking_memo_preserves_conversion_and_shape_limits() {
        let mut cache = CanonicalJudgments::wider_memos();
        let conversion = JudgmentKind::Conversion;
        let checking = JudgmentKind::Checking;
        let conversions = (cache.entry_limit(conversion), cache.slot_limit(conversion));
        let checks = (cache.entry_limit(checking), cache.slot_limit(checking));
        let shapes = (cache.shape_nodes(), cache.shape_slots());
        cache.memos[checking as usize].slots = checks.1;
        assert!(!cache.has_room(checking));
        cache.widen_checking_memo();
        assert!(cache.has_room(checking));
        assert_eq!(cache.entry_limit(checking), 4 * checks.0);
        assert_eq!(cache.slot_limit(checking), 4 * checks.1);
        assert_eq!((cache.entry_limit(conversion), cache.slot_limit(conversion)), conversions);
        assert_eq!((cache.shape_nodes(), cache.shape_slots()), shapes);
    }

    #[test]
    fn wider_shape_slots_address_repeated_slot_rejections() {
        let node = || Node {
            kind: NodeKind::Syntax(CallNode::Apply),
            children: vec![Edge { node: 0, imports: vec![Slot::Local(0)] }],
        };
        let mut memo = CanonicalJudgments::default();
        memo.shapes.slots = Shapes::SLOT_LIMIT;
        let mut scan = Scan::new(64);
        for _ in 1..Shapes::RETRY_MIN_SLOT_REJECTIONS {
            assert!(memo.shapes.intern_node(node(), &mut scan).is_none());
        }
        assert!(!memo.exhausted_shape_slots());
        assert!(memo.shapes.intern_node(node(), &mut scan).is_none());
        assert_eq!(scan.rejection, Some(Rejection::ShapeSlots));
        assert!(memo.exhausted_shape_slots());
        memo.widen_shape_slots();
        assert!(memo.shapes.intern_node(node(), &mut scan).is_some());
        assert_eq!(memo.shapes.slots, Shapes::SLOT_LIMIT + 1);
    }

    #[test]
    fn wider_shape_nodes_preserve_existing_entries_at_capacity() {
        let node = |id| Node {
            kind: NodeKind::Syntax(CallNode::Local(id)),
            children: Vec::new(),
        };
        let mut memo = CanonicalJudgments::default();
        memo.shapes.node_limit = Some(1);
        memo.enable_shape_node_recovery();
        let mut scan = Scan::new(64);
        assert_eq!(memo.shapes.intern_node(node(0), &mut scan), Some(0));
        for _ in 1..Shapes::RETRY_MIN_NODE_REJECTIONS {
            assert!(memo.shapes.intern_node(node(1), &mut scan).is_none());
        }
        assert_eq!(memo.shapes.intern_node(node(0), &mut scan), Some(0));
        assert_eq!(memo.shape_nodes(), (1, 1));
        assert_eq!(scan.rejection, Some(Rejection::ShapeNodes));
        assert!(!memo.exhausted_shape_slots());

        let fix = Expr::Fix(
            1,
            Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))),
            Arc::new(Expr::Var(1)),
        );
        assert_eq!(memo.shapes.intern(&fix, &mut scan, 16).unwrap().node, 1);
        assert_eq!(memo.shapes.intern_node(node(1), &mut scan), Some(2));
        assert_eq!(memo.shape_nodes(), (3, Shapes::RETRY_NODE_LIMIT));
        assert_eq!(memo.shape_slots(), (0, Shapes::SLOT_LIMIT));
    }

    #[test]
    fn local_dependency_slot_rejections_preserve_previously_indexed_graphs() {
        let graph = |node| vec![LocalDependency {
            ty: Edge { node, imports: Vec::new() },
            value: None,
        }];
        let mut dependencies = LocalDependencies::default();
        assert_eq!(dependencies.intern(graph(0)), Ok(0));
        dependencies.total_slots = LocalDependencies::SLOT_LIMIT;
        assert_eq!(dependencies.intern(graph(0)), Ok(0));
        assert_eq!(
            dependencies.intern(graph(1)),
            Err(Rejection::LocalDependencySlots),
        );
    }

    #[test]
    fn compact_applications_need_no_explicit_import_slots() {
        let mut shapes = Shapes { slots: Shapes::SLOT_LIMIT, ..Shapes::default() };
        let variable = Arc::new(Expr::Var(7));
        let term = Expr::Apply(variable.clone(), variable.clone());
        let mut scan = Scan::new(16);
        assert!(shapes.intern(&term, &mut scan, 4).is_some());
        assert_eq!(shapes.slots, Shapes::SLOT_LIMIT);
        let term = Expr::Apply(variable, Arc::new(Expr::Var(8)));
        assert!(shapes.intern(&term, &mut scan, 4).is_none());
        assert_eq!(scan.rejection, Some(Rejection::ShapeSlots));
    }

    #[test]
    fn ordered_binder_imports_preserve_binding_positions() {
        fn lambda(free: u64, bound: u64, bound_first: bool) -> Expr {
            let free = Arc::new(Expr::Var(free));
            let bound_expr = Arc::new(Expr::Var(bound));
            let body = if bound_first {
                Expr::Apply(bound_expr, free.clone())
            } else {
                Expr::Apply(free.clone(), bound_expr)
            };
            Expr::Lambda(bound, free, Arc::new(body))
        }

        let mut shapes = Shapes::default();
        let mut intern = |term| shapes.intern(&term, &mut Scan::new(64), 16).unwrap();
        let original = intern(lambda(7, 8, false));
        let renamed = intern(lambda(15, 14, false));
        let reordered = intern(lambda(7, 8, true));
        assert_eq!(&*original.imports, &[7]);
        assert_eq!(&*renamed.imports, &[15]);
        assert_eq!(original.node, renamed.node);
        assert_ne!(original.node, reordered.node);
        // Both lambdas share the body's single explicit import slot.
        assert_eq!(shapes.slots, 1);
    }

    #[test]
    fn mapped_application_retains_only_the_argument_import_map() {
        fn term(first: u64, second: u64, third: u64, reverse: bool) -> Expr {
            let first = Arc::new(Expr::Var(first));
            let second = Arc::new(Expr::Var(second));
            let third = Arc::new(Expr::Var(third));
            let function = Arc::new(Expr::Apply(first, second.clone()));
            let (left, right) = if reverse { (third, second) } else { (second, third) };
            Expr::Apply(function, Arc::new(Expr::Apply(left, right)))
        }

        let mut shapes = Shapes::default();
        let mut intern = |term| shapes.intern(&term, &mut Scan::new(64), 16).unwrap();
        let original = intern(term(7, 8, 9, false));
        let renamed = intern(term(6, 5, 4, false));
        assert_eq!(original.node, renamed.node);
        assert_eq!(&*original.imports, &[7, 8, 9]);
        assert_eq!(&*renamed.imports, &[6, 5, 4]);
        let reordered = intern(term(7, 8, 9, true));
        assert_ne!(original.node, reordered.node);
        // The two child applications share one slot. Each top-level
        // application records only its argument's two imports.
        assert_eq!(shapes.slots, 5);
    }

    #[test]
    fn ordered_application_imports_preserve_renaming_and_aliases() {
        fn application(first: u64, second: u64, reverse: bool) -> Expr {
            let first = Arc::new(Expr::Var(first));
            let second = Arc::new(Expr::Var(second));
            let (function, argument) = if reverse {
                (second, first.clone())
            } else {
                (first.clone(), second)
            };
            Expr::Apply(first, Arc::new(Expr::Apply(function, argument)))
        }

        let mut shapes = Shapes::default();
        let mut intern = |expression| {
            shapes.intern(&expression, &mut Scan::new(64), 64).unwrap()
        };
        let aligned = intern(application(10, 20, false));
        let renamed = intern(application(70, 40, false));
        let reordered = intern(application(10, 20, true));
        assert_eq!(&*aligned.imports, &[10, 20]);
        assert_eq!(&*renamed.imports, &[70, 40]);
        assert_eq!(&*reordered.imports, &[10, 20]);
        assert_eq!(aligned.node, renamed.node);
        assert_ne!(aligned.node, reordered.node);
    }

    #[test]
    fn composed_keys_distinguish_syntax_from_visit_exhaustion() {
        let mut keys = CanonicalJudgments::default();
        let sort = Expr::Sort(Sort::Lean(Level::number(0)));
        let fixpoint = Expr::Fix(3, Arc::new(sort.clone()), Arc::new(Expr::Tuple(Vec::new())));
        let context = KernelContext::new();

        let mut scan = Scan::new(1);
        assert!(keys.encode(&fixpoint, &sort, &context, &mut scan).is_none());
        assert_eq!(scan.remaining, 0);
        assert_eq!(scan.rejection, Some(Rejection::Fixpoint));

        let mut scan = Scan::new(1);
        assert!(keys.encode(&sort, &sort, &context, &mut scan).is_none());
        assert_eq!(scan.rejection, Some(Rejection::Visits));

        let mut scan = Scan::new(2);
        assert!(
            keys.encode(&Expr::Var(7), &sort, &context, &mut scan)
                .is_none()
        );
        assert_eq!(scan.rejection, Some(Rejection::MissingLocal));
    }

    fn sort() -> Expr {
        Expr::Sort(Sort::Lean(Level::number(0)))
    }

    #[test]
    fn reused_binder_shapes_respect_kind_and_binder_identity() {
        let mut shapes = Shapes::default();
        let domain = Arc::new(sort());
        let body = Arc::new((0..8).fold(Expr::Var(7), |f, _| apply(f, sort())));
        let lambda = Expr::Lambda(7, domain.clone(), body.clone());
        let bound = shapes.intern(&lambda, &mut Scan::new(64), 64).unwrap();
        assert!(bound.imports.is_empty());

        let mut one_visit = Scan::new(1);
        let reused = shapes.intern(&lambda.clone(), &mut one_visit, 64).unwrap();
        assert_eq!(reused.node, bound.node);
        assert_eq!(one_visit.binder_hits, 1);
        assert_eq!(one_visit.remaining, 0);

        let free = Expr::Lambda(8, domain.clone(), body.clone());
        let free = shapes.intern(&free, &mut Scan::new(64), 64).unwrap();
        assert_eq!(&*free.imports, &[7]);
        assert_ne!(free.node, bound.node);

        let pi = Expr::Pi(7, domain, body);
        let pi = shapes.intern(&pi, &mut Scan::new(64), 64).unwrap();
        assert!(pi.imports.is_empty());
        assert_ne!(pi.node, bound.node);
    }

    #[test]
    fn larger_composed_memos_keep_admitting_after_the_standard_slot_limit() {
        for kind in [JudgmentKind::Conversion, JudgmentKind::Checking] {
            let mut standard = CanonicalJudgments::default();
            let mut larger = CanonicalJudgments::wider_memos();
            let limit = standard.slot_limit(kind);
            standard.memos[kind as usize].slots = limit;
            larger.memos[kind as usize].slots = limit;
            assert!(!standard.has_room(kind));
            assert!(larger.has_room(kind));
            larger.memos[kind as usize].slots = larger.slot_limit(kind);
            assert!(!larger.has_room(kind));
        }
    }

    #[test]
    fn recent_checking_reuses_only_the_same_dependencies_and_expires_the_signature() {
        let kind = JudgmentKind::Checking;
        let mut memo = CanonicalJudgments::wider_memos();
        memo.enable_recent_checking();
        memo.memos[kind as usize].slots = memo.slot_limit(kind);
        let first = KernelContext::from([(1, sort())]);
        let different = KernelContext::from([(1, Expr::Sort(Sort::Lean(Level::number(1))))]);
        let encode = |memo: &mut CanonicalJudgments, context| {
            memo.encode(&Expr::Var(1), &sort(), context, &mut Scan::new(32))
                .unwrap()
        };
        let saved = encode(&mut memo, &first);
        let reused = encode(&mut memo, &first);
        let changed = encode(&mut memo, &different);
        memo.remember(kind, 1, saved, Some(&first));
        assert!(memo.observed(kind, 1));
        assert_eq!(memo.reuse(kind, &reused, &first), Some(false));
        assert_eq!(memo.reuse(kind, &changed, &different), None);
        assert_eq!(memo.reuse(JudgmentKind::Conversion, &reused, &first), None);

        memo.recent_checking.as_mut().unwrap().remember(
            2,
            changed,
            RecentChecking::MAX_SLOTS,
            Some(&different),
        );
        assert!(!memo.observed(kind, 1));
        assert!(memo.observed(kind, 2));
        assert_eq!(memo.reuse(kind, &reused, &first), None);
        assert_eq!(memo.recent_checking_stats(), Some((1, 1, 1)));
    }

    #[test]
    fn closed_fixpoints_reuse_exact_payloads_and_keep_argument_types() {
        let mut memo = CanonicalJudgments::default();
        let ty = Arc::new(sort());
        let body = Arc::new(Expr::Var(10));
        let make = |var| apply(Expr::Fix(10, ty.clone(), body.clone()), Expr::Var(var));
        let first = KernelContext::from([(11, sort())]);
        let renamed = KernelContext::from([(12, sort())]);
        let changed = KernelContext::from([(12, Expr::Sort(Sort::Lean(Level::number(1))))]);
        let mut encode = |term, var, context| {
            memo.encode(&term, &Expr::Var(var), context, &mut Scan::new(4096))
                .unwrap()
        };
        let key = encode(make(11), 11, &first);
        assert!(key == encode(make(12), 12, &renamed));
        assert!(key != encode(make(12), 12, &changed));
        let different_allocation = apply(
            Expr::Fix(10, ty.clone(), Arc::new(Expr::Var(10))),
            Expr::Var(11),
        );
        assert!(key != encode(different_allocation, 11, &first));
    }

    #[test]
    fn open_fixpoints_share_only_with_the_same_imports_and_dependencies() {
        let mut memo = CanonicalJudgments::default();
        let payload = Expr::Fix(10, Arc::new(Expr::Var(10)), Arc::new(Expr::Var(42)));
        let mut context = KernelContext::from([(10, sort()), (42, Expr::Var(10))]);
        context.judgment_scope = Some(Arc::new(0));
        let mut another_scope = context.clone();
        another_scope.judgment_scope = Some(Arc::new(0));
        let mut unrelated = context.clone();
        unrelated.insert(50, sort());
        let mut changed = context.clone();
        changed.insert(10, Expr::Sort(Sort::Lean(Level::number(1))));
        let mut changed_value_scope = context.clone();
        changed_value_scope.let_scope = 1;
        let signature = 0;
        let key = memo
            .encode(&payload, &sort(), &context, &mut Scan::new(4096))
            .unwrap();
        memo.remember(JudgmentKind::Conversion, signature, key, Some(&context));
        for (context, expected) in [
            (&unrelated, true),
            (&another_scope, true),
            (&changed, false),
            (&changed_value_scope, false),
        ] {
            let key = memo
                .encode(&payload, &sort(), context, &mut Scan::new(4096))
                .unwrap();
            let reused = memo.reuse(JudgmentKind::Conversion, &key, context);
            assert_eq!(reused, expected.then_some(true));
        }

        let missing = KernelContext::from([(42, sort())]);
        let mut scan = Scan::new(4096);
        assert!(
            memo.encode(&payload, &sort(), &missing, &mut scan)
                .is_none()
        );
        assert_eq!(scan.rejection, Some(Rejection::MissingLocal));

        // A reference to the recursive binder inside the body is local.
        let closed = Expr::Fix(10, Arc::new(sort()), Arc::new(Expr::Var(10)));
        assert!(
            memo.encode(&closed, &sort(), &missing, &mut Scan::new(4096))
                .is_some()
        );
    }

    #[test]
    fn quotient_shapes_require_the_same_checked_closed_payload() {
        let ty = Arc::new(sort());
        let constructor = Arc::<str>::from("lean:1");
        let term = Expr::LeanQuotElim(
            QuotientElimination::Lift, constructor.clone(), vec![Level::number(0)], ty.clone(),
        );
        let mut memo = CanonicalJudgments::default();
        assert!(memo.shapes.intern(&term, &mut Scan::new(16), 16).is_none());
        memo.enable_quotient_shapes();
        let shapes = &mut memo.shapes;
        let mut scan = Scan::new(4096);
        let canonical = shapes.intern(&term, &mut scan, 16).unwrap();
        assert!(canonical.imports.is_empty());
        assert_eq!(shapes.intern(&term.clone(), &mut scan, 16).unwrap().node, canonical.node);
        for other in [
            Expr::LeanQuotElim(
                QuotientElimination::Induction, constructor.clone(), vec![Level::number(0)], ty.clone(),
            ),
            Expr::LeanQuotElim(
                QuotientElimination::Lift, Arc::from("lean:2"), vec![Level::number(0)], ty.clone(),
            ),
            Expr::LeanQuotElim(
                QuotientElimination::Lift, constructor.clone(), vec![Level::number(1)], ty.clone(),
            ),
            Expr::LeanQuotElim(
                QuotientElimination::Lift, constructor.clone(), vec![Level::number(0)], Arc::new(sort()),
            ),
        ] {
            assert_ne!(shapes.intern(&other, &mut scan, 16).unwrap().node, canonical.node);
        }
        let open = Expr::LeanQuotElim(
            QuotientElimination::Lift, constructor, vec![Level::number(0)], Arc::new(Expr::Var(3)),
        );
        assert!(shapes.intern(&open, &mut scan, 16).is_none());
    }

    #[test]
    fn cached_conversion_does_not_supply_a_typing_judgment() {
        let mut memo = CanonicalJudgments::default();
        let term = Expr::Var(1);
        let context = KernelContext::from([(1, sort())]);
        let signature = 0;
        let key = memo
            .encode(&term, &sort(), &context, &mut Scan::new(4096))
            .unwrap();
        memo.remember(JudgmentKind::Conversion, signature, key, Some(&context));
        let key = memo
            .encode(&term, &sort(), &context, &mut Scan::new(4096))
            .unwrap();
        assert_eq!(
            memo.reuse(JudgmentKind::Conversion, &key, &context),
            Some(false)
        );
        assert_eq!(memo.reuse(JudgmentKind::Checking, &key, &context), None);
        assert!(!memo.observed(JudgmentKind::Checking, signature));
        memo.remember(JudgmentKind::Checking, signature, key, None);
        let key = memo
            .encode(&term, &sort(), &context, &mut Scan::new(4096))
            .unwrap();
        assert_eq!(
            memo.reuse(JudgmentKind::Checking, &key, &context),
            Some(false)
        );
    }

    #[test]
    fn composing_a_reused_term_does_not_walk_its_graph_again() {
        fn tree(depth: usize) -> Expr {
            if depth == 0 {
                Expr::Var(1)
            } else {
                apply(tree(depth - 1), tree(depth - 1))
            }
        }

        let term = tree(8);
        let context = KernelContext::from([(1, sort())]);
        let mut old = ExhaustedScans::default();
        let mut composed = CanonicalJudgments::default();
        let mut visits = Vec::new();
        for _ in 0..32 {
            let mut scan = JudgmentScan::new(4096);
            assert!(
                ScopedJudgment::encode(&term, &sort(), &context, &mut scan, &mut old).is_some()
            );
            assert_eq!(4096 - scan.remaining, 513);
            let mut scan = Scan::new(4096);
            assert!(
                composed
                    .encode(&term, &sort(), &context, &mut scan)
                    .is_some()
            );
            visits.push(4096 - scan.remaining);
        }
        assert_eq!(visits[0], 513);
        assert!(visits[1..].iter().all(|&visits| visits == 3));
    }

    #[test]
    fn local_dependency_graphs_reuse_ordered_imports_only_in_an_unchanged_scope() {
        let mut context = KernelContext::from([(1, sort()), (2, Expr::Var(1))]);
        context.judgment_scope = Some(Arc::new(0));
        let mut cache = CanonicalJudgments::default();
        let term = Expr::Var(2);
        let mut scan = Scan::new(4096);
        let original = cache.encode(&term, &sort(), &context, &mut scan).unwrap();
        assert_eq!(scan.dependency_hits, 0);

        let mut scan = Scan::new(4096);
        let other_term = apply(term.clone(), term.clone());
        let reused = cache
            .encode(&other_term, &sort(), &context, &mut scan)
            .unwrap();
        assert_eq!(scan.dependency_hits, 1);
        assert_eq!(reused.local_dependencies, original.local_dependencies);
        assert_eq!(4096 - scan.remaining, scan.operand_visits);

        let previous = context.enter_binding(1, Expr::Sort(Sort::Lean(Level::number(1))));
        context.judgment_scope = Some(Arc::new(0));
        let mut scan = Scan::new(4096);
        let changed = cache.encode(&term, &sort(), &context, &mut scan).unwrap();
        assert_eq!(scan.dependency_hits, 0);
        assert_ne!(changed.local_dependencies, original.local_dependencies);

        context.leave_binding(1, previous);
        let mut scan = Scan::new(4096);
        let restored = cache.encode(&term, &sort(), &context, &mut scan).unwrap();
        assert_eq!(scan.dependency_hits, 1);
        assert_eq!(restored.local_dependencies, original.local_dependencies);
    }

    #[test]
    fn edge_labels_distinguish_capture_and_transitive_local_values() {
        let mut ctx = KernelContext::from([(1, sort()), (2, sort()), (3, sort()), (4, sort())]);
        ctx.let_scope = 1;
        ctx.local_definitions.insert(3, Arc::new(Expr::Var(1)));
        ctx.local_definitions.insert(4, Arc::new(Expr::Var(3)));
        let shared = Arc::new(apply(Expr::Var(1), Expr::Var(4)));
        let lambda = |binder, body| Expr::Lambda(binder, Arc::new(sort()), Arc::new(body));
        let both_free = lambda(9, shared.as_ref().clone());
        let captures = lambda(1, shared.as_ref().clone());
        let same = lambda(10, apply(Expr::Var(10), Expr::Var(4)));
        let mut cache = CanonicalJudgments::default();
        let bound = cache
            .encode(&captures, &sort(), &ctx, &mut Scan::new(4096))
            .unwrap();
        assert!(
            cache
                .encode(&both_free, &sort(), &ctx, &mut Scan::new(4096))
                .unwrap()
                != bound
        );
        assert!(
            cache
                .encode(&same, &sort(), &ctx, &mut Scan::new(4096))
                .unwrap()
                == bound
        );

        let unfolds = cache
            .encode(&Expr::Var(4), &Expr::Var(1), &ctx, &mut Scan::new(4096))
            .unwrap();
        let differs = cache
            .encode(&Expr::Var(4), &Expr::Var(2), &ctx, &mut Scan::new(4096))
            .unwrap();
        assert!(unfolds != differs);

        let mut without_definition = ctx.clone();
        without_definition.local_definitions.remove(&3);
        let without = cache
            .encode(
                &Expr::Var(4),
                &Expr::Var(1),
                &without_definition,
                &mut Scan::new(4096),
            )
            .unwrap();
        assert!(unfolds != without);
    }
}
