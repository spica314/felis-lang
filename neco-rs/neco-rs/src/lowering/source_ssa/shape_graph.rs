//! Regular metadata trees represented by finite typed nodes and cyclic edges.
//! These nodes carry proof only. Runtime masks and callbacks are never inferred.
use super::*;
use std::sync::Arc;

#[derive(Clone, Debug)]
pub(super) struct Handle {
    graph: Arc<Graph>,
    node: usize,
}
#[derive(Debug)]
struct Graph {
    nodes: Vec<Node>,
}
#[derive(Clone, Debug, PartialEq, Eq)]
enum Node {
    Runtime(c::TypeId),
    Metadata(ConcreteType),
    Evidence(super::super::return_provenance::Origin),
    Parameter(c::TypeId, super::super::return_provenance::Origin),
    Aggregate(c::TypeId, Vec<usize>),
    Variants(c::TypeId, BTreeMap<usize, Vec<usize>>),
    Rc(c::TypeId, usize),
    Array(c::TypeId, StorageEvidence<usize>),
}
impl Handle {
    pub(super) fn view(&self) -> SourceShape {
        let child = |node| {
            SourceShape::Graph(Self {
                graph: self.graph.clone(),
                node,
            })
        };
        match &self.graph.nodes[self.node] {
            Node::Runtime(ty) => SourceShape::Runtime(*ty),
            Node::Metadata(ty) => SourceShape::Metadata(ty.clone()),
            Node::Evidence(origin) => SourceShape::Evidence(origin.clone()),
            Node::Parameter(ty, origin) => SourceShape::Parameter(*ty, origin.clone()),
            Node::Aggregate(ty, fields) => {
                SourceShape::Aggregate(*ty, fields.iter().map(|i| child(*i)).collect())
            }
            Node::Variants(ty, variants) => SourceShape::Variants(
                *ty,
                variants
                    .iter()
                    .map(|(tag, fields)| (*tag, fields.iter().map(|i| child(*i)).collect()))
                    .collect(),
            ),
            Node::Rc(ty, payload) => SourceShape::Rc(*ty, Box::new(child(*payload))),
            Node::Array(ty, proof) => SourceShape::Array(
                *ty,
                match proof {
                    StorageEvidence::Empty => StorageEvidence::Empty,
                    StorageEvidence::Unknown => StorageEvidence::Unknown,
                    StorageEvidence::Known(payload) => {
                        StorageEvidence::Known(Box::new(child(*payload)))
                    }
                },
            ),
        }
    }
    pub(super) fn contains_metadata(&self) -> bool {
        let mut work = vec![self.node];
        let mut seen = BTreeSet::new();
        while let Some(id) = work.pop() {
            if !seen.insert(id) {
                continue;
            }
            match &self.graph.nodes[id] {
                Node::Metadata(_)
                | Node::Evidence(_)
                | Node::Parameter(_, _)
                | Node::Variants(_, _) => return true,
                Node::Aggregate(_, fields) => work.extend(fields),
                Node::Rc(_, payload) | Node::Array(_, StorageEvidence::Known(payload)) => {
                    work.push(*payload)
                }
                _ => (),
            }
        }
        false
    }
}
impl PartialEq for Handle {
    fn eq(&self, other: &Self) -> bool {
        let mut work = vec![(self.node, other.node)];
        let mut seen = BTreeSet::new();
        while let Some((left, right)) = work.pop() {
            if !seen.insert((left, right)) {
                continue;
            }
            let mut fields = |left: &[usize], right: &[usize]| {
                if left.len() != right.len() {
                    return false;
                }
                work.extend(left.iter().copied().zip(right.iter().copied()));
                true
            };
            match (&self.graph.nodes[left], &other.graph.nodes[right]) {
                (Node::Runtime(a), Node::Runtime(b)) if a == b => (),
                (Node::Metadata(a), Node::Metadata(b)) if a == b => (),
                (Node::Evidence(a), Node::Evidence(b)) if a == b => (),
                (Node::Parameter(a, x), Node::Parameter(b, y)) if a == b && x == y => (),
                (Node::Aggregate(a, x), Node::Aggregate(b, y)) if a == b => {
                    if !fields(x, y) {
                        return false;
                    }
                }
                (Node::Variants(a, x), Node::Variants(b, y)) if a == b && x.keys().eq(y.keys()) => {
                    for (tag, x) in x {
                        if !fields(x, &y[tag]) {
                            return false;
                        }
                    }
                }
                (Node::Rc(a, x), Node::Rc(b, y)) if a == b => work.push((*x, *y)),
                (
                    Node::Array(a, StorageEvidence::Known(x)),
                    Node::Array(b, StorageEvidence::Known(y)),
                ) if a == b => work.push((*x, *y)),
                (Node::Array(a, x), Node::Array(b, y)) if a == b && x == y => (),
                _ => return false,
            }
        }
        true
    }
}
impl Eq for Handle {}

#[derive(Default)]
struct Builder {
    nodes: Vec<Option<Node>>,
    typed: HashMap<c::TypeId, usize>,
    leaves: Vec<(SourceShape, usize)>,
    imported: BTreeSet<(usize, usize)>,
    work: Vec<(usize, SourceShape)>,
}
impl Builder {
    fn intern(&mut self, shape: SourceShape) -> Option<usize> {
        if let SourceShape::Graph(handle) = shape {
            let identity = (Arc::as_ptr(&handle.graph) as usize, handle.node);
            // The type map closes graph cycles. Avoid adding its constraint twice.
            let view = handle.view();
            if !self.imported.insert(identity) {
                return self.lookup(&view);
            }
            return self.intern(view);
        }
        if let Some(id) = self.lookup(&shape) {
            self.work.push((id, shape));
            return Some(id);
        }
        let id = self.nodes.len();
        self.nodes.push(None);
        match &shape {
            SourceShape::Runtime(ty)
            | SourceShape::Parameter(ty, _)
            | SourceShape::Aggregate(ty, _)
            | SourceShape::Variant(ty, _, _)
            | SourceShape::Variants(ty, _)
            | SourceShape::Rc(ty, _)
            | SourceShape::Array(ty, _) => {
                self.typed.insert(*ty, id);
            }
            _ => self.leaves.push((shape.clone(), id)),
        }
        self.work.push((id, shape));
        Some(id)
    }
    fn lookup(&self, shape: &SourceShape) -> Option<usize> {
        match shape {
            SourceShape::Runtime(ty)
            | SourceShape::Parameter(ty, _)
            | SourceShape::Aggregate(ty, _)
            | SourceShape::Variant(ty, _, _)
            | SourceShape::Variants(ty, _)
            | SourceShape::Rc(ty, _)
            | SourceShape::Array(ty, _) => self.typed.get(ty).copied(),
            _ => self
                .leaves
                .iter()
                .find_map(|(s, id)| (s == shape).then_some(*id)),
        }
    }
    fn fields(&mut self, fields: Vec<SourceShape>) -> Option<Vec<usize>> {
        fields.into_iter().map(|v| self.intern(v)).collect()
    }
    fn solve(mut self, left: SourceShape, right: SourceShape) -> Option<SourceShape> {
        let root = self.intern(left)?;
        if self.intern(right)? != root {
            return None;
        }
        while let Some((id, shape)) = self.work.pop() {
            let node = match shape {
                SourceShape::Runtime(ty) => Node::Runtime(ty),
                SourceShape::Metadata(ty) => Node::Metadata(ty),
                SourceShape::Evidence(origin) => Node::Evidence(origin),
                SourceShape::Parameter(ty, origin) => Node::Parameter(ty, origin),
                SourceShape::Aggregate(ty, fields) => Node::Aggregate(ty, self.fields(fields)?),
                SourceShape::Variant(ty, tag, fields) => {
                    Node::Variants(ty, BTreeMap::from([(tag, self.fields(fields)?)]))
                }
                SourceShape::Variants(ty, variants) => Node::Variants(
                    ty,
                    variants
                        .into_iter()
                        .map(|(tag, fields)| Some((tag, self.fields(fields)?)))
                        .collect::<Option<_>>()?,
                ),
                SourceShape::Rc(ty, payload) => Node::Rc(ty, self.intern(*payload)?),
                SourceShape::Array(ty, proof) => Node::Array(
                    ty,
                    match proof {
                        StorageEvidence::Empty => StorageEvidence::Empty,
                        StorageEvidence::Unknown => StorageEvidence::Unknown,
                        StorageEvidence::Known(value) => {
                            StorageEvidence::Known(self.intern(*value)?)
                        }
                    },
                ),
                SourceShape::Graph(_) => unreachable!(),
            };
            self.nodes[id] = Some(match self.nodes[id].take() {
                None => node,
                Some(previous) if previous == node => previous,
                Some(Node::Variants(ty, mut left)) => {
                    let Node::Variants(other, right) = node else {
                        return None;
                    };
                    if ty != other {
                        return None;
                    }
                    for (tag, fields) in right {
                        if let Some(previous) = left.insert(tag, fields.clone())
                            && previous != fields
                        {
                            return None;
                        }
                    }
                    Node::Variants(ty, left)
                }
                Some(Node::Array(ty, left)) => {
                    let Node::Array(other, right) = node else {
                        return None;
                    };
                    if ty != other {
                        return None;
                    }
                    Node::Array(ty, left.merge(&right, |l, r| (l == r).then_some(*l)))
                }
                _ => return None,
            });
        }
        Some(SourceShape::Graph(Handle {
            graph: Arc::new(Graph {
                nodes: self.nodes.into_iter().collect::<Option<_>>()?,
            }),
            node: root,
        }))
    }
}

pub(super) fn join(left: &SourceShape, right: &SourceShape) -> Option<SourceShape> {
    Builder::default().solve(left.clone(), right.clone())
}

impl SourceShape {
    /// Unfold one edge only. A recursive tail remains a finite graph handle.
    pub(super) fn unfolded(&self) -> Self {
        match self {
            Self::Graph(handle) => handle.view(),
            _ => self.clone(),
        }
    }
}

pub(super) fn recursive(shape: &SourceShape) -> bool {
    fn visit(shape: &SourceShape, active: &mut BTreeSet<c::TypeId>) -> bool {
        let (ty, children): (Option<c::TypeId>, Vec<&SourceShape>) = match shape {
            SourceShape::Graph(_) => return true,
            SourceShape::Aggregate(ty, fields) | SourceShape::Variant(ty, _, fields) => {
                (Some(*ty), fields.iter().collect())
            }
            SourceShape::Variants(ty, variants) => {
                (Some(*ty), variants.values().flatten().collect())
            }
            SourceShape::Rc(ty, value) | SourceShape::Array(ty, StorageEvidence::Known(value)) => {
                (Some(*ty), vec![value])
            }
            _ => (None, vec![]),
        };
        if let Some(ty) = ty
            && !active.insert(ty)
        {
            return true;
        }
        let result = children.into_iter().any(|child| visit(child, active));
        if let Some(ty) = ty {
            active.remove(&ty);
        }
        result
    }
    visit(shape, &mut BTreeSet::new())
}

pub(super) fn instantiate(
    shape: &SourceShape,
    inputs: &[SourceShape],
    declarations: &super::super::source_types::TypeDeclarations,
    nominals: &HashMap<c::TypeId, super::super::source_types::NominalId>,
) -> Option<SourceShape> {
    use super::super::return_provenance::{Field, Origin};
    fn project(
        mut value: SourceShape,
        path: &[Field],
        declarations: &super::super::source_types::TypeDeclarations,
        nominals: &HashMap<c::TypeId, super::super::source_types::NominalId>,
    ) -> Option<SourceShape> {
        for field in path {
            value = match (value.unfolded(), field) {
                (SourceShape::Rc(_, payload), Field::RcPayload) => *payload,
                (SourceShape::Aggregate(_, fields), Field::Index(i)) => fields.get(*i)?.clone(),
                (SourceShape::Aggregate(ty, fields), Field::Name(name)) => fields
                    .get(
                        declarations
                            .struct_field_index(*nominals.get(&ty)?, name)
                            .ok()?,
                    )?
                    .clone(),
                _ => return None,
            };
        }
        Some(value)
    }
    fn resolve(
        origin: &Origin,
        inputs: &[SourceShape],
        declarations: &super::super::source_types::TypeDeclarations,
        nominals: &HashMap<c::TypeId, super::super::source_types::NominalId>,
    ) -> Option<SourceShape> {
        let values: Vec<_> = match origin {
            Origin::Fixed(ty) => return Some(SourceShape::Metadata(ty.clone())),
            Origin::Parameters(indices) => indices
                .iter()
                .map(|i| inputs.get(*i).cloned())
                .collect::<Option<_>>()?,
            Origin::Projected(places) => places
                .iter()
                .map(|(i, path)| project(inputs.get(*i)?.clone(), path, declarations, nominals))
                .collect::<Option<_>>()?,
            _ => return None,
        };
        let mut values = values.into_iter();
        let first = values.next()?;
        values.try_fold(first, |left, right| join_metadata_shapes(&left, &right))
    }
    let recurse = |s: &SourceShape| instantiate(s, inputs, declarations, nominals);
    Some(match shape {
        SourceShape::Evidence(origin) | SourceShape::Parameter(_, origin) => {
            return resolve(origin, inputs, declarations, nominals);
        }
        SourceShape::Graph(handle) => {
            let mut nodes = handle.graph.nodes.clone();
            for node in &mut nodes {
                if let Node::Evidence(origin) = node {
                    *node = match resolve(origin, inputs, declarations, nominals)?.unfolded() {
                        SourceShape::Metadata(ty) => Node::Metadata(ty),
                        SourceShape::Evidence(origin) => Node::Evidence(origin),
                        _ => return None,
                    };
                } else if matches!(node, Node::Parameter(_, _)) {
                    return None;
                }
            }
            SourceShape::Graph(Handle {
                graph: Arc::new(Graph { nodes }),
                node: handle.node,
            })
        }
        SourceShape::Aggregate(ty, fields) => {
            SourceShape::Aggregate(*ty, fields.iter().map(recurse).collect::<Option<_>>()?)
        }
        SourceShape::Variant(ty, tag, fields) => SourceShape::Variant(
            *ty,
            *tag,
            fields.iter().map(recurse).collect::<Option<_>>()?,
        ),
        SourceShape::Variants(ty, variants) => SourceShape::Variants(
            *ty,
            variants
                .iter()
                .map(|(tag, fields)| {
                    Some((*tag, fields.iter().map(recurse).collect::<Option<_>>()?))
                })
                .collect::<Option<_>>()?,
        ),
        SourceShape::Rc(ty, payload) => SourceShape::Rc(*ty, Box::new(recurse(payload)?)),
        SourceShape::Array(ty, proof) => SourceShape::Array(
            *ty,
            match proof {
                StorageEvidence::Empty => StorageEvidence::Empty,
                StorageEvidence::Unknown => StorageEvidence::Unknown,
                StorageEvidence::Known(value) => StorageEvidence::Known(Box::new(recurse(value)?)),
            },
        ),
        other => other.clone(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    fn end() -> SourceShape {
        SourceShape::Rc(
            c::TypeId(0),
            Box::new(SourceShape::Variant(c::TypeId(1), 0, vec![])),
        )
    }
    fn link(kind: &str, tail: SourceShape) -> SourceShape {
        SourceShape::Rc(
            c::TypeId(0),
            Box::new(SourceShape::Variant(
                c::TypeId(1),
                1,
                vec![
                    SourceShape::Aggregate(
                        c::TypeId(2),
                        vec![
                            SourceShape::Metadata(ConcreteType::Scalar(kind.into())),
                            SourceShape::Runtime(c::TypeId(3)),
                        ],
                    ),
                    tail,
                ],
            )),
        )
    }
    #[test]
    fn source_regular_graph_closes_cycles_and_is_stable_under_reconstruction() {
        let finite = end();
        let mut graph = join(&finite, &link("i32", finite.clone())).unwrap();
        for _ in 0..256 {
            let next = join(&graph, &link("i32", graph.clone())).unwrap();
            assert_eq!(graph, next);
            let SourceShape::Graph(handle) = &next else {
                panic!("graph")
            };
            assert_eq!(handle.graph.nodes.len(), 5);
            graph = next;
        }
        assert!(graph.contains_metadata());
        let SourceShape::Rc(_, payload) = graph.unfolded() else {
            panic!("Rc")
        };
        let SourceShape::Variants(_, variants) = payload.unfolded() else {
            panic!("variants")
        };
        assert_eq!(variants.keys().copied().collect::<Vec<_>>(), vec![0, 1]);
    }
    #[test]
    fn source_regular_graph_keeps_conflicts_and_unsupported_normal_edges() {
        let graph = join(&end(), &link("i32", end())).unwrap();
        assert!(join(&graph, &link("u8", end())).is_none());
        assert!(join(&graph, &SourceShape::Runtime(c::TypeId(0))).is_none());
        let mut other = end();
        if let SourceShape::Rc(ty, _) = &mut other {
            *ty = c::TypeId(7);
        }
        assert!(join(&graph, &other).is_none());
    }
}
