use super::*;

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum SourceShape {
    Graph(shape_graph::Handle),
    Runtime(c::TypeId),
    Parameter(c::TypeId, super::super::return_provenance::Origin),
    Metadata(ConcreteType),
    Evidence(super::super::return_provenance::Origin),
    Aggregate(c::TypeId, Vec<SourceShape>),
    Variant(c::TypeId, usize, Vec<SourceShape>),
    Variants(c::TypeId, BTreeMap<usize, Vec<SourceShape>>),
    Rc(c::TypeId, Box<SourceShape>),
    Array(c::TypeId, StorageEvidence<Box<SourceShape>>),
}
impl SourceShape {
    pub(super) fn contains_metadata(&self) -> bool {
        match self {
            Self::Graph(handle) => handle.contains_metadata(),
            Self::Metadata(_) | Self::Evidence(_) => true,
            Self::Parameter(_, _) => true,
            Self::Runtime(_) => false,
            Self::Rc(_, payload) => payload.contains_metadata(),
            Self::Array(_, StorageEvidence::Known(payload)) => payload.contains_metadata(),
            Self::Array(_, _) => false,
            Self::Aggregate(_, fields) => fields.iter().any(Self::contains_metadata),
            // Even an empty variant retains the tag invariant of a nominal
            // declaration whose other variants carry metadata.
            Self::Variant(_, _, _) | Self::Variants(_, _) => true,
        }
    }
}
// A runtime tag selects the payload proof. A shared tag must retain exactly
// the same static fields; different Types are never merged by runtime layout.
fn join_runtime_shapes(left: &SourceShape, right: &SourceShape) -> Option<SourceShape> {
    // A materialized tuple/struct and an equivalent deferred aggregate have
    // the same runtime ABI when neither carries frontend metadata.
    let runtime_type = |shape: &SourceShape| match shape {
        SourceShape::Runtime(ty)
        | SourceShape::Aggregate(ty, _)
        | SourceShape::Rc(ty, _)
        | SourceShape::Array(ty, _)
            if !shape.contains_metadata() =>
        {
            Some(*ty)
        }
        _ => None,
    };
    if let (Some(left), Some(right)) = (runtime_type(left), runtime_type(right)) {
        return (left == right).then_some(SourceShape::Runtime(left));
    }

    fn variants(shape: &SourceShape) -> Option<(c::TypeId, BTreeMap<usize, Vec<SourceShape>>)> {
        match shape {
            SourceShape::Variant(ty, tag, fields) => {
                Some((*ty, BTreeMap::from([(*tag, fields.clone())])))
            }
            SourceShape::Variants(ty, fields) => Some((*ty, fields.clone())),
            _ => None,
        }
    }
    let (ty, mut left) = variants(left)?;
    let (other, right) = variants(right)?;
    if ty != other {
        return None;
    }
    for (tag, fields) in right {
        let fields = if let Some(previous) = left.get(&tag) {
            if previous.len() != fields.len() {
                return None;
            }
            previous
                .iter()
                .zip(&fields)
                .map(|(left, right)| join_metadata_shapes(left, right))
                .collect::<Option<Vec<_>>>()?
        } else {
            fields
        };
        left.insert(tag, fields);
    }
    Some(SourceShape::Variants(ty, left))
}
pub(super) fn join_metadata_shapes(left: &SourceShape, right: &SourceShape) -> Option<SourceShape> {
    if left == right {
        return Some(left.clone());
    }
    if matches!(left, SourceShape::Graph(_)) || matches!(right, SourceShape::Graph(_)) {
        return shape_graph::join(left, right);
    }
    if let (SourceShape::Parameter(ty, left), SourceShape::Parameter(other, right)) = (left, right)
    {
        if ty != other {
            return None;
        }
        let origin = left.clone().merge(right.clone());
        return (!matches!(origin, super::super::return_provenance::Origin::Opaque))
            .then_some(SourceShape::Parameter(*ty, origin));
    }
    if let (SourceShape::Evidence(left), SourceShape::Evidence(right)) = (left, right) {
        let origin = left.clone().merge(right.clone());
        return (!matches!(origin, super::super::return_provenance::Origin::Opaque))
            .then_some(SourceShape::Evidence(origin));
    }
    if let (SourceShape::Array(ty, _), SourceShape::Runtime(other))
    | (SourceShape::Runtime(other), SourceShape::Array(ty, _)) = (left, right)
    {
        return (ty == other).then_some(SourceShape::Array(*ty, StorageEvidence::Unknown));
    }
    if let (SourceShape::Array(ty, left), SourceShape::Array(other, right)) = (left, right) {
        return (ty == other).then(|| {
            SourceShape::Array(
                *ty,
                left.merge(right, |l, r| join_metadata_shapes(l, r).map(Box::new)),
            )
        });
    }
    if let (SourceShape::Rc(ty, left), SourceShape::Rc(other, right)) = (left, right) {
        if ty != other {
            return None;
        }
        return Some(SourceShape::Rc(
            *ty,
            Box::new(join_metadata_shapes(left, right)?),
        ));
    }
    if let (SourceShape::Aggregate(ty, left), SourceShape::Aggregate(other, right)) = (left, right)
    {
        if ty != other || left.len() != right.len() {
            return None;
        }
        return Some(SourceShape::Aggregate(
            *ty,
            left.iter()
                .zip(right)
                .map(|(left, right)| join_metadata_shapes(left, right))
                .collect::<Option<Vec<_>>>()?,
        ));
    }
    join_runtime_shapes(left, right)
}
