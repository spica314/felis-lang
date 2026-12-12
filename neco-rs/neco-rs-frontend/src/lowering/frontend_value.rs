//! Metadata snapshots shared by source validation and SSA lowering.
use super::return_provenance::StorageEvidence;
use super::source_types::SourceType;
use std::{collections::BTreeMap, sync::Arc};

#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub enum FrontendValue {
    /// No established normal result on a recursive equation yet.
    Bottom,
    #[default]
    Unknown,
    Type(SourceType),
    Tuple(Vec<Self>),
    Struct(BTreeMap<String, Self>),
    Rc(Box<Self>),
    Variants(Arc<BTreeMap<String, Vec<Self>>>),
    Array(StorageEvidence<Box<Self>>),
}

impl FrontendValue {
    /// Structural source growth, independent of runtime layout or scalar data.
    /// Whole-context comparison keeps finite permutations distinct from growth.
    pub fn embeds(&self, next: &Self) -> bool {
        if self == next {
            return true;
        }
        match (self, next) {
            (Self::Type(a), Self::Type(b)) => super::source_types::symbolic_embeds(a, b),
            (Self::Tuple(a), Self::Tuple(b)) => {
                a.len() == b.len() && a.iter().zip(b).all(|(a, b)| a.embeds(b))
            }
            (Self::Struct(a), Self::Struct(b)) => {
                a.keys().eq(b.keys()) && a.iter().all(|(n, a)| a.embeds(&b[n]))
            }
            (Self::Rc(a), Self::Rc(b)) => a.embeds(b),
            (Self::Array(StorageEvidence::Known(a)), Self::Array(StorageEvidence::Known(b))) => {
                a.embeds(b)
            }
            (Self::Variants(a), Self::Variants(b)) => {
                a.keys().eq(b.keys())
                    && a.iter().all(|(n, a)| {
                        a.len() == b[n].len() && a.iter().zip(&b[n]).all(|(a, b)| a.embeds(b))
                    })
            }
            _ => false,
        }
    }
    /// Project a checked snapshot into the shared return-evidence lattice.
    /// Runtime leaves remain opaque; this operation conveys no owner rights.
    pub fn origin(
        &self,
        declarations: &super::source_types::TypeDeclarations,
    ) -> super::return_provenance::Origin {
        use super::return_provenance::Origin as O;
        match self {
            Self::Type(ty) => declarations.resolve(ty).map(O::Fixed).unwrap_or(O::Opaque),
            Self::Tuple(fields) => {
                O::Tuple(fields.iter().map(|v| v.origin(declarations)).collect())
            }
            Self::Struct(fields) => O::Struct(
                fields
                    .iter()
                    .map(|(n, v)| (n.clone(), v.origin(declarations)))
                    .collect(),
            ),
            Self::Rc(value) => O::Rc(Box::new(value.origin(declarations))),
            _ => O::Opaque,
        }
    }
}
