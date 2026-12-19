//! Typed SSA IR used by the verified normal CPU source pipeline.
//! Consumers must accept `VerifiedModule`; mutation requires verification again.
mod source;
pub use source::{SourceFileId, SourceMap, SourceOrigin, SourceSpan, SourceSubject, SourceText};
mod artifacts;
pub use artifacts::StaticData;
mod builder;
mod cfg;
mod cuda;
mod dump;
mod intrinsics;
mod io;
mod module;
mod operation;
mod type_graph;
mod types;
pub use cuda::CudaIntrinsic;
pub use cuda::decode as decode_cuda_intrinsic;
pub use io::IoIntrinsic;
pub use io::decode as decode_io_intrinsic;
mod owned_rc;
mod ownership;
mod payload;
pub mod ptx;
pub use intrinsics::LeakBoxIntrinsic;
pub use intrinsics::decode as decode_leak_box_intrinsic;
pub use owned_rc::RcIntrinsic;
pub use owned_rc::decode as decode_owned_rc_intrinsic;
pub use payload::PayloadFunctions;
mod verify;
pub use ownership::decode_array_intrinsic;
pub use ownership::{ArrayIntrinsic, OwnedVerifiedModule, Ownership, verify_owned};

pub use builder::FunctionBuilder;
pub use cfg::{
    Block, BlockId, Edge, Function, Instruction, Region, RegionId, Terminator, Value, ValueId,
};
pub use module::{HeapSyscallFailure, Module};
pub use operation::{Operation, VariantProjection};
pub use types::{
    Access, AddressSpace, BinaryOp, Comparison, Constant, Constraint, Effects, Intrinsic,
    Namespace, NumericProfile, Origin, ResourceKind, Signature, SourceLocation, Target, Type,
    Variant, comparison_allowed, conversion_allowed,
};
pub use verify::verify_target_type;
pub use verify::{Diagnostic, ErrorKind, VerifiedModule, verify};

macro_rules! global_id {
    ($($name:ident),*) => {$(
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(pub usize);
    )*};
}
global_id!(FunctionId, TypeId, IntrinsicId, ConstantId, DataId);

impl Module {
    pub fn intern_type(&mut self, ty: Type) -> TypeId {
        if let Some(i) = self.types.iter().position(|t| *t == ty) {
            return TypeId(i);
        }
        let id = TypeId(self.types.len());
        self.types.push(ty);
        id
    }
    /// Fields seen through a process descriptor retain their own descriptors.
    pub(crate) fn descriptor_layout(&mut self, ty: TypeId) -> Type {
        match self.types[ty.0].clone() {
            Type::ProcessAlias { payload } => match self.types[payload.0].clone() {
                Type::Tuple(fields)
                | Type::Struct { fields, .. }
                | Type::ProcessShape { fields, .. } => Type::ProcessShape {
                    payload: self.source_identity(payload),
                    fields: fields.into_iter().map(|t| self.process_result(t)).collect(),
                },
                Type::Adt { mut variants, .. } | Type::OwnedAdt { mut variants, .. } => {
                    for v in &mut variants {
                        for t in &mut v.fields {
                            *t = self.process_result(*t);
                        }
                    }
                    Type::OwnedAdt {
                        payload: self.source_identity(payload),
                        variants,
                    }
                }
                _ => self.types[ty.0].clone(),
            },
            layout => layout,
        }
    }
    /// Structural clone contract, including finite cyclic shell graphs. Rc
    /// clones retain the exact concrete handle type; aliases cannot remain
    /// aliases where a clone must return a fresh owning value.
    pub fn payload_clone_matches(&self, actual: TypeId, output: TypeId) -> bool {
        fn fields(m: &Module, t: TypeId) -> Option<&[TypeId]> {
            match m.types.get(t.0)? {
                Type::Tuple(f)
                | Type::Struct { fields: f, .. }
                | Type::ProcessShape { fields: f, .. } => Some(f),
                _ => None,
            }
        }
        fn variants(m: &Module, t: TypeId) -> Option<&[Variant]> {
            match m.types.get(t.0)? {
                Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. } => Some(variants),
                _ => None,
            }
        }
        fn visit(
            m: &Module,
            a: TypeId,
            b: TypeId,
            descriptor: bool,
            seen: &mut std::collections::BTreeSet<(TypeId, TypeId, bool)>,
        ) -> bool {
            if !seen.insert((a, b, descriptor)) {
                return true;
            }
            let result = match m.types.get(a.0) {
                Some(Type::RcAlternative { payload, handles }) => {
                    if handles
                        .iter()
                        .all(|h| m.rc_storage_compatible(*h, *payload))
                    {
                        b == *payload
                    } else {
                        a == b
                    }
                }
                Some(Type::ProcessAlias { payload }) => visit(m, *payload, b, true, seen),
                Some(Type::Resource {
                    kind:
                        ResourceKind::Rc { .. } | ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                    ..
                }) => a == b,
                Some(Type::Tuple(_) | Type::Struct { .. } | Type::ProcessShape { .. }) => {
                    if let (Some(af), Some(bf)) = (fields(m, a), fields(m, b)) {
                        m.source_identity(a) == m.source_identity(b)
                            && af.len() == bf.len()
                            && af.iter().zip(bf).all(|(a, b)| {
                                visit(
                                    m,
                                    *a,
                                    *b,
                                    descriptor && m.ownership(*a) == Ownership::Linear,
                                    seen,
                                )
                            })
                    } else {
                        false
                    }
                }
                Some(Type::Adt { .. } | Type::OwnedAdt { .. }) => {
                    if let (Some(av), Some(bv)) = (variants(m, a), variants(m, b)) {
                        m.source_identity(a) == m.source_identity(b)
                            && av.len() == bv.len()
                            && av.iter().zip(bv).all(|(a, b)| {
                                a.name == b.name
                                    && a.fields.len() == b.fields.len()
                                    && a.fields.iter().zip(&b.fields).all(|(a, b)| {
                                        visit(
                                            m,
                                            *a,
                                            *b,
                                            descriptor && m.ownership(*a) == Ownership::Linear,
                                            seen,
                                        )
                                    })
                            })
                    } else {
                        false
                    }
                }
                Some(_) => a == b && intrinsics::copy_payload(m, a),
                None => false,
            };
            seen.remove(&(a, b, descriptor));
            result
        }
        visit(self, actual, output, false, &mut Default::default())
    }
    pub fn cloned_payload_type(&mut self, ty: TypeId) -> TypeId {
        fn clone_type(
            m: &mut Module,
            ty: TypeId,
            cache: &mut std::collections::BTreeMap<TypeId, TypeId>,
        ) -> TypeId {
            if let Some(output) = cache.get(&ty) {
                return *output;
            }
            if let Some(index) =
                (0..m.types.len()).find(|i| m.payload_clone_matches(ty, TypeId(*i)))
            {
                return TypeId(index);
            }
            let layout = m.descriptor_layout(ty);
            match layout {
                Type::Tuple(fields)
                | Type::Struct { fields, .. }
                | Type::ProcessShape { fields, .. } => {
                    let fields = fields
                        .into_iter()
                        .map(|t| clone_type(m, t, cache))
                        .collect();
                    m.process_shape(m.source_identity(ty), fields)
                }
                Type::Adt { mut variants, .. } | Type::OwnedAdt { mut variants, .. } => {
                    let payload = m.source_identity(ty);
                    // Reserve before descending: a shell edge can close the
                    // finite graph without recursively expanding its layout.
                    let output = TypeId(m.types.len());
                    m.types.push(Type::OwnedAdt {
                        payload,
                        variants: vec![],
                    });
                    cache.insert(ty, output);
                    for v in &mut variants {
                        for field in &mut v.fields {
                            *field = clone_type(m, *field, cache);
                        }
                    }
                    m.types[output.0] = Type::OwnedAdt { payload, variants };
                    output
                }
                _ => ty,
            }
        }
        clone_type(self, ty, &mut Default::default())
    }
    pub fn process_result(&mut self, ty: TypeId) -> TypeId {
        if self.ownership(ty) == Ownership::Linear {
            self.intern_type(Type::ProcessAlias { payload: ty })
        } else {
            ty
        }
    }
    pub fn process_shape(&mut self, payload: TypeId, fields: Vec<TypeId>) -> TypeId {
        if matches!(self.types.get(payload.0), Some(Type::Tuple(original) | Type::Struct { fields: original, .. }) if original == &fields)
        {
            payload
        } else {
            self.intern_type(Type::ProcessShape { payload, fields })
        }
    }
    /// Keep returned descriptor aliases separate from independently allocated owners.
    /// Resize and clone create unique new bodies; reading never creates a unique alias.
    pub fn process_array_result(
        &mut self,
        intrinsic: IntrinsicId,
        arguments: &[TypeId],
    ) -> Option<TypeId> {
        let declaration = self.intrinsics.get(intrinsic.0)?.clone();
        let (operation, array, _) = decode_array_intrinsic(&declaration)?;
        if arguments.len() != declaration.signature.parameters.len()
            || !arguments
                .iter()
                .zip(&declaration.signature.parameters)
                .all(|(actual, expected)| {
                    self.source_identity(*actual) == self.source_identity(*expected)
                })
            || !arguments
                .iter()
                .any(|t| matches!(self.types.get(t.0), Some(Type::ProcessAlias { .. })))
        {
            return None;
        }
        // A slot receives an actual owning handle, never a process alias or a
        // different payload-rights layout hidden by source identity erasure.
        if operation == ArrayIntrinsic::Set
            && arguments.get(2) != declaration.signature.parameters.get(2)
        {
            return None;
        }
        let result = match operation {
            ArrayIntrinsic::Get | ArrayIntrinsic::ShareGet | ArrayIntrinsic::Len => {
                let Type::Tuple(fields) = self.types.get(declaration.signature.result.0)? else {
                    return None;
                };
                let second = *fields.get(1)?;
                self.process_shape(declaration.signature.result, vec![arguments[0], second])
            }
            ArrayIntrinsic::Clone | ArrayIntrinsic::ShareClone => {
                self.process_shape(declaration.signature.result, vec![arguments[0], array])
            }
            ArrayIntrinsic::CopyRange => self.process_shape(
                declaration.signature.result,
                vec![*arguments.first()?, *arguments.get(2)?],
            ),
            ArrayIntrinsic::Set | ArrayIntrinsic::PrefixCheck => arguments[0],
            ArrayIntrinsic::Resize | ArrayIntrinsic::Free | ArrayIntrinsic::VecFree => {
                declaration.signature.result
            }
            ArrayIntrinsic::New => return None,
        };
        Some(result)
    }
    pub fn process_io_result(
        &mut self,
        intrinsic: IntrinsicId,
        arguments: &[TypeId],
    ) -> Option<TypeId> {
        let declaration = self.intrinsics.get(intrinsic.0)?.clone();
        let (operation, _) = decode_io_intrinsic(&declaration)?;
        let owner_index = match operation {
            IoIntrinsic::Open => 0,
            IoIntrinsic::Read
            | IoIntrinsic::Write
            | IoIntrinsic::Send
            | IoIntrinsic::StandardRead
            | IoIntrinsic::StandardWrite => 1,
            _ => return None,
        };
        if arguments.len() != declaration.signature.parameters.len()
            || !arguments
                .iter()
                .zip(&declaration.signature.parameters)
                .all(|(actual, expected)| {
                    self.source_identity(*actual) == self.source_identity(*expected)
                })
            || !matches!(
                self.types.get(arguments.get(owner_index)?.0),
                Some(Type::ProcessAlias { .. } | Type::ProcessShape { .. } | Type::OwnedAdt { .. })
            )
        {
            return None;
        }
        let Type::Tuple(fields) = self.types.get(declaration.signature.result.0)? else {
            return None;
        };
        let mut fields = fields.clone();
        let result_index = if operation == IoIntrinsic::Open || fields.len() == 2 {
            0
        } else {
            1
        };
        fields[result_index] = arguments[owner_index];
        Some(self.process_shape(declaration.signature.result, fields))
    }
    pub fn constant(&mut self, value: Constant) -> ConstantId {
        let id = ConstantId(self.constants.len());
        self.constants.push(value);
        id
    }
    pub fn intrinsic(&mut self, value: Intrinsic) -> IntrinsicId {
        let id = IntrinsicId(self.intrinsics.len());
        self.intrinsics.push(value);
        id
    }
    pub fn function(
        &mut self,
        name: impl Into<String>,
        signature: Signature,
        target: Target,
    ) -> FunctionId {
        let id = FunctionId(self.functions.len());
        self.functions.push(Function {
            name: name.into(),
            signature,
            target,
            entry: BlockId {
                function: id,
                index: 0,
            },
            regions: vec![],
            blocks: vec![],
            origin: Origin::generated("function"),
        });
        id
    }
}
#[cfg(test)]
mod tests;

#[cfg(test)]
mod ownership_tests;

#[cfg(test)]
mod adt_tests;

mod owned_slots;
pub use owned_slots::is_arena_identity;
pub use owned_slots::{SlotsIntrinsic, decode_slots_intrinsic};
