//! Typed SSA IR used by the verified normal CPU source pipeline.
//! Consumers must accept `VerifiedModule`; mutation requires verification again.
mod source;
pub use source::{SourceFileId, SourceMap, SourceOrigin, SourceSpan, SourceSubject, SourceText};
mod artifacts;
pub use artifacts::StaticData;
mod builder;
mod cuda;
mod dump;
mod intrinsics;
mod io;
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
pub use verify::verify_target_type;
pub use verify::{Diagnostic, ErrorKind, VerifiedModule, verify};

macro_rules! global_id {
    ($($name:ident),*) => {$(
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(pub usize);
    )*};
}
global_id!(FunctionId, TypeId, IntrinsicId, ConstantId, DataId);
macro_rules! local_id {
    ($($name:ident),*) => {$(
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name { pub function: FunctionId, pub index: usize }
    )*};
}
local_id!(BlockId, ValueId, RegionId);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Target {
    Cpu,
    Ptx,
}
/// Numerical behavior is inherited from the corresponding existing emitter.
/// These profiles do not authorize constant folding or fast-math.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NumericProfile {
    X86Sse,
    PtxRn,
}
impl Target {
    pub fn numeric_profile(self) -> NumericProfile {
        match self {
            Self::Cpu => NumericProfile::X86Sse,
            Self::Ptx => NumericProfile::PtxRn,
        }
    }
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Access {
    ReadOnly,
    ReadWrite,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AddressSpace {
    CpuLocal,
    CpuHeap,
    PtxGlobal,
}
impl AddressSpace {
    pub fn target(self) -> Target {
        match self {
            Self::CpuLocal | Self::CpuHeap => Target::Cpu,
            Self::PtxGlobal => Target::Ptx,
        }
    }
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResourceKind {
    Array {
        length: usize,
    },
    ArrayVl,
    OwnedSlots,
    ArrayVlPtx,
    /// Linear device pointer capability; never a host allocation owner.
    DeviceView,
    /// Per-thread capability for CTA-local static storage.
    SharedView,
    PathBuf,
    Adt {
        name: String,
    },
    Rc {
        name: String,
    },
    CudaDevice,
    CudaContext,
    CudaModule,
    CudaFunction,
    CudaDevicePtr,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    /// Uninhabited function result; never an SSA value or storage layout.
    Never,
    Unit,
    Bool,
    I32,
    I64,
    U32,
    U64,
    U8,
    F32,
    /// Copy reference to immutable artifact bytes; no owning array descriptor.
    StaticBytes,
    /// Linear Linux file/socket owner; acquisition errors carry no owner.
    FileDescriptor,
    /// Copy standard stream capability without close rights.
    StandardDescriptor,
    Tuple(Vec<TypeId>),
    /// Qualified declaration name supplies nominal identity, including empty structs.
    Struct {
        name: String,
        fields: Vec<TypeId>,
    },
    /// Concrete nominal sum type. Variants retain their declared field types.
    /// Copy variants are inline; linear variants own a heap shell.
    Adt {
        name: String,
        arguments: Vec<TypeId>,
        variants: Vec<Variant>,
    },
    /// Owning nominal ADT shell with each variant's actual payload graph.
    /// Its source identity is retained separately; even descriptor-only fields
    /// do not make this newly allocated shell Copy.
    OwnedAdt {
        payload: TypeId,
        variants: Vec<Variant>,
    },
    /// Copy handle to an immutable, process-lifetime payload; payload identity is retained.
    LeakBox {
        payload: TypeId,
    },
    /// Immutable payload view scoped to a synchronous Rc read callback.
    /// Views cannot be returned, stored in aggregates, or converted to owners.
    PayloadView {
        payload: TypeId,
    },
    /// Copy descriptor alias whose allocation belongs to the process, not a unique local.
    /// Explicit alias operations preserve legacy global snapshots, including repeated free.
    ProcessAlias {
        payload: TypeId,
    },
    /// Linear runtime choice between an owner and a borrowed process Rc.
    /// CPU ABI is (pointer, case-and-release-right); cases keep exact callback layouts.
    RcAlternative {
        payload: TypeId,
        handles: Vec<TypeId>,
    },
    /// Runtime fields retain their individual aliases/owners and the original nominal layout.
    ProcessShape {
        payload: TypeId,
        fields: Vec<TypeId>,
    },
    Ref {
        pointee: TypeId,
        access: Access,
        space: AddressSpace,
    },
    Resource {
        kind: ResourceKind,
        arguments: Vec<TypeId>,
    },
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Variant {
    pub name: String,
    pub fields: Vec<TypeId>,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Constant {
    Unit,
    Bool(bool),
    I32(i32),
    I64(i64),
    U32(u32),
    U64(u64),
    U8(u8),
    F32Bits(u32),
    StandardDescriptor(i32),
}
impl Constant {
    pub fn ty(&self) -> Type {
        match self {
            Self::Unit => Type::Unit,
            Self::Bool(_) => Type::Bool,
            Self::I32(_) => Type::I32,
            Self::I64(_) => Type::I64,
            Self::U32(_) => Type::U32,
            Self::U64(_) => Type::U64,
            Self::U8(_) => Type::U8,
            Self::F32Bits(_) => Type::F32,
            Self::StandardDescriptor(_) => Type::StandardDescriptor,
        }
    }
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Signature {
    pub parameters: Vec<TypeId>,
    pub result: TypeId,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceLocation {
    pub file: String,
    pub line: usize,
    pub column: usize,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Origin {
    pub source: Option<SourceLocation>,
    pub operation: String,
}
impl Origin {
    pub fn generated(operation: impl Into<String>) -> Self {
        Self {
            source: None,
            operation: operation.into(),
        }
    }
}
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Effects {
    pub reads_memory: bool,
    pub writes_memory: bool,
    pub allocates: bool,
    pub frees: bool,
    pub may_trap: bool,
    pub external: bool,
    pub non_returning: bool,
}
impl Effects {
    pub const UNKNOWN_CALL: Self = Self {
        reads_memory: true,
        writes_memory: true,
        allocates: true,
        frees: true,
        may_trap: true,
        external: true,
        non_returning: false,
    };
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Namespace {
    LinuxIo,
    LeakBox,
    OwnedSlots,
    PathBuf,
    Array,
    Rc,
    Cuda,
    Ptx,
}
/// Additional constraints are checked on the declaration, not trusted strings.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Constraint {
    Reference {
        parameter: usize,
        access: Access,
        space: AddressSpace,
    },
    ArrayElement {
        array: usize,
        element: TypeId,
    },
}
#[derive(Debug, Clone)]
pub struct Intrinsic {
    pub namespace: Namespace,
    pub name: String,
    pub signature: Signature,
    pub targets: Vec<Target>,
    pub effects: Effects,
    pub constraints: Vec<Constraint>,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Xor,
    /// i64 counts are masked to their low 6 bits on both targets.
    /// i32 retains the target numeric profile.
    Shl,
    /// Logical zero-fill shift with the same count contract as Shl.
    Shr,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Comparison {
    Eq,
    Lt,
    Le,
    Gt,
    Ge,
}
/// The allowed binary operation/type/target table mirrors the current emitters.
impl BinaryOp {
    pub fn allows(self, ty: &Type, target: Target) -> bool {
        use BinaryOp::*;
        match (ty, target) {
            (Type::I32 | Type::U32 | Type::U64, _) => true,
            (Type::I64, Target::Cpu) => true,
            (Type::U8, Target::Cpu) => {
                matches!(self, Add | Sub | Mul | Div | Rem)
            }
            (Type::I64, Target::Ptx) => matches!(self, Add | Sub | Mul | Div | Xor | Shl | Shr),
            (Type::F32, _) => matches!(self, Add | Sub | Mul | Div),
            _ => false,
        }
    }
}
pub fn comparison_allowed(ty: &Type, target: Target) -> bool {
    matches!(ty, Type::I32 | Type::U32 | Type::U64 | Type::F32)
        || (target == Target::Cpu && matches!(ty, Type::I64 | Type::U8))
}
pub fn conversion_allowed(from: &Type, to: &Type, target: Target) -> bool {
    let numeric = |t: &Type| {
        matches!(
            t,
            Type::I32 | Type::I64 | Type::U32 | Type::U64 | Type::U8 | Type::F32
        )
    };
    let unsigned = |t: &Type| matches!(t, Type::U32 | Type::U64);
    if unsigned(from) || unsigned(to) {
        return from != to
            && numeric(from)
            && numeric(to)
            && *from != Type::F32
            && *to != Type::F32;
    }
    from != to
        && numeric(from)
        && numeric(to)
        && (target == Target::Cpu
            || matches!((from, to), (Type::I32, Type::F32) | (Type::F32, Type::I32)))
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Value {
    pub id: ValueId,
    pub ty: TypeId,
}
#[derive(Debug, Clone)]
pub struct VariantProjection {
    /// None projects a tuple/struct field; Some checks an ADT ancestor tag.
    pub variant: Option<usize>,
    pub field: usize,
}
#[derive(Debug, Clone)]
pub enum Operation {
    /// Preserve an owning shell or process descriptor while widening child masks.
    /// Physical payload and cleanup obligations are retained; narrowing is forbidden.
    WidenPayload(ValueId),
    /// Package an owning Rc for homogeneous storage; object callbacks retain its actual graph.
    RcStorage(ValueId),
    /// Package an owning Rc or process alias, without retaining or changing rights.
    RcAlternative(ValueId),
    /// Release only the recorded owning alternative, using its actual descriptor.
    RcAlternativeRelease(ValueId),
    /// Change the finite case table without changing a handle's release bit.
    RcAlternativeRemap {
        value: ValueId,
        cases: Vec<usize>,
    },
    Constant(ConstantId),
    /// Transfer a unique allocation into the explicit process lifetime.
    ProcessBind(ValueId),
    ProcessArray {
        intrinsic: IntrinsicId,
        arguments: Vec<ValueId>,
    },
    /// Typed host descriptor transfer; device ownership remains linear.
    ProcessCuda {
        intrinsic: IntrinsicId,
        arguments: Vec<ValueId>,
    },
    ProcessIo {
        intrinsic: IntrinsicId,
        arguments: Vec<ValueId>,
    },
    /// Return the original descriptor and one newly retained, unique share.
    ProcessRcShare(ValueId),
    /// Clone the payload while returning the original descriptor snapshot.
    ProcessRcRead {
        value: ValueId,
        clone: FunctionId,
    },
    ProcessRcRelease {
        value: ValueId,
        drop: FunctionId,
    },
    ProcessVariantTagAt {
        value: ValueId,
        path: Vec<VariantProjection>,
    },
    /// Free the shell and expose child descriptor snapshots, never unique owners.
    ProcessVariantUnpack {
        value: ValueId,
        variant: usize,
    },
    ProcessVariant {
        variant: usize,
        fields: Vec<ValueId>,
    },
    ProcessAggregate(Vec<ValueId>),
    ProcessProject {
        aggregate: ValueId,
        field: usize,
    },
    StaticData(DataId),
    StaticBytesLen(ValueId),
    StaticBytesGet {
        bytes: ValueId,
        index: ValueId,
    },
    Binary {
        op: BinaryOp,
        lhs: ValueId,
        rhs: ValueId,
    },
    Compare {
        op: Comparison,
        lhs: ValueId,
        rhs: ValueId,
    },
    Sqrt(ValueId),
    Convert(ValueId),
    /// Exact i32/f32 bit reinterpretation, distinct from numeric conversion.
    Bitcast(ValueId),
    Aggregate(Vec<ValueId>),
    /// Construct exactly one nominal variant, consuming its linear fields.
    Variant {
        variant: usize,
        fields: Vec<ValueId>,
    },
    /// Inspect the tag while returning the original value: (ADT, i32).
    VariantTag(ValueId),
    /// Inspect a nested tag without decomposition. Every ancestor tag is
    /// checked; the root owner is returned with the observed i32 tag.
    VariantTagAt {
        value: ValueId,
        path: Vec<VariantProjection>,
    },
    /// Read a checked Copy projection and return the exact original root.
    /// Ancestor ADT tags are checked; no owner is decomposed or retained.
    CopyAt {
        value: ValueId,
        path: Vec<VariantProjection>,
    },
    /// Inspect a selected all-Copy variant without decomposing its owner.
    /// Result is (original root, selected field tuple); a wrong tag traps.
    VariantPeek {
        value: ValueId,
        variant: usize,
    },
    /// Snapshot Copy data, independently clone an array, or retain a child Rc.
    CloneView(ValueId),
    ViewProject {
        view: ValueId,
        field: usize,
    },
    ViewVariantTag(ValueId),
    ViewVariantField {
        view: ValueId,
        variant: usize,
        field: usize,
    },
    RcNew {
        payload: ValueId,
        clone: FunctionId,
        drop: FunctionId,
    },
    RcShare(ValueId),
    RcRead {
        value: ValueId,
        clone: FunctionId,
    },
    RcRelease {
        value: ValueId,
        drop: FunctionId,
    },
    /// Check the selected tag and consume the entire ADT into a field tuple.
    VariantUnpack {
        value: ValueId,
        variant: usize,
    },
    Project {
        aggregate: ValueId,
        field: usize,
    },
    Call {
        function: FunctionId,
        arguments: Vec<ValueId>,
    },
    Intrinsic {
        intrinsic: IntrinsicId,
        arguments: Vec<ValueId>,
    },
    LocalAllocInit {
        region: RegionId,
        initial: ValueId,
    },
    Load(ValueId),
    Store {
        reference: ValueId,
        value: ValueId,
    },
}
impl Operation {
    pub fn operands(&self) -> Vec<ValueId> {
        match self {
            Self::Constant(_) | Self::StaticData(_) => vec![],
            Self::StaticBytesLen(v) => vec![*v],
            Self::StaticBytesGet { bytes, index } => vec![*bytes, *index],
            Self::Binary { lhs, rhs, .. } | Self::Compare { lhs, rhs, .. } => vec![*lhs, *rhs],
            Self::RcAlternativeRelease(v)
            | Self::RcAlternative(v)
            | Self::RcStorage(v)
            | Self::WidenPayload(v)
            | Self::ProcessBind(v)
            | Self::Sqrt(v)
            | Self::Convert(v)
            | Self::Bitcast(v)
            | Self::Load(v)
            | Self::VariantTag(v)
            | Self::CloneView(v)
            | Self::ViewVariantTag(v)
            | Self::RcShare(v)
            | Self::ProcessRcShare(v) => vec![*v],
            Self::ViewProject { view, .. } | Self::ViewVariantField { view, .. } => vec![*view],
            Self::RcNew { payload, .. } => vec![*payload],
            Self::RcAlternativeRemap { value, .. }
            | Self::RcRead { value, .. }
            | Self::RcRelease { value, .. }
            | Self::ProcessRcRead { value, .. }
            | Self::ProcessRcRelease { value, .. }
            | Self::ProcessVariantTagAt { value, .. }
            | Self::ProcessVariantUnpack { value, .. } => vec![*value],
            Self::ProcessVariant { fields: v, .. }
            | Self::Variant { fields: v, .. }
            | Self::ProcessAggregate(v)
            | Self::ProcessArray { arguments: v, .. }
            | Self::ProcessIo { arguments: v, .. }
            | Self::ProcessCuda { arguments: v, .. }
            | Self::Aggregate(v)
            | Self::Call { arguments: v, .. }
            | Self::Intrinsic { arguments: v, .. } => v.clone(),
            Self::Project { aggregate, .. } | Self::ProcessProject { aggregate, .. } => {
                vec![*aggregate]
            }
            Self::CopyAt { value, .. }
            | Self::VariantPeek { value, .. }
            | Self::VariantUnpack { value, .. }
            | Self::VariantTagAt { value, .. } => vec![*value],
            Self::LocalAllocInit { initial, .. } => vec![*initial],
            Self::Store { reference, value } => vec![*reference, *value],
        }
    }
    /// Effects alone never prove termination or permit elimination/motion.
    pub fn effects(&self, module: &Module) -> Effects {
        match self {
            Self::Binary {
                op: BinaryOp::Div | BinaryOp::Rem,
                lhs,
                ..
            } if module.functions.get(lhs.function.0).is_some_and(|f| {
                f.blocks
                    .iter()
                    .flat_map(|b| {
                        b.parameters
                            .iter()
                            .chain(b.instructions.iter().map(|i| &i.result))
                    })
                    .find(|v| v.id == *lhs)
                    .is_some_and(|v| {
                        matches!(module.types.get(v.ty.0), Some(Type::U32 | Type::U64))
                    })
            }) =>
            {
                Effects {
                    may_trap: true,
                    ..Effects::default()
                }
            }

            Self::RcAlternativeRelease(_)
            | Self::Call { .. }
            | Self::RcRead { .. }
            | Self::RcRelease { .. }
            | Self::ProcessRcRead { .. }
            | Self::ProcessRcRelease { .. } => Effects::UNKNOWN_CALL,
            Self::RcNew { .. } | Self::CloneView(_) => Effects {
                reads_memory: true,
                writes_memory: true,
                allocates: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::RcShare(_) | Self::ProcessRcShare(_) => Effects {
                reads_memory: true,
                writes_memory: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::ViewProject { .. } | Self::ViewVariantTag(_) | Self::ViewVariantField { .. } => {
                Effects {
                    reads_memory: true,
                    may_trap: true,
                    ..Effects::default()
                }
            }
            Self::Variant { .. } | Self::ProcessVariant { .. } => Effects {
                allocates: true,
                writes_memory: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::CopyAt { .. }
            | Self::VariantPeek { .. }
            | Self::VariantTag(_)
            | Self::VariantTagAt { .. }
            | Self::ProcessVariantTagAt { .. } => Effects {
                reads_memory: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::VariantUnpack { .. } | Self::ProcessVariantUnpack { .. } => Effects {
                reads_memory: true,
                frees: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::Intrinsic { intrinsic, .. }
            | Self::ProcessArray { intrinsic, .. }
            | Self::ProcessIo { intrinsic, .. }
            | Self::ProcessCuda { intrinsic, .. } => module
                .intrinsics
                .get(intrinsic.0)
                .map_or(Effects::UNKNOWN_CALL, |i| i.effects),
            Self::LocalAllocInit { .. } => Effects {
                allocates: true,
                writes_memory: true,
                ..Effects::default()
            },
            Self::StaticBytesGet { .. } => Effects {
                reads_memory: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::Load(_) => Effects {
                reads_memory: true,
                ..Effects::default()
            },
            Self::Store { .. } => Effects {
                writes_memory: true,
                ..Effects::default()
            },
            _ => Effects::default(),
        }
    }
}
#[derive(Debug, Clone)]
pub struct Instruction {
    pub result: Value,
    pub operation: Operation,
    pub origin: Origin,
}
#[derive(Debug, Clone)]
pub struct Edge {
    pub block: BlockId,
    pub arguments: Vec<ValueId>,
    pub end_regions: Vec<RegionId>,
}
#[derive(Debug, Clone)]
pub enum Terminator {
    /// Explicit runtime trap with no normal successor.
    Trap {
        end_regions: Vec<RegionId>,
    },
    Br(Edge),
    CondBr {
        condition: ValueId,
        yes: Edge,
        no: Edge,
    },
    Return {
        value: ValueId,
        end_regions: Vec<RegionId>,
    },
    /// Direct non-returning function call, without a result or successor.
    CallNever {
        function: FunctionId,
        arguments: Vec<ValueId>,
        end_regions: Vec<RegionId>,
    },
    NonReturning {
        intrinsic: IntrinsicId,
        arguments: Vec<ValueId>,
        end_regions: Vec<RegionId>,
    },
}
impl Terminator {
    pub fn edges(&self) -> Vec<&Edge> {
        match self {
            Self::Br(e) => vec![e],
            Self::CondBr { yes, no, .. } => vec![yes, no],
            _ => vec![],
        }
    }
    pub fn operands(&self) -> Vec<ValueId> {
        match self {
            Self::Trap { .. } => vec![],
            Self::Br(e) => e.arguments.clone(),
            Self::CondBr { condition, yes, no } => std::iter::once(*condition)
                .chain(yes.arguments.iter().copied())
                .chain(no.arguments.iter().copied())
                .collect(),
            Self::Return { value, .. } => vec![*value],
            Self::NonReturning { arguments, .. } | Self::CallNever { arguments, .. } => {
                arguments.clone()
            }
        }
    }
}
#[derive(Debug, Clone)]
pub struct Block {
    pub parameters: Vec<Value>,
    pub instructions: Vec<Instruction>,
    pub terminator: Option<Terminator>,
    pub origin: Origin,
}
#[derive(Debug, Clone)]
pub struct Region {
    pub ty: TypeId,
    pub origin: Origin,
}
#[derive(Debug, Clone)]
pub struct Function {
    pub name: String,
    pub signature: Signature,
    pub target: Target,
    pub entry: BlockId,
    pub regions: Vec<Region>,
    pub blocks: Vec<Block>,
    pub origin: Origin,
}
/// Failure boundary for heap shells (Rc, ADT and immortal payloads).
/// Array contracts retain their own trap semantics independently.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum HeapSyscallFailure {
    #[default]
    Trap,
    Exit(i32),
}
#[derive(Debug, Clone, Default)]
pub struct Module {
    pub source_map: SourceMap,
    pub payload_callback_types: std::collections::BTreeMap<FunctionId, TypeId>,
    pub source_contexts: std::collections::BTreeMap<usize, String>,
    pub source_type_argument_counts: std::collections::BTreeMap<(usize, usize), usize>,
    pub source_node_counts: std::collections::BTreeMap<usize, usize>,
    pub source_node_links: std::collections::BTreeMap<SourceSubject, SourceSubject>,
    pub source_origins: std::collections::BTreeMap<SourceSubject, SourceOrigin>,
    pub heap_syscall_failure: HeapSyscallFailure,
    /// Verified type-specialized release callbacks for CPU Rc array slots.
    pub array_element_drops: std::collections::BTreeMap<TypeId, FunctionId>,
    pub types: Vec<Type>,
    pub constants: Vec<Constant>,
    pub intrinsics: Vec<Intrinsic>,
    pub functions: Vec<Function>,
}
impl Module {
    pub fn intern_type(&mut self, ty: Type) -> TypeId {
        if let Some(i) = self.types.iter().position(|t| *t == ty) {
            return TypeId(i);
        }
        let id = TypeId(self.types.len());
        self.types.push(ty);
        id
    }
    /// Actual product fields, preserving process descriptor/owner layouts.
    pub fn product_fields(&self, ty: TypeId) -> Option<&[TypeId]> {
        match self.types.get(ty.0)? {
            Type::ProcessAlias { payload } => self.product_fields(*payload),
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => Some(fields),
            Type::Unit => Some(&[]),
            _ => None,
        }
    }
    /// The source type of an explicit process descriptor. This never creates a unique owner.
    pub fn process_payload(&self, ty: TypeId) -> TypeId {
        match self.types.get(ty.0) {
            Some(
                Type::ProcessAlias { payload }
                | Type::ProcessShape { payload, .. }
                | Type::RcAlternative { payload, .. },
            ) => *payload,
            _ => ty,
        }
    }
    /// Source classification only; this never casts a descriptor to an owner.
    pub fn source_identity(&self, ty: TypeId) -> TypeId {
        fn visit(m: &Module, ty: TypeId, seen: &mut std::collections::BTreeSet<TypeId>) -> TypeId {
            let ty = m.process_payload(ty);
            if !seen.insert(ty) {
                return ty;
            }
            let normalized = match m.types.get(ty.0) {
                Some(Type::OwnedAdt { payload, .. }) => Some(*payload),
                Some(Type::Resource {
                    kind: ResourceKind::Rc { name },
                    arguments,
                }) => {
                    let args: Vec<_> = arguments.iter().map(|t| visit(m, *t, seen)).collect();
                    m.types.iter().position(|t| matches!(t,Type::Resource { kind: ResourceKind::Rc { name: n },arguments: a } if n == name && *a == args)).map(TypeId)
                }
                Some(Type::Tuple(fields)) => {
                    let fields: Vec<_> = fields.iter().map(|t| visit(m, *t, seen)).collect();
                    m.types
                        .iter()
                        .position(|t| matches!(t,Type::Tuple(original) if *original == fields))
                        .map(TypeId)
                }
                _ => None,
            };
            seen.remove(&ty);
            normalized.unwrap_or(ty)
        }
        visit(self, ty, &mut Default::default())
    }
    /// Only owning Rc roots with the same source identity and data-leaf ABI
    /// can use homogeneous storage; concrete callbacks remain in the object.
    pub fn rc_storage_compatible(&self, actual: TypeId, stored: TypeId) -> bool {
        #[derive(PartialEq, Eq)]
        enum Leaf {
            Scalar(TypeId),
            Tag,
            Pointer,
        }
        fn leaves(m: &Module, t: TypeId, out: &mut Vec<Leaf>) -> Option<()> {
            match m.types.get(t.0)? {
                Type::ProcessAlias { payload } => leaves(m, *payload, out)?,
                Type::Unit => {}
                Type::Tuple(fields)
                | Type::Struct { fields, .. }
                | Type::ProcessShape { fields, .. } => {
                    for field in fields {
                        leaves(m, *field, out)?;
                    }
                }
                Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }
                    if m.ownership(t) == Ownership::Copy =>
                {
                    out.push(Leaf::Tag); // tag
                    for variant in variants {
                        for field in &variant.fields {
                            leaves(m, *field, out)?;
                        }
                    }
                }
                Type::Adt { .. }
                | Type::OwnedAdt { .. }
                | Type::Resource {
                    kind: ResourceKind::Rc { .. },
                    ..
                }
                | Type::LeakBox { .. } => out.push(Leaf::Pointer), // pointer
                Type::Resource {
                    kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                    ..
                }
                | Type::StaticBytes => {
                    out.push(Leaf::Pointer);
                    out.push(Leaf::Tag); // length
                }
                Type::I32
                | Type::I64
                | Type::U32
                | Type::U64
                | Type::F32
                | Type::U8
                | Type::Bool => out.push(Leaf::Scalar(t)),
                _ => return None,
            }
            Some(())
        }
        let payload = |t: TypeId| match self.types.get(t.0) {
            Some(Type::Resource {
                kind: ResourceKind::Rc { .. },
                arguments,
            }) if arguments.len() == 1 => Some(arguments[0]),
            _ => None,
        };
        let (Some(a), Some(b)) = (payload(actual), payload(stored)) else {
            return false;
        };
        let mut al = vec![];
        let mut bl = vec![];
        self.source_identity(actual) == stored
            && self.ownership(actual) == Ownership::Linear
            && self.ownership(stored) == Ownership::Linear
            && leaves(self, a, &mut al).is_some()
            && leaves(self, b, &mut bl).is_some()
            && al == bl
    }
    /// Ordinary Rc remains Linear and retains its actual payload graph.
    pub fn rc_payload_graph(&mut self, original: TypeId, payload: TypeId) -> Option<TypeId> {
        let Type::Resource {
            kind: kind @ ResourceKind::Rc { .. },
            arguments,
        } = self.types.get(original.0)?.clone()
        else {
            return None;
        };
        if arguments.len() != 1
            || self.source_identity(payload) != self.source_identity(arguments[0])
        {
            return None;
        }
        Some(self.intern_type(Type::Resource {
            kind,
            arguments: vec![payload],
        }))
    }
    pub fn adt_payload_graph(
        &mut self,
        original: TypeId,
        variant: usize,
        fields: Vec<TypeId>,
    ) -> Option<TypeId> {
        let Type::Adt { mut variants, .. } = self.types.get(original.0)?.clone() else {
            return None;
        };
        let selected = variants.get_mut(variant)?;
        if selected.fields.len() != fields.len()
            || !selected
                .fields
                .iter()
                .zip(&fields)
                .all(|(a, b)| self.source_identity(*a) == self.source_identity(*b))
        {
            return None;
        }
        if selected.fields == fields {
            return Some(original);
        }
        selected.fields = fields;
        Some(self.intern_type(Type::OwnedAdt {
            payload: original,
            variants,
        }))
    }
    /// Check the monotone owner-to-descriptor transition inside an owning graph.
    pub fn payload_widening(&self, actual: TypeId, expected: TypeId) -> bool {
        fn visit(
            m: &Module,
            a: TypeId,
            b: TypeId,
            seen: &mut std::collections::BTreeSet<(TypeId, TypeId)>,
        ) -> bool {
            if a == b {
                return true;
            }
            if !seen.insert((a, b)) {
                return true;
            }
            let valid = match (m.types.get(a.0), m.types.get(b.0)) {
                (
                    Some(Type::RcAlternative { handles: a, .. }),
                    Some(Type::RcAlternative { handles: b, .. }),
                ) => a.len() == b.len() && a.iter().zip(b).all(|(a, b)| visit(m, *a, *b, seen)),
                (
                    Some(Type::ProcessAlias { payload: a }),
                    Some(Type::ProcessAlias { payload: b }),
                ) => visit(m, *a, *b, seen),
                (Some(_), Some(Type::ProcessAlias { payload })) if *payload == a => {
                    m.process_alias_supported(a)
                }
                (
                    Some(Type::Resource {
                        kind: ResourceKind::Rc { name: an },
                        arguments: aa,
                    }),
                    Some(Type::Resource {
                        kind: ResourceKind::Rc { name: bn },
                        arguments: ba,
                    }),
                ) => an == bn && aa.len() == 1 && ba.len() == 1 && visit(m, aa[0], ba[0], seen),
                (
                    Some(
                        Type::Tuple(af)
                        | Type::Struct { fields: af, .. }
                        | Type::ProcessShape { fields: af, .. },
                    ),
                    Some(Type::ProcessShape { fields: bf, .. }),
                ) => {
                    m.source_identity(a) == m.source_identity(b)
                        && af.len() == bf.len()
                        && af.iter().zip(bf).all(|(a, b)| visit(m, *a, *b, seen))
                }
                (
                    Some(Type::Adt { variants: av, .. } | Type::OwnedAdt { variants: av, .. }),
                    Some(Type::OwnedAdt { variants: bv, .. }),
                ) => {
                    m.source_identity(a) == m.source_identity(b)
                        && av.len() == bv.len()
                        && av.iter().zip(bv).all(|(a, b)| {
                            a.name == b.name
                                && a.fields.len() == b.fields.len()
                                && a.fields
                                    .iter()
                                    .zip(&b.fields)
                                    .all(|(a, b)| visit(m, *a, *b, seen))
                        })
                }
                _ => false,
            };
            seen.remove(&(a, b));
            valid
        }
        visit(self, actual, expected, &mut Default::default())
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
