use super::TypeId;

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
            (Type::U8, Target::Cpu) => matches!(self, Add | Sub | Mul | Div | Rem),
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
