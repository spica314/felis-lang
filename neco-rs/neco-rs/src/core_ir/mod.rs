//! Independent, typed SSA IR. This is not yet the compiler's lowering path.
//! Consumers must accept `VerifiedModule`; mutation requires verification again.
mod builder;
mod dump;
mod ownership;
mod verify;
pub use ownership::{ArrayIntrinsic, OwnedVerifiedModule, Ownership, verify_owned};

pub use builder::FunctionBuilder;
pub use verify::{Diagnostic, ErrorKind, VerifiedModule, verify};

macro_rules! global_id {
    ($($name:ident),*) => {$(
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(pub usize);
    )*};
}
global_id!(FunctionId, TypeId, IntrinsicId, ConstantId);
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
    Array { length: usize },
    ArrayVl,
    ArrayVlPtx,
    PathBuf,
    Adt { name: String },
    Rc { name: String },
    CudaDevice,
    CudaContext,
    CudaModule,
    CudaFunction,
    CudaDevicePtr,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    Unit,
    Bool,
    I32,
    I64,
    U8,
    F32,
    Tuple(Vec<TypeId>),
    /// Qualified declaration name supplies nominal identity, including empty structs.
    Struct {
        name: String,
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
pub enum Constant {
    Unit,
    Bool(bool),
    I32(i32),
    I64(i64),
    U8(u8),
    F32Bits(u32),
}
impl Constant {
    pub fn ty(&self) -> Type {
        match self {
            Self::Unit => Type::Unit,
            Self::Bool(_) => Type::Bool,
            Self::I32(_) => Type::I32,
            Self::I64(_) => Type::I64,
            Self::U8(_) => Type::U8,
            Self::F32Bits(_) => Type::F32,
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
    Shl,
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
            (Type::I32, _) => true,
            (Type::I64, Target::Cpu) | (Type::U8, Target::Cpu) => {
                matches!(self, Add | Sub | Mul | Div | Rem)
            }
            (Type::I64, Target::Ptx) | (Type::F32, _) => matches!(self, Add | Sub | Mul | Div),
            _ => false,
        }
    }
}
pub fn comparison_allowed(ty: &Type, target: Target) -> bool {
    matches!(ty, Type::I32 | Type::F32)
        || (target == Target::Cpu && matches!(ty, Type::I64 | Type::U8))
}
pub fn conversion_allowed(from: &Type, to: &Type, target: Target) -> bool {
    let numeric = |t: &Type| matches!(t, Type::I32 | Type::I64 | Type::U8 | Type::F32);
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
pub enum Operation {
    Constant(ConstantId),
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
    Aggregate(Vec<ValueId>),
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
            Self::Constant(_) => vec![],
            Self::Binary { lhs, rhs, .. } | Self::Compare { lhs, rhs, .. } => vec![*lhs, *rhs],
            Self::Sqrt(v) | Self::Convert(v) | Self::Load(v) => vec![*v],
            Self::Aggregate(v)
            | Self::Call { arguments: v, .. }
            | Self::Intrinsic { arguments: v, .. } => v.clone(),
            Self::Project { aggregate, .. } => vec![*aggregate],
            Self::LocalAllocInit { initial, .. } => vec![*initial],
            Self::Store { reference, value } => vec![*reference, *value],
        }
    }
    /// Effects alone never prove termination or permit elimination/motion.
    pub fn effects(&self, module: &Module) -> Effects {
        match self {
            Self::Call { .. } => Effects::UNKNOWN_CALL,
            Self::Intrinsic { intrinsic, .. } => module
                .intrinsics
                .get(intrinsic.0)
                .map_or(Effects::UNKNOWN_CALL, |i| i.effects),
            Self::LocalAllocInit { .. } => Effects {
                allocates: true,
                writes_memory: true,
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
            Self::Br(e) => e.arguments.clone(),
            Self::CondBr { condition, yes, no } => std::iter::once(*condition)
                .chain(yes.arguments.iter().copied())
                .chain(no.arguments.iter().copied())
                .collect(),
            Self::Return { value, .. } => vec![*value],
            Self::NonReturning { arguments, .. } => arguments.clone(),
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
#[derive(Debug, Clone, Default)]
pub struct Module {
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
