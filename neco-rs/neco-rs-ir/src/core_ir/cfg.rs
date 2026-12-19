//! Control-flow graph and SSA node definitions for the Core IR.
use super::*;

macro_rules! local_id {
    ($($name:ident),*) => {$(
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name { pub function: FunctionId, pub index: usize }
    )*};
}
local_id!(BlockId, ValueId, RegionId);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Value {
    pub id: ValueId,
    pub ty: TypeId,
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
