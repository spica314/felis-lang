use super::*;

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
