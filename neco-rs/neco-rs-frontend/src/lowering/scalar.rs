use crate::primitives::ComparisonKind;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarType {
    I32,
    I64,
    U32,
    U64,
    F32,
    U8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarBinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Xor,
    Shl,
    Shr,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarUnaryOp {
    Sqrt,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarPrimitive {
    Binary {
        ty: ScalarType,
        op: ScalarBinaryOp,
    },
    Unary {
        ty: ScalarType,
        op: ScalarUnaryOp,
    },
    Conversion {
        source: ScalarType,
        dest: ScalarType,
    },
    Comparison {
        ty: ScalarType,
        kind: ComparisonKind,
    },
}

impl ScalarType {
    pub(super) fn core(self) -> crate::core_ir::Type {
        use crate::core_ir::Type;
        match self {
            Self::I32 => Type::I32,
            Self::I64 => Type::I64,
            Self::U32 => Type::U32,
            Self::U64 => Type::U64,
            Self::F32 => Type::F32,
            Self::U8 => Type::U8,
        }
    }
}
impl ScalarBinaryOp {
    pub fn core(self) -> crate::core_ir::BinaryOp {
        use crate::core_ir::BinaryOp as B;
        match self {
            Self::Add => B::Add,
            Self::Sub => B::Sub,
            Self::Mul => B::Mul,
            Self::Div => B::Div,
            Self::Mod => B::Rem,
            Self::Xor => B::Xor,
            Self::Shl => B::Shl,
            Self::Shr => B::Shr,
        }
    }
}
pub(super) fn ptx_primitive_allowed(name: &str, primitive: ScalarPrimitive) -> bool {
    use crate::core_ir::{self as c, Target};
    match primitive {
        ScalarPrimitive::Binary { ty, op } => op.core().allows(&ty.core(), Target::Ptx),
        ScalarPrimitive::Comparison { ty, .. } => c::comparison_allowed(&ty.core(), Target::Ptx),
        ScalarPrimitive::Unary {
            ty: ScalarType::F32,
            ..
        } => true,
        ScalarPrimitive::Unary { .. } => false,
        ScalarPrimitive::Conversion { source, dest } => {
            matches!(name, "f32_from_bits_i32" | "i32_bits_from_f32")
                || c::conversion_allowed(&source.core(), &dest.core(), Target::Ptx)
        }
    }
}
impl ScalarPrimitive {
    pub(super) fn arity(self) -> usize {
        match self {
            Self::Binary { .. } | Self::Comparison { .. } => 2,
            Self::Unary { .. } | Self::Conversion { .. } => 1,
        }
    }
}

pub fn scalar_primitive(name: &str) -> Option<ScalarPrimitive> {
    if name == "f32_from_bits_i32" {
        return Some(ScalarPrimitive::Conversion {
            source: ScalarType::I32,
            dest: ScalarType::F32,
        });
    }
    if name == "i32_bits_from_f32" {
        return Some(ScalarPrimitive::Conversion {
            source: ScalarType::F32,
            dest: ScalarType::I32,
        });
    }
    let (ty, suffix) = scalar_prefix(name)?;
    match (ty, suffix) {
        (_, "add") => binary(ty, ScalarBinaryOp::Add),
        (_, "sub") => binary(ty, ScalarBinaryOp::Sub),
        (_, "mul") => binary(ty, ScalarBinaryOp::Mul),
        (
            ScalarType::I32 | ScalarType::I64 | ScalarType::U32 | ScalarType::U64 | ScalarType::U8,
            "div",
        ) => binary(ty, ScalarBinaryOp::Div),
        (ScalarType::F32, "div") => binary(ty, ScalarBinaryOp::Div),
        (
            ScalarType::I32 | ScalarType::I64 | ScalarType::U32 | ScalarType::U64 | ScalarType::U8,
            "mod",
        ) => binary(ty, ScalarBinaryOp::Mod),
        (ScalarType::I32 | ScalarType::I64 | ScalarType::U32 | ScalarType::U64, "xor") => {
            binary(ty, ScalarBinaryOp::Xor)
        }
        (ScalarType::I32 | ScalarType::I64 | ScalarType::U32 | ScalarType::U64, "shl") => {
            binary(ty, ScalarBinaryOp::Shl)
        }
        (ScalarType::I32 | ScalarType::I64 | ScalarType::U32 | ScalarType::U64, "shr") => {
            binary(ty, ScalarBinaryOp::Shr)
        }
        (ScalarType::F32, "sqrt") => Some(ScalarPrimitive::Unary {
            ty,
            op: ScalarUnaryOp::Sqrt,
        }),
        _ if suffix.starts_with("from_") => {
            let source = scalar_type(&suffix["from_".len()..])?;
            if source == ty
                || (matches!(source, ScalarType::U32 | ScalarType::U64) && ty == ScalarType::F32)
                || (matches!(ty, ScalarType::U32 | ScalarType::U64) && source == ScalarType::F32)
            {
                return None;
            }
            Some(ScalarPrimitive::Conversion { source, dest: ty })
        }
        _ => comparison_kind(suffix).map(|kind| ScalarPrimitive::Comparison { ty, kind }),
    }
}

fn binary(ty: ScalarType, op: ScalarBinaryOp) -> Option<ScalarPrimitive> {
    Some(ScalarPrimitive::Binary { ty, op })
}

fn scalar_prefix(name: &str) -> Option<(ScalarType, &str)> {
    for (prefix, ty) in [
        ("i32_", ScalarType::I32),
        ("i64_", ScalarType::I64),
        ("u32_", ScalarType::U32),
        ("u64_", ScalarType::U64),
        ("f32_", ScalarType::F32),
        ("u8_", ScalarType::U8),
    ] {
        if let Some(suffix) = name.strip_prefix(prefix) {
            return Some((ty, suffix));
        }
    }
    None
}

fn scalar_type(name: &str) -> Option<ScalarType> {
    match name {
        "i32" => Some(ScalarType::I32),
        "i64" => Some(ScalarType::I64),
        "u32" => Some(ScalarType::U32),
        "u64" => Some(ScalarType::U64),
        "f32" => Some(ScalarType::F32),
        "u8" => Some(ScalarType::U8),
        _ => None,
    }
}

fn comparison_kind(suffix: &str) -> Option<ComparisonKind> {
    match suffix {
        "eq" => Some(ComparisonKind::Eq),
        "lte" => Some(ComparisonKind::Lte),
        "lt" => Some(ComparisonKind::Lt),
        "gte" => Some(ComparisonKind::Gte),
        "gt" => Some(ComparisonKind::Gt),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::{ScalarBinaryOp, ScalarPrimitive, ScalarType, ScalarUnaryOp, scalar_primitive};
    use crate::primitives::ComparisonKind;

    #[test]
    fn scalar_primitive_describes_comparisons_by_suffix() {
        assert_eq!(
            scalar_primitive("i32_lte"),
            Some(ScalarPrimitive::Comparison {
                ty: ScalarType::I32,
                kind: ComparisonKind::Lte
            })
        );
        assert_eq!(
            scalar_primitive("u8_gt"),
            Some(ScalarPrimitive::Comparison {
                ty: ScalarType::U8,
                kind: ComparisonKind::Gt
            })
        );
    }

    #[test]
    fn scalar_primitive_describes_arithmetic_and_special_ops() {
        assert_eq!(
            scalar_primitive("i64_mod"),
            Some(ScalarPrimitive::Binary {
                ty: ScalarType::I64,
                op: ScalarBinaryOp::Mod
            })
        );
        assert_eq!(
            scalar_primitive("f32_sqrt"),
            Some(ScalarPrimitive::Unary {
                ty: ScalarType::F32,
                op: ScalarUnaryOp::Sqrt
            })
        );
    }

    #[test]
    fn scalar_primitive_describes_conversions() {
        assert_eq!(
            scalar_primitive("f32_from_u8"),
            Some(ScalarPrimitive::Conversion {
                source: ScalarType::U8,
                dest: ScalarType::F32
            })
        );
    }

    #[test]
    fn scalar_primitive_rejects_unsupported_type_operation_pairs() {
        assert_eq!(scalar_primitive("f32_mod"), None);
        assert_eq!(scalar_primitive("u8_shl"), None);
        assert_eq!(scalar_primitive("i32_sqrt"), None);
        assert_eq!(scalar_primitive("i64_from_i64"), None);
    }
}
