use neco_rs_parser::{ArrowParameter, PathExpression, Term};

use crate::effect::Value;
use crate::ir::{ArrayElementType, ArrayKind, F32Expr, I32Expr, I64Expr, LoweredProgram, U8Expr};
use crate::{Error, Result};

#[derive(Debug, Clone, PartialEq, Eq)]
enum LoweredType {
    Unit,
    Tuple(Vec<LoweredType>),
    TypeUniverse,
    Rc(Box<LoweredType>),
    Nominal(String),
    AppliedNominal(String),
    ArrayVl(ArrayElementType),
    ArrayVlPtx(ArrayElementType),
    Array(ArrayElementType, usize),
    UnsizedArray(ArrayElementType),
}

pub(crate) fn validate_value_against_type(
    value: &Value,
    ty: &Term,
    program: &LoweredProgram,
) -> Result<()> {
    if let Value::StoredAdt { ty: actual, .. } = value
        && !same_type(actual, ty)
    {
        return Err(Error::Unsupported(
            "stored ADT type arguments mismatch".into(),
        ));
    }
    if let Value::CopyAdt { ty: actual, .. } = value {
        return if same_type(actual, ty) {
            Ok(())
        } else {
            Err(Error::Unsupported("copy ADT type mismatch".into()))
        };
    }
    if let Some(payload) = super::owned_rc::payload_type(ty) {
        return if matches!(value, Value::Rc { payload: actual, .. } if same_type(actual, payload)) {
            Ok(())
        } else {
            Err(Error::Unsupported("Rc payload type mismatch".into()))
        };
    }
    let expected = LoweredType::from_term(ty, false)?;
    if matches!(expected, LoweredType::Nominal(ref n) if n == "StaticBytes") {
        return if matches!(value, Value::StaticBytes { .. }) {
            Ok(())
        } else {
            Err(Error::Unsupported("expected StaticBytes".into()))
        };
    }
    validate_value_against_lowered_type(value, &expected, &render_term(ty), program)
}

impl LoweredType {
    fn from_term(ty: &Term, allow_unsized_array: bool) -> Result<Self> {
        if let Some(payload) = super::owned_rc::payload_type(ty) {
            return Ok(Self::Rc(Box::new(Self::from_term(payload, false)?)));
        }
        if is_type_universe_annotation(ty) {
            return Ok(Self::TypeUniverse);
        }

        if let Some(element_type) = parse_slice_type_annotation(ty)? {
            return Ok(Self::ArrayVl(element_type));
        }

        if let Some(element_type) = parse_ptx_slice_type_annotation(ty)? {
            return Ok(Self::ArrayVlPtx(element_type));
        }

        if let Some(element_type) = parse_ptx_owner_type_annotation(ty)? {
            return Ok(Self::ArrayVlPtx(element_type));
        }

        if let Some(element_type) = parse_unsized_array_type_annotation(ty)? {
            if allow_unsized_array {
                return Ok(Self::UnsizedArray(element_type));
            }
            return Err(Error::Unsupported(
                "`Array` type annotation must receive an element type and a constant i32 length"
                    .to_string(),
            ));
        }

        if let Some((element_type, len)) = parse_array_type_annotation(ty)? {
            return Ok(Self::Array(element_type, len));
        }

        match ty {
            Term::Group(inner) => Self::from_term(inner, allow_unsized_array),
            Term::Unit => Ok(Self::Unit),
            Term::Tuple(elements) => Ok(Self::Tuple(
                elements
                    .iter()
                    .map(|ty| Self::from_term(ty, false))
                    .collect::<Result<_>>()?,
            )),
            Term::Path(path)
                if path.token_keyword_package.is_none() && path.segments.len() == 1 =>
            {
                Ok(Self::Nominal(path.segments[0].lexeme.clone()))
            }
            Term::Application { callee, .. } => {
                let Term::Path(path) = callee.as_ref() else {
                    return Err(Error::Unsupported(format!(
                        "unsupported type annotation `{}`",
                        render_term(ty)
                    )));
                };
                if path.token_keyword_package.is_some() || path.segments.len() != 1 {
                    return Err(Error::Unsupported(format!(
                        "unsupported type annotation `{}`",
                        render_term(ty)
                    )));
                }
                Ok(Self::AppliedNominal(path.segments[0].lexeme.clone()))
            }
            _ => Err(Error::Unsupported(format!(
                "unsupported type annotation `{}`",
                render_term(ty)
            ))),
        }
    }
}

fn validate_value_against_lowered_type(
    value: &Value,
    expected: &LoweredType,
    display: &str,
    program: &LoweredProgram,
) -> Result<()> {
    if let LoweredType::Rc(payload) = expected {
        return if matches!(value, Value::Rc { payload: actual, .. } if LoweredType::from_term(actual, false).is_ok_and(|actual| actual == **payload))
        {
            Ok(())
        } else {
            Err(Error::Unsupported("Rc payload type mismatch".into()))
        };
    }
    if matches!(expected, LoweredType::Nominal(n) if n == "StaticBytes") {
        return if matches!(value, Value::StaticBytes { .. }) {
            Ok(())
        } else {
            Err(Error::Unsupported("expected StaticBytes".into()))
        };
    }
    if let Value::CopyAdt { ty, .. } = value {
        return if LoweredType::from_term(ty, false)? == *expected {
            Ok(())
        } else {
            Err(Error::Unsupported("copy ADT type mismatch".into()))
        };
    }
    if let Value::StoredAdt { ty, .. } = value {
        if &LoweredType::from_term(ty, false)? == expected {
            return Ok(());
        }
        return Err(Error::Unsupported("stored ADT type mismatch".into()));
    }
    if let LoweredType::Tuple(types) = expected {
        if let Value::Tuple(values) = value {
            if values.len() == types.len() {
                for (value, ty) in values.iter().zip(types) {
                    validate_value_against_lowered_type(value, ty, display, program)?;
                }
                return Ok(());
            }
        }
        return Err(Error::Unsupported(format!(
            "expected a value of type `{display}` but got {value:?}"
        )));
    }

    if matches!(expected, LoweredType::TypeUniverse) {
        return match value {
            Value::Type(term) if is_type_argument(term) => Ok(()),
            Value::Type(term) => Err(Error::Unsupported(format!(
                "expected a type argument but got `{}`",
                render_term(term)
            ))),
            _ => Err(Error::Unsupported(format!(
                "expected a type argument but got {value:?}"
            ))),
        };
    }

    if let LoweredType::ArrayVl(element_type) = expected {
        return match value {
            Value::Array {
                element_type: actual_element_type,
                kind: ArrayKind::Dynamic,
                ..
            } if actual_element_type == element_type => Ok(()),
            _ => Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            ))),
        };
    }

    if let LoweredType::ArrayVlPtx(element_type) = expected {
        return match value {
            Value::Array {
                element_type: actual_element_type,
                kind: ArrayKind::DeviceDynamic,
                ..
            } if actual_element_type == element_type => Ok(()),
            _ => Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            ))),
        };
    }

    if let LoweredType::Array(element_type, len) = expected {
        let Value::Array {
            slot,
            element_type: actual_element_type,
            kind: ArrayKind::Fixed,
        } = value
        else {
            return Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            )));
        };
        if actual_element_type != element_type {
            return Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            )));
        }
        let actual_len = program
            .arrays
            .iter()
            .find(|array| array.slot == *slot)
            .map(|array| array.len)
            .ok_or_else(|| {
                Error::Unsupported(format!("unknown array slot `{slot}` while checking type"))
            })?;
        if actual_len != *len {
            return Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            )));
        }
        return Ok(());
    }

    match expected {
        LoweredType::Unit => {
            if matches!(value, Value::Unit) {
                Ok(())
            } else {
                Err(Error::Unsupported(format!(
                    "expected a value of type `()` but got {value:?}"
                )))
            }
        }
        LoweredType::Nominal(type_name) => match type_name.as_str() {
            "i32" if matches!(value, Value::I32(_)) => Ok(()),
            "i64" if matches!(value, Value::I64(_)) => Ok(()),
            "f32" if matches!(value, Value::F32(_)) => Ok(()),
            "u8" if matches!(value, Value::U8(_)) => Ok(()),
            "bool" if matches!(value, Value::Bool(_)) => Ok(()),
            "FileDescriptor" if matches!(value, Value::FileDescriptor(_)) => Ok(()),
            "PathBuf" if matches!(value, Value::PathBuf { .. }) => Ok(()),
            type_name => match value {
                Value::Constructor(constructor) if constructor.type_name == *type_name => Ok(()),
                Value::Struct(struct_value) if struct_value.type_name == *type_name => Ok(()),
                _ => Err(Error::Unsupported(format!(
                    "expected a value of type `{display}` but got {value:?}"
                ))),
            },
        },
        LoweredType::AppliedNominal(type_name) => match value {
            Value::Constructor(constructor) if constructor.type_name == *type_name => Ok(()),
            Value::Struct(struct_value) if struct_value.type_name == *type_name => Ok(()),
            _ => Err(Error::Unsupported(format!(
                "expected a value of type `{display}` but got {value:?}"
            ))),
        },
        LoweredType::UnsizedArray(_) => Err(Error::Unsupported(format!(
            "unsupported type annotation `{display}`"
        ))),
        _ => Err(Error::Unsupported(format!(
            "unsupported type annotation `{display}`"
        ))),
    }
}

pub(super) fn is_type_universe_annotation(ty: &Term) -> bool {
    let Term::Application { callee, arguments } = ty else {
        return false;
    };
    let Term::Path(path) = callee.as_ref() else {
        return false;
    };
    path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && path.segments[0].lexeme == "Type"
        && arguments.len() == 1
        && matches!(arguments[0], Term::IntegerLiteral(_))
}

fn is_type_argument(term: &Term) -> bool {
    matches!(
        super::ungroup(term),
        Term::Tuple(_) | Term::Unit | Term::Path(_) | Term::Application { .. } | Term::Arrow(_)
    )
}
pub(super) fn parse_array_type_annotation(ty: &Term) -> Result<Option<(ArrayElementType, usize)>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if !is_simple_type_path(path, "Array") {
        return Ok(None);
    }

    let normalized = super::normalize_numeric_literal_arguments(arguments);
    let [element_type_term, len_term] = normalized.as_slice() else {
        return Err(Error::Unsupported(
            "`Array` type annotation must receive an element type and a constant i32 length"
                .to_string(),
        ));
    };

    let element_type = parse_array_element_type(element_type_term, "Array")?;
    let len = parse_array_length_term(len_term)?;
    let len = usize::try_from(len)
        .map_err(|_| Error::Unsupported("`Array` length must be non-negative".to_string()))?;

    Ok(Some((element_type, len)))
}

fn parse_unsized_array_type_annotation(ty: &Term) -> Result<Option<ArrayElementType>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if !is_simple_type_path(path, "Array") {
        return Ok(None);
    }

    let [element_type_term] = arguments.as_slice() else {
        return Ok(None);
    };

    parse_array_element_type(element_type_term, "Array").map(Some)
}

pub(super) fn parse_slice_type_annotation(ty: &Term) -> Result<Option<ArrayElementType>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if !is_simple_type_path(path, "ArrayVL") {
        return Ok(None);
    }
    let type_name = "ArrayVL";

    let [element_type_term] = arguments.as_slice() else {
        return Err(Error::Unsupported(format!(
            "`{type_name}` type annotation must receive exactly one element type"
        )));
    };

    parse_array_element_type(element_type_term, type_name).map(Some)
}

fn parse_ptx_slice_type_annotation(ty: &Term) -> Result<Option<ArrayElementType>> {
    parse_device_array_type_annotation(ty, "DeviceView")
}

fn parse_ptx_owner_type_annotation(ty: &Term) -> Result<Option<ArrayElementType>> {
    parse_device_array_type_annotation(ty, "ArrayVLPTX")
}

fn parse_device_array_type_annotation(
    ty: &Term,
    type_name: &str,
) -> Result<Option<ArrayElementType>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if !is_simple_type_path(path, type_name) {
        return Ok(None);
    }

    let [element_type_term] = arguments.as_slice() else {
        return Err(Error::Unsupported(format!(
            "`{type_name}` type annotation must receive exactly one element type"
        )));
    };

    parse_array_element_type(element_type_term, type_name).map(Some)
}

fn is_simple_type_path(path: &PathExpression, name: &str) -> bool {
    path.token_keyword_package.is_none()
        && path.segments.len() == 1
        && path.segments[0].lexeme == name
}

fn parse_array_element_type(term: &Term, type_name: &str) -> Result<ArrayElementType> {
    match term {
        Term::Path(path) if path.token_keyword_package.is_none() && path.segments.len() == 1 => {
            match path.segments[0].lexeme.as_str() {
                "i32" => Ok(ArrayElementType::I32),
                "i64" => Ok(ArrayElementType::I64),
                "f32" => Ok(ArrayElementType::F32),
                "u8" => Ok(ArrayElementType::U8),
                _ => Err(Error::Unsupported(format!(
                    "`{type_name}` element type must be `i32`, `i64`, `f32`, or `u8`"
                ))),
            }
        }
        _ => Err(Error::Unsupported(format!(
            "`{type_name}` element type must be a simple path"
        ))),
    }
}

fn parse_array_length_term(term: &Term) -> Result<i32> {
    match term {
        Term::Application { callee, arguments } => {
            let [suffix] = arguments.as_slice() else {
                return Err(Error::Unsupported(
                    "`Array` length must be an `i32` literal".to_string(),
                ));
            };
            let Term::IntegerLiteral(literal) = callee.as_ref() else {
                return Err(Error::Unsupported(
                    "`Array` length must be an `i32` literal".to_string(),
                ));
            };
            if !is_i32_suffix_term(suffix) {
                return Err(Error::Unsupported(
                    "`Array` length must be an `i32` literal".to_string(),
                ));
            }
            parse_bare_i32_literal(literal).map(|expr| match expr {
                I32Expr::Literal(value) => value,
                _ => unreachable!(),
            })
        }
        _ => Err(Error::Unsupported(
            "`Array` length must be an `i32` literal".to_string(),
        )),
    }
}

pub(super) fn parse_suffixed_i32_literal(literal: &str) -> Result<I32Expr> {
    let digits = literal.strip_suffix("i32").ok_or_else(|| {
        Error::Unsupported("integer literal must use the `i32` suffix".to_string())
    })?;
    Ok(I32Expr::Literal(parse_i32_digits(digits, literal)?))
}

pub(super) fn parse_bare_i32_literal(literal: &str) -> Result<I32Expr> {
    Ok(I32Expr::Literal(parse_i32_digits(literal, literal)?))
}

pub(super) fn parse_suffixed_u8_literal(literal: &str) -> Result<U8Expr> {
    let digits = literal.strip_suffix("u8").ok_or_else(|| {
        Error::Unsupported("integer literal must use the `u8` suffix".to_string())
    })?;
    Ok(U8Expr::Literal(parse_u8_digits(digits, literal)?))
}

pub(super) fn parse_suffixed_f32_literal(literal: &str) -> Result<F32Expr> {
    let digits = literal.strip_suffix("f32").ok_or_else(|| {
        Error::Unsupported("numeric literal must use the `f32` suffix".to_string())
    })?;
    parse_bare_f32_literal(digits)
}

pub(super) fn parse_bare_f32_literal(literal: &str) -> Result<F32Expr> {
    let value = literal.parse::<f32>().map_err(|_| {
        Error::Unsupported(format!(
            "numeric literal `{literal}` could not be parsed as f32"
        ))
    })?;
    Ok(F32Expr::LiteralBits(value.to_bits()))
}

pub(super) fn parse_bare_u8_literal(literal: &str) -> Result<U8Expr> {
    Ok(U8Expr::Literal(parse_u8_digits(literal, literal)?))
}

pub(super) fn parse_suffixed_i64_literal(literal: &str) -> Result<I64Expr> {
    let digits = literal.strip_suffix("i64").ok_or_else(|| {
        Error::Unsupported("integer literal must use the `i64` suffix".to_string())
    })?;
    Ok(I64Expr::Literal(parse_i64_digits(digits, literal)?))
}

pub(super) fn parse_bare_i64_literal(literal: &str) -> Result<I64Expr> {
    Ok(I64Expr::Literal(parse_i64_digits(literal, literal)?))
}

fn parse_i32_digits(digits: &str, original: &str) -> Result<i32> {
    parse_prefixed_i32_digits(digits).map_err(|_| {
        Error::Unsupported(format!(
            "integer literal `{original}` could not be parsed as i32"
        ))
    })
}

fn parse_i64_digits(digits: &str, original: &str) -> Result<i64> {
    parse_prefixed_i64_digits(digits).map_err(|_| {
        Error::Unsupported(format!(
            "integer literal `{original}` could not be parsed as i64"
        ))
    })
}

fn parse_u8_digits(digits: &str, original: &str) -> Result<u8> {
    parse_prefixed_u8_digits(digits).map_err(|_| {
        Error::Unsupported(format!(
            "integer literal `{original}` could not be parsed as u8"
        ))
    })
}

fn parse_prefixed_i32_digits(digits: &str) -> std::result::Result<i32, ()> {
    let original = digits;
    let (negative, digits) = if let Some(rest) = digits.strip_prefix('-') {
        (true, rest)
    } else {
        (false, digits)
    };
    if let Some(hex) = digits
        .strip_prefix("0x")
        .or_else(|| digits.strip_prefix("0X"))
    {
        if negative {
            let magnitude = i64::from_str_radix(hex, 16).map_err(|_| ())?;
            i32::try_from(-magnitude).map_err(|_| ())
        } else {
            i32::from_str_radix(hex, 16).map_err(|_| ())
        }
    } else {
        original.parse::<i32>().map_err(|_| ())
    }
}

fn parse_prefixed_i64_digits(digits: &str) -> std::result::Result<i64, ()> {
    let original = digits;
    let (negative, digits) = if let Some(rest) = digits.strip_prefix('-') {
        (true, rest)
    } else {
        (false, digits)
    };
    if let Some(hex) = digits
        .strip_prefix("0x")
        .or_else(|| digits.strip_prefix("0X"))
    {
        if negative {
            let magnitude = u64::from_str_radix(hex, 16).map_err(|_| ())?;
            if magnitude == 1_u64 << 63 {
                Ok(i64::MIN)
            } else {
                let value = i64::try_from(magnitude).map_err(|_| ())?;
                Ok(-value)
            }
        } else {
            i64::from_str_radix(hex, 16).map_err(|_| ())
        }
    } else {
        original.parse::<i64>().map_err(|_| ())
    }
}

fn parse_prefixed_u8_digits(digits: &str) -> std::result::Result<u8, ()> {
    if let Some(hex) = digits
        .strip_prefix("0x")
        .or_else(|| digits.strip_prefix("0X"))
    {
        u8::from_str_radix(hex, 16).map_err(|_| ())
    } else {
        digits.parse::<u8>().map_err(|_| ())
    }
}

pub(super) fn render_term(term: &Term) -> String {
    match term {
        Term::Unit => "()".to_string(),
        Term::Tuple(elements) => format!(
            "({},)",
            elements
                .iter()
                .map(render_term)
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Term::StringLiteral(value) => format!("{value:?}"),
        Term::CharLiteral(value) => format!("{value:?}"),
        Term::IntegerLiteral(value) => value.clone(),
        Term::Path(path) => {
            let mut rendered = String::new();
            if path.token_keyword_package.is_some() {
                rendered.push_str("#package");
                if !path.segments.is_empty() {
                    rendered.push_str("::");
                }
            }
            for (index, segment) in path.segments.iter().enumerate() {
                if index > 0 {
                    rendered.push_str("::");
                }
                rendered.push_str(&segment.lexeme);
            }
            rendered
        }
        Term::Group(inner) => format!("({})", render_term(inner)),
        Term::TypedBinder(binder) => format!("({} : {})", binder.name, render_term(&binder.ty)),
        Term::If(_) => "#if { ... } #else { ... }".to_string(),
        Term::Loop(_) => "#loop { ... }".to_string(),
        Term::Block(_) => "{ ... }".to_string(),
        Term::Match(_) => "#match { ... }".to_string(),
        Term::Application { callee, arguments } => {
            let mut rendered = render_term(callee);
            for argument in arguments {
                rendered.push(' ');
                rendered.push_str(&render_term(argument));
            }
            rendered
        }
        Term::MethodCall { receiver, method } => format!("{} .> {}", render_term(receiver), method),
        Term::FieldAccess { receiver, field } => format!("{}.{}", render_term(receiver), field),
        Term::StructLiteral { path, fields } => {
            let rendered_path = render_term(&Term::Path(path.clone()));
            let rendered_fields = fields
                .iter()
                .map(|field| format!("{} = {}", field.name, render_term(&field.value)))
                .collect::<Vec<_>>()
                .join(", ");
            format!("{rendered_path} {{ {rendered_fields} }}")
        }
        Term::Arrow(arrow) => {
            let lhs = match &arrow.parameter {
                ArrowParameter::Binder(binder) => {
                    format!("({} : {})", binder.name, render_term(&binder.ty))
                }
                ArrowParameter::Domain(domain) => render_term(domain),
            };
            format!("{lhs} -> {}", render_term(&arrow.result))
        }
        Term::Forall(forall) => {
            format!(
                "#forall {} : {}, {}",
                forall.binder.name,
                render_term(&forall.binder.ty),
                render_term(&forall.body)
            )
        }
    }
}

pub(super) fn is_i32_suffix_term(term: &Term) -> bool {
    match term {
        Term::Path(path) => path.segments.len() == 1 && path.segments[0].lexeme == "i32",
        _ => false,
    }
}

pub(super) fn is_i64_suffix_term(term: &Term) -> bool {
    match term {
        Term::Path(path) => path.segments.len() == 1 && path.segments[0].lexeme == "i64",
        _ => false,
    }
}

pub(super) fn is_f32_suffix_term(term: &Term) -> bool {
    match term {
        Term::Path(path) => path.segments.len() == 1 && path.segments[0].lexeme == "f32",
        _ => false,
    }
}

pub(super) fn is_u8_suffix_term(term: &Term) -> bool {
    match term {
        Term::Path(path) => path.segments.len() == 1 && path.segments[0].lexeme == "u8",
        _ => false,
    }
}

pub(super) fn nul_terminated_bytes(value: &str) -> Vec<u8> {
    let mut bytes = value.as_bytes().to_vec();
    bytes.push(0);
    bytes
}

pub(super) fn same_type(a: &Term, b: &Term) -> bool {
    match (super::ungroup(a), super::ungroup(b)) {
        (
            Term::Application {
                callee: a,
                arguments: aa,
            },
            Term::Application {
                callee: b,
                arguments: ba,
            },
        ) => {
            same_type(a, b)
                && aa.len() == ba.len()
                && aa.iter().zip(ba).all(|(a, b)| same_type(a, b))
        }
        (Term::Tuple(a), Term::Tuple(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| same_type(a, b))
        }
        (a, b) => render_term(a) == render_term(b),
    }
}
