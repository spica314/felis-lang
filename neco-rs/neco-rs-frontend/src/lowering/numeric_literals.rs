//! Numeric literal validation without runtime expression trees or slots.
use crate::{Error, Result, core_ir::Constant};
use neco_rs_parser::Term;

pub(super) fn literal(term: &Term, kind: &str) -> Result<Constant> {
    let (digits, original) = match super::ungroup(term) {
        Term::IntegerLiteral(s) => (
            s.strip_suffix(kind)
                .ok_or_else(|| Error::Unsupported(format!("literal requires {kind} suffix")))?,
            s.as_str(),
        ),
        Term::Application { callee, arguments } if arguments.len() == 1 => {
            let Term::IntegerLiteral(s) = callee.as_ref() else {
                return Err(Error::Unsupported("expected numeric literal".into()));
            };
            let Term::Path(p) = &arguments[0] else {
                return Err(Error::Unsupported("invalid literal suffix".into()));
            };
            if p.segments.len() != 1 || p.segments[0].lexeme != kind {
                return Err(Error::Unsupported("invalid literal suffix".into()));
            }
            (s.as_str(), s.as_str())
        }
        _ => return Err(Error::Unsupported("expected numeric literal".into())),
    };
    Ok(match kind {
        "i32" => Constant::I32(parse_i32_digits(digits, original)?),
        "i64" => Constant::I64(parse_i64_digits(digits, original)?),
        "u32" => Constant::U32(
            u32::try_from(parse_unsigned(digits, original, kind)?)
                .map_err(|_| unsigned_error(original, kind))?,
        ),
        "u64" => Constant::U64(parse_unsigned(digits, original, kind)?),
        "u8" => Constant::U8(parse_u8_digits(digits, original)?),
        "f32" => Constant::F32Bits(parse_f32_bits(digits)?),
        _ => return Err(Error::Unsupported("invalid numeric suffix".into())),
    })
}

pub(super) fn parse_i32_digits(digits: &str, original: &str) -> Result<i32> {
    parse_prefixed_i32_digits(digits).map_err(|_| {
        Error::Unsupported(format!(
            "integer literal `{original}` could not be parsed as i32"
        ))
    })
}

pub(super) fn parse_i64_digits(digits: &str, original: &str) -> Result<i64> {
    parse_prefixed_i64_digits(digits).map_err(|_| {
        Error::Unsupported(format!(
            "integer literal `{original}` could not be parsed as i64"
        ))
    })
}

pub(super) fn parse_u8_digits(digits: &str, original: &str) -> Result<u8> {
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

pub(super) fn parse_f32_bits(literal: &str) -> Result<u32> {
    literal.parse::<f32>().map(f32::to_bits).map_err(|_| {
        Error::Unsupported(format!(
            "numeric literal `{literal}` could not be parsed as f32"
        ))
    })
}

fn unsigned_error(original: &str, kind: &str) -> Error {
    Error::Unsupported(format!(
        "integer literal `{original}` could not be parsed as {kind}"
    ))
}
fn parse_unsigned(digits: &str, original: &str, kind: &str) -> Result<u64> {
    if digits.starts_with('-') {
        return Err(unsigned_error(original, kind));
    }
    let value = if let Some(hex) = digits
        .strip_prefix("0x")
        .or_else(|| digits.strip_prefix("0X"))
    {
        u64::from_str_radix(hex, 16)
    } else {
        digits.parse::<u64>()
    };
    value.map_err(|_| unsigned_error(original, kind))
}
