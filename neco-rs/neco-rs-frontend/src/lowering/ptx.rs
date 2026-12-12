//! Language-side PTX declaration validation. Code generation lives in codegen/ptx.
mod validation;
use super::declarations::StructSignature;
use crate::primitives::ArrayElementType;
use crate::{Error, Result};
use neco_rs_parser::{ArrowParameter, Term};
use std::collections::{HashMap, HashSet};

pub(super) fn validate_declaration(
    f: &neco_rs_parser::FunctionDeclaration,
    _structs: &HashMap<String, StructSignature>,
) -> Result<()> {
    validation::validate_body(&f.body, &f.name.name)?;
    let mut names = HashSet::new();
    let mut ty = &f.ty;
    while let Term::Arrow(a) = ty {
        let ArrowParameter::Binder(b) = &a.parameter else {
            return Err(Error::Unsupported(format!(
                "PTX function `{}` must use named parameters",
                f.name.name
            )));
        };
        if super::source_syntax::is_frontend_type_parameter(&b.ty) {
            return Err(Error::Unsupported(format!(
                "PTX function `{}` does not support frontend type parameters",
                f.name.name
            )));
        }
        if !names.insert(&b.name) {
            return Err(Error::Unsupported(format!(
                "duplicate parameter `{}` in PTX function `{}`",
                b.name, f.name.name
            )));
        }
        ty = &a.result;
    }
    if f.body.tail.is_none() {
        return Err(Error::Unsupported(format!(
            "PTX function `{}` body must end with a value expression",
            f.name.name
        )));
    }
    Ok(())
}

// Generic impl parameters are erased by static dispatch, never kernel ABI
// parameters. Keep ordinary generic PTX declarations under their existing rule.
pub(super) fn validate_generic_implementation(
    f: &neco_rs_parser::FunctionDeclaration,
) -> Result<()> {
    let mut runtime = f.clone();
    while let Term::Arrow(a) = &runtime.ty {
        if !matches!(&a.parameter, ArrowParameter::Binder(b) if super::source_syntax::is_frontend_type_parameter(&b.ty))
        {
            break;
        }
        runtime.ty = (*a.result).clone();
    }
    validate_declaration(&runtime, &HashMap::new())
}

pub(super) fn validate_kernel_signature(
    function: &neco_rs_parser::FunctionDeclaration,
) -> Result<()> {
    if function.effect.as_ref().is_none_or(|e| e.lexeme != "PTX") {
        return Err(Error::Unsupported(format!(
            "`#compile_ptx` target `{}` must use `#with PTX`",
            function.name.name
        )));
    }
    let mut current = &function.ty;
    let mut count = 0;
    while let Term::Arrow(a) = current {
        validate_ptx_parameter_type(&a.parameter, &function.name.name)?;
        count += 1;
        current = &a.result;
    }
    if count == 0 {
        return Err(Error::Unsupported("PTX kernel requires parameters".into()));
    }
    fn valid_result(t: &Term) -> bool {
        matches!(t, Term::Unit)
            || is_device_view(t)
            || matches!(t, Term::Tuple(ts) if ts.iter().all(is_device_view))
    }
    if !valid_result(current) {
        return Err(Error::Unsupported(
            "PTX kernel must return unit or its DeviceViews".into(),
        ));
    }
    Ok(())
}

fn validate_ptx_parameter_type(parameter: &ArrowParameter, function_name: &str) -> Result<()> {
    ptx_parameter_type_for_arrow_parameter(parameter, function_name).map(|_| ())
}

fn ptx_parameter_type_for_arrow_parameter(
    parameter: &ArrowParameter,
    function_name: &str,
) -> Result<&'static str> {
    let ty = match parameter {
        ArrowParameter::Binder(binder) => binder.ty.as_ref(),
        ArrowParameter::Domain(ty) => ty.as_ref(),
    };
    if ptx_array_element_type(ty)?.is_some() {
        return Ok(".u64");
    }
    match simple_type_name(ty) {
        Some("i32" | "u32") => Ok(".u32"),
        Some("i64" | "u64") => Ok(".u64"),
        Some("f32") => Ok(".f32"),
        Some("u8") => Ok(".u8"),
        _ => Err(Error::Unsupported(format!(
            "`#compile_ptx` currently supports only primitive i32/i64/u32/u64/f32/u8 parameters for `{function_name}`"
        ))),
    }
}

fn ptx_array_element_type(ty: &Term) -> Result<Option<ArrayElementType>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if path.token_keyword_package.is_some()
        || path.segments.len() != 1
        || !matches!(path.segments[0].lexeme.as_str(), "DeviceView")
    {
        return Ok(None);
    }
    let [element_type] = arguments.as_slice() else {
        return Err(Error::Unsupported(
            "`DeviceView` PTX parameter must receive exactly one element type".to_string(),
        ));
    };
    match simple_type_name(element_type) {
        Some("i32") => Ok(Some(ArrayElementType::I32)),
        Some("i64") => Ok(Some(ArrayElementType::I64)),
        Some("u32") => Ok(Some(ArrayElementType::U32)),
        Some("u64") => Ok(Some(ArrayElementType::U64)),
        Some("f32") => Ok(Some(ArrayElementType::F32)),
        Some("u8") => Ok(Some(ArrayElementType::U8)),
        _ => Err(Error::Unsupported(
            "`DeviceView` PTX parameter supports only i32/i64/u32/u64/f32/u8 elements".to_string(),
        )),
    }
}

fn simple_type_name(ty: &Term) -> Option<&str> {
    let Term::Path(path) = ty else {
        return None;
    };
    if path.token_keyword_package.is_none() && path.segments.len() == 1 {
        Some(path.segments[0].lexeme.as_str())
    } else {
        None
    }
}

fn is_device_view(ty: &Term) -> bool {
    matches!(super::ungroup(ty), Term::Application { callee, .. } if simple_type_name(callee) == Some("DeviceView"))
}
