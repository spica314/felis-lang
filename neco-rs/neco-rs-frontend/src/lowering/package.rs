use super::{declarations::pure_function_from_decl, symbol::SymbolTable};
use crate::{Error, Result};
use neco_rs_parser::ParsedPackage;
use std::path::{Path, PathBuf};

pub(super) fn resolve_zero_arg_imported_pure_function(
    package: &ParsedPackage,
    symbols: &SymbolTable<'_>,
    path: &neco_rs_parser::PathExpression,
) -> Result<Option<super::symbol::DeclarationIdentity>> {
    let Some(last_segment) = path.segments.last() else {
        return Ok(None);
    };
    let target_package_name = if path.token_keyword_package.is_some() || path.segments.len() == 1 {
        package.manifest.name.as_str()
    } else {
        let package_name = &path.segments[0].lexeme;
        if symbols.package_exists(package_name) {
            package_name.as_str()
        } else {
            if package_has_zero_arg_pure_function(
                symbols,
                &package.manifest.name,
                &last_segment.lexeme,
            )? {
                return Err(Error::Unsupported(format!(
                    "unknown package-qualified use `{package_name}`"
                )));
            }
            return Ok(None);
        }
    };

    let skip = usize::from(path.token_keyword_package.is_none() && path.segments.len() > 1);
    let identity = super::symbol::DeclarationIdentity {
        package: target_package_name.into(),
        module: path.segments[skip..path.segments.len() - 1]
            .iter()
            .map(|s| s.lexeme.clone())
            .collect(),
        name: last_segment.lexeme.clone(),
    };
    if let Some(function) = symbols
        .find_function(&identity)
        .filter(|f| f.effect.is_none())
    {
        let function = pure_function_from_decl(function)?;
        if function.parameters.is_empty() {
            return Ok(Some(identity));
        }
    }

    Ok(None)
}

fn package_has_zero_arg_pure_function(
    symbols: &SymbolTable<'_>,
    package_name: &str,
    name: &str,
) -> Result<bool> {
    if let Some(function) = symbols.find_pure_function_in_package(package_name, name) {
        return Ok(pure_function_from_decl(function)?.parameters.is_empty());
    }
    Ok(false)
}

pub fn module_source_path(current_file: &Path, module_name: &str) -> PathBuf {
    let parent = current_file.parent().unwrap_or_else(|| Path::new("."));
    let stem = current_file
        .file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or("");
    let module_dir = match stem {
        "lib" | "main" => parent.to_path_buf(),
        _ => parent.join(stem),
    };
    module_dir.join(format!("{module_name}.fe"))
}
