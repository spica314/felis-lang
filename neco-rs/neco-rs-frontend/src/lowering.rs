pub mod checked_source;
mod declaration_diagnostics;
pub mod declarations;
pub mod frontend_value;
pub mod models;
mod numeric_literals;
mod owned_names;
pub mod ownership;
pub mod package;
mod ptx;
pub mod return_provenance;
pub mod scalar;
pub mod source_admission;
pub mod source_context;
pub mod source_syntax;
pub mod source_types;
pub mod symbol;
pub mod traits;
pub mod type_aliases;
pub mod visibility;
use crate::{Error, Result};
use neco_rs_parser::Term;

pub fn reject_control_flow_block_tail(tail: Option<&Term>, block_kind: &str) -> Result<()> {
    if tail.is_some() {
        return Err(Error::Unsupported(format!(
            "tail expressions in `{block_kind}` statement blocks are not supported"
        )));
    }
    Ok(())
}

pub fn ungroup(mut term: &Term) -> &Term {
    while let Term::Group(inner) = term {
        term = inner;
    }
    term
}

pub fn simple_path_segments(path: &neco_rs_parser::PathExpression) -> Option<Vec<&str>> {
    if path.token_keyword_package.is_some() {
        return None;
    }
    Some(
        path.segments
            .iter()
            .map(|segment| segment.lexeme.as_str())
            .collect(),
    )
}

pub fn single_segment_path_name(term: &Term) -> Option<&str> {
    let Term::Path(path) = term else {
        return None;
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return None;
    }
    Some(path.segments[0].lexeme.as_str())
}

pub use source_syntax::normalize_numeric_literal_arguments;
