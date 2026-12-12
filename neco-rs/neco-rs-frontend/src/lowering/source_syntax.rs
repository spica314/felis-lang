//! Source syntax classification shared with PTX and checked lowering.
use neco_rs_parser::Term;
pub fn is_type_universe_annotation(ty: &Term) -> bool {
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

pub fn is_frontend_type_parameter(ty: &Term) -> bool {
    let ty = super::ungroup(ty);
    is_type_universe_annotation(ty)
        || (matches!(ty, Term::Arrow(_))
            && matches!(
                super::source_types::parse_type(ty, &Default::default()),
                Ok(super::source_types::SourceType::Kind(_))
            ))
}

fn is_numeric_suffix_term(term: &Term) -> bool {
    matches!(term, Term::Path(path) if path.segments.len() == 1
        && matches!(path.segments[0].lexeme.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
}

pub fn normalize_numeric_literal_arguments(arguments: &[Term]) -> Vec<Term> {
    let mut normalized = Vec::with_capacity(arguments.len());
    let mut index = 0;
    while index < arguments.len() {
        if index + 1 < arguments.len()
            && matches!(arguments[index], Term::IntegerLiteral(_))
            && is_numeric_suffix_term(&arguments[index + 1])
        {
            normalized.push(Term::Application {
                callee: Box::new(arguments[index].clone()),
                arguments: vec![arguments[index + 1].clone()],
            });
            index += 2;
            continue;
        }
        normalized.push(arguments[index].clone());
        index += 1;
    }
    normalized
}
