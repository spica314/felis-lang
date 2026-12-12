//! Diagnostic spelling only: never used for equality, lookup, or source parsing.
use super::super::source_types::{FrontendKind, SourceType};

/// Bound traversal as well as the final renderer's display width. Keep complete
/// small types, but do not build a Debug string proportional to a huge type.
pub(in crate::lowering) fn render(ty: &SourceType) -> String {
    let mut out = String::new();
    write_type(ty, &mut out, &mut 128, 0);
    out
}

pub(in crate::lowering) fn render_kind(kind: &FrontendKind) -> String {
    let mut out = String::new();
    write_kind(kind, &mut out, &mut 128, 0);
    out
}

fn enter(out: &mut String, budget: &mut usize, depth: usize) -> bool {
    if *budget == 0 {
        out.push_str("...");
        false
    } else {
        *budget -= 1;
        if depth >= 16 {
            out.push_str("...");
            false
        } else {
            true
        }
    }
}
fn name(value: &str, out: &mut String) {
    // Preserve qualified declaration identities and lexical names. Only the
    // checked dependent-field prefix has an exact source-level counterpart.
    let value = value.strip_prefix("$field:").unwrap_or(value);
    out.extend(value.chars().take(160));
    if value.chars().nth(160).is_some() {
        out.push_str("...");
    }
}
fn write_kind(kind: &FrontendKind, out: &mut String, budget: &mut usize, depth: usize) {
    if !enter(out, budget, depth) {
        return;
    }
    match kind {
        FrontendKind::Universe(level) => out.push_str(&format!("Type[{level}]")),
        FrontendKind::Arrow(domain, result) => {
            out.push('(');
            write_kind(domain, out, budget, depth + 1);
            out.push_str(" -> ");
            write_kind(result, out, budget, depth + 1);
            out.push(')');
        }
    }
}
fn write_type(ty: &SourceType, out: &mut String, budget: &mut usize, depth: usize) {
    if !enter(out, budget, depth) {
        return;
    }
    match ty {
        SourceType::Unit => out.push_str("()"),
        SourceType::Scalar(n) => name(n, out),
        SourceType::Type => out.push_str("Type[0]"),
        SourceType::Kind(kind) => write_kind(kind, out, budget, depth + 1),
        SourceType::Constructor(c) => name(c.name(), out),
        SourceType::Never => out.push_str("<never>"),
        SourceType::Array(element, length) => {
            out.push_str(if length.is_some() {
                "(Array "
            } else {
                "(ArrayVL "
            });
            write_type(element, out, budget, depth + 1);
            if let Some(length) = length {
                out.push_str(&format!(" {length}"));
            }
            out.push(')');
        }
        SourceType::Tuple(fields) => {
            if fields.is_empty() {
                out.push_str("<empty tuple>");
                return;
            }
            out.push('(');
            for (i, field) in fields.iter().enumerate() {
                if i != 0 {
                    out.push_str(", ");
                }
                if *budget == 0 {
                    out.push_str("...");
                    break;
                }
                write_type(field, out, budget, depth + 1);
            }
            if fields.len() == 1 {
                out.push(',');
            }
            out.push(')');
        }
        SourceType::Named(n, arguments) => {
            if !arguments.is_empty() {
                out.push('(');
            }
            name(n, out);
            for argument in arguments {
                out.push(' ');
                if *budget == 0 {
                    out.push_str("...");
                    break;
                }
                write_type(argument, out, budget, depth + 1);
            }
            if !arguments.is_empty() {
                out.push(')');
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::source_types::TypeConstructor;
    use super::*;
    #[test]
    fn spelling_preserves_type_structure_and_kind_precedence() {
        use SourceType as T;
        let i = T::Scalar("i32".into());
        for (ty, expected) in [
            (T::Unit, "()"),
            (T::Tuple(vec![]), "<empty tuple>"),
            (T::Tuple(vec![i.clone()]), "(i32,)"),
            (T::Array(Box::new(i.clone()), Some(4)), "(Array i32 4)"),
            (T::Array(Box::new(i.clone()), None), "(ArrayVL i32)"),
            (
                T::Named("pkg::Box".into(), vec![T::Tuple(vec![i.clone(), T::Unit])]),
                "(pkg::Box (i32, ()))",
            ),
            (
                T::Named("$field:shape.Element".into(), vec![]),
                "shape.Element",
            ),
            (T::Constructor(TypeConstructor::Rc), "Rc"),
            (T::Constructor(TypeConstructor::LeakBox), "LeakBox"),
            (T::Type, "Type[0]"),
            (
                T::Kind(FrontendKind::Arrow(
                    Box::new(FrontendKind::unary()),
                    Box::new(FrontendKind::Universe(2)),
                )),
                "((Type[0] -> Type[0]) -> Type[2])",
            ),
            (T::Never, "<never>"),
        ] {
            assert_eq!(render(&ty), expected);
        }
    }
    #[test]
    fn diagnostic_work_is_bounded_for_deep_wide_and_long_types() {
        use SourceType as T;
        let mut deep = T::Unit;
        for _ in 0..100 {
            deep = T::Array(Box::new(deep), None);
        }
        let mut wide_at_limit = T::Tuple(vec![T::Unit; 10_000]);
        for _ in 0..15 {
            wide_at_limit = T::Array(Box::new(wide_at_limit), None);
        }
        for ty in [
            deep,
            wide_at_limit,
            T::Tuple(vec![T::Unit; 10_000]),
            T::Named("a".repeat(10_000), vec![]),
        ] {
            let text = render(&ty);
            assert!(text.contains("..."));
            assert!(text.len() < 1024, "{}", text.len());
        }
    }
}
