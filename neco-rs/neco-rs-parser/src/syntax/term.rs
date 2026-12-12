mod arrow_parameter;
mod arrow_term;
mod binding_pattern;
mod block;
mod else_branch;
mod forall_term;
mod if_statement;
mod let_operator;
mod let_statement;
mod loop_statement;
mod match_arm;
mod match_expression;
#[path = "term/term.rs"]
mod node;
mod parse;
mod statement;
mod struct_literal_field;
mod term_parse_option;
mod typed_binder;

pub use arrow_parameter::ArrowParameter;
pub use arrow_term::ArrowTerm;
pub use binding_pattern::BindingPattern;
pub use block::Block;
pub use else_branch::ElseBranch;
pub use forall_term::ForallTerm;
pub use if_statement::IfStatement;
pub use let_operator::LetOperator;
pub use let_statement::LetStatement;
pub use loop_statement::{LoopParameter, LoopStatement};
pub use match_arm::MatchArm;
pub use match_expression::MatchExpression;
pub use node::Term;
pub(super) use parse::parse_action_signature;
pub use statement::Statement;
pub use struct_literal_field::StructLiteralField;
pub use term_parse_option::TermParseOption;
pub use typed_binder::TypedBinder;

impl Term {
    /// Exact retained range when available; literals without AST token metadata return None.
    pub fn source_span(&self) -> Option<crate::Span> {
        match self {
            Self::StringLiteral(l) | Self::IntegerLiteral(l) => l.span,
            Self::CharLiteral(l) => l.span,
            Self::Path(p) => p.span,
            Self::Application { callee, .. } => callee.source_span(),
            Self::StructLiteral { path, .. } => path.span,
            Self::MethodCall { receiver, .. } | Self::FieldAccess { receiver, .. } => {
                receiver.source_span()
            }
            Self::Group(t) => t.source_span(),
            Self::Block(b) => b.span,
            Self::If(b) => b.span,
            Self::Loop(l) => l.span,
            Self::Match(m) => m.span,
            _ => None,
        }
    }
}

/// Parsed literal contents with the exact token range, including delimiters.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Literal<T> {
    pub value: T,
    pub span: Option<crate::Span>,
}
impl<T> From<T> for Literal<T> {
    fn from(value: T) -> Self {
        Self { value, span: None }
    }
}
impl From<&str> for Literal<String> {
    fn from(value: &str) -> Self {
        value.to_string().into()
    }
}
impl<T> std::ops::Deref for Literal<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.value
    }
}
impl<T: std::fmt::Display> std::fmt::Display for Literal<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.value.fmt(f)
    }
}
impl PartialEq<str> for Literal<String> {
    fn eq(&self, other: &str) -> bool {
        self.value == other
    }
}
impl PartialEq<&str> for Literal<String> {
    fn eq(&self, other: &&str) -> bool {
        self.value == *other
    }
}
