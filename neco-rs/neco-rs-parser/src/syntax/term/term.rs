use super::{
    ArrowTerm, Block, ForallTerm, IfStatement, LoopStatement, MatchExpression, StructLiteralField,
    TermParseOption, TypedBinder, parse::parse_arrow_term,
};
use crate::syntax::PathExpression;
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Term {
    Unit,
    Tuple(Vec<Term>),
    StringLiteral(super::Literal<String>),
    CharLiteral(super::Literal<char>),
    IntegerLiteral(super::Literal<String>),
    Path(PathExpression),
    Group(Box<Term>),
    TypedBinder(TypedBinder),
    Block(Block),
    Loop(LoopStatement),
    If(IfStatement),
    Match(MatchExpression),
    Application {
        callee: Box<Term>,
        arguments: Vec<Term>,
    },
    MethodCall {
        receiver: Box<Term>,
        method: String,
    },
    FieldAccess {
        receiver: Box<Term>,
        field: String,
    },
    StructLiteral {
        path: PathExpression,
        fields: Vec<StructLiteralField>,
    },
    Arrow(ArrowTerm),
    Forall(ForallTerm),
}

impl Parse for Term {
    type ParseOption = TermParseOption;

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        option: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        parse_arrow_term(tokens, i, option.unwrap_or_default())
    }
}
