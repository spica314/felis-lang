use super::parse::expect_semicolon;
use super::{BindingPattern, LetOperator, Term};
use crate::lexer::{TokenColon, TokenEquals, TokenKeyword, TokenKeywordKind, TokenLeftArrow};
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LetStatement {
    pub binder: BindingPattern,
    pub span: crate::lexer::Span,
    pub ty: Box<Term>,
    pub inferred: bool,
    pub operator: LetOperator,
    pub value: Box<Term>,
}

impl Parse for LetStatement {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;
        let span = match &tokens[k] {
            Token::Identifier(t) => t.span,
            Token::LeftParen(t) => t.span,
            Token::Underscore(t) => t.span,
            _ => return Ok(None),
        };
        let Some(binder) = BindingPattern::parse(tokens, &mut k)? else {
            return Ok(None);
        };
        let inferred = TokenColon::parse(tokens, &mut k)?.is_none();
        let ty = if inferred {
            Term::Unit // Ignored when inferred is true.
        } else {
            Term::parse(tokens, &mut k)?
                .ok_or_else(|| crate::Error::expected_at(tokens, k, "let binding type"))?
        };
        let operator = if TokenEquals::parse(tokens, &mut k)?.is_some() {
            LetOperator::Equals
        } else {
            let Some(_) = TokenLeftArrow::parse(tokens, &mut k)? else {
                return Err(crate::Error::expected_at(
                    tokens,
                    k,
                    "`=` or `<-` in let statement",
                ));
            };
            LetOperator::LeftArrow
        };
        if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Alloca))?
            .is_some()
        {
            return Err(crate::Error::Message(
                "`#alloca` has been removed; allocate owned arrays with the value API".to_string(),
            ));
        }
        let Some(value) = Term::parse(tokens, &mut k)? else {
            return Err(crate::Error::expected_at(tokens, k, "let binding value"));
        };
        expect_semicolon(tokens, &mut k)?;
        *i = k;
        Ok(Some(Self {
            binder,
            span,
            ty: Box::new(ty),
            inferred,
            operator,
            value: Box::new(value),
        }))
    }
}
