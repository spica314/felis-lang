use crate::lexer::{
    TokenComma, TokenEquals, TokenIdentifier, TokenLeftBrace, TokenLeftParen, TokenRightBrace,
    TokenRightParen, TokenUnderscore,
};
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BindingPattern {
    Name(String),
    Wildcard,
    Tuple(Vec<BindingPattern>),
    Struct {
        name: String,
        fields: Vec<(String, BindingPattern)>,
    },
}

impl Parse for BindingPattern {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        if TokenLeftParen::parse(tokens, i)?.is_some() {
            let expected = || crate::Error::Message("expected tuple binding pattern".into());
            let first = Self::parse(tokens, i)?.ok_or_else(expected)?;
            if TokenComma::parse(tokens, i)?.is_none() {
                TokenRightParen::parse(tokens, i)?.ok_or_else(expected)?;
                return Ok(Some(first));
            }
            let mut elements = vec![first];
            while TokenRightParen::parse(tokens, i)?.is_none() {
                elements.push(Self::parse(tokens, i)?.ok_or_else(expected)?);
                if TokenComma::parse(tokens, i)?.is_none() {
                    TokenRightParen::parse(tokens, i)?.ok_or_else(expected)?;
                    break;
                }
            }
            return Ok(Some(Self::Tuple(elements)));
        }
        if TokenUnderscore::parse(tokens, i)?.is_some() {
            return Ok(Some(Self::Wildcard));
        }
        let Some(name) = TokenIdentifier::parse(tokens, i)? else {
            return Ok(None);
        };
        if TokenLeftBrace::parse(tokens, i)?.is_some() {
            let expected =
                || crate::Error::Message("expected complete named struct binding pattern".into());
            let mut fields = Vec::new();
            while TokenRightBrace::parse(tokens, i)?.is_none() {
                let field = TokenIdentifier::parse(tokens, i)?.ok_or_else(expected)?;
                TokenEquals::parse(tokens, i)?.ok_or_else(expected)?;
                let pattern = Self::parse(tokens, i)?.ok_or_else(expected)?;
                fields.push((field.lexeme, pattern));
                if TokenComma::parse(tokens, i)?.is_none() {
                    TokenRightBrace::parse(tokens, i)?.ok_or_else(expected)?;
                    break;
                }
            }
            return Ok(Some(Self::Struct {
                name: name.lexeme,
                fields,
            }));
        }
        Ok(Some(Self::Name(name.lexeme)))
    }
}
