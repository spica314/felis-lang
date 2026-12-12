use crate::lexer::{TokenColon, TokenKeyword, TokenKeywordKind};
use crate::{Parse, Result, Token};

use super::{DeclaredName, expected};
use crate::syntax::Term;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConstructorDeclaration {
    pub token_keyword_pub: Option<TokenKeyword>,
    pub name: DeclaredName,
    pub ty: Term,
}

impl Parse for ConstructorDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;
        let token_keyword_pub =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Pub))?;
        let Some(name) = DeclaredName::parse(tokens, &mut k)? else {
            return Ok(None);
        };
        let Some(_) = TokenColon::parse(tokens, &mut k)? else {
            return Err(expected("`:` after constructor name"));
        };
        let Some(ty) = Term::parse(tokens, &mut k)? else {
            return Err(expected("constructor type"));
        };
        *i = k;
        Ok(Some(Self {
            token_keyword_pub,
            name,
            ty,
        }))
    }
}
