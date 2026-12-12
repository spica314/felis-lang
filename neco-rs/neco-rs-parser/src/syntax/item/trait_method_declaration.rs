use crate::lexer::{TokenColon, TokenIdentifier, TokenKeyword, TokenKeywordKind};
use crate::{Parse, Result, Token};

use super::expected;
use crate::syntax::Term;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraitMethodDeclaration {
    pub token_ident: TokenIdentifier,
    pub ty: Term,
    pub effect: Option<TokenIdentifier>,
}

impl Parse for TraitMethodDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;

        let Some(token_ident) = TokenIdentifier::parse(tokens, &mut k)? else {
            return Ok(None);
        };
        let Some(_) = TokenColon::parse(tokens, &mut k)? else {
            return Err(expected("`:` after trait method name"));
        };
        let Some(ty) = Term::parse(tokens, &mut k)? else {
            return Err(expected("trait method type"));
        };

        let effect =
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::With))?
                .is_some()
            {
                Some(
                    TokenIdentifier::parse(tokens, &mut k)?
                        .ok_or_else(|| expected("trait method effect"))?,
                )
            } else {
                None
            };
        *i = k;
        Ok(Some(Self {
            token_ident,
            ty,
            effect,
        }))
    }
}
