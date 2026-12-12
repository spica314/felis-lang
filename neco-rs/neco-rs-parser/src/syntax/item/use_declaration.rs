use crate::lexer::{TokenIdentifier, TokenKeyword, TokenKeywordKind, TokenSemicolon};
use crate::{Parse, Result, Token};

use super::expected;
use crate::syntax::PathExpression;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UseDeclaration {
    pub token_keyword_pub: Option<TokenKeyword>,
    pub path: PathExpression,
    pub alias: Option<TokenIdentifier>,
}

impl UseDeclaration {
    pub fn local_name(&self) -> &str {
        self.alias
            .as_ref()
            .map(|a| a.lexeme.as_str())
            .unwrap_or_else(|| {
                self.path
                    .segments
                    .last()
                    .expect("nonempty use path")
                    .lexeme
                    .as_str()
            })
    }
    pub fn is_self_export(&self) -> bool {
        self.alias.is_none()
            && self.path.token_keyword_package.is_none()
            && self.path.segments.len() == 1
    }
}
impl Parse for UseDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;

        let token_keyword_pub =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Pub))?;
        let Some(_) = TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Use))?
        else {
            return Ok(None);
        };
        let Some(path) = PathExpression::parse(tokens, &mut k)? else {
            return Err(expected("path after `use`"));
        };
        let alias = if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::As))?
            .is_some()
        {
            Some(
                TokenIdentifier::parse(tokens, &mut k)?
                    .ok_or_else(|| expected("alias after `#as`"))?,
            )
        } else {
            None
        };
        let Some(_) = TokenSemicolon::parse(tokens, &mut k)? else {
            return Err(expected("`;` after use declaration"));
        };

        *i = k;
        Ok(Some(Self {
            token_keyword_pub,
            path,
            alias,
        }))
    }
}
