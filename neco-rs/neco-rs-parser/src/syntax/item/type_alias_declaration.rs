use crate::lexer::{TokenEquals, TokenIdentifier, TokenKeyword, TokenKeywordKind, TokenSemicolon};
use crate::syntax::Term;
use crate::{Parse, Result, Token};

/// A closed, transparent type expression. Keep the name token for diagnostics.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeAliasDeclaration {
    pub token_keyword_pub: Option<TokenKeyword>,
    pub name: TokenIdentifier,
    pub target: Term,
}
impl Parse for TypeAliasDeclaration {
    type ParseOption = ();
    fn parse_with_option(tokens: &[Token], i: &mut usize, _: Option<()>) -> Result<Option<Self>> {
        let mut k = *i;
        let token_keyword_pub =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Pub))?;
        if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::TypeAlias))?
            .is_none()
        {
            return Ok(None);
        }
        let name = TokenIdentifier::parse(tokens, &mut k)?
            .ok_or_else(|| crate::Error::expected_at(tokens, k, "type alias name"))?;
        TokenEquals::parse(tokens, &mut k)?.ok_or_else(|| {
            crate::Error::expected_at(
                tokens,
                k,
                "`=` after closed type alias name (generic aliases are unsupported)",
            )
        })?;
        let target = Term::parse(tokens, &mut k)?
            .ok_or_else(|| crate::Error::expected_at(tokens, k, "type alias target"))?;
        TokenSemicolon::parse(tokens, &mut k)?
            .ok_or_else(|| crate::Error::expected_at(tokens, k, "`;` after type alias target"))?;
        *i = k;
        Ok(Some(Self {
            token_keyword_pub,
            name,
            target,
        }))
    }
}
