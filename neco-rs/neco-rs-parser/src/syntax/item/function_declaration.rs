use crate::lexer::{TokenColon, TokenIdentifier, TokenKeyword, TokenKeywordKind};
use crate::{Parse, Result, Token};

use super::{DeclaredName, parse_term_before_left_brace};
use crate::syntax::{Block, Term};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FunctionDeclaration {
    pub token_keyword_pub: Option<TokenKeyword>,
    pub name: DeclaredName,
    pub ty: Term,
    pub requirements: Vec<crate::syntax::TraitRequirement>,
    pub effect: Option<TokenIdentifier>,
    pub body: Block,
}

impl Parse for FunctionDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;

        let token_keyword_pub =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Pub))?;
        if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Fn))?.is_none() {
            return Ok(None);
        }
        let Some(name) = DeclaredName::parse(tokens, &mut k)? else {
            return Err(crate::Error::expected_at(tokens, k, "function name"));
        };
        let Some(_) = TokenColon::parse(tokens, &mut k)? else {
            return Err(crate::Error::expected_at(
                tokens,
                k,
                "`:` after function name",
            ));
        };
        let Some(ty) = parse_term_before_left_brace(tokens, &mut k)? else {
            return Err(crate::Error::expected_at(tokens, k, "function type"));
        };
        let mut requirements = Vec::new();
        while TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Requires))?
            .is_some()
        {
            let path = crate::syntax::PathExpression::parse(tokens, &mut k)?.ok_or_else(|| {
                crate::Error::expected_at(tokens, k, "trait path after `#requires`")
            })?;
            let target = crate::syntax::Term::parse_with_option(
                tokens,
                &mut k,
                Some(crate::syntax::TermParseOption {
                    stop_at_left_brace: true,
                    stop_at_match_arm_boundary: false,
                }),
            )?
            .ok_or_else(|| crate::Error::expected_at(tokens, k, "trait constraint target"))?;
            if matches!(target, Term::Arrow(_) | Term::TypedBinder(_)) {
                // This validation rejects a consumed target, not the next token.
                // Keep it as a legacy construct anchor until a target range exists.
                return Err(super::expected(
                    "constraint after the complete function type; a value type target",
                ));
            }
            requirements.push(crate::syntax::TraitRequirement { path, target });
        }
        let effect =
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::With))?
                .is_some()
            {
                Some(TokenIdentifier::parse(tokens, &mut k)?.ok_or_else(|| {
                    crate::Error::expected_at(tokens, k, "function effect after `with`")
                })?)
            } else {
                None
            };
        let Some(body) = Block::parse(tokens, &mut k)? else {
            return Err(crate::Error::expected_at(tokens, k, "function body"));
        };

        *i = k;
        Ok(Some(Self {
            token_keyword_pub,
            name,
            ty,
            requirements,
            effect,
            body,
        }))
    }
}
