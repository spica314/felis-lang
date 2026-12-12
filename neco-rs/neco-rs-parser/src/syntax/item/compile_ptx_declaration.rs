use crate::lexer::{
    TokenIdentifier, TokenIntegerLiteral, TokenKeyword, TokenKeywordKind, TokenSemicolon,
};
use crate::{Parse, Result, Token};

use super::expected;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompilePtxDeclaration {
    pub function_name: String,
    pub value_name: String,
    /// Explicit per-artifact architecture; absent means the historical sm_52.
    pub target: Option<String>,
    /// Explicit fixed x dimension for a one-dimensional MMA block.
    pub block_x: Option<i32>,
}

impl Parse for CompilePtxDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;

        let Some(_) =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::CompilePtx))?
        else {
            return Ok(None);
        };
        let Some(function_name) = TokenIdentifier::parse(tokens, &mut k)? else {
            return Err(expected("PTX function name after `#compile_ptx`"));
        };
        let Some(_) = TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::To))?
        else {
            return Err(expected("`#to` after PTX function name"));
        };
        let Some(value_name) = TokenIdentifier::parse(tokens, &mut k)? else {
            return Err(expected("PTX value name after `#to`"));
        };
        let target =
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::With))?
                .is_some()
            {
                let Some(target) = TokenIdentifier::parse(tokens, &mut k)? else {
                    return Err(expected("PTX target sm_52 or sm_80 after `#with`"));
                };
                if !matches!(target.lexeme.as_str(), "sm_52" | "sm_80") {
                    return Err(expected("PTX target sm_52 or sm_80"));
                }
                Some(target.lexeme)
            } else {
                None
            };
        let block_x =
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::BlockX))?
                .is_some()
            {
                let Some(literal) = TokenIntegerLiteral::parse(tokens, &mut k)? else {
                    return Err(expected("decimal integer after #block_x"));
                };
                Some(
                    literal
                        .lexeme
                        .parse()
                        .map_err(|_| expected("decimal integer after #block_x"))?,
                )
            } else {
                None
            };
        let Some(_) = TokenSemicolon::parse(tokens, &mut k)? else {
            return Err(expected("`;` after compile_ptx declaration"));
        };

        *i = k;
        Ok(Some(Self {
            function_name: function_name.lexeme,
            value_name: value_name.lexeme,
            target,
            block_x,
        }))
    }
}
