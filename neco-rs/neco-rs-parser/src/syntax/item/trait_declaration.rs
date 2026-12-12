use crate::lexer::{
    TokenColon, TokenComma, TokenKeyword, TokenKeywordKind, TokenLeftBrace, TokenRightBrace,
};
use crate::{Parse, Result, Token};

use super::{DeclaredName, TraitMethodDeclaration, expected, parse_term_before_left_brace};
use crate::syntax::Term;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraitDeclaration {
    pub token_keyword_pub: Option<TokenKeyword>,
    pub name: DeclaredName,
    pub ty: Term,
    pub methods: Vec<TraitMethodDeclaration>,
}

impl Parse for TraitDeclaration {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let mut k = *i;

        let token_keyword_pub =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Pub))?;
        let Some(_) =
            TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Trait))?
        else {
            return Ok(None);
        };
        let Some(name) = DeclaredName::parse(tokens, &mut k)? else {
            return Err(expected("trait name"));
        };
        let Some(_) = TokenColon::parse(tokens, &mut k)? else {
            return Err(expected("`:` after trait name"));
        };
        let Some(ty) = parse_term_before_left_brace(tokens, &mut k)? else {
            return Err(expected("trait kind"));
        };
        let Some(_) = TokenLeftBrace::parse(tokens, &mut k)? else {
            return Err(expected("trait method signature block"));
        };
        let mut methods = Vec::new();
        while TokenRightBrace::parse(tokens, &mut k)?.is_none() {
            let Some(method) = TraitMethodDeclaration::parse(tokens, &mut k)? else {
                return Err(expected("trait method signature"));
            };
            if TokenComma::parse(tokens, &mut k)?.is_none() {
                return Err(expected(
                    "`,` after trait method signature; method bodies are unsupported",
                ));
            }
            methods.push(method);
        }

        *i = k;
        Ok(Some(Self {
            token_keyword_pub,
            name,
            ty,
            methods,
        }))
    }
}
