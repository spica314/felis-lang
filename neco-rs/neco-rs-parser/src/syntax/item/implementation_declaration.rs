use super::{expected, parse_term_before_left_brace};
use crate::lexer::{
    TokenColon, TokenKeyword, TokenKeywordKind, TokenLeftBrace, TokenLeftParen, TokenRightBrace,
    TokenRightParen,
};
use crate::syntax::{FunctionDeclaration, PathExpression, Term};
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraitRequirement {
    pub path: PathExpression,
    pub target: Term,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImplementationDeclaration {
    pub parameters: Vec<crate::syntax::TypedBinder>,
    pub requirements: Vec<TraitRequirement>,
    pub path: PathExpression,
    pub target: Term,
    pub methods: Vec<FunctionDeclaration>,
}
impl Parse for ImplementationDeclaration {
    type ParseOption = ();
    fn parse_with_option(tokens: &[Token], i: &mut usize, _: Option<()>) -> Result<Option<Self>> {
        let mut k = *i;
        if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Impl))?.is_none()
        {
            return Ok(None);
        }
        let mut parameters = Vec::new();
        while TokenLeftParen::parse(tokens, &mut k)?.is_some() {
            parameters.push(
                crate::syntax::TypedBinder::parse(tokens, &mut k)?
                    .ok_or_else(|| expected("implementation type binder"))?,
            );
            TokenRightParen::parse(tokens, &mut k)?.ok_or_else(|| expected("`)`"))?;
        }
        if !parameters.is_empty() {
            TokenColon::parse(tokens, &mut k)?
                .ok_or_else(|| expected("`:` after implementation binders"))?;
        }
        let path = PathExpression::parse(tokens, &mut k)?
            .ok_or_else(|| expected("implemented trait path"))?;
        let target = parse_term_before_left_brace(tokens, &mut k)?
            .ok_or_else(|| expected("concrete implementation type"))?;
        let mut requirements = Vec::new();
        while TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Requires))?
            .is_some()
        {
            let path = PathExpression::parse(tokens, &mut k)?
                .ok_or_else(|| expected("trait requirement"))?;
            let target = parse_term_before_left_brace(tokens, &mut k)?
                .ok_or_else(|| expected("requirement target"))?;
            requirements.push(TraitRequirement { path, target });
        }
        TokenLeftBrace::parse(tokens, &mut k)?
            .ok_or_else(|| expected("implementation method block"))?;
        let mut methods = Vec::new();
        while TokenRightBrace::parse(tokens, &mut k)?.is_none() {
            methods.push(
                FunctionDeclaration::parse(tokens, &mut k)?
                    .ok_or_else(|| expected("`#fn` implementation method"))?,
            );
        }
        *i = k;
        Ok(Some(Self {
            parameters,
            requirements,
            path,
            target,
            methods,
        }))
    }
}
