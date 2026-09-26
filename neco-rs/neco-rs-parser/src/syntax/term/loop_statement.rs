use super::parse::expected;
use super::{Block, Term, TypedBinder};
use crate::lexer::{TokenEquals, TokenLeftParen, TokenRightParen};
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoopParameter {
    pub binder: TypedBinder,
    pub initial: Term,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoopStatement {
    pub parameters: Vec<LoopParameter>,
    pub body: Block,
}

impl Parse for LoopStatement {
    type ParseOption = ();

    fn parse_with_option(tokens: &[Token], i: &mut usize, _: Option<()>) -> Result<Option<Self>> {
        let mut k = *i;
        let mut parameters = Vec::new();
        while TokenLeftParen::parse(tokens, &mut k)?.is_some() {
            let binder = TypedBinder::parse(tokens, &mut k)?
                .ok_or_else(|| expected("loop parameter `name : Type`"))?;
            if TokenEquals::parse(tokens, &mut k)?.is_none() {
                return Err(expected("`=` before loop initial value"));
            }
            let initial =
                Term::parse(tokens, &mut k)?.ok_or_else(|| expected("loop initial value"))?;
            if TokenRightParen::parse(tokens, &mut k)?.is_none() {
                return Err(expected("`)` after loop initial value"));
            }
            parameters.push(LoopParameter { binder, initial });
        }
        let Some(body) = Block::parse(tokens, &mut k)? else {
            return Err(expected("loop body"));
        };
        *i = k;
        Ok(Some(Self { parameters, body }))
    }
}
