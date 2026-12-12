use super::TermParseOption;
use super::parse::expected;
use super::{Block, ElseBranch, Term};
use crate::lexer::{TokenKeyword, TokenKeywordKind};
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IfStatement {
    /// Exact parser range; None for generated syntax.
    pub span: Option<crate::Span>,
    pub condition: Box<Term>,
    pub then_block: Block,
    pub else_branch: Option<ElseBranch>,
}

impl Parse for IfStatement {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let start = if *i > 0
            && matches!(&tokens[*i - 1], Token::Keyword(t) if t.kind == crate::TokenKeywordKind::If)
        {
            *i - 1
        } else {
            *i
        };
        let mut k = *i;
        let Some(condition) = Term::parse_with_option(
            tokens,
            &mut k,
            Some(TermParseOption {
                stop_at_left_brace: true,
                stop_at_match_arm_boundary: false,
            }),
        )?
        else {
            return Ok(None);
        };
        let Some(then_block) = Block::parse(tokens, &mut k)? else {
            return Err(expected("then block after if condition"));
        };
        let else_branch =
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Else))?
                .is_some()
            {
                if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::If))?
                    .is_some()
                {
                    Some(ElseBranch::If(Box::new(
                        IfStatement::parse(tokens, &mut k)?
                            .ok_or_else(|| expected("if statement after `else if`"))?,
                    )))
                } else {
                    Some(ElseBranch::Block(
                        Block::parse(tokens, &mut k)?.ok_or_else(|| expected("else block"))?,
                    ))
                }
            } else {
                None
            };
        *i = k;
        Ok(Some(Self {
            span: Some(crate::Span {
                start: tokens[start].span().start,
                end: tokens[k - 1].span().end,
            }),
            condition: Box::new(condition),
            then_block,
            else_branch,
        }))
    }
}

impl IfStatement {
    pub(crate) fn require_else(&self) -> Result<()> {
        match &self.else_branch {
            Some(ElseBranch::Block(_)) => Ok(()),
            Some(ElseBranch::If(branch)) => branch.require_else(),
            None => Err(expected("`#else` in if expression")),
        }
    }
}
