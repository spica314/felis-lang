use std::collections::HashSet;

use crate::lexer::{
    TokenColon, TokenIdentifier, TokenKeyword, TokenKeywordKind, TokenLeftBrace, TokenLeftParen,
    TokenRightBrace, TokenRightParen,
};
use crate::syntax::{Block, Term, term::parse_action_signature};
use crate::{Error, Parse, Result, Span, Token};

use super::parse_term_before_left_brace;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModelDeclaration {
    pub name: TokenIdentifier,
    pub state: Term,
    pub members: Vec<ModelMember>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModelMember {
    pub kind: ModelMemberKind,
    pub name: TokenIdentifier,
    /// The signature uses ordinary arrow nodes. An action records its final
    /// partial arrow separately because partiality belongs to the transition.
    pub ty: Term,
    pub body: Block,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ModelMemberKind {
    Init,
    Action {
        partial_arrow: Span,
        guard: Option<ModelGuard>,
    },
    Invariant,
    Terminal,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModelGuard {
    pub span: Span,
    pub condition: Box<Term>,
}

impl Parse for ModelDeclaration {
    type ParseOption = ();

    fn parse_with_option(tokens: &[Token], i: &mut usize, _: Option<()>) -> Result<Option<Self>> {
        let mut k = *i;
        if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Model))?.is_none()
        {
            return Ok(None);
        }
        let name = parse_name(tokens, &mut k, "model name")?;
        let state = parse_term_before_left_brace(tokens, &mut k)?
            .ok_or_else(|| Error::expected_at(tokens, k, "model state type"))?;
        TokenLeftBrace::parse(tokens, &mut k)?
            .ok_or_else(|| Error::expected_at(tokens, k, "model body"))?;

        let mut names = HashSet::new();
        let mut members = Vec::new();
        while TokenRightBrace::parse(tokens, &mut k)?.is_none() {
            let member = parse_member(tokens, &mut k)?;
            if !names.insert(member.name.lexeme.clone()) {
                return Err(
                    Error::new(format!("duplicate model member `{}`", member.name.lexeme))
                        .with_span(member.name.span),
                );
            }
            members.push(member);
        }
        *i = k;
        Ok(Some(Self {
            name,
            state,
            members,
        }))
    }
}

fn parse_name(tokens: &[Token], i: &mut usize, what: &str) -> Result<TokenIdentifier> {
    let name =
        TokenIdentifier::parse(tokens, i)?.ok_or_else(|| Error::expected_at(tokens, *i, what))?;
    TokenColon::parse(tokens, i)?
        .ok_or_else(|| Error::expected_at(tokens, *i, "`:` after name"))?;
    Ok(name)
}

fn parse_member(tokens: &[Token], i: &mut usize) -> Result<ModelMember> {
    use TokenKeywordKind::{Action, Init, Invariant, Terminal};
    let Some(Token::Keyword(keyword)) = tokens.get(*i) else {
        return Err(expected_member(tokens, *i));
    };
    if !matches!(keyword.kind, Init | Action | Invariant | Terminal) {
        return Err(expected_member(tokens, *i));
    }
    *i += 1;
    let name = parse_name(tokens, i, "model member name")?;
    let (kind, ty) = if keyword.kind == Action {
        let (ty, partial_arrow) = parse_action_signature(tokens, i)?;
        let guard = if TokenKeyword::parse_with_option(tokens, i, Some(TokenKeywordKind::When))?
            .is_some()
        {
            let open = TokenLeftParen::parse(tokens, i)?
                .ok_or_else(|| Error::expected_at(tokens, *i, "`(` after `#when`"))?;
            let condition = Term::parse(tokens, i)?
                .ok_or_else(|| Error::expected_at(tokens, *i, "action guard"))?;
            let close = TokenRightParen::parse(tokens, i)?
                .ok_or_else(|| Error::expected_at(tokens, *i, "`)` after action guard"))?;
            Some(ModelGuard {
                span: Span {
                    start: open.span.start,
                    end: close.span.end,
                },
                condition: Box::new(condition),
            })
        } else {
            None
        };
        (
            ModelMemberKind::Action {
                partial_arrow,
                guard,
            },
            ty,
        )
    } else {
        let kind = match keyword.kind {
            Init => ModelMemberKind::Init,
            Invariant => ModelMemberKind::Invariant,
            Terminal => ModelMemberKind::Terminal,
            _ => unreachable!("model member keyword was checked"),
        };
        let ty = parse_term_before_left_brace(tokens, i)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "model member type"))?;
        (kind, ty)
    };
    let body = Block::parse(tokens, i)?
        .ok_or_else(|| Error::expected_at(tokens, *i, "model member body"))?;
    Ok(ModelMember {
        kind,
        name,
        ty,
        body,
    })
}

fn expected_member(tokens: &[Token], i: usize) -> Error {
    Error::expected_at(
        tokens,
        i,
        "`#init`, `#action`, `#invariant`, `#terminal`, or `}`",
    )
}
