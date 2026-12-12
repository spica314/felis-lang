use super::{
    IfStatement, LetStatement, TermParseOption,
    parse::{expect_right_brace, expect_semicolon},
};
use super::{Statement, Term};
use crate::lexer::{
    TokenKeyword, TokenKeywordKind, TokenLeftBrace, TokenRightBrace, TokenSemicolon,
};
use crate::syntax::Item;
use crate::{Parse, Result, Token};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Block {
    /// Exact parser range; None for generated syntax.
    pub span: Option<crate::Span>,
    pub statements: Vec<Statement>,
    /// Source ranges parallel to statements, including return/break/continue keywords.
    pub statement_spans: Vec<Option<crate::Span>>,
    pub tail: Option<Box<Term>>,
}

impl Parse for Block {
    type ParseOption = ();

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        _: Option<Self::ParseOption>,
    ) -> Result<Option<Self>> {
        let start = *i;
        let mut k = *i;
        let Some(_) = TokenLeftBrace::parse(tokens, &mut k)? else {
            return Ok(None);
        };

        let mut statements = Vec::new();
        let mut statement_spans = Vec::new();
        let mut tail = None;
        while TokenRightBrace::parse(tokens, &mut k)?.is_none() {
            if matches!(&tokens[k], Token::Keyword(keyword) if keyword.kind == TokenKeywordKind::Model)
            {
                return Err(crate::Error::new("`#model` must be declared at module scope")
                    .with_span(tokens[k].span()));
            }
            let statement_start = k;
            let mut item_k = k;
            if let Some(item) = Item::parse(tokens, &mut item_k)? {
                k = item_k;
                statements.push(Statement::Item(Box::new(item)));
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
                continue;
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Let))?
                .is_some()
            {
                let Some(statement) = LetStatement::parse(tokens, &mut k)? else {
                    return Err(crate::Error::expected_at(tokens, k, "let statement"));
                };
                statements.push(Statement::Let(statement));
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
                continue;
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::LetRef))?
                .is_some()
            {
                return Err(crate::Error::Message(
                    "`#letref` has been removed; pass and return owned values".to_string(),
                ));
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::If))?
                .is_some()
            {
                let Some(statement) = IfStatement::parse(tokens, &mut k)? else {
                    return Err(crate::Error::expected_at(tokens, k, "if statement"));
                };
                if TokenSemicolon::parse(tokens, &mut k)?.is_some() {
                    statements.push(Statement::If(statement));
                    statement_spans.push(Some(crate::Span {
                        start: tokens[statement_start].span().start,
                        end: tokens[k - 1].span().end,
                    }));
                    continue;
                }
                statement.require_else()?;
                tail = Some(Box::new(Term::If(statement)));
                expect_right_brace(tokens, &mut k)?;
                break;
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Return))?
                .is_some()
            {
                if matches!(tokens.get(k), Some(Token::Semicolon(_))) {
                    return Err(crate::Error::expected_at(
                        tokens,
                        k,
                        "return operand (use () for Unit)",
                    ));
                }
                let value = Term::parse(tokens, &mut k)?.ok_or_else(|| {
                    crate::Error::expected_at(tokens, k, "return operand (use () for Unit)")
                })?;
                expect_semicolon(tokens, &mut k)?;
                statements.push(Statement::Return(Box::new(value)));
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
                continue;
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Break))?
                .is_some()
            {
                let value = if matches!(tokens.get(k), Some(Token::Semicolon(_))) {
                    None
                } else {
                    Some(Box::new(Term::parse(tokens, &mut k)?.ok_or_else(|| {
                        crate::Error::expected_at(tokens, k, "break result")
                    })?))
                };
                expect_semicolon(tokens, &mut k)?;
                statements.push(Statement::Break(value));
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
                continue;
            }
            if TokenKeyword::parse_with_option(tokens, &mut k, Some(TokenKeywordKind::Continue))?
                .is_some()
            {
                let mut arguments = Vec::new();
                while !matches!(tokens.get(k), Some(Token::Semicolon(_))) {
                    arguments.push(super::parse::parse_postfix_term(
                        tokens,
                        &mut k,
                        TermParseOption::default(),
                    )?);
                }
                expect_semicolon(tokens, &mut k)?;
                statements.push(Statement::Continue(arguments));
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
                continue;
            }

            let Some(expression) = Term::parse(tokens, &mut k)? else {
                return Err(crate::Error::expected_at(
                    tokens,
                    k,
                    "block statement or tail expression",
                ));
            };
            if TokenSemicolon::parse(tokens, &mut k)?.is_some() {
                statements.push(match expression {
                    Term::Loop(loop_expr) => Statement::Loop(loop_expr),
                    other => Statement::Expression(Box::new(other)),
                });
                statement_spans.push(Some(crate::Span {
                    start: tokens[statement_start].span().start,
                    end: tokens[k - 1].span().end,
                }));
            } else {
                tail = Some(Box::new(expression));
                expect_right_brace(tokens, &mut k)?;
                break;
            }
        }

        *i = k;
        Ok(Some(Self {
            span: Some(crate::Span {
                start: tokens[start].span().start,
                end: tokens[k - 1].span().end,
            }),
            statements,
            statement_spans,
            tail,
        }))
    }
}

impl Block {
    /// Whether this lexical body contains a return, excluding nested declarations.
    pub fn contains_return(&self) -> bool {
        fn branch(b: &super::IfStatement) -> bool {
            term(&b.condition)
                || b.then_block.contains_return()
                || match &b.else_branch {
                    Some(super::ElseBranch::Block(b)) => b.contains_return(),
                    Some(super::ElseBranch::If(b)) => branch(b),
                    None => false,
                }
        }
        fn loop_(l: &super::LoopStatement) -> bool {
            l.parameters.iter().any(|p| term(&p.initial)) || l.body.contains_return()
        }
        fn term(t: &Term) -> bool {
            match t {
                Term::Block(b) => b.contains_return(),
                Term::If(b) => branch(b),
                Term::Loop(l) => loop_(l),
                Term::Match(m) => {
                    term(&m.scrutinee)
                        || m.arms
                            .iter()
                            .any(|a| a.guard.as_deref().is_some_and(term) || term(&a.result))
                }
                Term::Group(t)
                | Term::FieldAccess { receiver: t, .. }
                | Term::MethodCall { receiver: t, .. } => term(t),
                Term::Tuple(ts) => ts.iter().any(term),
                Term::Application { callee, arguments } => {
                    term(callee) || arguments.iter().any(term)
                }
                Term::StructLiteral { fields, .. } => fields.iter().any(|f| term(&f.value)),
                _ => false,
            }
        }
        self.statements.iter().any(|s| match s {
            Statement::Return(_) => true,
            Statement::Let(l) => term(&l.value),
            Statement::Expression(t) | Statement::Break(Some(t)) => term(t),
            Statement::Continue(ts) => ts.iter().any(term),
            Statement::If(b) => branch(b),
            Statement::Loop(l) => loop_(l),
            Statement::Item(_) | Statement::Break(None) => false,
        }) || self.tail.as_deref().is_some_and(term)
    }
}
