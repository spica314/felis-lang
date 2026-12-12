use crate::lexer::{
    TokenArrow, TokenCharLiteral, TokenComma, TokenDot, TokenDotArrow, TokenDoubleColon,
    TokenEquals, TokenIdentifier, TokenIntegerLiteral, TokenKeyword, TokenKeywordKind,
    TokenLeftBrace, TokenLeftBracket, TokenLeftParen, TokenRightBrace, TokenRightBracket,
    TokenRightParen, TokenSemicolon, TokenStringLiteral,
};
use crate::{Error, Parse, Result, Token};

use crate::syntax::PathExpression;
use crate::syntax::pattern::is_pattern_start;

use super::*;

pub(super) fn parse_arrow_term(
    tokens: &[Token],
    i: &mut usize,
    option: TermParseOption,
) -> Result<Option<Term>> {
    let Some(left) = parse_forall_term(tokens, i, option)? else {
        return Ok(None);
    };
    if TokenArrow::parse(tokens, i)?.is_some() {
        let result = parse_arrow_term(tokens, i, option)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "arrow result type"))?;
        return Ok(Some(arrow(left, result)));
    }
    if let Some(Token::PartialArrow(span)) = tokens.get(*i) {
        return Err(
            Error::new("`-?>` is allowed only as the final arrow of an action signature")
                .with_span(*span),
        );
    }
    Ok(Some(left))
}

fn arrow(left: Term, result: Term) -> Term {
    let parameter = match left {
        Term::TypedBinder(binder) => ArrowParameter::Binder(binder),
        other => ArrowParameter::Domain(Box::new(other)),
    };
    Term::Arrow(ArrowTerm {
        parameter,
        result: Box::new(result),
    })
}

pub(crate) fn parse_action_signature(
    tokens: &[Token],
    i: &mut usize,
) -> Result<(Term, crate::Span)> {
    let option = TermParseOption {
        stop_at_left_brace: true,
        stop_at_match_arm_boundary: false,
    };
    let mut parameters = Vec::new();
    loop {
        let parameter = parse_application_term(tokens, i, option)?;
        parameters.push(parameter);
        match tokens.get(*i) {
            Some(Token::PartialArrow(span)) => {
                *i += 1;
                let result = parse_application_term(tokens, i, option)?;
                if matches!(
                    tokens.get(*i),
                    Some(Token::Arrow(_) | Token::PartialArrow(_))
                ) {
                    return Err(
                        Error::new("`-?>` must be the final arrow of an action signature")
                            .with_span(tokens[*i].span()),
                    );
                }
                return Ok((
                    parameters
                        .into_iter()
                        .rev()
                        .fold(result, |result, p| arrow(p, result)),
                    *span,
                ));
            }
            Some(Token::Arrow(_)) => *i += 1,
            _ => {
                return Err(Error::expected_at(
                    tokens,
                    *i,
                    "`-?>` as the final arrow of an action signature",
                ));
            }
        }
    }
}

fn parse_forall_term(
    tokens: &[Token],
    i: &mut usize,
    option: TermParseOption,
) -> Result<Option<Term>> {
    if TokenKeyword::parse_with_option(tokens, i, Some(TokenKeywordKind::Forall))?.is_some() {
        let binder = TypedBinder::parse(tokens, i)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "forall binder"))?;
        expect_comma(tokens, i)?;
        let body = Term::parse_with_option(tokens, i, Some(option))?
            .ok_or_else(|| Error::expected_at(tokens, *i, "forall body"))?;
        return Ok(Some(Term::Forall(ForallTerm {
            binder,
            body: Box::new(body),
        })));
    }
    parse_application_term(tokens, i, option).map(Some)
}

fn parse_application_term(
    tokens: &[Token],
    i: &mut usize,
    option: TermParseOption,
) -> Result<Term> {
    let mut term = parse_postfix_term(tokens, i, option)?;
    loop {
        if option.stop_at_left_brace && matches!(tokens.get(*i), Some(Token::LeftBrace(_))) {
            break;
        }
        if option.stop_at_match_arm_boundary
            && looks_like_match_arm_boundary(tokens, *i)
            && !looks_like_numeric_literal_suffix_continuation(&term, tokens, *i)
        {
            break;
        }
        if is_term_start(tokens, *i) {
            let argument = parse_postfix_term(tokens, i, option)?;
            term = match term {
                Term::Application {
                    callee,
                    mut arguments,
                } => {
                    arguments.push(argument);
                    Term::Application { callee, arguments }
                }
                other => Term::Application {
                    callee: Box::new(other),
                    arguments: vec![argument],
                },
            };
            continue;
        }
        break;
    }
    Ok(term)
}

pub(super) fn parse_postfix_term(
    tokens: &[Token],
    i: &mut usize,
    option: TermParseOption,
) -> Result<Term> {
    let mut term = parse_primary_term(tokens, i)?;
    loop {
        if TokenLeftBracket::parse(tokens, i)?.is_some() {
            let argument = Term::parse(tokens, i)?
                .ok_or_else(|| Error::expected_at(tokens, *i, "bracket suffix argument"))?;
            let Some(_) = TokenRightBracket::parse(tokens, i)? else {
                return Err(Error::expected_at(tokens, *i, "`]` after bracket suffix"));
            };
            term = match term {
                Term::Application {
                    callee,
                    mut arguments,
                } => {
                    arguments.push(argument);
                    Term::Application { callee, arguments }
                }
                other => Term::Application {
                    callee: Box::new(other),
                    arguments: vec![argument],
                },
            };
            continue;
        }
        if TokenDoubleColon::parse(tokens, i)?.is_some() {
            let Some(segment) = TokenIdentifier::parse(tokens, i)? else {
                return Err(Error::expected_at(tokens, *i, "path segment after `::`"));
            };
            term = append_path_segment(term, segment)?;
            continue;
        }
        if TokenDotArrow::parse(tokens, i)?.is_some() {
            let method = expect_identifier(tokens, i)?;
            term = Term::MethodCall {
                receiver: Box::new(term),
                method,
            };
            continue;
        }
        if TokenDot::parse(tokens, i)?.is_some() {
            let field = expect_identifier(tokens, i)?;
            term = Term::FieldAccess {
                receiver: Box::new(term),
                field,
            };
            continue;
        }
        if !option.stop_at_left_brace && matches!(tokens.get(*i), Some(Token::LeftBrace(_))) {
            match term {
                Term::Path(path) => {
                    term = Term::StructLiteral {
                        path,
                        fields: parse_struct_literal_fields(tokens, i)?,
                    };
                    continue;
                }
                other => {
                    term = other;
                }
            }
        }
        break;
    }
    Ok(term)
}

fn append_path_segment(term: Term, segment: TokenIdentifier) -> Result<Term> {
    match term {
        Term::Path(mut path) => {
            if let Some(span) = &mut path.span {
                span.end = segment.span.end;
            }
            path.segments.push(segment);
            Ok(Term::Path(path))
        }
        Term::Application { callee, arguments } => {
            let Term::Path(mut path) = *callee else {
                return Err(Error::Message(
                    "`::` can only extend a path expression".to_string(),
                ));
            };
            if let Some(span) = &mut path.span {
                span.end = segment.span.end;
            }
            path.segments.push(segment);
            Ok(Term::Application {
                callee: Box::new(Term::Path(path)),
                arguments,
            })
        }
        _ => Err(Error::Message(
            "`::` can only extend a path expression".to_string(),
        )),
    }
}

fn parse_primary_term(tokens: &[Token], i: &mut usize) -> Result<Term> {
    if matches!(tokens.get(*i), Some(Token::Keyword(keyword)) if keyword.kind == TokenKeywordKind::Alloca)
    {
        return Err(Error::Message(
            "`#alloca` has been removed; allocate owned arrays with the value API".to_string(),
        ));
    }
    if let Some(Token::Keyword(keyword)) = tokens.get(*i) {
        let removed = match keyword.kind {
            TokenKeywordKind::Excl => Some("`#excl` has been removed with reference syntax"),
            TokenKeywordKind::Borrow => Some("`#borrow` has been removed with reference syntax"),
            _ => None,
        };
        if let Some(message) = removed {
            return Err(Error::Message(message.to_string()));
        }
    }
    if TokenKeyword::parse_with_option(tokens, i, Some(TokenKeywordKind::If))?.is_some() {
        let branch = IfStatement::parse(tokens, i)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "if expression"))?;
        branch.require_else()?;
        return Ok(Term::If(branch));
    }
    if TokenKeyword::parse_with_option(tokens, i, Some(TokenKeywordKind::Loop))?.is_some() {
        return Ok(Term::Loop(LoopStatement::parse(tokens, i)?.ok_or_else(
            || Error::expected_at(tokens, *i, "loop expression"),
        )?));
    }

    if TokenKeyword::parse_with_option(tokens, i, Some(TokenKeywordKind::Match))?.is_some() {
        return Ok(Term::Match(MatchExpression::parse(tokens, i)?.ok_or_else(
            || Error::expected_at(tokens, *i, "match expression"),
        )?));
    }

    if matches!(tokens.get(*i), Some(Token::LeftBrace(_))) {
        return Ok(Term::Block(Block::parse(tokens, i)?.ok_or_else(|| {
            Error::expected_at(tokens, *i, "block expression")
        })?));
    }

    if TokenLeftParen::parse(tokens, i)?.is_some() {
        if TokenRightParen::parse(tokens, i)?.is_some() {
            return Ok(Term::Unit);
        }
        if looks_like_typed_binder(tokens, *i) {
            let binder = TypedBinder::parse(tokens, i)?
                .ok_or_else(|| Error::expected_at(tokens, *i, "typed binder"))?;
            expect_right_paren(tokens, i)?;
            return Ok(Term::TypedBinder(binder));
        }
        let inner = Term::parse(tokens, i)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "grouped expression"))?;
        if TokenComma::parse(tokens, i)?.is_some() {
            let mut elements = vec![inner];
            while TokenRightParen::parse(tokens, i)?.is_none() {
                elements.push(
                    Term::parse(tokens, i)?
                        .ok_or_else(|| Error::expected_at(tokens, *i, "tuple element"))?,
                );
                if TokenComma::parse(tokens, i)?.is_none() {
                    expect_right_paren(tokens, i)?;
                    break;
                }
            }
            return Ok(Term::Tuple(elements));
        }
        expect_right_paren(tokens, i)?;
        return Ok(Term::Group(Box::new(inner)));
    }

    if let Some(text) = TokenStringLiteral::parse(tokens, i)? {
        return Ok(Term::StringLiteral(super::Literal {
            value: parse_string_literal(&text.lexeme)?,
            span: Some(text.span),
        }));
    }

    if let Some(ch) = TokenCharLiteral::parse(tokens, i)? {
        return Ok(Term::CharLiteral(super::Literal {
            value: parse_char_literal(&ch.lexeme)?,
            span: Some(ch.span),
        }));
    }

    if let Some(number) = TokenIntegerLiteral::parse(tokens, i)? {
        return Ok(Term::IntegerLiteral(super::Literal {
            value: number.lexeme,
            span: Some(number.span),
        }));
    }

    if matches!(
        tokens.get(*i),
        Some(Token::Ampersand(_) | Token::AmpersandCaret(_))
    ) {
        return Err(Error::Message(
            "source reference types `& T` and `&^ T` have been removed; pass and return owned values".to_string(),
        ));
    }

    if is_path_start(tokens, *i) {
        return Ok(Term::Path(PathExpression::parse(tokens, i)?.ok_or_else(
            || Error::expected_at(tokens, *i, "path expression"),
        )?));
    }

    Err(Error::expected_at(tokens, *i, "term"))
}

fn parse_struct_literal_fields(tokens: &[Token], i: &mut usize) -> Result<Vec<StructLiteralField>> {
    let Some(_) = TokenLeftBrace::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "struct literal field block"));
    };
    let mut fields = Vec::new();
    while TokenRightBrace::parse(tokens, i)?.is_none() {
        let name = expect_identifier(tokens, i)?;
        let Some(_) = TokenEquals::parse(tokens, i)? else {
            return Err(Error::expected_at(
                tokens,
                *i,
                "`=` after struct literal field name",
            ));
        };
        let value = Term::parse(tokens, i)?
            .ok_or_else(|| Error::expected_at(tokens, *i, "struct literal field value"))?;
        fields.push(StructLiteralField { name, value });
        if TokenComma::parse(tokens, i)?.is_some() {
            continue;
        }
        expect_right_brace(tokens, i)?;
        break;
    }
    Ok(fields)
}

fn is_term_start(tokens: &[Token], i: usize) -> bool {
    matches!(
        tokens.get(i),
        Some(Token::StringLiteral(_))
            | Some(Token::CharLiteral(_))
            | Some(Token::IntegerLiteral(_))
            | Some(Token::Identifier(_))
            | Some(Token::Ampersand(_))
            | Some(Token::AmpersandCaret(_))
            | Some(Token::LeftParen(_))
            | Some(Token::LeftBrace(_))
    ) || matches!(
        tokens.get(i),
        Some(Token::Keyword(keyword))
            if matches!(
                keyword.kind,
                TokenKeywordKind::Package
                    | TokenKeywordKind::Alloca
                    | TokenKeywordKind::Match
                    | TokenKeywordKind::Forall
                    | TokenKeywordKind::If
                    | TokenKeywordKind::Loop
            )
    )
}

fn is_path_start(tokens: &[Token], i: usize) -> bool {
    matches!(tokens.get(i), Some(Token::Identifier(_)))
        || matches!(
            tokens.get(i),
            Some(Token::Keyword(keyword)) if keyword.kind == TokenKeywordKind::Package
        )
}

fn looks_like_typed_binder(tokens: &[Token], i: usize) -> bool {
    matches!(tokens.get(i), Some(Token::Identifier(_)))
        && matches!(tokens.get(i + 1), Some(Token::Colon(_)))
}

fn looks_like_match_arm_boundary(tokens: &[Token], i: usize) -> bool {
    if !is_pattern_start(tokens, i) {
        return false;
    }

    let mut index = i;
    let mut bracket_depth = 0usize;
    while let Some(token) = tokens.get(index) {
        match token {
            Token::FatArrow(_) if bracket_depth == 0 => return true,
            Token::RightBrace(_) if bracket_depth == 0 => return false,
            Token::LeftBracket(_) => bracket_depth += 1,
            Token::RightBracket(_) => {
                if bracket_depth == 0 {
                    return false;
                }
                bracket_depth -= 1;
            }
            Token::Identifier(_) | Token::DoubleColon(_) | Token::Underscore(_) => {}
            Token::Keyword(keyword) if keyword.kind == TokenKeywordKind::Package => {}
            _ => return false,
        }
        index += 1;
    }
    false
}

fn looks_like_numeric_literal_suffix_continuation(term: &Term, tokens: &[Token], i: usize) -> bool {
    matches!(term, Term::IntegerLiteral(_))
        && matches!(
            tokens.get(i),
            Some(Token::Identifier(identifier)) if identifier.lexeme == "i32" || identifier.lexeme == "u8"
        )
}

fn expect_identifier(tokens: &[Token], i: &mut usize) -> Result<String> {
    let Some(identifier) = TokenIdentifier::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "identifier"));
    };
    Ok(identifier.lexeme)
}

pub(super) fn expect_semicolon(tokens: &[Token], i: &mut usize) -> Result<()> {
    let Some(_) = TokenSemicolon::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "`;`"));
    };
    Ok(())
}

pub(super) fn expect_comma(tokens: &[Token], i: &mut usize) -> Result<()> {
    let Some(_) = TokenComma::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "`,`"));
    };
    Ok(())
}

fn expect_right_paren(tokens: &[Token], i: &mut usize) -> Result<()> {
    let Some(_) = TokenRightParen::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "`)`"));
    };
    Ok(())
}

pub(super) fn expect_right_brace(tokens: &[Token], i: &mut usize) -> Result<()> {
    let Some(_) = TokenRightBrace::parse(tokens, i)? else {
        return Err(Error::expected_at(tokens, *i, "`}`"));
    };
    Ok(())
}

fn parse_char_literal(lexeme: &str) -> Result<char> {
    let inner = lexeme
        .strip_prefix('\'')
        .and_then(|text| text.strip_suffix('\''))
        .ok_or_else(|| invalid("char literal"))?;
    if let Some(escaped) = inner.strip_prefix('\\') {
        return match escaped {
            "'" => Ok('\''),
            "\"" => Ok('"'),
            "\\" => Ok('\\'),
            "0" => Ok('\0'),
            "n" => Ok('\n'),
            "r" => Ok('\r'),
            "t" => Ok('\t'),
            _ => Err(invalid("char literal escape sequence")),
        };
    }
    let mut chars = inner.chars();
    let Some(ch) = chars.next() else {
        return Err(invalid("empty char literal"));
    };
    if chars.next().is_some() {
        return Err(invalid("char literal with more than one character"));
    }
    if !ch.is_ascii() {
        return Err(Error::Message("char literal must be ASCII".to_string()));
    }
    Ok(ch)
}

fn parse_string_literal(lexeme: &str) -> Result<String> {
    let inner = lexeme
        .strip_prefix('"')
        .and_then(|text| text.strip_suffix('"'))
        .ok_or_else(|| invalid("string literal"))?;
    let mut result = String::new();
    let mut chars = inner.chars();
    while let Some(ch) = chars.next() {
        if ch != '\\' {
            result.push(ch);
            continue;
        }
        let Some(escaped) = chars.next() else {
            return Err(invalid("string literal escape sequence"));
        };
        let value = match escaped {
            '\'' => '\'',
            '"' => '"',
            '\\' => '\\',
            '0' => '\0',
            'n' => '\n',
            'r' => '\r',
            't' => '\t',
            _ => return Err(invalid("string literal escape sequence")),
        };
        result.push(value);
    }
    Ok(result)
}

pub(super) fn expected(what: &str) -> Error {
    Error::Message(format!("expected {what}"))
}

fn invalid(what: &str) -> Error {
    Error::Message(format!("invalid {what}"))
}
