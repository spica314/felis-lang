use crate::{Error, Result, lossless::SourcePieceKind};
use std::ops::Range;

use super::*;

fn skip_trivia(
    chars: &[char],
    i: &mut usize,
    r: &mut usize,
    c: &mut usize,
    observe: &mut impl FnMut(SourcePieceKind, Range<usize>),
) -> Result<()> {
    while *i < chars.len() {
        if chars[*i].is_whitespace() {
            let start_i = *i;
            while *i < chars.len() && chars[*i].is_whitespace() {
                if chars[*i] == '\n' {
                    *r += 1;
                    *c = 0;
                } else {
                    *c += 1;
                }
                *i += 1;
            }
            observe(SourcePieceKind::Whitespace, start_i..*i);
            continue;
        }

        if chars[*i..].starts_with(&['/', '/']) {
            let start_i = *i;
            while *i < chars.len() {
                let ch = chars[*i];
                *i += 1;
                if ch == '\n' {
                    *r += 1;
                    *c = 0;
                    break;
                }
                *c += 1;
            }
            let mut end = *i;
            if chars.get(end.wrapping_sub(1)) == Some(&'\n') {
                end -= 1;
                if end > start_i && chars[end - 1] == '\r' {
                    end -= 1;
                }
            }
            observe(SourcePieceKind::LineComment, start_i..end);
            if end < *i {
                observe(SourcePieceKind::Whitespace, end..*i);
            }
            continue;
        }

        if chars[*i..].starts_with(&['/', '*']) {
            let start_i = *i;
            let start = FilePos { r: *r, c: *c };
            *i += 2;
            *c += 2;
            while *i < chars.len() && !chars[*i..].starts_with(&['*', '/']) {
                if chars[*i] == '\n' {
                    *r += 1;
                    *c = 0;
                } else {
                    *c += 1;
                }
                *i += 1;
            }
            if *i < chars.len() {
                *i += 2;
                *c += 2;
            } else {
                return Err(Error::MessageWithSpan(
                    "unterminated block comment".to_string(),
                    Span {
                        start,
                        end: FilePos { r: *r, c: *c },
                    },
                ));
            }
            observe(SourcePieceKind::BlockComment, start_i..*i);
            continue;
        }

        break;
    }
    Ok(())
}

pub(crate) fn lex(source: &str) -> Result<Vec<Token>> {
    scan(source, |_, _| {})
}

// Observer ranges count Unicode scalars, directly from the scanner cursor, rather
// than reconstructing offsets from diagnostic row/column spans.
pub(crate) fn scan(
    source: &str,
    mut observe: impl FnMut(SourcePieceKind, Range<usize>),
) -> Result<Vec<Token>> {
    let chars: Vec<_> = source.chars().collect();

    let mut tokens = vec![];
    let mut i = 0;
    let mut r = 0;
    let mut c = 0;

    let mut token_start = None;
    while i < chars.len() {
        if let Some(start) = token_start.take() {
            observe(SourcePieceKind::Token(tokens.len() - 1), start..i);
        }
        skip_trivia(&chars, &mut i, &mut r, &mut c, &mut observe)?;
        if i == chars.len() {
            break;
        }

        token_start = Some(i);
        if chars[i] == '#' {
            // keyword
            let start = FilePos { r, c };
            let start_i = i;
            i += 1;
            c += 1;
            while i < chars.len()
                && (chars[i].is_ascii_alphanumeric() || chars[i] == '_' || chars[i] == '-')
            {
                i += 1;
                c += 1;
            }
            let lexeme: String = chars[start_i..i].iter().collect();
            let kind = match lexeme.as_str() {
                "#as" => TokenKeywordKind::As,
                "#bind_builtin" => TokenKeywordKind::BindBuiltin,
                "#block_x" => TokenKeywordKind::BlockX,
                "#return" => TokenKeywordKind::Return,
                "#break" => TokenKeywordKind::Break,
                "#compile_ptx" => TokenKeywordKind::CompilePtx,
                "#continue" => TokenKeywordKind::Continue,
                "#entrypoint" => TokenKeywordKind::EntryPoint,
                "#else" => TokenKeywordKind::Else,
                "#fn" => TokenKeywordKind::Fn,
                "#struct" => TokenKeywordKind::Struct,
                "#trait" => TokenKeywordKind::Trait,
                "#impl" => TokenKeywordKind::Impl,
                "#requires" => TokenKeywordKind::Requires,
                "#pub" => TokenKeywordKind::Pub,
                "#type" => TokenKeywordKind::Type,
                "#type_alias" => TokenKeywordKind::TypeAlias,
                "#theorem" => TokenKeywordKind::Theorem,
                "#model" => TokenKeywordKind::Model,
                "#init" => TokenKeywordKind::Init,
                "#action" => TokenKeywordKind::Action,
                "#invariant" => TokenKeywordKind::Invariant,
                "#terminal" => TokenKeywordKind::Terminal,
                "#when" => TokenKeywordKind::When,
                "#to" => TokenKeywordKind::To,
                "#prop" => TokenKeywordKind::Prop,
                "#if" => TokenKeywordKind::If,
                "#match" => TokenKeywordKind::Match,
                "#let" => TokenKeywordKind::Let,
                "#letref" => TokenKeywordKind::LetRef,
                "#alloca" => TokenKeywordKind::Alloca,
                "#loop" => TokenKeywordKind::Loop,
                "#use" => TokenKeywordKind::Use,
                "#mod" => TokenKeywordKind::Mod,
                "#with" => TokenKeywordKind::With,
                "#excl" => TokenKeywordKind::Excl,
                "#borrow" => TokenKeywordKind::Borrow,
                "#forall" => TokenKeywordKind::Forall,
                "#package" => TokenKeywordKind::Package,
                _ => {
                    return Err(Error::MessageWithSpan(
                        format!("unknown keyword `{lexeme}`"),
                        Span {
                            start,
                            end: FilePos { r, c },
                        },
                    ));
                }
            };
            tokens.push(Token::Keyword(TokenKeyword {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
                lexeme,
                kind,
            }));
            continue;
        }

        /* symbols */
        if chars[i..].starts_with(&[':', ':']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::DoubleColon(TokenDoubleColon {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        if chars[i..].starts_with(&['-', '?', '>']) {
            let start = FilePos { r, c };
            i += 3;
            c += 3;
            tokens.push(Token::PartialArrow(Span {
                start,
                end: FilePos { r, c },
            }));
            continue;
        }
        if chars[i..].starts_with(&['-', '>']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::Arrow(TokenArrow {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        if chars[i..].starts_with(&['=', '>']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::FatArrow(TokenFatArrow {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        if chars[i..].starts_with(&['<', '-']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::LeftArrow(TokenLeftArrow {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        if chars[i..].starts_with(&['.', '>']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::DotArrow(TokenDotArrow {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        if chars[i..].starts_with(&['&', '^']) {
            let start = FilePos { r, c };
            i += 2;
            c += 2;
            tokens.push(Token::AmpersandCaret(TokenAmpersandCaret {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
            }));
            continue;
        }
        let start = FilePos { r, c };
        let token = match chars[i] {
            '(' => Some(Token::LeftParen(TokenLeftParen {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            ')' => Some(Token::RightParen(TokenRightParen {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '{' => Some(Token::LeftBrace(TokenLeftBrace {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '}' => Some(Token::RightBrace(TokenRightBrace {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '[' => Some(Token::LeftBracket(TokenLeftBracket {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            ']' => Some(Token::RightBracket(TokenRightBracket {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            ':' => Some(Token::Colon(TokenColon {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            ';' => Some(Token::Semicolon(TokenSemicolon {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            ',' => Some(Token::Comma(TokenComma {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '=' => Some(Token::Equals(TokenEquals {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '&' => Some(Token::Ampersand(TokenAmpersand {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '_' => Some(Token::Underscore(TokenUnderscore {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            '.' => Some(Token::Dot(TokenDot {
                span: Span {
                    start,
                    end: FilePos { r, c: c + 1 },
                },
            })),
            _ => None,
        };
        if let Some(token) = token {
            tokens.push(token);
            i += 1;
            c += 1;
            continue;
        }

        /* literals */
        let start = FilePos { r, c };
        let start_i = i;
        if chars[i] == '"' {
            let mut terminated = false;
            i += 1;
            c += 1;
            while i < chars.len() {
                if chars[i] == '"' {
                    i += 1;
                    c += 1;
                    terminated = true;
                    let lexeme: String = chars[start_i..i].iter().collect();
                    tokens.push(Token::StringLiteral(TokenStringLiteral {
                        span: Span {
                            start,
                            end: FilePos { r, c },
                        },
                        lexeme,
                    }));
                    break;
                }
                if chars[i] == '\\' && i + 1 < chars.len() {
                    i += 1;
                    c += 1;
                }
                if chars[i] == '\n' {
                    r += 1;
                    c = 0;
                } else {
                    c += 1;
                }
                i += 1;
            }
            if !terminated {
                return Err(Error::MessageWithSpan(
                    "unterminated string literal".to_string(),
                    Span {
                        start,
                        end: FilePos { r, c },
                    },
                ));
            }
            continue;
        }
        if chars[i] == '\'' {
            let mut terminated = false;
            i += 1;
            c += 1;
            while i < chars.len() {
                if chars[i] == '\'' {
                    i += 1;
                    c += 1;
                    terminated = true;
                    let lexeme: String = chars[start_i..i].iter().collect();
                    tokens.push(Token::CharLiteral(TokenCharLiteral {
                        span: Span {
                            start,
                            end: FilePos { r, c },
                        },
                        lexeme,
                    }));
                    break;
                }
                if chars[i] == '\\' && i + 1 < chars.len() {
                    i += 1;
                    c += 1;
                }
                if chars[i] == '\n' {
                    r += 1;
                    c = 0;
                } else {
                    c += 1;
                }
                i += 1;
            }
            if !terminated {
                return Err(Error::MessageWithSpan(
                    "unterminated char literal".to_string(),
                    Span {
                        start,
                        end: FilePos { r, c },
                    },
                ));
            }
            continue;
        }
        if chars[i].is_ascii_digit()
            || (chars[i] == '-' && i + 1 < chars.len() && chars[i + 1].is_ascii_digit())
        {
            i += 1;
            c += 1;
            if chars[start_i] == '-' {
                i += 1;
                c += 1;
            }
            let digit_start = if chars[start_i] == '-' {
                start_i + 1
            } else {
                start_i
            };
            if chars[digit_start] == '0' && i < chars.len() && matches!(chars[i], 'x' | 'X') {
                i += 1;
                c += 1;
                while i < chars.len() && chars[i].is_ascii_hexdigit() {
                    i += 1;
                    c += 1;
                }
            } else {
                while i < chars.len() && chars[i].is_ascii_digit() {
                    i += 1;
                    c += 1;
                }
                if i + 1 < chars.len() && chars[i] == '.' && chars[i + 1].is_ascii_digit() {
                    i += 1;
                    c += 1;
                    while i < chars.len() && chars[i].is_ascii_digit() {
                        i += 1;
                        c += 1;
                    }
                }
            }
            let lexeme: String = chars[start_i..i].iter().collect();
            tokens.push(Token::IntegerLiteral(TokenIntegerLiteral {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
                lexeme,
            }));
            continue;
        }
        if chars[i].is_ascii_alphabetic() {
            i += 1;
            c += 1;
            while i < chars.len()
                && (chars[i].is_ascii_alphanumeric() || chars[i] == '_' || chars[i] == '-')
            {
                i += 1;
                c += 1;
            }
            let lexeme: String = chars[start_i..i].iter().collect();
            tokens.push(Token::Identifier(TokenIdentifier {
                span: Span {
                    start,
                    end: FilePos { r, c },
                },
                lexeme,
            }));
            continue;
        }

        return Err(Error::MessageWithSpan(
            format!("unexpected character `{}`", chars[i]),
            Span {
                start,
                end: FilePos { r, c: c + 1 },
            },
        ));
    }

    if let Some(start) = token_start {
        observe(SourcePieceKind::Token(tokens.len() - 1), start..i);
    }

    // eof has no source bytes and is not a lossless piece.
    tokens.push(Token::EndOfFile(TokenEndOfFile {
        span: Span {
            start: FilePos { r, c },
            end: FilePos { r, c },
        },
    }));

    Ok(tokens)
}
