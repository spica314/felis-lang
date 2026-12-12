//! Lossless, syntax-checked input for source tools. This is a formatter building
//! block, not the complete Felis style formatter or a filesystem editing API.
use std::ops::Range;

use crate::{
    Error, Result, SourceFile, Token, lexer, source::parse_tokens, source_map::SourceText,
};

/// Pieces partition the original UTF-8 bytes without gaps or overlaps. EOF has
/// no piece. A line comment excludes its LF or CRLF terminator; block comments
/// include delimiters and all their internal whitespace, with lexer semantics
/// (in particular, block comments do not nest).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourcePieceKind {
    /// Index into `LosslessSource::tokens()`, excluding its EOF token.
    Token(usize),
    Whitespace,
    LineComment,
    BlockComment,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourcePiece {
    pub kind: SourcePieceKind,
    pub range: Range<usize>,
}

/// Immutable source, tokens, parsed syntax and byte ranges from one scan.
/// Parsing requires no manifest, name resolution, type checking, GPU or IO.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LosslessSource {
    source: SourceText,
    tokens: Vec<Token>,
    syntax: Option<SourceFile>,
    pieces: Vec<SourcePiece>,
}

impl LosslessSource {
    pub fn parse(source: &str) -> Result<Self> {
        let mut offsets: Vec<_> = source.char_indices().map(|(i, _)| i).collect();
        offsets.push(source.len());
        let mut pieces = Vec::new();
        let tokens = lexer::scan(source, |kind, range| {
            pieces.push(SourcePiece {
                kind,
                range: offsets[range.start]..offsets[range.end],
            });
        })?;
        let syntax = parse_tokens(&tokens)?;
        Ok(Self {
            source: SourceText::new(source),
            tokens,
            syntax,
            pieces,
        })
    }

    pub fn source(&self) -> &SourceText {
        &self.source
    }

    /// Includes the compiler's normal EOF token and diagnostic spans.
    pub fn tokens(&self) -> &[Token] {
        &self.tokens
    }

    pub fn syntax(&self) -> Option<&SourceFile> {
        self.syntax.as_ref()
    }

    pub fn pieces(&self) -> &[SourcePiece] {
        &self.pieces
    }

    /// Compare syntax after reparsing tokens whose diagnostic spans have all
    /// been erased. This includes parser-derived ranges and retained keyword
    /// tokens, without relying on Debug output or dropping AST fields.
    pub fn same_syntax_without_positions(&self, other: &Self) -> Result<bool> {
        fn syntax(tokens: &[Token]) -> Result<Option<SourceFile>> {
            let mut tokens = tokens.to_vec();
            let zero = crate::FilePos { r: 0, c: 0 };
            for token in &mut tokens {
                token.set_span(crate::Span {
                    start: zero,
                    end: zero,
                });
            }
            parse_tokens(&tokens)
        }
        Ok(syntax(&self.tokens)? == syntax(&other.tokens)?)
    }

    /// Verify a whitespace-only transformation: token kinds and exact source
    /// spellings, plus comment kind/content/order, must match. Spans and trivia
    /// positions are deliberately excluded. Both inputs are already parsed by
    /// the same grammar; this does not claim arbitrary AST equivalence.
    pub fn same_non_whitespace(&self, other: &Self) -> bool {
        let significant = |kind| kind != SourcePieceKind::Whitespace;
        let mut left = self.pieces.iter().filter(|p| significant(p.kind));
        let mut right = other.pieces.iter().filter(|p| significant(p.kind));
        loop {
            match (left.next(), right.next()) {
                (None, None) => return true,
                (Some(a), Some(b)) => {
                    let kind_matches = match (a.kind, b.kind) {
                        (SourcePieceKind::Token(i), SourcePieceKind::Token(j)) => {
                            std::mem::discriminant(&self.tokens[i])
                                == std::mem::discriminant(&other.tokens[j])
                        }
                        (a, b) => a == b,
                    };
                    if !kind_matches
                        || self.source.text()[a.range.clone()]
                            != other.source.text()[b.range.clone()]
                    {
                        return false;
                    }
                }
                _ => return false,
            }
        }
    }
}

/// Conservative first formatting stage. Normalize CRLF and trailing whitespace
/// in whitespace pieces only, with at most one empty line and a final LF for
/// nonempty code/comments. Whitespace-only files become empty. Indentation and
/// horizontal token spacing are retained. Literal/comment bytes are protected,
/// even when they contain CRLF or trailing spaces. Full syntax layout, four-space
/// indentation and 100-column wrapping are left to the subsequent style stage.
/// The candidate is reparsed and checked before it is returned. No IO occurs.
pub fn normalize_source_whitespace(source: &str) -> Result<String> {
    let original = LosslessSource::parse(source)?;
    let last = original
        .pieces
        .iter()
        .rposition(|p| p.kind != SourcePieceKind::Whitespace);
    let Some(last) = last else {
        return Ok(String::new());
    };
    let mut output = String::with_capacity(source.len());
    for piece in &original.pieces[..=last] {
        let text = &source[piece.range.clone()];
        if piece.kind != SourcePieceKind::Whitespace {
            output.push_str(text);
            continue;
        }
        for line in text.split_inclusive('\n') {
            if let Some(body) = line.strip_suffix('\n') {
                output.push_str(body.trim_end_matches(char::is_whitespace));
                // A preceding line-comment terminator may be a separate piece.
                if !output.ends_with("\n\n") {
                    output.push('\n');
                }
            } else {
                output.push_str(line);
            }
        }
    }
    output.push('\n');
    let candidate = LosslessSource::parse(&output)?;
    if !original.same_non_whitespace(&candidate) {
        return Err(Error::Message(
            "whitespace normalization changed tokens or comments".into(),
        ));
    }
    Ok(output)
}
