use std::fmt;
use std::path::PathBuf;

use crate::Span;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Error1 {
    pub path: Option<PathBuf>,
    pub span: Option<Span>,
    /// Legacy parser anchors may identify a construct, not the failing token.
    pub span_is_fallback: bool,
    pub message: String,
    /// Immutable failed input, retained even when no AST was produced.
    pub source: Option<crate::source_map::SourceText>,
}

impl Error1 {
    pub(crate) fn new(message: impl Into<String>) -> Self {
        Self {
            path: None,
            span: None,
            span_is_fallback: false,
            message: message.into(),
            source: None,
        }
    }

    pub(crate) fn with_path(mut self, path: impl Into<PathBuf>) -> Self {
        self.path = Some(path.into());
        self
    }

    pub(crate) fn with_span(mut self, span: Span) -> Self {
        self.span = Some(span);
        self.span_is_fallback = false;
        self
    }
}

impl fmt::Display for Error1 {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match (&self.path, self.span) {
            (Some(path), Some(span)) => write!(
                f,
                "{}:{}:{}..{}:{}: {}",
                path.display(),
                span.start.r,
                span.start.c,
                span.end.r,
                span.end.c,
                self.message
            ),
            (Some(path), None) => write!(f, "{}: {}", path.display(), self.message),
            (None, Some(span)) => write!(
                f,
                "{}:{}..{}:{}: {}",
                span.start.r, span.start.c, span.end.r, span.end.c, self.message
            ),
            (None, None) => write!(f, "{}", self.message),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    Error1(Error1),
    Message(String),
    MessageWithSpan(String, Span),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Error1(err) => err.fmt(f),
            Error::Message(err) => err.fmt(f),
            Error::MessageWithSpan(err, span) => {
                write!(
                    f,
                    "{}, at {}:{} - {}:{}",
                    err, span.start.r, span.start.c, span.end.r, span.end.c
                )
            }
        }
    }
}

impl std::error::Error for Error {}

impl Error {
    /// Report an expectation at the cursor that actually failed, including EOF.
    pub(crate) fn expected_at(tokens: &[crate::Token], index: usize, what: &str) -> Self {
        let error = Self::new(format!("expected {what}"));
        match tokens.get(index) {
            Some(token) => error.with_span(token.span()),
            None => error,
        }
    }

    pub(crate) fn with_source(self, source: &str) -> Self {
        let mut error = match self {
            Self::Error1(error) => error,
            Self::Message(message) => Error1::new(message),
            Self::MessageWithSpan(message, span) => Error1::new(message).with_span(span),
        };
        error.source = Some(crate::source_map::SourceText::new(source));
        Self::Error1(error)
    }

    pub(crate) fn new(message: impl Into<String>) -> Self {
        Self::Error1(Error1::new(message))
    }

    /// Preserve precise diagnostics; otherwise anchor the error to the syntax
    /// construct being parsed. Coordinates use the parser's zero-based spans.
    pub(crate) fn with_fallback_span(self, span: Span) -> Self {
        match self {
            Self::Message(_) => self.with_construct_span(span),
            Self::Error1(ref error) if error.span.is_none() => self.with_construct_span(span),
            _ => self,
        }
    }

    fn with_construct_span(self, span: Span) -> Self {
        match self.with_span(span) {
            Self::Error1(mut error) => {
                error.span_is_fallback = true;
                Self::Error1(error)
            }
            error => error,
        }
    }

    pub(crate) fn with_path(self, path: impl Into<PathBuf>) -> Self {
        match self {
            Self::Error1(error) => Self::Error1(error.with_path(path)),
            Self::Message(message) => Self::Error1(Error1::new(message).with_path(path)),
            Self::MessageWithSpan(message, span) => Self::Error1(Error1 {
                path: Some(path.into()),
                span: Some(span),
                span_is_fallback: false,
                message,
                source: None,
            }),
        }
    }

    pub(crate) fn with_span(self, span: Span) -> Self {
        match self {
            Self::Error1(error) => Self::Error1(error.with_span(span)),
            Self::Message(message) => Self::Error1(Error1::new(message).with_span(span)),
            Self::MessageWithSpan(message, _) => Self::MessageWithSpan(message, span),
        }
    }
}

pub type Result<T> = std::result::Result<T, Error>;
