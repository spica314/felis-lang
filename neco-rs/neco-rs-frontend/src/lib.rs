//! Source-level declaration resolution and type, effect, and ownership checking.

pub mod diagnostic;
pub mod lowering;
pub mod primitives;

use neco_rs_ir::core_ir;

#[derive(Debug)]
pub enum Error {
    Diagnostic(Box<diagnostic::Diagnostic>),
    Unsupported(String),
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Diagnostic(diagnostic) => diagnostic.fmt(f),
            Self::Unsupported(message) => f.write_str(message),
        }
    }
}

impl std::error::Error for Error {}

pub type Result<T> = std::result::Result<T, Error>;
