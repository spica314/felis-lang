mod error;
pub mod format;
pub mod format_targets;
mod lexer;
pub mod lossless;
mod manifest;
mod parser;
mod root;
mod source;
pub mod source_map;
mod syntax;

pub use error::{Error, Result};
pub use lexer::{FilePos, Span, Token, TokenKeywordKind};
pub use manifest::{
    Dependency, DependencySource, NativeLinkMode, PackageManifest, WorkspaceManifest,
};
pub use parser::Parse;
pub use root::{
    ParsedPackage, ParsedRoot, ParsedSourceFile, ParsedWorkspace, SourceFileRole, parse_root,
};
pub use source::parse_source;
pub use syntax::*;
