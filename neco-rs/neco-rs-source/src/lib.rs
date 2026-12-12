//! Compilation-local source identities and immutable UTF-8 source snapshots.
use std::{fmt, sync::Arc};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FilePos {
    pub r: usize,
    pub c: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    pub start: FilePos,
    pub end: FilePos,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SourceFileId(pub usize);
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SourceSpan {
    pub file: SourceFileId,
    pub start: usize,
    pub end: usize,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceMapError(pub &'static str);
impl fmt::Display for SourceMapError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0)
    }
}
impl std::error::Error for SourceMapError {}
type Result<T> = std::result::Result<T, SourceMapError>;

/// Clones share both the immutable text and its line index.
#[derive(Clone, PartialEq, Eq)]
pub struct SourceText(Arc<SourceSnapshot>);

#[derive(PartialEq, Eq)]
struct SourceSnapshot {
    text: Arc<str>,
    line_starts: Vec<usize>,
}
impl fmt::Debug for SourceText {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SourceText")
            .field("text", &self.0.text)
            .field("line_starts", &self.0.line_starts)
            .finish()
    }
}

impl SourceText {
    pub fn new(text: impl Into<Arc<str>>) -> Self {
        let text = text.into();
        let mut line_starts = vec![0];
        line_starts.extend(text.match_indices('\n').map(|(i, _)| i + 1));
        Self(Arc::new(SourceSnapshot { text, line_starts }))
    }
    pub fn text(&self) -> &str {
        &self.0.text
    }
    /// Parser coordinates are zero-based Unicode scalar columns, including tabs.
    pub fn byte_offset(&self, pos: FilePos) -> Result<usize> {
        let source = &self.0;
        let start = *source
            .line_starts
            .get(pos.r)
            .ok_or(SourceMapError("source row out of bounds"))?;
        let end = source
            .line_starts
            .get(pos.r + 1)
            .copied()
            .unwrap_or(source.text.len());
        let line = &source.text[start..end];
        let content = line.strip_suffix('\n').unwrap_or(line);
        if let Some((i, _)) = content.char_indices().nth(pos.c) {
            return Ok(start + i);
        }
        if content.chars().count() == pos.c {
            return Ok(start + content.len());
        }
        Err(SourceMapError("source column out of bounds"))
    }
    /// User-facing coordinates, one-based; columns count Unicode scalars, not UTF-16.
    pub fn display_position(&self, offset: usize) -> Result<(usize, usize)> {
        self.validate_range(offset, offset)?;
        let row = self.0.line_starts.partition_point(|start| *start <= offset) - 1;
        Ok((
            row + 1,
            self.0.text[self.0.line_starts[row]..offset].chars().count() + 1,
        ))
    }
    pub fn display_column(&self, offset: usize, tab_width: usize) -> Result<usize> {
        if tab_width == 0 {
            return Err(SourceMapError("tab width must be positive"));
        }
        let (row, _) = self.display_position(offset)?;
        let mut col = 0;
        for c in self.0.text[self.0.line_starts[row - 1]..offset].chars() {
            col = if c == '\t' {
                col + tab_width - col % tab_width
            } else {
                col + 1
            };
        }
        Ok(col + 1)
    }
    fn validate_range(&self, start: usize, end: usize) -> Result<()> {
        if start > end || end > self.0.text.len() {
            return Err(SourceMapError("source range out of bounds"));
        }
        if !self.0.text.is_char_boundary(start) || !self.0.text.is_char_boundary(end) {
            return Err(SourceMapError("source range splits UTF-8 character"));
        }
        Ok(())
    }
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceFile {
    /// Identity is separate from this display label; duplicate labels are allowed.
    pub logical_name: String,
    pub source: SourceText,
}
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SourceMap {
    files: Vec<SourceFile>,
}
impl SourceMap {
    /// Register each package/file instance once. Equal labels or contents do not merge identities.
    pub fn register(&mut self, logical_name: String, source: SourceText) -> SourceFileId {
        let id = SourceFileId(self.files.len());
        self.files.push(SourceFile {
            logical_name,
            source,
        });
        id
    }
    pub fn files(&self) -> &[SourceFile] {
        &self.files
    }
    pub fn file(&self, id: SourceFileId) -> Result<&SourceFile> {
        self.files
            .get(id.0)
            .ok_or(SourceMapError("unregistered source file"))
    }
    pub fn span(&self, file: SourceFileId, start: usize, end: usize) -> Result<SourceSpan> {
        self.file(file)?.source.validate_range(start, end)?;
        Ok(SourceSpan { file, start, end })
    }
    pub fn parser_span(&self, file: SourceFileId, span: Span) -> Result<SourceSpan> {
        let source = &self.file(file)?.source;
        self.span(
            file,
            source.byte_offset(span.start)?,
            source.byte_offset(span.end)?,
        )
    }
    pub fn snippet(&self, span: SourceSpan) -> Result<&str> {
        self.span(span.file, span.start, span.end)?;
        Ok(&self.file(span.file)?.source.text()[span.start..span.end])
    }
}
