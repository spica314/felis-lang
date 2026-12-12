//! Snapshot-backed CLI diagnostics. Source coordinates never come from disk.
use neco_rs_parser::source_map::{SourceMap, SourceSpan};
use std::fmt;

/// A label references a validated UTF-8 byte range in `Diagnostic::sources`.
#[derive(Debug, Clone)]
pub struct Label {
    pub span: SourceSpan,
    pub message: String,
}

/// Initial compiler diagnostic vocabulary; codes identify categories, not fixes.
#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub code: &'static str,
    pub message: String,
    pub sources: SourceMap,
    pub primary: Option<Label>,
    pub related: Vec<Label>,
    pub expected: Option<String>,
    pub actual: Option<String>,
    pub notes: Vec<String>,
    pub help: Option<String>,
}

impl Diagnostic {
    pub fn new(code: &'static str, message: impl Into<String>, sources: SourceMap) -> Self {
        Self {
            code,
            message: message.into(),
            sources,
            primary: None,
            related: vec![],
            expected: None,
            actual: None,
            notes: vec![],
            help: None,
        }
    }
}

// Escape terminal controls and non-ASCII scalars. This deliberately uses an
// ASCII snippet view: wide/combining characters then have unambiguous widths,
// independent of terminal Unicode versions. Locations still count source scalars.
fn escaped(ch: char) -> String {
    if ch.is_ascii() && !ch.is_control() {
        ch.to_string()
    } else {
        ch.escape_default().to_string()
    }
}
fn text(value: &str, limit: usize) -> String {
    let mut out = String::new();
    let mut chars = value.chars();
    for ch in chars.by_ref().take(limit) {
        out.push_str(&escaped(ch));
    }
    if chars.next().is_some() {
        out.push_str("...");
    }
    out
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "error[{}]: {}",
            text(self.code, 32),
            text(&self.message, 600)
        )?;
        if let Some(label) = &self.primary {
            render_label(f, &self.sources, label, "-->")?;
        } else {
            write!(f, "\n  --> position unavailable")?;
        }
        for label in self.related.iter().take(4) {
            render_label(f, &self.sources, label, ":::")?;
        }
        if self.related.len() > 4 {
            write!(
                f,
                "\n  = note: {} related locations omitted",
                self.related.len() - 4
            )?;
        }
        if let Some(expected) = &self.expected {
            write!(f, "\n  = expected: {}", text(expected, 200))?;
        }
        if let Some(actual) = &self.actual {
            write!(f, "\n  = actual: {}", text(actual, 200))?;
        }
        for note in self.notes.iter().take(8) {
            for (index, line) in note.lines().take(64).enumerate() {
                write!(
                    f,
                    "\n  {}{}",
                    if index == 0 { "= note: " } else { "        " },
                    text(line, 400)
                )?;
            }
            if note.lines().count() > 64 {
                write!(f, "\n          ... note lines omitted")?;
            }
        }
        if self.notes.len() > 8 {
            write!(f, "\n  = note: {} notes omitted", self.notes.len() - 8)?;
        }
        if let Some(help) = &self.help {
            write!(f, "\n  = help: {}", text(help, 400))?;
        }
        Ok(())
    }
}

fn render_label(
    f: &mut fmt::Formatter<'_>,
    map: &SourceMap,
    label: &Label,
    arrow: &str,
) -> fmt::Result {
    let span = label.span;
    // Public structs can contain invalid metadata. Never panic or invent a
    // position when rendering it; the message remains useful without a snippet.
    let Ok(snippet) = map.snippet(span) else {
        return write!(
            f,
            "\n  {arrow} position unavailable: {}",
            text(&label.message, 200)
        );
    };
    let file = map.file(span.file).unwrap();
    let (row, col) = file.source.display_position(span.start).unwrap();
    write!(
        f,
        "\n  {arrow} {}:{row}:{col} [bytes {}..{}]",
        text(&file.logical_name, 300),
        span.start,
        span.end
    )?;
    let source = file.source.text();
    let start = source[..span.start].rfind('\n').map_or(0, |i| i + 1);
    let end = source[span.start..]
        .find('\n')
        .map_or(source.len(), |i| span.start + i);
    render_line(
        f,
        source,
        start..end,
        span.start..span.end.min(end),
        row,
        &label.message,
    )?;
    // Show the final covered line as a second excerpt, omitting intermediate
    // lines. A half-open range ending just after LF does not cover the next row.
    if snippet.contains('\n') && span.end > span.start {
        let last = source[..span.end].char_indices().next_back().unwrap().0;
        let last_start = source[..last].rfind('\n').map_or(0, |i| i + 1);
        if last_start > start {
            let last_end = source[last..].find('\n').map_or(source.len(), |i| last + i);
            let (last_row, _) = file.source.display_position(last_start).unwrap();
            if last_row > row + 1 {
                write!(f, "\n      | ...")?;
            }
            render_line(
                f,
                source,
                last_start..last_end,
                last_start..span.end.min(last_end),
                last_row,
                "",
            )?;
        }
    }
    Ok(())
}

fn render_line(
    f: &mut fmt::Formatter<'_>,
    source: &str,
    line_range: std::ops::Range<usize>,
    mark: std::ops::Range<usize>,
    row: usize,
    message: &str,
) -> fmt::Result {
    let std::ops::Range { start, end } = line_range;
    // CR in a CRLF ending is hidden; an interior CR is escaped like any control.
    let end = if source[start..end].ends_with('\r') {
        end - 1
    } else {
        end
    };
    let mut line = String::new();
    let mut a = None;
    let mut b = None;
    let mut column = 0;
    for (offset, ch) in source[start..end].char_indices() {
        let offset = start + offset;
        if offset == mark.start {
            a = Some(column);
        }
        if offset == mark.end {
            b = Some(column);
        }
        let cell = if ch == '\t' {
            " ".repeat(4 - column % 4)
        } else {
            escaped(ch)
        };
        column += cell.len(); // ASCII escaped view, so bytes equal display cells.
        line.push_str(&cell);
    }
    let a = a.unwrap_or(column);
    let b = b.unwrap_or(column).max(a + 1);
    // Crop around the primary marker, rather than printing unbounded source.
    let left = a.saturating_sub(30);
    let right = line.len().min(left + 100);
    let prefix = if left > 0 { "..." } else { "" };
    let suffix = if right < line.len() { "..." } else { "" };
    let width = row.to_string().len().max(4);
    write!(
        f,
        "\n  {row:>width$} | {prefix}{}{suffix}",
        &line[left..right]
    )?;
    let pad = a - left + prefix.len();
    let carets = b.min(right.max(a + 1)) - a;
    write!(
        f,
        "\n  {:width$} | {}{}",
        "",
        " ".repeat(pad),
        "^".repeat(carets.max(1))
    )?;
    if !message.is_empty() {
        write!(f, " {}", text(message, 200))?;
    }
    Ok(())
}
