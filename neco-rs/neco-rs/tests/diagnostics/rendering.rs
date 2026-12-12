use super::*;

#[test]
fn renderer_escapes_unicode_tabs_crlf_and_terminal_controls_with_aligned_markers() {
    use neco_rs::diagnostic::Label;
    use neco_rs_parser::source_map::{SourceMap, SourceText};
    let mut map = SourceMap::default();
    let file = map.register("test/src/main.fe".into(), SourceText::new("α\t猫\r\n"));
    let mut d = Diagnostic::new("TEST", "representative diagnostic", map.clone());
    d.primary = Some(Label {
        span: map.span(file, 3, 6).unwrap(),
        message: "selected scalar".into(),
    });
    assert_eq!(
        d.to_string(),
        concat!(
            "error[TEST]: representative diagnostic\n",
            "  --> test/src/main.fe:1:3 [bytes 3..6]\n",
            "     1 | \\u{3b1} \\u{732b}\n",
            "       |         ^^^^^^^^ selected scalar",
        )
    );
    let control = map.register("bad\x1b[31m.fe".into(), SourceText::new("\x1b[31m\rX"));
    d.sources = map.clone();
    d.primary = Some(Label {
        span: map.span(control, 0, 1).unwrap(),
        message: "control".into(),
    });
    let rendered = d.to_string();
    assert!(!rendered.contains('\x1b'));
    assert!(!rendered.contains('\r'));
    assert!(rendered.contains("\\u{1b}"));
}

#[test]
fn renderer_handles_eof_multiple_files_and_unknown_or_invalid_positions() {
    use neco_rs::diagnostic::Label;
    use neco_rs_parser::source_map::{SourceFileId, SourceMap, SourceSpan, SourceText};
    let mut map = SourceMap::default();
    let a = map.register("a/src/main.fe".into(), SourceText::new("x\n"));
    let b = map.register("b/src/main.fe".into(), SourceText::new("origin"));
    let mut d = Diagnostic::new("TEST", "at EOF", map.clone());
    d.primary = Some(Label {
        span: map.span(a, 2, 2).unwrap(),
        message: "expected token".into(),
    });
    d.related.push(Label {
        span: map.span(b, 0, 6).unwrap(),
        message: "other package".into(),
    });
    let rendered = d.to_string();
    assert!(
        rendered.contains("a/src/main.fe:2:1 [bytes 2..2]\n     2 | \n       | ^ expected token"),
        "{rendered}"
    );
    assert!(rendered.contains("::: b/src/main.fe:1:1"));
    assert!(rendered.contains("^^^^^^ other package"));
    d.primary = None;
    assert!(d.to_string().contains("--> position unavailable"));
    d.primary = Some(Label {
        span: SourceSpan {
            file: SourceFileId(99),
            start: 0,
            end: 0,
        },
        message: "invalid file".into(),
    });
    assert!(
        d.to_string()
            .contains("--> position unavailable: invalid file")
    );
    let unicode = map.register("unicode".into(), SourceText::new("猫"));
    d.sources = map;
    for (start, end) in [(1, 2), (3, 0), (0, 4)] {
        d.primary = Some(Label {
            span: SourceSpan {
                file: unicode,
                start,
                end,
            },
            message: "invalid span".into(),
        });
        assert!(d.to_string().contains("position unavailable: invalid span"));
    }
    let empty = d.sources.register("empty".into(), SourceText::new(""));
    d.primary = Some(Label {
        span: d.sources.span(empty, 0, 0).unwrap(),
        message: "empty source".into(),
    });
    assert!(d.to_string().contains("empty:1:1"));
}

#[test]
fn renderer_bounds_multiline_source_types_and_related_output() {
    use neco_rs::diagnostic::Label;
    use neco_rs_parser::source_map::{SourceMap, SourceText};
    let mut map = SourceMap::default();
    let source = format!(
        "{}TOKEN{}\nline2\nline3\nlast\n",
        "a".repeat(500),
        "z".repeat(500)
    );
    let file = map.register("long".into(), SourceText::new(source.as_str()));
    let mut d = Diagnostic::new("TEST", "long input", map.clone());
    d.primary = Some(Label {
        span: map.span(file, 500, 505).unwrap(),
        message: "token".into(),
    });
    d.expected = Some("T".repeat(10_000));
    let rendered = d.to_string();
    assert!(rendered.contains("TOKEN"));
    assert!(rendered.contains("^^^^^ token"));
    assert!(rendered.lines().all(|line| line.len() < 230));
    d.primary.as_mut().unwrap().span = map.span(file, 0, source.len()).unwrap();
    for _ in 0..9 {
        d.related.push(d.primary.as_ref().unwrap().clone());
    }
    let rendered = d.to_string();
    assert!(rendered.contains("| ..."));
    assert!(rendered.contains("4 | last"));
    assert!(!rendered.contains("5 |")); // Half-open end excludes the next empty row.
    assert!(rendered.contains("5 related locations omitted"));
    assert!(rendered.len() < 4000);
}
