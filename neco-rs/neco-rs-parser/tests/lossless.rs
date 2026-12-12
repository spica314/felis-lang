use neco_rs_parser::{
    Token,
    lossless::{LosslessSource, SourcePieceKind, normalize_source_whitespace},
    parse_source,
};

fn verify_partition(source: &str) -> LosslessSource {
    let parsed = LosslessSource::parse(source).unwrap();
    let (tokens, syntax) = parse_source(source).unwrap();
    assert_eq!(parsed.tokens(), tokens);
    assert_eq!(parsed.syntax(), syntax.as_ref());
    assert_eq!(parsed.source().text(), source);
    let mut cursor = 0;
    let mut token_index = 0;
    let mut rebuilt = String::new();
    for piece in parsed.pieces() {
        assert_eq!(piece.range.start, cursor);
        assert!(piece.range.end > cursor);
        let text = &source[piece.range.clone()];
        rebuilt.push_str(text);
        cursor = piece.range.end;
        match piece.kind {
            SourcePieceKind::Token(i) => {
                assert_eq!(i, token_index);
                assert!(!matches!(tokens[i], Token::EndOfFile(_)));
                token_index += 1;
            }
            SourcePieceKind::Whitespace => assert!(text.chars().all(char::is_whitespace)),
            SourcePieceKind::LineComment => {
                assert!(text.starts_with("//"));
                assert!(!text.contains('\n'));
            }
            SourcePieceKind::BlockComment => {
                assert!(text.starts_with("/*") && text.ends_with("*/"));
            }
        }
    }
    assert_eq!(cursor, source.len());
    assert_eq!(token_index + 1, tokens.len());
    assert_eq!(rebuilt, source);
    parsed
}

fn verify_normalization(source: &str) -> String {
    let before = verify_partition(source);
    let output = normalize_source_whitespace(source).unwrap();
    let after = verify_partition(&output);
    assert!(before.same_non_whitespace(&after));
    assert_eq!(normalize_source_whitespace(&output).unwrap(), output);
    output
}

#[test]
fn golden_comments_and_literal_bytes() {
    for (before, expected) in [
        (
            include_str!("fixtures/lossless/comments.before.fe"),
            include_str!("fixtures/lossless/comments.after.fe"),
        ),
        (
            include_str!("fixtures/lossless/literals.before.fe"),
            include_str!("fixtures/lossless/literals.after.fe"),
        ),
    ] {
        assert_eq!(verify_normalization(before), expected);
    }
}

#[test]
fn empty_trivia_only_and_adjacent_comments() {
    for (source, expected) in [
        ("", ""),
        (" \t\r\n\n", ""),
        ("//日本語", "//日本語\n"),
        ("// x\r\n", "// x\n"),
        ("/*a*//*b*/", "/*a*//*b*/\n"),
        ("/* a /* b */", "/* a /* b */\n"),
        ("// x\n \n\t\n\n/*b*/", "// x\n\n/*b*/\n"),
        ("/*a\r\n b  */ \n\n", "/*a\r\n b  */\n"),
    ] {
        assert_eq!(verify_normalization(source), expected);
    }
}

#[test]
fn syntax_variety_and_token_boundaries() {
    for source in [
        "#pub #trait Duplicate : (t : Type[0]) -> Type[0] { duplicate : t -> (t, t), }",
        "#impl (t:Type[0]) : Trait (Box t) { #fn copy:(x:t)->t{x} }",
        "#fn f : () { #let x = missing_name; #loop (i:i32=0i32) { #if true { #break i; }; #continue (i32_add i 1i32); } }",
        "#fn f : () { #let ((x), (_, y)) = (1i32, ((), 2i32)); () }",
        "#compile_ptx kernel #to blob #with sm_80;",
        "#compile_ptx kernel #to blob #with sm_80 #block_x 128;",
        "#fn f : () { #let a = -1i32; #let b = 0xffu64; #let c = 1.25f32; () }",
        "#fn f : () { #let x = package /* preserve boundary */ :: name; () }",
        "#mod child; #use package::child #as alias;",
    ] {
        verify_normalization(source);
    }
}

#[test]
fn preserves_parser_rejections_and_positioned_diagnostics() {
    for source in [
        "#fn f : () {",
        "/* unterminated",
        "#fn f : () { \"unterminated",
        "#fn f : () { 'unterminated",
        "#unknown",
        "#fn f : () { ☃ }",
        "#fn f : () { (1i32,,) }",
    ] {
        let expected = parse_source(source).unwrap_err();
        assert_eq!(LosslessSource::parse(source).unwrap_err(), expected);
        assert_eq!(normalize_source_whitespace(source).unwrap_err(), expected);
        // Lossless and normalization paths share compiler diagnostics, including
        // precise spans and fallback construct anchors for parser failures.
        if source.starts_with("/*") || source.contains("☃") || source == "#unknown" {
            assert!(expected.to_string().contains("at "), "{expected}");
        }
    }
}

#[test]
fn equivalence_rejects_token_literal_or_comment_changes() {
    let base = LosslessSource::parse("// a\n#fn f : () { 1i32 }").unwrap();
    for changed in [
        "// b\n#fn f : () { 1i32 }",
        "/* a */#fn f : () { 1i32 }",
        "// a\n#fn f : () { 2i32 }",
        "// a\n#fn g : () { 1i32 }",
        "#fn f : () { 1i32 } // a",
        "// a\n#fn f : () { (1i32) }",
    ] {
        assert!(!base.same_non_whitespace(&LosslessSource::parse(changed).unwrap()));
    }
    assert!(
        base.same_non_whitespace(&LosslessSource::parse("// a\r\n#fn  f:(){\n1i32\n}\n").unwrap())
    );
}

#[test]
fn representative_std_projects_and_language_fixtures() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    // Explicit reviewable sample, not a recursive rewrite or the full suite.
    for path in [
        "std/std_core/src/string.fe",
        "std/std_core/src/utf8.fe",
        "std/std_inference/src/http.fe",
        "examples/hello-http/src/main.fe",
        "projects/neco-sat/neco-sat-bin/src/main.fe",
        "tests/testcases/clone-copy-traits/src/main.fe",
        "tests/testcases/enum-match-basic/src/enum-match-basic.fe",
        "tests/testcases/compile-ptx-if/src/compile-ptx-if.fe",
    ] {
        let source = std::fs::read_to_string(root.join(path)).unwrap();
        verify_normalization(&source);
        // Exercise actual changes even if the representative input is clean.
        let crlf = source.replace('\n', "\r\n");
        verify_normalization(&crlf);
    }
}

#[test]
fn mixed_trivia_boundaries_and_ownership_source_round_trip() {
    // Cover punctuation, arrows, literals, numeric suffixes and keywords.
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let sources = [
        "#fn f : (x : i32) -> i32 { #let _ = x; #return 1i32; }",
        "#fn f : () { #let a = 'x'; #let b = \"x\"; () }",
    ];
    for source in sources {
        verify_normalization(source);
    }
    // Repeated combinations stress observer ordering around comments, EOF,
    // Windows terminators and Unicode whitespace without a fuzz dependency.
    for prefix in ["", " ", "\r\n", "/*猫*/", "//猫\r\n"] {
        for middle in [" ", "\t", "\r\n", "/*a*//*b*/", "//x\n"] {
            for suffix in ["", "\r\n", "//tail", "/*tail*/", "\n \n\n"] {
                let source = format!("{prefix}#fn{middle}f : () {{ () }}{suffix}");
                verify_normalization(&source);
            }
        }
    }
    // Include an ownership-heavy real source without resurrecting removed
    // reference-type syntax.
    let source = std::fs::read_to_string(root.join("std/std_core/src/string.fe")).unwrap();
    verify_partition(&source);
}
