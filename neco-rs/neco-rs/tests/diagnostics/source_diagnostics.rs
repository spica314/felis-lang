use super::*;

#[test]
fn unresolved_value_keeps_snapshot_after_disk_changes_and_cli_contract() {
    let bad =
        "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t#let x = missing;\r\n ()\r\n}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ENAME001");
    assert_eq!(primary_text(&d), "missing");
    let label = d.primary.as_ref().unwrap();
    let file = d.sources.file(label.span.file).unwrap();
    assert_eq!(file.logical_name, "diagnostics/src/main.fe");
    assert_eq!(
        file.source.display_position(label.span.start).unwrap(),
        (4, 11)
    );
    assert!(d.help.is_none()); // No speculative replacement name.
    let before = d.to_string();
    let output = Command::new(diagnostics_compiler())
        .args([
            "build",
            p.0.to_str().unwrap(),
            "-o",
            p.0.join("out").to_str().unwrap(),
        ])
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1));
    assert!(output.stdout.is_empty());
    assert_eq!(
        String::from_utf8(output.stderr).unwrap(),
        format!("{before}\n")
    );
    assert!(!p.0.join("out").exists());
    p.source("file changed after parsing");
    assert_eq!(d.to_string(), before);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), before);
    p.accepts("#entrypoint main; #fn main : () { #let x = 1i32; () }");
}

#[test]
fn type_errors_label_the_actual_value_and_keep_expected_actual_fields() {
    for (bad, actual_token, good) in [
        (
            "#entrypoint main; #fn main : () { #let x : u8 = 1i32; () }",
            "1",
            "#entrypoint main; #fn main : () { #let x : u8 = 1u8; () }",
        ),
        (
            "#fn take : (x : u8) -> () { () } #entrypoint main; #fn main : () { take 1i32; () }",
            "1",
            "#fn take : (x : u8) -> () { () } #entrypoint main; #fn main : () { take 1u8; () }",
        ),
        (
            "#fn value : u8 { 1i32 } #entrypoint main; #fn main : () { () }",
            "1",
            "#fn value : u8 { 1u8 } #entrypoint main; #fn main : () { () }",
        ),
        (
            "#struct S : Type[0] { x : u8, } #entrypoint main; #fn main : () { #let s = S {x=1i32}; () }",
            "1",
            "#struct S : Type[0] { x : u8, } #entrypoint main; #fn main : () { #let s = S {x=1u8}; () }",
        ),
    ] {
        let p = Package::new(bad);
        let d = p.error();
        assert_eq!(d.code, "ETYPE001");
        assert_eq!(d.expected.as_deref(), Some("u8"));
        assert_eq!(d.actual.as_deref(), Some("i32"));
        assert_eq!(primary_text(&d), actual_token, "{d}");
        assert!(d.to_string().contains("= expected: u8"));
        p.accepts(good);
    }
}

#[test]
fn call_type_error_keeps_actual_and_expected_locations_in_their_own_files() {
    let p = Package::new(
        "#pub #mod helper;\n#entrypoint main;\n#fn main : () { #package::helper::take 1i32; () }",
    );
    fs::write(
        p.0.join("src/helper.fe"),
        "#bind_builtin \"u8\" #as u8;\n#pub #use u8;\n#pub #fn take : (x : u8) -> () { () }",
    )
    .unwrap();
    let d = p.error();
    assert_eq!(d.code, "ETYPE001");
    assert_eq!(primary_text(&d), "1");
    let primary = d
        .sources
        .file(d.primary.as_ref().unwrap().span.file)
        .unwrap();
    assert_eq!(primary.logical_name, "diagnostics/src/main.fe");
    let expected = d
        .related
        .iter()
        .find(|l| l.message == "expected type declared here")
        .expect("expected type location");
    assert_eq!(
        d.sources.file(expected.span.file).unwrap().logical_name,
        "diagnostics/src/helper.fe"
    );
    assert_eq!(d.sources.snippet(expected.span).unwrap(), "u8");
    p.accepts(
        "#pub #mod helper;\n#entrypoint main;\n#fn main : () { #package::helper::take 1u8; () }",
    );
}

#[test]
fn alias_context_preserves_structured_diagnostic_and_original_artifact() {
    let bad = "#bind_builtin \"u8\" #as u8;\n#type_alias Byte = u8;\n#entrypoint main;\n#fn main : () { #let x : Byte = 1i32; () }";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ETYPE001");
    assert_eq!(d.expected.as_deref(), Some("u8"));
    assert!(
        d.notes
            .iter()
            .any(|n| n.contains("Byte") && n.contains("expands to") && n.contains("u8"))
    );
    let expected = d.related.first().expect("annotation location");
    assert_eq!(d.sources.snippet(expected.span).unwrap(), "Byte");
    // Rejection leaves an existing artifact intact as well as publishing no new one.
    fs::write(p.0.join("out"), b"existing artifact").unwrap();
    assert!(compile_path_to_elf(&p.0, &p.0.join("out")).is_err());
    assert_eq!(fs::read(p.0.join("out")).unwrap(), b"existing artifact");
    p.accepts(&bad.replace("1i32", "1u8"));
}

#[test]
fn composite_types_use_readable_spelling_at_real_source_locations() {
    for (declarations, annotation, value, expected, actual, fixed) in [
        (
            "",
            "(u8, bool)",
            "(1i32, true)",
            "(u8, bool)",
            "(i32, bool)",
            "(1u8, true)",
        ),
        (
            "",
            "((u8, bool), i32)",
            "((1i32, true), 2i32)",
            "((u8, bool), i32)",
            "((i32, bool), i32)",
            "((1u8, true), 2i32)",
        ),
        ("", "()", "1i32", "()", "i32", "()"),
        (
            "",
            "Array u8 2i32",
            "array_new i32 2i32",
            "(Array u8 2)",
            "(Array i32 2)",
            "array_new u8 2i32",
        ),
        (
            "",
            "Array i32 2i32",
            "array_new i32 3i32",
            "(Array i32 2)",
            "(Array i32 3)",
            "array_new i32 2i32",
        ),
        (
            "",
            "ArrayVL u8",
            "arrayvl_new i32 2i32",
            "(ArrayVL u8)",
            "(ArrayVL i32)",
            "arrayvl_new u8 2i32",
        ),
        (
            "#struct A : Type[0] { x : i32, } #struct B : Type[0] { x : i32, }",
            "A",
            "B {x=1i32}",
            "A",
            "B",
            "A {x=1i32}",
        ),
        (
            "",
            "Rc u8",
            "rc_new i32 1i32",
            "(Rc u8)",
            "(Rc i32)",
            "rc_new u8 1u8",
        ),
    ] {
        let cleanup = if annotation.starts_with("Array") {
            "array_free x;"
        } else if annotation.starts_with("Rc") {
            "rc_release u8 x;"
        } else {
            ""
        };
        let source = format!(
            "{declarations}\n#entrypoint main;\n#fn main : () {{\n #let value = {value};\n #let x : {annotation} = value;\n {cleanup} ()\n}}"
        );
        let p = Package::new(&source);
        let d = p.error();
        assert_eq!(d.code, "ETYPE001", "{source}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{d}");
        assert_eq!(d.actual.as_deref(), Some(actual), "{d}");
        let primary = d.primary.as_ref().unwrap();
        assert_eq!(
            d.sources
                .file(primary.span.file)
                .unwrap()
                .source
                .display_position(primary.span.start)
                .unwrap()
                .0,
            5
        );
        assert_eq!(primary_text(&d), "value", "{d}");
        let label = d
            .related
            .iter()
            .find(|l| l.message == "expected type declared here");
        if annotation.starts_with('(') {
            assert!(label.is_none(), "tuple/unit nodes have no source span: {d}");
        } else {
            assert_eq!(
                d.sources.snippet(label.unwrap().span).unwrap(),
                annotation.split_whitespace().next().unwrap()
            );
        }
        assert!(!d.to_string().contains("Scalar(\""));
        fs::write(p.0.join("out"), b"existing artifact").unwrap();
        assert!(compile_path_to_elf(&p.0, &p.0.join("out")).is_err());
        assert_eq!(fs::read(p.0.join("out")).unwrap(), b"existing artifact");
        p.accepts(&source.replace(value, fixed));
    }
}

#[test]
fn condition_return_and_loop_initial_value_point_at_the_actual_expression() {
    for (bad, actual_text, expected, actual, good) in [
        (
            "#entrypoint main; #fn main : () { #if (i32_add 1i32 2i32) { () } #else { () }; () }",
            "i32_add",
            "bool",
            "i32",
            "#entrypoint main; #fn main : () { #if (i32_eq 1i32 2i32) { () } #else { () }; () }",
        ),
        (
            "#fn value : u8 { #return (i32_add 1i32 2i32); } #entrypoint main; #fn main : () { () }",
            "i32_add",
            "u8",
            "i32",
            "#fn value : u8 { #return 1u8; } #entrypoint main; #fn main : () { () }",
        ),
        (
            "#entrypoint main; #fn main : () { #loop (x : u8 = i32_add 1i32 2i32) { #break; }; () }",
            "i32_add",
            "u8",
            "i32",
            "#entrypoint main; #fn main : () { #loop (x : u8 = 1u8) { #break; }; () }",
        ),
    ] {
        let p = Package::new(bad);
        let d = p.error();
        assert_eq!(d.code, "ETYPE001");
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert_eq!(d.actual.as_deref(), Some(actual));
        assert_eq!(
            primary_text(&d).trim_matches(['(', ')']),
            actual_text,
            "{d}"
        );
        if bad.contains("#loop") || bad.contains("#return") {
            assert!(
                d.related
                    .iter()
                    .any(|l| d.sources.snippet(l.span).ok() == Some("u8"))
            );
        }
        p.accepts(good);
    }
}

#[test]
fn real_type_diagnostics_keep_unknown_tuple_spans_and_unicode_coordinates() {
    let p =
        Package::new("#entrypoint main; #fn main : () { #let x : (u8, bool) = (1i32, true); () }");
    let d = p.error();
    assert_eq!(d.code, "ETYPE001");
    assert_eq!(d.expected.as_deref(), Some("(u8, bool)"));
    assert_eq!(d.actual.as_deref(), Some("(i32, bool)"));
    assert!(d.primary.is_none(), "tuple node has no source span: {d}");
    assert!(
        d.related.is_empty(),
        "tuple annotation has no source span: {d}"
    );
    assert!(d.to_string().contains("position unavailable"));
    p.accepts("#entrypoint main; #fn main : () { #let x : (u8, bool) = (1u8, true); () }");

    let bad = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t#let x : u8 = 1i32;\r\n ()\r\n}";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ETYPE001");
    assert_eq!(primary_text(&d), "1");
    let primary = d.primary.as_ref().unwrap();
    assert_eq!(
        d.sources
            .file(primary.span.file)
            .unwrap()
            .source
            .display_position(primary.span.start)
            .unwrap(),
        (4, 16)
    );
    assert_eq!(d.expected.as_deref(), Some("u8"));
    assert_eq!(d.actual.as_deref(), Some("i32"));
    let rendered = d.to_string();
    p.source("changed");
    assert_eq!(d.to_string(), rendered);
    p.accepts(&bad.replace("1i32", "1u8"));
}
