use super::*;

#[test]
fn syntax_expectations_point_to_failed_token_and_compile_after_repairs() {
    for (body, message, token, fixed) in [
        (
            "#fn main () { () }",
            "expected `:` after function name",
            "(",
            "#fn main : () { () }",
        ),
        (
            "#fn : () { () }",
            "expected function name",
            ":",
            "#fn main : () { () }",
        ),
        (
            "#fn main : () { #let x ; () }",
            "expected `=` or `<-` in let statement",
            ";",
            "#fn main : () { #let x = 1i32; () }",
        ),
        (
            "#fn main : () { #let x = ; () }",
            "expected term",
            ";",
            "#fn main : () { #let x = 1i32; () }",
        ),
        (
            "#fn main : () { #let x = 1i32 }",
            "expected `;`",
            "}",
            "#fn main : () { #let x = 1i32; () }",
        ),
        (
            "#fn main : () { #let x = (1i32; () }",
            "expected `)`",
            ";",
            "#fn main : () { #let x = (1i32); () }",
        ),
        (
            "#fn main : () { ()",
            "expected `}`",
            "",
            "#fn main : () { () }",
        ),
        (
            "#type_alias Byte : u8; #fn main : () { () }",
            "expected `=` after closed type alias name (generic aliases are unsupported)",
            ":",
            "#bind_builtin \"u8\" #as u8; #type_alias Byte = u8; #fn main : () { () }",
        ),
    ] {
        let bad = format!("#entrypoint main; {body}");
        let p = Package::new(&bad);
        let d = p.error();
        assert_eq!(d.code, "ESYNTAX001");
        assert_eq!(d.message, message, "{bad}");
        assert_eq!(primary_text(&d), token, "{bad}: {d}");
        let span = d.primary.as_ref().unwrap().span;
        let start = if token.is_empty() {
            bad.len()
        } else {
            "#entrypoint main; ".len() + body.find(token).unwrap()
        };
        assert_eq!((span.start, span.end), (start, start + token.len()));
        assert!(d.related.is_empty() && d.help.is_none());
        fs::write(p.0.join("out"), b"existing artifact").unwrap();
        assert!(compile_path_to_elf(&p.0, &p.0.join("out")).is_err());
        assert_eq!(fs::read(p.0.join("out")).unwrap(), b"existing artifact");
        p.accepts(&format!("#entrypoint main; {fixed}"));
    }
    let p = Package::new("#entrypoint main #fn main : () { () }");
    let d = p.error();
    assert_eq!(d.message, "expected `;` after entrypoint declaration");
    assert_eq!(primary_text(&d), "#fn");
    p.accepts("#entrypoint main; #fn main : () { () }");
}

#[test]
fn syntax_snapshot_unicode_crlf_eof_and_cli_artifacts() {
    let bad = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t/* 猫 */ #let x = ;\r\n ()\r\n}";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ESYNTAX001");
    assert_eq!(primary_text(&d), ";");
    let span = d.primary.as_ref().unwrap().span;
    let file = d.sources.file(span.file).unwrap();
    assert_eq!(file.source.text(), bad);
    assert_eq!(file.source.display_position(span.start).unwrap(), (4, 19));
    assert_eq!(span.start, bad.find("= ;").unwrap() + 2);
    assert_eq!(
        file.logical_name,
        p.0.join("src/main.fe").display().to_string()
    );
    let rendered = d.to_string();
    assert!(rendered.contains("\\u{732b}"));
    assert!(!rendered.contains('\r'));
    for command in ["build", "run", "test", "check-proofs"] {
        let output = Command::new(diagnostics_compiler())
            .args([command, p.0.to_str().unwrap()])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{command}");
        assert!(output.stdout.is_empty(), "{command}");
        assert_eq!(
            String::from_utf8(output.stderr).unwrap(),
            format!("{rendered}\n")
        );
    }
    fs::write(p.0.join("out"), b"old ELF").unwrap();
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
    assert_eq!(fs::read(p.0.join("out")).unwrap(), b"old ELF");
    p.source("changed after failure");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(&bad.replace("= ;", "= 1i32;"));
    for suffix in ["", "\r\n", "\r\n// 猫\r\n\t"] {
        let text = format!("#entrypoint main; #fn main : () {{ (){suffix}");
        let p = Package::new(&text);
        let d = p.error();
        let span = d.primary.as_ref().unwrap().span;
        assert_eq!(d.message, "expected `}`");
        assert_eq!((span.start, span.end), (text.len(), text.len()));
        assert!(d.to_string().contains("^ syntax error here"));
        p.accepts(&format!("{text}\n}}"));
    }
}

#[test]
fn lexical_failure_and_module_syntax_keep_their_own_failed_snapshots() {
    let p = Package::new("#entrypoint main; #fn main : () { () } /* 猫");
    let d = p.error();
    assert_eq!(d.code, "ESYNTAX001");
    assert_eq!(d.message, "unterminated block comment");
    assert_eq!(primary_text(&d), "/* 猫");
    p.accepts("#entrypoint main; #fn main : () { () } /* 猫 */");
    let p = Package::new("#mod helper; #entrypoint main; #fn main : () { () }");
    fs::write(p.0.join("src/helper.fe"), "// 猫\r\n#fn helper () { () }").unwrap();
    let d = p.error();
    assert_eq!(d.message, "expected `:` after function name");
    assert_eq!(primary_text(&d), "(");
    let file = d
        .sources
        .file(d.primary.as_ref().unwrap().span.file)
        .unwrap();
    assert_eq!(
        file.logical_name,
        p.0.join("src/helper.fe").display().to_string()
    );
    let rendered = d.to_string();
    fs::remove_file(p.0.join("src/helper.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    fs::write(p.0.join("src/helper.fe"), "#fn helper : () { () }").unwrap();
    p.accepts("#mod helper; #entrypoint main; #fn main : () { () }");
}

#[test]
fn unmigrated_parser_anchor_is_not_presented_as_a_precise_failure_location() {
    let p = Package::new("#use thing #as ; #entrypoint main; #fn main : () { () }");
    let d = p.error();
    assert_eq!(d.code, "ESYNTAX001");
    assert_eq!(d.message, "expected alias after `#as`");
    assert!(
        d.primary.is_none(),
        "construct start is not the failed token"
    );
    assert_eq!(d.sources.files().len(), 1);
    assert!(d.to_string().contains("--> position unavailable"));
    p.accepts("#entrypoint main; #fn main : () { () }");
}

#[test]
fn syntax_rejection_preserves_elf_and_source_map_outputs() {
    let bad = "#entrypoint main; #fn main : () { ()";
    let p = Package::new(bad);
    let elf = p.0.join("program");
    let map = p.0.join("program.map.json");
    let invoke = || {
        Command::new(diagnostics_compiler())
            .args([
                "build",
                p.0.to_str().unwrap(),
                "-o",
                elf.to_str().unwrap(),
                "--source-map",
                map.to_str().unwrap(),
            ])
            .output()
            .unwrap()
    };
    let output = invoke();
    assert_eq!(output.status.code(), Some(1));
    assert!(
        String::from_utf8(output.stderr)
            .unwrap()
            .starts_with("error[ESYNTAX001]: expected `}`")
    );
    assert!(!elf.exists() && !map.exists());
    for (path, bytes) in [(&elf, b"old ELF".as_slice()), (&map, b"old map")] {
        fs::write(path, bytes).unwrap();
    }
    assert_eq!(invoke().status.code(), Some(1));
    assert_eq!(fs::read(&elf).unwrap(), b"old ELF");
    assert_eq!(fs::read(&map).unwrap(), b"old map");
    p.accepts("#entrypoint main; #fn main : () { () }");
}

#[test]
fn real_eof_diagnostic_has_a_stable_renderer_snapshot() {
    let p = Package::new("#entrypoint main;\n#fn main : () { ()");
    let d = p.error();
    let rendered = d
        .to_string()
        .replace(p.0.join("src/main.fe").to_str().unwrap(), "<main>");
    assert_eq!(
        rendered,
        concat!(
            "error[ESYNTAX001]: expected `}`\n",
            "  --> <main>:2:19 [bytes 36..36]\n",
            "     2 | #fn main : () { ()\n",
            "       |                   ^ syntax error here",
        )
    );
}

// Each refusal has a separately compiled repair; these examples exercise the
// existing rules rather than inferring a repair from the diagnostic text.
