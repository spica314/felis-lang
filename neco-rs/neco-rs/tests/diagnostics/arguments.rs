use super::*;

#[test]
fn function_argument_diagnostics_preserve_rejections_and_accept_explicit_repairs() {
    let main = "#entrypoint main; #fn main:() {()}";
    for (declarations, bad, good, code, cause, token, expected, actual) in [
        (
            "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #fn choose:(F:Type[1]->Type[0])->i32 {1i32}",
            "choose Maybe",
            "choose Maybe",
            "ETYPE002",
            "type constructor argument kind mismatch",
            "Maybe",
            "(Type[1] -> Type[0])",
            Some("(Type[0] -> Type[0])"),
        ),
        (
            "#fn choose:(x:i32)->i32 {x}",
            "choose",
            "choose 1i32",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "1 arguments",
            Some("0 arguments"),
        ),
        (
            "#fn choose:(x:i32)->i32 {x}",
            "choose missing 1i32",
            "choose 1i32",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "1 arguments",
            Some("2 arguments"),
        ),
        (
            "#fn choose:(x:i32)->(y:i32)->i32 {x}",
            "choose 1i32",
            "choose 1i32 2i32",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "2 arguments",
            Some("1 arguments"),
        ),
        (
            "#fn choose:(x:i32)->i32 {x}",
            "choose 1i32 2i32",
            "choose 1i32",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "1 arguments",
            Some("2 arguments"),
        ),
        (
            "#fn choose:i32 {1i32}",
            "choose 1i32",
            "choose",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "0 arguments",
            Some("1 arguments"),
        ),
        (
            "#fn choose:(T:Type[0])->(x:T)->T {x}",
            "choose i32",
            "choose i32 1i32",
            "EARG001",
            "function argument count mismatch",
            "choose",
            "2 arguments",
            Some("1 arguments"),
        ),
        (
            "#fn choose:(F:Type[1]->Type[0])->i32 {1i32}",
            "choose Rc",
            "choose Rc",
            "ETYPE002",
            "type constructor argument kind mismatch",
            "Rc",
            "(Type[1] -> Type[0])",
            Some("(Type[0] -> Type[0])"),
        ),
        (
            "#fn choose:(F:Type[0]->Type[1])->i32 {1i32}",
            "choose Rc",
            "choose Rc",
            "ETYPE002",
            "type constructor argument kind mismatch",
            "Rc",
            "(Type[0] -> Type[1])",
            Some("(Type[0] -> Type[0])"),
        ),
        (
            "#fn choose:(F:Type[0]->Type[0])->i32 {1i32}",
            "choose i32",
            "choose Rc",
            "ETYPE002",
            "unsupported type constructor argument",
            "i32",
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            "#fn choose:(F:Type[0]->Type[0])->i32 {1i32}",
            "choose (i32,i32)",
            "choose Rc",
            "ETYPE002",
            "type constructor argument requires a checked path",
            "",
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            "#fn choose:(T:Type[0])->i32 {1i32}",
            "choose Type[0]",
            "choose i32",
            "ETYPE002",
            "Type argument requires Type[0] kind",
            "Type",
            "Type[0]",
            None,
        ),
        (
            "#fn choose:(U:Type[1])->i32 {1i32}",
            "choose Type[1]",
            "choose Type[0]",
            "ETYPE002",
            "type argument universe mismatch",
            "Type",
            "Type[1]",
            Some("Type[2]"),
        ),
        (
            "#fn choose:(U:Type[1])->i32 {1i32}",
            "choose i32",
            "choose Type[0]",
            "ETYPE002",
            "type argument universe mismatch",
            "i32",
            "Type[1]",
            None,
        ),
    ] {
        let p = Package::new(&format!("{main} {declarations} #fn unused:i32 {{{bad}}}"));
        let d = p.error();
        assert_eq!(d.code, code, "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
        assert_eq!(d.actual.as_deref(), actual, "{bad}: {d}");
        if token.is_empty() {
            assert!(d.primary.is_none(), "{d}");
        } else {
            assert_eq!(primary_text(&d), token, "{bad}: {d}");
        }
        assert_eq!(d.related.len(), 1, "{bad}: {d}");
        assert!(d.help.is_none());
        let related = &d.related[0];
        let snippet = d.sources.snippet(related.span).unwrap();
        assert!(!snippet.is_empty(), "{bad}: {d}");
        // Domain/result repairs change the declared kind to match the same Rc.
        let repaired = if cause == "type constructor argument kind mismatch" {
            declarations.replace("Type[1]", "Type[0]")
        } else {
            declarations.into()
        };
        p.accepts(&format!("{main} {repaired} #fn unused:i32 {{{good}}}"));
    }
}

#[test]
fn type_argument_evidence_and_shadowing_keep_specific_causes() {
    let prelude = "#entrypoint main; #fn main:() {()} #fn meta:(T:Type[0])->Type[0] {T} #struct Info:Type[0] {kind:Type[0], value:i32,} #fn identity:(T:Type[0])->(x:T)->T {x} #fn choose:(F:Type[0]->Type[0])->i32 {1i32}";
    for (extra, bad, good, cause, expected, actual, token) in [
        (
            "",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; choose info.kind}",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; choose Rc}",
            "constructor field kind mismatch",
            "(Type[0] -> Type[0])",
            Some("Type[0]"),
            Some("info"),
        ),
        (
            "",
            "#fn unused:i32 {#let Rc=1i32; choose Rc}",
            "#fn unused:i32 {#let Rc=1i32; choose LeakBox}",
            "shadowed by a value of a different kind",
            "(Type[0] -> Type[0])",
            Some("i32"),
            Some("Rc"),
        ),
        (
            "#type Rc:Type[0] {custom:Rc,}",
            "#fn unused:i32 {choose Rc}",
            "#fn unused:i32 {choose LeakBox}",
            "builtin type constructor identity",
            "(Type[0] -> Type[0])",
            None,
            Some("Rc"),
        ),
        (
            "",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; identity info.value 1i32}",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; identity info.kind 1i32}",
            "field type argument must have Type kind",
            "Type[0]",
            None,
            Some("info"),
        ),
        (
            "",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; identity info.missing 1i32}",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; identity info.kind 1i32}",
            "unknown field type argument",
            "Type[0]",
            None,
            Some("info"),
        ),
        (
            "",
            "#fn unused:i32 {identity (Info {kind=meta i32,value=1i32}).kind 1i32}",
            "#fn unused:i32 {#let info=Info {kind=meta i32,value=1i32}; identity info.kind 1i32}",
            "requires an initialized Copy binding",
            "Type[0]",
            None,
            Some("Info"),
        ),
        (
            "",
            "#fn unused:(info:Info)->i32 {identity info.kind 1i32}",
            "#fn unused:(info:Info)->i32 {identity i32 1i32}",
            "static frontend value provenance",
            "Type[0]",
            None,
            Some("info"),
        ),
        (
            "#fn high:(U:Type[1])->i32 {1i32}",
            "#fn unused:(T:Type[0])->i32 {high T}",
            "#fn unused:(T:Type[0])->i32 {high Type[0]}",
            "type argument universe mismatch",
            "Type[1]",
            Some("Type[0]"),
            Some("T"),
        ),
    ] {
        let p = Package::new(&format!("{prelude}{extra}{bad}"));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{d}");
        assert_eq!(d.actual.as_deref(), actual, "{d}");
        if let Some(token) = token {
            assert_eq!(primary_text(&d), token, "{d}");
        }
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(d.related[0].message, "type/kind parameter declared here");
        assert!(d.help.is_none());
        p.accepts(&format!("{prelude}{extra}{good}"));
    }
}

#[test]
fn argument_diagnostics_keep_unicode_crlf_snapshot_and_original_contract() {
    let bad = "// 猫\r\n#fn choose:(F:Type[1]->Type[0])->i32 {1i32}\r\n#entrypoint main;\r\n#fn main:() {\r\n\t/* 猫 */ choose Rc; ()\r\n}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert_eq!(primary_text(&d), "Rc");
    let span = d.primary.as_ref().unwrap().span;
    assert_eq!(span.start, bad.find("Rc;").unwrap());
    assert_eq!(span.end - span.start, 2);
    assert_eq!(
        d.sources
            .file(span.file)
            .unwrap()
            .source
            .display_position(span.start)
            .unwrap(),
        (5, 17)
    );
    assert_eq!(d.related.len(), 1);
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "F");
    let before = d.to_string();
    assert!(before.contains("\\u{732b}"));
    p.source("changed after checking");
    assert_eq!(d.to_string(), before);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), before);
    p.accepts(
        &bad.replace("Type[1]", "Type[0]")
            .replace("choose Rc;", "#let n=choose Rc;"),
    );
}

#[test]
fn argument_cli_failures_preserve_existing_elf_and_source_map() {
    for bad in [
        "#fn choose:(F:Type[1]->Type[0])->i32 {1i32} #entrypoint main; #fn main:() {choose Rc; ()}",
        "#fn choose:(x:i32)->i32 {x} #entrypoint main; #fn main:() {choose 1i32 2i32; ()}",
    ] {
        let p = Package::new(bad);
        fs::write(p.0.join("neco-package.json"), r#"{"name":"diagnostics","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"]}"#).unwrap();
        let d = p.error();
        for command in ["build", "run", "test"] {
            let output = Command::new(diagnostics_compiler())
                .args([command, p.0.to_str().unwrap()])
                .output()
                .unwrap();
            assert_eq!(output.status.code(), Some(1), "{command}: {output:?}");
            assert!(output.stdout.is_empty());
            assert_eq!(String::from_utf8(output.stderr).unwrap(), format!("{d}\n"));
        }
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
        assert_eq!(invoke().status.code(), Some(1));
        assert!(!elf.exists() && !map.exists());
        fs::write(&elf, b"original ELF").unwrap();
        fs::write(&map, b"original source map").unwrap();
        assert_eq!(invoke().status.code(), Some(1));
        assert_eq!(fs::read(&elf).unwrap(), b"original ELF");
        assert_eq!(fs::read(&map).unwrap(), b"original source map");
    }
}

#[test]
fn kind_argument_renderer_snapshot() {
    let p = Package::new(
        "#fn choose:(F:Type[1]->Type[0])->i32 {1i32}\n#entrypoint main;\n#fn main:() {choose Rc; ()}\n",
    );
    let d = p.error();
    assert_eq!(
        d.to_string(),
        "error[ETYPE002]: type constructor argument kind mismatch\n  --> diagnostics/src/main.fe:3:21 [bytes 82..84]\n     3 | #fn main:() {choose Rc; ()}\n       |                     ^^ type/kind argument rejected here\n  ::: diagnostics/src/main.fe:1:13 [bytes 12..13]\n     1 | #fn choose:(F:Type[1]->Type[0])->i32 {1i32}\n       |             ^ type/kind parameter declared here\n  = expected: (Type[1] -> Type[0])\n  = actual: (Type[0] -> Type[0])"
    );
    assert_eq!(d.expected.as_deref(), Some("(Type[1] -> Type[0])"));
}

#[test]
fn reexported_function_arguments_keep_original_parameter_identity_and_snapshot() {
    for (declaration, bad, good, code, token, contract) in [
        (
            "#pub #fn choose:(F:Type[1]->Type[0])->i32 {1i32}",
            "pick Rc",
            "pick Type[0]",
            "ETYPE002",
            "Rc",
            "F",
        ),
        (
            "#pub #fn choose:(T:Type[0])->(x:T)->T {x}",
            "pick i32",
            "pick i32 1i32",
            "EARG001",
            "pick",
            "choose",
        ),
        (
            "#pub #fn choose:(T:Type[0])->i32 {1i32}",
            "pick Type[0]",
            "pick i32",
            "ETYPE002",
            "Type",
            "Type",
        ),
    ] {
        let p = Package::new("");
        fs::write(
            p.0.join("neco-package.json"),
            r#"{"workspace":{"members":["app","facade","origin"],"default-member":"app"}}"#,
        )
        .unwrap();
        for (name, deps) in [
            ("origin", "{}"),
            ("facade", r#"{"origin":{"workspace":true}}"#),
            ("app", r#"{"facade":{"workspace":true}}"#),
        ] {
            fs::create_dir(p.0.join(name)).unwrap();
            fs::write(p.0.join(name).join("neco-package.json"), format!(r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","felis-bin-entrypoints":["main.fe"],"dependencies":{deps}}}"#)).unwrap();
            fs::write(p.0.join(name).join("lib.fe"), "").unwrap();
            fs::write(
                p.0.join(name).join("main.fe"),
                "#entrypoint main; #fn main:() {()}",
            )
            .unwrap();
        }
        // The first repair also changes the contract domain, keeping the
        // universe argument explicit and the result executable on the CPU.
        let origin = format!("// 猫\r\n{declaration}\r\n");
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, &origin).unwrap();
        fs::write(
            p.0.join("facade/lib.fe"),
            "#pub #use origin::choose #as exported;",
        )
        .unwrap();
        let imports = "#use facade::exported #as pick; #entrypoint main;\n";
        let app = p.0.join("app/main.fe");
        fs::write(&app, format!("{imports}#fn main:() {{#let n={bad}; ()}}")).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("structured error expected: {e}"),
        };
        assert!(!p.0.join("out").exists());
        assert_eq!(d.code, code, "{d}");
        assert_eq!(primary_text(&d), token, "{d}");
        assert_eq!(d.related.len(), 1, "{d}");
        let primary = d.primary.as_ref().unwrap().span;
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "app/main.fe"
        );
        let related = d.related[0].span;
        assert_eq!(
            d.sources.file(related.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        assert_eq!(d.sources.snippet(related).unwrap(), contract, "{d}");
        assert_eq!(d.sources.file(related.file).unwrap().source.text(), origin);
        let rendered = d.to_string();
        fs::write(&origin_path, "modified dependency").unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        let repaired = if declaration.contains("Type[1]->Type[0]") {
            "#pub #fn choose:(U:Type[1])->i32 {1i32}".to_string()
        } else {
            declaration.into()
        };
        fs::write(&origin_path, repaired).unwrap();
        fs::write(&app, format!("{imports}#fn main:() {{#let n={good}; ()}}")).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
        assert!(fs::read(p.0.join("out")).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn argument_count_keeps_priority_over_effect_target_and_argument_failures() {
    for (declaration, bad_body, good_declaration, good_body, contract) in [
        (
            "#fn choose:(x:i32)->i32 #with IO {x}",
            "#fn unused:i32 {choose missing 1i32}",
            "#fn choose:(x:i32)->i32 #with IO {x}",
            "#fn unused:i32 #with IO {#let n <- choose 1i32; n}",
            "IO",
        ),
        (
            "#fn choose:(x:i32)->i32 #with PTX {x}",
            "#fn unused:i32 {choose missing 1i32}",
            "#fn choose:(x:i32)->i32 {x}",
            "#fn unused:i32 {choose 1i32}",
            "PTX",
        ),
        (
            "#fn choose:(F:Type[1]->Type[0])->i32 {1i32}",
            "#fn unused:i32 {choose Rc missing}",
            "#fn choose:(F:Type[0]->Type[0])->i32 {1i32}",
            "#fn unused:i32 {choose Rc}",
            "choose",
        ),
    ] {
        let main = "#entrypoint main; #fn main:() {()}";
        let p = Package::new(&format!("{main}{declaration}{bad_body}"));
        let d = p.error();
        assert_eq!(d.code, "EARG001", "{d}");
        assert_eq!(primary_text(&d), "choose");
        assert_eq!(d.expected.as_deref(), Some("1 arguments"));
        assert_eq!(d.actual.as_deref(), Some("2 arguments"));
        assert_eq!(d.related.len(), 1);
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), contract);
        p.accepts(&format!("{main}{good_declaration}{good_body}"));
    }
}
