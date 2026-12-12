use super::*;

#[test]
fn constructor_arguments_keep_counts_kinds_payload_sites_and_explicit_repairs() {
    for (declarations, bad, good, code, token, contract, expected, actual) in [
        (
            "#type Box:Type[0] {make:i32 -> Box,}",
            "Box::make",
            "Box::make 1i32",
            "EARG001",
            Some("Box::make"),
            Some("make"),
            "1 arguments",
            Some("0 arguments"),
        ),
        (
            "#type Box:Type[0] {make:i32 -> Box,}",
            "Box::make missing 2i32",
            "Box::make 1i32",
            "EARG001",
            Some("Box::make"),
            Some("make"),
            "1 arguments",
            Some("2 arguments"),
        ),
        (
            "#type Box:Type[0] {make:Box,}",
            "Box::make missing",
            "Box::make",
            "EARG001",
            Some("Box::make"),
            Some("make"),
            "0 arguments",
            Some("1 arguments"),
        ),
        (
            "#type Box:Type[0] {make:i32 -> Box,}",
            "Box::make true",
            "Box::make 1i32",
            "ETYPE001",
            Some("true"),
            Some("i32"),
            "i32",
            Some("bool"),
        ),
        (
            "#type Box:Type[0] {make:()->Box,}",
            "Box::make 1i32",
            "Box::make ()",
            "ETYPE001",
            Some("1"),
            None,
            "()",
            Some("i32"),
        ),
        (
            "#type Box:Type[0] {make:i32 -> Box,}",
            "Box::make ()",
            "Box::make 1i32",
            "ETYPE001",
            None,
            Some("i32"),
            "i32",
            Some("()"),
        ),
        (
            "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}",
            "Maybe::none Type[0]",
            "Maybe::none i32",
            "ETYPE002",
            Some("Type"),
            Some("Type"),
            "Type[0]",
            None,
        ),
        (
            "#type Higher:(Type[0]->Type[0])->Type[0] {make:(F:Type[0]->Type[0])->Higher F,}",
            "Higher::make i32",
            "Higher::make Rc",
            "ETYPE002",
            Some("i32"),
            Some("F"),
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            "#type Higher:(Type[1]->Type[0])->Type[0] {make:(F:Type[1]->Type[0])->Higher F,}",
            "Higher::make Rc",
            "Higher::make Rc",
            "ETYPE002",
            Some("Rc"),
            Some("F"),
            "(Type[1] -> Type[0])",
            Some("(Type[0] -> Type[0])"),
        ),
        (
            "#type Box:Type[1]->Type[0] {make:(T:Type[1])->Box T,}",
            "Box::make i32",
            "Box::make Type[0]",
            "ETYPE002",
            Some("i32"),
            Some("Type"),
            "Type[1]",
            None,
        ),
        (
            "#type Maybe:Type[0]->Type[0] {some:(T:Type[0])->T -> Maybe T,}",
            "Maybe::some i32 true",
            "Maybe::some i32 1i32",
            "ETYPE001",
            Some("true"),
            Some("T"),
            "i32",
            Some("bool"),
        ),
        (
            "#type Box:Type[0] {make:i32 -> u8 -> Box,}",
            "Box::make true missing",
            "Box::make 1i32 2u8",
            "ETYPE001",
            Some("true"),
            Some("i32"),
            "i32",
            Some("bool"),
        ),
        (
            "#type Higher:(Type[1]->Type[0])->Type[0] {make:(F:Type[1]->Type[0])->Higher F,} #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}",
            "Higher::make Maybe",
            "Higher::make Maybe",
            "ETYPE002",
            Some("Maybe"),
            Some("F"),
            "(Type[1] -> Type[0])",
            Some("(Type[0] -> Type[0])"),
        ),
        (
            "#type Higher:(Type[0]->Type[0])->Type[0] {make:(F:Type[0]->Type[0])->Higher F,}",
            "Higher::make (i32,i32)",
            "Higher::make Rc",
            "ETYPE002",
            None,
            Some("F"),
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            "#type Box:Type[0] {make:(i32,bool)->Box,}",
            "Box::make (1i32,2i32)",
            "Box::make (1i32,true)",
            "ETYPE001",
            None,
            None,
            "(i32, bool)",
            Some("(i32, i32)"),
        ),
    ] {
        let p = Package::new(&format!(
            "{declarations} #entrypoint main; #fn main:() {{ {bad}; () }}"
        ));
        let d = p.error();
        assert_eq!(d.code, code, "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
        assert_eq!(d.actual.as_deref(), actual, "{bad}: {d}");
        match token {
            Some(token) => assert_eq!(primary_text(&d), token, "{bad}: {d}"),
            None => assert!(d.primary.is_none(), "{bad}: {d}"),
        }
        if let Some(contract) = contract {
            assert_eq!(d.related.len(), 1, "{bad}: {d}");
            assert_eq!(
                d.sources.snippet(d.related[0].span).unwrap(),
                contract,
                "{bad}: {d}"
            );
        } else {
            assert!(d.related.is_empty(), "{bad}: {d}");
        }
        assert!(d.help.is_none());
        let fixed_declarations = declarations.replace("Type[1]->Type[0]", "Type[0]->Type[0]");
        p.accepts(&format!(
            "{fixed_declarations} #entrypoint main; #fn main:() {{ {good}; () }}"
        ));
    }
}

#[test]
fn constructor_cli_failures_preserve_status_and_fresh_or_existing_artifacts() {
    for bad in [
        "#type Box:Type[0] {make:i32 -> Box,} #entrypoint main; #fn main:() {Box::make missing 1i32; ()}",
        "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #entrypoint main; #fn main:() {Maybe::none Type[0]; ()}",
        "#type Box:Type[0] {make:i32 -> Box,} #entrypoint main; #fn main:() {Box::make (); ()}",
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
fn reexported_constructor_arguments_keep_original_contract_and_unicode_snapshot() {
    for (call, fixed, code, token, contract, expected, actual) in [
        (
            "Renamed::make missing 1i32",
            "Renamed::make 1i32",
            "EARG001",
            "Renamed::make",
            "make",
            "1 arguments",
            Some("2 arguments"),
        ),
        (
            "Renamed::make true",
            "Renamed::make 1i32",
            "ETYPE001",
            "true",
            "i32",
            "i32",
            Some("bool"),
        ),
        (
            "Generic::none Type[0]",
            "Generic::none i32",
            "ETYPE002",
            "Type",
            "Type",
            "Type[0]",
            None,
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
        let origin = "// 猫\r\n#pub #type Box:Type[0] {#pub make:i32 -> Box,}\r\n#pub #type Maybe:Type[0]->Type[0] {#pub none:(T:Type[0])->Maybe T,}\r\n";
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, origin).unwrap();
        fs::write(
            p.0.join("facade/lib.fe"),
            "#pub #use origin::Box #as Exported; #pub #use origin::Maybe #as ExportedMaybe;",
        )
        .unwrap();
        let app = p.0.join("app/main.fe");
        let result = if call.starts_with("Generic") {
            "Generic i32"
        } else {
            "Renamed"
        };
        let source = format!(
            "// consumer\r\n#use facade::Exported #as Renamed;\r\n#use facade::ExportedMaybe #as Generic;\r\n#entrypoint main; #fn main:() {{()}}\r\n\t/* 猫 */ #fn unused:{result} {{ {call} }}\r\n"
        );
        fs::write(&app, &source).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("{e}"),
        };
        assert!(!p.0.join("out").exists());
        assert_eq!(d.code, code, "{d}");
        assert_eq!(primary_text(&d), token, "{d}");
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert_eq!(d.actual.as_deref(), actual);
        let span = d.primary.as_ref().unwrap().span;
        let start = source.rfind(call).unwrap() + call.find(token).unwrap();
        assert_eq!(span.start, start);
        assert_eq!(span.end, start + token.len());
        let file = d.sources.file(span.file).unwrap();
        assert_eq!(file.logical_name, "app/main.fe");
        let line_start = source[..start].rfind('\n').unwrap() + 1;
        assert_eq!(
            file.source.display_position(start).unwrap(),
            (5, source[line_start..start].chars().count() + 1)
        );
        assert_eq!(d.related.len(), 1, "{d}");
        let related = d.related[0].span;
        assert_eq!(d.sources.snippet(related).unwrap(), contract);
        let related_start = match code {
            "EARG001" => origin.find("make:").unwrap(),
            "ETYPE001" => origin.find("i32").unwrap(),
            _ => origin.find("(T:").unwrap() + 3,
        };
        assert_eq!(related.start, related_start);
        assert_eq!(related.end, related_start + contract.len());
        let file = d.sources.file(related.file).unwrap();
        assert_eq!(file.logical_name, "origin/lib.fe");
        assert_eq!(file.source.text(), origin);
        let rendered = d.to_string();
        fs::write(&origin_path, "modified dependency").unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::remove_file(&origin_path).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::write(&origin_path, origin).unwrap();
        fs::write(&app, source.replace(call, fixed)).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
    }
}

#[test]
fn constructor_payload_renderer_snapshot_and_existing_owner_failure_are_preserved() {
    let p = Package::new(
        "#type Box:Type[0] {make:i32 -> Box,}\n#entrypoint main;\n#fn main:() {Box::make true; ()}\n",
    );
    let d = p.error();
    let rendered = d.to_string();
    assert_eq!(
        rendered,
        "error[ETYPE001]: type mismatch: expected i32, got bool\n  --> diagnostics/src/main.fe:3:24 [bytes 78..82]\n     3 | #fn main:() {Box::make true; ()}\n       |                        ^^^^ here\n  ::: diagnostics/src/main.fe:1:25 [bytes 24..27]\n     1 | #type Box:Type[0] {make:i32 -> Box,}\n       |                         ^^^ constructor parameter declared here\n  = expected: i32\n  = actual: bool"
    );
    p.source("changed source");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(
        "#type Box:Type[0] {make:i32 -> Box,} #entrypoint main; #fn main:() {Box::make 1i32; ()}",
    );

    let p = Package::new(
        "#type Box:Type[0] {make:ArrayVL i32 -> Box,} #entrypoint main; #fn main:() {#let a = arrayvl_new i32 1i32; array_free a; Box::make a; ()}",
    );
    let d = p.error();
    assert_eq!(d.code, "EOWN001", "{d}");
    assert!(
        d.notes
            .iter()
            .any(|n| n.contains("binding#0") && n.contains("Move at")),
        "{d}"
    );
    assert!(
        d.related
            .iter()
            .all(|l| l.message != "constructor parameter declared here")
    );
}

#[test]
fn constructor_frontend_failures_keep_shadowing_evidence_and_argument_order() {
    for (declarations, bad_body, good_body, cause, token, actual) in [
        (
            "#type Box:Type[0]->Type[0] {make:(T:Type[0])->T -> Box T,}",
            "Box::make Type[0] missing; ()",
            "Box::make i32 1i32; ()",
            "Type argument requires Type[0] kind",
            "Type",
            None,
        ),
        (
            "#type Higher:(Type[0]->Type[0])->Type[0] {make:(F:Type[0]->Type[0])->Higher F,}",
            "#let Rc = 1i32; Higher::make Rc; ()",
            "#let n = 1i32; Higher::make Rc; ()",
            "shadowed by a value of a different kind",
            "Rc",
            Some("i32"),
        ),
        (
            "#struct Info:Type[0] {kind:Type[0],} #type Box:Type[0]->Type[0] {make:(T:Type[0])->Box T,}",
            "Box::make info.kind; ()",
            "Box::make i32; ()",
            "static frontend",
            "info",
            None,
        ),
    ] {
        let context = if declarations.contains("#struct Info") {
            "#fn main:() {()} #fn unused:(info:Info)->()"
        } else {
            "#fn main:()"
        };
        let p = Package::new(&format!(
            "{declarations} #entrypoint main; {context} {{ {bad_body} }}"
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{d}");
        assert!(d.message.contains(cause), "{d}");
        assert_eq!(primary_text(&d), token, "{d}");
        assert_eq!(d.actual.as_deref(), actual, "{d}");
        assert_eq!(d.related.len(), 1, "{d}");
        p.accepts(&format!(
            "{declarations} #entrypoint main; {context} {{ {good_body} }}"
        ));
    }
}
