use super::*;

const DECLARATION_PRELUDE: &str = "#bind_builtin \"i32\" #as i32; #bind_builtin \"Rc\" #as Rc; #entrypoint main; #fn main:() {()}\n";
const KIND_EXPECTED: &str = "Type[n] or an arrow between kinds";
const KIND_CAUSE: &str =
    "source type: kind parameter must be Type universe or an arrow between kinds";

#[test]
fn declaration_kinds_and_constructor_results_reject_then_accept_repairs() {
    for (bad, good, cause, token, expected) in [
        (
            "#struct S:i32 {}",
            "#struct S:Type[0] {}",
            "kind must end",
            "i32",
            "Type[0]",
        ),
        (
            "#type S:Type[1] {make:S,}",
            "#type S:Type[0] {make:S,}",
            "kind must end",
            "Type",
            "Type[0]",
        ),
        (
            "#struct S:i32 -> Type[0] {}",
            "#struct S:Type[0] -> Type[0] {}",
            "kind parameters must be",
            "i32",
            "Type[n] or an arrow between kinds",
        ),
        (
            "#type S:i32 -> Type[0] {make:S,}",
            "#type S:Type[0] -> Type[0] {make:(T:Type[0])->S T,}",
            "kind parameters must be",
            "i32",
            "Type[n] or an arrow between kinds",
        ),
        (
            "#struct S:(F:i32 -> Type[0])->Type[0] {}",
            "#struct S:(F:Type[0] -> Type[0])->Type[0] {}",
            "kind parameters must be",
            "i32",
            "Type[n] or an arrow between kinds",
        ),
        (
            "#type S:(F:Type[0] -> i32)->Type[0] {make:(F:Type[0]->Type[0])->S F,}",
            "#type S:(F:Type[0] -> Type[0])->Type[0] {make:(F:Type[0]->Type[0])->S F,}",
            "kind parameters must be",
            "i32",
            KIND_EXPECTED,
        ),
        (
            "#struct S:(F:() -> Type[0])->Type[0] {}",
            "#struct S:(F:Type[0] -> Type[0])->Type[0] {}",
            "kind parameters must be",
            "",
            KIND_EXPECTED,
        ),
        (
            "#type S:Type[0] {make:i32,}",
            "#type S:Type[0] {make:S,}",
            "result type must be",
            "i32",
            "diagnostics::S",
        ),
        (
            "#type S:Type[0] {make:(i32,i32),}",
            "#type S:Type[0] {make:S,}",
            "result type must be",
            "",
            "diagnostics::S",
        ),
        (
            "#struct S:() {}",
            "#struct S:Type[0] {}",
            "kind must end",
            "",
            "Type[0]",
        ),
    ] {
        let p = Package::new(&format!("{DECLARATION_PRELUDE}{bad}"));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
        assert!(d.actual.is_none() && d.help.is_none());
        if token.is_empty() {
            assert!(d.primary.is_none(), "{d}");
        } else {
            assert_eq!(primary_text(&d), token, "{bad}: {d}");
        }
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(d.related[0].message, "nominal type contract declared here");
        p.accepts(&format!("{DECLARATION_PRELUDE}{good}"));
    }
}

#[test]
fn malformed_kind_arrows_report_the_first_rejected_leaf() {
    for (bad, good, primary) in [
        (
            "#fn unused:(F:(i32 -> Type[0]) -> bool)->() {()}",
            "#fn unused:(F:(Type[0] -> Type[0]) -> Type[0])->() {()}",
            Some("i32"),
        ),
        (
            "#fn unused:(F:Type[0] -> Type[18446744073709551616])->() {()}",
            "#fn unused:(F:Type[0] -> Type[18446744073709551615])->() {()}",
            Some("18446744073709551616"),
        ),
        (
            "#fn unused:(F:(i32,i32) -> Type[0])->() {()}",
            "#fn unused:(F:Type[0] -> Type[0])->() {()}",
            None,
        ),
        (
            "#fn unused:(F:Type[0]->Type[0])->(Type[0]->i32) {F}",
            "#fn unused:(F:Type[0]->Type[0])->(Type[0]->Type[0]) {F}",
            Some("i32"),
        ),
        (
            "#fn unused:(F:Type[0]->Type[0])->() {#let G:(i32 -> Type[0])=F; ()}",
            "#fn unused:(F:Type[0]->Type[0])->() {#let G:(Type[0]->Type[0])=F; ()}",
            Some("i32"),
        ),
        (
            "#fn unused:() {#loop (x:(i32 -> Type[0])=1i32) {#break;}; ()}",
            "#fn unused:() {#loop (x:i32=1i32) {#break;}; ()}",
            Some("i32"),
        ),
    ] {
        let p = Package::new(&format!("{DECLARATION_PRELUDE}{bad}"));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert_eq!(d.message, KIND_CAUSE, "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(KIND_EXPECTED));
        assert!(d.actual.is_none() && d.help.is_none());
        if let Some(token) = primary {
            assert_eq!(primary_text(&d), token, "{bad}: {d}");
            assert_eq!(
                d.primary.as_ref().unwrap().message,
                "kind annotation rejected here"
            );
        } else {
            assert!(d.primary.is_none(), "{bad}: {d}");
        }
        assert_eq!(d.related.len(), 1, "{bad}: {d}");
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "unused");
        assert_eq!(
            d.related[0].message,
            "enclosing function contract declared here"
        );
        p.accepts(&format!("{DECLARATION_PRELUDE}{good}"));
    }
}

#[test]
fn malformed_local_kind_arrows_keep_operand_errors_first() {
    for body in [
        "#let x:(i32 -> Type[0])=missing; ()",
        "#loop (x:(i32 -> Type[0])=missing) {#break;}; ()",
    ] {
        let p = Package::new(&format!("{DECLARATION_PRELUDE}#fn unused:() {{{body}}}"));
        let d = p.error();
        assert_eq!(d.code, "ENAME001", "{d}");
        assert_eq!(primary_text(&d), "missing");
    }
}

#[test]
fn malformed_callee_kind_arrow_uses_the_declaration_file() {
    let source = "#pub #mod helper; #use diagnostics::helper::z #as renamed; #bind_builtin \"Rc\" #as Rc; #entrypoint main; #fn main:() {renamed Rc; ()}";
    let signature = "\t/* 猫 */ #pub #fn z:(F:Type[0] -> i32)->() {()}\r\n";
    let p = Package::new(source);
    let helper = p.0.join("src/helper.fe");
    fs::write(&helper, signature).unwrap();
    let d = p.error();
    assert_eq!(d.code, "ETYPE002", "{d}");
    assert_eq!(d.message, KIND_CAUSE);
    assert_eq!(primary_text(&d), "i32");
    let primary = d.primary.as_ref().unwrap().span;
    assert_eq!(primary.start, signature.find("i32").unwrap());
    assert_eq!(
        d.sources.file(primary.file).unwrap().logical_name,
        "diagnostics/src/helper.fe"
    );
    assert_eq!(d.related.len(), 1, "{d}");
    let contract = d.related[0].span;
    assert_eq!(contract.file, primary.file);
    assert_eq!(d.sources.snippet(contract).unwrap(), "z");

    p.source(&source.replace("renamed Rc;", "renamed Rc missing;"));
    let first = p.error();
    assert_eq!(first.code, "EARG001", "{first}");
    assert_eq!(primary_text(&first), "renamed");
    fs::write(&helper, signature.replace("i32", "Type[0]")).unwrap();
    p.accepts(source);
}

#[test]
fn malformed_kind_arrow_renderer_retains_unicode_tab_crlf_and_snapshot() {
    let source = "#bind_builtin \"i32\" #as i32;\r\n#entrypoint main; #fn main:() {()}\r\n\t/* 猫 */ #fn unused:(F:(i32 -> Type[0]) -> bool)->() {()}\r\n";
    let p = Package::new(source);
    let d = p.error();
    let primary = d.primary.as_ref().unwrap().span;
    let start = source.find("i32 ->").unwrap();
    assert_eq!((primary.start, primary.end), (start, start + 3));
    assert_eq!(
        d.sources
            .file(primary.file)
            .unwrap()
            .source
            .display_position(primary.start)
            .unwrap(),
        (3, 25)
    );
    let rendered = d.to_string();
    assert_eq!(
        rendered,
        r#"error[ETYPE002]: source type: kind parameter must be Type universe or an arrow between kinds
  --> diagnostics/src/main.fe:3:25 [bytes 92..95]
     3 | .../* \u{732b} */ #fn unused:(F:(i32 -> Type[0]) -> bool)->() {()}
       |                                  ^^^ kind annotation rejected here
  ::: diagnostics/src/main.fe:3:14 [bytes 81..87]
     3 |     /* \u{732b} */ #fn unused:(F:(i32 -> Type[0]) -> bool)->() {()}
       |                        ^^^^^^ enclosing function contract declared here
  = expected: Type[n] or an arrow between kinds"#
    );
    p.source("changed source");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(&source.replace("i32 -> Type[0]) -> bool", "Type[0] -> Type[0]) -> Type[0]"));
}

#[test]
fn closed_alias_nominal_and_handle_arguments_keep_observed_kinds_and_counts() {
    let maybe = "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}";
    for (decl, bad, good, cause, token, expected, actual, nominal) in [
        (
            maybe,
            "Maybe i32 i32",
            "Maybe i32",
            "type argument count for",
            "Maybe",
            "1 type arguments",
            "2 type arguments",
            true,
        ),
        (
            maybe,
            "Maybe",
            "Maybe i32",
            "type argument count for",
            "Maybe",
            "1 type arguments",
            "0 type arguments",
            true,
        ),
        (
            maybe,
            "Maybe Type[0]",
            "Maybe i32",
            "nominal constructor argument kind mismatch",
            "Type",
            "Type[0]",
            "Type[1]",
            true,
        ),
        (
            maybe,
            "(i32,Maybe Type[0])",
            "(i32,Maybe i32)",
            "nominal constructor argument kind mismatch",
            "Type",
            "Type[0]",
            "Type[1]",
            true,
        ),
        (
            maybe,
            "Maybe Type[0] i32",
            "Maybe i32",
            "type argument count for",
            "Maybe",
            "1 type arguments",
            "2 type arguments",
            true,
        ),
        (
            "#struct S:Type[0]->Type[0] {}",
            "S",
            "S i32",
            "type argument count in closed alias",
            "S",
            "1 type arguments",
            "0 type arguments",
            true,
        ),
        (
            "#struct S:Type[0]->Type[0] {}",
            "(i32,S)",
            "(i32,S i32)",
            "type argument count in closed alias",
            "S",
            "1 type arguments",
            "0 type arguments",
            true,
        ),
        (
            "#struct S:Type[0]->Type[0] {}",
            "Rc S",
            "Rc (S i32)",
            "type argument count in closed alias",
            "S",
            "1 type arguments",
            "0 type arguments",
            true,
        ),
        (
            "#bind_builtin \"ArrayVL\" #as ArrayVL; #struct S:Type[0]->Type[0] {}",
            "ArrayVL S",
            "ArrayVL (S i32)",
            "type argument count in closed alias",
            "S",
            "1 type arguments",
            "0 type arguments",
            true,
        ),
        (
            "#struct S:(Type[0]->Type[0])->Type[0] {}",
            "S i32",
            "S Rc",
            "nominal constructor argument kind mismatch",
            "i32",
            "(Type[0] -> Type[0])",
            "Type[0]",
            true,
        ),
        (
            "#struct S:(Type[1]->Type[0])->Type[0] {}",
            "S Rc",
            "S Rc",
            "nominal constructor argument kind mismatch",
            "Rc",
            "(Type[1] -> Type[0])",
            "(Type[0] -> Type[0])",
            true,
        ),
        (
            "#struct S:Type[1]->Type[0] {}",
            "S Type[1]",
            "S Type[0]",
            "nominal constructor argument kind mismatch",
            "Type",
            "Type[1]",
            "Type[2]",
            true,
        ),
        (
            "",
            "Rc",
            "Rc i32",
            "handle requires one payload",
            "Rc",
            "1 type arguments",
            "0 type arguments",
            false,
        ),
        (
            "",
            "Rc i32 i32",
            "Rc i32",
            "handle requires one payload",
            "Rc",
            "1 type arguments",
            "2 type arguments",
            false,
        ),
        (
            "",
            "Rc Type[0]",
            "Rc i32",
            "handle payload requires Type[0] kind",
            "Type",
            "Type[0]",
            "Type[1]",
            false,
        ),
        (
            maybe,
            "Maybe (Rc Type[0])",
            "Maybe (Rc i32)",
            "handle payload requires Type[0] kind",
            "Type",
            "Type[0]",
            "Type[1]",
            false,
        ),
    ] {
        let p = Package::new(&format!(
            "{DECLARATION_PRELUDE}{decl} #type_alias Bad={bad};"
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(primary_text(&d), token, "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
        assert_eq!(d.actual.as_deref(), Some(actual), "{bad}: {d}");
        assert_eq!(d.related.len(), if nominal { 2 } else { 1 }, "{d}");
        let alias = d.related.last().unwrap();
        assert_eq!(alias.message, "closed alias declared here");
        assert_eq!(d.sources.snippet(alias.span).unwrap(), "Bad");
        assert!(
            d.notes
                .iter()
                .any(|n| n.starts_with("closed alias `Bad` expands to ")),
            "{d}"
        );
        assert!(d.help.is_none());
        // Keep the argument Rc and repair only the declared higher kind.
        let decl = if decl.contains("(Type[1]->Type[0])") {
            decl.replace("Type[1]", "Type[0]")
        } else {
            decl.into()
        };
        p.accepts(&format!(
            "{DECLARATION_PRELUDE}{decl} #type_alias Bad={good};"
        ));
    }
}

#[test]
fn declaration_and_alias_cli_failures_preserve_elf_and_sidecar() {
    for bad in [
        "#struct S:i32 {}",
        "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #fn unused:(x:Maybe Type[0])->() {()}",
        "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #fn unused:Maybe i32 i32 {#loop {#continue;}}",
        "#type S:Type[0] {make:i32,}",
        "#struct S:(F:Type[0]->i32)->Type[0] {}",
        "#fn unused:(F:(i32 -> Type[0]))->() {()}",
        "#fn unused:() {#let x:(Type[0]->i32)=1i32; ()}",
        "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #type_alias Bad=Maybe Type[0];",
    ] {
        let p = Package::new(&format!("{DECLARATION_PRELUDE}{bad}"));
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
        fs::write(&map, b"original map").unwrap();
        assert_eq!(invoke().status.code(), Some(1));
        assert_eq!(fs::read(elf).unwrap(), b"original ELF");
        assert_eq!(fs::read(map).unwrap(), b"original map");
    }
}

#[test]
fn alias_kind_diagnostic_retains_unicode_crlf_and_snapshot() {
    let bad = "#bind_builtin \"i32\" #as i32;\r\n#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\r\n\t/* 猫 */ #type_alias Bad=Maybe Type[0];\r\n#entrypoint main; #fn main:() {()}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert_eq!(primary_text(&d), "Type");
    let span = d.primary.as_ref().unwrap().span;
    assert_eq!(span.start, bad.rfind("Type[0]").unwrap());
    assert_eq!(
        d.sources
            .file(span.file)
            .unwrap()
            .source
            .display_position(span.start)
            .unwrap(),
        (3, 32)
    );
    let rendered = d.to_string();
    assert!(rendered.contains("\\u{732b}"));
    p.source("changed source");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(&bad.replace("Bad=Maybe Type[0]", "Bad=Maybe i32"));
}

#[test]
fn reexported_nominal_alias_arguments_keep_origin_and_nested_alias_use() {
    for (target, token, expected, actual) in [
        ("Renamed Universe", "Universe", "Type[0]", "Type[1]"),
        (
            "Renamed i32 i32",
            "Renamed",
            "1 type arguments",
            "2 type arguments",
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
            fs::write(p.0.join(name).join("neco-package.json"),format!(r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","felis-bin-entrypoints":["main.fe"],"dependencies":{deps}}}"#)).unwrap();
            fs::write(p.0.join(name).join("lib.fe"), "").unwrap();
            fs::write(
                p.0.join(name).join("main.fe"),
                "#entrypoint main; #fn main:() {()}",
            )
            .unwrap();
        }
        let origin = "// 猫\r\n#pub #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\r\n#pub #type_alias Universe=Type[0];\r\n";
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, origin).unwrap();
        fs::write(p.0.join("facade/lib.fe"),"#pub #use origin::Maybe #as Exported; #pub #use origin::Universe #as ExportedUniverse;").unwrap();
        let app = p.0.join("app/main.fe");
        let source = format!(
            "#bind_builtin \"i32\" #as i32;\r\n#use facade::Exported #as Renamed;\r\n#use facade::ExportedUniverse #as Universe;\r\n\t/* 猫 */ #type_alias Broken={target};\r\n#entrypoint main; #fn main:() {{()}}\r\n"
        );
        fs::write(&app, &source).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("{e}"),
        };
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(primary_text(&d), token, "{d}");
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert_eq!(d.actual.as_deref(), Some(actual));
        let primary = d.primary.as_ref().unwrap().span;
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "app/main.fe"
        );
        assert_eq!(
            primary.start,
            source.rfind(target).unwrap() + target.find(token).unwrap()
        );
        assert_eq!(d.related.len(), 2, "{d}");
        let nominal = d.related[0].span;
        assert_eq!(
            d.sources.file(nominal.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        assert_eq!(d.sources.snippet(nominal).unwrap(), "Maybe");
        assert_eq!(d.sources.file(nominal.file).unwrap().source.text(), origin);
        assert_eq!(d.sources.snippet(d.related[1].span).unwrap(), "Broken");
        let rendered = d.to_string();
        fs::write(&origin_path, "modified dependency").unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::remove_file(&origin_path).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::write(&origin_path, origin).unwrap();
        fs::write(&app, source.replace(target, "Renamed i32")).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
        assert!(fs::read(p.0.join("out")).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn declaration_stock_rejections_match_reviewed_expectations() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases");
    let table = include_str!("../../src/lowering/source_ssa/stock_expectations.tsv");
    let p = Package::new("");
    for (group, stem) in [
        ("type-kind-validation", "invalid-struct-kind"),
        ("type-kind-validation", "invalid-type-kind"),
        ("constructor-validation", "invalid-constructor-result-type"),
    ] {
        let output = p.0.join(stem);
        let error = compile_path_to_elf(&root.join(group), &output).unwrap_err();
        assert!(!output.exists());
        let Error::Diagnostic(d) = error else {
            panic!("{error}")
        };
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(d.related.len(), 1);
        let encoded = d
            .to_string()
            .replace('\\', "\\\\")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
            .replace('\t', "\\t");
        let key = format!("{group}::src/{stem}.fe\treject\t");
        assert_eq!(
            format!("{key}{encoded}"),
            table.lines().find(|line| line.starts_with(&key)).unwrap(),
            "{stem}"
        );
    }
}

#[test]
fn closed_alias_kind_renderer_snapshot() {
    let p = Package::new(
        "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\n#type_alias Bad=Maybe Type[0];\n#entrypoint main; #fn main:() {()}\n",
    );
    let d = p.error();
    assert_eq!(
        d.to_string(),
        "error[ETYPE002]: source type: nominal constructor argument kind mismatch\n  --> diagnostics/src/main.fe:2:23 [bytes 80..84]\n     2 | #type_alias Bad=Maybe Type[0];\n       |                       ^^^^ type/kind rejected here\n  ::: diagnostics/src/main.fe:1:7 [bytes 6..11]\n     1 | #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\n       |       ^^^^^ nominal type contract declared here\n  ::: diagnostics/src/main.fe:2:13 [bytes 70..73]\n     2 | #type_alias Bad=Maybe Type[0];\n       |             ^^^ closed alias declared here\n  = expected: Type[0]\n  = actual: Type[1]\n  = note: closed alias `Bad` expands to (diagnostics::Maybe Type[0])"
    );
    assert_eq!(d.expected.as_deref(), Some("Type[0]"));
    assert_eq!(d.actual.as_deref(), Some("Type[1]"));
}

#[test]
fn closed_alias_expansion_note_is_bounded_and_keeps_first_cause() {
    let tuple = format!("({})", vec!["i32"; 160].join(","));
    let decl = "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}";
    let p = Package::new(&format!(
        "{DECLARATION_PRELUDE}{decl} #type_alias Bad=Maybe {tuple} i32;"
    ));
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert!(d.message.contains("type argument count for"));
    assert_eq!(d.actual.as_deref(), Some("2 type arguments"));
    assert_eq!(primary_text(&d), "Maybe");
    assert_eq!(d.notes.len(), 1);
    assert!(d.notes[0].contains("..."));
    assert!(d.notes[0].len() < 1024);
    assert!(!d.notes[0].contains("Scalar("));
    p.accepts(&format!(
        "{DECLARATION_PRELUDE}{decl} #type_alias Bad=Maybe {tuple};"
    ));
}

#[test]
fn declaration_kind_in_another_module_uses_its_snapshot_and_original_name() {
    let main = "#mod helper; #entrypoint main; #fn main:() {()}";
    let helper = "// 猫\r\n\t/* 猫 */ #struct Invalid:i32 {}\r\n";
    let p = Package::new(main);
    let path = p.0.join("src/helper.fe");
    fs::write(&path, helper).unwrap();
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert_eq!(primary_text(&d), "i32");
    assert_eq!(d.related.len(), 1);
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "Invalid");
    let span = d.primary.as_ref().unwrap().span;
    assert_eq!(
        d.sources.file(span.file).unwrap().logical_name,
        "diagnostics/src/helper.fe"
    );
    assert_eq!(span.start, helper.find("i32").unwrap());
    let rendered = d.to_string();
    assert!(rendered.contains("\\u{732b}"));
    fs::write(&path, "changed module").unwrap();
    p.source("changed entry");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(&path).unwrap();
    assert_eq!(d.to_string(), rendered);
    fs::write(path, helper.replace("Invalid:i32", "Invalid:Type[0]")).unwrap();
    p.accepts(main);
}

#[test]
fn annotation_nominal_kinds_preserve_refusals_and_compile_repairs() {
    let maybe = "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}";
    let higher = "#type Higher:(Type[0]->Type[0])->Type[0] {mk:(F:Type[0]->Type[0])->Higher F,}";
    for (decl, bad, good, token, cause, expected, actual) in [
        (
            maybe,
            "Maybe Type[0]",
            "Maybe i32",
            "Type",
            "type argument kind mismatch",
            "Type[0]",
            Some("Type[1]"),
        ),
        (
            maybe,
            "Maybe Type[1]",
            "Maybe i32",
            "Type",
            "type argument kind mismatch",
            "Type[0]",
            Some("Type[2]"),
        ),
        (
            maybe,
            "Maybe i32 i32",
            "Maybe i32",
            "Maybe",
            "type parameter application kind/arity mismatch",
            "1 type arguments",
            Some("2 type arguments"),
        ),
        (
            maybe,
            "Maybe",
            "Maybe i32",
            "Maybe",
            "type parameter application kind/arity mismatch",
            "1 type arguments",
            Some("0 type arguments"),
        ),
        (
            higher,
            "Higher i32",
            "Higher Rc",
            "i32",
            "type argument requires constructor kind",
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            higher,
            "Higher Type[0]",
            "Higher Rc",
            "Type",
            "type argument kind mismatch",
            "(Type[0] -> Type[0])",
            Some("Type[1]"),
        ),
        (
            higher,
            "Higher ()",
            "Higher Rc",
            "",
            "type argument requires constructor kind",
            "(Type[0] -> Type[0])",
            None,
        ),
        (
            higher,
            "Higher",
            "Higher Rc",
            "Higher",
            "type parameter application kind/arity mismatch",
            "1 type arguments",
            Some("0 type arguments"),
        ),
        (
            "#type High:Type[1]->Type[0] {mk:(T:Type[1])->High T,}",
            "High Type[1]",
            "High Type[0]",
            "Type",
            "type argument kind mismatch",
            "Type[1]",
            Some("Type[2]"),
        ),
        (
            "#type Higher:(Type[1]->Type[0])->Type[0] {mk:(F:Type[1]->Type[0])->Higher F,}",
            "Higher Rc",
            "Higher High",
            "Rc",
            "type argument kind mismatch",
            "(Type[1] -> Type[0])",
            Some("(Type[0] -> Type[0])"),
        ),
    ] {
        let extra = "#type High:Type[1]->Type[0] {high:(T:Type[1])->High T,}";
        // Higher's last repair uses High; avoid introducing a duplicate declaration.
        let extra = if good == "Higher High" { extra } else { "" };
        let prefix = format!(
            "#bind_builtin \"i32\" #as i32; {decl} {extra} #entrypoint main; #fn main:() {{()}}"
        );
        for result in [false, true] {
            let annotation = if result {
                format!("#fn unused:{bad} {{#loop {{#continue;}}}}")
            } else {
                format!("#fn unused:(x:{bad})->() {{()}}")
            };
            let p = Package::new(&format!("{prefix} {annotation}"));
            let d = p.error();
            assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
            assert!(d.message.contains(cause), "{bad}: {d}");
            assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
            assert_eq!(d.actual.as_deref(), actual, "{bad}: {d}");
            if token.is_empty() {
                assert!(d.primary.is_none(), "{d}");
            } else {
                assert_eq!(primary_text(&d), token, "{bad}: {d}");
            }
            assert_eq!(d.related.len(), 1, "{bad}: {d}");
            assert_eq!(d.related[0].message, "nominal type contract declared here");
            let fixed = if result {
                format!("#fn unused:{good} {{#loop {{#continue;}}}}")
            } else {
                format!("#fn unused:(x:{good})->() {{()}}")
            };
            p.accepts(&format!("{prefix} {fixed}"));
        }
    }
}

#[test]
fn reexported_nominal_signature_arguments_keep_origin_and_snapshot() {
    for (target, token, expected, actual) in [
        ("Renamed Universe", "Universe", "Type[0]", "Type[1]"),
        (
            "Renamed i32 i32",
            "Renamed",
            "1 type arguments",
            "2 type arguments",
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
            fs::write(p.0.join(name).join("neco-package.json"),format!(r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","felis-bin-entrypoints":["main.fe"],"dependencies":{deps}}}"#)).unwrap();
            fs::write(p.0.join(name).join("lib.fe"), "").unwrap();
            fs::write(
                p.0.join(name).join("main.fe"),
                "#entrypoint main; #fn main:() {()}",
            )
            .unwrap();
        }
        let origin = "// 猫\r\n#pub #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\r\n#pub #type_alias Universe=Type[0];\r\n";
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, origin).unwrap();
        fs::write(p.0.join("facade/lib.fe"),"#pub #use origin::Maybe #as Exported; #pub #use origin::Universe #as ExportedUniverse;").unwrap();
        let app = p.0.join("app/main.fe");
        let source = format!(
            "#bind_builtin \"i32\" #as i32;\r\n#use facade::Exported #as Renamed;\r\n#use facade::ExportedUniverse #as Universe;\r\n\t/* 猫 */ #fn unused:(x:{target})->() {{()}}\r\n#entrypoint main; #fn main:() {{()}}\r\n"
        );
        fs::write(&app, &source).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("{e}"),
        };
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(primary_text(&d), token, "{d}");
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert_eq!(d.actual.as_deref(), Some(actual));
        let primary = d.primary.as_ref().unwrap().span;
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "app/main.fe"
        );
        assert_eq!(
            primary.start,
            source.rfind(target).unwrap() + target.find(token).unwrap()
        );
        let expected_start = source.rfind(target).unwrap() + target.find(token).unwrap();
        let line_start = source[..expected_start].rfind('\n').unwrap() + 1;
        assert_eq!(
            d.sources
                .file(primary.file)
                .unwrap()
                .source
                .display_position(primary.start)
                .unwrap(),
            (4, source[line_start..expected_start].chars().count() + 1)
        );
        assert_eq!(d.related.len(), 1, "{d}");
        let nominal = d.related[0].span;
        assert_eq!(
            d.sources.file(nominal.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        assert_eq!(d.sources.snippet(nominal).unwrap(), "Maybe");
        assert_eq!(d.sources.file(nominal.file).unwrap().source.text(), origin);
        let rendered = d.to_string();
        fs::write(&origin_path, "modified dependency").unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::remove_file(&origin_path).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::write(&origin_path, origin).unwrap();
        fs::write(&app, source.replace(target, "Renamed i32")).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
        assert!(fs::read(p.0.join("out")).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn signature_bound_constructor_kinds_and_nested_order_keep_real_sites() {
    for (bad, good, token, expected, actual) in [
        (
            "F i32 i32",
            "F i32",
            "F",
            "1 type arguments",
            Some("2 type arguments"),
        ),
        (
            "F",
            "F i32",
            "F",
            "1 type arguments",
            Some("0 type arguments"),
        ),
        ("F Type[0]", "F i32", "Type", "Type[0]", Some("Type[1]")),
    ] {
        let p = Package::new(&format!(
            "#bind_builtin \"i32\" #as i32; #entrypoint main; #fn main:() {{()}} #fn unused:(F:Type[0]->Type[0])->(x:{bad})->{bad} {{x}}"
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(primary_text(&d), token);
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert_eq!(d.actual.as_deref(), actual);
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(d.related[0].message, "type/kind parameter declared here");
        p.accepts(&format!("#bind_builtin \"i32\" #as i32; #entrypoint main; #fn main:() {{()}} #fn unused:(F:Type[0]->Type[0])->(x:{good})->{good} {{x}}"));
    }
    let p = Package::new(
        "#bind_builtin \"i32\" #as i32; #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #entrypoint main; #fn main:() {()} #fn unused:(x:Maybe (Maybe Type[0]) i32)->() {()}",
    );
    let d = p.error();
    assert!(
        d.message.contains("type argument kind mismatch"),
        "nested kind before excess outer argument: {d}"
    );
    assert_eq!(primary_text(&d), "Type");
    assert_eq!(d.expected.as_deref(), Some("Type[0]"));
    assert_eq!(d.actual.as_deref(), Some("Type[1]"));
    p.accepts("#bind_builtin \"i32\" #as i32; #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,} #entrypoint main; #fn main:() {()} #fn unused:(x:Maybe (Maybe i32))->() {()}");
}

#[test]
fn signature_kind_renderer_snapshot_survives_source_changes() {
    let source = "#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}\n#fn unused:(x:Maybe Type[0])->() {()}\n#entrypoint main; #fn main:() {()}\n";
    let p = Package::new(source);
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert_eq!(primary_text(&d), "Type");
    assert_eq!(d.expected.as_deref(), Some("Type[0]"));
    assert_eq!(d.actual.as_deref(), Some("Type[1]"));
    let rendered = d.to_string();
    assert_eq!(
        rendered,
        r#"error[ETYPE002]: ownership: type argument kind mismatch
  --> diagnostics/src/main.fe:2:21 [bytes 78..82]
     2 | #fn unused:(x:Maybe Type[0])->() {()}
       |                     ^^^^ type annotation rejected here
  ::: diagnostics/src/main.fe:1:7 [bytes 6..11]
     1 | #type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}
       |       ^^^^^ nominal type contract declared here
  = expected: Type[0]
  = actual: Type[1]"#
    );
    p.source("changed source");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(&format!(
        "#bind_builtin \"i32\" #as i32; {}",
        source.replace("Maybe Type[0]", "Maybe i32")
    ));
}
