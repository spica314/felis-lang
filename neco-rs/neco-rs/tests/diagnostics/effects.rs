use super::*;

#[test]
fn effect_failures_keep_the_first_cause_and_compile_after_explicit_repairs() {
    let declarations = "#fn emit : (n:i32)->i32 #with IO {n}\n#fn pure:(n:i32)->i32 {n}\n#entrypoint main; #fn main:() {()}\n";
    for (bad, good, code, cause, token) in [
        (
            "#fn unused:i32 #with IO {#let n=emit 1i32; n}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; n}",
            "EEFFECT001",
            "IO expression must be bound with <-",
            Some("emit"),
        ),
        (
            "#fn unused:i32 #with IO {#let n=i32_add (emit 1i32) 2i32; n}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; i32_add n 2i32}",
            "EEFFECT001",
            "IO expression must be bound with <-",
            Some("i32_add"),
        ),
        (
            "#fn unused:i32 #with IO {#let n=pure (emit 1i32); n}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; pure n}",
            "EEFFECT001",
            "IO expression must be bound with <-",
            Some("pure"),
        ),
        (
            "#fn unused:(i32,i32) #with IO {#let pair=(emit 1i32,2i32); pair}",
            "#fn unused:(i32,i32) #with IO {#let n <- emit 1i32; (n,2i32)}",
            "EEFFECT001",
            "IO expression must be bound with <-",
            None,
        ),
        (
            "#fn unused:i32 #with IO {#if true {0i32} #else {#let n=emit 1i32; n}}",
            "#fn unused:i32 #with IO {#if true {0i32} #else {#let n <- emit 1i32; n}}",
            "EEFFECT001",
            "IO expression must be bound with <-",
            Some("emit"),
        ),
        (
            "#fn unused:i32 {emit 1i32}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; n}",
            "EEFFECT002",
            "IO argument/call in a value function",
            Some("emit"),
        ),
        (
            "#fn unused:i32 {#let n <- emit 1i32; n}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; n}",
            "EEFFECT002",
            "<- requires IO or PTX",
            Some("emit"),
        ),
        (
            "#fn unused:i32 #with IO {#return (IO::argc ());}",
            "#fn unused:i32 #with IO {#let n <- IO::argc (); #return n;}",
            "EEFFECT001",
            "return operand IO must be bound with <-",
            Some("IO::argc"),
        ),
        (
            "#fn unused:i32 #with IO {#return (emit 1i32);}",
            "#fn unused:i32 #with IO {#let n <- emit 1i32; #return n;}",
            "EEFFECT001",
            "return operand IO must be bound with <-",
            Some("emit"),
        ),
        (
            "#fn unused:() {IO::stdout; ()}",
            "#fn unused:() #with IO {#let fd <- IO::stdout; ()}",
            "EEFFECT002",
            "standard descriptor requires IO",
            Some("IO::stdout"),
        ),
        (
            "#fn unused:() #with IO {#return IO::stdout;}",
            "#fn unused:() #with IO {#let fd <- IO::stdout; #return ();}",
            "EEFFECT001",
            "return operand IO must be bound with <-",
            Some("IO::stdout"),
        ),
        (
            "#fn device:(n:i32)->i32 #with PTX {n} #fn unused:i32 {device 1i32}",
            "#fn device:(n:i32)->i32 #with PTX {n} #fn unused:i32 {1i32}",
            "ETARGET001",
            "PTX helper cannot be called on host",
            Some("device"),
        ),
        (
            "#fn unused:() #with IO {#let a <- arrayvl_new i32 (emit 1i32); array_free a; ()}",
            "#fn unused:() #with IO {#let n <- emit 1i32; #let a=arrayvl_new i32 n; array_free a; ()}",
            "EEFFECT001",
            "evaluate IO arguments in an explicit IO binding before owned memory operations",
            Some("arrayvl_new"),
        ),
        (
            "#fn unused:() #with IO {#let s <- owned_slots_new i32 (emit 1i32); owned_slots_free_empty s; ()}",
            "#fn unused:() #with IO {#let n <- emit 1i32; #let s=owned_slots_new i32 n; owned_slots_free_empty s; ()}",
            "EEFFECT001",
            "evaluate IO arguments in explicit IO bindings before OwnedSlots operations",
            Some("owned_slots_new"),
        ),
    ] {
        let p = Package::new(&format!("{declarations}{bad}"));
        let d = p.error();
        assert_eq!(d.code, code, "{bad}: {d}");
        assert!(d.message.starts_with(cause), "{bad}: {d}");
        match token {
            Some(token) => assert_eq!(primary_text(&d), token, "{bad}: {d}"),
            None => assert!(d.primary.is_none(), "tuple has no independent span: {d}"),
        }
        assert!(d.help.is_none());
        assert!(!d.related.is_empty(), "enclosing declaration: {d}");
        // A pure outer callee must not be blamed for an effect in its argument.
        if token == Some("pure")
            || token == Some("i32_add")
            || token == Some("arrayvl_new")
            || token == Some("owned_slots_new")
        {
            assert_eq!(d.related.len(), 1, "{d}");
        }
        p.accepts(&format!("{declarations}{good}"));
    }
}

#[test]
fn effect_diagnostic_uses_unicode_scalar_coordinates_and_retained_snapshot() {
    let bad = "// 猫\r\n#fn emit:(n:i32)->i32 #with IO {n}\r\n#entrypoint main;\r\n#fn main:() #with IO {\r\n\t/* 猫 */ #let n=emit 1i32;\r\n ()\r\n}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "EEFFECT001");
    assert_eq!(primary_text(&d), "emit");
    let span = d.primary.as_ref().unwrap().span;
    assert_eq!(span.start, bad.find("emit 1i32").unwrap());
    assert_eq!(span.end - span.start, 4);
    assert_eq!(
        d.sources
            .file(span.file)
            .unwrap()
            .source
            .display_position(span.start)
            .unwrap(),
        (5, 17)
    );
    assert_eq!(d.related.len(), 2);
    for related in &d.related {
        assert_eq!(d.sources.snippet(related.span).unwrap(), "IO");
    }
    let before = d.to_string();
    assert!(before.contains("\\u{732b}"));
    p.source("modified after checking");
    assert_eq!(d.to_string(), before);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), before);
    p.accepts(&bad.replace("#let n=", "#let n <- "));
}

#[test]
fn effect_cli_commands_preserve_stderr_status_and_existing_artifacts() {
    for bad in [
        "#fn emit:(n:i32)->i32 #with IO {n} #entrypoint main; #fn main:() #with IO {#let n=emit 1i32; ()}",
        "#fn emit:(n:i32)->i32 #with IO {n} #entrypoint main; #fn main:() {emit 1i32; ()}",
        "#fn device:(n:i32)->i32 #with PTX {n} #entrypoint main; #fn main:() {device 1i32; ()}",
    ] {
        let p = Package::new(bad);
        fs::write(p.0.join("neco-package.json"), r#"{"name":"diagnostics","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"]}"#).unwrap();
        let d = p.error();
        let rendered = d.to_string();
        for command in ["build", "run", "test"] {
            let output = Command::new(diagnostics_compiler())
                .args([command, p.0.to_str().unwrap()])
                .output()
                .unwrap();
            assert_eq!(output.status.code(), Some(1), "{command}: {output:?}");
            assert!(output.stdout.is_empty(), "{command}");
            assert_eq!(
                String::from_utf8(output.stderr).unwrap(),
                format!("{rendered}\n")
            );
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
        fs::write(&elf, b"old ELF").unwrap();
        fs::write(&map, b"old map").unwrap();
        assert_eq!(invoke().status.code(), Some(1));
        assert_eq!(fs::read(&elf).unwrap(), b"old ELF");
        assert_eq!(fs::read(&map).unwrap(), b"old map");
    }
}

#[test]
fn reexported_effect_contracts_point_to_the_original_dependency_snapshot() {
    for (body, good, code, caller_contract, callee_contract) in [
        (
            "#fn main:() #with IO {#let n=write 1i32; ()}",
            "#fn main:() #with IO {#let n <- write 1i32; ()}",
            "EEFFECT001",
            "IO",
            "IO",
        ),
        (
            "#fn main:() {write 1i32; ()}",
            "#fn main:() #with IO {#let n <- write 1i32; ()}",
            "EEFFECT002",
            "main",
            "IO",
        ),
        (
            "#fn main:() {device 1i32; ()}",
            "#fn main:() {1i32; ()}",
            "ETARGET001",
            "main",
            "PTX",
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
        let origin = "// 猫\r\n#pub #fn emit:(n:i32)->i32 #with IO {n}\r\n#pub #fn kernel:(n:i32)->i32 #with PTX {n}\r\n";
        fs::write(p.0.join("origin/lib.fe"), origin).unwrap();
        fs::write(
            p.0.join("facade/lib.fe"),
            "#pub #use origin::emit #as exported; #pub #use origin::kernel #as exported_kernel;",
        )
        .unwrap();
        let imports = "#use facade::exported #as write; #use facade::exported_kernel #as device; #entrypoint main;\n";
        let app = p.0.join("app/main.fe");
        fs::write(&app, format!("{imports}{body}")).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("structured diagnostic expected: {e}"),
        };
        assert!(!p.0.join("out").exists());
        assert_eq!(d.code, code, "{d}");
        assert_eq!(
            primary_text(&d),
            if code == "ETARGET001" {
                "device"
            } else {
                "write"
            }
        );
        assert_eq!(d.related.len(), 2, "{d}");
        let primary = d.primary.as_ref().unwrap().span;
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "app/main.fe"
        );
        let caller = d.related[0].span;
        let callee = d.related[1].span;
        assert_eq!(
            d.sources.file(caller.file).unwrap().logical_name,
            "app/main.fe"
        );
        assert_eq!(d.sources.snippet(caller).unwrap(), caller_contract);
        assert_eq!(
            d.sources.file(callee.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        assert_eq!(d.sources.snippet(callee).unwrap(), callee_contract);
        assert_eq!(d.sources.file(callee.file).unwrap().source.text(), origin);
        let rendered = d.to_string();
        fs::write(p.0.join("origin/lib.fe"), "changed dependency").unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::write(p.0.join("origin/lib.fe"), origin).unwrap();
        fs::write(&app, format!("{imports}{good}")).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
        assert!(fs::read(p.0.join("out")).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn effect_context_has_a_stable_renderer_snapshot() {
    let p = Package::new("#entrypoint main;\n#fn main:() {\n #let n <- 1i32;\n ()\n}");
    let d = p.error();
    assert_eq!(d.code, "EEFFECT002");
    assert_eq!(primary_text(&d), "1");
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "main");
    assert_eq!(
        d.to_string(),
        concat!(
            "error[EEFFECT002]: <- requires IO or PTX\n",
            "  --> diagnostics/src/main.fe:3:12 [bytes 43..44]\n",
            "     3 |  #let n <- 1i32;\n",
            "       |            ^ operation is unavailable in this function's effect context\n",
            "  ::: diagnostics/src/main.fe:2:5 [bytes 22..26]\n",
            "     2 | #fn main:() {\n",
            "       |     ^^^^ enclosing function contract declared here",
        )
    );
    p.accepts("#entrypoint main; #fn main:() {#let n=1i32; ()}");
}

#[test]
fn effect_stock_rejections_keep_reviewed_expectations() {
    let root =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/effect-validation");
    let table = include_str!("../../src/lowering/source_ssa/stock_expectations.tsv");
    let p = Package::new("");
    for stem in [
        "effectful-array-helper-equals",
        "effectful-call-equals",
        "effectful-reference-helper-equals",
        "unknown-function-effect",
    ] {
        // The output basename selects exactly one of the existing stock binaries.
        let output = p.0.join(stem);
        let error = compile_path_to_elf(&root, &output).unwrap_err();
        assert!(!output.exists());
        if stem != "unknown-function-effect" {
            let Error::Diagnostic(d) = &error else {
                panic!("{stem}: {error}")
            };
            assert_eq!(d.code, "EEFFECT001");
            assert!(d.message.starts_with("IO expression must be bound with <-"));
            assert_eq!(d.related.len(), 2, "{d}");
            for label in &d.related {
                assert_eq!(d.sources.snippet(label.span).unwrap(), "IO");
            }
        }
        let encoded = error
            .to_string()
            .replace('\\', "\\\\")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
            .replace('\t', "\\t");
        let key = format!("effect-validation::src/{stem}.fe\treject\t");
        let expected = table.lines().find(|line| line.starts_with(&key)).unwrap();
        assert_eq!(format!("{key}{encoded}"), expected, "{stem}");
    }
}

#[test]
fn effect_inside_an_implementation_keeps_its_declaring_module() {
    let main = "#mod helper; #entrypoint main; #fn main:() {()}";
    let helper = "// 猫\r\n#pub #trait IdentityIO:(t:Type[0])->Type[0] {identity:t -> t #with IO,}\r\n#type Value:Type[0] {value:Value,}\r\n#impl IdentityIO Value {#fn identity:(x:Value)->Value #with IO {#let n=IO::argc (); x}}\r\n";
    let p = Package::new(main);
    let path = p.0.join("src/helper.fe");
    fs::write(&path, helper).unwrap();
    let d = p.error();
    assert_eq!(d.code, "EEFFECT001");
    assert_eq!(primary_text(&d), "IO::argc");
    assert_eq!(d.related.len(), 1, "{d}");
    let contract = d.related[0].span;
    assert_eq!(
        d.sources.file(contract.file).unwrap().logical_name,
        "diagnostics/src/helper.fe"
    );
    assert_eq!(d.sources.snippet(contract).unwrap(), "IO");
    // The implementation contract, not the trait declaration with the same effect.
    assert_eq!(contract.start, helper.rfind("IO {").unwrap());
    let snapshot = d.to_string();
    fs::remove_file(&path).unwrap();
    assert_eq!(d.to_string(), snapshot);
    fs::write(&path, helper.replace("#let n=", "#let n <- ")).unwrap();
    p.accepts(main);
}
