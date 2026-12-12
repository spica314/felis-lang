use super::*;

#[test]
fn owner_reuse_labels_definition_first_consumption_and_reuse() {
    let bad = "#entrypoint main;\n#fn main : () {\n #let a = arrayvl_new i32 1i32;\n array_free a;\n array_free a;\n ()\n}";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "EOWN001");
    assert_eq!(primary_text(&d), "a");
    let positions: Vec<_> = d
        .related
        .iter()
        .map(|l| {
            (
                &l.message,
                d.sources
                    .file(l.span.file)
                    .unwrap()
                    .source
                    .display_position(l.span.start)
                    .unwrap()
                    .0,
            )
        })
        .collect();
    assert_eq!(
        positions,
        vec![
            (&"owner defined here".to_string(), 3),
            (&"owner first consumed here".to_string(), 4)
        ]
    );
    assert_eq!(
        d.sources
            .file(d.primary.as_ref().unwrap().span.file)
            .unwrap()
            .source
            .display_position(d.primary.as_ref().unwrap().span.start)
            .unwrap()
            .0,
        5
    );
    assert!(
        d.notes
            .iter()
            .any(|n| n.contains("binding#") && n.contains("Move at"))
    );
    assert!(d.help.is_none()); // Never advise copying/freeing a consumed owner.
    p.accepts(&bad.replacen(" array_free a;\n array_free a;", " array_free a;", 1));
}

fn ownership_cases() -> Vec<(&'static str, &'static str, &'static str, &'static str)> {
    vec![
        (
            "local exit",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; () }",
        ),
        (
            "parameter exit",
            "EOWN002",
            "#fn unused : (a : ArrayVL i32) -> () { () } #entrypoint main; #fn main : () { () }",
            "#fn unused : (a : ArrayVL i32) -> () { array_free a; () } #entrypoint main; #fn main : () { () }",
        ),
        (
            "shadow",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #let a = arrayvl_new i32 2i32; array_free a; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; #let a = arrayvl_new i32 2i32; array_free a; () }",
        ),
        (
            "decomposed owner",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let pair = (arrayvl_new i32 1i32, arrayvl_new i32 2i32); #let (left, right) = pair; array_free left; () }",
            "#entrypoint main; #fn main : () { #let pair = (arrayvl_new i32 1i32, arrayvl_new i32 2i32); #let (left, right) = pair; array_free left; array_free right; () }",
        ),
        (
            "explicit return",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #return (); }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; #return (); }",
        ),
        (
            "break loses state",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { #break (); }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #let b = #loop (state : ArrayVL i32 = a) { #break state; }; array_free b; () }",
        ),
        (
            "continue loses local",
            "EOWN002",
            "#entrypoint main; #fn main : () { #loop (i : i32 = 0i32) { #let a = arrayvl_new i32 1i32; #continue i; }; () }",
            "#entrypoint main; #fn main : () { #loop (i : i32 = 0i32) { #let a = arrayvl_new i32 1i32; array_free a; #break (); }; () }",
        ),
        (
            "loop fallthrough loses state",
            "EOWN002",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { () }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { array_free state; #break (); }; () }",
        ),
        (
            "then consumes",
            "EOWN003",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if false { array_free a; } #else { (); }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if false { array_free a; } #else { array_free a; }; () }",
        ),
        (
            "else consumes",
            "EOWN003",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if true { (); } #else { array_free a; }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if true { array_free a; } #else { array_free a; }; () }",
        ),
        (
            "implicit else",
            "EOWN003",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if true { array_free a; }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if true { array_free a; } #else { array_free a; }; () }",
        ),
        (
            "constructor arms",
            "EOWN003",
            "#type Choice : Type[0] { first : Choice, second : Choice, } #entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #match Choice::first { Choice::first => { array_free a; () }, Choice::second => (), }; () }",
            "#type Choice : Type[0] { first : Choice, second : Choice, } #entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #match Choice::first { Choice::first => { array_free a; () }, Choice::second => { array_free a; () }, }; () }",
        ),
        (
            "loop state branches",
            "EOWN003",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { #if true { array_free state; } #else { (); }; #break (); }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { #if true { array_free state; } #else { array_free state; }; #break (); }; () }",
        ),
        (
            "loop capture",
            "EOWN004",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop { array_free a; #break (); }; () }",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { array_free state; #break (); }; () }",
        ),
    ]
}

#[test]
fn unconsumed_branch_and_loop_diagnostics_keep_refusals_witnesses_and_repairs() {
    for (name, code, bad, good) in ownership_cases() {
        let p = Package::new(bad);
        let d = p.error();
        assert_eq!(d.code, code, "{name}: {d}");
        assert!(d.primary.is_some(), "{name}: {d}");
        assert!(!d.related.is_empty(), "{name}: {d}");
        assert!(d.help.is_none(), "{name}: {d}");
        assert!(
            d.notes
                .iter()
                .any(|n| n.contains("subject diagnostics::") && n.contains("binding#")),
            "{name}: {d}"
        );
        if code == "EOWN003" {
            assert!(
                d.notes[0].contains("first branch:") && d.notes[0].contains("other branch:"),
                "{name}: {d}"
            );
            assert!(
                d.related
                    .iter()
                    .any(|l| l.message == "owner consumed on this branch"),
                "{name}: {d}"
            );
        }
        if name == "implicit else" {
            assert!(
                !d.related
                    .iter()
                    .any(|l| l.message.starts_with("other branch:")),
                "implicit else has no observed block: {d}"
            );
        }
        if name == "break loses state" || name == "loop state branches" {
            let origin = &d.related[0];
            assert_eq!(origin.message, "loop state owner declared here");
            assert_eq!(d.sources.snippet(origin.span).unwrap(), "state");
        }
        // CLI failure must retain both old outputs and publish neither new one.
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
        let first = invoke();
        assert_eq!(first.status.code(), Some(1), "{name}");
        assert!(first.stdout.is_empty(), "{name}");
        assert_eq!(
            String::from_utf8(first.stderr).unwrap(),
            format!("{d}\n"),
            "{name}"
        );
        assert!(!elf.exists() && !map.exists(), "{name}");
        fs::write(&elf, b"old ELF").unwrap();
        fs::write(&map, b"old map").unwrap();
        assert_eq!(invoke().status.code(), Some(1), "{name}");
        assert_eq!(fs::read(&elf).unwrap(), b"old ELF", "{name}");
        assert_eq!(fs::read(&map).unwrap(), b"old map", "{name}");
        p.accepts(good);
    }
}

#[test]
fn live_owner_exit_keeps_unicode_crlf_snapshot_and_cli_contract() {
    let bad = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t#let a = arrayvl_new i32 1i32;\r\n\t()\r\n}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "EOWN002");
    let exit = d.primary.as_ref().unwrap().span;
    let file = d.sources.file(exit.file).unwrap();
    assert_eq!(file.logical_name, "diagnostics/src/main.fe");
    assert_eq!(file.source.text(), bad);
    assert_eq!(file.source.display_position(exit.start).unwrap(), (6, 2));
    let end = bad.rfind('}').unwrap() + 1;
    assert_eq!((exit.start, exit.end), (end, end));
    assert_eq!(d.related.len(), 1);
    let definition = &d.related[0];
    assert_eq!(definition.message, "owner defined here");
    assert_eq!(d.sources.snippet(definition.span).unwrap(), "a");
    assert_eq!(
        file.source.display_position(definition.span.start).unwrap(),
        (4, 7)
    );
    assert_eq!(definition.span.start, bad.find("a =").unwrap());
    let rendered = d.to_string();
    assert!(!rendered.contains('\r'));
    for command in ["build", "run", "test"] {
        // `test` compiles selected test entrypoints; check-proofs checks
        // theorem bodies rather than running this source-checker pipeline.
        if command == "test" {
            fs::write(
                p.0.join("neco-package.json"),
                r#"{"name":"diagnostics","felis-test-entrypoints":["src/main.fe"]}"#,
            )
            .unwrap();
        }
        let output = Command::new(diagnostics_compiler())
            .args([command, p.0.to_str().unwrap()])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{command}");
        assert!(output.stdout.is_empty(), "{command}");
        assert_eq!(
            String::from_utf8(output.stderr).unwrap(),
            format!("{rendered}\n"),
            "{command}"
        );
    }
    fs::write(
        p.0.join("neco-package.json"),
        r#"{"name":"diagnostics","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    p.source("changed after ownership failure");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(&bad.replace("\t()", "\tarray_free a;\r\n\t()"));
    assert_eq!(
        rendered,
        concat!(
            "error[EOWN002]: ownership: `a` is unconsumed at exit\n",
            "  --> diagnostics/src/main.fe:6:2 [bytes 83..83]\n",
            "     6 | }\n",
            "       |  ^ here\n",
            "  ::: diagnostics/src/main.fe:4:7 [bytes 50..51]\n",
            "     4 |     #let a = arrayvl_new i32 1i32;\n",
            "       |          ^ owner defined here\n",
            "  = note: subject diagnostics::main binding#0 `a`: live\n",
            "            exit: live owner must be consumed or transferred at diagnostics/src/main.fe:6:2 [bytes 83..83]\n",
            "              Definition at diagnostics/src/main.fe:4:7 [bytes 50..51] (binding#0)",
        )
    );
}

#[test]
fn branch_and_capture_labels_use_observed_source_regions() {
    let bad = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t#let a = arrayvl_new i32 1i32;\r\n\t#if false { array_free a; } #else { (); };\r\n\t()\r\n}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "EOWN003");
    assert_eq!(
        primary_text(&d),
        "#if false { array_free a; } #else { (); }"
    );
    let primary = d.primary.as_ref().unwrap().span;
    let file = d.sources.file(primary.file).unwrap();
    assert_eq!(file.source.display_position(primary.start).unwrap(), (5, 2));
    let regions: Vec<_> = d
        .related
        .iter()
        .map(|l| (l.message.as_str(), d.sources.snippet(l.span).unwrap()))
        .collect();
    assert_eq!(
        regions,
        vec![
            ("owner defined here", "a"),
            ("first branch: owner moved", "{ array_free a; }"),
            ("owner consumed on this branch", "a"),
            ("other branch: owner live", "{ (); }"),
        ]
    );
    let consumed = &d.related[2];
    assert_eq!(
        consumed.span.start,
        bad.find("array_free a").unwrap() + "array_free ".len()
    );
    let before = d.to_string();
    p.source("changed");
    assert_eq!(d.to_string(), before);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), before);
    p.accepts(&bad.replace("#else { (); }", "#else { array_free a; }"));

    let bad = "#entrypoint main;\n#fn main : () {\n #let a = arrayvl_new i32 1i32;\n #loop { array_free a; #break (); };\n ()\n}";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(d.code, "EOWN004");
    assert_eq!(primary_text(&d), "a");
    assert_eq!(
        d.primary.as_ref().unwrap().span.start,
        bad.find("array_free a").unwrap() + "array_free ".len()
    );
    assert_eq!(d.related.len(), 2);
    assert_eq!(d.related[1].message, "loop requires explicit owner state");
    assert_eq!(
        d.sources.snippet(d.related[1].span).unwrap(),
        "#loop { array_free a; #break (); }"
    );
    assert!(d.notes[0].contains("loop header: owner not passed as state"));
    assert!(d.help.is_none());
}

#[test]
fn discarded_owners_use_readable_types_and_only_available_operand_spans() {
    for (name, bad, token, good) in [
        (
            "expression",
            "#entrypoint main; #fn main : () { arrayvl_new i32 1i32; () }",
            Some("arrayvl_new"),
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; () }",
        ),
        (
            "wildcard",
            "#entrypoint main; #fn main : () { #let _ = arrayvl_new i32 1i32; () }",
            None,
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; () }",
        ),
        (
            "tuple wildcard",
            "#entrypoint main; #fn main : () { #let (_, b) = (arrayvl_new i32 1i32, 2i32); () }",
            None,
            "#entrypoint main; #fn main : () { #let (a, b) = (arrayvl_new i32 1i32, 2i32); array_free a; () }",
        ),
        (
            "match wildcard",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #match a { _ => (), }; () }",
            None,
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #match a { b => { array_free b; () }, }; () }",
        ),
        (
            "projection drops field",
            "#struct S : Type[0] { owned : ArrayVL i32, value : i32, } #entrypoint main; #fn main : () { #let s = S { owned = arrayvl_new i32 1i32, value = 2i32 }; #let x = s.value; () }",
            None,
            "#struct S : Type[0] { owned : ArrayVL i32, value : i32, } #entrypoint main; #fn main : () { #let s = S { owned = arrayvl_new i32 1i32, value = 2i32 }; #let S { owned = a, value = x } = s; array_free a; () }",
        ),
        (
            "branch result",
            "#entrypoint main; #fn main : () { #if true { arrayvl_new i32 1i32 } #else { arrayvl_new i32 2i32 }; () }",
            Some("#if true { arrayvl_new i32 1i32 } #else { arrayvl_new i32 2i32 }"),
            "#entrypoint main; #fn main : () { #let a = #if true { arrayvl_new i32 1i32 } #else { arrayvl_new i32 2i32 }; array_free a; () }",
        ),
        (
            "loop result",
            "#entrypoint main; #fn main : () { #loop { #break (arrayvl_new i32 1i32); }; () }",
            Some("#loop { #break (arrayvl_new i32 1i32); }"),
            "#entrypoint main; #fn main : () { #let a = #loop { #break (arrayvl_new i32 1i32); }; array_free a; () }",
        ),
    ] {
        let p = Package::new(bad);
        let d = p.error();
        assert_eq!(d.code, "EOWN005", "{name}: {d}");
        assert!(
            d.message.contains("unconsumed owned value (ArrayVL i32)"),
            "{name}: {d}"
        );
        assert_eq!(
            d.primary
                .as_ref()
                .map(|l| d.sources.snippet(l.span).unwrap()),
            token,
            "{name}: {d}"
        );
        assert!(
            d.related.is_empty() && d.notes.is_empty() && d.help.is_none(),
            "{name}: {d}"
        );
        if token.is_none() {
            assert!(
                d.to_string().contains("--> position unavailable"),
                "{name}: {d}"
            );
        }
        let output = Command::new(diagnostics_compiler())
            .args([
                "build",
                p.0.to_str().unwrap(),
                "-o",
                p.0.join("out").to_str().unwrap(),
            ])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{name}");
        assert!(output.stdout.is_empty());
        assert_eq!(String::from_utf8(output.stderr).unwrap(), format!("{d}\n"));
        assert!(!p.0.join("out").exists());
        fs::write(p.0.join("out"), b"old ELF").unwrap();
        assert!(compile_path_to_elf(&p.0, &p.0.join("out")).is_err());
        assert_eq!(fs::read(p.0.join("out")).unwrap(), b"old ELF");
        fs::remove_file(p.0.join("out")).unwrap();
        p.accepts(good);
    }
}

#[test]
fn state_transfer_and_rebinding_do_not_label_prior_owner_generations() {
    for (bad, origin_token, origin_label) in [
        (
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { array_free state; array_free state; #break (); }; () }",
            "state",
            "loop state owner declared here",
        ),
        (
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; #let a = arrayvl_new i32 2i32; array_free a; array_free a; () }",
            "a",
            "owner defined here",
        ),
    ] {
        let p = Package::new(bad);
        let d = p.error();
        assert_eq!(d.code, "EOWN001");
        assert_eq!(primary_text(&d), origin_token);
        assert_eq!(d.related.len(), 2);
        assert_eq!(d.related[0].message, origin_label);
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), origin_token);
        assert_eq!(d.related[1].message, "owner first consumed here");
        let current_definition = if origin_token == "state" {
            bad.find("state :").unwrap()
        } else {
            bad.find("#let a = arrayvl_new i32 2i32").unwrap() + "#let ".len()
        };
        assert_eq!(d.related[0].span.start, current_definition);
        assert!(d.related[1].span.start > current_definition);
        assert!(d.notes[0].contains(if origin_token == "state" {
            "StateTransfer at"
        } else {
            "Rebind at"
        }));
    }
}

#[test]
fn unconsumed_parameter_in_another_module_keeps_its_own_snapshot() {
    let main = "#mod helper; #entrypoint main; #fn main : () { () }";
    let p = Package::new(main);
    let helper = "// 猫\r\n#fn unused : (owner : ArrayVL i32) -> () {\r\n\t()\r\n}\r\n";
    fs::write(p.0.join("src/helper.fe"), helper).unwrap();
    let d = p.error();
    assert_eq!(d.code, "EOWN002");
    let exit = d.primary.as_ref().unwrap().span;
    let file = d.sources.file(exit.file).unwrap();
    assert_eq!(file.logical_name, "diagnostics/src/helper.fe");
    assert_eq!(file.source.text(), helper);
    assert_eq!(file.source.display_position(exit.start).unwrap(), (4, 2));
    assert_eq!(d.related.len(), 1);
    assert_eq!(d.related[0].message, "owner parameter declared here");
    assert_eq!(d.related[0].span.file, exit.file);
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "owner");
    assert_eq!(d.related[0].span.start, helper.find("owner :").unwrap());
    assert_eq!(
        file.source
            .display_position(d.related[0].span.start)
            .unwrap(),
        (2, 15)
    );
    assert!(d.notes[0].contains("diagnostics::helper::unused"));
    let rendered = d.to_string();
    fs::remove_file(p.0.join("src/helper.fe")).unwrap();
    p.source("changed after failure");
    assert_eq!(d.to_string(), rendered);
    fs::write(
        p.0.join("src/helper.fe"),
        helper.replace("\t()", "\tarray_free owner;\r\n\t()"),
    )
    .unwrap();
    p.accepts(main);
}
