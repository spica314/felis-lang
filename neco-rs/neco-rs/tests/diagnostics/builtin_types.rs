use super::*;

const BUILTIN_ANNOTATION_PRELUDE: &str = "#bind_builtin \"i32\" #as i32; #bind_builtin \"bool\" #as bool; #bind_builtin \"Rc\" #as Rc; #bind_builtin \"LeakBox\" #as LeakBox; #bind_builtin \"OwnedSlots\" #as OwnedSlots; #bind_builtin \"Array\" #as Array; #bind_builtin \"ArrayVL\" #as ArrayVL; #bind_builtin \"ArrayVLPTX\" #as ArrayVLPTX; #bind_builtin \"DeviceView\" #as DeviceView; #bind_builtin \"SharedView\" #as SharedView; #bind_builtin \"FileDescriptor\" #as FileDescriptor; #entrypoint main; #fn main:() {()}\n";

#[test]
fn builtin_annotations_keep_kind_count_and_element_refusals_and_compile_repairs() {
    for (bad, good, token, cause, expected, actual) in [
        (
            "Rc",
            "Rc i32",
            "Rc",
            "Rc requires one concrete payload type",
            "1 concrete payload type",
            Some("0 type arguments"),
        ),
        (
            "Rc i32 i32",
            "Rc i32",
            "Rc",
            "Rc requires one concrete payload type",
            "1 concrete payload type",
            Some("2 type arguments"),
        ),
        (
            "Rc Type[0]",
            "Rc i32",
            "Type",
            "Rc payload requires Type[0] kind",
            "Type[0]",
            Some("Type[1]"),
        ),
        (
            "Rc Type[1]",
            "Rc i32",
            "Type",
            "Rc payload requires Type[0] kind",
            "Type[0]",
            Some("Type[2]"),
        ),
        (
            "LeakBox",
            "LeakBox i32",
            "LeakBox",
            "LeakBox requires one concrete CPU payload type",
            "1 concrete CPU payload type",
            Some("0 type arguments on CPU"),
        ),
        (
            "LeakBox i32 i32",
            "LeakBox i32",
            "LeakBox",
            "LeakBox requires one concrete CPU payload type",
            "1 concrete CPU payload type",
            Some("2 type arguments on CPU"),
        ),
        (
            "LeakBox Type[0]",
            "LeakBox i32",
            "Type",
            "LeakBox payload requires Type[0] kind",
            "Type[0]",
            Some("Type[1]"),
        ),
        (
            "OwnedSlots",
            "OwnedSlots i32",
            "OwnedSlots",
            "OwnedSlots requires one CPU element type",
            "1 CPU element type",
            Some("0 type arguments on CPU"),
        ),
        (
            "OwnedSlots i32 i32",
            "OwnedSlots i32",
            "OwnedSlots",
            "OwnedSlots requires one CPU element type",
            "1 CPU element type",
            Some("2 type arguments on CPU"),
        ),
        (
            "OwnedSlots Type[0]",
            "OwnedSlots i32",
            "Type",
            "OwnedSlots element requires Type[0] kind",
            "Type[0]",
            Some("Type[1]"),
        ),
        (
            "ArrayVLPTX bool",
            "ArrayVLPTX i32",
            "ArrayVLPTX",
            "device element must be i32/i64/u32/u64/f32/u8",
            "one i32/i64/u32/u64/f32/u8 element type",
            Some("(ArrayVLPTX bool)"),
        ),
        (
            "ArrayVLPTX",
            "ArrayVLPTX i32",
            "ArrayVLPTX",
            "device element must be i32/i64/u32/u64/f32/u8",
            "one i32/i64/u32/u64/f32/u8 element type",
            Some("ArrayVLPTX"),
        ),
        (
            "ArrayVL bool",
            "ArrayVL i32",
            "bool",
            "unsupported array element type",
            "i32/i64/u32/u64/f32/u8, CPU Rc/LeakBox, or a scalar type parameter",
            Some("bool"),
        ),
        (
            "Array bool 2i32",
            "Array i32 2i32",
            "bool",
            "unsupported array element type",
            "i32/i64/u32/u64/f32/u8, CPU Rc/LeakBox, or a scalar type parameter",
            Some("bool"),
        ),
        (
            "ArrayVL Type[0]",
            "ArrayVL i32",
            "Type",
            "unsupported array element type",
            "i32/i64/u32/u64/f32/u8, CPU Rc/LeakBox, or a scalar type parameter",
            Some("Type[0]"),
        ),
        (
            "Rc (Rc Type[0])",
            "Rc (Rc i32)",
            "Type",
            "Rc payload requires Type[0] kind",
            "Type[0]",
            Some("Type[1]"),
        ),
        (
            "OwnedSlots (ArrayVL bool)",
            "OwnedSlots (ArrayVL i32)",
            "bool",
            "unsupported array element type",
            "i32/i64/u32/u64/f32/u8, CPU Rc/LeakBox, or a scalar type parameter",
            Some("bool"),
        ),
        (
            "ArrayVL (Rc Type[0])",
            "ArrayVL (Rc i32)",
            "Type",
            "Rc payload requires Type[0] kind",
            "Type[0]",
            Some("Type[1]"),
        ),
    ] {
        for result_only in [false, true] {
            let function = |ty: &str| {
                if result_only {
                    format!("#fn unused:{ty} {{#loop {{#continue;}}}}")
                } else {
                    format!("#fn unused:(x:{ty})->{ty} {{x}}")
                }
            };
            let p = Package::new(&format!("{BUILTIN_ANNOTATION_PRELUDE}{}", function(bad)));
            let d = p.error();
            assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
            assert!(d.message.contains(cause), "{bad}: {d}");
            assert_eq!(primary_text(&d), token, "{bad}: {d}");
            assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
            assert_eq!(d.actual.as_deref(), actual, "{bad}: {d}");
            assert_eq!(d.related.len(), 1, "{bad}: {d}");
            assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "unused");
            assert!(d.help.is_none());
            p.accepts(&format!("{BUILTIN_ANNOTATION_PRELUDE}{}", function(good)));
        }
    }
}

#[test]
fn builtin_annotation_target_checks_keep_the_first_rule_and_compile_repairs() {
    for (bad, effect, good, repaired_effect, cause, expected, actual) in [
        (
            "SharedView bool",
            "",
            "SharedView i32",
            " #with PTX",
            "SharedView supports only i32/f32 elements",
            "SharedView i32 or SharedView f32",
            "(SharedView bool)",
        ),
        (
            "SharedView i32",
            "",
            "SharedView i32",
            " #with PTX",
            "device owner/view cannot cross the host/PTX boundary",
            "PTX target for device views",
            "CPU target",
        ),
        (
            "DeviceView bool",
            "",
            "DeviceView i32",
            " #with PTX",
            "device owner/view cannot cross the host/PTX boundary",
            "PTX target for device views",
            "CPU target",
        ),
        (
            "DeviceView bool",
            " #with PTX",
            "DeviceView i32",
            " #with PTX",
            "device element must be i32/i64/u32/u64/f32/u8",
            "one i32/i64/u32/u64/f32/u8 element type",
            "(DeviceView bool)",
        ),
        (
            "DeviceView",
            " #with PTX",
            "DeviceView i32",
            " #with PTX",
            "device element must be i32/i64/u32/u64/f32/u8",
            "one i32/i64/u32/u64/f32/u8 element type",
            "DeviceView",
        ),
        (
            "SharedView",
            " #with PTX",
            "SharedView i32",
            " #with PTX",
            "SharedView supports only i32/f32 elements",
            "SharedView i32 or SharedView f32",
            "SharedView",
        ),
        (
            "ArrayVLPTX bool",
            " #with PTX",
            "ArrayVLPTX i32",
            "",
            "device owner/view cannot cross the host/PTX boundary",
            "CPU target for device owners",
            "PTX target",
        ),
        (
            "LeakBox i32",
            " #with PTX",
            "LeakBox i32",
            "",
            "LeakBox requires one concrete CPU payload type",
            "1 concrete CPU payload type",
            "1 type arguments on PTX",
        ),
        (
            "OwnedSlots i32",
            " #with PTX",
            "OwnedSlots i32",
            "",
            "OwnedSlots requires one CPU element type",
            "1 CPU element type",
            "1 type arguments on PTX",
        ),
        (
            "FileDescriptor",
            " #with PTX",
            "i32",
            " #with PTX",
            "file descriptors are CPU-only and unavailable in PTX",
            "CPU target for file descriptors",
            "PTX target",
        ),
        // Payload kind is checked before count/target for these three handles.
        (
            "Rc i32 Type[0]",
            "",
            "Rc i32",
            "",
            "Rc payload requires Type[0] kind",
            "Type[0]",
            "Type[1]",
        ),
        (
            "LeakBox i32 Type[0]",
            " #with PTX",
            "LeakBox i32",
            "",
            "LeakBox payload requires Type[0] kind",
            "Type[0]",
            "Type[1]",
        ),
        (
            "OwnedSlots i32 Type[0]",
            " #with PTX",
            "OwnedSlots i32",
            "",
            "OwnedSlots element requires Type[0] kind",
            "Type[0]",
            "Type[1]",
        ),
    ] {
        let function = |ty: &str, effect: &str| format!("#fn unused:(x:{ty})->{ty}{effect} {{x}}");
        let p = Package::new(&format!(
            "{BUILTIN_ANNOTATION_PRELUDE}{}",
            function(bad, effect)
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}{effect}: {d}");
        assert!(d.message.contains(cause), "{bad}{effect}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{d}");
        assert_eq!(d.actual.as_deref(), Some(actual), "{d}");
        assert_eq!(
            primary_text(&d),
            if cause.contains("requires Type[0]") {
                "Type"
            } else {
                bad.split_whitespace().next().unwrap()
            },
            "{d}"
        );
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(
            d.sources.snippet(d.related[0].span).unwrap(),
            if effect.is_empty() { "unused" } else { "PTX" }
        );
        p.accepts(&format!(
            "{BUILTIN_ANNOTATION_PRELUDE}{}",
            function(good, repaired_effect)
        ));
    }
}

#[test]
fn builtin_annotation_without_a_child_span_reports_position_unavailable() {
    let p = Package::new(&format!(
        "{BUILTIN_ANNOTATION_PRELUDE}#fn unused:(x:ArrayVL ())->() {{()}}"
    ));
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert!(d.message.contains("unsupported array element type"));
    assert!(d.primary.is_none(), "{d}");
    assert_eq!(d.actual.as_deref(), Some("()"));
    assert_eq!(d.related.len(), 1);
    assert!(d.to_string().contains("position unavailable"));
    p.accepts(&format!(
        "{BUILTIN_ANNOTATION_PRELUDE}#fn unused:(x:ArrayVL i32)->ArrayVL i32 {{x}}"
    ));
}

#[test]
fn builtin_type_parse_failures_keep_level_length_arity_order_and_compile_repairs() {
    for (bad, good, token, cause, expected) in [
        (
            "Type i32",
            "Type[0]",
            "Type",
            "Type requires one nonnegative universe level",
            "one nonnegative universe level",
        ),
        (
            "Type 0 1",
            "Type[0]",
            "Type",
            "Type requires one nonnegative universe level",
            "one nonnegative universe level",
        ),
        (
            "Type -1",
            "Type[0]",
            "-1",
            "invalid Type universe level",
            "universe level representable as u64",
        ),
        (
            "Type 18446744073709551616",
            "Type[0]",
            "18446744073709551616",
            "invalid Type universe level",
            "universe level representable as u64",
        ),
        (
            "Type 18446744073709551615",
            "Type[0]",
            "18446744073709551615",
            "Type universe successor overflow",
            "universe level with representable successor",
        ),
        (
            "Array i32",
            "Array i32 2i32",
            "Array",
            "array type arity",
            "2 arguments (element type, length)",
        ),
        (
            "Array i32 2i32 3i32",
            "Array i32 2i32",
            "Array",
            "array type arity",
            "2 arguments (element type, length)",
        ),
        (
            "ArrayVL i32 i32",
            "ArrayVL i32",
            "ArrayVL",
            "array type arity",
            "1 argument (element type)",
        ),
        (
            "Array i32 -1i32",
            "Array i32 2i32",
            "-1",
            "fixed length must be a nonnegative i32 constant",
            "nonnegative i32 constant length",
        ),
        (
            "Array i32 2",
            "Array i32 2i32",
            "2",
            "literal requires i32 suffix",
            "nonnegative i32 constant length",
        ),
        (
            "Array i32 2147483648i32",
            "Array i32 2i32",
            "2147483648",
            "could not be parsed as i32",
            "nonnegative i32 constant length",
        ),
        (
            "Array i32 i32",
            "Array i32 2i32",
            "i32",
            "expected numeric literal",
            "nonnegative i32 constant length",
        ),
        (
            "OwnedSlots (Array i32 -1i32)",
            "OwnedSlots (Array i32 2i32)",
            "-1",
            "fixed length must be a nonnegative i32 constant",
            "nonnegative i32 constant length",
        ),
        // Length is checked before element parsing; normalized numeric suffixes
        // must not shift the diagnostic onto the first element's suffix.
        (
            "Array 1 i32 -2i32",
            "Array i32 2i32",
            "-2",
            "fixed length must be a nonnegative i32 constant",
            "nonnegative i32 constant length",
        ),
    ] {
        // Result-only permits a Type[0] repair without supplying static evidence.
        let function = |ty: &str| format!("#fn unused:{ty} {{#loop {{#continue;}}}}");
        let p = Package::new(&format!("{BUILTIN_ANNOTATION_PRELUDE}{}", function(bad)));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(primary_text(&d), token, "{bad}: {d}");
        assert_eq!(d.expected.as_deref(), Some(expected), "{bad}: {d}");
        assert!(d.actual.is_none(), "no evaluated value invented: {d}");
        assert_eq!(d.related.len(), 1, "{d}");
        p.accepts(&format!("{BUILTIN_ANNOTATION_PRELUDE}{}", function(good)));
    }
}

#[test]
fn closed_alias_builtin_parse_failures_keep_use_and_declaration_labels() {
    for (bad, good, token, cause) in [
        (
            "Type i32",
            "Type[0]",
            "Type",
            "Type requires one nonnegative universe level",
        ),
        ("Type -1", "Type[0]", "-1", "invalid Type universe level"),
        (
            "Type 18446744073709551615",
            "Type[0]",
            "18446744073709551615",
            "Type universe successor overflow",
        ),
        ("Array i32", "Array i32 2i32", "Array", "array type arity"),
        (
            "ArrayVL i32 i32",
            "ArrayVL i32",
            "ArrayVL",
            "array type arity",
        ),
        (
            "Array i32 -1i32",
            "Array i32 2i32",
            "-1",
            "fixed length must be a nonnegative i32 constant",
        ),
        (
            "Array i32 2",
            "Array i32 2i32",
            "2",
            "literal requires i32 suffix",
        ),
        (
            "OwnedSlots (Array i32 -1i32)",
            "OwnedSlots (Array i32 2i32)",
            "-1",
            "fixed length must be a nonnegative i32 constant",
        ),
    ] {
        let p = Package::new(&format!(
            "{BUILTIN_ANNOTATION_PRELUDE}#type_alias Bad={bad};"
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{bad}: {d}");
        assert!(d.message.contains(cause), "{bad}: {d}");
        assert_eq!(primary_text(&d), token, "{bad}: {d}");
        assert!(d.expected.is_some() && d.actual.is_none(), "{d}");
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "Bad");
        assert_eq!(d.related[0].message, "closed alias declared here");
        p.accepts(&format!(
            "{BUILTIN_ANNOTATION_PRELUDE}#type_alias Bad={good};"
        ));
    }
}

#[test]
fn builtin_annotation_renderer_retains_unicode_tab_crlf_and_snapshot() {
    let bad = "// 猫\r\n#bind_builtin \"Rc\" #as Rc;\r\n#entrypoint main;\r\n\t/* 猫 */ #fn unused:(x:Rc Type[0])->() {()}\r\n#fn main:() {()}\r\n";
    let p = Package::new(bad);
    let d = p.error();
    assert_eq!(primary_text(&d), "Type");
    let primary = d.primary.as_ref().unwrap().span;
    assert_eq!(primary.start, bad.rfind("Type[0]").unwrap());
    assert_eq!(
        d.sources
            .file(primary.file)
            .unwrap()
            .source
            .display_position(primary.start)
            .unwrap(),
        (4, 27)
    );
    let rendered = d.to_string();
    assert_eq!(
        rendered,
        r#"error[ETYPE002]: ownership: Rc payload requires Type[0] kind
  --> diagnostics/src/main.fe:4:27 [bytes 83..87]
     4 | ... \u{732b} */ #fn unused:(x:Rc Type[0])->() {()}
       |                                  ^^^^ builtin type annotation rejected here
  ::: diagnostics/src/main.fe:4:14 [bytes 70..76]
     4 |     /* \u{732b} */ #fn unused:(x:Rc Type[0])->() {()}
       |                        ^^^^^^ enclosing function contract declared here
  = expected: Type[0]
  = actual: Type[1]"#
    );
    p.source("changed source");
    assert_eq!(d.to_string(), rendered);
    fs::remove_file(p.0.join("src/main.fe")).unwrap();
    assert_eq!(d.to_string(), rendered);
    p.accepts(
        &bad.replace(
            "#entrypoint main;",
            "#bind_builtin \"i32\" #as i32; #entrypoint main;",
        )
        .replace("Rc Type[0])->() {()}", "Rc i32)->Rc i32 {x}"),
    );
}

#[test]
fn builtin_type_parse_cli_failures_preserve_status_and_fresh_or_existing_artifacts() {
    for declaration in [
        "#fn unused:(x:Rc Type[0])->() {()}",
        "#fn unused:(x:ArrayVL bool)->() {()}",
        "#fn unused:(x:DeviceView i32)->() {()}",
        "#fn unused:Array i32 -1i32 {#loop {#continue;}}",
        "#fn unused:(x:Type 18446744073709551615)->() {()}",
        "#type_alias Bad=Array i32;",
    ] {
        let p = Package::new(&format!("{BUILTIN_ANNOTATION_PRELUDE}{declaration}"));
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
        let fresh = invoke();
        assert_eq!(fresh.status.code(), Some(1));
        assert_eq!(String::from_utf8(fresh.stderr).unwrap(), format!("{d}\n"));
        assert!(!elf.exists() && !map.exists());
        fs::write(&elf, b"original ELF").unwrap();
        fs::write(&map, b"original source map").unwrap();
        assert_eq!(invoke().status.code(), Some(1));
        assert_eq!(fs::read(&elf).unwrap(), b"original ELF");
        assert_eq!(fs::read(&map).unwrap(), b"original source map");
    }
}

#[test]
fn reexported_type_annotations_retain_original_declaration_and_dependency_snapshot() {
    for (bad, good, token, cause) in [
        (
            "Handle Type[0]",
            "Handle i32",
            "Type",
            "Rc payload requires Type[0] kind",
        ),
        (
            "Buffer bool",
            "Buffer i32",
            "bool",
            "unsupported array element type",
        ),
        (
            "Fixed i32 -1i32",
            "Fixed i32 2i32",
            "-1",
            "fixed length must be a nonnegative i32 constant",
        ),
        (
            "(Type[0] -> i32)",
            "(Type[0] -> Type[0])",
            "i32",
            "kind parameter must be Type universe or an arrow between kinds",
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
        let source = |ty: &str| {
            format!(
                "// 猫\r\n#bind_builtin \"i32\" #as i32; #bind_builtin \"bool\" #as bool;\r\n#bind_builtin \"Rc\" #as Handle; #bind_builtin \"ArrayVL\" #as Buffer; #bind_builtin \"Array\" #as Fixed; #pub #use Handle; #pub #use Buffer; #pub #use Fixed; #pub #use i32; #pub #use bool;\r\n\t/* 猫 */ #pub #fn original:(x:{ty})->{ty} {{x}}\r\n"
            )
        };
        let origin = source(bad);
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, &origin).unwrap();
        let facade = p.0.join("facade/lib.fe");
        fs::write(&facade, "#pub #use origin::original #as exported;").unwrap();
        let app = p.0.join("app/main.fe");
        let main = "#use facade::exported #as renamed; #entrypoint main; #fn main:() {()}";
        fs::write(&app, main).unwrap();
        let d = match compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap_err() {
            Error::Diagnostic(d) => d,
            e => panic!("{e}"),
        };
        assert!(!p.0.join("out").exists());
        assert_eq!(d.code, "ETYPE002");
        assert!(d.message.contains(cause), "{d}");
        assert_eq!(primary_text(&d), token, "{d}");
        let primary = d.primary.as_ref().unwrap().span;
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        let expected_start =
            origin.find(&format!("x:{bad}")).unwrap() + 2 + bad.find(token).unwrap();
        assert_eq!(primary.start, expected_start);
        let line_start = origin[..expected_start].rfind('\n').unwrap() + 1;
        assert_eq!(
            d.sources
                .file(primary.file)
                .unwrap()
                .source
                .display_position(primary.start)
                .unwrap(),
            (4, origin[line_start..expected_start].chars().count() + 1)
        );
        assert_eq!(d.related.len(), 1, "{d}");
        let contract = d.related[0].span;
        assert_eq!(
            d.sources.file(contract.file).unwrap().logical_name,
            "origin/lib.fe"
        );
        assert_eq!(d.sources.snippet(contract).unwrap(), "original");
        assert_eq!(d.sources.file(contract.file).unwrap().source.text(), origin);
        let rendered = d.to_string();
        fs::write(&origin_path, "changed dependency").unwrap();
        fs::remove_file(&facade).unwrap();
        fs::remove_file(&app).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::remove_file(&origin_path).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::write(&origin_path, source(good)).unwrap();
        fs::write(&facade, "#pub #use origin::original #as exported;").unwrap();
        fs::write(&app, main).unwrap();
        compile_path_to_elf(&p.0.join("app"), &p.0.join("out")).unwrap();
        assert!(fs::read(p.0.join("out")).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn shared_builtin_type_validation_does_not_borrow_an_operand_span_for_synthetic_types() {
    let prefix =
        format!("{BUILTIN_ANNOTATION_PRELUDE}#bind_builtin \"IO::arrayvlptx_new\" #as allocate;");
    let bad = format!("{prefix}#fn unused:() #with IO {{#let pair <- allocate bool 1i32; ()}}");
    let p = Package::new(&bad);
    let d = p.error();
    assert_eq!(d.code, "ETYPE002");
    assert!(
        d.message
            .contains("device element must be i32/i64/u32/u64/f32/u8"),
        "{d}"
    );
    assert!(
        d.primary.is_none(),
        "synthetic ArrayVLPTX has no annotation span: {d}"
    );
    assert_eq!(d.actual.as_deref(), Some("(ArrayVLPTX bool)"));
    assert_eq!(d.related.len(), 1);
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "IO");
    assert!(d.to_string().contains("position unavailable"));
    // The unused helper is compiled only; no GPU allocation is executed.
    p.accepts(&format!(
        "{prefix}#fn unused:(i32,ArrayVLPTX i32) #with IO {{#let pair <- allocate i32 1i32; pair}}"
    ));
}

#[test]
fn builtin_parse_reporting_in_local_annotations_keeps_value_before_annotation_order() {
    for (annotation, token, cause) in [
        ("Type -1", "-1", "invalid Type universe level"),
        (
            "Array i32 -1i32",
            "-1",
            "fixed length must be a nonnegative i32 constant",
        ),
        ("ArrayVL i32 i32", "ArrayVL", "array type arity"),
    ] {
        let p = Package::new(&format!(
            "#entrypoint main; #fn main:() {{#let x:{annotation}=1i32; ()}}"
        ));
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{d}");
        assert!(d.message.contains(cause), "{d}");
        assert_eq!(primary_text(&d), token);
        assert_eq!(d.related.len(), 1);
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "main");
        p.accepts("#entrypoint main; #fn main:() {#let x:i32=1i32; ()}");
        fs::remove_file(p.0.join("out")).unwrap();
        p.source(&format!(
            "#entrypoint main; #fn main:() {{#let x:{annotation}=missing; ()}}"
        ));
        let first = p.error();
        assert_eq!(
            first.code, "ENAME001",
            "value is still checked first: {first}"
        );
        assert_eq!(primary_text(&first), "missing");
    }
}
