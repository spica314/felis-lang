use super::*;

const ENTRY: &str = "#bind_builtin \"i32\" #as i32;\n#entrypoint main;\n";
const CAUSE: &str = "source type: kind parameter must be Type universe or an arrow between kinds";
const KIND_SHAPE: &str = "Type[n] or an arrow between kinds";

#[test]
fn nominal_member_kind_arrows_label_the_first_rejected_leaf() {
    for (declaration, use_site, ty, token, contract) in [
        (
            "#struct Record:Type[0] {field:ANNOTATION,}",
            "#fn main:() { Record {field=1i32}; () }",
            "((i32 -> bool) -> Type[0])",
            Some("i32"),
            "Record",
        ),
        (
            "#struct Record:Type[0] {field:ANNOTATION,}",
            "#fn project:(r:Record)->i32 {r.field} #fn main:() {()}",
            "(Type[0] -> i32)",
            Some("i32"),
            "Record",
        ),
        (
            "#struct Record:Type[0] {field:ANNOTATION,}",
            "#fn extract:(r:Record)->i32 {#match r { Record {field=x} => x, }} #fn main:() {()}",
            "(() -> Type[0])",
            None,
            "Record",
        ),
        (
            "#type Choice:Type[0] {make:(payload:ANNOTATION) -> Choice,}",
            "#fn main:() {Choice::make 1i32; ()}",
            "(Type[18446744073709551616] -> Type[0])",
            Some("18446744073709551616"),
            "make",
        ),
        (
            "#type Choice:Type[0] {make:(payload:ANNOTATION) -> Choice,}",
            "#fn extract:(c:Choice)->i32 {#match c { Choice::make x => x, }} #fn main:() {()}",
            "(Type[0] -> i32)",
            Some("i32"),
            "make",
        ),
        (
            "#type Choice:Type[0] {bad:(payload:ANNOTATION) -> Choice, good:Choice,}",
            "#fn make:Choice {Choice::good} #fn main:() {()}",
            "(i32 -> Type[0])",
            Some("i32"),
            "bad",
        ),
    ] {
        let bad = declaration.replace("ANNOTATION", ty);
        let source = format!("{ENTRY}{bad}\n{use_site}");
        let p = Package::new(&source);
        let d = p.error();
        assert_eq!(d.code, "ETYPE002", "{source}\n{d}");
        assert_eq!(d.message, CAUSE);
        assert_eq!(d.expected.as_deref(), Some(KIND_SHAPE));
        assert!(d.actual.is_none());
        if let Some(token) = token {
            assert_eq!(primary_text(&d), token, "{d}");
            let span = d.primary.as_ref().unwrap().span;
            let start = ENTRY.len() + bad.find(token).unwrap();
            assert_eq!((span.start, span.end), (start, start + token.len()));
        } else {
            assert!(d.primary.is_none(), "{d}");
            assert!(d.to_string().contains("position unavailable"), "{d}");
        }
        assert_eq!(d.related.len(), 1, "{d}");
        assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), contract);
        assert_eq!(
            d.sources.file(d.related[0].span.file).unwrap().logical_name,
            "diagnostics/src/main.fe"
        );
        p.accepts(&format!(
            "{ENTRY}{}\n{use_site}",
            declaration.replace("ANNOTATION", "i32")
        ));
    }
}

#[test]
fn nominal_member_type_checks_remain_lazy_and_obey_existing_precedence() {
    let record = "#struct Record:Type[0] {field:(i32 -> Type[0]),}";
    let choice = "#type Choice:Type[0] {make:(payload:(i32 -> Type[0])) -> Choice,}";
    let p = Package::new(&format!(
        "{ENTRY}{record}\n#fn main:() {{ Record {{}}; () }}"
    ));
    let error = compile_path_to_elf(&p.0, &p.0.join("out")).unwrap_err();
    assert_eq!(error.to_string(), "ownership: struct fields mismatch");
    assert!(!p.0.join("out").exists());

    p.source(&format!(
        "{ENTRY}{choice}\n#fn main:() {{ Choice::make missing 1i32; () }}"
    ));
    let d = p.error();
    assert_eq!(d.code, "EARG001", "{d}");
    assert_eq!(primary_text(&d), "Choice::make");

    p.source(&format!(
        "{ENTRY}{choice}\n#fn main:() {{ Choice::make missing; () }}"
    ));
    let d = p.error();
    assert_eq!(d.code, "ETYPE002", "{d}");
    assert_eq!(d.message, CAUSE);

    p.source(&format!(
        "{ENTRY}#bind_builtin \"Array\" #as Array; #type Choice:Type[0] {{make:(x:Array (i32 -> Type[0]) -1i32) -> Choice,}} #fn main:() {{ Choice::make missing; () }}"
    ));
    let d = p.error();
    assert_eq!(d.code, "ETYPE002", "{d}");
    assert_eq!(
        d.message,
        "ownership: fixed length must be a nonnegative i32 constant"
    );
    assert_eq!(primary_text(&d), "-1");
    assert_eq!(
        d.expected.as_deref(),
        Some("nonnegative i32 constant length")
    );
    assert_eq!(d.sources.snippet(d.related[0].span).unwrap(), "make");

    p.accepts(&format!("{ENTRY}{record}\n{choice}\n#fn main:() {{()}}"));
}

#[test]
fn malformed_nominal_member_type_uses_original_dependency_snapshot() {
    for (origin, use_site, token, contract, cause, expected, repair) in [
        (
            "\t/* 猫 */ #pub #struct Record:Type[0] {#pub field:Type[18446744073709551616],}\r\n",
            "Renamed {field=1i32};",
            "18446744073709551616",
            "Record",
            "source type: invalid Type universe level",
            "universe level representable as u64",
            "Type[18446744073709551616]",
        ),
        (
            "\t#pub #type Record:Type[0] {#pub make:(payload:(/* 猫 */ Type[0] -> i32)) -> Record,}\r\n",
            "Renamed::make 1i32;",
            "i32",
            "make",
            CAUSE,
            KIND_SHAPE,
            "(/* 猫 */ Type[0] -> i32)",
        ),
    ] {
        let p = Package::new("");
        fs::write(
            p.0.join("neco-package.json"),
            r#"{"workspace":{"members":["app","facade","origin"],"default-member":"app"}}"#,
        )
        .unwrap();
        for (name, dependencies) in [
            ("origin", "{}"),
            ("facade", r#"{"origin":{"workspace":true}}"#),
            ("app", r#"{"facade":{"workspace":true}}"#),
        ] {
            let dir = p.0.join(name);
            fs::create_dir(&dir).unwrap();
            fs::write(
                dir.join("neco-package.json"),
                format!(
                    r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","felis-bin-entrypoints":["main.fe"],"dependencies":{dependencies}}}"#
                ),
            )
            .unwrap();
            fs::write(dir.join("lib.fe"), "").unwrap();
            fs::write(dir.join("main.fe"), "#entrypoint main; #fn main:() {()}").unwrap();
        }
        let origin_path = p.0.join("origin/lib.fe");
        fs::write(&origin_path, origin).unwrap();
        fs::write(
            p.0.join("facade/lib.fe"),
            "#pub #use origin::Record #as Exported;",
        )
        .unwrap();
        let app_path = p.0.join("app/main.fe");
        let app_source = format!(
            "#entrypoint main; #use facade::Exported #as Renamed;\n#fn main:() {{ {use_site} () }}"
        );
        fs::write(&app_path, &app_source).unwrap();
        let out = p.0.join("out");
        let app = p.0.join("app");
        let Error::Diagnostic(d) = compile_path_to_elf(&app, &out).unwrap_err() else {
            panic!("expected a structured annotation failure from {origin}");
        };
        assert!(!out.exists());
        assert_eq!(d.code, "ETYPE002", "{d}");
        assert_eq!(d.message, cause);
        assert_eq!(d.expected.as_deref(), Some(expected));
        assert!(d.actual.is_none());
        assert_eq!(primary_text(&d), token);
        let span = d.primary.as_ref().unwrap().span;
        let start = origin.find(token).unwrap();
        assert_eq!((span.start, span.end), (start, start + token.len()));
        let file = d.sources.file(span.file).unwrap();
        assert_eq!(file.logical_name, "origin/lib.fe");
        assert_eq!(file.source.text(), origin);
        assert_eq!(
            file.source.display_position(span.start).unwrap(),
            (1, origin[..start].chars().count() + 1)
        );
        assert_eq!(d.related.len(), 1, "{d}");
        let related = d.related[0].span;
        assert_eq!(related.file, span.file);
        assert_eq!(d.sources.snippet(related).unwrap(), contract);

        let rendered = d.to_string();
        assert!(rendered.contains(r"\u{732b}"), "{rendered}");
        fs::remove_file(&app_path).unwrap();
        fs::write(&origin_path, origin.replace(repair, "i32")).unwrap();
        assert_eq!(d.to_string(), rendered);
        fs::remove_file(&origin_path).unwrap();
        assert_eq!(d.to_string(), rendered);

        fs::write(&origin_path, origin.replace(repair, "i32")).unwrap();
        fs::write(&app_path, app_source).unwrap();
        compile_path_to_elf(&app, &out).unwrap();
        assert!(fs::read(out).unwrap().starts_with(b"\x7fELF"));
    }
}

#[test]
fn nominal_member_annotation_cli_matches_api_and_preserves_outputs() {
    let p = Package::new(&format!(
        "{ENTRY}#type Choice:Type[0] {{make:(item:(Type[0] -> i32)) -> Choice,}}\n#fn main:() {{Choice::make 1i32; ()}}"
    ));
    let d = p.error();
    assert_eq!(
        d.to_string(),
        "error[ETYPE002]: source type: kind parameter must be Type universe or an arrow between kinds
  --> diagnostics/src/main.fe:3:46 [bytes 92..95]
     3 | ...pe[0] {make:(item:(Type[0] -> i32)) -> Choice,}
       |                                  ^^^ type/kind rejected here
  ::: diagnostics/src/main.fe:3:23 [bytes 69..73]
     3 | #type Choice:Type[0] {make:(item:(Type[0] -> i32)) -> Choice,}
       |                       ^^^^ constructor declared here
  = expected: Type[n] or an arrow between kinds"
    );
    let elf = p.0.join("program");
    let map = p.0.join("program.map.json");
    let check = || {
        let output = Command::new(diagnostics_compiler())
            .arg("build")
            .arg(&p.0)
            .arg("-o")
            .arg(&elf)
            .arg("--source-map")
            .arg(&map)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        assert!(output.stdout.is_empty());
        assert_eq!(String::from_utf8(output.stderr).unwrap(), format!("{d}\n"));
    };
    check();
    assert!(!elf.exists() && !map.exists());
    fs::write(&elf, b"original ELF").unwrap();
    fs::write(&map, b"original source map").unwrap();
    check();
    assert_eq!(fs::read(&elf).unwrap(), b"original ELF");
    assert_eq!(fs::read(&map).unwrap(), b"original source map");
}
