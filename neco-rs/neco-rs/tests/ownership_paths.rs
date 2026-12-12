use neco_rs::{compile_path_to_elf, run_cli};
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "felis-owner-path-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn package(&self, source: &str, native: bool) -> PathBuf {
        let path = self.0.join(if native { "native" } else { "kernel" });
        fs::create_dir_all(&path).unwrap();
        fs::write(
            path.join("neco-package.json"),
            format!(
                r#"{{"name":"owner-path","felis-bin-entrypoints":["main.fe"]{}}}"#,
                if native {
                    r#", "native-link-mode":"libc-start""#
                } else {
                    ""
                }
            ),
        )
        .unwrap();
        fs::write(path.join("main.fe"), source).unwrap();
        path
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn diagnose(source: &str) -> String {
    let temp = Temp::new();
    let package = temp.package(source, false);
    compile_path_to_elf(&package, &temp.0.join("api.elf"))
        .unwrap_err()
        .to_string()
}
#[test]
fn original_fourteen_paths_keep_outcomes_and_first_error() {
    let cases: &[(&str, &str, Option<&str>)] = &[
        (
            r###"balanced-branches"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#if true { array_free a; } #else { array_free a; };

()
}
"###,
            None,
        ),
        (
            r###"one-arm-unconsumed"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#if true { array_free a; } #else { (); };

()
}
"###,
            Some(r###"branches leave different ownership"###),
        ),
        (
            r###"literal-false-arm"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#if false { array_free a; } #else { (); };

()
}
"###,
            Some(r###"branches leave different ownership"###),
        ),
        (
            r###"nested-one-arm"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#if true {
    #if false { array_free a; } #else { (); };
} #else { array_free a; };

()
}
"###,
            Some(r###"branches leave different ownership"###),
        ),
        (
            r###"double-free"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
array_free a;
array_free a;

()
}
"###,
            Some(r###"first moved at"###),
        ),
        (
            r###"unconsumed-exit"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;

()
}
"###,
            Some(r###"unconsumed at exit"###),
        ),
        (
            r###"shadow-unconsumed"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#let a = arrayvl_new i32 2i32;
array_free a;

()
}
"###,
            Some(r###"shadowing unconsumed"###),
        ),
        (
            r###"tuple-unconsumed-child"###,
            r###"
#entrypoint main;
#fn main : () {

#let pair = (arrayvl_new i32 1i32, arrayvl_new i32 2i32);
#let (left, right) = pair;
array_free left;

()
}
"###,
            Some(r###"`right`"###),
        ),
        (
            r###"loop-capture"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#loop { array_free a; #break (); };

()
}
"###,
            Some(r###"loop captures linear"###),
        ),
        (
            r###"loop-state-return"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#let a = #loop (state : ArrayVL i32 = a) { #break state; };
array_free a;

()
}
"###,
            None,
        ),
        (
            r###"loop-state-drop"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#loop (state : ArrayVL i32 = a) { #break (); };

()
}
"###,
            Some(r###"unconsumed"###),
        ),
        (
            r###"loop-continue-missing"###,
            r###"
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#loop (state : ArrayVL i32 = a) { #continue; };

()
}
"###,
            Some(r###"got <empty tuple>"###),
        ),
        (
            r###"rebind-returned-owner"###,
            r###"#fn give : (a : ArrayVL i32) -> ArrayVL i32 { a }
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#let a = give a;
array_free a;

()
}
"###,
            None,
        ),
        (
            r###"old-name-after-call"###,
            r###"#fn give : (a : ArrayVL i32) -> ArrayVL i32 { a }
#entrypoint main;
#fn main : () {

#let a = arrayvl_new i32 1i32;
#let b = give a;
array_free a;
array_free b;

()
}
"###,
            Some(r###"first moved at"###),
        ),
    ];
    for &(name, source, expected) in cases {
        let temp = Temp::new();
        for native in [false, true] {
            let package = temp.package(source, native);
            let output = temp
                .0
                .join(if native { "native.elf" } else { "kernel.elf" });
            let args = [
                "neco".to_owned(),
                "build".to_owned(),
                package.display().to_string(),
                "-o".into(),
                output.display().to_string(),
            ];
            if let Some(expected) = expected {
                let error = compile_path_to_elf(&package, &temp.0.join("api.elf"))
                    .unwrap_err()
                    .to_string();
                assert!(
                    error.lines().next().unwrap().contains(expected),
                    "{name}: {error}"
                );
                let cli = run_cli(args).unwrap_err().to_string();
                assert_eq!(error, cli, "{name}");
                assert!(!output.exists());
                if name != "loop-continue-missing" {
                    assert!(
                        error.contains("subject owner-path::main binding#"),
                        "{name}: {error}"
                    );
                    assert!(error.contains("[bytes "), "{name}: {error}");
                }
            } else {
                let api = temp.0.join("api.elf");
                compile_path_to_elf(&package, &api).unwrap();
                let bytes = fs::read(api).unwrap();
                run_cli(args).unwrap();
                assert_eq!(bytes, fs::read(&output).unwrap());
                let result = Command::new(&output).output().unwrap();
                assert_eq!(result.status.code(), Some(0), "{name}");
                assert!(result.stdout.is_empty() && result.stderr.is_empty());
            }
        }
    }
}
#[test]
fn branch_and_exit_witnesses_have_real_spans_and_states() {
    let source = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n\t#let a = arrayvl_new i32 1i32;\r\n#if false { array_free a; } #else { (); };\r\n()\r\n}\r\n";
    let error = diagnose(source);
    for text in [
        "branches leave different ownership",
        "binding#0 `a`: live",
        "first branch: moved",
        "other branch: live",
        "path then (static path)",
        "path else (static path)",
        "Move at owner-path/main.fe:5:24",
        "merge at owner-path/main.fe:5:1",
    ] {
        assert!(error.contains(text), "{text}: {error}");
    }
    let source = "// 猫\r\n#entrypoint main;\r\n#fn main : () {\r\n#let a = arrayvl_new i32 1i32;\r\n()\r\n}\r\n";
    let error = diagnose(source);
    let end = source.find("}\r\n").unwrap() + 1;
    assert!(error.contains(&format!("exit: live owner must be consumed or transferred at owner-path/main.fe:6:2 [bytes {end}..{end}]")), "{error}");
    assert_eq!(error, diagnose(source));
}
#[test]
fn generation_decomposition_loop_and_never_paths() {
    let rebind = diagnose(
        "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; array_free a; #let a = arrayvl_new i32 2i32; array_free a; array_free a; () }",
    );
    assert!(
        rebind.contains("binding#1 `a`: moved") && rebind.contains("Rebind at"),
        "{rebind}"
    );
    let tuple = diagnose(
        "#entrypoint main; #fn main : () { #let pair = (arrayvl_new i32 1i32, arrayvl_new i32 2i32); #let (left, right) = pair; array_free left; () }",
    );
    assert!(
        tuple.contains("binding#2 `right`: live") && tuple.contains("Decompose at"),
        "{tuple}"
    );
    let state = diagnose(
        "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop (state : ArrayVL i32 = a) { #break (); }; () }",
    );
    assert!(
        state.contains("StateTransfer at") && state.contains("loop (one static iteration"),
        "{state}"
    );
    let capture = diagnose(
        "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #loop { array_free a; #break (); }; () }",
    );
    assert!(
        capture.contains("owner not passed as state") && capture.contains("Definition at"),
        "{capture}"
    );
    let parameter = diagnose(
        "#fn unused : (a : ArrayVL i32) -> () { () } #entrypoint main; #fn main : () { () }",
    );
    assert!(
        parameter.contains("subject owner-path::unused binding#0")
            && parameter.contains("Parameter at"),
        "{parameter}"
    );
    let temp = Temp::new();
    let source = "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if false { #loop {}; } #else { array_free a; }; () }";
    compile_path_to_elf(&temp.package(source, false), &temp.0.join("api.elf")).unwrap();
}

#[test]
fn constructor_arms_and_bounded_nested_paths_are_deterministic() {
    let source = "#type Choice : Type[0] { first : Choice, second : Choice, } #entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #match Choice::first { Choice::first => { array_free a; () }, Choice::second => (), }; () }";
    let error = diagnose(source);
    for text in [
        "branches leave different ownership",
        "constructor arm 1",
        "constructor arm 2",
        "first branch: moved",
        "other branch: live",
    ] {
        assert!(error.contains(text), "{text}: {error}");
    }
    let mut nested = "#entrypoint main; #fn main : () { ".to_string();
    for _ in 0..24 {
        nested.push_str("#if true { ");
    }
    nested.push_str("#let lost = arrayvl_new i32 1i32; () ");
    for _ in 0..24 {
        nested.push_str("}; () ");
    }
    nested.push('}');
    let error = diagnose(&nested);
    assert!(error.contains("8 branch frames omitted"), "{error}");
    assert_eq!(error.matches("path then (static path)").count(), 16);
    assert_eq!(error, diagnose(&nested));
    let mut generations =
        "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; ".to_string();
    for _ in 0..40 {
        generations.push_str("array_free a; #let a = arrayvl_new i32 1i32; ");
    }
    generations.push_str("() }");
    let error = diagnose(&generations);
    assert!(error.contains("49 events omitted"), "{error}");
    assert_eq!(error.matches("(binding#").count(), 32);
    assert_eq!(error, diagnose(&generations));
}

#[test]
fn current_and_historical_paths_share_one_frame_display_budget() {
    let mut source = "#entrypoint main; #fn main : () { #if true { #let a = arrayvl_new i32 1i32; array_free a; ".to_string();
    for _ in 0..24 {
        source.push_str("#if true { ");
    }
    source.push_str("array_free a; () ");
    for _ in 0..24 {
        source.push_str("}; () ");
    }
    source.push_str("}; () }");
    let error = diagnose(&source);
    assert_eq!(
        error.matches("path then (static path)").count(),
        16,
        "{error}"
    );
    assert!(error.contains("9 branch frames omitted"), "{error}");
}
