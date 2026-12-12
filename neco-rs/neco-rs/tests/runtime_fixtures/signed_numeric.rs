//! Source-path complements to the direct-IR numeric matrix in common_ir_cpu.
//! Linux signals are part of this CPU profile, not a cross-target promise.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::process::ExitStatusExt, process::Command};

fn check_source(source: &str, signal: Option<i32>) {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("signed-source-contract");
        let package = temp.join("package");
        fs::create_dir(&package).unwrap();
        fs::write(package.join("neco-package.json"), format!(
            r#"{{"name":"signed-source-contract","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#
        )).unwrap();
        fs::write(package.join("main.fe"), source).unwrap();
        let api = compile_fixture(&package, "signed-numeric");
        let cli = temp.join("cli");
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            package.display().to_string(),
            "-o".into(),
            cli.display().to_string(),
        ])
        .unwrap();
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for binary in [&api, &cli] {
            let output = Command::new(binary).current_dir(&temp).output().unwrap();
            assert_eq!(
                output.status.signal(),
                signal,
                "{mode}: {output:?}\n{source}"
            );
            if signal.is_none() {
                assert_eq!(
                    output.status.code(),
                    Some(0),
                    "{mode}: {output:?}\n{source}"
                );
                assert_eq!(output.stdout, b"pass", "{mode}");
            } else {
                assert_eq!(output.status.code(), None);
                // A marker written immediately before the operation proves the
                // signal came after entry, rather than loader/startup failure.
                assert_eq!(output.stdout, b"selected", "{mode}");
            }
            assert!(output.stderr.is_empty(), "{mode}: {output:?}");
        }
        cleanup_fixture_binary(&api);
        fs::remove_dir_all(temp).unwrap();
    }
}

fn prelude() -> String {
    let mut source = String::new();
    for name in [
        "IO",
        "StandardDescriptor",
        "bool",
        "i32",
        "i64",
        "u8",
        "i32_eq",
        "i64_eq",
        "u8_eq",
        "i32_div",
        "i32_mod",
        "i32_shl",
        "i32_shr",
        "i64_add",
        "i64_sub",
        "i64_mul",
        "i64_div",
        "i64_mod",
        "u8_add",
        "u8_div",
        "u8_from_i64",
    ] {
        source.push_str(&format!("#bind_builtin \"{name}\" #as {name};\n"));
    }
    source
}

#[test]
fn signed_numeric_source_boundaries_through_parameters_and_returns() {
    // Expected words are hand-selected values, including high bits; compare at
    // their original width before the process status is observed by Rust.
    let vectors = [
        ("i32", "shl", "1", "0", "1"),
        ("i32", "shl", "1", "31", "-2147483648"),
        ("i32", "shl", "1", "32", "1"),
        ("i32", "shl", "1", "33", "2"),
        ("i32", "shl", "1", "-1", "-2147483648"),
        ("i32", "shr", "-1", "31", "1"),
        ("i32", "shr", "-1", "32", "-1"),
        ("i32", "shr", "-8", "-1", "1"),
        ("i32", "div", "-2147483648", "1", "-2147483648"),
        ("i32", "div", "-2147483648", "2", "-1073741824"),
        ("i32", "div", "17", "-3", "-5"),
        ("i32", "mod", "17", "-3", "2"),
        ("i32", "div", "-17", "-3", "5"),
        ("i32", "mod", "-17", "-3", "-2"),
        (
            "i64",
            "add",
            "9223372036854775807",
            "1",
            "-9223372036854775808",
        ),
        (
            "i64",
            "sub",
            "-9223372036854775808",
            "1",
            "9223372036854775807",
        ),
        ("i64", "mul", "4294967297", "4294967297", "8589934593"),
        (
            "i64",
            "div",
            "-9223372036854775808",
            "2",
            "-4611686018427387904",
        ),
        ("i64", "div", "17", "-3", "-5"),
        ("i64", "mod", "-17", "-3", "-2"),
        ("u8", "add", "255", "1", "0"),
    ];
    let mut source = prelude();
    let mut checks = String::new();
    for (index, (ty, op, a, b, expected)) in vectors.into_iter().enumerate() {
        source.push_str(&format!(
            "#fn op_{index}:(a:{ty})->(b:{ty})->{ty} {{ #return ({ty}_{op} a b); }}\n"
        ));
        checks.push_str(&format!(
            "#if {ty}_eq (op_{index} {a}{ty} {b}{ty}) {expected}{ty} {{ () }} #else {{ #let _ <- IO::sys_exit 99i32; }};\n"
        ));
    }
    // Narrowing before division is observable: 255/3 = 85, whereas dividing
    // 4294967551 by 3 before taking its low byte would produce 170.
    checks.push_str("#if u8_eq (u8_div (u8_from_i64 4294967551i64) 3u8) 85u8 {} #else { #let _ <- IO::sys_exit 99i32; };\n");
    source.push_str(&format!(
        r#"
#entrypoint main;
#fn main:() #with IO {{
    {checks}
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "pass" 4i32;
    ()
}}
"#
    ));
    check_source(&source, None);
}

#[test]
fn signed_numeric_selected_source_division_and_remainder_signal() {
    for ty in ["i32", "i64"] {
        let minimum = if ty == "i32" {
            "-2147483648"
        } else {
            "-9223372036854775808"
        };
        for op in ["div", "mod"] {
            for (a, b) in [("1", "0"), (minimum, "-1")] {
                let source = prelude()
                    + &format!(
                        r#"
#fn divide:(a:{ty})->(b:{ty})->{ty} {{ #return ({ty}_{op} a b); }}
#entrypoint main;
#fn main:() #with IO {{
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "selected" 8i32;
    #let n=divide {a}{ty} {b}{ty};
    #if {ty}_eq n 0{ty} {{ #let _ <- IO::sys_exit 98i32; }} #else {{ #let _ <- IO::sys_exit 99i32; }};
    ()
}}
"#
                    );
                check_source(&source, Some(8));
            }
        }
    }
}
