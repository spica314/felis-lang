#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

#[test]
fn string_append_public_api_both_startups_and_cleanup() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("string-append");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::copy(
            repo_root().join("tests/testcases/string-append/src/main.fe"),
            package.join("src/main.fe"),
        )
        .unwrap();
        fs::write(package.join("neco-package.json"), format!(
            "{{\"name\":\"string-append\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}"
        )).unwrap();
        let binary = compile_fixture(&package, "main");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for executable in [&binary, &cli] {
            let output = Command::new(executable).output().unwrap();
            assert!(output.status.success(), "{mode}: {output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let trace = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(
            trace.status.success(),
            "{}",
            String::from_utf8_lossy(&trace.stderr)
        );
        let record = String::from_utf8(trace.stdout).unwrap();
        assert!(record.contains("\"exit\": 0"), "{record}");
        assert!(record.contains("\"live\": 0"), "{record}");
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn string_append_rejects_reused_owners() {
    for name in [
        "string-append-reuse",
        "string-append-alias",
        "string-append-source-reuse",
    ] {
        let error = compile_fixture_error(&repo_root().join("tests/testcases").join(name), "main");
        eprintln!("{name}: {error}");
        assert!(
            error.contains("ownership") && error.contains("reused"),
            "{name}: {error}"
        );
    }
}

#[test]
fn string_append_capacity_limits_without_large_allocations() {
    let temp = runtime_temp_dir("string-append-capacity");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        "{\"name\":\"append-capacity\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}",
    )
    .unwrap();
    // Compile the exact production arithmetic, keeping the helper private in std.
    let production = fs::read_to_string(repo_root().join("std/std_core/src/string.fe")).unwrap();
    let helper = production
        .split("#fn string_append_capacity")
        .nth(1)
        .unwrap()
        .split("// Consume a validated destination")
        .next()
        .unwrap();
    let parse_fixture = fs::read_to_string(
        repo_root().join("tests/testcases/checked-integer-arithmetic/src/main.fe"),
    )
    .unwrap();
    let parse = parse_fixture
        .split("#fn parse")
        .nth(1)
        .unwrap()
        .split("// Example:")
        .next()
        .unwrap();
    let source = format!(
        r#"
#use std_core::io::IO;
#use std_core::string::String;
#use std_core::string::string_len;
#use std_core::string::string_free;
#use std_core::integer_text::parse_i32_decimal;
#use std_core::result::Result;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_lt;
#use std_core::primitive::i32::i32_gt;
#fn parse{parse}
#fn capacity_model{helper}
#entrypoint main;
#fn main : () #with IO {{
 #let len <- IO::arg 1i32;
 #let cap <- IO::arg 2i32;
 #let additional <- IO::arg 3i32;
 #let expected <- IO::arg 4i32;
 #let len <- parse len;
 #let cap <- parse cap;
 #let additional <- parse additional;
 #let expected <- parse expected;
 #let actual = capacity_model len cap additional;
 #let _ <- IO::sys_exit (#if i32_eq actual expected {{ 0i32 }} #else {{ 1i32 }});
 ()
}}
"#
    );
    fs::write(package.join("src/main.fe"), source).unwrap();
    let binary = compile_fixture(&package, "main");
    let capacities = [0, 1, 2, 3, 7, 8, 1073741823, 1073741824, i32::MAX];
    for cap in capacities {
        for len in [0, cap / 2, cap] {
            for additional in [-1, 0, 1, 2, 9, 1073741823, 1073741824, i32::MAX] {
                // Independent wide-integer oracle; no machine-i32 overflow.
                let required = i64::from(len) + i64::from(additional);
                let mut expected = i64::from(cap);
                if additional < 0 || required > i64::from(i32::MAX) {
                    expected = -1;
                } else {
                    while expected < required {
                        expected = (expected * 2).max(1);
                    }
                    if expected > i64::from(i32::MAX) {
                        expected = -1;
                    }
                }
                let result = Command::new(&binary)
                    .args([
                        len.to_string(),
                        cap.to_string(),
                        additional.to_string(),
                        expected.to_string(),
                    ])
                    .output()
                    .unwrap();
                assert!(
                    result.status.success(),
                    "{len} {cap} {additional} -> {expected}: {result:?}"
                );
            }
        }
    }
    let result = Command::new(&binary)
        .args(["0", "0", "1", "2"])
        .status()
        .unwrap();
    assert_eq!(result.code(), Some(1), "wrong oracle must fail");
    cleanup_fixture_binary(&binary);
    // Exercise the overflow sentinel through real storage using only a one-byte
    // allocation. It must trap before reaching any copy or returning storage.
    let storage = production
        .split("#fn string_append_storage")
        .nth(1)
        .unwrap()
        .split("#fn string_append_static")
        .next()
        .unwrap()
        .replace("std_core::string::string_append_capacity", "capacity_model");
    for additional in [-1, i32::MAX] {
        fs::write(
            package.join("src/main.fe"),
            format!(
                r#"
#use std_core::string::String;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::i32::i32_lt;
#use std_core::primitive::i32::i32_gt;
#fn capacity_model{helper}
#fn storage_model{storage}
#entrypoint main;
#fn main : () {{
 #let dest = std_core::string::string_from_static "x";
 #let (array, len) = storage_model dest {additional}i32;
 std_core::primitive::array::array_free array;
 ()
}}
"#
            ),
        )
        .unwrap();
        let binary = compile_fixture(&package, "main");
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(Command::new(&binary).status().unwrap().signal(), Some(4));
        cleanup_fixture_binary(&binary);
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn string_append_empty_still_rejects_invalid_lengths() {
    use std::os::unix::process::ExitStatusExt;
    let temp = runtime_temp_dir("string-append-invalid");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        "{\"name\":\"append-invalid\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}",
    )
    .unwrap();
    for bad_len in [-1, 2, i32::MAX] {
        for operation in [
            "#let result = string_append_static bad \"\"; string_free result;",
            "#let (result, source) = string_append_string bad (string_new 0i32); string_free result; string_free source;",
            "#let (result, source) = string_append_string (string_new 0i32) bad; string_free result; string_free source;",
        ] {
            fs::write(
                package.join("src/main.fe"),
                format!(
                    r#"
#use std_core::string::String;
#use std_core::string::string_new;
#use std_core::string::string_free;
#use std_core::string::string_append_static;
#use std_core::string::string_append_string;
#use std_core::primitive::vec::Vec;
#use std_core::primitive::array::arrayvl_new;
#entrypoint main;
#fn main : () {{
 #let bad = std_core::string::string_from_vec (std_core::primitive::vec::vec_from_arrayvl u8 (arrayvl_new u8 1i32) {bad_len}i32);
 {operation}
 ()
}}
"#
                ),
            )
            .unwrap();
            let binary = compile_fixture(&package, "main");
            let output = Command::new(&binary).output().unwrap();
            assert_eq!(
                output.status.signal(),
                Some(4),
                "{bad_len} {operation}: {output:?}"
            );
            cleanup_fixture_binary(&binary);
        }
    }
    fs::remove_dir_all(temp).unwrap();
}
