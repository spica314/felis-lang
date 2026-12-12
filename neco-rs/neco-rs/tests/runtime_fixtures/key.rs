#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

fn reference(bytes: &[u8]) -> u64 {
    bytes.iter().fold(14695981039346656037, |h, b| {
        (h ^ u64::from(*b)).wrapping_mul(1099511628211)
    })
}

#[test]
fn std_key_reference_owners_and_static_dispatch() {
    let mut checks = String::new();
    for (ty, width, values) in [
        (
            "i32",
            4,
            vec![0i64, 1, -1, i32::MIN as i64, i32::MAX as i64, 0x12345678],
        ),
        (
            "i64",
            8,
            vec![0, 1, -1, i64::MIN, i64::MAX, 0x123456789abcdef],
        ),
        ("u8", 1, vec![0, 1, 127, 128, 255]),
        ("u32", 4, vec![0, 1, 0x80000000, 0xffffffff, 0x12345678]),
        ("u64", 8, vec![0, 1, i64::MIN, -1, 0x123456789abcdef]),
    ] {
        for v in values {
            let literal = if ty.starts_with('u') {
                format!(
                    "{}{ty}",
                    if width == 8 {
                        v as u64
                    } else {
                        (v as u64) & ((1u64 << (width * 8)) - 1)
                    }
                )
            } else {
                format!("{v}{ty}")
            };
            let expected = reference(&v.to_le_bytes()[..width]);
            checks.push_str(&format!("#let (original,h) = hash {ty} {literal};\n#let (_,_,same) = compare {ty} original {literal};\n#let (_,_,different) = compare {ty} original 2{ty};\n#let ok = bool_and ok (bool_and same (bool_and (bool_not different) (u64_eq h {expected}u64)));\n"));
        }
    }
    for (literal, byte) in [("false", 0), ("true", 1)] {
        let expected = reference(&[byte]);
        checks.push_str(&format!("#let (v,h) = hash bool {literal}; #let (_,_,same) = compare bool v {literal}; #let (_,_,different) = compare bool v (bool_not {literal}); #let ok = bool_and ok (bool_and same (bool_and (bool_not different) (u64_eq h {expected}u64)));\n"));
    }
    let fixture =
        fs::read_to_string(repo_root().join("tests/testcases/std-key/src/main.fe")).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("std-key");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"std-key","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        fs::write(
            package.join("src/main.fe"),
            fixture.replace("// SCALAR_CHECKS", &checks),
        )
        .unwrap();
        let api = compile_fixture(&package, "main");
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
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for binary in [&api, &cli] {
            let output = Command::new(binary).output().unwrap();
            assert_eq!(output.status.code(), Some(37), "{mode}: {output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let trace = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&api)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(
            trace.status.success(),
            "{}",
            String::from_utf8_lossy(&trace.stderr)
        );
        let record = String::from_utf8(trace.stdout).unwrap();
        assert!(
            record.contains("\"exit\": 37") && record.contains("\"live\": 0"),
            "{record}"
        );
        cleanup_fixture_binary(&api);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn std_key_rejects_missing_constraints_and_reused_string() {
    let temp = runtime_temp_dir("std-key-reject");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"std-key-reject","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    for (body, expected) in [
        (
            "#fn unused : (t : Type[0]) -> (x : t) -> (t,u64) { KeyHash::key_hash t x }",
            "unconstrained type variable",
        ),
        (
            "#fn unused : (t : Type[0]) -> (x : t) -> (y : t) -> (t,t,bool) { KeyEq::key_eq t x y }",
            "unconstrained type variable",
        ),
        (
            "#fn unused : (x : String) -> (String,u64) { #let (_,h) = KeyHash::key_hash String x; (x,h) }",
            "ownership",
        ),
        (
            "#fn unused : (x : f32) -> (f32,u64) { KeyHash::key_hash f32 x }",
            "unsatisfied trait constraint",
        ),
    ] {
        fs::write(package.join("src/main.fe"), format!("#use std_core::primitive::u64::u64; #use std_core::primitive::bool::bool; #use std_core::primitive::f32::f32; #use std_core::key::KeyHash; #use std_core::key::KeyEq; #use std_core::string::String; {body}\n#entrypoint main; #fn main : () {{ () }}")).unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(error.contains(expected), "{body}: {error}");
    }
    fs::remove_dir_all(temp).unwrap();
}
