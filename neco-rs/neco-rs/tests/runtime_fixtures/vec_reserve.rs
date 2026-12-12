#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    os::unix::{fs::symlink, process::ExitStatusExt},
    path::{Path, PathBuf},
    process::Command,
};

fn package(source: &str, mode: &str) -> (PathBuf, PathBuf) {
    let temp = runtime_temp_dir("vec-reserve");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(package.join("neco-package.json"), format!(r#"{{"name":"reserve-test","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
    fs::write(package.join("src/main.fe"), source).unwrap();
    (temp, package)
}
fn field(report: &str, key: &str) -> usize {
    report
        .split_once(&format!("\"{key}\": "))
        .unwrap()
        .1
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}
fn trace(binary: &Path, script: &str, args: &[String]) -> std::process::Output {
    let out = Command::new("python3")
        .arg(
            repo_root()
                .join("tests/testcases/owned-memory")
                .join(script),
        )
        .arg(binary)
        .args(args)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    out
}

#[test]
fn vec_reserve_public_values_graphs_startups_and_faults() {
    for mode in ["kernel-start", "libc-start"] {
        for name in ["scalar", "rc", "layouts"] {
            let source =
                fs::read_to_string(repo_root().join(format!("tests/vec-reserve/{name}.fe")))
                    .unwrap();
            for additional in [0, 7] {
                if name != "rc" && additional != 0 {
                    continue;
                }
                let source = source.replace("ADDITIONAL", &additional.to_string());
                let (temp, package) = package(&source, mode);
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
                for exe in [&binary, &cli] {
                    let out = Command::new(exe).output().unwrap();
                    assert_eq!(out.status.code(), Some(0), "{mode} {name}: {out:?}");
                    assert!(out.stdout.is_empty() && out.stderr.is_empty());
                }
                let out = trace(
                    &binary,
                    "trace.py",
                    &[
                        "0".into(),
                        "0".into(),
                        "--program-only".into(),
                        "--allocation-sites".into(),
                    ],
                );
                let report = String::from_utf8(out.stdout).unwrap();
                eprintln!("{mode} {name} additional={additional}: {report}");
                assert_eq!(field(&report, "exit"), 0);
                assert_eq!(field(&report, "live"), 0);
                assert_eq!(field(&report, "allocations"), field(&report, "frees"));
                if name == "rc" && mode == "kernel-start" {
                    let counts = trace(&binary, "trace-rc-counts.py", &[]);
                    let counts = String::from_utf8(counts.stdout).unwrap();
                    eprintln!("Rc additional={additional}: {counts}");
                    // Control is the same source with reserve omitted. This
                    // includes the imported seed's capture/owner-return shares.
                    fs::write(
                        package.join("src/main.fe"),
                        source.replace(
                            &format!("#let v = vec_reserve (Rc Cell) v {additional}i32;"),
                            "#let v = v;",
                        ),
                    )
                    .unwrap();
                    let control = compile_fixture(&package, "main");
                    let baseline = trace(&control, "trace-rc-counts.py", &[]);
                    let baseline = String::from_utf8(baseline.stdout).unwrap();
                    for key in ["initializes", "retains", "releases"] {
                        assert_eq!(
                            field(&counts, key),
                            field(&baseline, key),
                            "reserve changed {key}: {counts} / {baseline}"
                        );
                    }
                    assert_eq!(field(&counts, "initializes"), 3);
                    assert_eq!(field(&counts, "retains"), 5);
                    assert_eq!(field(&counts, "releases"), 8);
                    // One wrapper reconstruction; growth adds one backing mapping.
                    assert_eq!(
                        field(&counts, "allocations"),
                        field(&baseline, "allocations") + if additional == 0 { 1 } else { 2 }
                    );
                    cleanup_fixture_binary(&control);
                }
                let sites = String::from_utf8(out.stderr).unwrap();
                assert_eq!(sites.lines().count(), field(&report, "allocations"));
                for line in sites.lines() {
                    let nums: Vec<String> = line
                        .strip_prefix("allocation-site ")
                        .unwrap()
                        .split_whitespace()
                        .map(str::to_owned)
                        .collect();
                    assert_eq!(nums.len(), 3);
                    let fault = trace(
                        &binary,
                        "trace.py",
                        &[nums[0].clone(), nums[1].clone(), "--program-only".into()],
                    );
                    let fault = String::from_utf8(fault.stdout).unwrap();
                    assert_eq!(field(&fault, "attempts"), nums[0].parse().unwrap());
                    assert_eq!(field(&fault, "live"), nums[1].parse().unwrap());
                    if fault.contains("\"signal\"") {
                        assert_eq!(field(&fault, "signal"), 4);
                    } else {
                        assert_eq!(field(&fault, "exit"), 101);
                    }
                }
                cleanup_fixture_binary(&binary);
                fs::remove_dir_all(temp).unwrap();
            }
        }
    }
}

#[test]
fn vec_reserve_capacity_arithmetic_wide_oracle() {
    let production =
        fs::read_to_string(repo_root().join("std/std_core/src/primitive/vec.fe")).unwrap();
    let helper = production
        .split("#fn vec_growth_capacity")
        .nth(1)
        .unwrap()
        .split("#fn vec_reserve")
        .next()
        .unwrap();
    let append = fs::read_to_string(
        repo_root().join("tests/testcases/checked-integer-arithmetic/src/main.fe"),
    )
    .unwrap();
    let parse = append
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
#use std_core::primitive::i32::i32_gte;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_mul;
#fn parse{parse}
#fn model{helper}
#entrypoint main;
#fn main : () #with IO {{
 #let a <- IO::arg 1i32; #let b <- IO::arg 2i32; #let c <- IO::arg 3i32; #let e <- IO::arg 4i32;
 #let a <- parse a; #let b <- parse b; #let c <- parse c; #let e <- parse e;
 #let _ <- IO::sys_exit (#if i32_eq (model a b c) e {{0i32}} #else {{1i32}}); ()
}}
"#
    );
    let (temp, package) = package(&source, "kernel-start");
    let binary = compile_fixture(&package, "main");
    for cap in [0, 1, 2, 3, 7, 8, 1073741823, 1073741824, i32::MAX] {
        for len in [0, cap / 2, cap] {
            for add in [-1, 0, 1, 2, 9, 1073741823, 1073741824, i32::MAX] {
                let required = i64::from(len) + i64::from(add);
                let mut expected = i64::from(cap);
                if add < 0 || required > i64::from(i32::MAX) {
                    expected = -1;
                } else {
                    while expected < required {
                        expected = (expected * 2).max(1);
                    }
                    if expected > i64::from(i32::MAX) {
                        expected = -1;
                    }
                }
                let out = Command::new(&binary)
                    .args([
                        len.to_string(),
                        cap.to_string(),
                        add.to_string(),
                        expected.to_string(),
                    ])
                    .output()
                    .unwrap();
                assert!(
                    out.status.success(),
                    "{len}/{cap}/{add} -> {expected}: {out:?}"
                );
            }
        }
    }
    assert_eq!(
        Command::new(&binary)
            .args(["0", "0", "1", "2"])
            .status()
            .unwrap()
            .code(),
        Some(1)
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn vec_reserve_traps_invalid_prefix_lengths_and_additions() {
    for (ty, array, len, add) in [
        ("i32", "arrayvl_new i32 1i32", "-1i32", "0i32"),
        ("i32", "arrayvl_new i32 1i32", "2i32", "0i32"),
        ("Rc i32", "arrayvl_new (Rc i32) 1i32", "1i32", "0i32"),
        ("i32", "arrayvl_new i32 1i32", "1i32", "-1i32"),
        ("i32", "arrayvl_new i32 1i32", "1i32", "2147483647i32"),
        ("i32", "arrayvl_new i32 0i32", "0i32", "2147483647i32"),
    ] {
        let source = format!(
            r#"
#use std_core::primitive::vec::Vec;
#use std_core::primitive::vec::vec_reserve;
#use std_core::primitive::vec::vec_free;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::rc::Rc;
#entrypoint main;
#fn main : () {{ #let v = std_core::primitive::vec::vec_from_arrayvl ({ty}) ({array}) {len}; #let v = vec_reserve ({ty}) v {add}; vec_free ({ty}) v; () }}
"#
        );
        let (temp, package) = package(&source, "kernel-start");
        let binary = compile_fixture(&package, "main");
        assert_eq!(
            Command::new(&binary).status().unwrap().signal(),
            Some(4),
            "{ty} {len} {add}"
        );
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn vec_reserve_scalar_widths_leakbox_and_reuse_rejection() {
    for (ty, value, equal) in [
        ("i32", "-2147483648i32", "std_core::primitive::i32::i32_eq"),
        (
            "i64",
            "9223372036854775807i64",
            "std_core::primitive::i64::i64_eq",
        ),
        ("u8", "255u8", "std_core::primitive::u8::u8_eq"),
        ("f32", "1.5f32", "std_core::primitive::f32::f32_eq"),
        ("u32", "4294967295u32", "std_core::primitive::u32::u32_eq"),
        (
            "u64",
            "18446744073709551615u64",
            "std_core::primitive::u64::u64_eq",
        ),
        ("LeakBox i32", "leak_box_new i32 37i32", "leak_equal"),
    ] {
        let source = format!(
            r#"
#use std_core::primitive::leak_box::LeakBox;
#use std_core::primitive::leak_box::leak_box_new;
#use std_core::primitive::leak_box::leak_box_read;
#fn leak_equal : (a : LeakBox i32) -> (b : LeakBox i32) -> bool {{ std_core::primitive::i32::i32_eq (leak_box_read i32 a) (leak_box_read i32 b) }}
#entrypoint main;
#fn main : () #with IO {{
 #let v = std_core::primitive::vec::vec_new ({ty}) 0i32;
 #let v = std_core::primitive::vec::vec_push ({ty}) v ({value});
 #let v = std_core::primitive::vec::vec_reserve ({ty}) v 9i32;
 #let v = std_core::primitive::vec::vec_reserve ({ty}) v 0i32;
 #let (v,x) = std_core::primitive::vec::vec_get ({ty}) v 0i32;
 std_core::primitive::vec::vec_free ({ty}) v;
 #let _ <- IO::sys_exit (#if {equal} x ({value}) {{0i32}} #else {{1i32}}); ()
}}
"#
        );
        let (temp, package) = package(&source, "kernel-start");
        let binary = compile_fixture(&package, "main");
        assert!(Command::new(&binary).status().unwrap().success(), "{ty}");
        cleanup_fixture_binary(&binary);
        let bad = source.replace(
            "#let v = std_core::primitive::vec::vec_reserve",
            "#let reserved = std_core::primitive::vec::vec_reserve",
        );
        fs::write(package.join("src/main.fe"), bad).unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(
            error.contains("ownership") && error.contains("reused"),
            "{error}"
        );
        fs::remove_dir_all(temp).unwrap();
    }
}
