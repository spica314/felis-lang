use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

fn field(report: &str, name: &str) -> usize {
    report
        .split_once(&format!("\"{name}\": "))
        .unwrap()
        .1
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}
fn check(source: &str, mode: &str) {
    let dir = runtime_temp_dir("byte-bpe");
    symlink(repo_root().join("std"), dir.join("std")).unwrap();
    fs::copy(
        repo_root().join("tests/byte-bpe").join(source),
        dir.join("main.fe"),
    )
    .unwrap();
    fs::write(dir.join("neco-package.json"),format!(r#"{{"name":"byte-bpe","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
    let binary = compile_fixture(&dir, "byte-bpe");
    let cli = dir.join("cli");
    assert_eq!(
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            dir.display().to_string(),
            "--output".into(),
            cli.display().to_string()
        ])
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
    let out = Command::new(&cli).output().unwrap();
    assert!(out.status.success(), "{source} {mode}: {out:?}");
    let trace = |site: usize, live: usize, sites: bool| {
        let mut command = Command::new("python3");
        command
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .arg(site.to_string())
            .arg(live.to_string())
            .arg("--program-only");
        if sites {
            command.arg("--allocation-sites");
        }
        let out = command.output().unwrap();
        assert!(out.status.success(), "{source} {mode}: {out:?}");
        out
    };
    let normal = trace(0, 0, true);
    let report = String::from_utf8(normal.stdout).unwrap();
    assert_eq!(field(&report, "exit"), 0);
    assert_eq!(field(&report, "live"), 0);
    assert_eq!(field(&report, "allocations"), field(&report, "frees"));
    let sites = String::from_utf8(normal.stderr).unwrap();
    assert_eq!(sites.lines().count(), field(&report, "allocations"));
    for line in sites.lines() {
        let nums = line
            .strip_prefix("allocation-site ")
            .unwrap()
            .split_whitespace()
            .map(|s| s.parse::<usize>().unwrap())
            .collect::<Vec<_>>();
        let fault = trace(nums[0], nums[1], false);
        let report = String::from_utf8(fault.stdout).unwrap();
        assert_eq!(field(&report, "attempts"), nums[0]);
        assert_eq!(field(&report, "live"), nums[1]);
        if report.contains("\"signal\"") {
            assert_eq!(field(&report, "signal"), 4);
        } else {
            assert_eq!(field(&report, "exit"), 101);
        }
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn byte_bpe_valid_kernel() {
    check("main.fe", "kernel-start");
}

#[test]
fn byte_bpe_valid_libc() {
    check("main.fe", "libc-start");
}

#[test]
fn byte_bpe_invalid_kernel() {
    check("invalid.fe", "kernel-start");
}

#[test]
fn byte_bpe_invalid_libc() {
    check("invalid.fe", "libc-start");
}

#[test]
fn byte_bpe_representation_and_ownership_rejections() {
    let dir = runtime_temp_dir("byte-bpe-reject");
    symlink(repo_root().join("std"), dir.join("std")).unwrap();
    fs::write(
        dir.join("neco-package.json"),
        r#"{"name":"byte-bpe-reject","felis-bin-entrypoints":["main.fe"]}"#,
    )
    .unwrap();
    for (bad, diagnostic) in [
        ("#fn lose : (t : ByteBpe) -> () { () }", "ownership"),
        (
            "#fn duplicate : (t : ByteBpe) -> (ByteBpe,ByteBpe) { (t,t) }",
            "ownership",
        ),
        ("#use std_tokenizers::byte_bpe::ByteBpe::table;", "private"),
        (
            "#use std_tokenizers::byte_bpe::ByteBpe::table #as forged;",
            "private",
        ),
        (
            "#pub #use std_tokenizers::byte_bpe::ByteBpe::table;",
            "private",
        ),
        (
            "#use std_core::primitive::array::arrayvl_new; #fn forge : () -> ByteBpe { ByteBpe::table (arrayvl_new i32 0i32) (arrayvl_new u8 0i32) (arrayvl_new i32 0i32) (arrayvl_new i32 0i32) 1i32 0i32 }",
            "private",
        ),
    ] {
        fs::write(dir.join("main.fe"),format!("#use std_tokenizers::byte_bpe::ByteBpe;\n#entrypoint main;\n#fn main : () {{ () }}\n{bad}\n")).unwrap();
        eprintln!("BPE rejection control: {bad}");
        let error = compile_fixture_error(&dir, "byte-bpe-reject");
        assert!(error.contains(diagnostic), "{error}");
    }
    fs::remove_dir_all(dir).unwrap();
}
