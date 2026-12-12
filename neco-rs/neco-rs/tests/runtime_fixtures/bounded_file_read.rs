#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

fn package(temp: &std::path::Path, mode: &str, source: &str) -> std::path::PathBuf {
    let p = temp.join("package");
    fs::create_dir_all(p.join("src")).unwrap();
    fs::write(p.join("src/main.fe"), source).unwrap();
    fs::write(p.join("neco-package.json"), format!(
        "{{\"name\":\"bounded-file-read\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}"
    )).unwrap();
    p
}

#[test]
fn bounded_file_read_bytes_errors_both_startups_and_faults() {
    let source =
        fs::read_to_string(repo_root().join("tests/testcases/bounded-file-read/src/main.fe"))
            .unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("bounded-file-read");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let p = package(&temp, mode, &source);
        let binary = compile_fixture(&p, "main");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                p.display().to_string(),
                "-o".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        let input = temp.join("input");
        for size in [0, 1, 2, 4095, 4096, 4097, 8191, 8192, 8193, 12345] {
            let data: Vec<u8> = (0..size).map(|i| (i * 37 % 256) as u8).collect();
            fs::write(&input, &data).unwrap();
            for limit in [
                i32::MIN,
                -1,
                0,
                1,
                4095,
                4096,
                4097,
                8192,
                12344,
                12345,
                12346,
                i32::MAX,
            ] {
                let expected = if limit < 0 {
                    1
                } else if size > limit as usize {
                    4
                } else {
                    0
                };
                for exe in [&binary, &cli] {
                    let out = Command::new(exe)
                        .arg(&input)
                        .arg(limit.to_string())
                        .output()
                        .unwrap();
                    assert_eq!(
                        out.status.code(),
                        Some(expected),
                        "{mode} size={size} limit={limit}: {out:?}"
                    );
                    assert_eq!(
                        out.stdout,
                        if expected == 0 { data.as_slice() } else { &[] }
                    );
                    assert!(out.stderr.is_empty());
                }
            }
        }
        for (path, limit, expected) in [
            (temp.join("missing"), "5", 2),
            (temp.clone(), "5", 21),
            (temp.join("missing"), "-1", 1),
        ] {
            let out = Command::new(&binary).arg(path).arg(limit).output().unwrap();
            assert_eq!(out.status.code(), Some(expected), "{out:?}");
            assert!(out.stdout.is_empty() && out.stderr.is_empty());
        }
        fs::write(
            &input,
            (0..9000).map(|i| (i * 37 % 256) as u8).collect::<Vec<_>>(),
        )
        .unwrap();
        let observer = repo_root().join("tests/testcases/bounded-file-read/trace-file.py");
        for (limit, fault) in [
            ("10000", "normal"),
            ("10000", "short"),
            ("9000", "normal"),
            ("8999", "normal"),
            ("0", "normal"),
            ("-1", "normal"),
            ("10000", "open-error"),
            ("10000", "first:5"),
            ("10000", "first:4"),
            ("10000", "first:11"),
            ("10000", "later:5"),
            ("10000", "later:4"),
            ("10000", "later:11"),
            ("9000", "probe:5"),
            ("9000", "probe:4"),
            ("9000", "probe:11"),
            ("0", "probe:5"),
            ("10000", "eof"),
        ] {
            let output = Command::new("python3")
                .arg(&observer)
                .arg(&binary)
                .arg(&input)
                .args([limit, fault])
                .output()
                .unwrap();
            assert!(
                output.status.success(),
                "{mode} {fault}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
            eprintln!("{}", String::from_utf8_lossy(&output.stdout));
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn bounded_file_read_capacity_arithmetic_uses_production_helper() {
    let temp = runtime_temp_dir("file-capacity");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let production = fs::read_to_string(repo_root().join("std/std_core/src/file.fe")).unwrap();
    let helper = production
        .split("#fn read_file_capacity")
        .nth(1)
        .unwrap()
        .split("#pub #fn read_file_bytes")
        .next()
        .unwrap();
    let fixture =
        fs::read_to_string(repo_root().join("tests/testcases/bounded-file-read/src/main.fe"))
            .unwrap();
    let parse = fixture
        .split("#fn harness_parse_i32")
        .nth(1)
        .unwrap()
        .split("#use std_core::path")
        .next()
        .unwrap();
    let src = format!(
        r#"
#use std_core::io::IO;
#use std_core::string::String;
#use std_core::string::string_len;
#use std_core::string::string_get_u8;
#use std_core::string::string_free;
#fn harness_parse_i32{parse}
#fn capacity{helper}
#entrypoint main;
#fn main : () #with IO {{
 #let a <- IO::arg 1i32; #let b <- IO::arg 2i32;
 #let c <- IO::arg 3i32; #let e <- IO::arg 4i32;
 #let actual = capacity (harness_parse_i32 a) (harness_parse_i32 b) (harness_parse_i32 c);
 #let expected = harness_parse_i32 e;
 #let _ <- IO::sys_exit (#if i32_eq actual expected {{ 0i32 }} #else {{ 1i32 }});
 ()
}}
"#
    );
    let p = package(&temp, "kernel-start", &src);
    let binary = compile_fixture(&p, "main");
    let mut count = 0;
    for maximum in [1, 2, 4095, 4096, 4097, 1073741823, 1073741824, i32::MAX] {
        for cap in [0, 1, maximum / 2, maximum - 1] {
            if cap >= maximum {
                continue;
            }
            for required in [cap + 1, maximum] {
                let expected = (i64::from(cap) * 2)
                    .min(i64::from(maximum))
                    .max(i64::from(required));
                let out = Command::new(&binary)
                    .args([
                        cap.to_string(),
                        required.to_string(),
                        maximum.to_string(),
                        expected.to_string(),
                    ])
                    .output()
                    .unwrap();
                assert!(
                    out.status.success(),
                    "{cap} {required} {maximum} {expected}: {out:?}"
                );
                count += 1;
            }
        }
    }
    assert!(count >= 50);
    assert_eq!(
        Command::new(&binary)
            .args(["0", "1", "1", "2"])
            .status()
            .unwrap()
            .code(),
        Some(1)
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn bounded_file_read_observer_rejects_missing_close_and_separates_fatal_failure() {
    let temp = runtime_temp_dir("file-close-fault");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let source =
        fs::read_to_string(repo_root().join("tests/testcases/bounded-file-read/src/main.fe"))
            .unwrap();
    let production = fs::read_to_string(repo_root().join("std/std_core/src/file.fe")).unwrap();
    // A fixture-only implementation mutation: same reader except the close is
    // omitted. The real public API remains unchanged. The observer must fail.
    let imports = production.split("#pub #type").next().unwrap();
    let body = production.split("// Precondition:").nth(1).unwrap();
    assert_eq!(body.matches("#let _ <- IO::sys_close fd;").count(), 1);
    let broken = format!("{imports}\n// Precondition:{body}")
        .replace("read_file_capacity", "broken_capacity")
        .replace("read_file_bytes", "broken_reader")
        .replace("#let _ <- IO::sys_close fd;", "");
    let bad_main = source.replace(
        "<- read_file_bytes path maximum",
        "<- broken_reader path maximum",
    );
    let p = package(&temp, "kernel-start", &format!("{bad_main}\n{broken}"));
    let rejected = temp.join("missing-close");
    let error = neco_rs::compile_path_to_elf(&p, &rejected).unwrap_err();
    assert!(error.to_string().contains("unconsumed"), "{error}");
    assert!(!rejected.exists());
    fs::write(p.join("src/main.fe"), &source).unwrap();
    let binary = compile_fixture(&p, "main");
    // Corrupt a checked executable after publication to exercise the independent
    // observer: replace one close syscall with getpid, leaving the FD open.
    let mut bytes = fs::read(&binary).unwrap();
    let close = [0x89, 0xc7, 0xb8, 3, 0, 0, 0, 0x0f, 0x05];
    let index = bytes
        .windows(close.len())
        .position(|w| w == close)
        .expect("generated close syscall");
    bytes[index + 3] = 39;
    fs::write(&binary, bytes).unwrap();
    let input = temp.join("input");
    fs::write(&input, b"abc").unwrap();
    let observer = repo_root().join("tests/testcases/bounded-file-read/trace-file.py");
    let output = Command::new("python3")
        .arg(&observer)
        .arg(&binary)
        .arg(&input)
        .args(["3", "normal"])
        .output()
        .unwrap();
    assert!(
        !output.status.success(),
        "missing close must fail observation"
    );
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("unclosed file descriptors"),
        "{output:?}"
    );
    cleanup_fixture_binary(&binary);
    fs::write(p.join("src/main.fe"), &source).unwrap();
    let binary = compile_fixture(&p, "main");
    // A fatal allocation failure in the public reader is observed separately from ordinary errors;
    // no live0 or owner-return promise is made for this non-returning path.
    let output = Command::new("python3")
        .arg(&observer)
        .arg(&binary)
        .arg(&input)
        .args(["3", "alloc-reader"])
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(String::from_utf8_lossy(&output.stdout).contains("\"signal\": 4"));
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
