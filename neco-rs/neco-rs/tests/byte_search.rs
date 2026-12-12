#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::compile_path_to_elf;
use std::{
    fs,
    os::unix::fs::symlink,
    path::{Path, PathBuf},
    process::Command,
};
fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
struct Temp(PathBuf);
impl Temp {
    fn new(label: &str) -> Self {
        let stamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path =
            std::env::temp_dir().join(format!("felis-{label}-{}-{stamp}", std::process::id()));
        fs::create_dir(&path).unwrap();
        symlink(root().join("std").canonicalize().unwrap(), path.join("std")).unwrap();
        Self(path)
    }
    fn package(&self, name: &str, source: &Path, mode: &str) -> PathBuf {
        let p = self.0.join(name);
        fs::create_dir_all(p.join("src")).unwrap();
        fs::copy(source, p.join("src/main.fe")).unwrap();
        fs::write(p.join("neco-package.json"), format!("{{\"name\":\"{name}\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}")).unwrap();
        let exe = p.join("main");
        compile_path_to_elf(&p, &exe).unwrap();
        exe
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn run(exe: &Path, args: &[&str], code: i32, stdout: &[u8]) {
    let out = Command::new(exe).args(args).output().unwrap();
    assert_eq!(out.status.code(), Some(code), "args={args:?}: {out:?}");
    assert_eq!(out.stdout, stdout, "args={args:?}");
    assert!(out.stderr.is_empty(), "{out:?}");
}
fn record(file: usize, matches: usize) -> String {
    format!("{{\"file\":{file},\"matches\":{matches}}}\n")
}
fn count(data: &[u8], pattern: &[u8]) -> usize {
    data.windows(pattern.len())
        .filter(|bytes| *bytes == pattern)
        .count()
}
#[test]
fn byte_search_streaming_boundaries_arguments_and_partial_failure() {
    use std::os::unix::ffi::OsStringExt;
    for mode in ["kernel-start", "libc-start"] {
        let temp = Temp::new("byte-search");
        let exe = temp.package(
            "search",
            &root().join("examples/byte-search/src/main.fe"),
            mode,
        );
        let input = temp.0.join("input");
        let name = input.to_str().unwrap();
        let patterns = ["a", "aba", "aaaa", "ababac", "猫", "\n", "\r\n"];
        let mut cases = vec![
            b"".to_vec(),
            b"a".to_vec(),
            b"ababa".to_vec(),
            b"aaaaaa".to_vec(),
            b"ababababacababac".to_vec(),
            "猫猫\n犬猫".as_bytes().to_vec(),
            vec![0, 255, 10, 0, 128],
        ];
        for size in [4095, 4096, 4097, 8192, 8193, 16385] {
            cases.push((0..size).map(|i| b"abacaba\r\n"[i % 9]).collect());
            cases.push(vec![b'a'; size]);
        }
        for data in cases {
            fs::write(&input, &data).unwrap();
            for pattern in patterns {
                let output = record(1, count(&data, pattern.as_bytes()));
                run(&exe, &[pattern, "2147483647", name], 0, output.as_bytes());
            }
            let limit = data.len().to_string();
            run(
                &exe,
                &["aba", &limit, name],
                0,
                record(1, count(&data, b"aba")).as_bytes(),
            );
            if !data.is_empty() {
                run(&exe, &["aba", &(data.len() - 1).to_string(), name], 4, b"");
                run(&exe, &["aba", "0", name], 4, b"");
            }
        }
        // Both the pattern and input can be non-UTF-8. argv cannot contain NUL.
        fs::write(&input, [255, 255, 0, 255]).unwrap();
        let out = Command::new(&exe)
            .arg(std::ffi::OsString::from_vec(vec![255]))
            .args(["4", name])
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(0));
        assert_eq!(out.stdout, record(1, 3).as_bytes());
        assert!(out.stderr.is_empty());
        // Exact 256-byte pattern across the fixed read boundary and with overlap.
        let pattern = "a".repeat(256);
        let data = vec![b'a'; 4352];
        fs::write(&input, &data).unwrap();
        run(
            &exe,
            &[&pattern, "4352", name],
            0,
            record(1, 4097).as_bytes(),
        );
        // Match state resets at file boundaries; duplicate paths are independent.
        fs::write(&input, b"ab").unwrap();
        let second = temp.0.join("second");
        fs::write(&second, b"abaaba").unwrap();
        let next = second.to_str().unwrap();
        run(
            &exe,
            &["aba", "6", name, next, name],
            0,
            format!("{}{}{}", record(1, 0), record(2, 2), record(3, 0)).as_bytes(),
        );
        let mut args = vec!["aba", "6"];
        args.extend(std::iter::repeat_n(next, 12));
        let expected: String = (1..=12).map(|i| record(i, 2)).collect();
        run(&exe, &args, 0, expected.as_bytes());
        let missing = temp.0.join("missing");
        run(
            &exe,
            &["aba", "6", name, missing.to_str().unwrap(), next],
            1,
            record(1, 0).as_bytes(),
        );
        run(
            &exe,
            &["aba", "2", name, next, name],
            4,
            record(1, 0).as_bytes(),
        );
        run(
            &exe,
            &["aba", "6", name, temp.0.to_str().unwrap(), next],
            2,
            record(1, 0).as_bytes(),
        );
        for args in [
            vec![],
            vec!["aba"],
            vec!["aba", "6"],
            vec!["", "6", name],
            vec!["aba", "-1", name],
            vec!["aba", "2147483648", name],
            vec!["aba", "", name],
            vec!["aba", "1x", name],
            vec!["aba", " 1", name],
            vec!["aba", "6", ""],
            vec!["aba", "6", name, ""],
            vec!["aba", "6", name, next, ""],
        ] {
            run(&exe, &args, 64, b"");
        }
        run(&exe, &[&"a".repeat(257), "6", name], 64, b"");
        fs::write(&input, b"").unwrap();
        for zero in ["0", "+0", "-0", "000"] {
            run(&exe, &["a", zero, name], 0, record(1, 0).as_bytes());
        }
        // Literal option-like paths and embedded newlines do not enter the JSON.
        for literal in ["-", "--help", "quote\"\npath"] {
            fs::write(temp.0.join(literal), b"aa").unwrap();
            let out = Command::new(&exe)
                .current_dir(&temp.0)
                .args(["a", "+02", literal])
                .output()
                .unwrap();
            assert_eq!(out.status.code(), Some(0));
            assert_eq!(out.stdout, record(1, 2).as_bytes());
        }
    }
}
#[test]
fn byte_search_injected_faults_owner_and_descriptor_cleanup() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = Temp::new("byte-search-faults");
        let exe = temp.package(
            "search",
            &root().join("examples/byte-search/src/main.fe"),
            mode,
        );
        let input = temp.0.join("input");
        fs::write(&input, b"ababa\0ababacaba\xffaba").unwrap();
        for fault in [
            "normal",
            "short",
            "open-error",
            "read-error",
            "read-eintr",
            "read-again",
            "read-later",
            "read-eof",
            "read-probe",
            "close-error",
            "close-eintr",
            "read-close-error",
            "write-error",
            "write-zero",
            "write-eintr",
            "write-again",
            "write-later",
            "write-zero-later",
            "invalid-limit",
            "invalid-number",
            "empty-pattern",
            "long-pattern",
            "empty-path",
            "no-args",
            "missing-path",
            "limit",
            "limit-close-error",
        ] {
            let out = Command::new("python3")
                .arg(root().join("tests/byte-search/trace.py"))
                .arg(&exe)
                .arg(&input)
                .arg(fault)
                .output()
                .unwrap();
            assert!(
                out.status.success(),
                "startup={mode} fault={fault}: {out:?}"
            );
            eprint!("{}", String::from_utf8_lossy(&out.stdout));
        }
    }
}
