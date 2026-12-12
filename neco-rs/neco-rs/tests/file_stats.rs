#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::{compile_path_to_elf, run_cli};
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
fn observe(exe: &Path, input: &Path, limit: &str, mode: &str, helper: bool) {
    let mut command = Command::new("python3");
    command
        .arg(root().join("tests/file-stats/trace.py"))
        .arg(exe)
        .arg(input)
        .args([limit, mode]);
    if helper {
        command.arg("helper");
    }
    let out = command.output().unwrap();
    assert!(out.status.success(), "mode={mode} helper={helper}: {out:?}");
    eprint!("{}", String::from_utf8_lossy(&out.stdout));
}
#[test]
fn file_stats_bytes_lines_limits_and_arguments_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = Temp::new("file-stats");
        let exe = temp.package(
            "stats",
            &root().join("examples/file-stats/src/main.fe"),
            mode,
        );
        let cli = temp.0.join("cli");
        assert_eq!(
            run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                temp.0.join("stats").display().to_string(),
                "-o".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&exe).unwrap(), fs::read(&cli).unwrap());
        let input = temp.0.join("input");
        let name = input.to_str().unwrap();
        let mut cases = vec![
            b"".to_vec(),
            b"a".to_vec(),
            b"a\nb\n".to_vec(),
            b"a\nb".to_vec(),
            b"\r\n\r\n".to_vec(),
            "猫\n犬".as_bytes().to_vec(),
            vec![0, 255, 10, 0, 128],
        ];
        for size in [4095, 4096, 4097, 8192, 8193, 16385] {
            cases.push((0..size).map(|i| (i * 37 % 256) as u8).collect());
            cases.push(vec![b'x'; size]);
        }
        for data in cases {
            fs::write(&input, &data).unwrap();
            let expected = format!(
                "{{\"bytes\":{},\"lines\":{}}}\n",
                data.len(),
                data.iter().filter(|&&b| b == b'\n').count()
            );
            run(&exe, &[name], 0, expected.as_bytes());
            for limit in [
                0,
                data.len(),
                data.len().saturating_sub(1),
                data.len() + 1,
                i32::MAX as usize,
            ] {
                let text = limit.to_string();
                let code = if data.len() > limit { 4 } else { 0 };
                run(
                    &exe,
                    &[name, &text],
                    code,
                    if code == 0 { expected.as_bytes() } else { b"" },
                );
            }
        }
        for args in [
            vec![],
            vec![""],
            vec![name, "-1"],
            vec![name, "2147483648"],
            vec![name, ""],
            vec![name, "1x"],
            vec![name, " 1"],
            vec![name, "0", "extra"],
        ] {
            run(&exe, &args, 64, b"");
        }
        run(&exe, &[temp.0.join("missing").to_str().unwrap()], 1, b"");
        run(&exe, &[temp.0.to_str().unwrap()], 2, b"");
        fs::write(&input, b"abc\n").unwrap();
        run(&exe, &[name, "+4"], 0, b"{\"bytes\":4,\"lines\":1}\n");
    }
}
#[test]
fn file_stats_faults_and_owner_cleanup_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = Temp::new("file-stats-faults");
        let exe = temp.package(
            "stats",
            &root().join("examples/file-stats/src/main.fe"),
            mode,
        );
        let input = temp.0.join("input");
        fs::write(
            &input,
            (0..257).map(|i| (i * 37 % 256) as u8).collect::<Vec<_>>(),
        )
        .unwrap();
        for fault in [
            "normal",
            "short",
            "open-error",
            "read-error",
            "read-eintr",
            "read-again",
            "read-later",
            "read-eof",
            "close-error",
            "close-eintr",
            "read-close-error",
            "write-error",
            "write-zero",
            "write-eintr",
            "write-again",
            "write-later",
            "write-zero-later",
        ] {
            observe(&exe, &input, "1000", fault, false);
        }
        for reject in [
            "invalid-limit",
            "invalid-number",
            "empty-path",
            "missing-path",
            "no-args",
            "extra-arg",
        ] {
            observe(&exe, &input, "1000", reject, false);
        }
        observe(&exe, &input, "257", "read-probe", false);
        for limit in ["0", "256", "257"] {
            observe(&exe, &input, limit, "normal", false);
        }
    }
}
#[test]
fn standard_write_contract_and_fault_progress_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = Temp::new("standard-write");
        let exe = temp.package(
            "writer",
            &root().join("tests/write-all-standard/main.fe"),
            mode,
        );
        for variant in ["0", "1", "2"] {
            run(&exe, &[variant], 0, b"");
        }
        let input = temp.0.join("unused-input");
        fs::write(&input, b"").unwrap();
        for fault in [
            "normal",
            "short",
            "invalid-negative",
            "invalid-large",
            "empty",
            "write-error",
            "write-zero",
            "write-eintr",
            "write-again",
            "write-later",
            "write-zero-later",
        ] {
            observe(&exe, &input, "0", fault, true);
        }
    }
}
