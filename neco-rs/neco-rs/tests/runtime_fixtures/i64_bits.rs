#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    io::Write,
    os::unix::fs::symlink,
    process::{Command, Stdio},
};

fn vectors() -> Vec<[i64; 5]> {
    let values = [
        0,
        1,
        -1,
        i64::MIN,
        i64::MAX,
        0x0123456789abcdef,
        0xfedcba9876543210u64 as i64,
    ];
    let counts = [
        0,
        1,
        31,
        32,
        33,
        63,
        64,
        65,
        127,
        128,
        -1,
        i64::MIN,
        i64::MAX,
    ];
    values
        .into_iter()
        .flat_map(|x| {
            counts.into_iter().map(move |y| {
                let count = (y as u64 & 63) as u32;
                [
                    x,
                    y,
                    x ^ y,
                    (x as u64).wrapping_shl(count) as i64,
                    ((x as u64) >> count) as i64,
                ]
            })
        })
        .collect()
}

fn check(gpu: bool, mode: &str, execute: bool, gpu_literals: bool) {
    let temp = runtime_temp_dir("i64-bits");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    let fixture = repo_root().join("tests/testcases").join(if gpu {
        "i64-bit-operations-cuda"
    } else {
        "i64-bit-operations"
    });
    let libraries = if gpu {
        ", \"native-libraries\": [\"cuda\"]"
    } else {
        ""
    };
    fs::write(package.join("neco-package.json"), format!("{{\"name\":\"i64-bits\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"{libraries}}}")).unwrap();
    let vectors = vectors();
    assert_eq!(vectors.len() * 5, 455);
    let mut checks = String::from("#fn constant_checks : () #with IO {\n");
    for [x, y, a, b, c] in &vectors {
        for (op, expected) in [("xor", a), ("shl", b), ("shr", c)] {
            checks.push_str(&format!("#if i64_eq (i64_{op} {x}i64 {y}i64) {expected}i64 {{}} #else {{ #let _ <- IO::sys_exit 8i32; }};\n"));
        }
    }
    // Additional XOR identities: matching operands, zero, and sign-bit flip.
    for x in [0, 1, -1, i64::MIN, i64::MAX, 0x0123456789abcdef] {
        for (y, expected) in [(x, 0), (0, x), (i64::MIN, x ^ i64::MIN)] {
            checks.push_str(&format!("#if i64_eq (i64_xor {x}i64 {y}i64) {expected}i64 {{}} #else {{ #let _ <- IO::sys_exit 9i32; }};\n"));
        }
    }
    checks.push_str("() }");
    let mut source = fs::read_to_string(fixture.join("src/main.fe"))
        .unwrap()
        .replace("#fn constant_checks : () { () }", &checks)
        .replace("    constant_checks;", "    #let _ <- constant_checks;");
    if gpu_literals {
        let start = source.find("    #let n = 455i32;").unwrap();
        let end = source.find("\n#compile_ptx kernel").unwrap();
        let mut body = String::new();
        for (i, [x, y, _, _, _]) in vectors.iter().enumerate() {
            for (column, op) in [(2, "xor"), (3, "shl"), (4, "shr")] {
                body.push_str(&format!(
                    "    #let view <- device_set view {}i32 (i64_{op} {x}i64 {y}i64);\n",
                    i * 5 + column
                ));
            }
        }
        body.push_str("    view\n}");
        source.replace_range(start..end, &body);
    }
    fs::write(package.join("src/main.fe"), source).unwrap();
    let binary = compile_fixture(&package, "main");
    let cli = temp.join("cli-program");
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
    if gpu {
        let ptx = fs::read_to_string(package.join(".neco/kernel.ptx")).unwrap();
        for instruction in ["xor.b64", "shl.b64", "shr.u64", "and.b64", "cvt.u32.u64"] {
            assert!(ptx.contains(instruction), "missing {instruction}: {ptx}");
        }
        assert!(ptx.contains(", 63;"));
    }
    let input: Vec<_> = vectors
        .iter()
        .flatten()
        .flat_map(|v| v.to_be_bytes())
        .collect();
    if execute {
        for path in [&binary, &cli] {
            let mut child = Command::new(path)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap();
            child.stdin.take().unwrap().write_all(&input).unwrap();
            let output = child.wait_with_output().unwrap();
            assert_eq!(
                output.status.code(),
                Some(0),
                "{mode} GPU={gpu}: {output:?}"
            );
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn i64_bit_vectors_cpu_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        check(false, mode, true, false);
    }
}

#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn i64_bit_vectors_cpu_cuda_agree() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    check(true, "libc-start", true, false);
    check(true, "libc-start", true, true);
}

#[test]
fn i64_bit_ptx_width_and_count_normalization() {
    check(true, "libc-start", false, false);
}
