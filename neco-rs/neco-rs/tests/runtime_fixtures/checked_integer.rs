#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, path::Path, process::Command};

fn run(binary: &Path, a: i32, b: i32, operation: u8, expected: Option<i32>) -> i32 {
    let output = Command::new(binary)
        .args([
            a.to_string(),
            b.to_string(),
            operation.to_string(),
            u8::from(expected.is_some()).to_string(),
            expected.unwrap_or(0).to_string(),
        ])
        .output()
        .unwrap();
    assert!(
        output.stdout.is_empty() && output.stderr.is_empty(),
        "{output:?}"
    );
    output.status.code().expect("normal fixture exit")
}

#[test]
fn checked_integer_runtime_vectors_both_startups() {
    // Explicit expectations anchor the oracle, including the product boundary.
    let fixed = [
        (0, 0, 0, Some(0)),
        (i32::MAX, 0, 0, Some(i32::MAX)),
        (i32::MAX, 1, 0, None),
        (i32::MIN, -1, 0, None),
        (i32::MIN, 1, 0, Some(-2147483647)),
        (i32::MIN, i32::MAX, 0, Some(-1)),
        (i32::MIN, 0, 1, Some(0)),
        (i32::MIN, 1, 1, Some(i32::MIN)),
        (i32::MIN, -1, 1, None),
        (46340, 46340, 1, Some(2147395600)),
        (46341, 46341, 1, None),
        (-1073741824, 2, 1, Some(i32::MIN)),
        (-1073741825, 2, 1, None),
        (-46340, 46340, 1, Some(-2147395600)),
        (i32::MIN, i32::MIN, 1, None),
    ];
    let boundaries = [
        i32::MIN,
        i32::MIN + 1,
        -1073741825,
        -1073741824,
        -46341,
        -46340,
        -2,
        -1,
        0,
        1,
        2,
        46340,
        46341,
        1073741823,
        1073741824,
        i32::MAX - 1,
        i32::MAX,
    ];
    let mut pairs: Vec<_> = boundaries
        .into_iter()
        .flat_map(|a| boundaries.into_iter().map(move |b| (a, b)))
        .collect();
    let mut seed = 0x75a4_0193_d2e8_c6bfu64;
    for _ in 0..128 {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        let a = (seed >> 32) as i32;
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        pairs.push((a, (seed >> 32) as i32));
    }
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("checked-integer");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::copy(
            repo_root().join("tests/testcases/checked-integer-arithmetic/src/main.fe"),
            package.join("src/main.fe"),
        )
        .unwrap();
        fs::write(package.join("neco-package.json"), format!(
            "{{\"name\":\"checked-integer\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}"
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
            for &(a, b, op, expected) in &fixed {
                assert_eq!(
                    run(executable, a, b, op, expected),
                    0,
                    "fixed {mode}: {a} {b} {op}"
                );
            }
            for &(a, b) in &pairs {
                for op in [0, 1] {
                    let wide = if op == 0 {
                        i128::from(a) + i128::from(b)
                    } else {
                        i128::from(a) * i128::from(b)
                    };
                    let expected = i32::try_from(wide).ok();
                    assert_eq!(
                        run(executable, a, b, op, expected),
                        0,
                        "{mode}: {a} {b} {op} -> {expected:?}"
                    );
                }
            }
            for (count, expected) in [
                (0, Some(16)),
                (3, Some(28)),
                (536870907, Some(2147483644)),
                (536870908, None),
                (i32::MAX, None),
            ] {
                assert_eq!(run(executable, count, 0, 2, expected), 0);
            }
            // Comparator controls: wrong full-width integer, wrong tag in both directions.
            assert_eq!(run(executable, i32::MAX, 0, 0, Some(255)), 1);
            assert_eq!(run(executable, i32::MAX, 1, 0, Some(i32::MIN)), 1);
            assert_eq!(run(executable, 1, 1, 0, None), 1);
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}
