#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{collections::VecDeque, fs, os::unix::fs::symlink, path::PathBuf, process::Command};

fn prepare(mode: &str, source: Option<&str>) -> PathBuf {
    let temp = runtime_temp_dir("owned-data-structures");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let original = repo_root().join("examples/owned-data-structures");
    fs::copy(
        original.join("neco-package.json"),
        temp.join("neco-package.json"),
    )
    .unwrap();
    for member in ["owned-structures", "owned-structures-example"] {
        fs::create_dir_all(temp.join(member).join("src")).unwrap();
        fs::copy(
            original.join(member).join("neco-package.json"),
            temp.join(member).join("neco-package.json"),
        )
        .unwrap();
        for name in if member == "owned-structures" {
            vec!["lib.fe", "storage.fe"]
        } else {
            vec!["main.fe"]
        } {
            fs::copy(
                original.join(member).join("src").join(name),
                temp.join(member).join("src").join(name),
            )
            .unwrap();
        }
    }
    fs::write(temp.join("owned-structures-example/neco-package.json"), format!(
        "{{\"name\":\"owned-structures-example\",\"dependencies\":{{\"owned-structures\":{{\"workspace\":true}}}},\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}"
    )).unwrap();
    if let Some(source) = source {
        fs::write(temp.join("owned-structures-example/src/main.fe"), source).unwrap();
    }
    temp
}

fn prefix() -> String {
    fs::read_to_string(repo_root().join("tests/owned-data-structures/oracle.fe"))
        .unwrap()
        .split("#use std_core::io::IO;")
        .next()
        .unwrap()
        .into()
}

#[test]
fn owned_data_structures_oracle_both_startups() {
    let source =
        fs::read_to_string(repo_root().join("tests/owned-data-structures/oracle.fe")).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let temp = prepare(mode, Some(&source));
        let binary = compile_fixture(&temp, "main");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                temp.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for kind in [0, 1] {
            for capacity in [0, 1, 3, 7] {
                let mut stack = Vec::<i32>::new();
                let mut queue = VecDeque::<i32>::new();
                let mut rows = Vec::new();
                let mut seed = 0x73c9_184bu32;
                // Empty pops, overfill, repeated drain/refill (many queue wraps), then random.
                let mut ops = vec![1; 3];
                for _ in 0..6 {
                    ops.extend(vec![0; capacity + 2]);
                    ops.extend(vec![1; capacity + 2]);
                }
                for _ in 0..128 {
                    seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
                    ops.push(usize::from(seed & 0x8000_0000 != 0));
                }
                for (index, op) in ops.into_iter().enumerate() {
                    seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
                    let item = match index % 17 {
                        0 => i32::MIN,
                        1 => i32::MAX,
                        _ => seed as i32,
                    };
                    let len = if kind == 0 { stack.len() } else { queue.len() };
                    let (tag, value) = if op == 0 {
                        if len == capacity {
                            (0, 0)
                        } else {
                            if kind == 0 {
                                stack.push(item);
                            } else {
                                queue.push_back(item);
                            }
                            (1, 0)
                        }
                    } else {
                        let popped = if kind == 0 {
                            stack.pop()
                        } else {
                            queue.pop_front()
                        };
                        (i32::from(popped.is_some()), popped.unwrap_or(0))
                    };
                    let len = if kind == 0 { stack.len() } else { queue.len() };
                    rows.extend([
                        op.to_string(),
                        item.to_string(),
                        tag.to_string(),
                        value.to_string(),
                        len.to_string(),
                    ]);
                }
                let mut args = vec![
                    kind.to_string(),
                    capacity.to_string(),
                    (rows.len() / 5).to_string(),
                ];
                args.extend(rows);
                for executable in [&binary, &cli] {
                    let output = Command::new(executable).args(&args).output().unwrap();
                    assert!(
                        output.status.success(),
                        "{mode} {kind} {capacity}: {output:?}"
                    );
                    assert!(
                        output.stdout.is_empty() && output.stderr.is_empty(),
                        "{output:?}"
                    );
                    // A wrong Option tag must fail the comparator.
                    let mut wrong = args.clone();
                    wrong[5] = "1".into();
                    assert_eq!(
                        Command::new(executable)
                            .args(wrong)
                            .status()
                            .unwrap()
                            .code(),
                        Some(1)
                    );
                }
            }
        }
        for kind in ["0", "1"] {
            let correct = [
                kind,
                "1",
                "2",
                "0",
                "2147483647",
                "1",
                "0",
                "1",
                "1",
                "0",
                "1",
                "2147483647",
                "0",
            ];
            assert!(
                Command::new(&binary)
                    .args(correct)
                    .status()
                    .unwrap()
                    .success()
            );
            let mut wrong = correct;
            wrong[11] = "255";
            assert_eq!(
                Command::new(&binary).args(wrong).status().unwrap().code(),
                Some(1)
            );
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn owned_data_structures_sample_and_normal_cleanup() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = prepare(mode, None);
        let binary = compile_fixture(&temp, "main");
        let output = Command::new(&binary).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        let trace = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(trace.status.success(), "{trace:?}");
        let record = String::from_utf8(trace.stdout).unwrap();
        assert!(
            record.contains("\"exit\": 0") && record.contains("\"live\": 0"),
            "{record}"
        );
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn owned_data_structures_reject_owner_misuse() {
    for kind in ["stack", "queue"] {
        for body in [
            format!("#let value = new_{kind} 1i32; {kind}_free value; {kind}_free value;"),
            format!(
                "#let value = new_{kind} 1i32; #let (next, len) = {kind}_len value; {kind}_free next; #let (again, len) = {kind}_len value; {kind}_free again;"
            ),
            format!(
                "#let value = new_{kind} 1i32; #let (next, result) = {kind}_push value 3i32; #let _ = pushed result;"
            ),
        ] {
            let source = format!(
                "{}\n#entrypoint main; #fn main : () {{ {body} () }}",
                prefix()
            );
            let temp = prepare("kernel-start", Some(&source));
            let error = compile_fixture_error(&temp, "main");
            eprintln!("{kind} misuse: {error}");
            assert!(
                error.contains("ownership")
                    && !error.contains("unknown")
                    && (error.contains("reused") || error.contains("unconsumed at exit")),
                "{error}"
            );
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn owned_data_structures_negative_capacity_before_backing_allocation() {
    let mut source = prefix();
    source.push_str("#use std_core::io::IO; #entrypoint main; #fn main : () #with IO {\n");
    for kind in ["stack", "queue"] {
        for cap in [i32::MIN, -1] {
            source.push_str(&format!("#match {kind}_new {cap}i32 {{ Result::err _ _ error => #match error {{ CapacityError::invalid_capacity => (), CapacityError::full => {{ #let _ <- IO::sys_exit 1i32; () }}, }}, Result::ok _ _ value => {{ {kind}_free value; #let _ <- IO::sys_exit 1i32; () }}, }};\n"));
        }
    }
    source.push_str("() }");
    let temp = prepare("kernel-start", Some(&source));
    let binary = compile_fixture(&temp, "main");
    let trace = Command::new("python3")
        .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
        .arg(&binary)
        .args(["0", "0", "--program-only"])
        .output()
        .unwrap();
    assert!(trace.status.success(), "{trace:?}");
    let record = String::from_utf8(trace.stdout).unwrap();
    // Result error shells may allocate, but no array payload (4-byte capacity header).
    assert!(
        record.contains("\"exit\": 0") && record.contains("\"live\": 0"),
        "{record}"
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn owned_data_structures_forged_metadata_traps() {
    use std::os::unix::process::ExitStatusExt;
    for (typ, ctor, args, kind) in [
        ("StackI32", "stack", "2i32 0i32", "stack"), // backing capacity mismatch
        ("StackI32", "stack", "1i32 -1i32", "stack"),
        ("StackI32", "stack", "1i32 2i32", "stack"),
        ("QueueI32", "queue", "1i32 -1i32 0i32 0i32", "queue"),
        ("QueueI32", "queue", "1i32 0i32 1i32 0i32", "queue"),
        ("QueueI32", "queue", "1i32 0i32 0i32 2i32", "queue"),
        ("QueueI32", "queue", "0i32 1i32 0i32 0i32", "queue"),
        ("QueueI32", "queue", "1i32 0i32 0i32 0i32", "queue-valid"),
    ] {
        let kind = kind.strip_suffix("-valid").unwrap_or(kind);
        // Each public entry validates before use, even free/len and empty operations.
        for operation in ["len", "push", "pop", "free"] {
            let action = match operation {
                "len" => format!("#let (value, len) = {kind}_len value; {kind}_free value;"),
                "push" => format!(
                    "#let (value, result) = {kind}_push value 7i32; #let _ = pushed result; {kind}_free value;"
                ),
                "pop" => format!(
                    "#let (value, result) = {kind}_pop value; #let _ = popped result 7i32; {kind}_free value;"
                ),
                _ => format!("{kind}_free value;"),
            };
            let source = format!(
                "{} #use std_core::primitive::array::arrayvl_new; #use std_core::primitive::array::array_set; #use owned_structures::storage::{typ}; #entrypoint main; #fn main : () {{ #let array = array_set (arrayvl_new i32 1i32) 0i32 0i32; #let value = {typ}::{ctor} array {args}; {action} () }}",
                prefix()
            );
            let temp = prepare("kernel-start", Some(&source));
            let output = run_fixture_output(&temp, "main");
            let valid = typ == "QueueI32" && args == "1i32 0i32 0i32 0i32";
            if valid {
                assert!(output.status.success(), "{output:?}");
            } else {
                assert_eq!(
                    output.status.signal(),
                    Some(4),
                    "{typ} {args} {operation}: {output:?}"
                );
            }
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn owned_data_structures_boundary_cycles_release_all_backings() {
    let template =
        fs::read_to_string(repo_root().join("tests/owned-data-structures/oracle.fe")).unwrap();
    let start = template.find("#fn arg :").unwrap();
    let end = template.find("#fn tag :").unwrap();
    for kind in [0, 1] {
        for capacity in [0, 1, 3, 7] {
            let mut values = VecDeque::new();
            let mut rows = Vec::new();
            for round in 0..3 {
                for op in
                    std::iter::repeat_n(0, capacity + 2).chain(std::iter::repeat_n(1, capacity + 2))
                {
                    let item = 1000000 + round;
                    let result = if op == 0 {
                        if values.len() == capacity {
                            None
                        } else {
                            values.push_back(item);
                            Some(0)
                        }
                    } else if kind == 0 {
                        values.pop_back()
                    } else {
                        values.pop_front()
                    };
                    rows.extend([
                        op,
                        item,
                        i32::from(result.is_some()),
                        result.unwrap_or(0),
                        values.len() as i32,
                    ]);
                }
            }
            let mut args = vec![kind, capacity as i32, (rows.len() / 5) as i32];
            args.extend(rows);
            // Same checked runtime loop, with a fixture-only scalar argument provider.
            // This avoids argv allocator noise and keeps the existing observer unchanged.
            let mut provider = String::from("#fn arg : (index : i32) -> i32 #with IO { ");
            for (index, value) in args.into_iter().enumerate() {
                provider.push_str(&format!(
                    "#if i32_eq index {}i32 {{ {value}i32 }} #else ",
                    index + 1
                ));
            }
            provider.push_str("{ -999i32 } }\n");
            let source = format!("{}{}{}", &template[..start], provider, &template[end..]);
            let temp = prepare("kernel-start", Some(&source));
            let binary = compile_fixture(&temp, "main");
            let trace = Command::new("python3")
                .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
                .arg(&binary)
                .args(["0", "0", "--program-only"])
                .output()
                .unwrap();
            assert!(trace.status.success(), "{kind} {capacity}: {trace:?}");
            let record = String::from_utf8(trace.stdout).unwrap();
            assert!(
                record.contains("\"exit\": 0") && record.contains("\"live\": 0"),
                "{record}"
            );
            cleanup_fixture_binary(&binary);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}
