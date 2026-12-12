use super::support::{repo_root, run_fixture_output, run_fixture_status};

#[test]
fn compiles_and_runs_fn_call_fixture() {
    let root = repo_root().join("tests/testcases/fn-call");
    let status = run_fixture_status(&root, "fn-call");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_true_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_false_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-false");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_else_true_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-else-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_else_false_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-else-false");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_else_if_true_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-else-if-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_else_if_fallback_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-else-if-fallback");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_if_bool_function_condition_fixture() {
    let root = repo_root().join("tests/testcases/if");
    let status = run_fixture_status(&root, "if-bool-function-condition");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_loop_fixture() {
    let root = repo_root().join("tests/testcases/loop");
    let status = run_fixture_status(&root, "loop");
    assert_eq!(status.code(), Some(55));
}

#[test]
fn compiles_and_runs_continue_fixture() {
    let root = repo_root().join("tests/testcases/continue");
    let status = run_fixture_status(&root, "continue");
    assert_eq!(status.code(), Some(50));
}

#[test]
fn compiles_and_runs_match_arm_loop_control_fixture() {
    let root = repo_root().join("tests/testcases/match-arm-loop-control");
    let output = run_fixture_output(&root, "match-arm-loop-control");
    assert_eq!(output.status.code(), Some(2));
    assert_eq!(output.stdout, b"xxx");
    assert!(output.stderr.is_empty());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn match_guards_public_api_cli_and_owner_cleanup() {
    use super::support::*;
    use std::{fs, os::unix::fs::symlink, process::Command};
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("match-guards");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::write(package.join("neco-package.json"), format!(
            "{{\"name\":\"match-guards\",\"native-link-mode\":\"{mode}\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}}"
        )).unwrap();
        fs::copy(
            repo_root().join("tests/testcases/match-guards/src/main.fe"),
            package.join("src/main.fe"),
        )
        .unwrap();
        let api = compile_fixture(&package, "main");
        let cli = temp.join("cli/main");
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
            assert_eq!(output.status.code(), Some(37));
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let trace = repo_root().join("tests/testcases/owned-memory/trace.py");
        let output = Command::new("python3")
            .arg(trace)
            .arg(&api)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        let report = String::from_utf8(output.stdout).unwrap();
        assert!(report.contains("\"exit\": 37"), "{report}");
        assert!(report.contains("\"live\": 0"), "{report}");
        eprintln!("MATCH GUARDS {mode}: {report}");
        // Two Rc objects and three linear ADT shells. Peeking/guard failure
        // must not add allocations, frees or retain/release operations.
        assert!(
            report.contains("\"allocations\": 5") && report.contains("\"frees\": 5"),
            "{report}"
        );
        let counts = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
            .arg(&api)
            .args(["32", "--program-only"])
            .output()
            .unwrap();
        assert!(counts.status.success(), "{counts:?}");
        let counts = String::from_utf8(counts.stdout).unwrap();
        for (field, value) in [("initializes", 2), ("retains", 0), ("releases", 2)] {
            assert!(
                counts.contains(&format!("\"{field}\": {value}")),
                "{counts}"
            );
        }
        eprintln!("MATCH GUARDS RC {mode}: {counts}");
        // The zero and positive integer shells are freed by choose before
        // the next call. Only keep, then keep + the new Rc, remain live.
        for (index, live) in [0, 1, 1, 1, 2].into_iter().enumerate() {
            let fail = index + 1;
            let trace = repo_root().join("tests/testcases/owned-memory/trace.py");
            let output = Command::new("python3")
                .arg(trace)
                .arg(&api)
                .arg(fail.to_string())
                .arg(live.to_string())
                .arg("--program-only")
                .output()
                .unwrap();
            assert!(output.status.success(), "fault {mode}/{fail}: {output:?}");
            let report = String::from_utf8(output.stdout).unwrap();
            assert!(report.contains("\"exit\": 101"), "{report}");
        }
        cleanup_fixture_binary(&api);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn nested_match_patterns_public_api_cli_and_owner_cleanup() {
    use super::support::*;
    use std::{fs, os::unix::fs::symlink, process::Command};
    for mode in ["kernel-start", "libc-start"] {
        for guard_success in [true, false] {
            let temp = runtime_temp_dir("nested-match-patterns");
            symlink(repo_root().join("std"), temp.join("std")).unwrap();
            let package = temp.join("package");
            fs::create_dir_all(package.join("src")).unwrap();
            fs::write(package.join("neco-package.json"), format!(
            "{{\"name\":\"nested-match-patterns\",\"native-link-mode\":\"{mode}\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}}"
        )).unwrap();
            let source = fs::read_to_string(
                repo_root().join("tests/testcases/nested-match-patterns/src/main.fe"),
            )
            .unwrap();
            let source = if guard_success {
                source
            } else {
                source.replace("#if i32_eq n 30i32", "#if false")
            };
            fs::write(package.join("src/main.fe"), source).unwrap();
            let api = compile_fixture(&package, "main");
            let cli = temp.join("cli/main");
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
                assert_eq!(output.status.code(), Some(37));
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
            let trace = repo_root().join("tests/testcases/owned-memory/trace.py");
            let output = Command::new("python3")
                .arg(trace)
                .arg(&api)
                .args(["0", "0", "--program-only"])
                .output()
                .unwrap();
            assert!(output.status.success(), "{mode}: {output:?}");
            let report = String::from_utf8(output.stdout).unwrap();
            assert!(report.contains("\"exit\": 37"), "{report}");
            assert!(report.contains("\"live\": 0"), "{report}");
            eprintln!("NESTED PATTERNS {mode}/guard={guard_success}: {report}");
            // Array, Vec, String, Rc and Choice shell; candidate failure must
            // preserve all owners without allocating, freeing or retaining.
            assert!(
                report.contains("\"allocations\": 5") && report.contains("\"frees\": 5"),
                "{report}"
            );
            let counts = Command::new("python3")
                .arg(repo_root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
                .arg(&api)
                .args(["32", "--program-only"])
                .output()
                .unwrap();
            assert!(counts.status.success(), "{counts:?}");
            let counts = String::from_utf8(counts.stdout).unwrap();
            for (field, value) in [("initializes", 1), ("retains", 0), ("releases", 1)] {
                assert!(
                    counts.contains(&format!("\"{field}\": {value}")),
                    "{counts}"
                );
            }
            eprintln!("NESTED PATTERNS RC {mode}/guard={guard_success}: {counts}");
            // Construction precedes decomposition: each earlier allocation is live
            // at the next site. Fatal failures keep the existing cleanup boundary.
            for (index, live) in [0, 1, 2, 3, 4].into_iter().enumerate() {
                let fail = index + 1;
                let trace = repo_root().join("tests/testcases/owned-memory/trace.py");
                let output = Command::new("python3")
                    .arg(trace)
                    .arg(&api)
                    .arg(fail.to_string())
                    .arg(live.to_string())
                    .arg("--program-only")
                    .output()
                    .unwrap();
                assert!(output.status.success(), "fault {mode}/{fail}: {output:?}");
                let report = String::from_utf8(output.stdout).unwrap();
                // Array allocation traps with SIGILL; heap shells use exit101.
                let termination = if fail == 1 {
                    "\"signal\": 4"
                } else {
                    "\"exit\": 101"
                };
                assert!(report.contains(termination), "{report}");
            }
            cleanup_fixture_binary(&api);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn match_guards_copy_fields_reject_invalid_owners_via_api_cli() {
    use super::support::*;
    use std::{fs, os::unix::fs::symlink};
    let cases = [
        (
            "linear-use",
            "#match (37i32, rc_new i32 0i32) { (n,r) #if { rc_release i32 r; true } => n, (n,r) => { rc_release i32 r; n }, }",
            "moved",
        ),
        (
            "whole-aggregate",
            "#match (37i32, rc_new i32 0i32) { pair #if yes pair => { #let (n,r) = pair; rc_release i32 r; n }, (n,r) => { rc_release i32 r; n }, }",
            "moved",
        ),
        (
            "discard",
            "#match (37i32, rc_new i32 0i32) { (n,_) #if true => n, (n,r) => { rc_release i32 r; n }, }",
            "discard",
        ),
        (
            "missing-consumption",
            "#match (37i32, rc_new i32 0i32) { (n,r) #if true => n, (n,r) => { rc_release i32 r; n }, }",
            "live",
        ),
        (
            "unselected",
            "#match (37i32, rc_new i32 0i32) { (n,r) #if false => { rc_release i32 r; true }, (n,r) => { rc_release i32 r; n }, }",
            "expected bool, got i32",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (label, body, expected) in cases {
            let temp = runtime_temp_dir("copy-field-guard-reject");
            symlink(repo_root().join("std"), temp.join("std")).unwrap();
            let root = temp.join("package");
            fs::create_dir_all(root.join("src")).unwrap();
            fs::write(root.join("neco-package.json"), format!("{{\"name\":\"guard-reject\",\"native-link-mode\":\"{mode}\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}}")).unwrap();
            fs::write(root.join("src/main.fe"), format!("#use std_core::primitive::rc::Rc; #use std_core::primitive::rc::rc_new; #use std_core::primitive::rc::rc_release; #fn yes : (pair : (i32,Rc i32)) -> bool {{ #let (n,r) = pair; rc_release i32 r; true }} #fn unused : (u : ()) -> i32 {{ {body} }} #entrypoint main; #fn main : () {{ () }}")).unwrap();
            let output = temp.join("rejected");
            let api = neco_rs::compile_path_to_elf(&root, &output)
                .unwrap_err()
                .to_string();
            let cli = neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                root.display().to_string(),
                "-o".into(),
                output.display().to_string(),
            ])
            .unwrap_err()
            .to_string();
            assert_eq!(api, cli, "{mode}/{label}");
            assert!(api.contains(expected), "{mode}/{label}: {api}");
            assert!(!output.exists());
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn match_guards_copy_fields_require_abstract_copy_evidence() {
    use super::support::*;
    use std::{fs, os::unix::fs::symlink, process::Command};
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("copy-field-guard-generic");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let root = temp.join("package");
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(root.join("neco-package.json"), format!("{{\"name\":\"guard-generic\",\"native-link-mode\":\"{mode}\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}}")).unwrap();
        let source = "#use std_core::Copy; #use std_core::primitive::rc::Rc; #use std_core::primitive::rc::rc_new; #use std_core::primitive::rc::rc_release;
            #fn yes : (t : Type[0]) -> (x : t) -> bool #requires Copy t { true }
            #fn choose : (t : Type[0]) -> (pair : (t,Rc i32)) -> i32 #requires Copy t { #match pair { (x,r) #if yes t x => { rc_release i32 r; 37i32 }, (x,r) => { rc_release i32 r; 0i32 }, } }
            #entrypoint main; #fn main : () #with IO { #let n = choose i32 (0i32, rc_new i32 1i32); #let _ : () <- IO::sys_exit n; () }";
        fs::write(root.join("src/main.fe"), source).unwrap();
        let api = compile_fixture(&root, "generic");
        let cli = temp.join("cli");
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            root.display().to_string(),
            "-o".into(),
            cli.display().to_string(),
        ])
        .unwrap();
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for binary in [&api, &cli] {
            assert_eq!(Command::new(binary).status().unwrap().code(), Some(37));
        }
        fs::write(
            root.join("src/main.fe"),
            source.replace("-> i32 #requires Copy t", "-> i32"),
        )
        .unwrap();
        let output = temp.join("rejected");
        let api_error = neco_rs::compile_path_to_elf(&root, &output)
            .unwrap_err()
            .to_string();
        let cli_error = neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            root.display().to_string(),
            "-o".into(),
            output.display().to_string(),
        ])
        .unwrap_err()
        .to_string();
        assert_eq!(api_error, cli_error);
        assert!(
            api_error.contains("moved") || api_error.contains("unsatisfied"),
            "{api_error}"
        );
        assert!(!output.exists());
        cleanup_fixture_binary(&api);
        fs::remove_dir_all(temp).unwrap();
    }
}
