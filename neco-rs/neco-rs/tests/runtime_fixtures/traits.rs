#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

#[test]
fn trait_contracts_have_no_runtime_artifacts_in_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("trait-declarations");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        let fixture = repo_root().join("tests/testcases/trait-declarations");
        let manifest = fs::read_to_string(fixture.join("neco-package.json")).unwrap();
        fs::write(
            package.join("neco-package.json"),
            manifest.replacen(
                "{",
                &format!("{{\n    \"native-link-mode\": \"{mode}\","),
                1,
            ),
        )
        .unwrap();
        for source in ["main.fe", "contracts.fe", "facade.fe", "foreign.fe"] {
            fs::copy(
                fixture.join("src").join(source),
                package.join("src").join(source),
            )
            .unwrap();
        }
        let api = compile_fixture(&package, "main");
        let cli = temp.join("cli/trait-declarations");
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
        let bytes = fs::read(&api).unwrap();
        let ptx = fs::read(package.join(".neco/kernel.ptx")).unwrap();
        assert!(!ptx.is_empty());
        assert_eq!(bytes, fs::read(&cli).unwrap());
        assert_eq!(ptx, fs::read(package.join(".neco/kernel.ptx")).unwrap());
        for binary in [&api, &cli] {
            let output = Command::new(binary).output().unwrap();
            assert_eq!(output.status.code(), Some(37));
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        cleanup_fixture_binary(&api);
        // Remove only compile-time contracts and imports. Ordinary function,
        // local shadowing, nominal type and module declarations stay the same.
        for source in ["main.fe", "contracts.fe", "facade.fe", "foreign.fe"] {
            let path = package.join("src").join(source);
            let text = fs::read_to_string(&path).unwrap();
            fs::write(
                path,
                text.lines()
                    .filter(|line| {
                        !line.contains("#trait ")
                            && !line.contains("::Duplicate;")
                            && !line.contains("::Inspect;")
                    })
                    .collect::<Vec<_>>()
                    .join("\n")
                    + "\n",
            )
            .unwrap();
        }
        // Keep the otherwise empty facade a syntactically valid source file.
        fs::write(
            package.join("src/facade.fe"),
            "#use std_core::primitive::i32::i32;\n",
        )
        .unwrap();
        let plain = compile_fixture(&package, "main");
        assert_eq!(
            bytes,
            fs::read(&plain).unwrap(),
            "contracts changed runtime ELF in {mode}"
        );
        assert_eq!(ptx, fs::read(package.join(".neco/kernel.ptx")).unwrap());
        cleanup_fixture_binary(&plain);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn public_compiler_rejects_malformed_or_unresolved_traits() {
    let temp = runtime_temp_dir("trait-unavailable");
    fs::create_dir(temp.join("src")).unwrap();
    fs::write(
        temp.join("neco-package.json"),
        r#"{"name":"trait-unavailable","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    for source in [
        "#impl Duplicate i32 { #fn duplicate : (x : i32) -> (i32,i32) { (x,x) } }",
        "#fn f : (t : Type[0]) #requires Duplicate t -> t { () }",
        "#trait Duplicate : (t : Type[0]) -> Type[0] { duplicate : t -> t { () }, }",
    ] {
        fs::write(
            temp.join("src/main.fe"),
            format!("{source}\n#entrypoint main; #fn main : () {{ () }}"),
        )
        .unwrap();
        let error = neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            temp.display().to_string(),
            "--output".into(),
            temp.join("rejected").display().to_string(),
        ])
        .unwrap_err();
        assert!(!error.to_string().is_empty());
        assert!(!temp.join("rejected").exists());
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn static_trait_calls_propagate_constraints_and_recurse() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("trait-implementations");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        let fixture = repo_root().join("tests/testcases/trait-implementations");
        fs::write(package.join("neco-package.json"),format!(r#"{{"name":"trait-implementations","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        for source in ["main.fe", "contracts.fe", "facade.fe"] {
            fs::copy(
                fixture.join("src").join(source),
                package.join("src").join(source),
            )
            .unwrap();
        }
        let binary = compile_fixture(&package, "main");
        let output = Command::new(&binary).output().unwrap();
        assert_eq!(output.status.code(), Some(37));
        assert!(output.stdout.is_empty() && output.stderr.is_empty());
        let ptx = fs::read(package.join(".neco/kernel.ptx")).unwrap();
        assert!(String::from_utf8_lossy(&ptx).contains("add.s32"));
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
        assert_eq!(ptx, fs::read(package.join(".neco/kernel.ptx")).unwrap());
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn static_trait_methods_launch_on_cuda() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    let status = run_fixture_status(
        &repo_root().join("tests/testcases/trait-ptx-launch"),
        "main",
    );
    assert_eq!(status.code(), Some(0));
}

#[test]
fn clone_copy_standard_values_and_owned_clones() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("clone-copy-startups");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        for fixture in ["clone-copy-traits", "clone-owned-cleanup"] {
            let package = temp.join(fixture);
            fs::create_dir_all(package.join("src")).unwrap();
            fs::copy(
                repo_root()
                    .join("tests/testcases")
                    .join(fixture)
                    .join("src/main.fe"),
                package.join("src/main.fe"),
            )
            .unwrap();
            fs::write(package.join("neco-package.json"),format!(r#"{{"name":"{fixture}","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
            let binary = compile_fixture(&package, "main");
            let output = Command::new(&binary).output().unwrap();
            assert_eq!(output.status.code(), Some(0));
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
            let cli = temp.join(format!("{fixture}-cli"));
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string(),
            ])
            .unwrap();
            assert_eq!(fs::read(&binary).unwrap(), fs::read(cli).unwrap());
            if fixture == "clone-copy-traits" {
                let ptx = fs::read_to_string(package.join(".neco/gpu_clone.ptx")).unwrap();
                assert!(ptx.contains("add.s32"));
                assert!(!ptx.contains("$trait$"));
            }
            cleanup_fixture_binary(&binary);
        }
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn clone_copy_rejects_ownership_bypasses() {
    for (fixture, diagnostic) in [
        ("clone-reject-owner-reuse", "moved"),
        ("copy-reject-owned", "structurally Copy"),
        ("clone-reject-copy-conflict", "conflicts"),
    ] {
        let error =
            compile_fixture_error(&repo_root().join("tests/testcases").join(fixture), "main");
        assert!(error.contains(diagnostic), "{fixture}: {error}");
    }
}

#[test]
fn clone_copy_unused_branches_constraints_and_payloads_are_checked() {
    let temp = runtime_temp_dir("clone-copy-rejections");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"clone-copy-rejections","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let imports =
        fs::read_to_string(repo_root().join("tests/testcases/clone-copy-traits/src/main.fe"))
            .unwrap();
    let imports = imports.split("#fn duplicate").next().unwrap();
    for (source, diagnostic) in [
        (
            "#fn unused : (t : Type[0]) -> (a : ArrayVL t) -> (x : t) -> (ArrayVL t,t,t) { (a,x,x) }",
            "moved",
        ),
        (
            "#fn unused : (t : Type[0]) -> (a : ArrayVL t) -> (x : t) -> ArrayVL t { a }",
            "unconsumed",
        ),
        (
            "#fn unused : (t : Type[0]) -> (x : t) -> (t,t) { (x,x) }",
            "moved",
        ),
        (
            "#fn unused : (t : Type[0]) -> (x : t) -> (t,t) { Clone::clone t x }",
            "unconstrained",
        ),
        (
            "#fn unused : (t : Type[0]) -> (x : ArrayVL t) -> (ArrayVL t,ArrayVL t) #requires Copy (ArrayVL t) { (x,x) }",
            "ownership-bearing",
        ),
        (
            "#fn unused : (t : Type[0]) -> (x : Vec t) -> (Vec t,Vec t) #requires Copy (Vec t) { (x,x) }",
            "ownership-bearing",
        ),
        (
            "#fn need_copy : (t : Type[0]) -> (x : t) -> t #requires Copy t { x } #fn unused : (x : ArrayVL u8) -> ArrayVL u8 { #if true { x } #else { need_copy (ArrayVL u8) x } }",
            "unsatisfied",
        ),
        (
            "#fn need_clone : (t : Type[0]) -> (x : t) -> (t,t) #requires Clone t { Clone::clone t x } #struct Word : Type[0] { value : i32, } #fn unused : (x : Rc Word) -> (Rc Word,Rc Word) { need_clone (Rc Word) x }",
            "unsatisfied",
        ),
        ("#impl Copy (ArrayVL u8) {}", "structurally Copy"),
        ("#impl Copy (Rc i32) {}", "structurally Copy"),
        (
            "#struct Parent : Type[0] { value : Vec u8, } #impl Copy Parent {}",
            "structurally Copy",
        ),
        (
            "#use std_core::ptx::DeviceView; #fn bad : (x : DeviceView i32) -> (DeviceView i32,DeviceView i32) #requires Copy (DeviceView i32) #with PTX { (x,x) }",
            "ownership-bearing",
        ),
    ] {
        fs::write(
            package.join("src/main.fe"),
            format!("{imports}\n{source}\n#entrypoint main; #fn main : () {{ () }}"),
        )
        .unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(error.contains(diagnostic), "{source}: {error}");
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn clone_cleanup_and_allocation_failures() {
    let binary = compile_fixture(
        &repo_root().join("tests/testcases/clone-owned-cleanup"),
        "main",
    );
    let tracer = repo_root().join("tests/testcases/owned-memory/trace.py");
    for (site, live, outcome, code) in [
        (0, 0, "exit", 0),
        (6, 2, "signal", 4),
        (21, 2, "signal", 4),
        (38, 1, "signal", 4),
    ] {
        let output = Command::new("python3")
            .arg(&tracer)
            .arg(&binary)
            .arg(site.to_string())
            .arg(live.to_string())
            .output()
            .unwrap();
        assert!(output.status.success(), "site {site}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        eprintln!("CLONE ALLOCATION {site}: {record}");
        assert!(
            record.contains(&format!("\"{outcome}\": {code}")),
            "{record}"
        );
        assert!(record.contains(&format!("\"live\": {live}")), "{record}");
        if site == 0 {
            assert!(record.contains("\"allocations\": 38"));
            assert!(record.contains("\"frees\": 38"));
        } else {
            assert!(
                record.contains(&format!("\"attempts\": {site}")),
                "{record}"
            );
        }
    }
    cleanup_fixture_binary(&binary);
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn clone_copy_ptx_value_wrapper_executes_on_cuda() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let root = repo_root().join("tests/testcases/clone-copy-traits");
    let temp = runtime_temp_dir("clone-copy-ptx-cuda");
    neco_rs::run_cli(vec![
        "neco-rs".into(),
        "build".into(),
        root.display().to_string(),
        "--output".into(),
        temp.join("host").display().to_string(),
    ])
    .unwrap();
    let output = Command::new("python3")
        .arg(repo_root().join("tests/ptx_driver_check.py"))
        .arg(root.join(".neco/gpu_clone.ptx"))
        .arg("13000000")
        .arg("2a000000")
        .arg("1")
        .arg("gpu_clone")
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn explicit_finish_runs_and_releases_all_owners() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("explicit-finish");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::copy(
            repo_root().join("tests/testcases/explicit-finish/src/main.fe"),
            package.join("src/main.fe"),
        )
        .unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"explicit-finish","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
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
            let output = Command::new(executable).output().unwrap();
            assert_eq!(output.status.code(), Some(0), "{output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let output = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        eprintln!("FINISH {mode}: {record}");
        assert!(record.contains("\"exit\": 0"), "{record}");
        assert!(record.contains("\"live\": 0"), "{record}");
        assert!(record.contains("\"allocations\": 30"), "{record}");
        assert!(record.contains("\"frees\": 30"), "{record}");
        // Count actual Rc header writes, separately from allocation balance.
        if mode == "kernel-start" {
            let output = Command::new("python3")
                .arg(repo_root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
                .arg(&binary)
                .arg("32")
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            eprintln!("FINISH RC: {record}");
            for field in [
                "\"exit\": 0",
                "\"initializes\": 8",
                "\"retains\": 1",
                "\"releases\": 9",
            ] {
                assert!(record.contains(field), "{record}");
            }
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn explicit_finish_checks_constraints_ownership_and_effects() {
    let temp = runtime_temp_dir("finish-reject");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"finish-reject","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let imports = "#use std_core::Finish; #use std_core::string::String; #use std_core::string::string_new; #use std_core::primitive::i32::i32; #use std_core::io::IO;";
    for (source, diagnostic) in [
        (
            "#fn unused : (t : Type[0]) -> (x : t) -> () { Finish::finish t x }",
            "unconstrained",
        ),
        (
            "#struct Missing : Type[0] { x : i32, } #fn unused : () { Finish::finish Missing (Missing { x = 1i32 }) }",
            "unsatisfied",
        ),
        (
            "#fn unused : (x : String) -> () { #let _ = Finish::finish String x; Finish::finish String x }",
            "moved",
        ),
        (
            "#fn unused : (x : String) -> String { #let _ = Finish::finish String x; x }",
            "moved",
        ),
        ("#fn unused : (x : String) -> () { () }", "unconsumed"),
        (
            "#struct Resource : Type[0] { x : i32, } #impl Finish Resource { #fn finish : (x : Resource) -> () { #let _ <- IO::sys_exit 0i32; () } }",
            "IO",
        ),
        (
            "#fn unused : (x : String) -> () { #if false { #let _ = Finish::finish String x; Finish::finish String x } #else { Finish::finish String x } }",
            "moved",
        ),
        (
            "#use std_core::primitive::f32::f32; #fn unused : () { Finish::finish f32 1.0f32 }",
            "unsatisfied",
        ),
    ] {
        fs::write(
            package.join("src/main.fe"),
            format!("{imports}\n{source}\n#entrypoint main; #fn main : () {{ () }}"),
        )
        .unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(error.contains(diagnostic), "{source}: {error}");
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn constrained_generic_impls_specialize_and_finish_nested_owners() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("constrained-generic-impls");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("package");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::copy(
            repo_root().join("tests/testcases/constrained-generic-impls/src/main.fe"),
            package.join("src/main.fe"),
        )
        .unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"constrained-generic-impls","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        let binary = compile_fixture(&package, "main");
        let cli = temp.join("cli");
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            package.display().to_string(),
            "--output".into(),
            cli.display().to_string(),
        ])
        .unwrap();
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        let ptx = fs::read_to_string(package.join(".neco/generic_kernel.ptx")).unwrap();
        assert!(ptx.contains("add.s32") && !ptx.contains("$trait$"), "{ptx}");
        for executable in [&binary, &cli] {
            let output = Command::new(executable).output().unwrap();
            assert_eq!(output.status.code(), Some(37), "{output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let output = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        eprintln!("GENERIC FINISH {mode}: {record}");
        assert!(
            record.contains("\"exit\": 37") && record.contains("\"live\": 0"),
            "{record}"
        );
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn constrained_generic_impl_dispatch_executes_on_cuda() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let root = repo_root().join("tests/testcases/constrained-generic-impls");
    let binary = compile_fixture(&root, "main");
    let output = Command::new("python3")
        .arg(repo_root().join("tests/ptx_driver_check.py"))
        .arg(root.join(".neco/generic_kernel.ptx"))
        .args(["24000000", "25000000", "1", "generic_kernel"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    cleanup_fixture_binary(&binary);
}

#[test]
fn constrained_generic_impls_reject_unused_ptx_and_marker_bypasses() {
    let temp = runtime_temp_dir("generic-impl-reject");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"generic-impl-reject","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let prefix = "#use std_core::primitive::i32::i32; #use std_core::Copy; #use std_core::Clone; #type Box:(t:Type[0])->Type[0]{box:(t:Type[0])->t -> Box t,} #entrypoint main; #fn main:(){()}";
    for (source, diagnostic) in [
        ("#impl (t:Type[0]) : Copy (Box t) {}", "conflicts"),
        ("#impl (t:Type[0]) : Clone (Box t) {}", "conflicts"),
        (
            "#use std_core::io::FileDescriptor; #trait Bad:(v:Type[0])->Type[0]{bad:FileDescriptor -> FileDescriptor #with PTX,} #impl (t:Type[0]) : Bad (Box t){#fn bad:(fd:FileDescriptor)->FileDescriptor #with PTX{fd}}",
            "PTX",
        ),
        (
            "#fn cpu:(x:i32)->i32{x} #trait Bad:(v:Type[0])->Type[0]{bad:i32 -> i32 #with PTX,} #impl (t:Type[0]) : Bad (Box t){#fn bad:(x:i32)->i32 #with PTX{cpu x}}",
            "CPU helper",
        ),
        (
            "#trait Bad:(v:Type[0])->Type[0]{bad:i32 -> i32 #with PTX,} #impl (t:Type[0]) : Bad (Box t){#fn bad:(x:i32)->i32 #with PTX{#if false {()} #else {x}}}",
            "expected",
        ),
    ] {
        fs::write(package.join("src/main.fe"), format!("{prefix} {source}")).unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(error.contains(diagnostic), "{source}: {error}");
    }
    fs::remove_dir_all(temp).unwrap();
}
