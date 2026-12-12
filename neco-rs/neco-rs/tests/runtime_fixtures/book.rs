#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

#[test]
fn book_cpu_practices_execute_their_assertions() {
    for name in [
        "book-owned-state",
        "book-data-sharing",
        "book-library-errors",
        "book-nat",
        "book-host-device/cpu",
    ] {
        let root = repo_root().join("tests/testcases").join(name);
        let output = run_fixture_output(&root, "book");
        assert!(output.status.success(), "{name}: {output:?}");
        assert!(output.stdout.is_empty() && output.stderr.is_empty());
    }
}

#[test]
fn book_file_copy_checks_eof_errors_and_multiple_buffers() {
    let root = repo_root().join("tests/testcases/book-byte-file-io");
    let binary = compile_fixture(&root, "book-file");
    let temp = runtime_temp_dir("book-file");
    for len in [0, 5, 200] {
        let input = temp.join("input");
        let bytes: Vec<u8> = (0..len).map(|i| i as u8).collect();
        fs::write(&input, &bytes).unwrap();
        let output = Command::new(&binary).arg(input).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        assert_eq!(output.stdout, bytes);
        assert_eq!(output.stderr, len.to_string().as_bytes());
    }
    for (args, code) in [(vec![], 64), (vec![temp.join("missing")], 1)] {
        let output = Command::new(&binary).args(args).output().unwrap();
        assert_eq!(output.status.code(), Some(code));
        assert!(output.stdout.is_empty() && output.stderr.is_empty());
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn book_file_short_zero_and_negative_io_preserve_cleanup() {
    let root = repo_root().join("tests/testcases/book-byte-file-io");
    let binary = compile_fixture(&root, "book-file-faults");
    let temp = runtime_temp_dir("book-file-faults");
    let input = temp.join("input");
    fs::write(&input, (0..200).map(|x| x as u8).collect::<Vec<_>>()).unwrap();
    for (mode, code) in [
        ("short", 0),
        ("zero-write", 3),
        ("write-error", 3),
        ("read-error", 2),
    ] {
        let output = Command::new("python3")
            .arg(root.join("trace-io.py"))
            .arg(&binary)
            .arg(&input)
            .arg(mode)
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        assert!(record.contains(&format!("\"exit\": {code}")), "{record}");
        assert!(record.contains("\"live\": 0"), "{record}");
        assert!(record.contains("\"closes\": 1"), "{record}");
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn book_rejects_moved_and_unconsumed_branch_owners() {
    for (name, diagnostic) in [
        ("book-reject-moved", "first moved"),
        ("book-reject-type-metadata", "expected T"),
        ("book-reject-branch", "branches leave different ownership"),
    ] {
        let error = compile_fixture_error(&repo_root().join("tests/testcases").join(name), name);
        assert!(error.contains(diagnostic), "{error}");
    }
}

#[test]
fn book_gpu_emits_bounds_guarded_multiple_buffer_ptx() {
    let root = repo_root().join("tests/testcases/book-host-device");
    let binary = compile_fixture(&root, "book-ptx");
    let ptx = fs::read_to_string(root.join(".neco/add.ptx")).unwrap();
    assert!(ptx.contains(".entry add") && ptx.contains("add.s32"));
    cleanup_fixture_binary(&binary);
}

#[test]
#[ignore = "requires CUDA driver and device"]
fn book_cuda_addition_matches_cpu_values() {
    let root = repo_root().join("tests/testcases/book-host-device");
    let output = run_fixture_output(&root, "book-cuda");
    assert!(output.status.success(), "{output:?}");
    assert!(output.stdout.is_empty() && output.stderr.is_empty());
}

#[test]
fn book_proof_compilation_requires_semantic_proof_checking() {
    let temp = runtime_temp_dir("book-proof-boundary");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"book-proof-boundary","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    // Deliberately invalid unused proof must now prevent artifact publication.
    fs::write(package.join("src/main.fe"),
        "#prop P : Prop[0] { p : P, } #theorem impossible : P { #fn proof : P { missing_name } } #entrypoint main; #fn main : () { () }").unwrap();
    let binary = temp.join("invalid-proof");
    let error = neco_rs::compile_path_to_elf(&package, &binary).unwrap_err();
    assert!(error.to_string().contains("proof checking"));
    assert!(!binary.exists());
    let error = neco_rs::proofs::check_proofs(&package).unwrap_err();
    assert_eq!(error.kind, neco_rs::proofs::ProofErrorKind::NameResolution);
    fs::remove_dir_all(temp).unwrap();
}
