//! Source-level bounded generation and mutation, with an independent Python oracle.
//! Direct malformed IR and GPU execution are deliberately separate scopes.
use std::{path::Path, process::Command};

#[test]
fn deterministic_source_mutations_and_cpu_oracle() {
    let target = (std::env::consts::OS, std::env::consts::ARCH);
    assert_eq!(
        target,
        ("linux", "x86_64"),
        "compiler robustness execution requires Linux x86-64"
    );
    let script =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/compiler-robustness/probe.py");
    let status = Command::new("python3")
        .arg("-B")
        .arg(script)
        .arg("--trace-owners")
        .arg("--compiler")
        .arg(env!("CARGO_BIN_EXE_neco-rs"))
        .status()
        .expect("Python 3 standard library is required for the independent source oracle");
    assert!(status.success(), "source robustness probe failed: {status}");
}

#[test]
fn probe_observation_and_process_containment() {
    let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/compiler-robustness");
    let status = Command::new("python3")
        .args(["-B", "-m", "unittest", "discover", "-s"])
        .arg(directory)
        .args(["-p", "test_*.py", "-v"])
        .status()
        .expect("Python 3 standard library is required for probe boundary tests");
    assert!(status.success(), "probe boundary tests failed: {status}");
}
