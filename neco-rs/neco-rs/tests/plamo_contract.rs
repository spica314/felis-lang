//! PLaMo source preparation must remain testable without model/framework/GPU.
use std::path::Path;
use std::process::Command;

#[test]
fn plamo_offline_contract_invariants() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let output = Command::new("python3")
        .arg("-B")
        .arg(root.join("projects/plamo-3-translate-0.8b/fixtures/test_contract.py"))
        .env("HF_HUB_OFFLINE", "1")
        .env("TRANSFORMERS_OFFLINE", "1")
        .output()
        .expect("Python 3.11+ is required for model-free PLaMo contract checks");
    assert!(
        output.status.success(),
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn plamo_felis_tokenizer_synthetic_and_ownership_both_startups() {
    use std::{fs, os::unix::fs::symlink, time::SystemTime};
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let project = root.join("projects/plamo-3-translate-0.8b");
    let nonce = SystemTime::now()
        .duration_since(SystemTime::UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    for mode in ["kernel-start", "libc-start"] {
        let temp = std::env::temp_dir().join(format!(
            "plamo-tokenizer-{}-{nonce}-{mode}",
            std::process::id()
        ));
        fs::create_dir(&temp).unwrap();
        symlink(root.join("std").canonicalize().unwrap(), temp.join("std")).unwrap();
        fs::write(
            temp.join("neco-package.json"),
            r#"{"workspace":{"members":["plamo-tokenizer","plamo-tokenizer-bin"]}}"#,
        )
        .unwrap();
        for member in ["plamo-tokenizer", "plamo-tokenizer-bin"] {
            let dest = temp.join(member);
            fs::create_dir_all(dest.join("src")).unwrap();
            for file in fs::read_dir(project.join(member).join("src")).unwrap() {
                let file = file.unwrap();
                fs::copy(file.path(), dest.join("src").join(file.file_name())).unwrap();
            }
            let manifest =
                fs::read_to_string(project.join(member).join("neco-package.json")).unwrap();
            fs::write(
                dest.join("neco-package.json"),
                manifest.replacen('{', &format!("{{\"native-link-mode\":\"{mode}\","), 1),
            )
            .unwrap();
        }
        let package = temp.join("plamo-tokenizer-bin");
        let binary = temp.join("tokenizer");
        let args = || {
            vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                binary.display().to_string(),
            ]
        };
        assert_eq!(neco_rs::run_cli(args()).unwrap(), 0);
        let output = Command::new("python3")
            .arg("-B")
            .arg(project.join("fixtures/verify_tokenizer.py"))
            .arg("--binary")
            .arg(&binary)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{mode}: {}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        let entry = package.join("src/main.fe");
        let original = fs::read_to_string(&entry).unwrap();
        for bad in [
            "#fn lose : (t : plamo-tokenizer::Tokenizer) -> () { () }",
            "#fn duplicate : (t : plamo-tokenizer::Tokenizer) -> (plamo-tokenizer::Tokenizer,plamo-tokenizer::Tokenizer) { (t,t) }",
        ] {
            fs::write(&entry, format!("{original}\n{bad}\n")).unwrap();
            let error = neco_rs::run_cli(args()).unwrap_err().to_string();
            assert!(error.contains("ownership"), "{error}");
        }
        fs::remove_dir_all(temp).unwrap();
    }
}
