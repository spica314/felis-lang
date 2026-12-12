use super::*;
use std::os::unix::fs::PermissionsExt;
use std::sync::atomic::{AtomicU64, Ordering};
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static SEQUENCE: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "neco-bench-test-{}-{}",
            std::process::id(),
            SEQUENCE.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn script(&self, body: &str) -> PathBuf {
        let path = self.0.join("compiler");
        fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
        path
    }
    fn config(&self, body: &str) -> Config {
        let root = self.0.join("root");
        let package = root.join(CASES[0].1);
        fs::create_dir_all(&package).unwrap();
        fs::write(package.join("main.fe"), "original input").unwrap();
        fs::write(package.join("neco-package.json"), "{}").unwrap();
        // An existing generated file must neither be copied nor modified.
        fs::create_dir(package.join(".neco")).unwrap();
        fs::write(package.join(".neco/existing.ptx"), "original PTX").unwrap();
        Config {
            root,
            compiler: self.script(body),
            output: self.0.join("result"),
            repetitions: 2,
            warmups: 1,
            profile: "test fake".into(),
            whole_only: false,
            cases: vec!["hello-world".into()],
        }
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const GOOD: &str = r#"
printf '\177ELFfake' > "$4"
mkdir -p "$2/.neco"
printf 'ptx' > "$2/.neco/kernel.ptx"
if [ -n "$NECO_RS_BENCH_PHASES" ]; then
 for phase in parse_root selection checked_source_ssa verified_artifact_publication; do
  echo "neco-bench-v1 schema=checked-source-ssa-v2 phase=$phase seconds=0.000000000" >&2
 done
fi
"#;
#[test]
fn sha256_vectors_and_padding() {
    assert_eq!(
        sha256::hash(b""),
        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    );
    assert_eq!(
        sha256::hash(b"abc"),
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
    assert_eq!(
        sha256::hash(&vec![b'a'; 1_000_000]),
        "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
    );
}
#[test]
fn phase_validation() {
    let good = PHASES
        .iter()
        .map(|p| format!("neco-bench-v1 schema={SCHEMA} phase={p} seconds=0.1\n"))
        .collect::<String>();
    assert_eq!(phases(&good, 0.5).unwrap().len(), 4);
    for bad in [
        good.replace(SCHEMA, "future"),
        good.replace("0.1", "NaN"),
        good.replace("0.1", "-1"),
        good.replace("parse_root", "unknown"),
        format!("{good}{good}"),
        String::new(),
        good.lines().take(3).collect::<Vec<_>>().join("\n"),
        good.replace("neco-bench-v1", "neco-bench-v2"),
    ] {
        assert!(phases(&bad, 1.0).is_err(), "{bad}");
    }
    assert!(phases(&good, 0.1).is_err());
}
#[test]
fn successful_run_is_isolated_and_reproducible() {
    let temp = Temp::new();
    let c = temp.config(GOOD);
    let before = inventory(&c.root).unwrap();
    run(&c).unwrap();
    let report = fs::read_to_string(c.output.join("report.json")).unwrap();
    assert!(report.contains("\"passed\":true"));
    assert_eq!(report.matches("\"kind\":\"warmup\"").count(), 2);
    assert_eq!(report.matches("\"kind\":\"measured\"").count(), 4);
    assert_eq!(report.matches("\"count\":2").count(), 2);
    assert!(report.contains(".neco/kernel.ptx"));
    assert_eq!(inventory(&c.root).unwrap(), before);
    assert_eq!(
        fs::read(c.root.join(CASES[0].1).join(".neco/existing.ptx")).unwrap(),
        b"original PTX"
    );
    assert!(
        !c.output
            .join("snapshot")
            .join(CASES[0].1)
            .join(".neco/existing.ptx")
            .exists()
    );
    assert!(run(&c).is_err(), "refuse existing output");
}
#[test]
fn whole_build_supports_uninstrumented_compiler() {
    let temp = Temp::new();
    let mut c = temp.config("printf '\\177ELFfake' > \"$4\"");
    c.whole_only = true;
    run(&c).unwrap();
}
#[test]
fn driver_negative_controls() {
    let changes = [
        ("compiler-exit", "exit 17".to_owned(), "failed"),
        ("artifact-missing", "exit 0".to_owned(), "No such file"),
        (
            "record-missing",
            "printf '\\177ELFfake' > \"$4\"".to_owned(),
            "missing phase record",
        ),
        (
            "record-schema",
            GOOD.replace("checked-source-ssa-v2", "unknown"),
            "unknown/malformed",
        ),
        (
            "artifact-mismatch",
            format!("{GOOD}\n[ -z \"$NECO_RS_BENCH_PHASES\" ] || printf x >> \"$4\"\nexit 0"),
            "ELF/PTX bytes differ",
        ),
        (
            "snapshot-change",
            format!("{GOOD}\necho change >> \"$2/main.fe\"\nexit 0"),
            "input inventory changed",
        ),
        (
            "original-change",
            format!("{GOOD}\necho change >> \"$ORIGINAL_INPUT\"\nexit 0"),
            "input inventory changed",
        ),
        (
            "binary-change",
            format!("{GOOD}\necho '# changed' >> \"$0\"\nexit 0"),
            "compiler binary changed",
        ),
    ];
    for (name, body, expected) in changes {
        let temp = Temp::new();
        let original = temp.0.join("root").join(CASES[0].1).join("main.fe");
        let body = format!("ORIGINAL_INPUT='{}'\n{body}", original.display());
        let c = temp.config(&body);
        assert!(run(&c).is_err(), "{name}");
        let report = fs::read_to_string(c.output.join("report.json")).unwrap();
        assert!(
            report.contains("\"wall_seconds\":"),
            "preserve failed-process measurements: {name}"
        );
        assert!(
            report.contains("\"passed\":false") && report.contains(expected),
            "{name}: {report}"
        );
    }
}
#[test]
fn snapshot_inventory_detects_content_addition_and_binary_changes() {
    let temp = Temp::new();
    let c = temp.config(GOOD);
    let dest = temp.0.join("copy");
    fs::create_dir(&dest).unwrap();
    let before = snapshot(&c.root, &dest).unwrap();
    let hash = file_hash(&c.compiler).unwrap();
    ensure_fixed(&dest, &before, &c.compiler, &hash).unwrap();
    fs::write(dest.join("added.fe"), "new").unwrap();
    assert!(ensure_fixed(&dest, &before, &c.compiler, &hash).is_err());
    fs::remove_file(dest.join("added.fe")).unwrap();
    fs::write(&c.compiler, "changed").unwrap();
    assert!(ensure_fixed(&dest, &before, &c.compiler, &hash).is_err());
}
#[test]
fn timeout_kills_process_group_and_reaps_leader() {
    let temp = Temp::new();
    let script = temp.script("sleep 30 &\necho $! > \"$1\"\nwait");
    let pidfile = temp.0.join("descendant");
    let sample = measure(
        Command::new(script).arg(&pidfile),
        Duration::from_millis(100),
        &temp.0.join("stdout"),
        &temp.0.join("stderr"),
    )
    .unwrap();
    assert_eq!(sample.status, "timeout");
    assert!(sample.wall < 5.0);
    let pid = fs::read_to_string(pidfile).unwrap();
    assert!(
        !Path::new(&format!("/proc/{}", pid.trim())).exists(),
        "descendant must be reaped before measure returns"
    );
}
#[test]
fn serialization_and_statistics() {
    assert_eq!(quote("a\n\"\\\0日本語"), "\"a\\n\\\"\\\\\\u0000日本語\"");
    assert_eq!(
        summary(vec![4.0, 1.0, 3.0, 2.0]),
        "{\"count\":4,\"median\":2.5,\"min\":1,\"max\":4}"
    );
    assert!(summary(vec![]).contains("null"));
}

#[test]
fn missing_ptx_is_not_a_successful_artifact_set() {
    assert!(validate_artifacts("next-week", &BTreeMap::new()).is_err());
}

#[test]
fn normal_completion_reaps_background_descendants() {
    let temp = Temp::new();
    let script = temp.script("sleep 30 &\necho $! > \"$1\"\nexit 0");
    let pidfile = temp.0.join("descendant");
    let sample = measure(
        Command::new(script).arg(&pidfile),
        Duration::from_secs(5),
        &temp.0.join("stdout"),
        &temp.0.join("stderr"),
    )
    .unwrap();
    assert_eq!(sample.status, "passed");
    let pid = fs::read_to_string(pidfile).unwrap();
    assert!(!Path::new(&format!("/proc/{}", pid.trim())).exists());
}
