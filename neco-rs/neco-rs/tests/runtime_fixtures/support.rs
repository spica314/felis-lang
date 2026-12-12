use neco_rs::compile_path_to_elf;
use neco_rs::run_cli;
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

// Opt-in detail measurements are kept out of full-suite budget runs.
struct FixtureTimer {
    phase: &'static str,
    label: String,
    start: Option<Instant>,
}

impl FixtureTimer {
    fn new(phase: &'static str, label: impl Into<String>) -> Self {
        Self {
            phase,
            label: label.into(),
            start: std::env::var_os("NECO_RS_TEST_TIMINGS").map(|_| Instant::now()),
        }
    }
}

impl Drop for FixtureTimer {
    fn drop(&mut self) {
        if let Some(start) = self.start {
            eprintln!(
                "fixture-time phase={} label={:?} seconds={:.6}",
                self.phase,
                self.label,
                start.elapsed().as_secs_f64()
            );
        }
    }
}

fn unique_temp_dir(prefix: &str) -> PathBuf {
    static NEXT: AtomicU64 = AtomicU64::new(0);
    loop {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("system time")
            .as_nanos();
        let serial = NEXT.fetch_add(1, Ordering::Relaxed);
        let path =
            std::env::temp_dir().join(format!("{prefix}-{}-{stamp}-{serial}", std::process::id()));
        match fs::create_dir(&path) {
            Ok(()) => return path,
            Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => continue,
            Err(error) => panic!("create fixture temp dir: {error}"),
        }
    }
}

#[test]
fn fixture_temp_directories_are_independent() {
    let outputs = std::thread::scope(|scope| {
        let handles: Vec<_> = (0..8)
            .map(|value| {
                scope.spawn(move || {
                    let dir = unique_temp_dir("neco-rs-independent-fixtures");
                    fs::write(dir.join("output"), value.to_string()).unwrap();
                    (dir, value.to_string())
                })
            })
            .collect();
        handles
            .into_iter()
            .map(|handle| handle.join().unwrap())
            .collect::<Vec<_>>()
    });
    let paths: std::collections::BTreeSet<_> = outputs.iter().map(|(dir, _)| dir).collect();
    assert_eq!(paths.len(), outputs.len());
    for (dir, expected) in outputs {
        assert_eq!(fs::read_to_string(dir.join("output")).unwrap(), expected);
        fs::remove_dir_all(dir).unwrap();
    }
}

pub(super) fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .expect("repo root")
}

pub(super) fn compile_fixture(root: &Path, name: &str) -> PathBuf {
    let _timer = FixtureTimer::new("compile", root.display().to_string());
    let output_dir = unique_temp_dir(&format!("neco-rs-build-{name}"));
    let output = output_dir.join(name);

    compile_path_to_elf(root, &output).expect("compile fixture");

    output
}

pub(super) fn compile_fixture_error(root: &Path, name: &str) -> String {
    let _timer = FixtureTimer::new("compile-error", root.display().to_string());
    let output_dir = unique_temp_dir(&format!("neco-rs-build-{name}"));
    let output = output_dir.join(name);

    let error = compile_path_to_elf(root, &output).expect_err("compile fixture must fail");
    if output.exists() {
        fs::remove_file(&output).expect("cleanup failed compile output");
    }
    fs::remove_dir(output.parent().expect("build temp dir")).expect("cleanup build temp dir");
    error.to_string()
}

pub(super) fn runtime_temp_dir(name: &str) -> PathBuf {
    unique_temp_dir(&format!("neco-rs-runtime-{name}"))
}

fn runtime_test_runner(binary: &Path) -> Command {
    if let Some(qemu) = std::env::var_os("NECO_RS_TEST_QEMU") {
        let mut command = Command::new(qemu);
        command.arg(binary);
        return command;
    }

    if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        return Command::new(binary);
    }

    panic!(
        "generated fixture binaries are Linux x86_64 ELF files; set NECO_RS_TEST_QEMU to run them on this host"
    );
}

pub(super) fn compile_and_spawn_fixture(
    root: &Path,
    name: &str,
    configure: impl FnOnce(&mut Command),
) -> (PathBuf, Child) {
    let output = compile_fixture(root, name);
    let mut command = runtime_test_runner(&output);
    configure(&mut command);
    let child = spawn_runtime_command(&mut command, "run fixture binary");
    (output, child)
}

pub(super) fn spawn_runtime_command(command: &mut Command, context: &str) -> Child {
    const TEXT_FILE_BUSY: i32 = 26;
    const MAX_ATTEMPTS: usize = 20;

    for attempt in 1..=MAX_ATTEMPTS {
        match command.spawn() {
            Ok(child) => return child,
            Err(error)
                if error.raw_os_error() == Some(TEXT_FILE_BUSY) && attempt < MAX_ATTEMPTS =>
            {
                std::thread::sleep(Duration::from_millis(10));
            }
            Err(error) => panic!("{context}: {error}"),
        }
    }

    unreachable!("spawn loop always returns or panics")
}

pub(super) fn cleanup_fixture_binary(output: &Path) {
    fs::remove_file(output).expect("cleanup binary");
    fs::remove_dir(output.parent().expect("build temp dir")).expect("cleanup build temp dir");
}

pub(super) fn run_fixture_status(root: &Path, name: &str) -> std::process::ExitStatus {
    let (output, mut child) = compile_and_spawn_fixture(root, name, |_| {});
    let status = child.wait().expect("collect child status");
    cleanup_fixture_binary(&output);
    status
}

pub(super) fn run_neco_test(root: &Path) -> i32 {
    let status = run_cli(vec![
        "neco-rs".to_string(),
        "test".to_string(),
        root.display().to_string(),
    ])
    .expect("run neco test");
    cleanup_neco_outputs(root);
    status
}

fn cleanup_neco_outputs(root: &Path) {
    if root.file_name().and_then(|name| name.to_str()) == Some(".neco") {
        fs::remove_dir_all(root).expect("cleanup neco outputs");
        return;
    }

    for entry in fs::read_dir(root).expect("read neco output parent") {
        let path = entry.expect("read neco output entry").path();
        if path.is_dir() {
            cleanup_neco_outputs(&path);
        }
    }
}

pub(super) fn run_fixture_output(root: &Path, name: &str) -> Output {
    let (output, child) = compile_and_spawn_fixture(root, name, |command| {
        command.stdout(Stdio::piped()).stderr(Stdio::piped());
    });
    let run = child.wait_with_output().expect("collect child output");
    cleanup_fixture_binary(&output);
    run
}

pub(super) fn run_fixture_output_with_args(root: &Path, name: &str, args: &[&str]) -> Output {
    let (output, child) = compile_and_spawn_fixture(root, name, |command| {
        command
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
    });
    let run = child.wait_with_output().expect("collect child output");
    cleanup_fixture_binary(&output);
    run
}

pub(super) fn run_fixture_output_in_dir(root: &Path, name: &str, current_dir: &Path) -> Output {
    let (output, child) = compile_and_spawn_fixture(root, name, |command| {
        command
            .current_dir(current_dir)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
    });
    let run = child.wait_with_output().expect("collect child output");
    cleanup_fixture_binary(&output);
    run
}

pub(super) fn run_fixture_with_input(root: &Path, name: &str, stdin: &[u8]) -> Output {
    let (output, mut child) = compile_and_spawn_fixture(root, name, |command| {
        command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
    });
    child
        .stdin
        .as_mut()
        .expect("child stdin")
        .write_all(stdin)
        .expect("write child stdin");
    let run = child.wait_with_output().expect("collect child output");
    cleanup_fixture_binary(&output);
    run
}
