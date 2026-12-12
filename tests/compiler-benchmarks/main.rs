//! Explicit Linux x86-64 compiler benchmark; rustc, Rust std and OS APIs only.
#[cfg(not(all(target_os = "linux", target_arch = "x86_64")))]
compile_error!("The wait4 ABI and maxrss units require Linux x86-64");
mod sha256;
use std::collections::BTreeMap;
use std::fs;
use std::io;
use std::os::unix::process::CommandExt;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};
type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
const SCHEMA: &str = "checked-source-ssa-v2";
const PHASES: [&str; 4] = [
    "parse_root",
    "selection",
    "checked_source_ssa",
    "verified_artifact_publication",
];
const CASES: [(&str, &str, &str, u64); 3] = [
    (
        "hello-world",
        "tests/testcases/hello-world",
        "hello-world",
        30,
    ),
    ("std-json-1", "tests/testcases/std-json", "std-json-1", 120),
    (
        "next-week",
        "projects/ray-tracing-the-next-week-using-ptx",
        "next-week",
        120,
    ),
];
fn check(ok: bool, message: &str) -> Result<()> {
    if ok { Ok(()) } else { Err(message.into()) }
}
fn quote(s: &str) -> String {
    let mut out = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if c < ' ' => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}
fn object(fields: impl IntoIterator<Item = (impl AsRef<str>, String)>) -> String {
    format!(
        "{{{}}}",
        fields
            .into_iter()
            .map(|(k, v)| format!("{}:{v}", quote(k.as_ref())))
            .collect::<Vec<_>>()
            .join(",")
    )
}
fn array(items: &[String]) -> String {
    format!("[{}]", items.join(","))
}
fn file_hash(path: &Path) -> Result<String> {
    Ok(sha256::hash(&fs::read(path)?))
}
fn input_file(path: &Path) -> bool {
    matches!(path.extension().and_then(|x| x.to_str()), Some("fe" | "rs"))
        || matches!(
            path.file_name().and_then(|x| x.to_str()),
            Some("neco-package.json" | "Cargo.toml" | "Cargo.lock" | "rust-toolchain.toml")
        )
}
fn excluded(name: &str) -> bool {
    matches!(
        name,
        "target" | ".local" | ".neco" | ".git" | "node_modules" | ".venv"
    )
}
// Sorted relative paths and content fingerprints; no mtimes or cached digests.
fn inventory(root: &Path) -> Result<BTreeMap<String, String>> {
    fn walk(root: &Path, dir: &Path, out: &mut BTreeMap<String, String>) -> Result<()> {
        for entry in fs::read_dir(dir)? {
            let entry = entry?;
            let path = entry.path();
            let name = entry.file_name();
            let name = name.to_str().ok_or("non-UTF8 input name")?;
            if excluded(name) {
                continue;
            }
            let kind = entry.file_type()?;
            if kind.is_symlink() {
                check(
                    !input_file(&path) && !path.is_dir(),
                    "source symlinks require an explicit materialized snapshot",
                )?;
            } else if kind.is_dir() {
                walk(root, &path, out)?;
            } else if kind.is_file() && input_file(&path) {
                let relative = path
                    .strip_prefix(root)?
                    .to_str()
                    .ok_or("non-UTF8 path")?
                    .to_owned();
                out.insert(relative, file_hash(&path)?);
            }
        }
        Ok(())
    }
    let mut out = BTreeMap::new();
    walk(root, root, &mut out)?;
    Ok(out)
}
fn inventory_hash(items: &BTreeMap<String, String>) -> String {
    let mut bytes = Vec::new();
    for (path, hash) in items {
        bytes.extend_from_slice(&(path.len() as u64).to_le_bytes());
        bytes.extend_from_slice(path.as_bytes());
        bytes.extend_from_slice(hash.as_bytes());
    }
    sha256::hash(&bytes)
}
fn snapshot(root: &Path, destination: &Path) -> Result<BTreeMap<String, String>> {
    let before = inventory(root)?;
    for relative in before.keys() {
        let target = destination.join(relative);
        fs::create_dir_all(target.parent().unwrap())?;
        fs::copy(root.join(relative), target)?;
    }
    check(inventory(root)? == before, "source changed while copying")?;
    check(
        inventory(destination)? == before,
        "copied inventory mismatch",
    )?;
    Ok(before)
}
fn ensure_fixed(
    root: &Path,
    inputs: &BTreeMap<String, String>,
    compiler: &Path,
    hash: &str,
) -> Result<()> {
    check(inventory(root)? == *inputs, "input inventory changed")?;
    check(file_hash(compiler)? == hash, "compiler binary changed")
}
fn remove_generated(dir: &Path) -> Result<()> {
    if !dir.exists() {
        return Ok(());
    }
    for e in fs::read_dir(dir)? {
        let e = e?;
        if e.file_type()?.is_dir() {
            if e.file_name() == ".neco" {
                fs::remove_dir_all(e.path())?;
            } else {
                remove_generated(&e.path())?;
            }
        }
    }
    Ok(())
}
fn artifacts(package: &Path, elf: &Path) -> Result<BTreeMap<String, String>> {
    let bytes = fs::read(elf)?;
    check(bytes.starts_with(b"\x7fELF"), "missing or invalid ELF")?;
    let mut out = BTreeMap::from([(
        "ELF".into(),
        object([
            ("sha256", quote(&sha256::hash(&bytes))),
            ("bytes", bytes.len().to_string()),
        ]),
    )]);
    fn walk(root: &Path, dir: &Path, out: &mut BTreeMap<String, String>) -> Result<()> {
        for e in fs::read_dir(dir)? {
            let e = e?;
            let path = e.path();
            if e.file_type()?.is_dir() {
                walk(root, &path, out)?;
            } else if path.extension().is_some_and(|x| x == "ptx") {
                let bytes = fs::read(&path)?;
                out.insert(
                    path.strip_prefix(root)?
                        .to_str()
                        .ok_or("artifact path")?
                        .into(),
                    object([
                        ("sha256", quote(&sha256::hash(&bytes))),
                        ("bytes", bytes.len().to_string()),
                    ]),
                );
            }
        }
        Ok(())
    }
    walk(package, package, &mut out)?;
    Ok(out)
}
#[repr(C)]
#[derive(Default)]
struct Timeval {
    seconds: i64,
    micros: i64,
}
#[repr(C)]
#[derive(Default)]
struct Usage {
    user: Timeval,
    system: Timeval,
    maxrss: i64,
    rest: [i64; 13],
}
unsafe extern "C" {
    fn wait4(pid: i32, status: *mut i32, options: i32, usage: *mut Usage) -> i32;
    fn kill(pid: i32, signal: i32) -> i32;
    fn waitpid(pid: i32, status: *mut i32, options: i32) -> i32;
    fn prctl(option: i32, arg2: u64, arg3: u64, arg4: u64, arg5: u64) -> i32;
}
struct Group {
    child: Child,
    reaped: bool,
    cleaned: bool,
}
impl Group {
    fn cleanup(&mut self) -> io::Result<()> {
        if self.cleaned {
            return Ok(());
        }
        let group = -(self.child.id() as i32);
        // The leader may already be reaped. Kill any remaining group members.
        if unsafe { kill(group, 9) } == -1 {
            let err = io::Error::last_os_error();
            if err.raw_os_error() != Some(3) {
                return Err(err);
            } // ESRCH: group gone
        }
        if !self.reaped {
            self.child.wait()?;
            self.reaped = true;
        }
        // As a subreaper we adopt orphaned descendants and can wait for their
        // actual termination, rather than racing an asynchronous SIGKILL.
        let mut status = 0;
        loop {
            if unsafe { waitpid(group, &mut status, 0) } > 0 {
                continue;
            }
            let err = io::Error::last_os_error();
            if err.kind() == io::ErrorKind::Interrupted {
                continue;
            }
            if err.raw_os_error() == Some(10) {
                self.cleaned = true;
                return Ok(());
            } // ECHILD
            return Err(err);
        }
    }
}
impl Drop for Group {
    fn drop(&mut self) {
        let _ = self.cleanup();
    }
}
struct Sample {
    status: &'static str,
    wait_status: i32,
    wall: f64,
    usage: Usage,
}
impl Sample {
    fn json(&self) -> String {
        object([
            ("status", quote(self.status)),
            ("wait_status", self.wait_status.to_string()),
            ("wall_seconds", self.wall.to_string()),
            (
                "user_seconds",
                (self.usage.user.seconds as f64 + self.usage.user.micros as f64 / 1e6).to_string(),
            ),
            (
                "system_seconds",
                (self.usage.system.seconds as f64 + self.usage.system.micros as f64 / 1e6)
                    .to_string(),
            ),
            ("wait4_maxrss_kib", self.usage.maxrss.to_string()),
        ])
    }
}
fn measure(
    command: &mut Command,
    timeout: Duration,
    stdout: &Path,
    stderr: &Path,
) -> Result<Sample> {
    // Linux PR_SET_CHILD_SUBREAPER: local to this explicit driver process.
    // It is not enabled in the compiler/library or ordinary Cargo execution.
    if unsafe { prctl(36, 1, 0, 0, 0) } == -1 {
        return Err(io::Error::last_os_error().into());
    }
    let out = fs::File::create(stdout)?;
    let err = fs::File::create(stderr)?;
    command
        .process_group(0)
        .stdout(Stdio::from(out))
        .stderr(Stdio::from(err));
    let start = Instant::now();
    let mut group = Group {
        child: command.spawn()?,
        reaped: false,
        cleaned: false,
    };
    let pid = group.child.id() as i32;
    let mut status = 0;
    let mut usage = Usage::default();
    let mut timed_out = false;
    loop {
        let result = unsafe { wait4(pid, &mut status, 1, &mut usage) };
        if result == pid {
            group.reaped = true;
            break;
        }
        if result == -1 {
            let err = io::Error::last_os_error();
            if err.kind() == io::ErrorKind::Interrupted {
                continue;
            }
            return Err(err.into());
        }
        if start.elapsed() >= timeout {
            timed_out = true;
            unsafe {
                kill(-pid, 9);
            }
            loop {
                if unsafe { wait4(pid, &mut status, 0, &mut usage) } == pid {
                    group.reaped = true;
                    break;
                }
                let err = io::Error::last_os_error();
                if err.kind() != io::ErrorKind::Interrupted {
                    return Err(err.into());
                }
            }
            break;
        }
        std::thread::sleep(Duration::from_millis(1));
    }
    group.cleanup()?;
    Ok(Sample {
        status: if timed_out {
            "timeout"
        } else if status == 0 {
            "passed"
        } else {
            "failed"
        },
        wait_status: status,
        wall: start.elapsed().as_secs_f64(),
        usage,
    })
}
fn phases(log: &str, wall: f64) -> Result<BTreeMap<String, String>> {
    let mut values = BTreeMap::new();
    let mut sum = 0.0;
    for line in log.lines().filter(|l| l.starts_with("neco-bench-")) {
        let parts = line.split_whitespace().collect::<Vec<_>>();
        check(
            parts.len() == 4
                && parts[0] == "neco-bench-v1"
                && parts[1] == format!("schema={SCHEMA}"),
            "unknown/malformed phase schema",
        )?;
        let phase = parts[2].strip_prefix("phase=").ok_or("missing phase")?;
        check(PHASES.contains(&phase), "unknown phase")?;
        let seconds: f64 = parts[3]
            .strip_prefix("seconds=")
            .ok_or("missing seconds")?
            .parse()?;
        check(
            seconds.is_finite() && seconds >= 0.0,
            "invalid phase seconds",
        )?;
        check(
            values.insert(phase.into(), seconds.to_string()).is_none(),
            "duplicate phase",
        )?;
        sum += seconds;
    }
    check(values.len() == 4, "missing phase record")?;
    check(sum <= wall, "phase sum exceeds process wall")?;
    Ok(values)
}
fn summary(mut samples: Vec<f64>) -> String {
    samples.sort_by(f64::total_cmp);
    let count = samples.len();
    if count == 0 {
        return object([
            ("count", "0".into()),
            ("median", "null".into()),
            ("min", "null".into()),
            ("max", "null".into()),
        ]);
    }
    let median = (samples[(count - 1) / 2] + samples[count / 2]) / 2.0;
    object([
        ("count", count.to_string()),
        ("median", median.to_string()),
        ("min", samples[0].to_string()),
        ("max", samples[count - 1].to_string()),
    ])
}
struct Config {
    root: PathBuf,
    compiler: PathBuf,
    output: PathBuf,
    repetitions: usize,
    warmups: usize,
    profile: String,
    whole_only: bool,
    cases: Vec<String>,
}
fn config() -> Result<Config> {
    let mut args = std::env::args().skip(1);
    let mut c = Config {
        root: std::env::current_dir()?,
        compiler: PathBuf::new(),
        output: PathBuf::new(),
        repetitions: 5,
        warmups: 1,
        profile: "release".into(),
        whole_only: false,
        cases: vec![],
    };
    while let Some(arg) = args.next() {
        if arg == "--whole-only" {
            c.whole_only = true;
            continue;
        }
        let value = args.next().ok_or("option needs a value")?;
        match arg.as_str() {
            "--root" => c.root = value.into(),
            "--neco" => c.compiler = value.into(),
            "--output-dir" => c.output = value.into(),
            "--repetitions" => c.repetitions = value.parse()?,
            "--warmups" => c.warmups = value.parse()?,
            "--profile" => c.profile = value,
            "--case" => c.cases.push(value),
            _ => return Err(format!("unknown option {arg}").into()),
        }
    }
    check(
        !c.compiler.as_os_str().is_empty() && !c.output.as_os_str().is_empty(),
        "required: --neco PATH --output-dir NEW_DIRECTORY",
    )?;
    check(
        c.repetitions > 0 && c.repetitions <= 100 && c.warmups <= 100,
        "invalid repetitions/warmups (limit 100)",
    )?;
    for case in &c.cases {
        check(
            CASES.iter().any(|x| x.0 == case)
                || ["scale-0", "scale-64", "scale-256", "scale-1024"].contains(&case.as_str()),
            "unknown case",
        )?;
    }
    c.root = c.root.canonicalize()?;
    c.compiler = c.compiler.canonicalize()?;
    Ok(c)
}
fn scale_source(count: usize) -> String {
    let mut s =
        "#use std_core::io::IO;\n#entrypoint main;\n#fn main : () #with IO {\n#let v0 = 0i32;\n"
            .to_owned();
    for i in 0..count {
        s += &format!("#let v{} = i32_add v{i} 1i32;\n", i + 1);
    }
    s + &format!(
        "#let _ <- IO::sys_exit (#if i32_eq v{count} {count}i32 {{ 0i32 }} #else {{ 1i32 }});\n()\n}}\n"
    )
}
fn validate_artifacts(name: &str, artifacts: &BTreeMap<String, String>) -> Result<()> {
    if name == "next-week" {
        let prefix = "ray-tracing-the-next-week-using-ptx-bin/.neco/";
        for kernel in [
            "bvh_probe_kernel",
            "texture_probe_kernel",
            "image_probe_kernel",
            "perlin_probe_kernel",
            "quad_probe_kernel",
            "instance_probe_kernel",
            "medium_probe_kernel",
            "motion_probe_kernel",
            "render_kernel",
        ] {
            check(
                artifacts.contains_key(&format!("{prefix}{kernel}.ptx")),
                "missing expected next-week PTX artifact",
            )?;
        }
    }
    Ok(())
}
fn median(samples: &mut [f64]) -> Option<f64> {
    samples.sort_by(f64::total_cmp);
    let n = samples.len();
    (n > 0).then(|| (samples[(n - 1) / 2] + samples[n / 2]) / 2.0)
}
fn run(c: &Config) -> Result<()> {
    // Keep output outside the source so fresh inventory cannot include itself.
    fs::create_dir(&c.output)?;
    let output = c.output.canonicalize()?;
    check(
        !output.starts_with(&c.root),
        "output directory must be outside source root",
    )?;
    let compiler_hash = file_hash(&c.compiler)?;
    let source = output.join("snapshot");
    fs::create_dir(&source)?;
    let inputs = snapshot(&c.root, &source)?;
    fs::write(
        output.join("inventory.json"),
        object(inputs.iter().map(|(k, v)| (k, quote(v)))),
    )?;
    let mut cases = CASES
        .iter()
        .map(|&(a, b, d, t)| (a.to_owned(), b.to_owned(), d.to_owned(), t))
        .collect::<Vec<_>>();
    for count in [0, 64, 256, 1024] {
        let relative = format!("bench-scale/{count}");
        let dir = source.join(&relative);
        fs::create_dir_all(&dir)?;
        fs::write(
            dir.join("neco-package.json"),
            "{\"name\":\"scale\",\"felis-bin-entrypoints\":[\"main.fe\"]}",
        )?;
        fs::write(dir.join("main.fe"), scale_source(count))?;
        cases.push((format!("scale-{count}"), relative, "scale".into(), 30));
    }
    let snapshot_inputs = inventory(&source)?;
    fs::write(
        output.join("snapshot-inventory.json"),
        object(snapshot_inputs.iter().map(|(k, v)| (k, quote(v)))),
    )?;
    let mut rows = vec![];
    let mut all_ok = true;
    for (name, relative, basename, timeout) in cases {
        if !c.cases.is_empty() && !c.cases.contains(&name) {
            continue;
        }
        let package = source.join(&relative);
        let mut runs = vec![];
        let mut baseline = None;
        let mut summaries = vec![];
        let mut medians = [None, None];
        for mode in if c.whole_only {
            vec![false]
        } else {
            vec![false, true]
        } {
            let mut successful = vec![];
            for index in 0..c.warmups + c.repetitions {
                let label = format!("{name}-{}-{index}", if mode { "on" } else { "off" });
                let out = output.join("artifacts");
                if out.exists() {
                    fs::remove_dir_all(&out)?;
                }
                fs::create_dir(&out)?;
                remove_generated(&source)?;
                let elf = out.join(&basename);
                let stdout = output.join(format!("{label}.stdout"));
                let stderr = output.join(format!("{label}.stderr"));
                let mut command = Command::new(&c.compiler);
                command
                    .args(["build"])
                    .arg(&package)
                    .arg("-o")
                    .arg(&elf)
                    .current_dir(&source)
                    .env_remove("NECO_RS_TEST_TIMINGS")
                    .env_remove("NECO_RS_BENCH_PHASES");
                if mode {
                    command.env("NECO_RS_BENCH_PHASES", "1");
                }
                let mut observed_process = None;
                let result: Result<(Sample, String, String)> = (|| {
                    ensure_fixed(&c.root, &inputs, &c.compiler, &compiler_hash)?;
                    ensure_fixed(&source, &snapshot_inputs, &c.compiler, &compiler_hash)?;
                    let sample =
                        measure(&mut command, Duration::from_secs(timeout), &stdout, &stderr)?;
                    observed_process = Some(sample.json());
                    ensure_fixed(&c.root, &inputs, &c.compiler, &compiler_hash)?;
                    ensure_fixed(&source, &snapshot_inputs, &c.compiler, &compiler_hash)?;
                    if sample.status != "passed" {
                        return Ok((sample, "null".into(), "null".into()));
                    }
                    let artifact = artifacts(&package, &elf)?;
                    validate_artifacts(&name, &artifact)?;
                    if let Some(previous) = &baseline {
                        check(
                            previous == &artifact,
                            "ELF/PTX bytes differ across runs or measurement modes",
                        )?;
                    } else {
                        baseline = Some(artifact.clone());
                    }
                    let phase = if mode {
                        object(phases(&fs::read_to_string(&stderr)?, sample.wall)?)
                    } else {
                        "null".into()
                    };
                    if name.starts_with("scale-") {
                        let execution = measure(
                            &mut Command::new(&elf),
                            Duration::from_secs(5),
                            &output.join("scale.stdout"),
                            &output.join("scale.stderr"),
                        )?;
                        check(
                            execution.status == "passed"
                                && fs::read(output.join("scale.stdout"))?.is_empty()
                                && fs::read(output.join("scale.stderr"))?.is_empty(),
                            "scale full-width result mismatch",
                        )?;
                    }
                    Ok((sample, object(artifact), phase))
                })();
                match result {
                    Ok((sample, artifact, phase)) => {
                        let ok = sample.status == "passed";
                        all_ok &= ok;
                        if ok && index >= c.warmups {
                            successful.push(sample.wall);
                        }
                        eprintln!("{label}: {} {:.6}s", sample.status, sample.wall);
                        runs.push(object([
                            ("mode", quote(if mode { "on" } else { "off" })),
                            (
                                "kind",
                                quote(if index < c.warmups {
                                    "warmup"
                                } else {
                                    "measured"
                                }),
                            ),
                            ("index", index.to_string()),
                            ("first_launch", (index == 0).to_string()),
                            ("status", quote(sample.status)),
                            ("measurement", sample.json()),
                            ("artifacts", artifact),
                            ("phases", phase),
                            ("error", "null".into()),
                        ]));
                        if !ok {
                            break;
                        }
                    }
                    Err(err) => {
                        all_ok = false;
                        runs.push(object([
                            ("mode", quote(if mode { "on" } else { "off" })),
                            ("index", index.to_string()),
                            (
                                "kind",
                                quote(if index < c.warmups {
                                    "warmup"
                                } else {
                                    "measured"
                                }),
                            ),
                            ("first_launch", (index == 0).to_string()),
                            ("error", quote(&err.to_string())),
                            ("status", quote("failed")),
                            ("measurement", observed_process.unwrap_or("null".into())),
                        ]));
                        eprintln!("{label}: failed: {err}");
                        break;
                    }
                }
            }
            medians[usize::from(mode)] = median(&mut successful);
            summaries.push((if mode { "on" } else { "off" }, summary(successful)));
            if !all_ok {
                break;
            }
        }
        rows.push(object([
            ("name", quote(&name)),
            ("source", quote(&relative)),
            ("output_basename", quote(&basename)),
            ("timeout_seconds", timeout.to_string()),
            (
                "startup_manifest",
                quote(&fs::read_to_string(package.join(if name == "next-week" {
                    "ray-tracing-the-next-week-using-ptx-bin/neco-package.json"
                } else {
                    "neco-package.json"
                }))?),
            ),
            (
                "instrumentation_wall_delta_seconds",
                match (medians[0], medians[1]) {
                    (Some(off), Some(on)) => (on - off).to_string(),
                    _ => "null".into(),
                },
            ),
            ("runs", array(&runs)),
            ("successful_measured_wall", object(summaries)),
        ]));
        if !all_ok {
            break;
        }
    }
    let fixed = ensure_fixed(&c.root, &inputs, &c.compiler, &compiler_hash)
        .and_then(|_| ensure_fixed(&source, &snapshot_inputs, &c.compiler, &compiler_hash));
    let final_error = fixed.err().map(|e| e.to_string());
    all_ok &= final_error.is_none();
    let cpu = fs::read_to_string("/proc/cpuinfo")?
        .lines()
        .find(|l| l.starts_with("model name"))
        .unwrap_or("unknown")
        .to_owned();
    let report = object([
        ("schema", quote("neco-compiler-benchmark-v1")),
        ("phase_schema", quote(SCHEMA)),
        ("passed", all_ok.to_string()),
        (
            "compiler",
            quote(c.compiler.to_str().ok_or("compiler path")?),
        ),
        ("compiler_sha256", quote(&compiler_hash)),
        ("source_inventory_sha256", quote(&inventory_hash(&inputs))),
        (
            "snapshot_inventory_sha256",
            quote(&inventory_hash(&snapshot_inputs)),
        ),
        ("profile_label", quote(&c.profile)),
        ("os", quote(&fs::read_to_string("/proc/version")?)),
        ("cpu", quote(&cpu)),
        (
            "startup",
            quote("as specified by each copied neco-package.json; no override"),
        ),
        ("warmups", c.warmups.to_string()),
        ("repetitions", c.repetitions.to_string()),
        (
            "cache_policy",
            quote(
                "serial fresh processes; ELF and all snapshot .neco directories removed before each build; OS cache uncontrolled",
            ),
        ),
        (
            "inventory_policy",
            quote(
                "source/manifest/Rust-source superset; supplied compiler hash is not an attestation that it was built from this source",
            ),
        ),
        (
            "rss_method",
            quote(
                "Linux x86-64 wait4 ru_maxrss KiB; not simultaneous process-tree peak or phase peak",
            ),
        ),
        ("cases", array(&rows)),
        (
            "final_error",
            final_error.map(|e| quote(&e)).unwrap_or("null".into()),
        ),
    ]);
    fs::write(output.join("report.json"), report + "\n")?;
    check(
        all_ok,
        "benchmark failed; inspect report.json and per-run logs",
    )
}
fn main() {
    if let Err(err) = config().and_then(|c| run(&c)) {
        eprintln!("compiler-benchmark: {err}");
        std::process::exit(1);
    }
}
#[cfg(test)]
mod tests;
