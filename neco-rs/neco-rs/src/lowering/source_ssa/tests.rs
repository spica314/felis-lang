mod cuda;
mod execution;
mod never;
mod package_execution;
mod patterns;
mod process_owners;
mod ptx;
mod ptx_integration;
use super::*;
use neco_rs_parser::{NativeLinkMode, ParsedPackage, ParsedSourceFile, SourceFileRole};
#[cfg(unix)]
use std::os::unix::process::ExitStatusExt;
use std::path::PathBuf;
pub(in crate::lowering) fn package(source: &str) -> ParsedPackage {
    let source = if source.contains("checked_open") {
        format!(
            r#"#fn checked_open : (path : PathBuf) -> (flags : i32) -> (mode : i32) -> (PathBuf, FileDescriptor) #with IO {{
          #let (path, result) <- IO::sys_open path flags mode;
          #match result {{ std_core::result::Result::ok _ _ fd => (path, fd), std_core::result::Result::err _ _ code => {{ #let _ : () = #match path {{ PathBuf::path a n => array_free a, }}; #let _ <- IO::sys_exit 1i32; }}, }}
        }} {source}"#
        )
    } else {
        source.to_owned()
    };
    let (tokens, syntax) = neco_rs_parser::parse_source(&source).unwrap();
    ParsedPackage {
        root_dir: PathBuf::from("/tmp/source-ssa"),
        manifest_path: PathBuf::from("/tmp/source-ssa/neco-package.json"),
        manifest: neco_rs_parser::PackageManifest {
            name: "source_ssa".into(),
            dependencies: vec![],
            felis_lib_entrypoint: None,
            felis_bin_entrypoints: vec![],
            felis_test_entrypoints: vec![],
            native_link_mode: NativeLinkMode::KernelStart,
            native_libraries: vec![],
            native_library_sonames: Default::default(),
        },
        source_files: vec![ParsedSourceFile {
            source: None,
            path: PathBuf::from("/tmp/source-ssa/src/main.fe"),
            role: SourceFileRole::BinaryEntrypoint,
            tokens,
            syntax: syntax.unwrap(),
        }],
    }
}

fn result_package() -> ParsedPackage {
    let mut p = package(include_str!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../std/std_core/src/result.fe"
    )));
    p.manifest.name = "std_core".into();
    p.root_dir = PathBuf::from("/tmp/std_core");
    p.source_files[0].path = p.root_dir.join("src/result.fe");
    p.source_files[0].role = SourceFileRole::Module;
    p.manifest.felis_lib_entrypoint = Some(PathBuf::from("src/lib.fe"));
    let (tokens, syntax) = neco_rs_parser::parse_source("#pub #mod result;").unwrap();
    p.source_files.push(ParsedSourceFile {
        source: None,
        path: p.root_dir.join("src/lib.fe"),
        role: SourceFileRole::LibraryEntrypoint,
        tokens,
        syntax: syntax.unwrap(),
    });
    p
}
fn lower_with_result(package: &ParsedPackage) -> Result<SourceModule> {
    let packages = vec![result_package(), package.clone()];
    super::super::visibility::validate(&packages)?;
    let packages = super::super::type_aliases::expand(packages)?;
    let target = packages.last().unwrap();
    let (entry, _) = super::super::select_source_entrypoint(target)?;
    let symbols = super::super::symbol::SymbolTable::build(&packages);
    let entry = symbols.function_key(&entry);
    let mut declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols)?;
    declarations.prepare_package_initialization(target, &symbols)?;
    let checked = ValidatedSource(declarations.validate()?);
    checked.validate_cpu_runtime_acceptance(&entry)?;
    checked.lower_to_ssa(&entry)
}
fn lower(source: &str) -> Result<SourceModule> {
    let packages = if source.contains("IO::sys_open") || source.contains("checked_open") {
        vec![result_package(), package(source)]
    } else {
        vec![package(source)]
    };
    let symbols = super::super::symbol::SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols)?;
    ValidatedSource(declarations.validate()?).lower_to_ssa("run")
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn execute(source: &str, expected: i32) -> SourceModule {
    execute_module(lower(source).unwrap(), source, expected)
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn execute_module(source_module: SourceModule, source: &str, expected: i32) -> SourceModule {
    use std::os::unix::fs::PermissionsExt;
    let verified = c::verify(&source_module.module).unwrap();
    c::verify_owned(&source_module.module).unwrap();
    let bytes = crate::codegen::common_ir::executable_with_data(
        &verified,
        source_module.entry,
        &source_module.data,
    )
    .unwrap()
    .to_bytes()
    .unwrap();
    assert_eq!(
        bytes,
        crate::codegen::common_ir::executable_with_data(
            &verified,
            source_module.entry,
            &source_module.data
        )
        .unwrap()
        .to_bytes()
        .unwrap()
    );
    static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let path = std::env::temp_dir().join(format!(
        "neco-source-ssa-{}-{}.elf",
        std::process::id(),
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    ));
    std::fs::write(&path, bytes).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    let status = (0..20)
        .find_map(|attempt| match std::process::Command::new(&path).status() {
            Ok(status) => Some(status),
            Err(e) if e.raw_os_error() == Some(26) && attempt < 19 => {
                std::thread::sleep(std::time::Duration::from_millis(10));
                None
            }
            Err(e) => panic!("run ELF: {e}"),
        })
        .unwrap();
    if status.code() == Some(expected) {
        std::fs::remove_file(&path).unwrap();
    } else {
        eprintln!(
            "failure ELF: {} status: {:?} data: {:?}\n{}",
            path.display(),
            status,
            source_module.data,
            verified.dump()
        );
    }
    assert_eq!(status.code(), Some(expected), "source: {source}");
    source_module
}
fn standard(source: &str) -> SourceModule {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/std-safetensors-batch");
    let neco_rs_parser::ParsedRoot::Package(mut package) =
        neco_rs_parser::parse_root(root).unwrap()
    else {
        panic!()
    };
    package.source_files[0].append_source(source).unwrap();
    let packages = super::super::package::collect_owned_packages(&package, None).unwrap();
    let symbols = super::super::symbol::SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("run")
        .unwrap()
}

fn command_output(command: &mut std::process::Command) -> std::process::Output {
    for attempt in 0..20 {
        match command.output() {
            Ok(output) => return output,
            Err(e) if e.raw_os_error() == Some(26) && attempt < 19 => {
                std::thread::sleep(std::time::Duration::from_millis(10))
            }
            Err(e) => panic!("run command: {e}"),
        }
    }
    unreachable!()
}

fn normal_package_bytes(package: &ParsedPackage) -> Result<Vec<u8>> {
    static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let output = std::env::temp_dir().join(format!(
        "neco-source-driver-{}-{}.elf",
        std::process::id(),
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    ));
    let result = crate::emit_package(package, &output).and_then(|()| {
        std::fs::read(&output).map_err(|source| Error::Io {
            path: Some(output.clone()),
            source,
        })
    });
    if output.exists() {
        std::fs::remove_file(&output).unwrap();
    }
    result
}

// Checked-in acceptance and default-input execution expectations.
include!("stock_tests.rs");

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
type SourceAuditOutput = (std::process::ExitStatus, Vec<u8>, Vec<u8>);

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SourceAuditFailureKind {
    Timeout,
    StdoutBound,
    StderrBound,
    Spawn,
    Io,
    Configuration,
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[derive(Debug)]
struct SourceAuditFailure {
    kind: SourceAuditFailureKind,
    detail: String,
    elapsed: std::time::Duration,
    child_elapsed: Option<std::time::Duration>,
    scheduler: Option<SourceAuditScheduler>,
    stdout_bytes: Option<u64>,
    stderr_bytes: Option<u64>,
    timeout: std::time::Duration,
    stdout_limit: u64,
    stderr_limit: u64,
    status: Option<std::process::ExitStatus>,
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
impl std::fmt::Display for SourceAuditFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "audit {:?}: {}; elapsed={:?} child_elapsed={:?} scheduler_cpu_time={:?} scheduler_runqueue_wait={:?} scheduler_timeslices={:?} stdout_bytes={:?} stderr_bytes={:?} timeout={:?} stdout_limit={} stderr_limit={} child_status={:?}",
            self.kind,
            self.detail,
            self.elapsed,
            self.child_elapsed,
            self.scheduler.as_ref().map(|s| s.cpu_time),
            self.scheduler.as_ref().map(|s| s.runqueue_wait),
            self.scheduler.as_ref().map(|s| s.timeslices),
            self.stdout_bytes,
            self.stderr_bytes,
            self.timeout,
            self.stdout_limit,
            self.stderr_limit,
            self.status
        )
    }
}

// A best-effort pre-kill snapshot, not an attribution of the failure. Linux
// schedstat reports time on CPU, runqueue wait, and timeslices. In particular,
// zero runqueue wait can mean scheduler statistics are disabled. Failure to
// inspect /proc must never replace the original timeout/output-bound outcome.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[derive(Debug)]
struct SourceAuditScheduler {
    cpu_time: std::time::Duration,
    runqueue_wait: std::time::Duration,
    timeslices: u64,
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_scheduler(pid: u32) -> Option<SourceAuditScheduler> {
    use std::io::Read;
    let mut text = String::new();
    std::fs::File::open(format!("/proc/{pid}/schedstat"))
        .ok()?
        .take(129)
        .read_to_string(&mut text)
        .ok()?;
    if text.len() > 128 {
        return None;
    }
    let mut fields = text.split_whitespace();
    let cpu_time = std::time::Duration::from_nanos(fields.next()?.parse().ok()?);
    let runqueue_wait = std::time::Duration::from_nanos(fields.next()?.parse().ok()?);
    let timeslices = fields.next()?.parse().ok()?;
    if fields.next().is_some() {
        return None;
    }
    Some(SourceAuditScheduler {
        cpu_time,
        runqueue_wait,
        timeslices,
    })
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[derive(Clone, Copy)]
struct SourceAuditBounds {
    timeout: std::time::Duration,
    stdout: u64,
    stderr: u64,
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_run(
    bytes: &[u8],
    name: &str,
) -> std::result::Result<SourceAuditOutput, Box<SourceAuditFailure>> {
    source_audit_run_with_stdout_limit(bytes, name, 2_000_000)
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_run_with_stdout_limit(
    bytes: &[u8],
    name: &str,
    stdout_limit: u64,
) -> std::result::Result<SourceAuditOutput, Box<SourceAuditFailure>> {
    let timeout = source_audit_timeout_seconds(std::env::var("NECO_RS_AUDIT_TIMEOUT_SECONDS"));
    let Some(timeout) = timeout else {
        return Err(Box::new(SourceAuditFailure {
            kind: SourceAuditFailureKind::Configuration,
            detail: "NECO_RS_AUDIT_TIMEOUT_SECONDS must be positive integer seconds".into(),
            elapsed: std::time::Duration::ZERO,
            child_elapsed: None,
            scheduler: None,
            stdout_bytes: None,
            stderr_bytes: None,
            timeout: std::time::Duration::ZERO,
            stdout_limit,
            stderr_limit: 2_000_000,
            status: None,
        }));
    };
    source_audit_run_bounded(
        bytes,
        name,
        SourceAuditBounds {
            timeout: std::time::Duration::from_secs(timeout),
            stdout: stdout_limit,
            stderr: 2_000_000,
        },
    )
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_timeout_seconds(
    value: std::result::Result<String, std::env::VarError>,
) -> Option<u64> {
    match value {
        Ok(value) => value.parse::<u64>().ok().filter(|n| *n > 0),
        Err(std::env::VarError::NotPresent) => Some(4),
        Err(_) => None,
    }
}

// Always isolate and terminate the whole child process group, including when the
// leader exits before a descendant. File capture avoids pipe-drain deadlocks.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
struct SourceAuditChild(std::process::Child, bool);

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
impl SourceAuditChild {
    fn stop(&mut self) -> std::io::Result<std::process::ExitStatus> {
        if self.1 {
            return self.0.wait();
        }
        unsafe extern "C" {
            fn kill(pid: i32, signal: i32) -> i32;
        }
        // SAFETY: process_group(0) made this child's PID its private PGID.
        let result = unsafe { kill(-(self.0.id() as i32), 9) };
        let error = (result != 0).then(std::io::Error::last_os_error);
        self.1 = error.as_ref().is_none_or(|e| e.raw_os_error() == Some(3));
        let status = self.0.wait()?;
        if let Some(error) = error
            && error.raw_os_error() != Some(3)
        {
            return Err(error);
        }
        Ok(status)
    }
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
impl Drop for SourceAuditChild {
    fn drop(&mut self) {
        let _ = self.stop();
    }
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_run_bounded(
    bytes: &[u8],
    name: &str,
    bounds: SourceAuditBounds,
) -> std::result::Result<SourceAuditOutput, Box<SourceAuditFailure>> {
    use SourceAuditFailureKind as Kind;
    use std::os::unix::{fs::PermissionsExt, process::CommandExt};
    use std::process::{Command, Stdio};
    let start = std::time::Instant::now();
    let mut dir = None;
    let mut status = None;
    let mut sizes = (None, None);
    let mut child_elapsed = None;
    let mut scheduler = None;
    let result = (|| -> std::result::Result<SourceAuditOutput, (Kind, String)> {
        let io = |e: std::io::Error| (Kind::Io, e.to_string());
        // Atomic create plus a fresh nonce also separates processes whose PID
        // namespaces assign the same PID in a shared TMPDIR.
        static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        for _ in 0..20 {
            let nonce = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_err(|e| (Kind::Io, e.to_string()))?
                .as_nanos();
            let candidate = std::env::temp_dir().join(format!(
                "neco-source-audit-{name}-{}-{nonce}-{}",
                std::process::id(),
                NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            ));
            match std::fs::create_dir(&candidate) {
                Ok(()) => {
                    dir = Some(candidate);
                    break;
                }
                Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
                Err(e) => return Err(io(e)),
            }
        }
        let dir = dir.as_ref().ok_or_else(|| {
            (
                Kind::Io,
                "temporary directory collision retry exhausted".into(),
            )
        })?;
        let path = dir.join("binary");
        let out = dir.join("stdout");
        let err = dir.join("stderr");
        std::fs::write(&path, bytes).map_err(io)?;
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).map_err(io)?;
        let mut command = Command::new(&path);
        command
            .current_dir(dir)
            .process_group(0)
            .stdin(Stdio::null())
            .stdout(std::fs::File::create(&out).map_err(io)?)
            .stderr(std::fs::File::create(&err).map_err(io)?);
        let mut attempt = 0;
        let mut child = SourceAuditChild(
            loop {
                match command.spawn() {
                    Ok(child) => break child,
                    Err(e) if e.raw_os_error() == Some(26) && attempt < 19 => {
                        attempt += 1;
                        std::thread::sleep(std::time::Duration::from_millis(10));
                    }
                    Err(e) => return Err((Kind::Spawn, e.to_string())),
                }
            },
            false,
        );
        // Keep the existing child-runtime bound, excluding artifact preparation.
        let child_start = std::time::Instant::now();
        let failure = loop {
            sizes = (
                Some(std::fs::metadata(&out).map_err(io)?.len()),
                Some(std::fs::metadata(&err).map_err(io)?.len()),
            );
            if sizes.0.unwrap() > bounds.stdout {
                break Some(Kind::StdoutBound);
            }
            if sizes.1.unwrap() > bounds.stderr {
                break Some(Kind::StderrBound);
            }
            if let Some(done) = child.0.try_wait().map_err(io)? {
                status = Some(done);
                break None;
            }
            if child_start.elapsed() >= bounds.timeout {
                break Some(Kind::Timeout);
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        };
        child_elapsed = Some(child_start.elapsed());
        if failure.is_some() {
            // Capture while the direct child still exists, before kill/reap.
            scheduler = source_audit_scheduler(child.0.id());
        }
        let stopped = child.stop().map_err(io)?;
        status = Some(status.unwrap_or(stopped));
        // Drop before reading/removing files; no descendant can keep writing.
        drop(child);
        sizes = (
            Some(std::fs::metadata(&out).map_err(io)?.len()),
            Some(std::fs::metadata(&err).map_err(io)?.len()),
        );
        if let Some(kind) = failure {
            return Err((kind, format!("{name}: child execution stopped")));
        }
        if sizes.0.unwrap() > bounds.stdout {
            return Err((Kind::StdoutBound, name.into()));
        }
        if sizes.1.unwrap() > bounds.stderr {
            return Err((Kind::StderrBound, name.into()));
        }
        Ok((
            status.unwrap(),
            std::fs::read(out).map_err(io)?,
            std::fs::read(err).map_err(io)?,
        ))
    })();
    let cleanup = dir.map(std::fs::remove_dir_all).transpose();
    let result = match (result, cleanup) {
        (Ok(_), Err(e)) => Err((Kind::Io, format!("cleanup: {e}"))),
        (Err((kind, detail)), Err(e)) => Err((kind, format!("{detail}; cleanup: {e}"))),
        (result, _) => result,
    };
    result.map_err(|(kind, detail)| {
        Box::new(SourceAuditFailure {
            kind,
            detail,
            elapsed: start.elapsed(),
            child_elapsed,
            scheduler,
            stdout_bytes: sizes.0,
            stderr_bytes: sizes.1,
            timeout: bounds.timeout,
            stdout_limit: bounds.stdout,
            stderr_limit: bounds.stderr,
            status,
        })
    })
}

include!("acceptance_tests.rs");

#[test]
fn rc_array_sparse_lifecycle() {
    execute(
        r#"
        #entrypoint run;
        #fn run : () #with IO {
            #let a = arrayvl_new (Rc i32) 3i32;
            #let a = array_set a 1i32 (rc_new i32 37i32);
            #let (a,r) = array_share_get a 1i32;
            #let (a,b) = array_share_clone a;
            #let a = arrayvl_resize a 1i32;
            array_free a;
            #let b = arrayvl_resize b 5i32;
            #let b = array_set b 1i32 (rc_new i32 9i32);
            array_free b;
            #let (r,n) = rc_read i32 r;
            rc_release i32 r;
            #let _ : () <- IO::sys_exit n; ()
        }
    "#,
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn rc_array_kind_and_type_argument_constraints_are_distinct() {
    let declarations = "#fn share : (F : Type[0] -> Type[0]) -> (t : Type[0]) -> (a : ArrayVL t) -> (ArrayVL t,t) { array_share_get a 0i32 } #fn forward : (G : Type[0] -> Type[0]) -> (u : Type[0]) -> (a : ArrayVL u) -> (ArrayVL u,u) { share G u a }";
    execute(
        &format!(
            "{declarations} #fn run : () #with IO {{ #let a = arrayvl_new (Rc i32) 1i32; #let a = array_set a 0i32 (rc_new i32 37i32); #let (a,r) = forward Rc (Rc i32) a; array_free a; #let (r,n) = rc_read i32 r; rc_release i32 r; #let _ : () <- IO::sys_exit n; () }}"
        ),
        37,
    );
    let error=lower(&format!("{declarations} #fn unused : () {{ #let a = arrayvl_new i32 1i32; #let (a,n) = forward Rc i32 a; array_free a; () }} #fn run : () {{ () }}")).err().expect("scalar sharing must be rejected").to_string();
    assert!(
        error.contains("array sharing requires Rc elements"),
        "{error}"
    );
}

#[test]
fn i64_bits_reject_mismatched_operands_and_float_operations() {
    for expression in [
        "i64_xor 1i64 1i32",
        "i64_shl 1i32 1i64",
        "i64_shr 1i64 1f32",
        "f32_xor 1f32 2f32",
    ] {
        assert!(
            lower(&format!("#fn run : i64 {{ {expression} }}")).is_err(),
            "{expression}"
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn unsigned_literals_arithmetic_conversions_and_faults() {
    for (ty, max, high, bits) in [
        ("u32", u32::MAX as u64, 1u64 << 31, 32),
        ("u64", u64::MAX, 1u64 << 63, 64),
    ] {
        let checks = [
            format!("{ty}_eq ({ty}_add {max}{ty} 1{ty}) 0{ty}"),
            format!("{ty}_eq ({ty}_sub 0{ty} 1{ty}) {max}{ty}"),
            format!("{ty}_eq ({ty}_mul {max}{ty} 2{ty}) {}{ty}", max - 1),
            format!("{ty}_gt {high}{ty} 1{ty}"),
            format!("{ty}_eq ({ty}_div {max}{ty} {high}{ty}) 1{ty}"),
            format!("{ty}_eq ({ty}_mod {max}{ty} {high}{ty}) {}{ty}", high - 1),
            format!("{ty}_eq ({ty}_shr {high}{ty} {max}{ty}) 1{ty}"),
            format!("{ty}_eq ({ty}_shl 1{ty} {bits}{ty}) 1{ty}"),
            format!("{ty}_eq ({ty}_shl {max}{ty} 0{ty}) {max}{ty}"),
            format!("{ty}_eq ({ty}_shr {max}{ty} 0{ty}) {max}{ty}"),
            format!("{ty}_eq ({ty}_shl 1{ty} {}{ty}) 2{ty}", bits + 1),
            format!("{ty}_eq ({ty}_xor {max}{ty} {high}{ty}) {}{ty}", high - 1),
        ];
        for check in checks {
            execute(
                &format!("#fn run : i32 {{ #if {check} {{ 37i32 }} #else {{ 1i32 }} }}"),
                37,
            );
        }
        for op in ["div", "mod"] {
            execute(
                &format!("#fn run : i32 {{ i32_from_{ty} ({ty}_{op} 1{ty} 0{ty}) }}"),
                101,
            );
            execute(
                &format!(
                    "#fn run : i32 {{ #if true {{ 37i32 }} #else {{ i32_from_{ty} ({ty}_{op} 1{ty} 0{ty}) }} }}"
                ),
                37,
            );
        }
    }
    for check in [
        "u32_eq 0xffffffffu32 4294967295u32",
        "u64_eq 0xFFFFFFFFFFFFFFFFu64 18446744073709551615u64",
        "u64_eq (u64_from_i32 (-1i32)) 18446744073709551615u64",
        "i64_eq (i64_from_u64 18446744073709551615u64) (-1i64)",
        "i64_eq (i64_from_u32 4294967295u32) 4294967295i64",
        "u32_eq (u32_from_i64 (-1i64)) 4294967295u32",
        "u64_eq (u64_from_u32 4294967295u32) 4294967295u64",
        "u32_eq (u32_from_u64 18446744073709551615u64) 4294967295u32",
    ] {
        execute(
            &format!("#fn run : i32 {{ #if {check} {{ 37i32 }} #else {{ 1i32 }} }}"),
            37,
        );
    }
}

#[test]
fn unsigned_source_rejects_range_type_float_and_index_errors() {
    for src in [
        "#fn run : u32 { 4294967296u32 }",
        "#fn run : u64 { 18446744073709551616u64 }",
        "#fn run : u32 { -1u32 }",
        "#fn run : u64 { -0x1u64 }",
        "#fn run : u32 { u32_add 1u32 1i32 }",
        "#fn run : u64 { u64_add 1u64 1u32 }",
        "#fn run : u32 { 1i32 }",
        "#fn run : u64 { u64_from_f32 1f32 }",
        "#fn run : f32 { f32_from_u32 1u32 }",
        "#fn run : u64 { u64_from_u64 1u64 }",
        "#fn run : () { #let a = arrayvl_new u32 1i32; #let (a,n) = array_get a 0u32; array_free a; () }",
        "#fn run : () { #let a = arrayvl_new u64 1u64; array_free a; () }",
    ] {
        assert!(lower(src).is_err(), "accepted: {src}");
    }
}

#[test]
fn unsigned_containers_reject_owner_reuse_and_typed_cuda_mismatch() {
    for ty in ["u32", "u64"] {
        for body in [
            format!("#let a = arrayvl_new {ty} 1i32; array_free a; array_free a;"),
            format!("#let r = rc_new {ty} 1{ty}; rc_release {ty} r; rc_release {ty} r;"),
            format!("#let a = arrayvl_new {ty} 1i32; #let b = a; array_free a; array_free b;"),
        ] {
            assert!(lower(&format!("#fn run : () {{ {body} () }}")).is_err());
        }
    }
    let source = r#"#fn kernel : (x : u32) -> (y : u64) -> () #with PTX { () }
    #compile_ptx kernel #to ptx;
    #fn run : () #with IO { #let (_,device) <- IO::cu_device_get 0i32; #let (_,ctx) <- IO::cu_ctx_create_v2 0i32 device;
    #let (_,module) <- IO::cu_module_load_data ptx; #let (_,f) <- IO::cu_module_get_function module "kernel";
    #let _ <- IO::cu_launch_typed kernel (1i32,1u64) 1i32 1i32 1i32 1i32 1i32 1i32;
    #let _ <- IO::cu_module_unload module; #let _ <- IO::cu_ctx_destroy_v2 ctx; () }"#;
    let error = lower(source)
        .err()
        .expect("same-width signed CUDA argument accepted")
        .to_string();
    assert!(
        error.contains("expected (u32, u64)") && error.contains("got (i32, u64)"),
        "{error}"
    );
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[path = "contextual_tests.rs"]
mod contextual_tests;

#[test]
fn source_generic_impl_specialization_retains_growth_reset_and_permutation_checks() {
    let prefix = r#"#bind_builtin "i32" #as i32; #bind_builtin "u8" #as u8; #trait Eval : (v : Type[0]) -> Type[0] { eval : () -> i32, }
        #type Box : (t : Type[0]) -> Type[0] { box : (t : Type[0]) -> t -> Box t, }
        #type Pair : (a : Type[0]) -> (b : Type[0]) -> Type[0] { pair : (a : Type[0]) -> (b : Type[0]) -> a -> b -> Pair a b, }
    "#;
    let grow = format!(
        "{prefix} #impl (t:Type[0]) : Eval (Box t) {{#fn eval:(u:())->i32{{Eval::eval (Box (Box t)) ()}}}} #fn run:i32{{Eval::eval (Box i32) ()}}"
    );
    let error = lower(&grow).err().unwrap().to_string();
    assert!(
        error.contains("non-finite function specialization expansion"),
        "{error}"
    );
    for source in [
        "#impl (t:Type[0]) : Eval (Box t) {#fn eval:(u:())->i32{Eval::eval (Box i32) ()}} #fn run:i32{Eval::eval (Box (Box i32)) ()}",
        "#impl (a:Type[0]) (b:Type[0]) : Eval (Pair a b) {#fn eval:(u:())->i32{Eval::eval (Pair b a) ()}} #fn run:i32{Eval::eval (Pair i32 u8) ()}",
    ] {
        let module = lower(&format!("{prefix}{source}")).unwrap();
        c::verify_owned(&module.module).unwrap();
        assert!(module.module.functions.len() < 10);
    }
}
