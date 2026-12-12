use std::fmt;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Duration;

mod cli;
mod codegen;
mod compiler_pipeline;
pub use neco_rs_frontend::diagnostic;
pub use neco_rs_ir::core_ir;
mod lowering;
mod native_linker;
mod package_artifacts;
use neco_rs_frontend::primitives;
mod source_map;
pub use lowering::proofs;
#[cfg(test)]
mod tests;

use neco_rs_parser::parse_root;

#[derive(Debug)]
pub enum Error {
    Usage(String),
    Diagnostic(Box<diagnostic::Diagnostic>),
    Io {
        path: Option<PathBuf>,
        source: std::io::Error,
    },
    Elf(neco_rs_elf::Error),
    DynamicElf(neco_rs_elf::DynamicError),
    Parse(neco_rs_parser::Error),
    RunTerminatedBySignal,
    Unsupported(String),
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Diagnostic(diagnostic) => diagnostic.fmt(f),
            Self::Usage(message) | Self::Unsupported(message) => f.write_str(message),
            Self::Io {
                path: Some(path),
                source,
            } => write!(f, "{}: {}", path.display(), source),
            Self::Io { path: None, source } => source.fmt(f),
            Self::Elf(source) => source.fmt(f),
            Self::DynamicElf(source) => source.fmt(f),
            Self::Parse(source) => source.fmt(f),
            Self::RunTerminatedBySignal => f.write_str("run target terminated without exit status"),
        }
    }
}

impl std::error::Error for Error {}

impl From<neco_rs_frontend::Error> for Error {
    fn from(value: neco_rs_frontend::Error) -> Self {
        match value {
            neco_rs_frontend::Error::Diagnostic(diagnostic) => Self::Diagnostic(diagnostic),
            neco_rs_frontend::Error::Unsupported(message) => Self::Unsupported(message),
        }
    }
}

impl From<neco_rs_parser::Error> for Error {
    fn from(value: neco_rs_parser::Error) -> Self {
        if let neco_rs_parser::Error::Error1(error) = &value
            && let Some(source) = &error.source
        {
            let mut sources = neco_rs_parser::source_map::SourceMap::default();
            // Parsing may fail before a package/AST exists. Keep the observed
            // path rather than guessing a package identity or rereading disk.
            let file = sources.register(
                error
                    .path
                    .as_ref()
                    .map(|p| p.display().to_string())
                    .unwrap_or_else(|| "<source>".into()),
                source.clone(),
            );
            let primary = error
                .span
                .filter(|_| !error.span_is_fallback)
                .and_then(|span| sources.parser_span(file, span).ok());
            let mut diagnostic = diagnostic::Diagnostic::new("ESYNTAX001", &error.message, sources);
            diagnostic.primary = primary.map(|span| diagnostic::Label {
                span,
                message: "syntax error here".into(),
            });
            return Self::Diagnostic(Box::new(diagnostic));
        }
        Self::Parse(value)
    }
}

impl From<neco_rs_elf::Error> for Error {
    fn from(value: neco_rs_elf::Error) -> Self {
        Self::Elf(value)
    }
}

impl From<neco_rs_elf::DynamicError> for Error {
    fn from(value: neco_rs_elf::DynamicError) -> Self {
        Self::DynamicElf(value)
    }
}

impl From<neco_rs_linker::Error> for Error {
    fn from(value: neco_rs_linker::Error) -> Self {
        match value {
            neco_rs_linker::Error::InvalidImage(message) => Self::Unsupported(message),
            neco_rs_linker::Error::DynamicElf(error) => Self::DynamicElf(error),
        }
    }
}

pub type Result<T> = std::result::Result<T, Error>;

// Optional host compiler phases; normal builds and budget runs emit nothing.
pub(crate) fn measure_compilation<T>(phase: &str, operation: impl FnOnce() -> T) -> T {
    let started = std::env::var_os("NECO_RS_TEST_TIMINGS").map(|_| std::time::Instant::now());
    let result = operation();
    if let Some(started) = started {
        eprintln!(
            "compiler-time phase={phase} seconds={:.6}",
            started.elapsed().as_secs_f64()
        );
    }
    result
}

// Optional consecutive subphase measurements, with no clock reads when disabled.
pub(crate) struct CompilationPhases(Option<std::time::Instant>);
impl CompilationPhases {
    pub(crate) fn new() -> Self {
        Self(std::env::var_os("NECO_RS_TEST_TIMINGS").map(|_| std::time::Instant::now()))
    }
    pub(crate) fn finish(&mut self, phase: &str) {
        if let Some(started) = &mut self.0 {
            eprintln!(
                "compiler-time phase={phase} seconds={:.6}",
                started.elapsed().as_secs_f64()
            );
            *started = std::time::Instant::now();
        }
    }
}

// Versioned public build measurements. These deliberately include all verification.
fn benchmark_phase<T>(phase: &str, operation: impl FnOnce() -> T) -> T {
    let started = std::env::var_os("NECO_RS_BENCH_PHASES").map(|_| std::time::Instant::now());
    let result = operation();
    if let Some(started) = started {
        eprintln!(
            "neco-bench-v1 schema=checked-source-ssa-v2 phase={phase} seconds={:.9}",
            started.elapsed().as_secs_f64()
        );
    }
    result
}

/// Emit a Linux x86-64 executable from verified common IR.
///
/// The entry must be a CPU function with no parameters and an i32 result.
/// Emission additionally verifies linear ownership. Typed LeakBox and owned
/// scalar/LeakBox arrays, nominal variants and recursive Rc callbacks are
/// supported, as are typed descriptors and kernel-start IO. Static data
/// references require an explicit artifact table through the internal image
/// boundary; native/CUDA imports require its libc-start mode. PTX bodies remain
/// separate artifacts. Source compilation uses the same verified backend.
pub fn compile_core_ir_to_elf(
    module: &core_ir::VerifiedModule<'_>,
    entry: core_ir::FunctionId,
) -> Result<Vec<u8>> {
    codegen::common_ir::executable_with_data(module, entry, &core_ir::StaticData::default())?
        .to_bytes()
        .map_err(Error::from)
}

pub fn run_cli<I>(args: I) -> Result<i32>
where
    I: IntoIterator<Item = String>,
{
    let args: Vec<String> = args.into_iter().collect();
    if args.get(1).is_some_and(|arg| arg == "fmt") {
        return Ok(cli::format::run(args.into_iter().skip(2)));
    }
    let options = cli::CliOptions::parse(args)?;
    if options.command == cli::CliCommand::CheckProofs && !options.input.is_dir() {
        return Err(Error::Usage(
            "check-proofs requires a package directory".into(),
        ));
    }
    let parsed = benchmark_phase("parse_root", || {
        measure_compilation("parse-root", || parse_root(&options.input))
    })?;
    match options.command {
        cli::CliCommand::CheckProofs => {
            let report = proofs::check_parsed(parsed)
                .map_err(|error| Error::Unsupported(error.to_string()))?;
            println!(
                "checked {} target theorem(s), {} referenced dependency theorem(s)",
                report.target_theorems().len(),
                report.dependency_theorems().len()
            );
            for theorem in report.target_theorems() {
                println!("checked {theorem}");
            }
            Ok(0)
        }
        cli::CliCommand::Build => {
            let (package, output) = benchmark_phase("selection", || -> Result<_> {
                Ok(match options.output {
                    Some(output) => (cli::select_package_for_build(parsed, &output)?, output),
                    None => {
                        let package = cli::select_package_for_default_build(parsed)?;
                        let output = cli::default_output_path(&package);
                        (package, output)
                    }
                })
            })?;
            emit_package_with_source_map(
                &package,
                &output,
                options.source_map.as_deref(),
                options.sysroot.as_deref(),
            )?;
            Ok(0)
        }
        cli::CliCommand::Run => {
            let package = cli::select_package_for_run(parsed, options.binary_name.as_deref())?;
            let output = cli::default_output_path(&package);
            emit_package_with_source_map(&package, &output, None, options.sysroot.as_deref())?;
            run_output(&output)
        }
        cli::CliCommand::Test => {
            for package in cli::select_packages_for_test(parsed) {
                let output = cli::test_output_path(&package);
                emit_package_with_source_map(&package, &output, None, options.sysroot.as_deref())?;
                let status = run_output(&output)?;
                if status != 0 {
                    return Ok(status);
                }
            }
            Ok(0)
        }
    }
}

/// Dump verified common IR for the selected source binary. Origins are optional
/// debug metadata, not a stable machine-readable diagnostic ABI.
pub fn dump_path_core_ir(input: &Path, include_origins: bool) -> Result<String> {
    let parsed = parse_root(input)?;
    let package = cli::select_package_for_default_build(parsed)?;
    let program = compiler_pipeline::lower_package_to_ssa(&package)?;
    let verified =
        core_ir::verify(&program.module).map_err(|e| Error::Unsupported(e.to_string()))?;
    verified
        .verify_ownership()
        .map_err(|e| Error::Unsupported(e.to_string()))?;
    if include_origins {
        verified.dump_with_origins().map_err(Error::Unsupported)
    } else {
        Ok(verified.dump())
    }
}

pub fn compile_path_to_elf(input: &Path, output: &Path) -> Result<()> {
    let parsed = measure_compilation("parse-root", || parse_root(input))?;
    let package = cli::select_package_for_build(parsed, output)?;
    emit_package(&package, output)
}

/// Build an ELF and a version-1 CPU source sidecar from the same checked input.
/// Consumers must compare the sidecar's SHA-256 with the ELF before using ranges.
pub fn compile_path_to_elf_with_source_map(
    input: &Path,
    output: &Path,
    source_map: &Path,
) -> Result<()> {
    let parsed = measure_compilation("parse-root", || parse_root(input))?;
    let package = cli::select_package_for_build(parsed, output)?;
    emit_package_with_source_map(&package, output, Some(source_map), None)
}

fn emit_package(package: &neco_rs_parser::ParsedPackage, output: &Path) -> Result<()> {
    emit_package_with_source_map(package, output, None, None)
}
fn emit_package_with_source_map(
    package: &neco_rs_parser::ParsedPackage,
    output: &Path,
    source_map: Option<&Path>,
    sysroot: Option<&Path>,
) -> Result<()> {
    let program = benchmark_phase("checked_source_ssa", || {
        compiler_pipeline::lower_package_with_sysroot(package, sysroot)
    })?;
    benchmark_phase("verified_artifact_publication", || {
        // Verify and finish ELF generation before publishing any output artifacts.
        let (elf, map) = measure_compilation("emit-elf", || -> Result<_> {
            if source_map.is_some() {
                let (elf, map) = program.package_elf_with_source_map(&package.manifest)?;
                Ok((elf, Some(map)))
            } else {
                Ok((program.package_elf(&package.manifest)?, None))
            }
        })?;
        write_compiled_ptx_artifacts(package, &program)?;
        if let Some(parent) = output.parent() {
            fs::create_dir_all(parent).map_err(|source| Error::Io {
                path: Some(parent.to_path_buf()),
                source,
            })?;
        }
        if let (Some(path), Some(map)) = (source_map, map) {
            return crate::source_map::publish(output, &elf, path, map.as_bytes());
        }
        fs::write(output, elf).map_err(|source| Error::Io {
            path: Some(output.to_path_buf()),
            source,
        })?;
        cli::set_output_executable(output)?;
        Ok(())
    })
}

fn run_output(output: &Path) -> Result<i32> {
    const TEXT_FILE_BUSY: i32 = 26;
    const MAX_ATTEMPTS: usize = 20;

    let status = 'retry: {
        for attempt in 1..=MAX_ATTEMPTS {
            match Command::new(output).status() {
                Ok(status) => break 'retry status,
                Err(error)
                    if error.raw_os_error() == Some(TEXT_FILE_BUSY) && attempt < MAX_ATTEMPTS =>
                {
                    std::thread::sleep(Duration::from_millis(10));
                }
                Err(source) => {
                    return Err(Error::Io {
                        path: Some(output.to_path_buf()),
                        source,
                    });
                }
            }
        }
        unreachable!("run retry loop always returns or breaks")
    };

    status.code().ok_or(Error::RunTerminatedBySignal)
}

fn write_compiled_ptx_artifacts(
    package: &neco_rs_parser::ParsedPackage,
    program: &lowering::source_ssa::SourceModule,
) -> Result<()> {
    if program.kernels.is_empty() {
        return Ok(());
    }

    let output_dir = package.root_dir.join(".neco");
    fs::create_dir_all(&output_dir).map_err(|source| Error::Io {
        path: Some(output_dir.clone()),
        source,
    })?;

    for artifact in &program.kernels {
        let mut bytes = artifact.bytes.as_slice();
        if bytes.ends_with(&[0]) {
            bytes = &bytes[..bytes.len() - 1];
        }
        let path = output_dir.join(format!("{}.ptx", artifact.function_name()));
        fs::write(&path, bytes).map_err(|source| Error::Io {
            path: Some(path),
            source,
        })?;
    }

    Ok(())
}
