pub(crate) mod format;
mod selection;

pub(crate) use selection::{
    default_output_path, select_package_for_build, select_package_for_default_build,
    select_package_for_run, select_packages_for_test, test_output_path,
};

#[cfg(test)]
pub(crate) use selection::select_binary_from_package;

use std::fs;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

use crate::{Error, Result};

pub(crate) fn set_output_executable(output: &Path) -> Result<()> {
    #[cfg(unix)]
    {
        let mut permissions = fs::metadata(output)
            .map_err(|source| Error::Io {
                path: Some(output.to_path_buf()),
                source,
            })?
            .permissions();
        permissions.set_mode(0o755);
        fs::set_permissions(output, permissions).map_err(|source| Error::Io {
            path: Some(output.to_path_buf()),
            source,
        })?;
    }

    Ok(())
}

pub(crate) struct CliOptions {
    pub(crate) command: CliCommand,
    pub(crate) input: PathBuf,
    pub(crate) output: Option<PathBuf>,
    pub(crate) binary_name: Option<String>,
    pub(crate) sysroot: Option<PathBuf>,
    pub(crate) source_map: Option<PathBuf>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CliCommand {
    Build,
    Run,
    Test,
    CheckProofs,
}

impl CliOptions {
    pub(crate) fn parse<I>(args: I) -> Result<Self>
    where
        I: IntoIterator<Item = String>,
    {
        let mut args = args.into_iter();
        let _program = args.next();

        let mut args = args.peekable();
        let mut sysroot = None;
        if args.next_if(|arg| arg == "--sysroot").is_some() {
            sysroot = Some(parse_sysroot(args.next())?);
        }
        let Some(subcommand) = args.next() else {
            return Err(Error::Usage(usage().to_string()));
        };
        let command = match subcommand.as_str() {
            "build" => CliCommand::Build,
            "run" => CliCommand::Run,
            "test" => CliCommand::Test,
            "check-proofs" => CliCommand::CheckProofs,
            "--help" | "-h" => {
                return Err(Error::Usage(usage().to_string()));
            }
            _ if subcommand.starts_with('-') => {
                return Err(Error::Usage(format!("unknown option `{subcommand}`")));
            }
            _ => {
                return Err(Error::Usage(format!(
                    "expected `build`, `run`, or `test` subcommand, found `{subcommand}`"
                )));
            }
        };

        let mut input = None;
        let mut output = None;
        let mut binary_name = None;
        let mut source_map = None;

        while let Some(arg) = args.next() {
            match arg.as_str() {
                "--sysroot" => {
                    if sysroot.is_some() {
                        return Err(Error::Usage("expected a single --sysroot option".into()));
                    }
                    sysroot = Some(parse_sysroot(args.next())?);
                }
                "-o" | "--output" => {
                    if command != CliCommand::Build {
                        return Err(Error::Usage(
                            "--output is only supported by `build`".to_string(),
                        ));
                    }
                    let Some(path) = args.next() else {
                        return Err(Error::Usage("missing value for --output".to_string()));
                    };
                    output = Some(PathBuf::from(path));
                }
                "--source-map" => {
                    if command != CliCommand::Build {
                        return Err(Error::Usage(
                            "--source-map is only supported by `build`".into(),
                        ));
                    }
                    let path = args
                        .next()
                        .ok_or_else(|| Error::Usage("missing value for --source-map".into()))?;
                    if source_map.replace(PathBuf::from(path)).is_some() {
                        return Err(Error::Usage("expected a single --source-map option".into()));
                    }
                }
                "--bin" => {
                    if command != CliCommand::Run {
                        return Err(Error::Usage("--bin is only supported by `run`".to_string()));
                    }
                    let Some(name) = args.next() else {
                        return Err(Error::Usage("missing value for --bin".to_string()));
                    };
                    if binary_name.replace(name).is_some() {
                        return Err(Error::Usage("expected a single --bin option".to_string()));
                    }
                }
                "--help" | "-h" => {
                    return Err(Error::Usage(usage().to_string()));
                }
                _ if arg.starts_with('-') => {
                    return Err(Error::Usage(format!("unknown option `{arg}`")));
                }
                _ => {
                    if input.is_some() {
                        return Err(Error::Usage(
                            "expected a single package root path".to_string(),
                        ));
                    }
                    input = Some(PathBuf::from(arg));
                }
            }
        }

        if sysroot.is_some() && command == CliCommand::CheckProofs {
            return Err(Error::Usage("--sysroot requires build, run or test".into()));
        }
        let input = input.ok_or_else(|| Error::Usage("missing package root path".to_string()))?;
        Ok(Self {
            command,
            input,
            output,
            binary_name,
            source_map,
            sysroot,
        })
    }
}

fn parse_sysroot(value: Option<String>) -> Result<PathBuf> {
    value
        .filter(|s| !s.is_empty() && !s.starts_with('-'))
        .map(PathBuf::from)
        .ok_or_else(|| Error::Usage("missing value for --sysroot".into()))
}

fn usage() -> &'static str {
    "usage: neco-rs build <package-root> [--sysroot <root>] [-o <output-elf>] [--source-map <json>]\n       neco-rs run <package-root> [--sysroot <root>] [--bin <binary-name>]\n       neco-rs test <package-root> [--sysroot <root>]\n       neco-rs check-proofs <package-root>\n       neco-rs fmt [<package-or-workspace-root>] [--check]"
}

#[cfg(test)]
mod tests {
    use super::{CliCommand, CliOptions};

    fn parse(args: &[&str]) -> String {
        CliOptions::parse(args.iter().map(|arg| arg.to_string()))
            .map(|options| {
                let command = match options.command {
                    CliCommand::Build => "build",
                    CliCommand::Run => "run",
                    CliCommand::Test => "test",
                    CliCommand::CheckProofs => "check-proofs",
                };
                format!(
                    "command={},input={},output={},bin={}",
                    command,
                    options.input.display(),
                    options
                        .output
                        .as_ref()
                        .map(|path| path.display().to_string())
                        .unwrap_or_default(),
                    options.binary_name.as_deref().unwrap_or_default()
                )
            })
            .unwrap_or_else(|error| error.to_string())
    }

    #[test]
    fn parses_build_subcommand() {
        assert_eq!(
            parse(&["neco-rs", "build", "pkg"]),
            "command=build,input=pkg,output=,bin="
        );
        assert_eq!(
            parse(&["neco-rs", "build", "pkg", "-o", "out"]),
            "command=build,input=pkg,output=out,bin="
        );
    }

    #[test]
    fn parses_run_subcommand() {
        assert_eq!(
            parse(&["neco-rs", "run", "pkg"]),
            "command=run,input=pkg,output=,bin="
        );
        assert_eq!(
            parse(&["neco-rs", "run", "pkg", "--bin", "tool"]),
            "command=run,input=pkg,output=,bin=tool"
        );
    }

    #[test]
    fn parses_test_subcommand() {
        assert_eq!(
            parse(&["neco-rs", "test", "pkg"]),
            "command=test,input=pkg,output=,bin="
        );
    }

    #[test]
    fn allows_build_as_package_root_name() {
        assert_eq!(
            parse(&["neco-rs", "build", "build"]),
            "command=build,input=build,output=,bin="
        );
    }

    #[test]
    fn rejects_missing_or_misplaced_build_subcommand() {
        assert!(
            parse(&["neco-rs"]).contains("usage: neco-rs build <package-root> [--sysroot <root>]")
        );
        assert!(
            parse(&["neco-rs", "pkg"]).contains("expected `build`, `run`, or `test` subcommand")
        );
        assert!(
            parse(&["neco-rs", "pkg", "build"])
                .contains("expected `build`, `run`, or `test` subcommand")
        );
    }

    #[test]
    fn rejects_extra_build_token_after_package_root() {
        assert!(
            parse(&["neco-rs", "build", "pkg", "build"])
                .contains("expected a single package root path")
        );
    }

    #[test]
    fn rejects_subcommand_specific_options() {
        assert!(
            parse(&["neco-rs", "build", "pkg", "--bin", "tool"])
                .contains("--bin is only supported by `run`")
        );
        assert!(
            parse(&["neco-rs", "run", "pkg", "-o", "out"])
                .contains("--output is only supported by `build`")
        );
    }
}
