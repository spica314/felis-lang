use std::path::{Path, PathBuf};

use neco_rs_parser::{ParsedPackage, ParsedRoot, ParsedWorkspace};

use crate::{Error, Result};

mod reachability;

use reachability::reachable_binary_source_paths;

pub(crate) fn select_package_for_build(parsed: ParsedRoot, output: &Path) -> Result<ParsedPackage> {
    match parsed {
        ParsedRoot::Package(package) => select_binary_from_package(package, output),
        ParsedRoot::Workspace(workspace) => {
            let mut binary_packages = workspace_binary_packages(workspace);

            match binary_packages.len() {
                0 => Err(Error::Unsupported(
                    "workspace root does not contain a binary package".to_string(),
                )),
                1 => select_binary_from_package(binary_packages.remove(0), output),
                _ => {
                    let output_name = output_selection_name(output);
                    let matches = binary_packages
                        .into_iter()
                        .filter_map(|package| {
                            output_name_match_score(&output_name, &package.manifest.name)
                                .map(|score| (score, package))
                        })
                        .collect::<Vec<_>>();
                    if let Some(package) = select_unique_best_match(matches) {
                        return select_binary_from_package(package, output);
                    }

                    Err(Error::Unsupported(
                        "workspace root resolves to multiple binary packages; choose an output path that identifies the target package".to_string(),
                    ))
                }
            }
        }
    }
}

pub(crate) fn select_package_for_default_build(parsed: ParsedRoot) -> Result<ParsedPackage> {
    match parsed {
        ParsedRoot::Package(package) => select_default_binary_from_package(package),
        ParsedRoot::Workspace(workspace) => {
            if let Some(member) = &workspace.manifest.default_member {
                let root = workspace.root_dir.join(member);
                let package = workspace
                    .packages
                    .into_iter()
                    .find(|package| package.root_dir == root)
                    .ok_or_else(|| {
                        Error::Unsupported("workspace default member was not loaded".to_string())
                    })?;
                return select_default_binary_from_package(package);
            }
            let mut binary_packages = workspace_binary_packages(workspace);

            match binary_packages.len() {
                0 => Err(Error::Unsupported(
                    "workspace root does not contain a binary package".to_string(),
                )),
                1 => select_default_binary_from_package(binary_packages.remove(0)),
                _ => Err(Error::Unsupported(
                    "workspace root resolves to multiple binary packages; choose an output path that identifies the target package".to_string(),
                )),
            }
        }
    }
}

pub(crate) fn select_package_for_run(
    parsed: ParsedRoot,
    binary_name: Option<&str>,
) -> Result<ParsedPackage> {
    match binary_name {
        Some(binary_name) => select_package_for_named_binary(parsed, binary_name),
        None => select_package_for_default_build(parsed),
    }
}

pub(crate) fn select_packages_for_test(parsed: ParsedRoot) -> Vec<ParsedPackage> {
    match parsed {
        ParsedRoot::Package(package) => select_test_entrypoints_from_package(package),
        ParsedRoot::Workspace(workspace) => workspace
            .packages
            .into_iter()
            .flat_map(select_test_entrypoints_from_package)
            .collect(),
    }
}

fn select_test_entrypoints_from_package(package: ParsedPackage) -> Vec<ParsedPackage> {
    package
        .manifest
        .felis_test_entrypoints
        .clone()
        .into_iter()
        .filter_map(|selected| select_binary_entrypoint(package.clone(), selected).ok())
        .collect()
}

fn select_package_for_named_binary(parsed: ParsedRoot, binary_name: &str) -> Result<ParsedPackage> {
    match parsed {
        ParsedRoot::Package(package) => select_named_binary_from_package(package, binary_name),
        ParsedRoot::Workspace(workspace) => {
            let matches = workspace_binary_packages(workspace)
                .into_iter()
                .filter_map(|package| select_named_binary_from_package(package, binary_name).ok())
                .collect::<Vec<_>>();

            match matches.len() {
                0 => Err(Error::Unsupported(format!(
                    "workspace does not contain binary `{binary_name}`"
                ))),
                1 => Ok(matches.into_iter().next().expect("one match")),
                _ => Err(Error::Unsupported(format!(
                    "workspace contains multiple binaries named `{binary_name}`"
                ))),
            }
        }
    }
}

fn workspace_binary_packages(workspace: ParsedWorkspace) -> Vec<ParsedPackage> {
    workspace
        .packages
        .into_iter()
        .filter(|package| !package.manifest.felis_bin_entrypoints.is_empty())
        .collect()
}

fn select_named_binary_from_package(
    package: ParsedPackage,
    binary_name: &str,
) -> Result<ParsedPackage> {
    let selected = package
        .manifest
        .felis_bin_entrypoints
        .iter()
        .find(|path| binary_name_from_path(path) == binary_name)
        .cloned()
        .ok_or_else(|| {
            Error::Unsupported(format!("package does not contain binary `{binary_name}`"))
        })?;

    select_binary_entrypoint(package, selected)
}

pub(crate) fn select_binary_from_package(
    package: ParsedPackage,
    output: &Path,
) -> Result<ParsedPackage> {
    match package.manifest.felis_bin_entrypoints.len() {
        0 => Ok(package),
        1 => {
            let selected = package.manifest.felis_bin_entrypoints[0].clone();
            select_binary_entrypoint(package, selected)
        }
        _ => {
            let output_name = output_selection_name(output);
            let matches = package
                .manifest
                .felis_bin_entrypoints
                .iter()
                .filter_map(|path| {
                    let name = binary_name_from_path(path);
                    output_name_match_score(&output_name, &name).map(|score| (score, path.clone()))
                })
                .collect::<Vec<_>>();
            let Some(selected) = select_unique_best_match(matches) else {
                return Err(Error::Unsupported(
                    "package contains multiple binary entrypoints; choose an output path that identifies the target binary".to_string(),
                ));
            };
            select_binary_entrypoint(package, selected)
        }
    }
}

fn select_binary_entrypoint(package: ParsedPackage, selected: PathBuf) -> Result<ParsedPackage> {
    let selected_path = package.root_dir.join(&selected);
    let reachable_paths = reachable_binary_source_paths(&package.source_files, &selected_path);
    let source_files = package
        .source_files
        .into_iter()
        .filter(|file| reachable_paths.contains(&file.path))
        .collect();
    let mut manifest = package.manifest;
    manifest.felis_bin_entrypoints = vec![selected];

    Ok(ParsedPackage {
        root_dir: package.root_dir,
        manifest_path: package.manifest_path,
        manifest,
        source_files,
    })
}

fn select_default_binary_from_package(package: ParsedPackage) -> Result<ParsedPackage> {
    match package.manifest.felis_bin_entrypoints.len() {
        0 => Ok(package),
        1 => {
            let selected = package.manifest.felis_bin_entrypoints[0].clone();
            select_binary_entrypoint(package, selected)
        }
        _ => Err(Error::Unsupported(
            "package contains multiple binary entrypoints; choose an output path that identifies the target binary".to_string(),
        )),
    }
}

fn binary_name_from_path(path: &Path) -> String {
    path.file_stem()
        .and_then(|stem| stem.to_str())
        .unwrap_or_default()
        .to_string()
}

fn output_selection_name(output: &Path) -> String {
    output
        .file_name()
        .or_else(|| output.file_stem())
        .and_then(|name| name.to_str())
        .unwrap_or_default()
        .to_string()
}

fn output_name_match_score(output_name: &str, candidate: &str) -> Option<usize> {
    (output_name == candidate || output_name.contains(candidate)).then_some(candidate.len())
}

fn select_unique_best_match<T>(matches: Vec<(usize, T)>) -> Option<T> {
    let best_score = matches.iter().map(|(score, _)| *score).max()?;
    let mut best = matches
        .into_iter()
        .filter(|(score, _)| *score == best_score)
        .map(|(_, value)| value);
    let selected = best.next()?;
    if best.next().is_some() {
        None
    } else {
        Some(selected)
    }
}

pub(crate) fn default_output_path(package: &ParsedPackage) -> PathBuf {
    let name = package
        .manifest
        .felis_bin_entrypoints
        .first()
        .and_then(|path| path.file_stem())
        .filter(|name| !name.is_empty())
        .unwrap_or_else(|| std::ffi::OsStr::new("a.out"));

    package.root_dir.join(".neco").join(name)
}

pub(crate) fn test_output_path(package: &ParsedPackage) -> PathBuf {
    let name = package
        .manifest
        .felis_bin_entrypoints
        .first()
        .and_then(|path| path.file_stem())
        .filter(|name| !name.is_empty())
        .unwrap_or_else(|| std::ffi::OsStr::new("test"));

    package.root_dir.join(".neco").join("test").join(name)
}
