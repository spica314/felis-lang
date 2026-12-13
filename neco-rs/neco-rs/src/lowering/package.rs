use neco_rs_frontend::lowering::package::module_source_path;
use std::path::{Path, PathBuf};

use neco_rs_parser::{
    Item, ParsedPackage, ParsedRoot, ParsedSourceFile, ParsedWorkspace, SourceFileRole, parse_root,
};

use crate::{Error, Result};

// Include public owned library modules and type declarations alongside the
// standard builtin declarations for every compilation unit.
pub(super) fn collect_owned_packages(
    package: &ParsedPackage,
    sysroot: Option<&Path>,
) -> Result<Vec<ParsedPackage>> {
    let mut packages = crate::measure_compilation("workspace-dependencies", || {
        resolve_workspace_dependency_packages(package)
    })?;
    let mut seen = std::collections::HashSet::from([package.manifest.name.clone()]);
    for dependency in &packages {
        seen.insert(dependency.manifest.name.clone());
    }
    let mut index = 0;
    while index < packages.len() {
        for dependency in resolve_workspace_dependency_packages(&packages[index])? {
            if seen.insert(dependency.manifest.name.clone()) {
                packages.push(dependency);
            }
        }
        index += 1;
    }
    let standard = crate::measure_compilation("standard-packages", || {
        find_standard_packages(package, &packages, sysroot)
    })?;
    // A workspace dependency may already supply the canonical standard package.
    // Keep that resolved declaration identity once, rather than registering its
    // public surfaces twice. An unrelated package with the same name must not
    // silently replace or stand in for the automatically selected package.
    let mut unique_standard = Vec::new();
    for candidate in standard {
        if let Some(existing) = packages
            .iter()
            .chain(std::iter::once(package))
            .find(|p| p.manifest.name == candidate.manifest.name)
        {
            if !paths_equal(&existing.root_dir, &candidate.root_dir) {
                return Err(Error::Unsupported(format!(
                    "conflicting standard package `{}`",
                    candidate.manifest.name
                )));
            }
        } else {
            unique_standard.push(candidate);
        }
    }
    let standard = unique_standard;
    let standard_start = packages.len();
    let standard_end = standard_start + standard.len();
    packages.extend(standard);
    packages.push(package.clone());
    crate::measure_compilation("check-proofs", || {
        super::proofs::check_compilation(&packages)
            .map_err(|error| Error::Unsupported(error.to_string()))
    })?;
    super::models::expand(&mut packages)?;
    super::proofs::erase_compilation(&mut packages)
        .map_err(|error| Error::Unsupported(error.to_string()))?;
    for p in &mut packages[standard_start..standard_end] {
        for file in &mut p.source_files {
            if !is_owned_standard_module(&file.path)
                && !file.path.ends_with("std_core/src/result.fe")
                && !file.path.ends_with("std_core/src/option.fe")
            {
                if file.path.ends_with("path.fe") {
                    file.syntax.items.clear();
                } else {
                    file.syntax
                        .items
                        // Keep compile-time module surfaces for trait signature lookup.
                        .retain(|i| {
                            matches!(
                                i,
                                Item::BindBuiltin(_)
                                    | Item::Mod(_)
                                    | Item::Use(_)
                                    | Item::Trait(_)
                                    | Item::Implementation(_)
                            )
                        });
                }
            }
        }
    }
    Ok(packages)
}

fn package_uses_package(package: &ParsedPackage, package_name: &str) -> bool {
    package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
        .any(|item| {
            let Item::Use(use_decl) = item else {
                return false;
            };
            use_decl
                .path
                .segments
                .first()
                .is_some_and(|segment| segment.lexeme == package_name)
        })
}

fn package_uses_approximation(package: &ParsedPackage) -> bool {
    package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
        .any(|item| {
            let Item::Use(declaration) = item else {
                return false;
            };
            declaration
                .path
                .segments
                .first()
                .is_some_and(|segment| segment.lexeme == "std_math")
                && declaration
                    .path
                    .segments
                    .get(1)
                    .is_some_and(|segment| segment.lexeme == "approx")
        })
}

fn is_owned_standard_module(path: &Path) -> bool {
    path.ends_with("std_core/src/cuda.fe")
        || path.ends_with("std_core/src/arena.fe")
        || path.ends_with("std_core/src/owned_slots.fe")
        || path.ends_with("std_core/src/owned_vec.fe")
        || path.ends_with("std_core/src/collections/hash_map.fe")
        || path.ends_with("std_core/src/clone.fe")
        || path.ends_with("std_core/src/key.fe")
        || path.ends_with("std_core/src/random.fe")
        || path.ends_with("std_core/src/random/ptx.fe")
        || path.ends_with("std_core/src/utf8.fe")
        || path.ends_with("std_core/src/ascii.fe")
        || path.ends_with("std_core/src/integer_text.fe")
        || path.ends_with("std_core/src/binary.fe")
        || path.ends_with("std_core/src/base64.fe")
        || path.ends_with("std_core/src/sha256.fe")
        || path.ends_with("std_core/src/net.fe")
        || path.ends_with("std_core/src/file.fe")
        || path.ends_with("primitive/i32.fe")
        || path.ends_with("primitive/f32_bytes.fe")
        || path.ends_with("primitive/vec.fe")
        || path.ends_with("string.fe")
        || path.ends_with("path.fe")
        || path.ends_with("std_math/src/approx.fe")
        || path.ends_with("std_math/src/approx/ptx.fe")
        || path.ends_with("std_unicode/src/lib.fe")
        || path.ends_with("std_unicode/src/category.fe")
        || path.ends_with("std_unicode/src/smollm2.fe")
        || path.ends_with("std_unicode/src/search.fe")
        || path.ends_with("std_unicode/src/data16.fe")
        || path.ends_with("std_unicode/src/data_smollm2.fe")
        || path.ends_with("std_tokenizers/src/lib.fe")
        || path.ends_with("std_tokenizers/src/byte_bpe.fe")
        || path.ends_with("std_tensor/src/lib.fe")
        || path.ends_with("std_tensor/src/shape.fe")
        || path.ends_with("std_tensor/src/ptx.fe")
        || path.ends_with("std_inference/src/lib.fe")
        || path.ends_with("std_inference/src/control.fe")
        || path.ends_with("std_inference/src/http.fe")
        || path.ends_with("std_http/src/lib.fe")
        || path.ends_with("std_http/src/server.fe")
        || path.ends_with("std_json/src/lib.fe")
        || path.ends_with("std_felis_parser/src/lib.fe")
        || path.ends_with("std_safetensors/src/lib.fe")
}

pub(super) fn resolve_workspace_dependency_packages(
    package: &ParsedPackage,
) -> Result<Vec<ParsedPackage>> {
    if package.manifest.dependencies.is_empty() {
        return Ok(Vec::new());
    }

    let Some(workspace) = find_workspace_for_package(package)? else {
        return Err(Error::Unsupported(
            "`workspace: true` dependencies require a containing workspace".to_string(),
        ));
    };

    let mut packages = Vec::new();
    for dependency in &package.manifest.dependencies {
        let dependency_package = workspace
            .packages
            .iter()
            .find(|candidate| candidate.manifest.name == dependency.name)
            .cloned()
            .ok_or_else(|| {
                Error::Unsupported(format!(
                    "workspace dependency `{}` could not be resolved for lowering",
                    dependency.name
                ))
            })?;
        packages.push(select_library_sources(dependency_package));
    }
    Ok(packages)
}

fn select_library_sources(package: ParsedPackage) -> ParsedPackage {
    let reachable_paths = reachable_library_source_paths(&package.source_files);
    let source_files = package
        .source_files
        .into_iter()
        .filter(|file| reachable_paths.contains(&file.path))
        .collect();
    ParsedPackage {
        root_dir: package.root_dir,
        manifest_path: package.manifest_path,
        manifest: package.manifest,
        source_files,
    }
}

fn reachable_library_source_paths(
    source_files: &[ParsedSourceFile],
) -> std::collections::HashSet<PathBuf> {
    let mut reachable = std::collections::HashSet::new();
    for file in source_files {
        if file.role == SourceFileRole::LibraryEntrypoint {
            collect_reachable_source_paths(source_files, &file.path, &mut reachable);
        }
    }
    reachable
}

fn collect_reachable_source_paths(
    source_files: &[ParsedSourceFile],
    path: &Path,
    reachable: &mut std::collections::HashSet<PathBuf>,
) {
    if !reachable.insert(path.to_path_buf()) {
        return;
    }
    let Some(file) = source_files.iter().find(|file| file.path == path) else {
        return;
    };
    for module_name in file.syntax.items.iter().filter_map(|item| match item {
        Item::Mod(decl) => Some(decl.name.as_str()),
        _ => None,
    }) {
        let child_path = module_source_path(path, module_name);
        collect_reachable_source_paths(source_files, &child_path, reachable);
    }
}

fn find_workspace_for_package(package: &ParsedPackage) -> Result<Option<ParsedWorkspace>> {
    let mut current = package.root_dir.parent();
    while let Some(candidate) = current {
        let manifest_path = candidate.join("neco-package.json");
        if manifest_path.exists()
            && let Ok(ParsedRoot::Workspace(workspace)) = parse_root(candidate)
            && workspace
                .packages
                .iter()
                .any(|member| paths_equal(&member.root_dir, &package.root_dir))
        {
            return Ok(Some(workspace));
        }
        current = candidate.parent();
    }
    Ok(None)
}

fn standard_directory(package: &Path, sysroot: Option<&Path>) -> Result<Option<PathBuf>> {
    let configured = sysroot
        .map(Path::to_path_buf)
        .or_else(|| std::env::var_os("FELIS_SYSROOT").map(PathBuf::from));
    if let Some(root) = configured {
        let std = root.join("std");
        if root.as_os_str().is_empty() || !std.join("std_core/neco-package.json").is_file() {
            return Err(Error::Usage(format!(
                "invalid Felis sysroot `{}`: expected std/std_core/neco-package.json",
                root.display()
            )));
        }
        return Ok(Some(std));
    }

    // A relative package argument may start below the repository root.
    let absolute = std::path::absolute(package).map_err(|source| Error::Io {
        path: Some(package.to_owned()),
        source,
    })?;
    for ancestor in absolute.ancestors() {
        let std = ancestor.join("std");
        if std.is_dir() {
            return Ok(Some(std));
        }
    }
    let executable = std::env::current_exe().map_err(|source| Error::Io { path: None, source })?;
    Ok(executable
        .parent()
        .and_then(Path::parent)
        .map(|prefix| prefix.join("lib/felis/std"))
        .filter(|path| path.is_dir()))
}

fn find_standard_packages(
    package: &ParsedPackage,
    dependencies: &[ParsedPackage],
    sysroot: Option<&Path>,
) -> Result<Vec<ParsedPackage>> {
    let uses = |name| {
        package_uses_package(package, name)
            || dependencies.iter().any(|p| package_uses_package(p, name))
    };
    let include_safetensors = uses("std_safetensors");
    let include_http = uses("std_http");
    let include_tensor = uses("std_tensor");
    let include_inference = uses("std_inference");
    let include_tokenizers = uses("std_tokenizers");
    let include_unicode = uses("std_unicode");
    let include_felis_parser = uses("std_felis_parser");
    let include_math =
        package_uses_approximation(package) || dependencies.iter().any(package_uses_approximation);
    let mut packages = Vec::new();
    if let Some(std_root) = standard_directory(&package.root_dir, sysroot)? {
        for package_name in [
            "std_core",
            "std_json",
            "std_safetensors",
            "std_http",
            "std_inference",
            "std_tensor",
            "std_tokenizers",
            "std_unicode",
            "std_felis_parser",
            "std_math",
        ] {
            if (package_name == "std_safetensors" && !include_safetensors)
                || (package_name == "std_http" && !include_http)
                || (package_name == "std_inference" && !include_inference)
                || (package_name == "std_tokenizers" && !include_tokenizers)
                || (package_name == "std_unicode" && !include_unicode)
                || (package_name == "std_felis_parser" && !include_felis_parser)
                || (package_name == "std_tensor" && !include_tensor)
                || (package_name == "std_math" && !include_math && !include_tensor)
            {
                continue;
            }
            let candidate = std_root.join(package_name);
            if paths_equal(&candidate, &package.root_dir) {
                continue;
            }
            if candidate.join("neco-package.json").exists() {
                let ParsedRoot::Package(mut standard_package) = parse_root(&candidate)? else {
                    return Err(Error::Unsupported(format!(
                        "expected a standard package at {}",
                        candidate.display()
                    )));
                };
                if standard_package.manifest.name != package_name {
                    return Err(Error::Unsupported(format!(
                        "expected standard package `{package_name}` at {}",
                        candidate.display()
                    )));
                }
                // Runtime approximation imports do not pull in the logical Nat/Eq library.
                if package_name == "std_math" {
                    standard_package.source_files.retain(|file| {
                        file.path.ends_with("std_math/src/lib.fe")
                            || file.path.ends_with("std_math/src/approx.fe")
                            || file.path.ends_with("std_math/src/approx/ptx.fe")
                    });
                    for file in &mut standard_package.source_files {
                        if file.path.ends_with("std_math/src/lib.fe") {
                            file.syntax.items.retain(
                                |item| matches!(item, Item::Mod(module) if module.name == "approx"),
                            );
                        }
                    }
                }
                packages.push(standard_package);
            }
        }
    }
    Ok(packages)
}

fn paths_equal(lhs: &Path, rhs: &Path) -> bool {
    lhs == rhs || matches!((lhs.canonicalize(), rhs.canonicalize()), (Ok(a), Ok(b)) if a == b)
}
