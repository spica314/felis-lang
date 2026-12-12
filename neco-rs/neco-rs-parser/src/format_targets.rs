//! Formatter target discovery shares the compiler manifest parser and module
//! path rule, without loading dependencies or running semantic compilation.
use crate::{
    Error, Item, Result,
    lossless::LosslessSource,
    manifest::{Manifest, parse_manifest},
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    io::Read,
    path::{Component, Path, PathBuf},
};

fn io(path: &Path, error: std::io::Error) -> Error {
    Error::new(error.to_string()).with_path(path)
}

pub fn excluded_component(name: &std::ffi::OsStr) -> bool {
    [".local", ".neco", "target", "build", ".git", ".sagitta4"]
        .iter()
        .any(|s| name == *s)
}

/// Reject symlinks in every component, including the explicitly selected root.
/// Callers recheck when opening/replacing files; this is not a filesystem lock.
pub fn check_no_symlinks(path: &Path) -> Result<()> {
    let mut current = PathBuf::new();
    for component in path.components() {
        current.push(component.as_os_str());
        let meta = fs::symlink_metadata(&current).map_err(|e| io(&current, e))?;
        if meta.file_type().is_symlink() {
            return Err(Error::new("formatter does not follow symlinks").with_path(&current));
        }
    }
    Ok(())
}

/// Find the nearest manifest, using cwd itself before any ancestor. A dangling
/// symlink manifest is an error rather than permission to select a higher root.
pub fn find_format_root(cwd: &Path) -> Result<PathBuf> {
    for root in cwd.ancestors() {
        let manifest = root.join("neco-package.json");
        match fs::symlink_metadata(&manifest) {
            Ok(_) => {
                check_no_symlinks(&manifest)?;
                return Ok(root.to_path_buf());
            }
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => return Err(io(&manifest, e)),
        }
    }
    Err(Error::new("no neco-package.json found in cwd or its ancestors").with_path(cwd))
}

fn read_regular(path: &Path) -> Result<String> {
    let mut options = fs::OpenOptions::new();
    options.read(true);
    #[cfg(target_os = "linux")]
    {
        use std::os::unix::fs::OpenOptionsExt;
        // O_NOFOLLOW | O_NONBLOCK: reject link/special-file races rather than
        // blocking forever while opening a declared FIFO or device source.
        options.custom_flags(0x20000 | 0x800);
    }
    let mut file = options.open(path).map_err(|e| io(path, e))?;
    if !file.metadata().map_err(|e| io(path, e))?.is_file() {
        return Err(Error::new("expected a regular manifest/source file").with_path(path));
    }
    let mut source = String::new();
    file.read_to_string(&mut source).map_err(|e| io(path, e))?;
    Ok(source)
}

fn manifest(root: &Path) -> Result<Manifest> {
    let path = root.join("neco-package.json");
    check_no_symlinks(&path)?;
    let raw = read_regular(&path)?;
    parse_manifest(&path, &raw)
}

fn checked_relative(root: &Path, path: &Path) -> Result<PathBuf> {
    if path.components().any(|c| {
        !matches!(c, Component::Normal(_) | Component::CurDir) || excluded_component(c.as_os_str())
    }) {
        return Err(Error::new(
            "formatter source/member must stay inside the root and outside excluded directories",
        )
        .with_path(root.join(path)));
    }
    let path = root.join(path);
    check_no_symlinks(&path)?;
    Ok(path)
}

fn walk_src(dir: &Path, files: &mut BTreeSet<PathBuf>) -> Result<()> {
    let entries = fs::read_dir(dir).map_err(|e| io(dir, e))?;
    for entry in entries {
        let entry = entry.map_err(|e| io(dir, e))?;
        if excluded_component(&entry.file_name()) {
            continue;
        }
        let path = entry.path();
        let kind = entry.file_type().map_err(|e| io(&path, e))?;
        // Implicit src recursion skips symlinks (including dangling links).
        // An explicit entrypoint or module pointing there is diagnosed below.
        if kind.is_symlink() {
            continue;
        }
        if kind.is_dir() {
            walk_src(&path, files)?;
        } else if path.extension().is_some_and(|s| s == "fe") {
            files.insert(path);
        }
    }
    Ok(())
}

/// All declared workspace members, all entrypoint roles, unreachable src files,
/// and modules resolved with the compiler's existing rule. Sorted, deduplicated.
pub fn collect_format_targets(root: &Path) -> Result<Vec<PathBuf>> {
    check_no_symlinks(root)?;
    if !root.is_dir() {
        return Err(Error::new("fmt requires a package/workspace directory").with_path(root));
    }
    // Do not canonicalize after checking: a root swapped to a symlink in that
    // gap could otherwise become a new, outside canonical root. Keep lexical
    // absolute paths so the no-follow writer still verifies the selected tree.
    let absolute = if root.is_absolute() {
        root.to_path_buf()
    } else {
        std::env::current_dir().map_err(|e| io(root, e))?.join(root)
    };
    let mut root = PathBuf::new();
    for component in absolute.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                root.pop();
            }
            _ => root.push(component.as_os_str()),
        }
    }
    let mut packages = BTreeMap::new();
    match manifest(&root)? {
        Manifest::Package(package) => {
            packages.insert(root.clone(), package);
        }
        Manifest::Workspace(workspace) => {
            let mut names = BTreeSet::new();
            for member in workspace.members {
                let member_root = checked_relative(&root, &member)?;
                let Manifest::Package(package) = manifest(&member_root)? else {
                    return Err(
                        Error::new("workspace members must be packages").with_path(&member_root)
                    );
                };
                if !names.insert(package.name.clone()) {
                    return Err(Error::new(format!(
                        "duplicate workspace package name `{}`",
                        package.name
                    ))
                    .with_path(&member_root));
                }
                packages.insert(member_root, package);
            }
        }
    }
    let mut files = BTreeSet::new();
    for (root, package) in packages {
        let mut pending = BTreeSet::new();
        for entry in package
            .felis_lib_entrypoint
            .iter()
            .chain(&package.felis_bin_entrypoints)
            .chain(&package.felis_test_entrypoints)
        {
            pending.insert(checked_relative(&root, entry)?);
        }
        let src = root.join("src");
        match fs::symlink_metadata(&src) {
            Ok(meta) if meta.is_dir() && !meta.file_type().is_symlink() => {
                walk_src(&src, &mut pending)?
            }
            Ok(meta) if meta.file_type().is_symlink() => {}
            Ok(_) => return Err(Error::new("src must be a directory").with_path(&src)),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => return Err(io(&src, e)),
        }
        while let Some(path) = pending.pop_first() {
            if !files.insert(path.clone()) {
                continue;
            }
            let relative = path.strip_prefix(&root).map_err(|_| {
                Error::new("formatter source escaped package root").with_path(&path)
            })?;
            checked_relative(&root, relative)?;
            let source = read_regular(&path)?;
            let parsed = LosslessSource::parse(&source).map_err(|e| e.with_path(&path))?;
            if let Some(syntax) = parsed.syntax() {
                for item in &syntax.items {
                    if let Item::Mod(module) = item {
                        let child = crate::root::module_source_path(&path, &module.name);
                        let relative = child
                            .strip_prefix(&root)
                            .map_err(|_| Error::new("module escaped root").with_path(&child))?;
                        pending.insert(checked_relative(&root, relative)?);
                    }
                }
            }
        }
    }
    Ok(files.into_iter().collect())
}
