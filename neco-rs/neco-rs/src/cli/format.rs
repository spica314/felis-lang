//! Formatting bypasses parse_root's compilation path.
mod safe_write;
#[cfg(test)]
mod tests;
use neco_rs_parser::{
    format::format_source,
    format_targets::{collect_format_targets, find_format_root},
};
use std::path::{Path, PathBuf};

const HELP: &str = "usage: neco-rs fmt [<package-or-workspace-root>] [--check]

Format the nearest neco-package.json root when no root is given.
A workspace selects ALL declared members; a package selects only itself.
Includes all src/**/*.fe, all library/binary/test entrypoints and their modules.
Dependencies, .local, .neco, target, build and symlink recursion are excluded.
Explicit sources/members through symlinks are errors.

--check   Report unformatted paths without writing any file.
--help    Show this help.

Exit codes: 0 success; 1 unformatted (--check); 2 argument/syntax/IO error.
Style: four spaces, LF trivia, 100 Unicode scalar values; comments/literals
retain their exact spelling. All inputs are verified before writing begins.";

pub(crate) fn run(args: impl Iterator<Item = String>) -> i32 {
    match execute(args) {
        Ok(code) => code,
        Err(error) => {
            eprintln!("fmt: {error}");
            2
        }
    }
}

fn execute(args: impl Iterator<Item = String>) -> Result<i32, String> {
    let mut root = None;
    let mut check = false;
    let mut help = false;
    for arg in args {
        match arg.as_str() {
            "--help" | "-h" if !help => help = true,
            "--check" if !check => check = true,
            _ if arg.starts_with('-') => {
                return Err(format!("unknown or duplicate option `{arg}`\n{HELP}"));
            }
            _ if root.is_none() => root = Some(PathBuf::from(arg)),
            _ => return Err(format!("expected a single package/workspace root\n{HELP}")),
        }
    }
    if help {
        println!("{HELP}");
        return Ok(0);
    }
    let root = match root {
        Some(path) => path,
        None => find_format_root(&std::env::current_dir().map_err(|e| e.to_string())?)
            .map_err(|e| e.to_string())?,
    };
    let files = collect_format_targets(&root).map_err(|e| e.to_string())?;
    let mut prepared = Vec::new();
    for path in files {
        prepared.push(safe_write::Prepared::read(&path)?);
    }
    for file in &mut prepared {
        file.formatted =
            format_source(&file.original).map_err(|e| format!("{}: {e}", file.path.display()))?;
    }
    if check {
        let mut dirty = false;
        for file in &prepared {
            if file.original != file.formatted {
                println!("would format {}", file.path.display());
                dirty = true;
            }
        }
        return Ok(i32::from(dirty));
    }
    write_prepared(&prepared, |_| Ok(()))?;
    Ok(0)
}

// The hook makes races and IO boundaries reproducible in unit tests.
fn write_prepared(
    files: &[safe_write::Prepared],
    before_replace: impl Fn(&Path) -> Result<(), String>,
) -> Result<(), String> {
    let mut staged = Vec::new();
    for file in files.iter().filter(|f| f.original != f.formatted) {
        staged.push((file, file.stage()?));
    }
    for file in files {
        file.verify()?;
    }
    let mut updated = Vec::new();
    for (file, temp) in staged {
        let result = before_replace(&file.path)
            .and_then(|()| file.verify())
            .and_then(|()| temp.replace(file));
        if let Err(error) = result {
            return Err(format!(
                "{error}\nupdated before failure: {}",
                if updated.is_empty() {
                    "none".into()
                } else {
                    updated.join(", ")
                }
            ));
        }
        println!("formatted {}", file.path.display());
        updated.push(file.path.display().to_string());
    }
    Ok(())
}
