use super::*;
use std::{
    fs,
    sync::atomic::{AtomicU64, Ordering},
};

struct Fixture(PathBuf);
impl Fixture {
    fn new() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "neco-fmt-unit-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn put(&self, path: &str, source: &str) -> PathBuf {
        let path = self.0.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, source).unwrap();
        path
    }
    fn package(&self) {
        self.put(
            "neco-package.json",
            r#"{"name":"example","felis-bin-entrypoints":["src/main.fe"]}"#,
        );
    }
    fn prepared(&self, path: &str) -> safe_write::Prepared {
        let mut file = safe_write::Prepared::read(&self.0.join(path)).unwrap();
        file.formatted = format_source(&file.original).unwrap();
        file
    }
    fn no_temps(&self) {
        for path in [&self.0, &self.0.join("src")] {
            if path.exists() {
                for entry in fs::read_dir(path).unwrap() {
                    assert!(
                        !entry
                            .unwrap()
                            .file_name()
                            .to_string_lossy()
                            .starts_with(".neco-fmt-")
                    );
                }
            }
        }
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const DIRTY: &str = "#fn f:()->i32{1i32}";

#[test]
fn no_writes_until_every_source_parses_and_formats() {
    let f = Fixture::new();
    f.package();
    let good = f.put("src/main.fe", DIRTY);
    f.put("src/unfinished.fe", "#fn broken : () {");
    let result = execute([f.0.display().to_string()].into_iter()).unwrap_err();
    assert!(result.contains("unfinished.fe"), "{result}");
    assert_eq!(fs::read_to_string(good).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
fn all_roles_unreachable_src_modules_and_exclusions() {
    let f = Fixture::new();
    f.put("neco-package.json", r#"{"name":"p","dependencies":{"missing":{"workspace":true}},"felis-lib-entrypoint":"src/lib.fe","felis-bin-entrypoints":["bin/first.fe","bin/second.fe"],"felis-test-entrypoints":["checks/check.fe"]}"#);
    f.put("src/lib.fe", "#mod child;");
    f.put("src/child.fe", DIRTY);
    f.put("bin/first.fe", "#mod child;");
    f.put("bin/first/child.fe", DIRTY);
    for path in ["bin/second.fe", "checks/check.fe", "src/unreachable.fe"] {
        f.put(path, DIRTY);
    }
    for path in [
        "src/.local/skip.fe",
        "src/.neco/skip.fe",
        "src/target/skip.fe",
        "src/build/skip.fe",
        "deps/lib.fe",
    ] {
        f.put(path, "bad source");
    }
    let paths = collect_format_targets(&f.0).unwrap();
    assert_eq!(paths.len(), 7);
    assert!(paths.windows(2).all(|w| w[0] < w[1]));
    assert_eq!(
        execute([f.0.display().to_string(), "--check".into()].into_iter()).unwrap(),
        1
    );
    assert_eq!(fs::read_to_string(f.0.join("src/child.fe")).unwrap(), DIRTY);
    assert_eq!(execute([f.0.display().to_string()].into_iter()).unwrap(), 0);
    assert_eq!(
        execute([f.0.display().to_string(), "--check".into()].into_iter()).unwrap(),
        0
    );
    f.no_temps();
}

#[test]
fn workspace_all_members_and_nearest_package_root() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"workspace":{"members":["b","a"],"default-member":"a"}}"#,
    );
    for member in ["a", "b"] {
        f.put(
            &format!("{member}/neco-package.json"),
            &format!(
                r#"{{"name":"{member}","felis-bin-entrypoints":["src/main.fe","src/other.fe"]}}"#
            ),
        );
        f.put(&format!("{member}/src/main.fe"), DIRTY);
        f.put(&format!("{member}/src/other.fe"), DIRTY);
    }
    assert_eq!(collect_format_targets(&f.0).unwrap().len(), 4);
    assert_eq!(find_format_root(&f.0.join("b/src")).unwrap(), f.0.join("b"));
    assert_eq!(collect_format_targets(&f.0.join("b")).unwrap().len(), 2);
    execute([f.0.display().to_string()].into_iter()).unwrap();
    assert_eq!(
        fs::read_to_string(f.0.join("b/src/other.fe")).unwrap(),
        format_source(DIRTY).unwrap()
    );
}

#[test]
fn concurrent_edit_is_retained_and_temps_removed() {
    let f = Fixture::new();
    let path = f.put("src/main.fe", DIRTY);
    let prepared = f.prepared("src/main.fe");
    let error = write_prepared(&[prepared], |path| {
        fs::write(path, "// editor\n").unwrap();
        Ok(())
    })
    .unwrap_err();
    assert!(error.contains("source changed"), "{error}");
    assert_eq!(fs::read_to_string(path).unwrap(), "// editor\n");
    f.no_temps();
}

#[test]
fn edit_to_later_source_aborts_before_any_update() {
    let f = Fixture::new();
    let a = f.put("src/a.fe", DIRTY);
    let b = f.put("src/b.fe", DIRTY);
    let prepared = [f.prepared("src/a.fe"), f.prepared("src/b.fe")];
    fs::write(&b, "// changed\n").unwrap();
    assert!(
        write_prepared(&prepared, |_| Ok(()))
            .unwrap_err()
            .contains("source changed")
    );
    assert_eq!(fs::read_to_string(a).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
fn failure_after_first_update_reports_updated_path_and_cleans_staging() {
    let f = Fixture::new();
    let a = f.put("src/a.fe", DIRTY);
    let b = f.put("src/b.fe", DIRTY);
    let prepared = [f.prepared("src/a.fe"), f.prepared("src/b.fe")];
    let error = write_prepared(&prepared, |p| {
        if p == b {
            Err("injected IO failure".into())
        } else {
            Ok(())
        }
    })
    .unwrap_err();
    assert!(error.contains("injected IO failure"));
    assert!(error.contains(&format!("updated before failure: {}", a.display())));
    assert_eq!(
        fs::read_to_string(a).unwrap(),
        format_source(DIRTY).unwrap()
    );
    assert_eq!(fs::read_to_string(b).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
#[cfg(unix)]
fn permissions_preserved_readonly_rejected_unchanged_inode_retained() {
    use std::os::unix::fs::{MetadataExt, PermissionsExt};
    let f = Fixture::new();
    f.package();
    let path = f.put("src/main.fe", DIRTY);
    fs::set_permissions(&path, fs::Permissions::from_mode(0o640)).unwrap();
    let original = fs::metadata(&path).unwrap();
    execute([f.0.display().to_string()].into_iter()).unwrap();
    let before = fs::metadata(&path).unwrap();
    assert_eq!(before.mode() & 0o777, 0o640);
    assert_eq!(
        (before.uid(), before.gid()),
        (original.uid(), original.gid())
    );
    execute([f.0.display().to_string()].into_iter()).unwrap();
    let after = fs::metadata(&path).unwrap();
    assert_eq!(before.ino(), after.ino());
    assert_eq!(before.modified().unwrap(), after.modified().unwrap());
    fs::write(&path, DIRTY).unwrap();
    fs::set_permissions(&path, fs::Permissions::from_mode(0o440)).unwrap();
    assert!(
        execute([f.0.display().to_string()].into_iter())
            .unwrap_err()
            .contains("read-only")
    );
    assert_eq!(fs::read_to_string(path).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
#[cfg(unix)]
fn symlink_targets_members_and_explicit_exclusions_are_errors() {
    use std::os::unix::fs::symlink;
    let f = Fixture::new();
    f.package();
    let external = Fixture::new();
    let outside = external.put("main.fe", DIRTY);
    fs::create_dir_all(f.0.join("src")).unwrap();
    symlink(&outside, f.0.join("src/main.fe")).unwrap();
    assert!(
        execute([f.0.display().to_string()].into_iter())
            .unwrap_err()
            .contains("symlink")
    );
    assert_eq!(fs::read_to_string(&outside).unwrap(), DIRTY);
    fs::remove_file(f.0.join("src/main.fe")).unwrap();
    f.put("src/main.fe", DIRTY);
    symlink(&external.0, f.0.join("src/linked-dir")).unwrap();
    symlink(&outside, f.0.join("src/implicit.fe")).unwrap();
    assert_eq!(collect_format_targets(&f.0).unwrap().len(), 1);
    f.put(
        "neco-package.json",
        r#"{"workspace":{"members":["member"]}}"#,
    );
    symlink(&external.0, f.0.join("member")).unwrap();
    assert!(
        collect_format_targets(&f.0)
            .unwrap_err()
            .to_string()
            .contains("symlink")
    );
    f.put(
        "neco-package.json",
        r#"{"name":"p","felis-lib-entrypoint":".local/main.fe"}"#,
    );
    assert!(
        collect_format_targets(&f.0)
            .unwrap_err()
            .to_string()
            .contains("excluded")
    );
    f.no_temps();
}

#[test]
#[cfg(target_os = "linux")]
fn parent_symlink_swap_cannot_redirect_write_or_temp_cleanup() {
    use std::os::unix::fs::symlink;
    let f = Fixture::new();
    let external = Fixture::new();
    let outside = external.put("main.fe", "// outside\n");
    f.put("src/main.fe", DIRTY);
    let prepared = f.prepared("src/main.fe");
    let result = write_prepared(&[prepared], |_| {
        fs::rename(f.0.join("src"), f.0.join("saved")).unwrap();
        symlink(&external.0, f.0.join("src")).unwrap();
        Ok(())
    });
    assert!(result.unwrap_err().contains("symlink"));
    assert_eq!(fs::read_to_string(outside).unwrap(), "// outside\n");
    assert_eq!(
        fs::read_to_string(f.0.join("saved/main.fe")).unwrap(),
        DIRTY
    );
    assert_eq!(fs::read_dir(f.0.join("saved")).unwrap().count(), 1);
}

#[test]
#[cfg(unix)]
fn readonly_later_file_prevents_all_updates_and_cleans_earlier_stage() {
    use std::os::unix::fs::PermissionsExt;
    let f = Fixture::new();
    let a = f.put("src/a.fe", DIRTY);
    let b = f.put("src/b.fe", DIRTY);
    fs::set_permissions(&b, fs::Permissions::from_mode(0o440)).unwrap();
    let files = [f.prepared("src/a.fe"), f.prepared("src/b.fe")];
    assert!(
        write_prepared(&files, |_| Ok(()))
            .unwrap_err()
            .contains("read-only")
    );
    assert_eq!(fs::read_to_string(a).unwrap(), DIRTY);
    assert_eq!(fs::read_to_string(b).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
#[cfg(unix)]
fn final_symlink_swap_and_identical_bytes_replacement_are_detected() {
    use std::os::unix::fs::symlink;
    let f = Fixture::new();
    let external = Fixture::new();
    let outside = external.put("outside.fe", "// outside\n");
    let path = f.put("src/main.fe", DIRTY);
    let file = f.prepared("src/main.fe");
    let error = write_prepared(&[file], |path| {
        fs::remove_file(path).unwrap();
        symlink(&outside, path).unwrap();
        Ok(())
    })
    .unwrap_err();
    assert!(error.contains("symlink"));
    assert_eq!(fs::read_to_string(&outside).unwrap(), "// outside\n");
    f.no_temps();
    fs::remove_file(&path).unwrap();
    fs::write(&path, DIRTY).unwrap();
    let file = f.prepared("src/main.fe");
    let error = write_prepared(&[file], |path| {
        let new = f.put("src/replacement.fe", DIRTY);
        fs::rename(new, path).unwrap();
        Ok(())
    })
    .unwrap_err();
    assert!(error.contains("source changed"));
    assert_eq!(fs::read_to_string(path).unwrap(), DIRTY);
    f.no_temps();
}

#[test]
fn real_rename_failure_preserves_destination_and_cleans_temp() {
    let f = Fixture::new();
    let path = f.put("src/main.fe", DIRTY);
    let file = f.prepared("src/main.fe");
    let staged = file.stage().unwrap();
    fs::remove_file(&path).unwrap();
    fs::create_dir(&path).unwrap();
    let error = staged.replace(&file).unwrap_err();
    assert!(error.contains("main.fe"));
    assert!(path.is_dir());
    f.no_temps();
}

#[test]
fn root_and_manifest_symlinks_missing_modules_and_escaping_entries_fail_closed() {
    #[cfg(unix)]
    {
        use std::os::unix::fs::symlink;
        let f = Fixture::new();
        let real = Fixture::new();
        real.package();
        real.put("src/main.fe", DIRTY);
        let expected = collect_format_targets(&real.0).unwrap();
        assert_eq!(
            collect_format_targets(&real.0.join("src/..")).unwrap(),
            expected
        );
        symlink(&real.0, f.0.join("root-link")).unwrap();
        assert!(
            collect_format_targets(&f.0.join("root-link/.."))
                .unwrap_err()
                .to_string()
                .contains("symlink")
        );
        assert!(
            collect_format_targets(&f.0.join("root-link"))
                .unwrap_err()
                .to_string()
                .contains("symlink")
        );
        symlink(
            real.0.join("neco-package.json"),
            f.0.join("neco-package.json"),
        )
        .unwrap();
        assert!(
            find_format_root(&f.0)
                .unwrap_err()
                .to_string()
                .contains("symlink")
        );
    }
    let f = Fixture::new();
    f.package();
    f.put("src/main.fe", "#mod child;");
    assert!(collect_format_targets(&f.0).is_err());
    f.put(
        "neco-package.json",
        r#"{"name":"p","felis-lib-entrypoint":"../escape.fe"}"#,
    );
    assert!(
        collect_format_targets(&f.0)
            .unwrap_err()
            .to_string()
            .contains("within")
    );
}

#[test]
#[cfg(target_os = "linux")]
fn declared_fifo_is_rejected_without_waiting_for_a_writer() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"name":"p","felis-lib-entrypoint":"pipe.fe"}"#,
    );
    let pipe = f.0.join("pipe.fe");
    assert!(
        std::process::Command::new("mkfifo")
            .arg(&pipe)
            .status()
            .unwrap()
            .success()
    );
    let error = execute([f.0.display().to_string()].into_iter()).unwrap_err();
    assert!(error.contains("regular"), "{error}");
    f.put("neco-package.json", r#"{"name":"p"}"#);
    fs::create_dir_all(f.0.join("src")).unwrap();
    fs::rename(&pipe, f.0.join("src/pipe.fe")).unwrap();
    assert!(
        execute([f.0.display().to_string()].into_iter())
            .unwrap_err()
            .contains("regular")
    );
    f.no_temps();
}
