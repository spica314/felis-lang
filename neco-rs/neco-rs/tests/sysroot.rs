#![cfg(unix)]

use std::{fs, os::unix::fs::symlink, path::Path, process::Command};

#[test]
fn standard_library_search_order() {
    let root = std::env::temp_dir().join(format!("neco-sysroot-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let app = root.join("work/app");
    fs::create_dir_all(app.join("src")).unwrap();
    fs::write(
        app.join("neco-package.json"),
        r#"{
            "name": "app",
            "felis-bin-entrypoints": ["src/main.fe"],
            "felis-test-entrypoints": ["src/test.fe"]
        }"#,
    )
    .unwrap();
    for file in ["src/main.fe", "src/test.fe"] {
        fs::write(
            app.join(file),
            "#use std_core::io::IO;
             #entrypoint main;
             #fn main : () #with IO { #let _ <- IO::sys_exit 0i32; () }",
        )
        .unwrap();
    }
    let exe = root.join("prefix/bin/neco-rs");
    fs::create_dir_all(exe.parent().unwrap()).unwrap();
    fs::copy(env!("CARGO_BIN_EXE_neco-rs"), &exe).unwrap();
    let installed = root.join("prefix/lib/felis");
    fs::create_dir_all(&installed).unwrap();
    symlink(
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std"),
        installed.join("std"),
    )
    .unwrap();
    let run = |args: &[&str], env: Option<&str>, success: bool| {
        let mut cmd = Command::new(&exe);
        cmd.current_dir(&app).args(args).env_remove("FELIS_SYSROOT");
        if let Some(value) = env {
            cmd.env("FELIS_SYSROOT", value);
        }
        let output = cmd.output().unwrap();
        let err = String::from_utf8_lossy(&output.stderr).into_owned();
        assert_eq!(output.status.success(), success, "{cmd:?}: {err}");
        err
    };
    run(&["run", "."], None, true);
    // A broken ancestor must win over the valid installation.
    let local = root.join("work/std/std_core");
    fs::create_dir_all(&local).unwrap();
    fs::write(local.join("neco-package.json"), "{").unwrap();
    assert!(run(&["build", "."], None, false).contains("neco-package.json"));
    let valid = "../../prefix/lib/felis";
    run(&["test", "."], Some(valid), true);
    run(&["test", "--sysroot", valid, "."], None, true);
    run(&["--sysroot", valid, "run", "."], Some("missing"), true);
    run(&["build", ".", "--sysroot", valid], Some("missing"), true);
    assert!(
        run(&["build", ".", "--sysroot", "missing"], Some(valid), false)
            .contains("invalid Felis sysroot")
    );
    assert!(run(&["build", "."], Some("missing"), false).contains("invalid Felis sysroot"));
    assert!(run(&["build", ".", "--sysroot"], None, false).contains("missing value"));
    assert!(
        run(
            &["--sysroot", valid, "build", ".", "--sysroot", valid],
            None,
            false
        )
        .contains("single --sysroot")
    );
    fs::remove_dir_all(root).unwrap();
}
