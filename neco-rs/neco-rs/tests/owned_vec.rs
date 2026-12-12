use neco_rs::{compile_path_to_elf, run_cli};
use std::{fs, path::PathBuf, process::Command};
fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
fn field(report: &str, name: &str) -> usize {
    report
        .split_once(&format!("\"{name}\": "))
        .unwrap()
        .1
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}
fn trace(binary: &std::path::Path, site: usize, live: usize, sites: bool) -> std::process::Output {
    let mut command = Command::new("python3");
    command
        .arg(root().join("tests/testcases/owned-memory/trace.py"))
        .arg(binary)
        .arg(site.to_string())
        .arg(live.to_string())
        .arg("--program-only");
    if sites {
        command.arg("--allocation-sites");
    }
    let output = command.output().unwrap();
    assert!(output.status.success(), "{output:?}");
    output
}
#[test]
fn owned_vec_public_api_cli_both_startups() {
    let temp = std::env::temp_dir().join(format!(
        "felis-owned-vec-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    for source in [
        "main.fe",
        "mixed.fe",
        "recursive.fe",
        "token.fe",
        "model.fe",
    ] {
        for native in [false, true] {
            let package = temp.join(if native { "native" } else { "kernel" });
            fs::create_dir_all(&package).unwrap();
            fs::write(
                package.join("neco-package.json"),
                format!(
                    r#"{{"name":"owned-vec","felis-bin-entrypoints":["main.fe"]{}}}"#,
                    if native {
                        r#", "native-link-mode":"libc-start""#
                    } else {
                        ""
                    }
                ),
            )
            .unwrap();
            fs::write(
                package.join("main.fe"),
                if source == "model.fe" {
                    model_source()
                } else {
                    fs::read_to_string(root().join("tests/owned-vec").join(source)).unwrap()
                },
            )
            .unwrap();
            let api = package.join("api");
            let cli = package.join("cli");
            compile_path_to_elf(&package, &api).unwrap();
            assert_eq!(
                run_cli(
                    [
                        "neco-rs",
                        "build",
                        package.to_str().unwrap(),
                        "--output",
                        cli.to_str().unwrap()
                    ]
                    .map(str::to_owned)
                )
                .unwrap(),
                0
            );
            assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
            for binary in [&api, &cli] {
                assert_eq!(Command::new(binary).status().unwrap().code(), Some(37));
            }
            if source == "recursive.fe" {
                let output = Command::new("python3")
                    .arg(root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
                    .arg(&api)
                    .args(["32", "--program-only"])
                    .output()
                    .unwrap();
                assert!(output.status.success(), "{output:?}");
                let report = String::from_utf8(output.stdout).unwrap();
                for (key, expected) in [("initializes", 2), ("retains", 1), ("releases", 3)] {
                    assert_eq!(field(&report, key), expected, "{report}");
                }
                eprintln!("VEC RC native={native}: {report}");
            }
            let normal = trace(&api, 0, 0, true);
            let report = String::from_utf8(normal.stdout).unwrap();
            assert_eq!(field(&report, "exit"), 37);
            assert_eq!(field(&report, "live"), 0);
            assert_eq!(field(&report, "allocations"), field(&report, "frees"));
            eprintln!("SLOTS {source} native={native}: {report}");
            let sites = String::from_utf8(normal.stderr).unwrap();
            assert_eq!(sites.lines().count(), field(&report, "allocations"));
            for line in sites.lines() {
                let numbers = line
                    .strip_prefix("allocation-site ")
                    .unwrap()
                    .split_whitespace()
                    .map(|n| n.parse::<usize>().unwrap())
                    .collect::<Vec<_>>();
                assert_eq!(numbers.len(), 3);
                let fault = trace(&api, numbers[0], numbers[1], false);
                let report = String::from_utf8(fault.stdout).unwrap();
                assert_eq!(field(&report, "attempts"), numbers[0]);
                assert_eq!(field(&report, "live"), numbers[1]);
                if report.contains("\"signal\"") {
                    assert_eq!(field(&report, "signal"), 4);
                } else {
                    assert_eq!(field(&report, "exit"), 101);
                }
            }
        }
    }
    fs::remove_dir_all(temp).unwrap();
}

// Expected values come from Rust Vec, independently of the Felis implementation.
fn model_source() -> String {
    let header = fs::read_to_string(root().join("tests/owned-vec/main.fe")).unwrap();
    let mut source = header.split("#fn extract").next().unwrap().to_owned();
    source.push_str("#use std_core::primitive::bool::true;\n#use std_core::primitive::bool::false;\n#use std_core::primitive::bool::bool_and;\n#use std_core::primitive::i32::i32_eq;\n#entrypoint main; #fn main : () #with IO { #let v = owned_vec_new i32 0i32; #let ok = true;\n");
    let mut model = Vec::new();
    let mut seed = 17u32;
    for step in 0..24 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let value = (seed % 1000) as i32;
        match seed % 4 {
            0 => {
                model.push(value);
                source.push_str(&format!("#let v = owned_vec_push i32 v {value}i32;\n"));
            }
            1 if !model.is_empty() => {
                let index = step % model.len();
                let previous = std::mem::replace(&mut model[index], value);
                source.push_str(&format!("#let (v, n) = owned_vec_replace i32 v {index}i32 {value}i32; #let ok = bool_and ok (i32_eq n {previous}i32);\n"));
            }
            2 => {
                let previous = model.pop();
                source.push_str(
                    "#let (v, n) = owned_vec_pop i32 v; #let good = #match n { Option::none _ => ",
                );
                source.push_str(if previous.is_none() { "true" } else { "false" });
                source.push_str(&format!(
                    ", Option::some _ n => i32_eq n {}i32, }}; #let ok = bool_and ok good;\n",
                    previous.unwrap_or(-1)
                ));
            }
            _ => source.push_str(&format!(
                "#let v = owned_vec_reserve i32 v {}i32;\n",
                step % 9
            )),
        }
        source.push_str(&format!(
            "#let (v, len) = owned_vec_len i32 v; #let ok = bool_and ok (i32_eq len {}i32);\n",
            model.len()
        ));
    }
    while let Some(value) = model.pop() {
        source.push_str(&format!("#let (v, n) = owned_vec_pop i32 v; #let good = #match n {{ Option::none _ => false, Option::some _ n => i32_eq n {value}i32, }}; #let ok = bool_and ok good;\n"));
    }
    source.push_str("owned_vec_free_empty i32 v; #let code = #if ok {37i32} #else {99i32}; #let _ : () <- IO::sys_exit code; () }");
    source
}

#[test]
fn owned_vec_rejects_invalid_operations_and_representation_access() {
    use std::os::unix::process::ExitStatusExt;
    let temp = std::env::temp_dir().join(format!("felis-vec-controls-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    let header = fs::read_to_string(root().join("tests/owned-vec/main.fe")).unwrap();
    let header = header.split("#fn extract").next().unwrap();
    let cases = [
        (
            "#let v = owned_vec_new i32 -1i32; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new i32 0i32; #let v = owned_vec_reserve i32 v -1i32; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new i32 1i32; #let v = owned_vec_push i32 v 7i32; #let v = owned_vec_reserve i32 v 2147483647i32; #let (v,n) = owned_vec_pop i32 v; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new i32 8i32; #let v = owned_vec_push i32 v 7i32; #let (v,n) = owned_vec_replace i32 v 1i32 2i32; #let (v,n) = owned_vec_pop i32 v; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new i32 1i32; #let v = owned_vec_push i32 v 7i32; #let (v,n) = owned_vec_replace i32 v -1i32 2i32; #let (v,n) = owned_vec_pop i32 v; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new i32 1i32; #let v = owned_vec_push i32 v 7i32; owned_vec_free_empty i32 v;",
            true,
        ),
        (
            "#let v = owned_vec_new () 0i32; #let v = owned_vec_push () v (); #let (v,n) = owned_vec_pop () v; #let _ = #match n { Option::none _ => (), Option::some _ u => u, }; owned_vec_free_empty () v;",
            false,
        ),
    ];
    for (i, (body, trap)) in cases.iter().enumerate() {
        for native in [false, true] {
            let package = temp.join(format!("p{i}-{native}"));
            fs::create_dir_all(&package).unwrap();
            fs::write(
                package.join("neco-package.json"),
                format!(
                    r#"{{"name":"vec-controls","felis-bin-entrypoints":["main.fe"]{}}}"#,
                    if native {
                        r#", "native-link-mode":"libc-start""#
                    } else {
                        ""
                    }
                ),
            )
            .unwrap();
            fs::write(
                package.join("main.fe"),
                format!("{header} #entrypoint main; #fn main : () {{ {body} () }}"),
            )
            .unwrap();
            let binary = package.join("app");
            compile_path_to_elf(&package, &binary).unwrap();
            let status = Command::new(binary).current_dir(&package).status().unwrap();
            if *trap {
                assert_eq!(status.signal(), Some(4));
            } else {
                assert_eq!(status.code(), Some(0));
            }
        }
    }
    let package = temp.join("negative");
    fs::create_dir_all(&package).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"vec-negative","felis-bin-entrypoints":["main.fe"]}"#,
    )
    .unwrap();
    for body in [
        "#let v = owned_vec_new i32 0i32; owned_vec_free_empty i32 v; owned_vec_free_empty i32 v;",
        "#let v = owned_vec_new i32 0i32; ()",
        "#let v = owned_vec_new i32 0i32; #let v = owned_vec_push i32 v 7u8; owned_vec_free_empty i32 v;",
        "#let v = OwnedVec::vec i32 (std_core::owned_slots::owned_slots_new i32 1i32) 1i32; owned_vec_free_empty i32 v;",
    ] {
        fs::write(
            package.join("main.fe"),
            format!("{header} #entrypoint main; #fn main : () {{ {body} () }}"),
        )
        .unwrap();
        assert!(
            compile_path_to_elf(&package, &package.join("app")).is_err(),
            "{body}"
        );
    }
    fs::remove_dir_all(temp).unwrap();
}
