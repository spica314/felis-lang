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
fn owned_slots_public_api_cli_both_startups() {
    let temp = std::env::temp_dir().join(format!(
        "felis-owned-slots-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    for source in ["main.fe", "mixed.fe", "recursive.fe", "callbacks.fe"] {
        for native in [false, true] {
            let package = temp.join(if native { "native" } else { "kernel" });
            fs::create_dir_all(&package).unwrap();
            fs::write(
                package.join("neco-package.json"),
                format!(
                    r#"{{"name":"owned-slots","felis-bin-entrypoints":["main.fe"]{}}}"#,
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
                fs::read_to_string(root().join("tests/owned-slots").join(source)).unwrap(),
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
            if matches!(source, "recursive.fe" | "callbacks.fe") {
                let output = Command::new("python3")
                    .arg(root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
                    .arg(&api)
                    .args([
                        if source == "callbacks.fe" {
                            "32,40"
                        } else {
                            "32"
                        },
                        "--program-only",
                    ])
                    .output()
                    .unwrap();
                assert!(output.status.success(), "{output:?}");
                let report = String::from_utf8(output.stdout).unwrap();
                eprintln!("SLOTS RC native={native}: {report}");
                let expected = if source == "callbacks.fe" {
                    [
                        ("initializes", 4),
                        ("retains", 2),
                        ("releases", 6),
                        ("allocations", 11),
                        ("frees", 11),
                    ]
                } else {
                    [
                        ("initializes", 2),
                        ("retains", 1),
                        ("releases", 3),
                        ("allocations", 9),
                        ("frees", 9),
                    ]
                };
                for (key, n) in expected {
                    assert_eq!(field(&report, key), n, "{report}");
                }
            }
        }
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn owned_slots_boundary_and_trap_contracts() {
    use std::os::unix::process::ExitStatusExt;
    let temp = std::env::temp_dir().join(format!("felis-slots-controls-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    if !temp.join("std").exists() {
        std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    }
    let header = fs::read_to_string(root().join("tests/owned-slots/main.fe"))
        .unwrap()
        .split("#fn extract")
        .next()
        .unwrap()
        .to_owned();
    for (index,(body,trap)) in [
        ("#let a = owned_slots_new i32 (i32_add -1i32 0i32); owned_slots_free_empty a;",true),
        ("#let a = owned_slots_new i32 1i32; #let (a,n) = owned_slots_take_full a 0i32; owned_slots_free_empty a;",true),
        ("#let a = owned_slots_new i32 1i32; #let a = owned_slots_put_empty a 0i32 1i32; #let a = owned_slots_put_empty a 0i32 2i32; #let (a,n) = owned_slots_take_full a 0i32; owned_slots_free_empty a;",true),

        ("#let a = owned_slots_new () 0i32; owned_slots_free_empty a;",false),
        ("#let a = owned_slots_new () 1i32; #let (a,old) = owned_slots_put () a 0i32 (); #let _ = #match old {Option::some _ u=>u,Option::none _=>(),}; #let (a,old) = owned_slots_take () a 0i32; #let _ = #match old {Option::some _ u=>u,Option::none _=>(),}; owned_slots_free_empty a;",false),
        ("#let a = owned_slots_new i32 0i32; #let (a,n) = owned_slots_take i32 a 0i32; #let _ = #match n {Option::some _ n=>n,Option::none _=>0i32,}; owned_slots_free_empty a;",true),
        ("#let a = owned_slots_new i32 1i32; #let (a,n) = owned_slots_take i32 a -1i32; #let _ = #match n {Option::some _ n=>n,Option::none _=>0i32,}; owned_slots_free_empty a;",true),
        ("#let a = owned_slots_new i32 1i32; #let (a,n) = owned_slots_put i32 a 0i32 7i32; #let _ = #match n {Option::some _ n=>n,Option::none _=>0i32,}; owned_slots_free_empty a;",true),
    ].into_iter().enumerate() {
        for native in [false,true] {
            let package=temp.join(format!("p{index}-{native}"));fs::create_dir_all(&package).unwrap();
            fs::write(package.join("neco-package.json"),format!(r#"{{"name":"slots-controls","felis-bin-entrypoints":["main.fe"]{}}}"#,if native {r#", "native-link-mode":"libc-start""#}else{""})).unwrap();
            fs::write(package.join("main.fe"),format!("{header} #entrypoint main; #fn main : () {{ {body} () }}")).unwrap();
            let binary=package.join("app");compile_path_to_elf(&package,&binary).unwrap();
            let status=Command::new(&binary).current_dir(&package).status().unwrap();
            if trap {assert_eq!(status.signal(),Some(4));}else{assert_eq!(status.code(),Some(0));}
        }
    }
    fs::remove_dir_all(temp).unwrap();
}
