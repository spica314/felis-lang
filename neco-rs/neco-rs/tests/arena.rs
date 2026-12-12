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
fn arena_public_api_cli_both_startups() {
    let temp = std::env::temp_dir().join(format!(
        "felis-arena-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    for source in ["main.fe", "graph.fe", "cycle.fe", "recursive.fe"] {
        for native in [false, true] {
            let package = temp.join(if native { "native" } else { "kernel" });
            fs::create_dir_all(&package).unwrap();
            fs::write(
                package.join("neco-package.json"),
                format!(
                    r#"{{"name":"arena","felis-bin-entrypoints":["main.fe"]{}}}"#,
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
                fs::read_to_string(root().join("tests/arena").join(source)).unwrap(),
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
                for (key, expected) in [("initializes", 3), ("retains", 1), ("releases", 4)] {
                    assert_eq!(field(&report, key), expected, "{report}");
                }
                eprintln!("ARENA RC native={native}: {report}");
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

fn package(temp: &std::path::Path, name: &str, native: bool, source: &str) -> PathBuf {
    let p = temp.join(name);
    fs::create_dir_all(&p).unwrap();
    fs::write(
        p.join("neco-package.json"),
        format!(
            r#"{{"name":"arena-control","felis-bin-entrypoints":["main.fe"]{}}}"#,
            if native {
                r#", "native-link-mode":"libc-start""#
            } else {
                ""
            }
        ),
    )
    .unwrap();
    fs::write(p.join("main.fe"), source).unwrap();
    p
}

#[test]
fn arena_controls_and_identity_exhaustion() {
    use std::os::unix::process::ExitStatusExt;
    let temp = std::env::temp_dir().join(format!("felis-arena-controls-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    let header = fs::read_to_string(root().join("tests/arena/main.fe")).unwrap();
    let header = header.split("#fn extract").next().unwrap();
    let cases = [
        // Wrong arena, including same slot number and same type.
        "#let a = arena_new i32 0i32; #let b = arena_new i32 0i32; #let (a,id) = arena_insert i32 a 7i32; #let (b,_) = arena_take i32 b id; arena_free_empty i32 a; arena_free_empty i32 b;",
        // Stale ID must not work after freeing even a zero-capacity arena.
        "#let a = arena_new i32 0i32; #let (a,id) = arena_insert i32 a 7i32; #let (a,_) = arena_take i32 a id; arena_free_empty i32 a; #let b = arena_new i32 0i32; #let (b,_) = arena_insert i32 b 8i32; #let (b,_) = arena_take i32 b id; arena_free_empty i32 b;",
        "#let a = arena_new i32 0i32; #let (a,id) = arena_insert i32 a 7i32; #let a = arena_put i32 a id 8i32; arena_free_empty i32 a;",
        "#let a = arena_new i32 0i32; #let (a,_) = arena_insert i32 a 7i32; arena_free_empty i32 a;",
        "#let a = arena_new i32 0i32; #let (a,_,_) = arena_drain_next i32 a -1i32; arena_free_empty i32 a;",
        "#let a = arena_new i32 8i32; #let (a,_,_) = arena_drain_next i32 a 1i32; arena_free_empty i32 a;",
        "#let a = arena_new i32 -1i32; arena_free_empty i32 a;",
    ];
    for native in [false, true] {
        for (n, body) in cases.iter().enumerate() {
            let p = package(
                &temp,
                &format!("trap-{native}-{n}"),
                native,
                &format!("{header} #entrypoint main; #fn main : () {{ {body} () }}"),
            );
            let binary = p.join("app");
            compile_path_to_elf(&p, &binary).unwrap();
            assert_eq!(
                Command::new(&binary)
                    .current_dir(&p)
                    .status()
                    .unwrap()
                    .signal(),
                Some(4),
                "{body}"
            );
        }
        // Mutate only the generated image's dedicated counter initial value.
        // MAX-1 permits one allocation; the next traps without wrapping to zero.
        for count in [1, 2] {
            let body = if count == 1 {
                ""
            } else {
                "#let b = arena_new i32 0i32; arena_free_empty i32 b;"
            };
            let p = package(
                &temp,
                &format!("exhaust-{native}-{count}"),
                native,
                &format!(
                    "{header} #entrypoint main; #fn main : () {{ #let a = arena_new i32 0i32; arena_free_empty i32 a; {body} () }}"
                ),
            );
            let binary = p.join("app");
            compile_path_to_elf(&p, &binary).unwrap();
            let mut elf = fs::read(&binary).unwrap();
            let u64_at = |p: usize| u64::from_le_bytes(elf[p..p + 8].try_into().unwrap()) as usize;
            let phoff = u64_at(32);
            let size = u16::from_le_bytes(elf[54..56].try_into().unwrap()) as usize;
            let num = u16::from_le_bytes(elf[56..58].try_into().unwrap()) as usize;
            let mut counter = None;
            for n in 0..num {
                let p = phoff + n * size;
                let kind = u32::from_le_bytes(elf[p..p + 4].try_into().unwrap());
                let flags = u32::from_le_bytes(elf[p + 4..p + 8].try_into().unwrap());
                // The runtime globals segment is the unique 24-byte RW LOAD.
                if kind == 1 && flags == 6 && u64_at(p + 32) == 24 {
                    assert!(counter.replace(u64_at(p + 8) + 16).is_none());
                }
            }
            let offset = counter.expect("runtime counter segment");
            elf[offset..offset + 8].copy_from_slice(&(u64::MAX - 1).to_le_bytes());
            fs::write(&binary, elf).unwrap();
            let status = Command::new(&binary).current_dir(&p).status().unwrap();
            if count == 1 {
                assert_eq!(status.code(), Some(0));
            } else {
                assert_eq!(status.signal(), Some(4));
            }
        }
    }
    // Public clients cannot forge an ID. Inside the defining module, test
    // same-arena negative and past-len IDs, including spare capacity.
    let defining_module = fs::read_to_string(root().join("std/std_core/src/arena.fe")).unwrap();
    for native in [false, true] {
        for index in [-1, 1] {
            let source = format!(
                r#"{defining_module}
#entrypoint main;
#fn main : () {{
    #let a = arena_new i32 8i32;
    #let (a, _) = arena_insert i32 a 7i32;
    #let a = #match a {{ Arena::arena _ identity slots => {{
        #let a = Arena::arena i32 identity slots;
        #let (a, _) = arena_take i32 a (ArenaId::id i32 identity {index}i32);
        a
    }}, }};
    arena_free_empty i32 a;
    ()
}}
"#
            );
            let p = package(&temp, &format!("slot-{native}-{index}"), native, &source);
            let binary = p.join("app");
            compile_path_to_elf(&p, &binary).unwrap();
            assert_eq!(
                Command::new(&binary)
                    .current_dir(&p)
                    .status()
                    .unwrap()
                    .signal(),
                Some(4)
            );
        }
    }
    for (n,body) in [
        "#let a = arena_new i32 0i32; arena_free_empty i32 a; arena_free_empty i32 a;",
        "#let a = arena_new i32 0i32;",
        "#let a = arena_new i32 0i32; #let (a,_) = arena_insert i32 a 1u8; arena_free_empty i32 a;",
        "#let a = arena_new i32 0i32; #let (a,id) = arena_insert i32 a 1i32; #let b = arena_new u8 0i32; #let (b,_) = arena_take u8 b id; arena_free_empty i32 a; arena_free_empty u8 b;",
        "#let id = ArenaId::id i32 1u64 0i32;",
        "#let a = Arena::arena i32 1u64 (std_core::owned_vec::owned_vec_new (Option i32) 0i32); arena_free_empty i32 a;",
        "#let identity = std_core::arena::fresh_identity ();",
    ].iter().enumerate() {
        let p = package(&temp,&format!("reject-{n}"),false,
            &format!("{header} #entrypoint main; #fn main : () {{ {body} () }}"));
        let diagnostic = compile_path_to_elf(&p, &p.join("app")).unwrap_err().to_string();
        let expected = ["reused", "unconsumed", "expected i32, got u8", "expected (ArenaId u8), got (ArenaId i32)", "private member `ArenaId::id`", "private member `Arena::arena`", "private declaration"][n];
        assert!(diagnostic.contains(expected), "{body}: {diagnostic}");
    }
    fs::remove_dir_all(temp).unwrap();
}
