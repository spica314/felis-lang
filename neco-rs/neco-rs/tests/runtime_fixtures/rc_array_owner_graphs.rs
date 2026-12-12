//! The source fixtures deliberately mix identical source types with different
//! payload release rights. Counts and faults observe real generated programs.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    os::unix::fs::symlink,
    process::{Command, Output},
};

fn field(report: &str, name: &str) -> usize {
    let value = report.split_once(&format!("\"{name}\": ")).unwrap().1;
    value
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}
fn trace(command: &mut Command) -> Output {
    let output = command.output().unwrap();
    assert!(output.status.success(), "{output:?}");
    output
}

#[test]
fn rc_array_actual_graphs_survive_api_cli_startups_and_all_heap_faults() {
    let fixture_root = repo_root().join("tests/testcases");
    let tracers = fixture_root.join("owned-memory");
    for mode in ["kernel-start", "libc-start"] {
        for name in [
            "rc-array-owner-graph-counts",
            "rc-array-owner-graph-layouts",
            "rc-array-owner-graph-metadata",
        ] {
            let temp = runtime_temp_dir("rc-array-owner-graphs");
            symlink(repo_root().join("std"), temp.join("std")).unwrap();
            let package = temp.join("package");
            fs::create_dir_all(package.join("src")).unwrap();
            let fixture = fixture_root.join(name);
            let manifest = fs::read_to_string(fixture.join("neco-package.json")).unwrap();
            fs::write(
                package.join("neco-package.json"),
                manifest.replacen(
                    "{",
                    &format!("{{\n    \"native-link-mode\": \"{mode}\","),
                    1,
                ),
            )
            .unwrap();
            fs::copy(
                fixture.join(format!("src/{name}.fe")),
                package.join(format!("src/{name}.fe")),
            )
            .unwrap();
            let api = compile_fixture(&package, name);
            let cli = temp.join("cli").join(name);
            assert_eq!(
                neco_rs::run_cli(vec![
                    "neco-rs".into(),
                    "build".into(),
                    package.display().to_string(),
                    "--output".into(),
                    cli.display().to_string()
                ])
                .unwrap(),
                0
            );
            assert_eq!(
                fs::read(&api).unwrap(),
                fs::read(&cli).unwrap(),
                "API/CLI bytes differ"
            );
            for binary in [&api, &cli] {
                let output = Command::new(binary).output().unwrap();
                assert_eq!(output.status.code(), Some(0), "{mode} {name}: {output:?}");
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
            let normal = trace(
                Command::new("python3")
                    .arg(tracers.join("trace.py"))
                    .arg(&api)
                    .args(["0", "0", "--program-only", "--allocation-sites"]),
            );
            let record = String::from_utf8(normal.stdout).unwrap();
            let sites = String::from_utf8(normal.stderr).unwrap();
            eprintln!("OWNER GRAPH {mode} {name}: {record}");
            assert_eq!(field(&record, "exit"), 0);
            assert_eq!(field(&record, "live"), 0);
            let allocations = field(&record, "allocations");
            assert_eq!(field(&record, "frees"), allocations);
            let sites = sites
                .lines()
                .map(|line| {
                    let numbers = line
                        .strip_prefix("allocation-site ")
                        .unwrap()
                        .split_whitespace()
                        .map(|n| n.parse::<usize>().unwrap())
                        .collect::<Vec<_>>();
                    assert_eq!(numbers.len(), 3);
                    (numbers[0], numbers[1])
                })
                .collect::<Vec<_>>();
            assert_eq!(sites.len(), allocations);
            if name.ends_with("counts") {
                assert_eq!(allocations, 5);
                if mode == "kernel-start" {
                    let counts = trace(
                        Command::new("python3")
                            .arg(tracers.join("trace-rc-counts.py"))
                            .arg(&api),
                    );
                    let counts = String::from_utf8(counts.stdout).unwrap();
                    eprintln!("OWNER GRAPH RC {counts}");
                    for (key, expected) in [
                        ("initializes", 3),
                        ("retains", 5),
                        ("releases", 8),
                        ("allocations", 5),
                        ("frees", 5),
                    ] {
                        assert_eq!(field(&counts, key), expected, "{counts}");
                    }
                }
            }
            for (site, expected_live) in sites {
                let fault = trace(
                    Command::new("python3")
                        .arg(tracers.join("trace.py"))
                        .arg(&api)
                        .arg(site.to_string())
                        .arg(expected_live.to_string())
                        .arg("--program-only"),
                );
                let record = String::from_utf8(fault.stdout).unwrap();
                assert_eq!(field(&record, "attempts"), site, "{mode} {name}: {record}");
                assert_eq!(
                    field(&record, "live"),
                    expected_live,
                    "{mode} {name} site {site}: {record}"
                );
                if record.contains("\"signal\"") {
                    assert_eq!(field(&record, "signal"), 4);
                } else {
                    assert_eq!(field(&record, "exit"), 101);
                }
            }
            cleanup_fixture_binary(&api);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}
