#[test]
#[ignore = "all checked-in entries; run with --ignored --nocapture"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_acceptance_audit() {
    source_package_audit(false);
}
#[test]
#[ignore = "all checked-in entries with default arguments/EOF; run with --ignored --nocapture"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_execution_audit() {
    source_package_audit(true);
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_audit(execute: bool) {
    use neco_rs_parser::{ParsedRoot, parse_root};
    use std::os::unix::process::ExitStatusExt;
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases");
    let mut paths = std::fs::read_dir(&root)
        .unwrap()
        .map(|e| e.unwrap().path())
        .filter(|p| p.join("neco-package.json").exists())
        .collect::<Vec<_>>();
    paths.sort();
    let mut rows = vec![];
    for path in paths {
        let parsed = match parse_root(&path) {
            Ok(parsed) => parsed,
            Err(error) => {
                assert_eq!(
                    path.file_name().unwrap(),
                    "primitive-reference-mutability",
                    "unexpected stock parse failure: {error}"
                );
                assert!(error.to_string().contains("`#letref` has been removed"));
                continue;
            }
        };
        let mut selected = crate::cli::select_packages_for_test(parsed.clone());
        let packages = match parsed {
            ParsedRoot::Package(p) => vec![p],
            ParsedRoot::Workspace(w) => w.packages,
        };
        for p in packages {
            for binary in &p.manifest.felis_bin_entrypoints {
                selected.push(
                    crate::cli::select_binary_from_package(
                        p.clone(),
                        &PathBuf::from(binary.file_stem().unwrap()),
                    )
                    .unwrap(),
                );
            }
        }
        for p in selected {
            let file = p
                .source_files
                .iter()
                .find(|f| {
                    matches!(
                        f.role,
                        SourceFileRole::BinaryEntrypoint | SourceFileRole::TestEntrypoint
                    )
                })
                .unwrap();
            let key = format!(
                "{}::{}",
                path.file_name().unwrap().to_str().unwrap(),
                file.path
                    .strip_prefix(&p.root_dir)
                    .unwrap_or(&file.path)
                    .display()
            );
            eprintln!("STOCK START {key}");
            let row = match normal_package_bytes(&p) {
                Err(error) => format!("{key}\treject\t{}", stock_diagnostic(&error.to_string())),
                Ok(bytes) if execute => {
                    let unicode = key == "std-unicode::src/main.fe";
                    // The exhaustive Unicode fixture has exactly four bytes per code point.
                    // Keep the ordinary bound for every other entry and all stderr.
                    let limit = if unicode { 0x110000 * 4 } else { 2_000_000 };
                    let (status, stdout, stderr) = source_audit_run_with_stdout_limit(
                        &bytes,
                        &format!("stock-{}", rows.len()),
                        limit,
                    )
                    .unwrap_or_else(|failure| panic!("stock execution {key}: {failure}"));
                    let stdout = if unicode {
                        assert!(
                            stock_unicode_matches_ucd(&stdout),
                            "Unicode stdout differs from official UCD oracle"
                        );
                        "ucd:16.0.0-LN,14.0.0-L,15.0.0-N".to_string()
                    } else {
                        hex(&stdout)
                    };
                    format!(
                        "{key}\taccept\t{}\t{}\t{}",
                        status
                            .code()
                            .map(|c| c.to_string())
                            .unwrap_or_else(|| format!("signal:{}", status.signal().unwrap())),
                        stdout,
                        hex(&stderr)
                    )
                }
                Ok(_) => format!("{key}\taccept"),
            };
            eprintln!("STOCK RESULT {row}");
            rows.push(row);
        }
    }
    rows.sort();
    assert_eq!(
        rows.len(),
        302,
        "stock inventory changed; review explicit expectations"
    );
    let expected = include_str!("stock_expectations.tsv")
        .lines()
        .map(|row| {
            if execute || row.split('\t').nth(1) == Some("reject") {
                row.to_string()
            } else {
                row.split('\t').take(2).collect::<Vec<_>>().join("\t")
            }
        })
        .collect::<Vec<_>>();
    assert_eq!(
        rows, expected,
        "review each changed stock expectation; do not recapture failures"
    );
}
fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|byte| format!("{byte:02x}")).collect()
}

// Keep complete diagnostics on one TSV row without conflating a literal
// backslash-n with a displayed newline.
fn stock_diagnostic(diagnostic: &str) -> String {
    diagnostic
        .replace('\\', "\\\\")
        .replace('\n', "\\n")
        .replace('\r', "\\r")
        .replace('\t', "\\t")
}
#[test]
fn stock_diagnostic_encoding_preserves_distinct_bytes() {
    assert_eq!(stock_diagnostic("first\nsecond"), r"first\nsecond");
    assert_eq!(stock_diagnostic(r"first\nsecond"), r"first\\nsecond");
    assert_ne!(
        stock_diagnostic("first\nsecond"),
        stock_diagnostic(r"first\nsecond")
    );
    assert_eq!(stock_diagnostic("\t\r猫\\\n"), r"\t\r猫\\\n");
}

// Parse the official source records independently of the generated Felis tables.
// Compare every byte, including surrogate/unassigned positions and exact length.
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn stock_unicode_matches_ucd(stdout: &[u8]) -> bool {
    if stdout.len() != 0x110000 * 4 {
        return false;
    }
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../std/std_unicode/data");
    let categories = |version: &str| {
        let source = std::fs::read_to_string(root.join(version).join("UnicodeData.txt")).unwrap();
        let mut result = vec![0u8; 0x110000];
        let mut first = None;
        for line in source.lines() {
            let fields = line.split(';').collect::<Vec<_>>();
            let cp = usize::from_str_radix(fields[0], 16).unwrap();
            let kind = match fields[2].as_bytes()[0] {
                b'L' => 1,
                b'N' => 2,
                _ => 0,
            };
            if fields[1].ends_with(", First>") {
                first = Some(cp);
            } else if fields[1].ends_with(", Last>") {
                result[first.take().unwrap()..=cp].fill(kind);
            } else {
                result[cp] = kind;
            }
        }
        result
    };
    let current = categories("16.0.0");
    let letters = categories("14.0.0");
    let numbers = categories("15.0.0");
    (0..0x110000).all(|cp| {
        stdout[cp * 4..cp * 4 + 4]
            == [
                u8::from(current[cp] == 1),
                u8::from(current[cp] == 2),
                u8::from(letters[cp] == 1),
                u8::from(numbers[cp] == 2),
            ]
    })
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn stock_unicode_oracle_detects_corrupt_and_incomplete_output() {
    use neco_rs_parser::{ParsedRoot, parse_root};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/std-unicode");
    let ParsedRoot::Package(package) = parse_root(&root).unwrap() else {
        panic!("expected package");
    };
    let selected = crate::cli::select_binary_from_package(package, &PathBuf::from("main")).unwrap();
    let bytes = normal_package_bytes(&selected).unwrap();
    let execution_start = std::time::Instant::now();
    let (status, mut stdout, stderr) = source_audit_run_with_stdout_limit(
        &bytes,
        "unicode-oracle-negative-controls",
        0x110000 * 4,
    )
    .unwrap_or_else(|failure| panic!("Unicode oracle execution: {failure}"));
    assert!(
        status.success() && stderr.is_empty(),
        "Unicode oracle unexpected child outcome: status={status}; elapsed={:?} stdout_bytes={} stderr_bytes={} timeout_seconds={} stdout_limit={} stderr_limit=2000000",
        execution_start.elapsed(),
        stdout.len(),
        stderr.len(),
        std::env::var("NECO_RS_AUDIT_TIMEOUT_SECONDS").unwrap_or_else(|_| "4".into()),
        0x110000 * 4
    );
    assert!(stock_unicode_matches_ucd(&stdout));
    for index in [0, 65 * 4, 0xd800 * 4, stdout.len() - 1] {
        stdout[index] ^= 1;
        assert!(!stock_unicode_matches_ucd(&stdout), "corruption at {index}");
        stdout[index] ^= 1;
    }
    assert!(!stock_unicode_matches_ucd(&stdout[..stdout.len() - 1]));
    stdout.push(0);
    assert!(!stock_unicode_matches_ucd(&stdout));
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_outcomes_classify_bounds_status_spawn_and_io() {
    assert_eq!(
        source_audit_timeout_seconds(Err(std::env::VarError::NotPresent)),
        Some(4)
    );
    assert_eq!(source_audit_timeout_seconds(Ok("120".into())), Some(120));
    for value in ["0", "-1", "invalid", "", "18446744073709551616"] {
        assert_eq!(source_audit_timeout_seconds(Ok(value.into())), None);
    }

    use SourceAuditFailureKind as Kind;
    let bounds = SourceAuditBounds {
        timeout: std::time::Duration::from_millis(200),
        stdout: 4,
        stderr: 4,
    };
    let run = |script: &[u8]| source_audit_run_bounded(script, "outcome-controls", bounds);
    let (status, out, err) =
        run(b"#!/bin/sh\nread value; printf 1234; printf abcd >&2; exit 37\n").unwrap();
    assert_eq!(status.code(), Some(37)); // Nonzero fixture exits are data.
    assert_eq!(out, b"1234");
    assert_eq!(err, b"abcd");
    use std::os::unix::process::ExitStatusExt;
    let (status, out, err) = run(b"#!/bin/sh\nkill -TERM $$\n").unwrap();
    assert_eq!(status.signal(), Some(15));
    assert!(out.is_empty() && err.is_empty());
    for (script, kind) in [
        (
            &b"#!/bin/sh\nprintf 12345; exec sleep 10\n"[..],
            Kind::StdoutBound,
        ),
        (
            &b"#!/bin/sh\nprintf 12345 >&2; exec sleep 10\n"[..],
            Kind::StderrBound,
        ),
        (&b"#!/bin/sh\nexec sleep 10\n"[..], Kind::Timeout),
        // A stopped child produces no output but must still be killed/reaped.
        // This is a diagnostic control, not an explanation of an oracle timeout.
        (&b"#!/bin/sh\nkill -STOP $$\n"[..], Kind::Timeout),
        (&b"invalid executable"[..], Kind::Spawn),
    ] {
        let failure = run(script).unwrap_err();
        assert_eq!(failure.kind, kind, "{failure}");
        assert_eq!(failure.timeout, bounds.timeout);
        assert_eq!(failure.stdout_limit, 4);
        assert_eq!(failure.stderr_limit, 4);
        assert!(
            failure.elapsed < std::time::Duration::from_secs(5),
            "{failure}"
        );
        let diagnostic = failure.to_string();
        for field in [
            "elapsed=",
            "child_elapsed=",
            "scheduler_cpu_time=",
            "scheduler_runqueue_wait=",
            "scheduler_timeslices=",
            "stdout_bytes=",
            "stderr_bytes=",
            "timeout=",
            "stdout_limit=",
            "stderr_limit=",
            "child_status=",
        ] {
            assert!(diagnostic.contains(field), "{diagnostic}");
        }
        match kind {
            Kind::StdoutBound => assert_eq!(failure.stdout_bytes, Some(5)),
            Kind::StderrBound => assert_eq!(failure.stderr_bytes, Some(5)),
            Kind::Timeout => {
                assert!(failure.status.is_some(), "child must be reaped: {failure}");
                let child_elapsed = failure.child_elapsed.expect("spawned child timer");
                assert!(child_elapsed >= bounds.timeout, "{failure}");
                assert!(child_elapsed <= failure.elapsed, "{failure}");
                assert_eq!(failure.stdout_bytes, Some(0), "{failure}");
                assert_eq!(failure.stderr_bytes, Some(0), "{failure}");
            }
            Kind::Spawn => {
                assert!(
                    failure.child_elapsed.is_none(),
                    "no child started: {failure}"
                );
                assert!(failure.scheduler.is_none(), "no child started: {failure}");
            }
            _ => (),
        }
    }
    let failure = source_audit_run_bounded(b"", "missing-parent/io-control", bounds).unwrap_err();
    assert_eq!(failure.kind, Kind::Io, "{failure}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_audit_outcomes_stop_descendants_and_isolate_same_name() {
    let bounds = SourceAuditBounds {
        timeout: std::time::Duration::from_millis(200),
        stdout: 64,
        stderr: 64,
    };
    let root = std::env::temp_dir().join(format!(
        "audit-descendant-control-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&root).unwrap();
    // Leaders exit immediately; descendants must be stopped before they can
    // write an external marker, including on normal leader completion.
    std::thread::scope(|scope| {
        let handles = (0..2)
            .map(|index| {
                let marker = root.join(index.to_string());
                scope.spawn(move || {
                    let tail = if index == 0 { "" } else { "exec sleep 10" };
                    let script = format!(
                        "#!/bin/sh\n(sleep 0.3; printf leaked > '{}') &\nprintf complete\n{tail}\n",
                        marker.display()
                    );
                    source_audit_run_bounded(script.as_bytes(), "same-name", bounds)
                })
            })
            .collect::<Vec<_>>();
        for (index, handle) in handles.into_iter().enumerate() {
            let output = handle.join().unwrap();
            if index == 0 {
                let (status, out, err) = output.unwrap();
                assert!(status.success());
                assert_eq!(out, b"complete");
                assert!(err.is_empty());
            } else {
                let failure = output.unwrap_err();
                assert_eq!(failure.kind, SourceAuditFailureKind::Timeout, "{failure}");
                assert_eq!(failure.stdout_bytes, Some(8));
                assert!(failure.status.is_some());
            }
        }
    });
    std::thread::sleep(std::time::Duration::from_millis(400));
    assert_eq!(
        std::fs::read_dir(&root).unwrap().count(),
        0,
        "descendant survived"
    );
    std::fs::remove_dir(root).unwrap();
}
