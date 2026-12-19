use super::support::*;
use std::{fs, process::Command};

#[test]
fn compiles_and_runs_neco_sat_test_binaries() {
    let root = repo_root().join("projects/neco-sat");
    assert_eq!(run_neco_test(&root), 0);
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn compiles_and_runs_neco_sat_main_with_dimacs_file_input() {
    let root = repo_root().join("projects/neco-sat");
    let input = fs::read(root.join("fixtures/sat.cnf")).expect("read DIMACS fixture");

    let output = run_fixture_with_input(&root, "neco-sat-main", &input);
    assert_eq!(output.status.code(), Some(10));
    assert_eq!(output.stdout, b"SAT\n");
    assert!(output.stderr.is_empty());
}

#[test]
fn neco_sat_dimacs_boundaries() {
    let root = repo_root().join("projects/neco-sat");
    let cases = [
        (
            "first mask",
            "p cnf 2 2\n-1 0\n-2 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "last mask",
            "p cnf 2 2\n1 0\n2 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "contradictory unit clauses",
            "p cnf 1 2\n1 0\n-1 0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "reversed contradictory units",
            "p cnf 1 2\n-1 0\n1 0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "mixed signs",
            "p cnf 2 3\n1 -2 0\n-1 2 0\n-1 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "variable boundary",
            "p cnf 12 1\n-12 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "clause boundary",
            format!("p cnf 1 256\n{}", "-1 0\n".repeat(256)),
            10,
            "SAT\n",
        ),
        (
            "literal boundary",
            format!("p cnf 1 1\n{}0\n", "-1 ".repeat(2048)),
            10,
            "SAT\n",
        ),
        ("empty clause", "p cnf 0 1\n0\n".to_string(), 20, "UNSAT\n"),
        ("no clauses", "p cnf 0 0\n".to_string(), 10, "SAT\n"),
        (
            "comments and spaces",
            "c before\n \tp cnf 2 2\r\n c body\n\t-1 0\r\n2 0".to_string(),
            10,
            "SAT\n",
        ),
        (
            "vertical tab preserves permissive clause handling",
            "p cnf 0 1\n\u{000b}0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "form feed preserves permissive clause handling",
            "p cnf 0 1\n\u{000c}0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        ("bare sign", "p cnf 0 0\n-".to_string(), 10, "SAT\n"),
        (
            "unterminated literal",
            "p cnf 1 1\n1".to_string(),
            10,
            "SAT\n",
        ),
        ("missing header", "".to_string(), 2, "ERROR\n"),
        (
            "variable limit",
            "p cnf 13 1\n13 0\n".to_string(),
            2,
            "ERROR\n",
        ),
        (
            "clause limit",
            format!("p cnf 0 257\n{}", "0\n".repeat(257)),
            2,
            "ERROR\n",
        ),
        (
            "literal limit",
            format!("p cnf 1 1\n{}0\n", "1 ".repeat(2049)),
            2,
            "ERROR\n",
        ),
    ];
    for (name, input, code, stdout) in cases {
        // Regular files make parser boundary cases independent of pipe scheduling.
        let dir = runtime_temp_dir("neco-sat-input");
        let input_path = dir.join("input.cnf");
        fs::write(&input_path, input).expect("write DIMACS input");
        let (binary, child) = compile_and_spawn_fixture(&root, "neco-sat-boundaries", |command| {
            command
                .stdin(fs::File::open(&input_path).expect("open DIMACS input"))
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped());
        });
        let output = child.wait_with_output().expect("run DIMACS input");
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(dir).expect("cleanup DIMACS input");
        assert_eq!(output.status.code(), Some(code), "{name}");
        assert_eq!(output.stdout, stdout.as_bytes(), "{name}");
        assert!(output.stderr.is_empty(), "{name}");
    }
}

#[test]
fn neco_sat_small_cnfs_match_independent_enumeration() {
    // All subsets of the nine non-tautological clauses over two variables.
    // Truth is evaluated from signed integers, independently of Felis parsing,
    // parallel literal arrays and the implementation's arithmetic flags.
    let clauses: Vec<Vec<i32>> = vec![
        vec![],
        vec![1],
        vec![-1],
        vec![2],
        vec![-2],
        vec![1, 2],
        vec![1, -2],
        vec![-1, 2],
        vec![-1, -2],
    ];
    let dir = runtime_temp_dir("neco-sat-oracle");
    let input_path = dir.join("input.cnf");
    let root = repo_root().join("projects/neco-sat");
    let binary = compile_fixture(&root, "neco-sat-oracle");
    let mut direct = String::from(
        "#use std_core::io::IO;\n#use std_core::primitive::array::array_new;\n#use std_core::primitive::array::array_set;\n#use std_core::primitive::array::array_free;\n#use std_core::primitive::i32::i32_eq;\n#entrypoint main;\n#fn main : () #with IO {\n",
    );
    let mut checks = String::new();
    let mut functions = String::new();
    // Compile direct array calls together; each call constructs and frees its
    // own owners, so no parser or shared mutable state contributes to truth.
    for selection in 0u32..512 {
        let formula: Vec<_> = clauses
            .iter()
            .enumerate()
            .filter(|(i, _)| selection & (1 << i) != 0)
            .map(|(_, clause)| clause)
            .collect();
        let sat = (0u32..4).any(|mask| {
            formula.iter().all(|clause| {
                clause.iter().any(|&lit| {
                    let assigned = mask & (1 << (lit.unsigned_abs() - 1)) != 0;
                    if lit < 0 { !assigned } else { assigned }
                })
            })
        });
        let mut input = format!("p cnf 2 {}\n", formula.len());
        for clause in &formula {
            for lit in *clause {
                input.push_str(&format!("{lit} "));
            }
            input.push_str("0\n");
        }
        fs::write(&input_path, input).unwrap();
        let mut command = if let Some(qemu) = std::env::var_os("NECO_RS_TEST_QEMU") {
            let mut c = Command::new(qemu);
            c.arg(&binary);
            c
        } else {
            Command::new(&binary)
        };
        let output = command
            .stdin(fs::File::open(&input_path).unwrap())
            .output()
            .unwrap();
        assert_eq!(
            output.status.code(),
            Some(if sat { 10 } else { 20 }),
            "CNF subset {selection}"
        );
        assert_eq!(
            output.stdout,
            if sat {
                b"SAT\n".as_slice()
            } else {
                b"UNSAT\n".as_slice()
            },
            "CNF subset {selection}"
        );
        assert!(output.stderr.is_empty(), "CNF subset {selection}");
        checks.push_str(&format!("#if i32_eq (case_{selection} 0i32) {}i32 {{}} #else {{ #let _ : () <- IO::sys_exit 1i32; }};\n", i32::from(sat)));
        // Each function is pure and returns only the result after explicit free.
        let mut function = format!("#fn case_{selection} : (unused : i32) -> i32 {{\n");
        for (name, size) in [
            ("assignments", 12),
            ("lit_vars", 2048),
            ("lit_negated", 2048),
            ("clause_starts", 256),
            ("clause_ends", 256),
        ] {
            function.push_str(&format!("#let {name} = array_new i32 {size}i32;\n"));
        }
        let mut index = 0;
        for (ci, clause) in formula.iter().enumerate() {
            function.push_str(&format!(
                "#let clause_starts = array_set clause_starts {ci}i32 {index}i32;\n"
            ));
            for &lit in clause.iter() {
                function.push_str(&format!("#let lit_vars = array_set lit_vars {index}i32 {}i32;\n#let lit_negated = array_set lit_negated {index}i32 {}i32;\n", lit.unsigned_abs()-1, i32::from(lit<0)));
                index += 1;
            }
            function.push_str(&format!(
                "#let clause_ends = array_set clause_ends {ci}i32 {index}i32;\n"
            ));
        }
        function.push_str(&format!("#let (assignments, lit_vars, lit_negated, clause_starts, clause_ends, found) = solve assignments lit_vars lit_negated clause_starts clause_ends 2i32 {}i32;\n",formula.len()));
        for name in [
            "assignments",
            "lit_vars",
            "lit_negated",
            "clause_starts",
            "clause_ends",
        ] {
            function.push_str(&format!("array_free {name};\n"));
        }
        function.push_str("found\n}\n");
        // Store functions after main, rather than embedding declarations in it.
        functions.push_str(&function);
    }
    direct.push_str(&checks);
    direct.push_str("#let _ : () <- IO::sys_exit 0i32; ()\n}\n");
    direct.push_str(&functions);
    fs::create_dir(dir.join("src")).unwrap();
    fs::write(dir.join("src/main.fe"), direct).unwrap();
    fs::copy(
        root.join("neco-sat-bin/src/solver.fe"),
        dir.join("src/solver.fe"),
    )
    .unwrap();
    fs::write(dir.join("src/lib.fe"), "#pub #mod solver;\n").unwrap();
    fs::write(dir.join("neco-package.json"), r#"{"name":"sat-direct-oracle","felis-lib-entrypoint":"src/lib.fe","felis-bin-entrypoints":["src/main.fe"]}"#).unwrap();
    assert_eq!(
        run_fixture_status(&dir, "sat-direct-oracle").code(),
        Some(0)
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn neco_sat_bounded_input_reads_and_faults() {
    let root = repo_root().join("projects/neco-sat");
    let binary = compile_fixture(&root, "neco-sat-bounded-input");
    let dir = runtime_temp_dir("neco-sat-bounded-input");
    let path = dir.join("input.cnf");
    let padded = |len: usize| {
        let mut input = b"p cnf 0 0\nc ".to_vec();
        input.resize(len - 1, b'x');
        input.push(b'\n');
        input
    };
    let contradiction = b"p cnf 1 2\n1 0\n-1 0\n".to_vec();
    for (input, limit, fail_after, code, stdout) in [
        (vec![], 0, -1, 2, "ERROR\n"),
        (b"p cnf 0 0\n".to_vec(), 3, -1, 10, "SAT\n"),
        (contradiction.clone(), 3, -1, 20, "UNSAT\n"),
        (padded(9999), 3, -1, 10, "SAT\n"),
        (padded(10000), 0, -1, 10, "SAT\n"),
        (padded(10001), 0, -1, 2, "ERROR\n"),
        (contradiction.clone(), 3, 0, 2, "ERROR\n"),
        (contradiction.clone(), 3, 3, 2, "ERROR\n"),
        (b"p cnf 13 1\n13 0\n".to_vec(), 3, -1, 2, "ERROR\n"),
        (
            format!("p cnf 0 257\n{}", "0\n".repeat(257)).into_bytes(),
            3,
            -1,
            2,
            "ERROR\n",
        ),
        (
            format!("p cnf 1 1\n{}0\n", "1 ".repeat(2049)).into_bytes(),
            3,
            -1,
            2,
            "ERROR\n",
        ),
        (padded(10000), 0, 10000, 2, "ERROR\n"),
    ] {
        fs::write(&path, &input).unwrap();
        let output = Command::new("python3")
            .arg(root.join("trace-input.py"))
            .arg(&binary)
            .arg(&path)
            .arg(limit.to_string())
            .arg(fail_after.to_string())
            .arg(code.to_string())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.stdout, stdout.as_bytes());
    }
    // A prefix containing only the first unit clause must wait for the final
    // contradictory clause and EOF. The tracer above forces/observes short reads.
    let mut child = Command::new(&binary)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    use std::io::Write;
    stdin.write_all(b"p cnf 1 2\n1 0\n").unwrap();
    std::thread::sleep(std::time::Duration::from_millis(30));
    assert!(child.try_wait().unwrap().is_none());
    stdin.write_all(b"-1 0\n").unwrap();
    drop(stdin);
    let pipe = child.wait_with_output().unwrap();
    let file = Command::new(&binary)
        .stdin(
            fs::File::open({
                fs::write(&path, contradiction).unwrap();
                &path
            })
            .unwrap(),
        )
        .output()
        .unwrap();
    assert_eq!(pipe.status.code(), Some(20));
    assert_eq!(pipe.status.code(), file.status.code());
    assert_eq!(pipe.stdout, file.stdout);
    assert!(pipe.stderr.is_empty());
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}
