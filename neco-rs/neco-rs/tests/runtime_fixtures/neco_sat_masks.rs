use super::support::*;
use std::fs;
use std::process::Command;

// Signed-CNF truth enumeration is independent of the solver's masks/parser.
fn first_model(variables: u32, clauses: &[Vec<i32>]) -> Option<u32> {
    (0..1 << variables).find(|mask| {
        clauses.iter().all(|clause| {
            clause
                .iter()
                .any(|&literal| (mask & (1 << (literal.unsigned_abs() - 1)) != 0) == (literal > 0))
        })
    })
}

fn direct_source(cases: &[(u32, Vec<Vec<i32>>)]) -> String {
    let mut source = String::from(
        "#use std_core::io::IO;\n#use std_core::primitive::array::Array;\n#use std_core::primitive::array::array_new;\n#use std_core::primitive::array::array_get;\n#use std_core::primitive::array::array_set;\n#use std_core::primitive::array::array_free;\n#use std_core::primitive::i32::i32_add;\n#use std_core::primitive::i32::i32_eq;\n#use std_core::primitive::i32::i32_gte;\n#entrypoint main;\n#fn main : () #with IO {\n",
    );
    for index in 0..cases.len() {
        source.push_str(&format!("#if i32_eq (case_{index} 0i32) 1i32 {{}} #else {{ #let _ : () <- IO::sys_exit 1i32; }};\n"));
    }
    source.push_str("#let _ : () <- IO::sys_exit 0i32; ()\n}\n");
    // Compare every returned original array slot, including unused storage.
    // Expected owners are constructed separately and are never passed to solve.
    for size in [12, 256, 2048] {
        source.push_str(&format!("#fn same_{size} : (a : Array i32 {size}i32) -> (b : Array i32 {size}i32) -> (Array i32 {size}i32, Array i32 {size}i32, i32) {{\n#loop (a : Array i32 {size}i32 = a) (b : Array i32 {size}i32 = b) (i : i32 = 0i32) (valid : i32 = 1i32) {{\n#if i32_gte i {size}i32 {{ #break (a,b,valid); }};\n#let (a,x) = array_get a i; #let (b,y) = array_get b i;\n#let valid = #if i32_eq x y {{ valid }} #else {{ 0i32 }};\n#continue a b (i32_add i 1i32) valid; }}\n}}\n"));
    }
    let arrays = [
        ("assignments", 12),
        ("lit_vars", 2048),
        ("lit_negated", 2048),
        ("clause_starts", 256),
        ("clause_ends", 256),
    ];
    for (case, (variables, clauses)) in cases.iter().enumerate() {
        source.push_str(&format!("#fn case_{case} : (unused : i32) -> i32 {{\n"));
        let mut values: Vec<Vec<i32>> = arrays
            .iter()
            .map(|(_, size)| (0..*size).map(|i| i + 31).collect())
            .collect();
        let mut index = 0;
        for (ci, clause) in clauses.iter().enumerate() {
            values[3][ci] = index as i32;
            for &literal in clause {
                values[1][index] = literal.abs() - 1;
                values[2][index] = i32::from(literal < 0);
                index += 1;
            }
            values[4][ci] = index as i32;
        }
        let first = first_model(*variables, clauses);
        let returned = first.unwrap_or((1 << variables) - 1);
        for (array_index, (name, size)) in arrays.iter().enumerate() {
            for prefix in ["", "expected_"] {
                let full = format!("{prefix}{name}");
                source.push_str(&format!("#let {full} = array_new i32 {size}i32;\n#let {full} = #loop (a : Array i32 {size}i32 = {full}) (i : i32 = 0i32) {{\n#if i32_gte i {size}i32 {{ #break a; }};\n#let a = array_set a i (i32_add i 31i32); #continue a (i32_add i 1i32); }};\n"));
                // Emit only slots differing from the initial sentinel pattern.
                let mut expected = values[array_index].clone();
                if array_index == 0 && !prefix.is_empty() {
                    for (i, value) in expected[..*variables as usize].iter_mut().enumerate() {
                        *value = ((returned >> i) & 1) as i32;
                    }
                }
                for (i, value) in expected.iter().enumerate() {
                    if *value != i as i32 + 31 {
                        source.push_str(&format!(
                            "#let {full} = array_set {full} {i}i32 {value}i32;\n"
                        ));
                    }
                }
            }
        }
        source.push_str("#let valid = 1i32;\n");
        // A second solve on returned owners detects accidental scratch reuse.
        for entry in [
            "solve_reference",
            "solve",
            "solve_propagating",
            "solve_dpll",
            "solve_reference",
            "solve",
            "solve_propagating",
            "solve_dpll",
        ] {
            source.push_str(&format!("#let (assignments,lit_vars,lit_negated,clause_starts,clause_ends,found) = {entry} assignments lit_vars lit_negated clause_starts clause_ends {variables}i32 {}i32;\n#let valid = #if i32_eq found {}i32 {{ valid }} #else {{ 0i32 }};\n", clauses.len(), i32::from(first.is_some())));
            for (name, size) in arrays {
                source.push_str(&format!("#let ({name},expected_{name},same) = same_{size} {name} expected_{name};\n#let valid = #if i32_eq same 1i32 {{ valid }} #else {{ 0i32 }};\n"));
            }
        }
        for (name, _) in arrays {
            source.push_str(&format!("array_free {name}; array_free expected_{name};\n"));
        }
        source.push_str("valid\n}\n");
    }
    source
}

#[test]
fn neco_sat_masks_preserve_first_model_all_arrays_and_owners() {
    let mut cases = vec![
        (0, vec![]),
        (0, vec![vec![]]),
        (12, vec![]),
        (12, vec![vec![]]),
        (12, vec![vec![12]]),
        (12, vec![vec![-12]]),
        (12, vec![vec![12, -12, 12], vec![1, 1]]),
        (12, (1..=12).map(|v| vec![v]).collect()),
        (12, (1..=12).map(|v| vec![v]).chain([vec![-12]]).collect()),
        (12, vec![vec![12; 8]; 256]),
    ];
    // Interleaved fixed/free positions exercise carry over fixed bits, negative
    // units, repeated units and an UNSAT formula without conflicting units.
    cases.extend([
        (
            12,
            vec![
                vec![2],
                vec![-4],
                vec![7],
                vec![-11],
                vec![1, 3],
                vec![-1, 5],
            ],
        ),
        (12, vec![vec![-1], vec![12], vec![2, 3], vec![-2, 3]]),
        (12, vec![vec![12, 12], vec![-12, -12]]),
        (12, vec![vec![12, -12], vec![2], vec![-2, 3], vec![-3]]),
        (
            12,
            vec![vec![-1], vec![2, 3], vec![2, -3], vec![-2, 3], vec![-2, -3]],
        ),
        (12, vec![vec![1], vec![]]),
        (12, vec![vec![1, -1]; 256]),
    ]);
    // Compaction must preserve empty clauses, units in either order, mixed
    // falsifying patterns, and first models across removed tautologies.
    cases.extend([
        (
            12,
            vec![vec![1, -1], vec![12, -12], vec![1, 2], vec![1, -2]],
        ),
        (12, vec![vec![1, -1], vec![], vec![12]]),
        (12, vec![vec![12], vec![1, -1], vec![]]),
        (
            12,
            vec![vec![12; 8]; 255]
                .into_iter()
                .chain([vec![-12]])
                .collect(),
        ),
        (
            12,
            vec![vec![1, -2], vec![-1, 2], vec![11, 12], vec![11, -12]],
        ),
        (12, vec![vec![1, 2], vec![1, -2], vec![-1, 2], vec![-1, -2]]),
        (
            12,
            vec![vec![12, -12]; 254]
                .into_iter()
                .chain([vec![1, 2], vec![1, -2]])
                .collect(),
        ),
        (
            12,
            vec![vec![12, -12]; 255]
                .into_iter()
                .chain([vec![12]])
                .collect(),
        ),
    ]);
    // All ternary choices (free/false/true) for four low bits, with a high
    // positive unit so candidate zero cannot bypass constraint compilation.
    for pattern in 0..81u32 {
        let mut digits = pattern;
        let mut clauses = vec![vec![12]];
        for variable in 1..=4 {
            match digits % 3 {
                1 => clauses.push(vec![-variable]),
                2 => clauses.push(vec![variable, variable]),
                _ => (),
            }
            digits /= 3;
        }
        clauses.push(vec![1, 3, 5]);
        clauses.push(vec![-3, -5, 6]);
        cases.push((12, clauses));
    }
    // Deterministic generated CNFs include mixed signs, duplicates and tautology.
    let mut state = 0x5a713u32;
    for variables in 1..=6 {
        for _ in 0..8 {
            let mut clauses = Vec::new();
            for _ in 0..9 {
                let mut clause = Vec::new();
                for _ in 0..3 {
                    state = state.wrapping_mul(1664525).wrapping_add(1013904223);
                    let v = ((state >> 8) % variables + 1) as i32;
                    clause.push(if state & 0x8000_0000 == 0 { v } else { -v });
                }
                clauses.push(clause);
            }
            cases.push((variables, clauses));
        }
    }
    // Broad measured nonunit distributions also verify every returned slot.
    for (seed, count) in [(0x513au32, 48), (0x971bu32, 96)] {
        let mut state = seed;
        let mut clauses = Vec::new();
        for _ in 0..count {
            let mut clause = Vec::new();
            for _ in 0..3 {
                state = state.wrapping_mul(1664525).wrapping_add(1013904223);
                let variable = ((state >> 8) % 12 + 1) as i32;
                clause.push(if state & 0x80000000 != 0 {
                    variable
                } else {
                    -variable
                });
            }
            clauses.push(clause);
        }
        cases.push((12, clauses));
    }
    cases.push((
        8,
        (0..256)
            .map(|mask| {
                (1..=8)
                    .map(|v| if mask & (1 << (v - 1)) != 0 { -v } else { v })
                    .collect()
            })
            .collect(),
    ));
    // Every subset of the eight non-tautological nonempty clauses on two
    // variables: independent exhaustive oracle checks all four solver APIs.
    let clauses = [
        vec![1],
        vec![-1],
        vec![2],
        vec![-2],
        vec![1, 2],
        vec![1, -2],
        vec![-1, 2],
        vec![-1, -2],
    ];
    for subset in 0..256 {
        cases.push((
            2,
            clauses
                .iter()
                .enumerate()
                .filter(|(i, _)| subset & (1 << i) != 0)
                .map(|(_, clause)| clause.clone())
                .collect(),
        ));
    }
    // Forward/reverse signed implication chains need repeated passes. Closing
    // a chain with the opposite unit creates a root conflict in either order.
    for reverse in [false, true] {
        for negative in [false, true] {
            for conflict in [false, true] {
                let sign = if negative { -1 } else { 1 };
                let mut chain: Vec<_> = (1..12).map(|v| vec![-sign * v, sign * (v + 1)]).collect();
                if reverse {
                    chain.reverse();
                }
                chain.push(vec![sign]);
                if conflict {
                    chain.push(vec![-sign * 12]);
                }
                cases.push((12, chain));
            }
        }
    }
    // Propagation can satisfy a long clause, shorten it to nonunit, or derive
    // a duplicated literal unit; input owners and unused slots stay untouched.
    cases.extend([
        (
            12,
            vec![vec![12], vec![-12, 1, 1], vec![-1, 2, 3], vec![12, -2]],
        ),
        (12, vec![vec![12], vec![-12, 1], vec![-1, 2], vec![-2]]),
        (12, vec![vec![12], vec![-12, 1, 2], vec![-1, -2]]),
    ]);
    // The first high-bit decision forces a chain that ends in conflict.
    // The sibling must restart from its parent snapshot and find a model.
    for reverse in [false, true] {
        let mut chain: Vec<_> = (1..11).map(|v| vec![-v, v + 1]).collect();
        if reverse {
            chain.reverse();
        }
        let mut clauses = vec![vec![12, 1], vec![12, -11]];
        clauses.extend(chain);
        cases.push((12, clauses));
    }
    // No root unit, and every pair of decisions above variable 1 forces
    // conflicting values for it. Variables absent from the CNF stay free.
    cases.push((
        12,
        [12, -12]
            .into_iter()
            .flat_map(|hi| {
                [11, -11].into_iter().flat_map(move |mid| {
                    [1, -1].into_iter().map(move |lo| vec![hi, mid, lo])
                })
            })
            .collect(),
    ));
    eprintln!(
        "SAT independent direct cases: {}, eight calls per case",
        cases.len()
    );
    let dir = runtime_temp_dir("neco-sat-all-arrays");
    fs::create_dir(dir.join("src")).unwrap();
    fs::write(dir.join("src/main.fe"), direct_source(&cases)).unwrap();
    fs::copy(
        repo_root().join("projects/neco-sat/neco-sat-bin/src/solver.fe"),
        dir.join("src/solver.fe"),
    )
    .unwrap();
    fs::write(dir.join("src/lib.fe"), "#pub #mod solver;\n").unwrap();
    fs::write(dir.join("neco-package.json"), r#"{"name":"sat-array-oracle","felis-lib-entrypoint":"src/lib.fe","felis-bin-entrypoints":["src/main.fe"]}"#).unwrap();
    let binary = compile_fixture(&dir, "neco-sat-all-arrays");
    let mut command = if let Some(qemu) = std::env::var_os("NECO_RS_TEST_QEMU") {
        let mut command = Command::new(qemu);
        command.arg(&binary);
        command
    } else {
        Command::new(&binary)
    };
    assert_eq!(command.status().unwrap().code(), Some(0));
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    {
        let output = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        let trace = String::from_utf8(output.stdout).unwrap();
        eprintln!("SAT direct repeated ownership: {trace}");
        assert!(trace.contains("\"exit\": 0"), "{trace}");
        assert!(trace.contains("\"live\": 0"), "{trace}");
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}
