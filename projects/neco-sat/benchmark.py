#!/usr/bin/env python3
"""Compile fixed SAT workloads, then measure solver batches and whole CLI separately.
No compilation is timed as solver work. Uses only Python's standard library.
"""
import argparse
import hashlib
import json
from pathlib import Path
import statistics
import select
import os
import platform
import subprocess
import time

CASES = {
    'no-clauses': (0, [], 10000),
    'empty-clause': (0, [[]], 10000),
    'early-tautology': (12, [[12, -12], [1, -1]], 10000),
    'sparse-negative': (12, [[-12]], 10000),
    'late-sat12': (12, [[i] for i in range(1, 13)], 100),
    'unsat12': (12, [[i] for i in range(1, 13)] + [[-12]], 100),
    'duplicate-boundary': (12, [[12] * 8 for _ in range(256)], 100),
    'early-positive': (12, [[1], [12, -12]], 10000),
    'mixed-units': (12, [[2], [-4], [7], [-11], [1, 3], [-1, 5]], 1000),
    'late-no-units': (12, [[i, j] for i in range(1, 12) for j in (12, -12)], 100),
    'scan-many': (12, [[i, -i] for i in range(1, 13)] * 20 + [[12]], 10),
    'long-clauses': (12, [list(range(1, 13))] * 128 +
                     [list(range(-12, 0))] * 42, 100),
    # Every assignment of eight variables is excluded by one 8-literal clause.
    'dense-unsat8': (8, [[-v if mask & (1 << (v-1)) else v for v in range(1, 9)]
                         for mask in range(256)], 10),
}
# Fixed additional distributions. No library RNG/version dependency.
def random_3cnf(seed, clauses):
    result = []
    for _ in range(clauses):
        clause = []
        for _ in range(3):
            seed = (1664525 * seed + 1013904223) & 0xffffffff
            variable = ((seed >> 8) % 12) + 1
            clause.append(variable if seed & 0x80000000 else -variable)
        result.append(clause)
    return result

CASES.update({
    'root-chain-forward': (12, [[1]] + [[-i, i+1] for i in range(1, 12)], 100),
    'root-chain-reverse': (12, [[1]] + [[-i, i+1] for i in range(11, 0, -1)], 100),
    'root-chain-conflict': (12, [[1], [-12]] + [[-i, i+1] for i in range(11, 0, -1)], 100),
    'root-negative-chain': (12, [[12]] + [[-i, -(i-1)] if i == 12 else [i, -(i-1)]
        for i in range(12, 1, -1)], 100),
    'root-unit-no-effect': (12, [[12]] + [[i, j] for i in range(1, 10) for j in (11, -11)], 100),

    'random3-48': (12, random_3cnf(0x513a, 48), 100),
    'random3-96': (12, random_3cnf(0x971b, 96), 100),
    'tautology-prefix-nonunit': (12, [[i, -i] for i in range(1, 13)] * 18 +
        [[i, 12] for i in range(1, 12)] + [[i, -12] for i in range(1, 12)], 10),
    # No static units. The first decision can trigger a chain or a conflict.
    'decision-chain-forward': (12, [[12, 1], [12, -11]] +
        [[-i, i+1] for i in range(1, 11)], 100),
    'decision-chain-reverse': (12, [[12, 1], [12, -11]] +
        [[-i, i+1] for i in range(10, 0, -1)], 100),
    # Every pair of values for variables 12 and 11 forces both signs of 1.
    'decision-unsat': (12, [[hi, mid, low] for hi in (12, -12)
                            for mid in (11, -11) for low in (1, -1)], 100),
    'mixed-sign-long': (12, [[1, -2, 3, -4, 5, -6, 7, -8]] * 240 +
        [[9, 10], [9, -10], [11, 12], [11, -12]], 100),
})



def first_model(n, clauses):
    return next((mask for mask in range(1 << n) if all(
        any(bool(mask & (1 << (abs(lit) - 1))) == (lit > 0) for lit in clause)
        for clause in clauses)), None)


def harness(n, clauses, repeats, handshake=False, entry="solve", counters=False):
    first = first_model(n, clauses)
    returned = (1 << n) - 1 if first is None else first
    text = ''.join(f'#use std_core::primitive::{module}::{name};\n' for module, name in [
        ('array', 'Array'), ('array', 'array_new'), ('array', 'array_get'),
        ('array', 'array_set'), ('array', 'array_free'), ('array', 'arrayvl_new'), ('i32', 'i32_add'),
        ('i32', 'i32_gte'), ('i32', 'i32_eq')])
    if counters:
        text += '#use std_core::primitive::u8::u8_from_i32;\n'
        text += '#use std_core::primitive::i32::i32_shr;\n'
    text += '#use std_core::io::IO;\n#entrypoint main;\n#fn main : () #with IO {\n'
    sizes = [('assignments', 12), ('lit_vars', 2048), ('lit_negated', 2048),
             ('clause_starts', 256), ('clause_ends', 256)]
    for name, size in sizes:
        text += f'#let {name} = array_new i32 {size}i32;\n'
    for i in range(12):
        text += f'#let assignments = array_set assignments {i}i32 77i32;\n'
    index = 0
    for ci, clause in enumerate(clauses):
        text += f'#let clause_starts = array_set clause_starts {ci}i32 {index}i32;\n'
        for lit in clause:
            text += f'#let lit_vars = array_set lit_vars {index}i32 {abs(lit)-1}i32;\n'
            text += f'#let lit_negated = array_set lit_negated {index}i32 {int(lit<0)}i32;\n'
            index += 1
        text += f'#let clause_ends = array_set clause_ends {ci}i32 {index}i32;\n'
    if handshake:
        text += '#let stdin <- IO::stdin; #let stdout <- IO::stdout;\n'
        text += '#let gate = arrayvl_new u8 1i32;\n'
        text += '#let _ <- IO::sys_write stdout "R" 1i32;\n'
        text += '#let (gate,received) <- IO::sys_read stdin gate 1i32;\n'
        text += '#if i32_eq received 1i32 {} #else { #let _ : () <- IO::sys_exit 2i32; };\n'
    names = ', '.join(name for name, _ in sizes)
    if counters:
        fields = ('nodes', 'units', 'conflicts', 'clause_visits')
        inputs = ' '.join(name for name, _ in sizes)
        text += f'#let ({names}, found, {", ".join(fields)}) = solve_dpll_measured {inputs} {n}i32 {len(clauses)}i32;\n'
        text += f'#let valid = #if i32_eq found {int(first is not None)}i32 {{ 1i32 }} #else {{ 0i32 }};\n'
        text += '#let stdout <- IO::stdout; #let report = arrayvl_new u8 16i32;\n'
        for index, field in enumerate(fields):
            for byte in range(4):
                text += f'#let report = array_set report {4*index+byte}i32 (u8_from_i32 (i32_shr {field} {8*byte}i32));\n'
        text += '#let (report, written) <- IO::sys_write stdout report 16i32; array_free report;\n'
        text += '#let valid = #if i32_eq written 16i32 { valid } #else { 0i32 };\n'
    else:
        text += f'#let ({names}, valid) = #loop\n'
        for name, size in sizes:
            text += f'({name} : Array i32 {size}i32 = {name})\n'
        text += '(iteration : i32 = 0i32) (valid : i32 = 1i32) {\n'
        text += f'#if i32_gte iteration {repeats}i32 {{ #break ({names}, valid); }};\n'
        text += f'#let ({names}, found) = {entry} '+ ' '.join(name for name, _ in sizes) + f' {n}i32 {len(clauses)}i32;\n'
        text += f'#let valid = #if i32_eq found {int(first is not None)}i32 {{ valid }} #else {{ 0i32 }};\n'
        text += '#continue ' + ' '.join(name for name, _ in sizes) + ' (i32_add iteration 1i32) valid;\n};\n'
    if handshake:
        text += '#let _ <- IO::sys_write stdout "D" 1i32; array_free gate;\n'
    text += '#let valid = #if i32_eq valid 1i32 { 1i32 } #else { 0i32 };\n'
    for i in range(12):
        expected = (returned >> i) & 1 if i < n else 77
        text += f'#let (assignments, actual) = array_get assignments {i}i32;\n'
        text += f'#let valid = #if i32_eq actual {expected}i32 {{ valid }} #else {{ 0i32 }};\n'
    for name, _ in sizes:
        text += f'array_free {name};\n'
    text += '#let code = #if i32_eq valid 1i32 { 0i32 } #else { 1i32 };\n#let _ : () <- IO::sys_exit code; ()\n}\n'
    return text


def elapsed(binary, count=1, data=None, expected=0):
    start = time.perf_counter_ns()
    for _ in range(count):
        result = subprocess.run([str(binary)], input=data, capture_output=True, check=False, timeout=120)
        assert result.returncode == expected, (binary, result)
        assert result.stdout == (b'' if data is None else b'SAT\n' if expected == 10 else b'UNSAT\n'), result
        assert not result.stderr, result
    return (time.perf_counter_ns() - start) / 1e9


def solver_elapsed(binary, handshake):
    if not handshake:
        return elapsed(binary)
    # Child has initialized inputs before READY and blocks until GO. Timing
    # includes the fixed pipe/scheduling boundary but excludes process startup,
    # array initialization, final result checks and owner cleanup in the harness.
    deadline = time.monotonic() + 120
    child = subprocess.Popen([str(binary)], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                             stderr=subprocess.PIPE)
    try:
        assert select.select([child.stdout], [], [], max(0, deadline - time.monotonic()))[0] and child.stdout.read(1) == b'R', 'solver did not become ready'
        start = time.perf_counter_ns()
        child.stdin.write(b'G')
        child.stdin.flush()
        assert select.select([child.stdout], [], [], max(0, deadline - time.monotonic()))[0] and child.stdout.read(1) == b'D', 'solver did not finish batch'
        seconds = (time.perf_counter_ns() - start) / 1e9
        stdout, stderr = child.communicate(timeout=max(0.001, deadline - time.monotonic()))
        assert child.returncode == 0 and not stdout and not stderr, (child.returncode, stdout, stderr)
        return seconds
    finally:
        if child.poll() is None:
            child.kill()
        child.communicate(timeout=120)



def summary(samples):
    mid = statistics.median(samples)
    return dict(samples_seconds=samples, median_seconds=mid, min_seconds=min(samples),
                max_seconds=max(samples), mad_seconds=statistics.median(abs(s-mid) for s in samples))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--project', type=Path, help='source project (default: alongside this script)')
    parser.add_argument('--baseline-project', type=Path, help='compile both versions and alternate samples')
    parser.add_argument('--solver-timing', choices=['handshake', 'process'], default='handshake',
                        help='handshake excludes startup/setup/checks; process reproduces older batch wall timing')
    parser.add_argument('--trial', action='store_true', help='one solve and CLI launch per input, not a performance result')
    parser.add_argument('--samples', type=int, default=7)
    parser.add_argument('--candidate-entry', choices=['solve', 'solve_propagating', 'solve_dpll'], default='solve',
                        help='candidate solver batch API; CLI remains the existing solve API')
    parser.add_argument('--baseline-entry', choices=['solve', 'solve_propagating', 'solve_reference'],
                        default='solve', help='baseline solver batch API')
    args = parser.parse_args()
    assert args.samples >= 5
    project = (args.project or Path(__file__).resolve().parent).resolve()
    compiler = args.compiler.resolve()
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    solver = (project / 'neco-sat-bin/src/solver.fe').read_bytes()
    handshake = args.solver_timing == 'handshake'
    result = dict(cpu_affinity=sorted(os.sched_getaffinity(0)), platform=platform.platform(),
                  project=str(project), baseline_project=str(args.baseline_project.resolve()) if args.baseline_project else None,
                  trial=args.trial, solver_timing=args.solver_timing, candidate_entry=args.candidate_entry,
                  baseline_entry=args.baseline_entry if args.baseline_project else None,
                  cli_entry='solve', compiler_sha256=hashlib.sha256(compiler.read_bytes()).hexdigest(),
                  solver_sha256=hashlib.sha256(solver).hexdigest(), cases={},
                  cpu_load_caveat='Concurrent contributors/auditor; wall times are not isolated CPU measurements.')
    projects = [('candidate', project)]
    if args.baseline_project:
        projects.insert(0, ('baseline', args.baseline_project.resolve()))
        result['baseline_cases'] = {}
        result['sample_order'] = 'baseline/candidate on even samples; candidate/baseline on odd samples'
    prepared = {}
    for label, source_project in projects:
        directory = out / label
        directory.mkdir()
        source = (source_project / 'neco-sat-bin/src/solver.fe').read_bytes()
        cli = directory / 'cli'
        start = time.perf_counter()
        subprocess.run([str(compiler), 'build', str(source_project), '-o', str(cli)], check=True, timeout=120)
        result[label + '_cli_compile_seconds'] = time.perf_counter() - start
        result[label + '_solver_sha256'] = hashlib.sha256(source).hexdigest()
        prepared[label] = (directory, source, cli)
    for name, (n, clauses, batch) in CASES.items():
        data = (f'p cnf {n} {len(clauses)}\n' + ''.join(' '.join(map(str,c)) + ' 0\n' for c in clauses)).encode()
        code = 20 if first_model(n, clauses) is None else 10
        builds = {}
        counters = None
        for label, _ in projects:
            directory, source, cli = prepared[label]
            package = directory / name
            src = package / 'src'
            src.mkdir(parents=True)
            (src / 'solver.fe').write_bytes(source)
            (src / 'lib.fe').write_text('#pub #mod solver;\n')
            entry = args.candidate_entry if label == 'candidate' else args.baseline_entry
            main = src / 'main.fe'
            batch_source = harness(n, clauses, 1 if args.trial else batch, handshake, entry)
            main.write_text(batch_source)
            (package / 'neco-package.json').write_text(json.dumps({'name': 'sat-bench',
                'felis-lib-entrypoint': 'src/lib.fe', 'felis-bin-entrypoints': ['src/main.fe']}))
            binary = package / 'bench'
            start = time.perf_counter()
            subprocess.run([str(compiler), 'build', str(package), '-o', str(binary)], check=True, timeout=120)
            compiled = time.perf_counter() - start
            (package / 'input.cnf').write_bytes(data)
            solver_elapsed(binary, handshake)
            elapsed(cli, data=data, expected=code)
            if label == 'candidate' and args.candidate_entry == 'solve_dpll':
                probe = package / 'counters'
                main.write_text(harness(n, clauses, 1, counters=True))
                try:
                    subprocess.run([str(compiler), 'build', str(package), '-o', str(probe)], check=True, timeout=120)
                finally:
                    main.write_text(batch_source)
                report = subprocess.run([str(probe)], capture_output=True, check=True, timeout=120)
                assert len(report.stdout) == 16 and not report.stderr, report
                counters = {
                    key: int.from_bytes(report.stdout[offset:offset + 4], 'little')
                    for key, offset in zip(('nodes', 'dynamic_units', 'conflicts', 'clause_visits'), range(0, 16, 4))
                }
            builds[label] = (binary, cli, compiled, [], [])
        count = 1 if args.trial else args.samples
        cli_batch = 1 if args.trial else 50
        for sample in range(count):
            order = projects if sample % 2 == 0 else list(reversed(projects))
            # Keep solver pairs adjacent; CLI launches do not separate them.
            for label, _ in order:
                binary, cli, _, solver_samples, cli_samples = builds[label]
                solver_samples.append(solver_elapsed(binary, handshake))
            for label, _ in order:
                binary, cli, _, solver_samples, cli_samples = builds[label]
                cli_samples.append(elapsed(cli, cli_batch, data, code))
        for label, _ in projects:
            _, _, compiled, solver_samples, cli_samples = builds[label]
            row = dict(variables=n, clauses=len(clauses), literals=sum(map(len, clauses)),
                input_sha256=hashlib.sha256(data).hexdigest(), compile_seconds=compiled,
                solver_batch=1 if args.trial else batch, cli_batch=cli_batch,
                solver=summary(solver_samples), cli=summary(cli_samples))
            if label == 'candidate' and counters is not None:
                row['counts_per_solve'] = counters
            result['baseline_cases' if label == 'baseline' else 'cases'][name] = row
            print(label, name, json.dumps(row), flush=True)
        assert hashlib.sha256(compiler.read_bytes()).hexdigest() == result['compiler_sha256'], 'compiler changed during measurement'
        (out / 'results.json').write_text(json.dumps(result, indent=2) + '\n')



if __name__ == '__main__':
    main()
