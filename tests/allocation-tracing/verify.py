#!/usr/bin/env python3
"""Explicit, serial Vec/String allocation matrix; Python standard library only."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile

from observer import BEGIN, END, run

ROOT = Path(__file__).resolve().parents[2]
COUNTS = (0, 1, 7, 8, 9, 31, 32, 33, 127, 128, 129, 1024)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def capacity_for(count, initial):
    result = initial
    while result < count:
        result = max(1, result * 2)
    return result


def signature(result):
    return {scope: {k: v for k, v in result[scope].items()}
            for scope in ('whole', 'phase')}


def checked_result(result, expected):
    if result['stdout'] != expected or result['stderr']:
        raise ValueError('traced output differs from independent byte pattern')
    # A zero-length array still has its one-byte physical backing allocation.
    if len(result['phase_live']) != 1:
        raise ValueError('phase must end with exactly one returned backing owner')
    if result['live'] or result['live_descriptors']:
        raise ValueError('normal resources remain live')


def site_correlations(rows):
    """Report repeatable correlations, retaining unknown allocation purposes.

    A request size or an N-count alone is not a source/PC map. The README
    explains the source and emitted shell layout used for manual interpretation.
    """
    evidence = []
    for kind in ('Vec', 'String'):
        selected = [r for r in rows if r['kind'] == kind]
        pcs = set().union(*(r['phase']['sites'] for r in selected))
        for pc in sorted(pcs):
            if all(r['phase']['sites'].get(pc, {}).get('attempts', 0) == r['count'] for r in selected):
                evidence.append(dict(kind=kind, pc=pc, relation='one allocation per pushed byte',
                                     cases=len(selected), purpose=None))
    return evidence


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--neco', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    compiler = args.neco.resolve(strict=True)
    compiler_hash = digest(compiler)
    project = Path(__file__).resolve().parent / 'fixture'
    source_paths = [project/'neco-package.json', project/'src/main.fe'] + sorted((ROOT/'std').rglob('*.fe'))
    fingerprints = {str(p.relative_to(ROOT)): digest(p) for p in source_paths}
    rows = []
    with tempfile.TemporaryDirectory(prefix='felis-allocation-') as tmp:
        temp = Path(tmp)
        binary = temp/'allocation-elf'
        subprocess.run([str(compiler), 'build', str(project), '-o', str(binary)],
                       check=True, timeout=120, cwd=ROOT)
        binary.chmod(0o755)
        elf_hash = digest(binary)
        marker = temp/'markers'
        for kind in (0, 1):
            for count in COUNTS:
                for initial in sorted({0, count}):
                    for reserve in (0, 1):
                        capacity = capacity_for(count, initial)
                        argv = [str(binary), str(count), str(initial), str(kind),
                                str(capacity), str(reserve), str(marker)]
                        marker.write_bytes(b'')
                        plain = subprocess.run(argv, capture_output=True, timeout=5)
                        expected = bytes(i % 256 for i in range(count))
                        if (plain.returncode, plain.stdout, plain.stderr) != (0, expected, b''):
                            raise ValueError(f'untraced fixture mismatch: {argv}: {plain}')
                        if marker.read_bytes() != BEGIN + END:
                            raise ValueError('untraced marker protocol mismatch')
                        marker.write_bytes(b'')
                        traced = run(argv)
                        checked_result(traced, expected)
                        if marker.read_bytes() != BEGIN + END:
                            raise ValueError('traced marker protocol mismatch')
                        # Every case has two independent traced executions of the same ELF.
                        marker.write_bytes(b'')
                        repeated = run(argv)
                        checked_result(repeated, expected)
                        if marker.read_bytes() != BEGIN + END:
                            raise ValueError('repeated marker protocol mismatch')
                        if signature(traced) != signature(repeated):
                            raise ValueError('site counts/bytes changed between identical runs')
                        row = dict(kind='Vec' if kind == 0 else 'String', count=count,
                                   initial_capacity=initial, reserve=bool(reserve),
                                   final_len=count, final_capacity=capacity,
                                   metadata_check='full-i32 fixture comparison before exit 0',
                                   trace_runs=2, elf_sha256=elf_hash,
                                   stdout_sha256=hashlib.sha256(expected).hexdigest(),
                                   **{k: v for k, v in traced.items() if k not in ('stdout', 'stderr')})
                        # Concrete evidence is the backing owner alive at the end marker.
                        # No purpose is inferred solely from request size or cross-ELF PCs.
                        backing_pc = traced['phase_live'][0]['pc']
                        for scope in ('whole', 'phase'):
                            for pc, site in row[scope]['sites'].items():
                                if pc == backing_pc:
                                    site['purpose'] = 'backing allocation site (observed returned owner)'
                        rows.append(row)
                        print(f"{row['kind']} n={count} initial={initial} reserve={reserve}: "
                              f"phase mmap={row['phase']['mmap_calls']} capacity={capacity}", flush=True)
        if digest(binary) != elf_hash or digest(compiler) != compiler_hash:
            raise ValueError('compiler or ELF changed during measurement')
    if any(digest(p) != fingerprints[str(p.relative_to(ROOT))] for p in source_paths):
        raise ValueError('fixture or standard-library source changed during measurement')
    report = dict(schema='felis-allocation-tracing-v1', compiler_sha256=compiler_hash,
                  source_sha256=fingerprints, elf_sha256=elf_hash,
                  platform=os.uname()._asdict() if hasattr(os.uname(), '_asdict') else list(os.uname()),
                  site_correlations=site_correlations(rows), rows=rows)
    args.output.write_text(json.dumps(report, indent=2) + '\n')


if __name__ == '__main__':
    main()
