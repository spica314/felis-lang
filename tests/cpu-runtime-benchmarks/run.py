#!/usr/bin/env python3
"""Explicit Linux CPU executable comparison. Standard library only."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import statistics
import struct
import subprocess
import sys
import time

ROOT = Path(__file__).resolve().parent
LIMITS = {'scalar': 1000000, 'matrix': 64}
FLAGS = ['-std=c11', '-O2', '-Wall', '-Wextra', '-Werror']


def packet(n, seed, reps):
    return b''.join(x.to_bytes(3, 'big') for x in (n, seed, reps))


def oracle(case, n, seed, reps):
    """Independent algorithms: sieve; factored sum of matrix product entries."""
    total = 0
    if n == 0 or reps == 0:
        return 0
    if case == 'scalar':
        end = n + 1001
        prime = bytearray(b'\1') * end
        prime[:2] = b'\0\0'
        for p in range(2, __import__('math').isqrt(end - 1) + 1):
            if prime[p]:
                prime[p*p:end:p] = b'\0' * len(range(p*p, end, p))
        prefix = [0]
        for value in prime:
            prefix.append(prefix[-1] + value)
        for _ in range(reps):
            total = (total + prefix[seed+n] - prefix[seed]) % 1000003
            seed = (seed + total) % 1001
    else:
        for _ in range(reps):
            # sum_ij (AB)_ij = sum_k (sum_i A_ik)(sum_j B_kj).
            value = sum(sum((i*n+k+seed) % 17 for i in range(n)) *
                        sum((3*(k*n+j)+seed) % 17 for j in range(n))
                        for k in range(n))
            total = (total + value) % 1000003
            seed = (seed + total) % 1001
    return total


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def executable_load_bytes(path):
    """ELF64 little-endian executable PT_LOAD file bytes (not section size)."""
    data = path.read_bytes()
    if data[:6] != b'\x7fELF\x02\x01':
        raise RuntimeError(f'not an ELF64 little-endian executable: {path}')
    offset = struct.unpack_from('<Q', data, 32)[0]
    size, count = struct.unpack_from('<HH', data, 54)
    total = 0
    for i in range(count):
        kind, flags, _, _, _, filesz, _, _ = struct.unpack_from('<IIQQQQQQ', data, offset + i*size)
        if kind == 1 and flags & 1:
            total += filesz
    if total == 0:
        raise RuntimeError(f'no executable PT_LOAD: {path}')
    return total


def inventory(neco):
    files = sorted(p for p in ROOT.rglob('*') if p.suffix in ('.fe', '.c', '.json', '.py', '.md'))
    files += sorted((ROOT.parents[1] / 'std/std_core').rglob('*.fe'))
    files += sorted((ROOT.parents[1] / 'neco-rs').rglob('*.rs'))
    files += [ROOT.parents[1] / 'Cargo.lock']
    result = {str(p.relative_to(ROOT.parents[1])): sha(p) for p in files}
    result['supplied-compiler'] = sha(neco)
    return result


def execute(command, data=b'', timeout=30, cpu=None):
    start = time.perf_counter()
    result = subprocess.run([str(x) for x in command], input=data, stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, timeout=timeout,
                            preexec_fn=(lambda: os.sched_setaffinity(0, {cpu})) if cpu is not None else None)
    return result, time.perf_counter() - start


def checked(command, data, expected, timeout=30, cpu=None):
    result, elapsed = execute(command, data, timeout, cpu)
    if result.returncode != 0 or result.stdout != expected or result.stderr:
        raise RuntimeError(f'{command}: exit={result.returncode}, stdout={result.stdout!r}, stderr={result.stderr[:2000]!r}')
    return elapsed


def summary(samples):
    return {'median_seconds': statistics.median(samples), 'min_seconds': min(samples),
            'max_seconds': max(samples), 'samples_seconds': samples}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--neco', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True, help='new directory outside source tree')
    parser.add_argument('--revision', required=True, help='exact fixed source Version/PatchSet ID')
    parser.add_argument('--compiler-build', required=True, help='actual compiler build command/profile')
    parser.add_argument('--measure', action='store_true')
    parser.add_argument('--scalar', nargs=3, type=int, default=[200000, 37, 40], metavar=('N','SEED','REPS'))
    parser.add_argument('--matrix', nargs=3, type=int, default=[48, 37, 10000], metavar=('N','SEED','REPS'))
    parser.add_argument('--samples', type=int, default=7)
    parser.add_argument('--timeout', type=float, default=120)
    parser.add_argument('--cpu', type=int, help='optional single allowed affinity CPU')
    parser.add_argument('--prepare-cpu', type=int, help='optional CPU for runner/builds/checks, separate from benchmark CPU')
    parser.add_argument('--load-note', required=True, help='concurrent work/quiet interval; never infer unloaded host')
    args = parser.parse_args()
    neco, out = args.neco.resolve(strict=True), args.output.resolve()
    if out.is_relative_to(ROOT.parents[1]) or args.samples < 7 or not 0 < args.timeout <= 3600:
        parser.error('output must be outside source tree; samples >=7; timeout in (0,3600]')
    for case in LIMITS:
        n, seed, reps = getattr(args, case)
        if not (0 <= n <= LIMITS[case] and 0 <= seed <= 1000 and 0 <= reps <= 100000):
            parser.error(f'invalid {case} input')
    if args.cpu is not None and args.cpu not in os.sched_getaffinity(0):
        parser.error('requested CPU is outside allowed affinity')
    if args.prepare_cpu is not None:
        if args.prepare_cpu not in os.sched_getaffinity(0):
            parser.error('prepare CPU is outside allowed affinity')
        os.sched_setaffinity(0, {args.prepare_cpu})
    out.mkdir(parents=True, exist_ok=False)
    report = {'status': 'preparing', 'revision': args.revision, 'compiler_build': args.compiler_build,
              'compiler': str(neco), 'gcc_flags': FLAGS, 'gcc': shutil.which('gcc'),
              'load_note': args.load_note, 'platform': platform.platform(), 'machine': platform.machine(),
              'cpuinfo': Path('/proc/cpuinfo').read_text().split('\n\n')[0],
              'affinity': sorted(os.sched_getaffinity(0)), 'benchmark_cpu': args.cpu, 'loadavg_start': os.getloadavg(),
              'utc_start': time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()),
              'scope': 'whole process wall time including input, allocation, initialization, computation, checksum output',
              'builds': {}, 'checks': {}, 'measurements': {}}
    try:
        initial = inventory(neco)
        report['input_sha256'] = initial
        gcc_info, _ = execute(['gcc', '--version'])
        if gcc_info.returncode:
            raise RuntimeError('gcc --version failed')
        report['gcc_version'] = gcc_info.stdout.decode()
        gcc_target, _ = execute(['gcc', '-dumpmachine'])
        gcc_verbose, _ = execute(['gcc', '-v'])
        if gcc_target.returncode or gcc_verbose.returncode:
            raise RuntimeError('GCC target/configuration query failed')
        report['gcc_target'] = gcc_target.stdout.decode().strip()
        report['gcc_driver_configuration'] = gcc_verbose.stderr.decode()
        report['gcc_driver_sha256'] = sha(Path(report['gcc']))
        report['link_flags'] = []  # GCC driver defaults, no custom link options.
        commands = {}
        for label, extra in [('gcc', []), ('ubsan', ['-fsanitize=undefined', '-fno-sanitize-recover=all'])]:
            command = ['gcc', *FLAGS, *extra, ROOT / 'benchmark.c', '-o', out / label]
            elapsed = checked(command, b'', b'', args.timeout)
            report['builds'][label] = {'command': list(map(str, command)), 'seconds': elapsed}
        for case in LIMITS:
            binary = out / case
            command = [neco, 'build', ROOT / case, '-o', binary]
            elapsed = checked(command, b'', b'', args.timeout)
            report['builds'][case] = {'command': list(map(str, command)), 'seconds': elapsed}
            commands[case] = {'gcc': [out / 'gcc', case], 'felis': [binary], 'ubsan': [out / 'ubsan', case]}
            # Exhaustive small sizes, seeds at both boundaries, zero and multiple rounds.
            inputs = [(n,s,r) for n in range(9) for s in (0,1,37,1000) for r in (0,1,3)]
            inputs += [(LIMITS[case],1000,0), (LIMITS[case],0,1), (0,1000,100000)]
            invalid = [b'', packet(1,0,1)[:-1], packet(1,0,1)+b'x',
                       packet(LIMITS[case]+1,0,1), packet(1,1001,1), packet(1,0,100001), b'\xff'*9]
            for values in inputs:
                expected = oracle(case, *values).to_bytes(3, 'big')
                for command in commands[case].values():
                    checked(command, packet(*values), expected, args.timeout)
            for data in invalid:
                for command in commands[case].values():
                    result, _ = execute(command, data, args.timeout)
                    if result.returncode != 2 or result.stdout or result.stderr:
                        raise RuntimeError(f'invalid input accepted/incorrect rejection: {command} {data!r}: {result}')
            report['checks'][case] = {'valid_inputs': len(inputs), 'invalid_inputs': len(invalid), 'implementations': 3}
        # Full-width arithmetic/comparison, narrow fallback and array snapshot regression.
        command = [neco, 'build', ROOT / 'preservation', '-o', out / 'preservation']
        elapsed = checked(command, b'', b'', args.timeout)
        report['builds']['preservation'] = {'command': list(map(str, command)), 'seconds': elapsed}
        checked([out / 'preservation'], b'', b'', args.timeout)
        report['checks']['preservation'] = 'passed'
        artifact_hashes = {name: sha(out/name) for name in ('gcc','ubsan','scalar','matrix','preservation')}
        report['artifacts'] = {name: {'sha256': digest, 'bytes': (out/name).stat().st_size,
                                            'executable_load_bytes': executable_load_bytes(out/name)} for name,digest in artifact_hashes.items()}
        def unchanged():
            if inventory(neco) != initial or any(sha(out/name) != h for name,h in artifact_hashes.items()):
                raise RuntimeError('source/compiler/artifact changed during run')
        if args.measure:
            for case in LIMITS:
                values = getattr(args, case)
                data = packet(*values)
                expected = oracle(case, *values).to_bytes(3,'big')
                samples = {'gcc': [], 'felis': []}
                entry = {'input': values, 'input_sha256': hashlib.sha256(data).hexdigest(),
                         'checksum': int.from_bytes(expected,'big'), 'order': [], 'warmup_seconds': {},
                         'raw_samples_seconds': samples}
                report['measurements'][case] = entry
                for label in samples:
                    unchanged()
                    entry['warmup_seconds'][label] = checked(commands[case][label], data, expected, args.timeout, args.cpu)
                for i in range(args.samples):
                    order = ['gcc','felis'] if i % 2 == 0 else ['felis','gcc']
                    for label in order:
                        unchanged()
                        elapsed = checked(commands[case][label], data, expected, args.timeout, args.cpu)
                        samples[label].append(elapsed)
                        entry['order'].append(label)
                entry.update({label: summary(v) for label,v in samples.items()})
                entry.pop('raw_samples_seconds')
                entry['R_felis_over_gcc_O2'] = statistics.median(samples['felis']) / statistics.median(samples['gcc'])
                entry['short_sample_warning'] = min(map(statistics.median,samples.values())) < .2
        unchanged()
        report['status'] = 'passed'
    except Exception as error:
        report['status'] = 'failed'
        report['error'] = f'{type(error).__name__}: {error}'
    finally:
        report['loadavg_end'] = os.getloadavg()
        report['utc_end'] = time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())
        (out/'report.json').write_text(json.dumps(report, indent=2)+'\n')
    print(json.dumps({'status': report['status'], 'report': str(out/'report.json'),
                      'measurements': report['measurements'], 'error': report.get('error')}))
    return 0 if report['status'] == 'passed' else 1


if __name__ == '__main__':
    sys.exit(main())
