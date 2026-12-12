#!/usr/bin/env python3
"""Measure the complete standard suite and explicitly selected CUDA additions."""

import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
import hashlib
import json
import os
import platform
from pathlib import Path
import re
import signal
import statistics
import subprocess
import sys
import tempfile
import time
import tomllib
import uuid
from threading import Event, Thread

ROOT = Path(__file__).resolve().parents[1]
IGNORE = re.compile(r'#\[ignore\s*=\s*"([^"]+)"\]\s*(?:#\[[^\]]+\]\s*)*fn\s+(\w+)')
RESULT = re.compile(r'test result: (ok|FAILED)\. (\d+) passed; (\d+) failed; (\d+) ignored;')
# Historical reports retain their old budgets. New measurement is independent
# of policy; an explicit snapshot can annotate a report.
BUDGET = {}


def listing_groups(text):
    groups, names = [], []
    for line in text.splitlines():
        if line.endswith(': test'):
            names.append(line[:-6])
        elif re.fullmatch(r'\d+ tests?, \d+ benchmarks?', line):
            count = int(line.split()[0])
            if len(names) != count or len(set(names)) != len(names):
                raise ValueError('inconsistent/duplicate standard inventory')
            groups.append(names)
            names = []
    if names or not groups:
        raise ValueError('missing standard inventory summary')
    return groups


def standard_inventory(root, directory):
    groups = []
    labels = None
    for ignored in (False, True):
        stem = directory / ('standard-ignored' if ignored else 'standard-list')
        command = ['cargo', 'test', '--offline', '--workspace', '--no-fail-fast', '--']
        command += ['--ignored', '--list'] if ignored else ['--list']
        env = os.environ.copy()
        env.pop('NECO_RS_TEST_CUDA', None)
        code = run_child(command, root, env, stem.with_suffix('.stdout.log'), stem.with_suffix('.stderr.log'))
        if code:
            raise subprocess.CalledProcessError(code, command)
        current_labels = re.findall(r'^\s*(Running .+|Doc-tests .+)$',
            stem.with_suffix('.stderr.log').read_text(), re.MULTILINE)
        if labels is not None and labels != current_labels:
            raise ValueError('standard target identities changed during inventory')
        labels = current_labels
        groups.append(listing_groups(stem.with_suffix('.stdout.log').read_text()))
    if len(groups[0]) != len(groups[1]) or len(labels) != len(groups[0]):
        raise ValueError('standard target inventory is incomplete')
    result = []
    for label, names, ignored in zip(labels, *groups):
        if not set(ignored) <= set(names):
            raise ValueError('unknown ignored test')
        result.append(dict(target=label, names=names, ignored=ignored))
    return result


def standard_results(log, inventory):
    groups, results = [], []
    for line in log.splitlines():
        match = re.fullmatch(r'test (.+) \.\.\. (ok|FAILED|ignored)(?:[ ,].*)?', line)
        if match:
            results.append([match[1], match[2]])
        summary = RESULT.search(line)
        if summary:
            groups.append(dict(results=results, summary=list(summary.groups())))
            results = []
    complete = not results and len(groups) == len(inventory)
    for actual, expected in zip(groups, inventory):
        def listed_name(name):
            suffix = ' - compile fail'
            if (expected['target'].startswith('Doc-tests ') and name.endswith(suffix)
                    and name[:-len(suffix)] in expected['names']):
                return name[:-len(suffix)]
            return name
        counts = Counter(listed_name(name) for name, _ in actual['results'])
        statuses = Counter(status for _, status in actual['results'])
        summary = actual['summary']
        complete &= (counts == Counter(expected['names']) and
            sorted(listed_name(n) for n, status in actual['results'] if status == 'ignored') == sorted(expected['ignored']) and
            [statuses['ok'], statuses['FAILED'], statuses['ignored']] == list(map(int, summary[1:])))
    return bool(complete), groups



def cuda_functions(root):
    names = []
    for path in sorted((root / 'neco-rs').rglob('*.rs')):
        for reason, name in IGNORE.findall(path.read_text()):
            # Both established ignore phrasings mean a real device is necessary.
            if re.search(r'\b(?:requires|required)\b', reason) and re.search(r'\b(?:CUDA|GPU)\b', reason):
                names.append(name)
    if not names:
        raise ValueError('No CUDA tests found in source ignore reasons')
    return names


def select_cuda(functions, listing):
    ignored = re.findall(r'^(.+): test$', listing, re.MULTILINE)
    selected = sorted(name for name in ignored if name.rsplit('::', 1)[-1] in functions)
    if Counter(name.rsplit('::', 1)[-1] for name in selected) != Counter(functions):
        raise ValueError('CUDA source inventory differs from compiled ignored test inventory')
    return selected


def summarize(log):
    results = RESULT.findall(log)
    if not results:
        return dict(passed=0, failed=0, ignored=0, targets=0, all_ok=False)
    return dict(passed=sum(int(p) for _, p, _, _ in results),
                failed=sum(int(f) for _, _, f, _ in results),
                ignored=sum(int(i) for _, _, _, i in results),
                targets=len(results),
                all_ok=all(status == 'ok' and int(f) == 0 for status, _, f, _ in results))


def fingerprint(root, workers=8):
    """Hash every input in canonical order with bounded concurrent file reads."""
    digest = hashlib.sha256()
    suffixes = {'.rs', '.fe', '.json', '.toml', '.lock', '.py', '.c', '.h', '.bin', '.ppm', '.txt', '.lean'}
    paths = []
    for directory, dirs, files in os.walk(root):
        # Lake's generated build trees are outputs; package sources remain inputs.
        dirs[:] = sorted(d for d in dirs if not (d == 'build' and Path(directory).name == '.lake') and d not in {
            'target', '.local', '.neco', 'node_modules', '__pycache__', '.git'})
        paths.extend(Path(directory) / name for name in files
                     if Path(name).suffix in suffixes or name == 'lean-toolchain')
    paths.sort()

    def read(path):
        data = path.read_bytes()
        return (str(path.relative_to(root)).encode(),
                os.readlink(path).encode() if path.is_symlink() else b'', data)

    def update(values):
        for value in values:
            digest.update(len(value).to_bytes(8, 'little'))
            digest.update(value)

    # Each batch retains at most `workers` files. map yields canonical path
    # order and propagates IO errors; no mtime or previous-digest cache is used.
    with ThreadPoolExecutor(max_workers=workers) as executor:
        for start in range(0, len(paths), workers):
            for values in executor.map(read, paths[start:start + workers]):
                update(values)
    return digest.hexdigest()


def sample_resources(path, stop):
    """System samples include suite and unrelated load, not guaranteed peaks."""
    with path.open('w') as output:
        while not stop.is_set():
            row = dict(at=datetime.now(timezone.utc).isoformat(), load=os.getloadavg())
            row['host_memory_kib'] = dict(re.findall(
                r'^(MemTotal|MemAvailable):\s+(\d+) kB$',
                Path('/proc/meminfo').read_text(), re.MULTILINE))
            try:
                row['host_io'] = Path('/proc/diskstats').read_text()
                row['host_cpu'] = Path('/proc/stat').read_text().splitlines()[0]
            except OSError as error:
                row['host_sample_error'] = str(error)
            try:
                gpu = subprocess.run(['nvidia-smi',
                    '--query-gpu=index,uuid,driver_version,utilization.gpu,memory.used,memory.total',
                    '--format=csv,noheader,nounits'], capture_output=True, text=True, timeout=5)
                row['gpu'] = gpu.stdout.strip()
                row['gpu_exit_code'] = gpu.returncode
                if gpu.returncode:
                    row['gpu_error'] = gpu.stderr.strip()
            except (OSError, subprocess.TimeoutExpired) as error:
                row['gpu_error'] = str(error)
            output.write(json.dumps(row) + '\n')
            output.flush()
            stop.wait(5)


def gpu_identity():
    try:
        return subprocess.check_output(['nvidia-smi', '--query-gpu=name,uuid,driver_version',
            '--format=csv,noheader'], text=True, stderr=subprocess.DEVNULL, timeout=5).strip()
    except (OSError, subprocess.CalledProcessError, subprocess.TimeoutExpired):
        return None


def positive_int(value):
    number = int(value)
    if number <= 0:
        raise argparse.ArgumentTypeError('must be a positive integer')
    return number


def run_child(command, root, env, stdout, stderr, on_stdout=None):
    """Own the process group, including fixture children, until it is reaped."""
    with stdout.open('w') as out, stderr.open('w') as err:
        child = subprocess.Popen(command, cwd=root, env=env, stdout=subprocess.PIPE, stderr=err,
                                 text=True, start_new_session=True)
        try:
            for line in child.stdout:
                out.write(line)
                out.flush()
                if on_stdout is not None:
                    on_stdout(line)
            return child.wait()
        except BaseException:
            try:
                os.killpg(child.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            child.wait()
            raise
        finally:
            child.stdout.close()


def cuda_inventory(root, directory):
    started = time.perf_counter()
    command = ['cargo', 'test', '--offline', '--workspace', '--no-run', '--message-format=json']
    artifacts = directory / 'build-artifacts.jsonl'
    code = run_child(command, root, os.environ.copy(), artifacts, directory / 'build.stderr.log')
    if code:
        raise subprocess.CalledProcessError(code, command)
    targets = []
    functions = cuda_functions(root)
    found = []
    for artifact_number, line in enumerate(artifacts.read_text().splitlines()):
        artifact = json.loads(line)
        if artifact.get('reason') != 'compiler-artifact' or not artifact.get('executable'):
            continue
        if not artifact['profile']['test']:
            continue
        executable = artifact['executable']
        index = len(targets)
        listing = directory / f'listing-{artifact_number}.stdout.log'
        code = run_child([executable, '--ignored', '--list'], root, os.environ.copy(),
                         listing, listing.with_suffix('.stderr.log'))
        if code:
            raise subprocess.CalledProcessError(code, [executable, '--ignored', '--list'])
        listing_text = listing.read_text()
        names = sorted(name for name in re.findall(r'^(.+): test$', listing_text, re.MULTILINE)
                       if name.rsplit('::', 1)[-1] in functions)
        if names:
            (directory / f'inventory-{index}.log').write_text(listing_text)
            targets.append(dict(package=artifact['package_id'], target=artifact['target']['name'],
                                target_kind=artifact['target']['kind'],
                                executable=executable, names=names))
            found.extend(name.rsplit('::', 1)[-1] for name in names)
    if Counter(found) != Counter(functions):
        raise ValueError('CUDA source inventory differs from compiled package/target inventory')
    targets.sort(key=lambda target: (target['package'], target['target'], target['target_kind']))
    return targets, round(time.perf_counter() - started, 3)


def run_cuda(root, directory, round_number, targets, threads, env):
    rows = []
    for index, target in enumerate(targets):
        command = [target['executable'], '--ignored', '--exact',
                   f'--test-threads={threads}', *target['names']]
        stdout = directory / f'{round_number}-cuda-{index}.stdout.log'
        stderr = directory / f'{round_number}-cuda-{index}.stderr.log'
        started = datetime.now(timezone.utc).isoformat()
        start = time.perf_counter()
        error = None
        completions = []
        def completed(line):
            match = re.fullmatch(r'test (.+) \.\.\. (ok|FAILED|ignored)(?:[ ,].*)?\n?', line)
            if match:
                completions.append(dict(name=match[1], result=match[2],
                                        seconds=round(time.perf_counter() - start, 6)))
        try:
            code = run_child(command, root, env, stdout, stderr, completed)
        except OSError as failure:
            code, error = None, str(failure)
        log = stdout.read_text() if stdout.exists() else ''
        results = re.findall(r'^test (.+) \.\.\. (ok|FAILED|ignored)(?:[ ,].*)?$', log, re.MULTILINE)
        counts = summarize(log)
        complete = (Counter(name for name, _ in results) == Counter(target['names'])
                    and all(result != 'ignored' for _, result in results)
                    and counts['passed'] + counts['failed'] == len(target['names'])
                    and counts['ignored'] == 0 and counts['targets'] == 1
                    and sum(status == 'ok' for _, status in results) == counts['passed']
                    and sum(status == 'FAILED' for _, status in results) == counts['failed'])
        rows.append(dict(**target, command=command, started_at=started,
                         finished_at=datetime.now(timezone.utc).isoformat(),
                         seconds=round(time.perf_counter() - start, 3), exit_code=code,
                         error=error, selection_complete=complete, results=results,
                         completion_events=completions,
                         last_test_tail_seconds=(round(completions[-1]['seconds'] -
                             completions[-2]['seconds'], 6) if len(completions) >= 2 else None),
                         stdout=str(stdout), stderr=str(stderr), **counts))
    return rows


def run_scope(root, directory, round_number, scope, names, threads, standard_names=None):
    command = ['cargo', 'test', '--offline', '--workspace', '--no-fail-fast']
    env = os.environ.copy()
    env.pop('NECO_RS_TEST_CUDA', None)
    # Detail instrumentation is intentionally excluded from budget measurements.
    env.pop('NECO_RS_TEST_TIMINGS', None)
    if scope == 'cuda':
        env['NECO_RS_TEST_CUDA'] = '1'
        command = []  # Exact per-target commands are recorded below.
    log = directory / f'{round_number}-{scope}.log'
    started = datetime.now(timezone.utc).isoformat()
    start = time.perf_counter()
    target_rows = []
    if scope == 'cuda':
        target_rows = run_cuda(root, directory, round_number, names, threads, env)
        log.write_text(''.join(Path(row['stdout']).read_text() for row in target_rows))
        exit_code = 0 if all(row['exit_code'] == 0 for row in target_rows) else 1
    else:
        exit_code = run_child(command, root, env, log,
                              directory / f'{round_number}-{scope}.stderr.log')
    seconds = time.perf_counter() - start
    counts = summarize(log.read_text())
    selection_complete = scope != 'cuda' or (bool(target_rows) and all(
        row['selection_complete'] for row in target_rows))
    verified, standard_groups = (standard_results(log.read_text(), standard_names)
        if scope == 'standard' and standard_names is not None else (False, []))
    if scope == 'standard' and standard_names is not None:
        selection_complete = verified
    row = dict(round=round_number, scope=scope, started_at=started,
               inventory_verified=verified, standard_results=standard_groups,
               seconds=round(seconds, 3), exit_code=exit_code, selection_complete=selection_complete,
               target_results=target_rows,
               within_budget=(seconds <= BUDGET[scope] if scope in BUDGET else None), command=command, log=str(log), **counts)
    print(json.dumps(row), flush=True)
    return row


def main():
    runner_start = time.perf_counter()
    runner_started_at = datetime.now(timezone.utc).isoformat()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--scope', choices=['standard', 'cuda', 'all'], default='all')
    parser.add_argument('--repeat', type=int, choices=[1, 2], default=1,
                        help='repetitions per condition (maximum two)')
    parser.add_argument('--cuda-threads', type=positive_int, default=4,
                        help='positive per-binary test limit; binaries run sequentially (default: 4)')
    parser.add_argument('--output-dir', type=Path)
    parser.add_argument('--budget-snapshot', type=Path)
    parser.add_argument('--verification-target', help='exact acquired Patch Set identity from verification lane')
    parser.add_argument('--workload-evidence', type=Path,
                        help='version 1 completed load observation, read after functional checks; absent means unknown')
    parser.add_argument('--cache', choices=['warm', 'cold'], default='warm')
    args = parser.parse_args()
    directory = args.output_dir or Path(tempfile.mkdtemp(prefix='felis-full-test-'))
    directory.mkdir(parents=True, exist_ok=True)
    if any(directory.iterdir()):
        parser.error('--output-dir must be empty to preserve earlier measurements')
    global BUDGET
    budget_snapshot = None
    BUDGET = {}
    if args.budget_snapshot:
        from full_test_budget import load, number, policy
        budget_snapshot = load(args.budget_snapshot)
        if budget_snapshot['version'] != 1 or budget_snapshot['policy'] != policy() or not budget_snapshot['epoch']:
            raise ValueError('invalid budget snapshot')
        BUDGET = {name: number(value) for name, value in budget_snapshot['budgets'].items()}
    names = []
    standard_names = None
    source = None
    report = dict(verification_target=args.verification_target,
                  workload=dict(version=1, classification='unknown', reason='No completed load observation supplied'),
                  report_id=str(uuid.uuid4()), boundary_version=4, cache=args.cache,
                  started_at=runner_started_at, standard_inventory=None,
                  budget_snapshot=budget_snapshot, environment=None, source_sha256=None,
                  checkpoint=None, cuda_tests=[], cuda_threads=args.cuda_threads,
                  cuda_binary_workers=1, cuda_preparation_seconds=0,
                  prepared_model_inputs=None, budgets=BUDGET, inputs_unchanged=None,
                  input_checks=[], scopes_started=[], rows=[])
    report_path = directory / 'report.json'
    scopes = ['standard', 'cuda'] if args.scope == 'all' else [args.scope]
    required = ['source']
    baselines = {}

    def aggregate_inputs():
        checks = report['input_checks']
        if any(check['status'] == 'changed' for check in checks):
            report['inputs_unchanged'] = False
        elif (report['scopes_started'] and all(name in baselines for name in required)
              and all(any(check['input'] == name for check in checks) for name in required)
              and all(check['status'] == 'unchanged' for check in checks)):
            report['inputs_unchanged'] = True
        else:
            report['inputs_unchanged'] = None

    def check_inputs(name, reader, before, round_number=None):
        check = dict(input=name, round=round_number, before=before, after=None,
                     status='unavailable', error=None)
        try:
            check['after'] = reader(ROOT)
            check['status'] = 'unchanged' if check['after'] == before else 'changed'
        except (Exception, KeyboardInterrupt) as error:
            check['error'] = f'{type(error).__name__}: {error}'
        report['input_checks'].append(check)
        aggregate_inputs()

    stop = Event()
    sampler = None
    failed = False
    try:
        source = fingerprint(ROOT)
        baselines['source'] = source
        report['source_sha256'] = source
        if args.scope != 'standard':
            names, preparation_seconds = cuda_inventory(ROOT, directory)
            report.update(cuda_tests=names, cuda_preparation_seconds=preparation_seconds)
        environment = dict(platform=platform.platform(), logical_cpus=os.cpu_count(),
                           cpu=next((line.split(':', 1)[1].strip() for line in Path('/proc/cpuinfo').read_text().splitlines()
                                     if line.startswith('model name')), platform.machine()),
                           gpu=gpu_identity(),
                           profile=tomllib.loads((ROOT / 'Cargo.toml').read_text()).get('profile', {}),
                           rustc=subprocess.check_output(['rustc', '--version'], text=True).strip(),
                           cargo=subprocess.check_output(['cargo', '--version'], text=True).strip(),
                           overrides={name: os.environ[name] for name in (
                               'CARGO_TARGET_DIR', 'RUST_TEST_THREADS', 'NECO_RS_TEST_QEMU',
                               'CUDA_VISIBLE_DEVICES', 'NECO_RS_AUDIT_TIMEOUT_SECONDS',
                               'PYTHONDONTWRITEBYTECODE', 'CARGO_BUILD_JOBS') if name in os.environ})
        report['environment'] = environment
        sampler = Thread(target=sample_resources, args=(directory / 'resource-samples.jsonl', stop),
                         daemon=True)
        sampler.start()
        for number in range(1, args.repeat + 1):
            for scope in scopes:
                report['scopes_started'].append(dict(round=number, scope=scope))
                if scope == 'standard':
                    row = run_scope(ROOT, directory, number, scope, names, args.cuda_threads, standard_names)
                else:
                    row = run_scope(ROOT, directory, number, scope, names, args.cuda_threads)
                report['rows'].append(row)
                if scope == 'standard':
                    # List AFTER Cargo execution so a cold compile stays in the
                    # standard budget interval. Listing itself is runner overhead.
                    if standard_names is None:
                        standard_names = standard_inventory(ROOT, directory)
                        report['standard_inventory'] = standard_names
                    complete, groups = standard_results(Path(row['log']).read_text(), standard_names)
                    row.update(selection_complete=complete, inventory_verified=complete, standard_results=groups)
                report_path.write_text(json.dumps(report, indent=2) + '\n')
                if row['exit_code'] or not row['all_ok'] or not row['selection_complete']:
                    failed = True
                    break
            check_inputs('source', fingerprint, source, round_number=number)
            if failed or any(c['status'] != 'unchanged' for c in report['input_checks']):
                failed = True
                break
    except BaseException as error:
        report['measurement_error'] = f'{type(error).__name__}: {error}'
        raise
    finally:
        stop.set()
        if sampler is not None and sampler.ident is not None:
            sampler.join()
        # Check even after a failed/incomplete scope or interruption. Do not
        # replace the original exception or test failure with a cleanup error.
        if report['scopes_started']:
            if not any(c['input'] == 'source' and c['round'] == number
                       for c in report['input_checks']):
                check_inputs('source', fingerprint, source, round_number=number)
        for name in required:
            if not any(c['input'] == name for c in report['input_checks']):
                report['input_checks'].append(dict(input=name, round=None,
                    before=baselines.get(name), after=None, status='unavailable',
                    error='No scope started' if not report['scopes_started'] else 'Initial fingerprint unavailable'))
        aggregate_inputs()
        report['runner_wall_seconds'] = round(time.perf_counter() - runner_start, 3)
        report_path.write_text(json.dumps(report, indent=2) + '\n')
    if failed or report['inputs_unchanged'] is not True:
        return 1
    stats = {}
    for scope in scopes:
        values = [row['seconds'] for row in report['rows'] if row['scope'] == scope]
        stats[scope] = dict(values=values, median=statistics.median(values), minimum=min(values), maximum=max(values))
    if args.scope == 'all':
        values = [sum(row['seconds'] for row in report['rows'] if row['round'] == number)
                  for number in range(1, args.repeat + 1)]
        stats['total'] = dict(values=values, median=statistics.median(values), minimum=min(values), maximum=max(values))
    for scope, values in stats.items():
        values['within_budget'] = ([value <= BUDGET[scope] for value in values['values']]
                                   if scope in BUDGET else None)
    report['statistics'] = stats
    report['finished_at'] = datetime.now(timezone.utc).isoformat()
    report['runner_wall_seconds'] = round(time.perf_counter() - runner_start, 3)
    if args.workload_evidence:
        # Preserve successful functional checks even if external load evidence
        # is malformed; the raw unknown-load report remains budget-ineligible.
        report_path.write_text(json.dumps(report, indent=2) + '\n')
        from full_test_budget import load
        from workload_conditions import capture, comparison
        report['workload'] = capture(load(args.workload_evidence), report['started_at'], report['finished_at'])
        comparison(report)
    if budget_snapshot:
        from full_test_budget import condition
        measured, expected = condition(report), budget_snapshot['condition']
        if {k:v for k,v in measured.items() if k != 'workload'} != {k:v for k,v in expected.items() if k != 'workload'}:
            raise ValueError('budget snapshot conditions differ from measurement')
        comparable = measured == expected and report['workload']['classification'] != 'unknown'
        report['budget_comparison'] = 'eligible' if comparable else 'deferred: workload conditions differ or unknown'
        if not comparable:
            for values in stats.values():
                values['within_budget'] = None
        report['runner_within_budget'] = (report['runner_wall_seconds'] <= BUDGET['runner']
            if comparable and args.scope == 'all' and args.repeat == 1 and 'runner' in BUDGET else None)
    report_path.write_text(json.dumps(report, indent=2) + '\n')
    print(json.dumps(stats, indent=2))
    print(f'Report: {report_path}')
    # Wall-time overruns are maintenance findings, never functional test failures.
    return 0


def interrupted(signum, frame):
    raise KeyboardInterrupt(f'interrupted by signal {signum}')


if __name__ == '__main__':
    signal.signal(signal.SIGTERM, interrupted)
    try:
        sys.exit(main())
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        print(f'Measurement failed: {error}', file=sys.stderr)
        sys.exit(1)
