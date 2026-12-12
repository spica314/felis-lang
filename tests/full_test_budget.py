#!/usr/bin/env python3
"""Evaluate successful timing reports; keep durable, independent budget series."""
import argparse
from collections import Counter
from contextlib import contextmanager
from datetime import datetime, timedelta, timezone
from decimal import Decimal, ROUND_CEILING
import fcntl
import hashlib
import json
import math
import os
from pathlib import Path
import tempfile

POLICY_PATH = Path(__file__).with_name('full_test_budget_policy.json')
SERIES = ('standard', 'cuda', 'total', 'runner')


def load(path):
    def unique(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError(f'duplicate JSON key: {key}')
            result[key] = value
        return result
    return json.loads(Path(path).read_text(), object_pairs_hook=unique,
                      parse_constant=lambda value: (_ for _ in ()).throw(ValueError(value)))


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'),
                                     allow_nan=False).encode()).hexdigest()


def timestamp(value):
    date = datetime.fromisoformat(value)
    if date.tzinfo is None or date.utcoffset() != timedelta(0):
        raise ValueError('timestamps must include UTC offset')
    return date


def now_utc(value=None):
    return timestamp(value) if value else datetime.now(timezone.utc)


def number(value):
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value < 0:
        raise ValueError(f'invalid duration: {value!r}')
    return value


def policy():
    value = load(POLICY_PATH)
    if value['version'] != 1:
        raise ValueError('unknown budget policy')
    return value


def ceil_scale(value, coefficients):
    return int((Decimal(str(value)) * Decimal(coefficients[0]) +
                Decimal(coefficients[1])).to_integral_value(rounding=ROUND_CEILING))


def median(values):
    # Report times are decimal seconds. Keep sums/medians exact until the JSON
    # boundary, avoiding a spurious one-second ceil at an integer boundary.
    ordered = sorted(Decimal(str(number(value))) for value in values)
    middle = len(ordered) // 2
    return float(ordered[middle] if len(ordered) % 2 else
                 (ordered[middle - 1] + ordered[middle]) / Decimal(2))


def limits(a, r):
    p = policy()
    b = min(ceil_scale(r, p['budget_recent']), ceil_scale(a, p['budget_fixed']))
    return dict(A=a, R=r, B=b, recent=min(b, ceil_scale(r, p['recent_limit'])),
                cumulative=ceil_scale(a, p['fixed_limit']))


def atomic_write(path, data):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, temporary = tempfile.mkstemp(prefix='.' + path.name, dir=path.parent)
    try:
        with os.fdopen(fd, 'w') as stream:
            json.dump(data, stream, ensure_ascii=False, indent=2, allow_nan=False)
            stream.write('\n')
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary, path)
        directory = os.open(path.parent, os.O_RDONLY | os.O_DIRECTORY)
        try:
            os.fsync(directory)
        finally:
            os.close(directory)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


@contextmanager
def transaction(path, now):
    """One locked, fsynced JSON transaction contains state AND its evidence."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.with_suffix(path.suffix + '.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        state = load(path) if path.exists() else dict(version=1, tasks={}, epochs={}, reports={})
        validate_state(state, now)
        before = digest(state)
        yield state
        validate_state(state, now)
        if digest(state) != before or not path.exists():
            state['updated_at'] = now.isoformat()
            atomic_write(path, state)


def validate_state(state, now):
    if state['version'] != 1 or not all(isinstance(state[k], dict) for k in ('tasks', 'epochs', 'reports')):
        raise ValueError('invalid state schema')
    if 'updated_at' in state and timestamp(state['updated_at']) > now:
        raise ValueError('state is from the future')
    for at in state['tasks'].values():
        if timestamp(at) > now:
            raise ValueError('task is from the future')
    for evidence in state['reports'].values():
        if evidence['digest'] != digest(evidence['report']):
            raise ValueError('stored report digest mismatch')
    for epoch_id, epoch in state['epochs'].items():
        if epoch_id != digest(epoch['condition']) or not isinstance(epoch['records'], list):
            raise ValueError('invalid epoch identity/records')
        for record in epoch['records']:
            if timestamp(record['at']) > now or any(r not in state['reports'] for r in record['reports']):
                raise ValueError('missing report evidence or future review')
        if not isinstance(epoch['condition'], dict) or not isinstance(epoch['series'], dict):
            raise ValueError('invalid epoch')
        for row in epoch['series'].values():
            number(row['A'])
            number(row['R'])
            if not row['window'] or len(row['window']) > policy()['window']:
                raise ValueError('invalid recent window')
            for value in row['window']:
                number(value)
            if (timestamp(row['reviewed_at']) > now or type(row['task_count']) is not int or
                    not 0 <= row['task_count'] <= len(state['tasks'])):
                raise ValueError('invalid review clock/count')
            if row['B'] != limits(row['A'], row['R'])['B']:
                raise ValueError('budget differs from policy')


def due_series(state, epoch_id, now):
    epoch = state['epochs'].get(epoch_id, {})
    result = {}
    p = policy()
    for name in SERIES:
        row = epoch.get('series', {}).get(name)
        result[name] = row is None or (len(state['tasks']) - row['task_count'] >= p['task_interval'] or
            (now - timestamp(row['reviewed_at'])).total_seconds() >= p['seconds_interval'])
    return result


def check_due(state, now):
    if not state['epochs']:
        return {'uninitialized': {name: True for name in SERIES}}
    return {key: due_series(state, key, now) for key in state['epochs'] if not state['epochs'][key].get('retired', False)}


def record_task(state, task_id, now):
    if not task_id.strip():
        raise ValueError('empty task ID')
    state['tasks'].setdefault(task_id, now.isoformat())


def validate_results(row):
    if row['exit_code'] != 0 or row['all_ok'] is not True or row['failed'] != 0 or row['selection_complete'] is not True:
        raise ValueError('failed or incomplete test scope')
    number(row['seconds'])
    if any(type(row[name]) is not int or row[name] < 0 for name in ('passed', 'failed', 'ignored')):
        raise ValueError('invalid test counts')
    if row['passed'] <= 0:
        raise ValueError('empty scope')
    if row['scope'] == 'cuda':
        targets = row['target_results']
        if not targets:
            raise ValueError('missing CUDA inventory')
        seen = set()
        for target in targets:
            if any(type(target[name]) is not int or target[name] < 0 for name in ('passed', 'failed', 'ignored')):
                raise ValueError('invalid target counts')
            identity = (target['package'], target['target'], tuple(target['target_kind']))
            if identity in seen:
                raise ValueError('duplicate target')
            seen.add(identity)
            names = target['names']
            results = target['results']
            if len(names) != len(set(names)) or Counter(names) != Counter(n for n, _ in results):
                raise ValueError('missing/duplicate CUDA test')
            if (any(status != 'ok' for _, status in results) or target['exit_code'] != 0 or
                    target['selection_complete'] is not True or target['failed'] != 0 or
                    target['ignored'] != 0 or target['passed'] != len(names) or target.get('all_ok', True) is not True):
                raise ValueError('failed/skipped CUDA test')
        if sum(t['passed'] for t in targets) != row['passed'] or row['ignored'] != 0:
            raise ValueError('inconsistent CUDA count')


def report_values(report):
    """Old reports remain readable; missing exact standard inventory is deferred."""
    if report['inputs_unchanged'] is not True or not report.get('statistics'):
        raise ValueError('unfinalized report or unstable inputs')
    if not report['source_sha256'] or not report['environment']:
        raise ValueError('missing input/environment identity')
    values = {}
    rounds = {}
    for row in report['rows']:
        validate_results(row)
        if row['scope'] == 'standard' and row.get('inventory_verified') is True:
            from full_test_duration import standard_results
            inventory = report.get('standard_inventory')
            if not inventory or len(row['standard_results']) != len(inventory):
                raise ValueError('missing standard target inventory')
            # Revalidate stored raw result rows, including ignored identities.
            reconstructed = ''
            for group in row['standard_results']:
                for name, status in group['results']:
                    reconstructed += f'test {name} ... {status}\n'
                status, passed, failed, ignored = group['summary']
                if status != 'ok':
                    raise ValueError('failed standard target summary')
                reconstructed += f'test result: {status}. {passed} passed; {failed} failed; {ignored} ignored;\n'
            complete, _ = standard_results(reconstructed, inventory)
            if row.get('targets', len(inventory)) != len(inventory):
                raise ValueError('inconsistent standard target count')
            if not complete or sum(len(t['names']) for t in inventory) != row['passed'] + row['ignored']:
                raise ValueError('inconsistent standard results/coverage')
        if row['scope'] == 'cuda':
            expected = report.get('cuda_tests')
            if not expected:
                raise ValueError('missing compiled CUDA inventory')
            def identity(target):
                return (target['package'], target['target'], tuple(target['target_kind']))
            declared = {identity(target): Counter(target['names']) for target in expected}
            actual = {identity(target): Counter(target['names']) for target in row['target_results']}
            if (len(declared) != len(expected) or declared != actual or
                    any(len(target['names']) != len(set(target['names'])) for target in expected)):
                raise ValueError('CUDA results differ from compiled inventory')
        if type(row['round']) is not int or row['round'] <= 0:
            raise ValueError('invalid round number')
        key = (row['round'], row['scope'])
        if key in rounds or row['scope'] not in ('standard', 'cuda'):
            raise ValueError('duplicate/unknown scope')
        rounds[key] = row
    for name in ('standard', 'cuda'):
        rows = [r for (_, s), r in sorted(rounds.items()) if s == name]
        if rows:
            if len(rows) > 2 or [r['round'] for r in rows] != list(range(1, len(rows) + 1)):
                raise ValueError('invalid round inventory')
            if name != 'standard' or all(r.get('inventory_verified') is True for r in rows):
                values[name] = [r['seconds'] for r in rows]
    if 'standard' in values and 'cuda' in values:
        if len(values['standard']) != len(values['cuda']):
            raise ValueError('unpaired full-suite rounds')
        values['total'] = [float(Decimal(str(a)) + Decimal(str(b)))
                           for a, b in zip(values['standard'], values['cuda'])]
    # Preserve the complete runner boundary. Legacy multi-round reports cannot
    # provide separate, comparable per-invocation wall samples.
    if len({r for r, _ in rounds}) == 1 and 'total' in values:
        values['runner'] = [number(report['runner_wall_seconds'])]
    if not values:
        raise ValueError('legacy standard report lacks exact inventory; remeasure')
    return values


def condition(report):
    env = report['environment']
    required = ('platform', 'rustc', 'cargo')
    if any(not env.get(name) for name in required):
        raise ValueError('incomplete environment')
    scopes = sorted({r['scope'] for r in report['rows']})
    # Source/inventory/model hashes are evidence, never epoch reset keys.
    result = dict(platform=env['platform'], cpu=env.get('cpu', 'legacy-unspecified'),
                gpu=env.get('gpu', 'legacy-unspecified'),
                rustc=env['rustc'], cargo=env['cargo'], profile=env.get('profile', 'test-opt2'),
                cuda_threads=report['cuda_threads'],
                boundary=report.get('boundary_version', 'legacy-1'), cache=report.get('cache', 'warm'),
                overrides={k: v for k, v in env.get('overrides', {}).items()
                    if k not in ('CARGO_TARGET_DIR', 'PYTHONDONTWRITEBYTECODE')})

    if 'workload' in report:
        from workload_conditions import comparison
        result['workload'] = comparison(report)
    # Historical conditions remain byte-for-byte unchanged, never relabeled isolated.
    return result


def review(state, reports, now, migration_reason=None):
    if not 1 <= len(reports) <= 2:
        raise ValueError('one or two reports required')
    for report in reports:
        if 'workload' in report:
            from workload_conditions import comparison
            if comparison(report)['classification'] == 'unknown':
                raise ValueError('unknown workload: retain raw functional report; budget review deferred')
            if timestamp(report['workload']['observed_end']) > now:
                raise ValueError('workload observation is from the future')
    # Attached load observations describe the SAME physical measurement. A new
    # annotation UUID must never create another sample/window update.
    parents = set()
    for report in reports:
        parent = report.get('workload_parent')
        if parent is None:
            continue
        if (not isinstance(parent, dict) or set(parent) != {'report_id', 'sha256'} or
                not isinstance(parent['report_id'], str) or not isinstance(parent['sha256'], str) or
                len(parent['sha256']) != 64):
            raise ValueError('invalid workload measurement lineage')
        identity = (parent['report_id'], parent['sha256'])
        if identity in parents or any(r is not report and
                (r.get('report_id'), digest(r)) == identity for r in reports):
            raise ValueError('duplicate physical measurement in review')
        parents.add(identity)
        for key, saved in state['reports'].items():
            if key == report.get('report_id') and saved['digest'] == digest(report):
                continue  # existing exact report follows ordinary idempotence
            previous = saved['report'].get('workload_parent')
            if (key, saved['digest']) == identity or previous == parent:
                raise ValueError('physical measurement already imported; reconcile existing report')
    evidence = []
    merged = {}
    key = condition(reports[0])
    for report in reports:
        if condition(report) != key:
            raise ValueError('reports have different comparison conditions')
        for field in ('started_at', 'finished_at'):
            if field in report and timestamp(report[field]) > now:
                raise ValueError('report is from the future')
        values = report_values(report)
        identity = report.get('report_id', digest(report))
        sha = digest(report)
        # ID and digest both participate in idempotence.
        if identity not in state['reports']:
            identity = next((k for k, v in state['reports'].items() if v['digest'] == sha), identity)
        if identity in state['reports']:
            if state['reports'][identity]['digest'] != sha:
                raise ValueError('same report ID has different contents')
            evidence.append((identity, sha, report, values, True))
        else:
            evidence.append((identity, sha, report, values, False))
        for name, samples in values.items():
            merged.setdefault(name, []).extend(samples)
    if len({identity for identity, *_ in evidence}) != len(evidence):
        raise ValueError('duplicate report in review')
    if all(e[-1] for e in evidence):
        return dict(status='unchanged', epoch=digest(key), results={})
    pending = None
    if any(e[-1] for e in evidence):
        prior = state['epochs'].get(digest(key), {}).get('records', [])
        imported = [e[0] for e in evidence if e[-1]]
        if (len(imported) != 1 or not prior or set(prior[-1]['reports']) != set(imported) or
                'before_series' not in prior[-1] or not any(
                    r['status'] == 'candidate' for r in prior[-1]['results'].values())):
            raise ValueError('only the latest pending candidate review may be completed')
        pending = prior[-1]
    if any(len(v) > 2 for v in merged.values()):
        raise ValueError('at most two measurements per condition')
    # Both baseline samples must come from identical fixed source/input/coverage.
    def inputs(r):
        return (r['source_sha256'], r.get('checkpoint'), r.get('prepared_model_inputs'),
                r.get('standard_inventory'), r.get('cuda_tests'))
    if len(reports) == 2 and inputs(reports[0]) != inputs(reports[1]):
        raise ValueError('source/input/inventory changed between measurements')
    epoch_id = digest(key)
    if epoch_id not in state['epochs'] and state['epochs'] and not migration_reason:
        raise ValueError('new environment needs an explicit migration reason; old findings remain')
    epoch = state['epochs'].setdefault(epoch_id, dict(condition=key, series={}, records=[],
        migration_reason=migration_reason, comparison='new environment; previous findings retained'))
    if pending is not None:
        # Confirmation completes the same review. Rewind every series, including
        # those below threshold in the first report, then apply the two-sample
        # representative exactly once. Preserve the preliminary history below.
        epoch['series'] = json.loads(json.dumps(pending['before_series']))
    before_series = json.loads(json.dumps(epoch['series']))
    results = {}
    for name, samples in merged.items():
        row = epoch['series'].get(name)
        representative = median(samples)
        if row is None:
            a = representative
            row = dict(A=a, R=a, B=limits(a, a)['B'], window=[a],
                       provisional=len(samples) == 1, initial_samples=samples[:],
                       initial_inputs=digest(inputs(reports[0])), noise_streak=0)
            epoch['series'][name] = row
            outcome = dict(status='provisional' if row['provisional'] else 'initialized')
        elif row['provisional']:
            if row['initial_inputs'] != digest(inputs(reports[0])):
                # Preserve the unfinished baseline and its review clock. A valid
                # measurement on changed inputs is evidence, not corruption.
                results[name] = dict(status='incomparable',
                    reason='provisional baseline has different fixed inputs',
                    baseline_inputs=row['initial_inputs'],
                    measured_inputs=digest(inputs(reports[0])),
                    samples=samples, representative=representative,
                    current=limits(row['A'], row['R']), provisional=True)
                continue
            initial = row['initial_samples'] + samples
            if len(initial) > 2:
                raise ValueError('provisional baseline needs only its remaining sample')
            a = median(initial)
            row.update(A=a, R=a, B=limits(a, a)['B'], window=[a],
                       initial_samples=initial, provisional=len(initial) < 2, noise_streak=0)
            outcome = dict(status='provisional' if row['provisional'] else 'initialized')
        else:
            old = limits(row['A'], row['R'])
            exceeded = {k: [v > old[k] for v in samples] for k in ('recent', 'cumulative')}
            candidate = any(any(v) for v in exceeded.values())
            confirmed = len(samples) == 2 and any(all(v) for v in exceeded.values())
            if confirmed:
                outcome = dict(status='confirmed', draft_required=True)
                row['noise_streak'] = 0
            elif candidate:
                noise = len(samples) == 2
                row['noise_streak'] = row['noise_streak'] + 1 if noise else 0
                outcome = dict(status='variation' if noise else 'candidate',
                               draft_required=row['noise_streak'] >= 3,
                               pending_confirmation=not noise)
            else:
                row['noise_streak'] = 0
                row['window'] = (row['window'] + [representative])[-policy()['window']:]
                row['R'] = median(row['window'])
                row['B'] = limits(row['A'], row['R'])['B']
                outcome = dict(status='accepted')
            outcome['previous'] = old
            outcome['exceeded'] = exceeded
        row['reviewed_at'] = now.isoformat()
        row['task_count'] = len(state['tasks'])
        row['finding'] = outcome
        results[name] = dict(**outcome, samples=samples, representative=representative,
                             current=limits(row['A'], row['R']), provisional=row['provisional'])
    for identity, sha, report, _, _ in evidence:
        # Embed the immutable report, not a /tmp path. Original budgets are history.
        state['reports'][identity] = dict(digest=sha, report=report)
    record = dict(at=now.isoformat(), reports=[e[0] for e in evidence], results=results, before_series=before_series,
                  missing_series=[s for s in SERIES if s not in merged], policy=policy())
    if pending is not None:
        pending['superseded_by'] = record['reports']
        record['completes_review_at'] = pending['at']
    epoch['records'].append(record)
    return dict(status='reviewed', epoch=epoch_id, **record)


def snapshot(state, epoch_id):
    epoch = state['epochs'][epoch_id]
    return dict(version=1, epoch=epoch_id, policy=policy(), condition=epoch['condition'],
                budgets={k: r['B'] for k, r in epoch['series'].items()})


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--state', type=Path, required=True)
    parser.add_argument('--now', help='UTC clock injection for reproducible checks')
    commands = parser.add_subparsers(dest='command', required=True)
    commands.add_parser('check-due')
    task = commands.add_parser('record-task')
    task.add_argument('--id', required=True)
    rev = commands.add_parser('review')
    rev.add_argument('--report', action='append', type=Path, required=True)
    rev.add_argument('--migration-reason')
    snap = commands.add_parser('snapshot')
    snap.add_argument('--epoch', required=True)
    args = parser.parse_args()
    now = now_utc(args.now)
    with transaction(args.state, now) as state:
        if args.command == 'check-due':
            result = dict(due=check_due(state, now))
        elif args.command == 'record-task':
            record_task(state, args.id, now)
            result = dict(completed_tasks=len(state['tasks']))
        elif args.command == 'snapshot':
            result = snapshot(state, args.epoch)
        else:
            result = review(state, [load(p) for p in args.report], now, args.migration_reason)
    print(json.dumps(result, ensure_ascii=False, allow_nan=False))


if __name__ == '__main__':
    try:
        main()
    except (ValueError, KeyError, TypeError, OSError) as error:
        raise SystemExit(f'Budget input/state error: {error}')
