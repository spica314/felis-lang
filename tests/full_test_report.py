"""Read and validate completed measurement reports without timing policy or state."""
from collections import Counter
from decimal import Decimal
import hashlib
import json
import math
from pathlib import Path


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


def number(value):
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value < 0:
        raise ValueError(f'invalid duration: {value!r}')
    return value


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

