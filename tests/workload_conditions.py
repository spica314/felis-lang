"""Versioned load evidence, independent of functional test success.

No declaration proves absence of unrelated host load. Isolated evidence requires
an explicit manager control and samples; comparisons remain conditional.
"""
from datetime import datetime, timedelta, timezone
import hashlib
from pathlib import Path


def utc(value):
    t = datetime.fromisoformat(value)
    if t.utcoffset() != timedelta(0):
        raise ValueError('workload timestamps must be UTC')
    return t


def validate(value, started=None, finished=None):
    if not isinstance(value, dict) or type(value.get('version')) is not int or value['version'] != 1:
        raise ValueError('unsupported workload schema')
    kind = value.get('classification')
    if kind not in ('isolated', 'concurrent-main-local', 'unknown'):
        raise ValueError('invalid workload classification')
    if kind == 'unknown':
        if not isinstance(value.get('reason'), str) or not value['reason'].strip():
            raise ValueError('unknown workload needs reason')
        return value
    for name in ('profile', 'manager_control', 'target', 'source_sha256', 'sample_sha256', 'sample_path'):
        if not isinstance(value.get(name), str) or not value[name].strip():
            raise ValueError('missing workload identity: ' + name)
    if len(value['sample_sha256']) != 64 or any(c not in '0123456789abcdef' for c in value['sample_sha256']):
        raise ValueError('invalid sample hash')
    a, b = utc(value['observed_start']), utc(value['observed_end'])
    if b < a or (started and a > utc(started)) or (finished and b < utc(finished)):
        raise ValueError('load observation does not cover runner interval')
    if type(value.get('intervals')) is not list:
        raise ValueError('command intervals required')
    overlaps = False
    for row in value['intervals']:
        for name in ('task', 'command', 'owner', 'target'):
            if not isinstance(row.get(name), str) or not row[name]:
                raise ValueError('incomplete concurrent command identity')
        x, y = utc(row['start']), utc(row['end'])
        if y < x or x < a or y > b:
            raise ValueError('invalid command interval')
        jobs = row.get('cargo_jobs')
        if jobs != 'unknown' and (type(jobs) is not int or jobs <= 0):
            raise ValueError('invalid Cargo jobs')
        if row.get('role') != 'main' or row.get('uses_gpu') is not False:
            raise ValueError('only CPU main local concurrency is supported')
        overlaps |= (not started or y > utc(started)) and (not finished or x < utc(finished))
    if (kind == 'isolated' and overlaps) or (kind == 'concurrent-main-local' and not overlaps):
        raise ValueError('classification differs from overlapping command intervals')
    waits = value.get('resource_waits')
    if not isinstance(waits, list):
        raise ValueError('resource waits required (empty if none)')
    for row in waits:
        if not row.get('resource') or not row.get('owner') or utc(row['end']) < utc(row['start']):
            raise ValueError('invalid resource wait')
    return value


def capture(value, started, finished):
    """Check live sample bytes once; budget import uses immutable stored hashes."""
    validate(value, started, finished)
    if value['classification'] != 'unknown':
        if utc(value['observed_end']) > datetime.now(timezone.utc):
            raise ValueError('future load evidence')
        if hashlib.sha256(Path(value['sample_path']).read_bytes()).hexdigest() != value['sample_sha256']:
            raise ValueError('workload sample hash mismatch')
    return value


def comparison(report):
    value = validate(report['workload'], report.get('started_at'), report.get('finished_at'))
    if value['classification'] != 'unknown':
        if value['source_sha256'] != report['source_sha256'] or value['target'] != report.get('verification_target'):
            raise ValueError('workload source/fixed target differs from report')
    return dict(version=1, classification=value['classification'],
                profile=value.get('profile', 'unknown'))


def main():
    # Completed observations can be attached AFTER runner exit without requiring
    # a monitor to predict its final timestamp. Preserve the original report.
    import argparse
    import json
    import os
    import uuid
    from full_test_budget import load, digest, report_values
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--report', type=Path, required=True)
    p.add_argument('--evidence', type=Path, required=True)
    p.add_argument('--output', type=Path, required=True)
    a = p.parse_args()
    report = load(a.report)
    report_values(report)  # never finalize a failed/partial functional report
    evidence = capture(load(a.evidence), report['started_at'], report['finished_at'])
    comparison(dict(report, workload=evidence))
    report['workload_parent'] = dict(report_id=report['report_id'], sha256=digest(report))
    report['report_id'] = str(uuid.uuid4())
    report['workload'] = evidence
    # Annotations for the original load condition cannot be inherited.
    for row in report['statistics'].values():
        row['within_budget'] = None
    report['runner_within_budget'] = None
    report['budget_comparison'] = 'requires main evaluator review of attached load condition'
    body = json.dumps(report, indent=2, allow_nan=False) + '\n'
    with a.output.open('x') as f:
        f.write(body)
        f.flush()
        os.fsync(f.fileno())


if __name__ == '__main__':
    main()
