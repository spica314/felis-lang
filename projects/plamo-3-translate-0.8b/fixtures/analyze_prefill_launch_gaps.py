"""Attribute single-stream prefill gaps using an exported Nsight Systems SQLite trace."""

import argparse
from collections import defaultdict
import json
from pathlib import Path
import sqlite3


def analyze(path):
    with sqlite3.connect(path.resolve().as_uri() + "?mode=ro", uri=True) as db:
        kernels = list(db.execute("""
            SELECT k.start, k.end, k.globalPid, k.contextId, k.streamId,
                   k.correlationId, s.value
            FROM CUPTI_ACTIVITY_KIND_KERNEL k JOIN StringIds s ON s.id = k.shortName
            ORDER BY k.start
        """))
        launches = {}
        for start, end, tid, correlation in db.execute("""
            SELECT r.start, r.end, r.globalTid, r.correlationId
            FROM CUPTI_ACTIVITY_KIND_RUNTIME r JOIN StringIds s ON s.id = r.nameId
            WHERE s.value = 'cuLaunchKernel' AND r.returnValue = 0
        """):
            # Nsight serializes the thread ID in the low 24 bits.
            key = (tid >> 24, correlation)
            if key in launches:
                raise ValueError(f"duplicate launch correlation {key}")
            launches[key] = start, end

    first = next(i for i, row in enumerate(kernels) if row[-1] in ("copy_row", "embed_prefix"))
    stop = next(i for i in range(first, len(kernels)) if kernels[i][-1] == "select_finish")
    phase = kernels[first:stop + 1]
    if len({row[2:5] for row in phase}) != 1:
        raise ValueError("prefill must run on one process, context and stream")

    by_pair = defaultdict(lambda: [0, 0, 0, 0])
    # Require an API match even for the first kernel, which has no preceding gap.
    for start, _, pid, _, _, correlation, _ in phase:
        api_start, api_end = launches[(pid >> 24, correlation)]
        if api_start > start or api_end < api_start:
            raise ValueError(f"invalid launch timestamps for correlation {correlation}")

    for prev, row in zip(phase, phase[1:]):
        prev_end = prev[1]
        start, _, pid, _, _, correlation, name = row
        if prev_end > start:
            raise ValueError("prefill kernels overlap")
        api_start, api_end = launches[(pid >> 24, correlation)]
        entry = max(prev_end, api_start)
        exit_time = min(start, max(prev_end, api_end))
        values = by_pair[(prev[-1], name)]
        values[0] += 1
        values[1] += entry - prev_end
        values[2] += exit_time - entry
        values[3] += start - exit_time

    def describe(values):
        count, before, inside, after = values
        return dict(count=count, gap_ms=(before + inside + after) / 1e6,
                    before_api_ms=before / 1e6, inside_api_ms=inside / 1e6,
                    after_api_ms=after / 1e6)

    busy = sum(end - start for start, end, *_ in phase)
    span = phase[-1][1] - phase[0][0]
    totals = [sum(bucket) for bucket in zip(*by_pair.values())]
    if sum(totals[1:]) != span - busy or totals[0] != len(phase) - 1:
        raise ValueError("kernel and API intervals do not reconcile")
    pairs = sorted(by_pair.items(), key=lambda entry: sum(entry[1][1:]), reverse=True)
    return dict(launches=len(phase), gpu_span_ms=span / 1e6, gpu_busy_ms=busy / 1e6,
                total=describe(totals),
                pairs=[dict(previous=a, next=b, **describe(values)) for (a, b), values in pairs])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sqlite", type=Path)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    result = json.dumps(analyze(args.sqlite), indent=2) + "\n"
    if args.report is None:
        print(result, end="")
    else:
        args.report.write_text(result)


if __name__ == "__main__":
    main()
