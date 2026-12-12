"""Validate a fixed PLaMo natural-phase Driver trace and sum host intervals."""
import argparse
from collections import Counter, defaultdict
import json
from pathlib import Path

PROJECTIONS = {
    ('split_qkv', 0, 0): ('split_qkv', 18),
    ('project', 1536, 2304): ('qkv', 576),
    ('project', 2048, 1536): ('attention_output', 384),
    ('project', 1536, 107520): ('head', 26880),
    ('bf16_mma_tiled_row', 1536, 12288): ('gate_up', 384),
    ('bf16_mma_tiled_row', 6144, 1536): ('down', 48),
    ('bf16_mma_split_k_tiled_row', 6144, 1536): ('down_split_k', 192),
    ('round_input', 1536, 0): ('gate_rounding', 12),
    ('round_input', 6144, 0): ('down_rounding', 48),
}
MODULE_OPS = {'module_load', 'function_lookup', 'module_unload'}
SYNC_OPS = {'observer_sync_before', 'observer_sync_after'}
TRACED_OPS = MODULE_OPS | SYNC_OPS | {
    'allocate', 'free', 'upload', 'download', 'launch', 'runtime_sync',
    'context_destroy', 'module_context_release',
}
PROJECTIONS_BY_NAME = {name for name, _ in PROJECTIONS.values()}
OTHER_DOWN = {'down': 'down_split_k', 'down_split_k': 'down'}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def kernel_group(event):
    kernel = event['kernel']
    key = (kernel, event['input'], event['output'])
    if key not in PROJECTIONS:
        require(kernel in ('plamo_kernel_norm', 'plamo_kernel_swiglu', 'slice', 'append',
                           'add', 'rotate', 'scores', 'softmax', 'softmax_parallel', 'context',
                           'rope_table'),
                f'unexpected projection or kernel: {key}')
        return kernel
    name, grid = PROJECTIONS[key]
    require(event['grid'] == [grid, 1, 1] and event['block'] == [128, 1, 1],
            f'unexpected {name} geometry')
    return name


def groups(events, mode, resident_norm=False, resident_project=False, resident_slice=False, split_qkv=False, resident_cache_ops=False):
    """Assign module and sync durations to the launch or copy that owns them."""
    lifetimes = {}
    launch_ids = []
    launch_groups = []
    counts = Counter()
    resident_groups = {
        name for name, enabled in (('plamo_kernel_norm', resident_norm),
                                   ('resident_project', resident_project),
                                   ('slice', resident_slice), ('split_qkv', split_qkv),
                                   ('rotate', resident_cache_ops), ('add', resident_cache_ops),
                                   ('append', resident_cache_ops)) if enabled
    }
    for event in events:
        operation = event['operation']
        require(operation in TRACED_OPS, f'unknown Driver trace operation: {operation}')
        counts[operation] += 1
        if operation == 'launch':
            lifetime = event['module_lifetime']
            group = kernel_group(event)
            name = ('resident_project' if resident_project and event['kernel'] == 'project'
                    else group)
            require(lifetime > 0, 'invalid module lifetime')
            if lifetime in lifetimes:
                require(name == lifetimes[lifetime] and name in resident_groups,
                    'unexpected module reuse')
            lifetimes[lifetime] = name
            launch_ids.append(lifetime)
            launch_groups.append(group)
    for name in resident_groups:
        require(list(lifetimes.values()).count(name) == 1, f'expected one {name} module')
    expected_lifetimes = list(range(1, len(lifetimes) + 1))
    required_ops = MODULE_OPS | {'launch'}
    if mode == 'sync':
        required_ops |= SYNC_OPS
    for op in required_ops:
        seen = [event['module_lifetime'] for event in events if event['operation'] == op]
        expected = expected_lifetimes if op in MODULE_OPS else launch_ids
        if op in MODULE_OPS and op != 'module_load':
            seen.sort()
        require(seen == expected, f'unmatched {op} lifetimes')
    if mode == 'api':
        require(not any(counts[op] for op in SYNC_OPS), 'extra synchronization in api mode')
    require(counts['context_destroy'] == 1 and counts['module_context_release'] == 0,
            'expected all modules explicitly unloaded before context destroy')
    require(counts['allocate'] == counts['free'], 'allocation/free count mismatch')

    prior_end = 0
    sync_group = None
    modules = {}
    launch_group_iterators = {op: iter(launch_groups) for op in SYNC_OPS | {'launch'}}
    for event in events:
        operation = event['operation']
        start, end = event['start_ns'], event['end_ns']
        require(event['status'] == 0 and 0 < start <= end and prior_end <= start,
                f'failed or overlapping Driver interval: {event}')
        prior_end = end
        name = None
        if operation in required_ops:
            lifetime = event['module_lifetime']
            name = lifetimes[lifetime]
            if operation == 'module_load':
                modules[lifetime] = False
            elif operation == 'function_lookup':
                require(modules.get(lifetime) is False, 'lookup outside a loaded module')
                modules[lifetime] = True
            else:
                require(modules.get(lifetime) is True, f'{operation} outside a looked-up module')
                if operation == 'module_unload':
                    del modules[lifetime]
                if operation in launch_group_iterators:
                    name = next(launch_group_iterators[operation])
        if operation in ('upload', 'download', 'launch'):
            require(sync_group is None, 'missing checked synchronization after launch or copy')
            sync_group = name or operation
        elif operation == 'runtime_sync':
            require(sync_group is not None, 'unexpected standalone runtime synchronization')
            name = sync_group
            sync_group = None
        elif operation not in SYNC_OPS:
            require(sync_group is None, 'another Driver operation preceded checked synchronization')
        yield event, name
    require(sync_group is None, 'missing final checked synchronization')
    require(not modules, 'unreleased module at trace end')


def summarize(trace, phase_report, down, resident_norm=False, resident_project=False, resident_slice=False, split_qkv=False, resident_cache_ops=False):
    report = json.loads(phase_report.read_text())
    require(report.get('natural_eos') and report.get('tensor_down'), 'expected natural Tensor down fixture')
    mode = report['driver_profile']['mode']
    require(mode in ('api', 'sync'), 'unknown driver profile mode')
    cases = {case['name']: case for case in report['cases']}
    intervals = report['profile_intervals']
    expected = [(case, phase, rep)
                for rep in range(report['warmup'] + report['repetitions'])
                for case in cases for phase in ('prefill', 'decode')]
    require([(i['case'], i['phase'], i['repetition']) for i in intervals] == expected,
            'unexpected case, phase, or repetition sequence')
    require(all(i['start_ns'] < i['end_ns'] for i in intervals) and
            all(a['end_ns'] <= b['start_ns'] for a, b in zip(intervals, intervals[1:])),
            'invalid phase boundaries')
    with trace.open() as stream:
        events = [json.loads(line) for line in stream]
    grouped = list(groups(events, mode, resident_norm, resident_project, resident_slice, split_qkv, resident_cache_ops))
    resident_groups = [name for name, enabled in (
        ('plamo_kernel_norm', resident_norm), ('resident_project', resident_project),
        ('slice', resident_slice), ('split_qkv', split_qkv),
        ('rotate', resident_cache_ops), ('add', resident_cache_ops),
        ('append', resident_cache_ops)) if enabled]
    global_counts = Counter(event['operation'] for event in events)
    require(grouped and global_counts['launch'] > 0, 'empty driver trace')
    phases = []
    cursor = 0
    for interval in intervals:
        start, end = interval['start_ns'], interval['end_ns']
        while cursor < len(grouped) and grouped[cursor][0]['start_ns'] < start:
            event, group = grouped[cursor]
            require(event['end_ns'] <= start and group not in PROJECTIONS_BY_NAME,
                    'projection or crossing interval outside measured phases')
            cursor += 1
        totals = defaultdict(Counter)
        calls = defaultdict(Counter)
        launches = Counter()
        while cursor < len(grouped) and grouped[cursor][0]['start_ns'] < end:
            event, group = grouped[cursor]
            require(event['end_ns'] <= end, 'Driver API crossed a phase boundary')
            operation = event['operation']
            totals[operation][group or 'ungrouped'] += event['end_ns'] - event['start_ns']
            calls[operation][group or 'ungrouped'] += 1
            if operation == 'launch':
                launches[group] += 1
            cursor += 1
        case = cases[interval['case']]
        prefill = interval['phase'] == 'prefill'
        steps = len(case['prefix']) if prefill else len(case['expected_ids']) - 1
        wanted = dict.fromkeys(('qkv', 'attention_output', 'gate_up', 'gate_rounding',
                                'down_rounding', down), 16 * steps)
        head = 1 if prefill else steps
        wanted.update(head=head, plamo_kernel_norm=96 * steps + head, **{OTHER_DOWN[down]: 0})
        require(all(launches[name] == count for name, count in wanted.items()),
                f'projection counts differ from phase geometry: {interval} {launches}')
        require(launches['split_qkv'] == (16 * steps if split_qkv else 0),
                'QKV split launch count differs from phase geometry')
        per_step = 371 if split_qkv else 403
        require(sum(launches.values()) == per_step * steps - (2 * (steps - 1) if prefill else 0),
                f'launch count differs from fixed fixture: {interval}')
        require(calls['download']['ungrouped'] == wanted['head'] and
                calls['runtime_sync']['download'] == wanted['head'],
                f'logits downloads do not match head launches: {interval}')
        for name in resident_groups:
            require(not any(calls[op][name] for op in MODULE_OPS),
                    f'{name}: resident module work inside a request: {interval}')
        wall = end - start
        accounted = sum(sum(groups.values()) for groups in totals.values())
        phases.append(dict(**interval, steps=steps, wall_ns=wall, driver_ns=accounted,
                           outside_driver_ns=wall - accounted, calls=calls, elapsed_ns=totals))
    require(all(group not in PROJECTIONS_BY_NAME for _, group in grouped[cursor:]),
            'unexpected projections after the last measured phase')
    for name in resident_groups:
        module = {event['operation']: event for event, group in grouped
                  if group == name and event['operation'] in MODULE_OPS}
        require(module['function_lookup']['end_ns'] <= intervals[0]['start_ns'] and
                module['module_unload']['start_ns'] >= intervals[-1]['end_ns'],
                f'{name}: resident module lifetime did not span every measured request')
    return dict(mode=mode, down=down, binary_sha256=report['binary_sha256'],
                driver_profile=report['driver_profile'], counts=global_counts, phases=phases)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('trace', type=Path)
    parser.add_argument('phase_report', type=Path)
    parser.add_argument('--down', choices=tuple(OTHER_DOWN), required=True)
    parser.add_argument('--resident-norm', action='store_true',
                        help='require one norm module loaded before and unloaded after all requests')
    parser.add_argument('--resident-project', action='store_true',
                        help='require one F32 project module across all requests')
    parser.add_argument('--resident-slice', action='store_true',
                        help='require one slice module across all requests')
    parser.add_argument('--split-qkv', action='store_true', help='verify the resident fused QKV split')
    parser.add_argument('--resident-cache-ops', action='store_true',
                        help='verify resident rotate, add and append modules')
    args = parser.parse_args()
    print(json.dumps(summarize(args.trace, args.phase_report, args.down,
                               args.resident_norm, args.resident_project, args.resident_slice, args.split_qkv, args.resident_cache_ops), indent=2))
