"""Explicit private startup diagnostics around the checkpoint token1 verifier.

First prepare verify_session.py --checkpoint --trial --layers with a fixed CLI.
`instrument` accepts only untouched copies of the current public runtime. It
changes the private build, never the public runtime. `run` checks the existing
independent numerical fixture and exact device counts before publishing a fresh
report. Pipe timing and /proc snapshots are diagnostic, not benchmark samples.
CUDA execution requires a separately allocated device and elevated permission.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import selectors
import subprocess
import time
from contract_tools import ROOT

LABELS = ['driver_ready', 'header_ready', 'payload_ready', 'host_ready',
          'uploads_ready', 'session_ready']


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def mark(label):
    text = 'STARTUP ' + label
    return f'#let diagnostic <- IO::stderr; #let _ <- IO::sys_write diagnostic "{text}\\n" {len(text)+1}i32;\n'


def replace_once(text, old, new):
    if text.count(old) != 1:
        raise ValueError('private instrumentation anchor changed: ' + old)
    return text.replace(old, new)


def instrument(workspace, cli):
    stats = json.loads((workspace/'expectations.json').read_text())
    if (not stats['checkpoint'] or stats['sequences'] != [[1]] or
            not stats['layer_snapshots'] or
            (stats['absolute_tolerance'], stats['relative_tolerance']) != (.002, .001)):
        raise ValueError('checkpoint token1/all-layer independent fixture required')
    for pkg in ('plamo-math', 'plamo-weights'):
        for source in sorted((ROOT/pkg).rglob('*.fe')):
            private = workspace/source.relative_to(ROOT)
            if digest(source) != digest(private):
                raise ValueError('untouched current runtime copy required: ' + str(source))
    sources = {}
    def edit(relative, edits):
        path = workspace/relative
        text = path.read_text()
        before = digest(path)
        for old, new in edits:
            text = replace_once(text, old, new)
        path.write_text(text)
        sources[relative] = dict(before_sha256=before, after_sha256=digest(path))
    edit('session-check/src/main.fe', [
        ('#let r <- plamo-math::session::load_checked', mark('driver_ready')+'#let r <- plamo-math::session::load_checked')])
    edit('plamo-weights/src/loader.fe', [
        ('Result::ok _ _ fd => load_plan fd,', 'Result::ok _ _ fd => { '+mark('header_ready')+'load_plan fd },'),
        ('    #let _ <- IO::sys_close fd;\n    #match result', '    '+mark('payload_ready')+'    #let _ <- IO::sys_close fd;\n    #match result')])
    edit('plamo-math/src/session.fe', [
        (' #let r <- load_f32_weights path expand_on_gpu;',
         ' #let r <- load_f32_weights path expand_on_gpu;\n '+mark('host_ready')),
        (' #let _ <- plamo-math::weights::free_f32 w;\n #let r <- new_checked embedding norm head blocks 1536i32 107520i32 capacity 2048i32;',
         ' #let _ <- plamo-math::weights::free_f32 w;\n '+mark('uploads_ready')+
         ' #let r <- new_checked embedding norm head blocks 1536i32 107520i32 capacity 2048i32;\n '+mark('session_ready'))])
    subprocess.run([str(cli.resolve()), 'build', str(workspace/'session-check')], check=True, timeout=600)
    manifest = dict(compiler_sha256=digest(cli), sources=sources,
                    expectations_sha256=digest(workspace/'expectations.json'),
                    input_sha256=digest(workspace/'input.bin'),
                    binary_sha256=digest(workspace/'session-check/.neco/main'))
    with (workspace/'startup-instrumentation.json').open('x') as f:
        json.dump(manifest, f, indent=2); f.write('\n')


def proc_snapshot(pid):
    # Read on pipe receipt, not inside the program. Sub-tick/small phase values
    # are unreliable; coalesced markers can share effectively the same snapshot.
    try:
        stat = Path(f'/proc/{pid}/stat').read_text().rsplit(')', 1)[1].split()
        io = dict(line.split(': ') for line in Path(f'/proc/{pid}/io').read_text().splitlines())
        ticks = os.sysconf('SC_CLK_TCK')
        return dict(user_seconds=int(stat[11])/ticks, system_seconds=int(stat[12])/ticks,
                    read_syscalls=int(io['syscr']), read_bytes=int(io['read_bytes']),
                    read_chars=int(io['rchar']))
    except FileNotFoundError:
        return None


def run(workspace, observer, report, timeout):
    if report.exists() or not 0 < timeout <= 180:
        raise ValueError('fresh report and child<=180s required')
    manifest=json.loads((workspace/'startup-instrumentation.json').read_text())
    binary=workspace/'session-check/.neco/main'
    for path, expected in ((binary, manifest['binary_sha256']),
                           (workspace/'input.bin', manifest['input_sha256']),
                           (workspace/'expectations.json', manifest['expectations_sha256'])):
        if digest(path) != expected: raise ValueError('changed prepared fixture: '+str(path))
    device_report=report.with_suffix('.device.json')
    if device_report.exists(): raise ValueError('fresh device report required')
    env=os.environ.copy();env.update(LD_PRELOAD=str(observer.resolve()), GPT2_CUDA_TRACE=str(device_report.resolve()))
    start=time.monotonic(); deadline=start+timeout; endpoints=[]; stderr=bytearray(); pending=bytearray()
    with (workspace/'input.bin').open('rb') as source:
        child=subprocess.Popen([str(binary)],stdin=source,stdout=subprocess.PIPE,stderr=subprocess.PIPE,
                               cwd=ROOT.parents[1],env=env)
        selector=selectors.DefaultSelector()
        selector.register(child.stdout,selectors.EVENT_READ,'out');selector.register(child.stderr,selectors.EVENT_READ,'err')
        try:
            while selector.get_map():
                left=deadline-time.monotonic()
                if left <= 0: raise TimeoutError('startup child deadline')
                for key,_ in selector.select(left):
                    block=os.read(key.fileobj.fileno(),65536)
                    if not block: selector.unregister(key.fileobj);continue
                    if key.data=='out': continue
                    stderr.extend(block);pending.extend(block)
                    while b'\n' in pending:
                        line,_,rest=pending.partition(b'\n');pending=bytearray(rest)
                        if line.startswith(b'STARTUP '):
                            label=line[8:].decode('ascii')
                            if len(endpoints)>=len(LABELS) or label!=LABELS[len(endpoints)]:
                                raise AssertionError(('marker order',line,endpoints))
                            endpoints.append(dict(label=label,seconds=time.monotonic()-start,process=proc_snapshot(child.pid)))
            code=child.wait(timeout=max(.001,deadline-time.monotonic()))
            if code or [x['label'] for x in endpoints]!=LABELS:
                raise AssertionError((code,stderr.decode(errors='replace')))
            stats=json.loads((workspace/'expectations.json').read_text())
            device=json.loads(device_report.read_text())
            if not (device['live_bytes']==0 and device['allocations']==device['frees']==stats['allocations'] and device['launches']==stats['launches']):
                raise AssertionError((device,stats))
            previous=0.;intervals={}
            for point in endpoints:
                intervals[point['label']]=point['seconds']-previous;previous=point['seconds']
            intervals['numerical_check_cleanup_exit']=time.monotonic()-start-previous
            process_deltas={}; previous_process=None
            for point in endpoints:
                process=point['process']
                if process is not None and previous_process is not None:
                    process_deltas[point['label']]={key:process[key]-previous_process[key] for key in process}
                previous_process=process
            result=dict(process_deltas=process_deltas,metric='pipe-observed instrumented startup diagnostics; page cache not forced cold; /proc snapshots on receipt',
                        intervals_seconds=intervals,endpoints=endpoints,total_seconds=time.monotonic()-start,
                        numerical=dict(values=stats['values'],absolute_tolerance=stats['absolute_tolerance'],relative_tolerance=stats['relative_tolerance'],sequences=stats['sequences']),
                        device=device,instrumentation=manifest,cuda_visible_devices=env.get('CUDA_VISIBLE_DEVICES'),
                        checkpoint_sha256=stats['checkpoint_sha256'],observer_sha256=digest(observer),
                        source_sha256=stats['source_sha256'])
            with report.open('x') as f:json.dump(result,f,indent=2);f.write('\n')
            print(json.dumps(result),flush=True)
        finally:
            selector.close()
            if child.poll() is None: child.kill();child.wait()


if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('mode',choices=('instrument','run'));p.add_argument('--workspace',type=Path,required=True)
    p.add_argument('--cli',type=Path);p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path)
    p.add_argument('--timeout',type=float,default=180);a=p.parse_args()
    if a.mode=='instrument' and a.cli:instrument(a.workspace.resolve(),a.cli)
    elif a.mode=='run' and a.observer and a.report:run(a.workspace.resolve(),a.observer,a.report,a.timeout)
    else:p.error('instrument needs --cli; run needs --observer and --report')
