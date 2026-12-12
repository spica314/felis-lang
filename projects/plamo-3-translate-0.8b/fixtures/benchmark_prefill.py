"""Explicit native steady-state prefill benchmark; CPU preparation, granted CUDA run.

Uses an independently prepared verify_session fixture for fixed prefix/argmax.
One load per child; pipe handshake excludes initialization and synchronization is
provided by the final logits download. No per-token diagnostics in timed work.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import select
import shutil
import statistics
import subprocess
import time
from contract_tools import ROOT, real_directory


def prepare(name, cli, reference, runtime):
    if not name or Path(name).name != name or name in ('.','..'):
        raise ValueError('fresh workspace name required')
    stats=json.loads((reference/'expectations.json').read_text())
    if not stats['checkpoint'] or 'prefix_greedy_ids' not in stats:
        raise ValueError('prepare a checkpoint fixture with current verify_session first')
    ids=stats['sequences'][0];best=stats['prefix_greedy_ids'][0]
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    for pkg in ('plamo-math','plamo-weights'):
        shutil.copytree(runtime/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-math','plamo-weights','prefill-bench']}})+'\n')
    p=d/'prefill-bench';(p/'src').mkdir(parents=True)
    (p/'neco-package.json').write_text(json.dumps({'name':'prefill-bench','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True},'plamo-weights':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    source=(reference/'session-check/src/main.fe').read_text()
    # Reuse only fixture helper/load declarations, never diagnostic test steps.
    start=source.index('#entrypoint main;')
    load_end=source.index('#let model <- #match r',start)
    load_end=source.index('\n',load_end)+1
    code=source[:load_end]
    code+='''#let stdout <- IO::stdout; #let stdin <- IO::stdin;
#let _ <- IO::sys_write stdout "READY\\n" 6i32;
#let (model,word) <- #loop (model : Session = model) (word : ArrayVL u8 = arrayvl_new u8 1i32) {
#let (word,k) <- IO::sys_read stdin word 1i32;
#if i32_eq k 0i32 { #break (model,word); };
#let _ <- require_true (i32_eq k 1i32);
'''
    code+=f'#let ids = arrayvl_new i32 {len(ids)}i32;\n'
    for i,id in enumerate(ids):code+=f'#let ids = array_set ids {i}i32 {id}i32;\n'
    code+=f'''#let (model,ids,r) <- plamo-math::session::prefill_checked model ids {len(ids)}i32;
array_free ids; #let out <- require r;
#let (out,host) <- download out; #let _ <- free out;
#let (host,r) = greedy_checked host; array_free host;
#let id <- #match r {{ Result::ok _ _ id => id, Result::err _ _ _ => {{ #let _ <- IO::panic "benchmark nonfinite"; }}, }};
#let _ <- require_true (i32_eq id {best}i32);
#let model <- reset model;
#let _ <- IO::sys_write stdout "DONE\\n" 5i32;
#continue model word;
}};
array_free word; #let _ <- session_free model;
#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()
}}
'''
    (p/'src/main.fe').write_text(code)
    manifest=dict(prefix=ids,expected_greedy_id=best,reference_input_sha256=stats['input_sha256'],checkpoint_sha256=stats['checkpoint_sha256'],runtime_sha256={str(f.relative_to(d)):hashlib.sha256(f.read_bytes()).hexdigest() for pkg in ('plamo-math','plamo-weights') for f in sorted((d/pkg).rglob('*.fe'))},metric='warm prefill+final logits download+CPU greedy+reset+pipe handshake; seconds')
    (d/'benchmark.json').write_text(json.dumps(manifest,indent=2)+'\n')
    subprocess.run([str(cli.resolve()),'build',str(p)],check=True,timeout=600)
    print(d,flush=True)


def run(d, warmup, repetitions, timeout, report, observer=None, device_report=None):
    if report.exists() or (device_report and device_report.exists()):raise ValueError('fresh reports required')
    if warmup<1 or repetitions<3:raise ValueError('at least1 warmup and3 measurements')
    env=os.environ.copy()
    if observer:
        if not device_report:raise ValueError('observer requires device report')
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(device_report.resolve()))
    before=time.monotonic();deadline=before+timeout
    child=subprocess.Popen([str((d/'prefill-bench/.neco/main').resolve())],stdin=subprocess.PIPE,stdout=subprocess.PIPE,env=env,cwd=ROOT.parents[1])
    def expect(line):
        if not select.select([child.stdout],[],[],max(0,deadline-time.monotonic()))[0]:raise TimeoutError('native benchmark deadline')
        if child.stdout.readline()!=line:raise RuntimeError('native benchmark protocol/child failure')
    try:
        expect(b'READY\n');initialization=time.monotonic()-before;samples=[]
        for i in range(warmup+repetitions):
            start=time.monotonic();child.stdin.write(b'R');child.stdin.flush();expect(b'DONE\n')
            elapsed=time.monotonic()-start
            if i>=warmup:samples.append(elapsed)
        child.stdin.close();code=child.wait(timeout=max(.001,deadline-time.monotonic()))
        if code:raise RuntimeError(f'native child exit {code}')
        result=json.loads((d/'benchmark.json').read_text())
        result.update(warmup=warmup,repetitions=repetitions,samples_seconds=samples,median_seconds=statistics.median(samples),min_seconds=min(samples),max_seconds=max(samples),initialization_seconds=initialization,total_seconds=time.monotonic()-before,binary_sha256=hashlib.sha256((d/'prefill-bench/.neco/main').read_bytes()).hexdigest(),cuda_visible_devices=env.get('CUDA_VISIBLE_DEVICES'))
        if observer:
            device=json.loads(device_report.read_text());assert device['live_bytes']==0 and device['allocations']==device['frees'],device
            result['device']=device
        with report.open('x') as f:json.dump(result,f,indent=2);f.write('\n')
        print(json.dumps(result),flush=True)
    finally:
        if child.poll() is None:child.kill();child.wait()

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--name');p.add_argument('--cli',type=Path);p.add_argument('--reference',type=Path);p.add_argument('--runtime',type=Path,default=ROOT)
    p.add_argument('--run',type=Path);p.add_argument('--warmup',type=int,default=1);p.add_argument('--repetitions',type=int,default=3);p.add_argument('--timeout',type=float,default=120)
    p.add_argument('--report',type=Path);p.add_argument('--observer',type=Path);p.add_argument('--device-report',type=Path)
    a=p.parse_args()
    if a.run and a.report:run(a.run.resolve(),a.warmup,a.repetitions,a.timeout,a.report,a.observer,a.device_report)
    elif a.name and a.cli and a.reference:prepare(a.name,a.cli,a.reference,a.runtime)
    else:p.error('use --name NAME --cli CLI --reference FIXTURE [--runtime PROJECT] or --run FIXTURE --report REPORT')
