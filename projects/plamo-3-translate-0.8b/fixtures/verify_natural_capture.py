"""Check every natural-step logit via exact CUDA download capture.

Uses an existing benchmark_phases.py --natural preparation and independent
natural_reference.py data. Exactly one request per case, no timing claim. The
capture observer avoids per-value native fixture input/compare overhead.
CUDA permission and a separately granted device are required.
"""
import argparse
from array import array
import hashlib
import json
import math
import os
from pathlib import Path
import select
import subprocess
import time
from contract_tools import ROOT


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(d,reference,observer,report,timeout,mode,split_qkv=False,fused_cache=False,fused_residual=False,fused_attention_residual=False):
    capture=report.with_suffix('.bin');device=report.with_suffix('.device.json')
    if any(os.path.lexists(p) for p in (report,capture,device)) or not 0 < timeout <= 180:
        raise ValueError('fresh reports and child<=180s required')
    stats=json.loads((d/'benchmark.json').read_text());ref=json.loads((reference/'reference.json').read_text())
    if (not stats.get('natural_eos') or stats['cases']!=ref['cases'] or
            any(stats[k]!=ref[k] for k in ('source_revision','checkpoint_sha256','logits_sha256')) or
            (ref['absolute_tolerance'],ref['relative_tolerance'])!=(.002,.001) or
            digest(reference/'logits.bin')!=ref['logits_sha256']):
        raise ValueError('complete unchanged independent natural reference required')
    for rel,expected in stats['generated_sha256'].items():
        if digest(d/rel)!=expected:raise ValueError('changed prepared source/binary/PTX: '+rel)
    for rel,expected in stats['runtime_sha256'].items():
        if digest(d/rel)!=expected:raise ValueError('changed prepared runtime: '+rel)
    before=time.monotonic();deadline=before+timeout
    env=os.environ.copy();env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(device.resolve()),PLAMO_ROPE_CAPTURE=str(capture.resolve()))
    child=subprocess.Popen([str((d/'phase-bench/.neco/main').resolve())],stdin=subprocess.PIPE,stdout=subprocess.PIPE,env=env,cwd=ROOT.parents[1])
    def expect(line):
        if not select.select([child.stdout],[],[],max(0,deadline-time.monotonic()))[0]:raise TimeoutError('natural capture deadline')
        if child.stdout.readline()!=line:raise RuntimeError('natural capture protocol/child failure')
    try:
        expect(b'READY\n')
        for case in stats['cases']:
            for line in (b'P\n',b'D\n'):
                child.stdin.write(b'R');child.stdin.flush();expect(line)
        child.stdin.close();code=child.wait(timeout=max(.001,deadline-time.monotonic()))
        if code:raise RuntimeError(f'natural capture child exit {code}')
    finally:
        if child.poll() is None:child.kill();child.wait()
    elapsed=time.monotonic()-before
    actual=array('f');actual.frombytes(capture.read_bytes())
    expected=array('f');expected.frombytes((reference/'logits.bin').read_bytes())
    if len(actual)!=len(expected):raise AssertionError('natural logit download count')
    maximum=0.
    for i,(a,b) in enumerate(zip(actual,expected)):
        if not math.isfinite(a) or not math.isfinite(b) or abs(a-b)>.002+.001*abs(b):raise AssertionError((i,a,b))
        maximum=max(maximum,abs(a-b))
    steps=sum(len(c['prefix'])+len(c['expected_ids'])-1 for c in stats['cases'])
    skipped=sum(len(c['prefix'])-1 for c in stats['cases'])
    # Legacy modes retain their exact historical runtime resource contracts.
    if mode == 'baseline':
        allocations = 195 + 484*steps - 3*skipped
    elif mode == 'device':
        allocations = 211 + 468*steps - 3*skipped
    else:
        # Six parameter owners removed per block, one at final norm; nonfinal
        # prefill now omits only the norm output and projection output owners.
        allocations = 211 + 371*steps - 2*skipped
    tensor_gate=stats.get('tensor_gate',False)
    tensor_down=stats.get('tensor_down',False)
    if tensor_down and not tensor_gate: raise ValueError('Tensor down requires Tensor gate')
    tensor_projections=int(tensor_gate)+int(tensor_down)
    if tensor_projections:
        if mode == 'baseline': raise ValueError('Tensor gate counts require a device/scalar ledger')
        allocations += tensor_projections*16*(1+steps)
    allocations += 32*len(stats['cases'])
    launches=371*steps-2*skipped+(0 if mode=='baseline' else 16)
    launches += tensor_projections*16*steps
    if split_qkv:
        launches -= 32*steps
    if fused_cache:
        launches -= 32*steps
    if fused_residual:
        launches -= 16*steps
        allocations -= 16*steps
    if fused_attention_residual:
        launches -= 16*steps
        allocations -= 16*steps
    counts=json.loads(device.read_text())
    if not (counts['allocations']==counts['frees']==allocations and counts['live_bytes']==0 and counts['launches']==launches and counts['downloads']==sum(len(c['expected_ids']) for c in stats['cases'])):
        raise AssertionError(counts)
    if mode == 'scalar':
        assert counts['uploads'] == 163 + 16*tensor_projections + 32 + 32*len(stats['cases']), counts
    result=dict(mode=mode,tensor_gate=stats.get('tensor_gate',False),values=len(actual),maximum_absolute_error=maximum,absolute_tolerance=.002,relative_tolerance=.001,
                cases=stats['cases'],device=counts,child_seconds=elapsed,compiler_sha256=stats['compiler_sha256'],
                binary_sha256=digest(d/'phase-bench/.neco/main'),observer_sha256=digest(observer),reference_sha256=digest(reference/'reference.json'),
                logits_sha256=ref['logits_sha256'],capture_sha256=digest(capture),runtime_sha256=stats['runtime_sha256'],
                cuda_visible_devices=os.environ.get('CUDA_VISIBLE_DEVICES'),oracle=ref['oracle'],metric='independent all-logits/IDs and exact device ownership; no timing claim')
    if tensor_down: result['tensor_down']=True
    with report.open('x') as f:json.dump(result,f,indent=2,ensure_ascii=False);f.write('\n')
    print(json.dumps({k:result[k] for k in ('mode','values','maximum_absolute_error','device','child_seconds')}),flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--workspace',type=Path,required=True);p.add_argument('--reference',type=Path,required=True)
    p.add_argument('--observer',type=Path,required=True);p.add_argument('--report',type=Path,required=True)
    p.add_argument('--split-qkv',action='store_true');p.add_argument('--fused-cache',action='store_true');p.add_argument('--fused-residual',action='store_true');p.add_argument('--fused-attention-residual',action='store_true');p.add_argument('--mode',choices=('baseline','device','scalar'),default='device');p.add_argument('--timeout',type=float,default=180)
    a=p.parse_args();run(a.workspace.resolve(),a.reference.resolve(),a.observer.resolve(),a.report.resolve(),a.timeout,a.mode,a.split_qkv,a.fused_cache,a.fused_residual,a.fused_attention_residual)
