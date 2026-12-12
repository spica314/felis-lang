"""Explicit bounded GPU RoPE-table equation and allocation check.

CPU preparation never executes CUDA. Downloads are captured verbatim by the
small C observer and checked with independent Python math, avoiding millions of
per-value native fixture allocations/syscalls. No checkpoint or framework.
"""
import argparse
from array import array
import hashlib
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
import time
from contract_tools import ROOT, real_directory
from verify_inference import table

CASES = [(rows, full) for full in (False, True) for rows in (2, 2048, 4096, 3, 1, 1)]
CASES.append((32768, True))
ATOL, RTOL = 3e-6, 2e-5

def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def prepare(name, cli):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('fresh workspace name required')
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir()
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    for pkg in ('plamo-math','plamo-weights'):
        shutil.copytree(ROOT/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-math','plamo-weights','table-check']}})+'\n')
    p=d/'table-check';(p/'src').mkdir(parents=True)
    (p/'neco-package.json').write_text(json.dumps({'name':'table-check','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    code=(ROOT/'fixtures/math_fixture.fe').read_text()+'''\n#use plamo-math::ops::require;
#entrypoint main;
#fn main : () #with IO {
 #let s <- IO::cu_init 0i32; #let _ <- check s;
 #let (s,device) <- IO::cu_device_get 0i32; #let _ <- check s;
 #let (s,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check s;
'''
    for full in (False,True):
        for rows in (-1,0,32769,2147483647):
            code+=f'''#let r <- plamo-math::ops::rope_table_checked {rows}i32 {str(full).lower()};
#let _ <- #match r {{ Result::err _ _ _ => (), Result::ok _ _ b => {{ #let _ <- plamo-math::free b; #let _ <- IO::panic "invalid table accepted"; }}, }};\n'''
    for rows, full in CASES:
        code+=f'''#let r <- plamo-math::ops::rope_table_checked {rows}i32 {str(full).lower()};
#let b <- require r; #let (b,host) <- plamo-math::download b;
array_free host; #let _ <- plamo-math::free b;\n'''
    code+='#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()\n}\n'
    (p/'src/main.fe').write_text(code)
    subprocess.run([str(cli.resolve()),'build',str(p)],check=True,timeout=600)
    observer=d/'capture.so'
    subprocess.run(['cc','-shared','-fPIC','-O2',str(ROOT/'fixtures/capture_rope_tables.c'),'-ldl','-o',str(observer)],check=True)
    manifest=dict(cases=CASES,absolute_tolerance=ATOL,relative_tolerance=RTOL,values=sum(rows*128 for rows,_ in CASES),
                  compiler_sha256=digest(cli),binary_sha256=digest(p/'.neco/main'),observer_sha256=digest(observer),
                  source_sha256={str(f.relative_to(d)):digest(f) for pkg in ('plamo-math','plamo-weights') for f in sorted((d/pkg).rglob('*.fe'))},
                  ptx_sha256={f.name:digest(f) for f in sorted((p/'.neco').glob('*.ptx'))})
    (d/'tables.json').write_text(json.dumps(manifest,indent=2)+'\n')
    print(d,flush=True)

def run(d,report,timeout):
    if report.exists() or not 0 < timeout <= 180:
        raise ValueError('fresh report and child<=180s required')
    capture=report.with_suffix('.bin');device=report.with_suffix('.device.json')
    if os.path.lexists(capture) or os.path.lexists(device):raise ValueError('fresh capture/device paths required')
    manifest=json.loads((d/'tables.json').read_text());binary=d/'table-check/.neco/main';observer=d/'capture.so'
    if (manifest['cases'] != [list(case) for case in CASES] or
            (manifest['absolute_tolerance'], manifest['relative_tolerance']) != (ATOL, RTOL) or
            manifest['values'] != sum(rows*128 for rows,_ in CASES)):
        raise ValueError('changed prepared cases/tolerances')
    for name, expected in manifest['ptx_sha256'].items():
        if digest(d/'table-check/.neco'/name) != expected:
            raise ValueError('changed prepared PTX: '+name)
    if digest(binary)!=manifest['binary_sha256'] or digest(observer)!=manifest['observer_sha256']:
        raise ValueError('changed prepared binary/observer')
    env=os.environ.copy();env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(device.resolve()),PLAMO_ROPE_CAPTURE=str(capture.resolve()))
    before=time.monotonic()
    subprocess.run([str(binary.resolve())],check=True,timeout=timeout,env=env,cwd=ROOT.parents[1])
    elapsed=time.monotonic()-before
    raw=capture.read_bytes();actual=array('f');actual.frombytes(raw)
    if len(actual)!=manifest['values']:raise AssertionError('download count')
    maximum=0.;index=0
    for rows,full in CASES:
        for expected in table(range(rows),full):
            a=actual[index];index+=1
            if not math.isfinite(a) or abs(a-expected)>ATOL+RTOL*abs(expected):
                raise AssertionError((index,a,expected))
            maximum=max(maximum,abs(a-expected))
    counts=json.loads(device.read_text())
    if not (counts['allocations']==counts['frees']==len(CASES) and counts['live_bytes']==0 and
            counts['launches']==counts['downloads']==len(CASES) and counts['uploads']==0):
        raise AssertionError(counts)
    result=dict(manifest,device=counts,maximum_absolute_error=maximum,child_seconds=elapsed,capture_sha256=digest(capture),
                cuda_visible_devices=os.environ.get('CUDA_VISIBLE_DEVICES'),oracle='independent Python double math/struct table equations')
    with report.open('x') as f:json.dump(result,f,indent=2);f.write('\n')
    print(json.dumps(result),flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--name');p.add_argument('--cli',type=Path)
    p.add_argument('--run',type=Path);p.add_argument('--report',type=Path);p.add_argument('--timeout',type=float,default=180)
    a=p.parse_args()
    if a.run and a.report:run(a.run.resolve(),a.report,a.timeout)
    elif a.name and a.cli:prepare(a.name,a.cli)
    else:p.error('prepare with --name --cli, execute with --run --report')
