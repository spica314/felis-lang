"""Explicit synthetic F32 CUDA equation checks (no checkpoint/framework/network).

--build-only creates and compiles a fresh local fixture without loading CUDA.
--run requires an allocated GPU interval and CUDA permission. Expectations use
Python math/struct only, never Felis outputs. Bounds are fixed before execution:
abs error <= 3e-6 + 2e-5*abs(expected). Source: pinned modeling_plamo.py
_plamo3_rms_norm, _swiglu, _rotate_half/_rotary_pos_emb.
"""
import argparse
import json
import math
import os
from pathlib import Path
import random
import shutil
import struct
import subprocess
from contract_tools import ROOT,real_directory


def f32(x):return struct.unpack('<f',struct.pack('<f',x))[0]


def prepare(name,cli):
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('workspace name')
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    shutil.copytree(ROOT/'plamo-math',d/'plamo-math',ignore=shutil.ignore_patterns('.neco'))
    shutil.copytree(ROOT/'plamo-weights',d/'plamo-weights',ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-math','plamo-weights','plamo-math-check']}}))
    package=d/'plamo-math-check';(package/'src').mkdir(parents=True)
    (package/'neco-package.json').write_text(json.dumps({'name':'plamo-math-check','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']}))
    helpers=(ROOT/'fixtures/math_fixture.fe').read_text()
    helpers+=''.join('#use plamo-math::'+name+';\n' for name in ('upload','download','free','norm_checked','swiglu_checked','rotary_checked'))
    helpers+='''#fn require : (v : bool) -> () #with IO { #if bool_not v { #let _ <- IO::panic "PLaMo math rejection mismatch"; }; () }
#fn output : (r : Result plamo-math::Buffer ()) -> plamo-math::Buffer #with IO {
 #match r { Result::ok _ _ b => b, Result::err _ _ _ => { #let _ <- IO::panic "PLaMo math valid rejected"; }, }
}
#fn rejected : (r : Result plamo-math::Buffer ()) -> () #with IO {
 #match r { Result::err _ _ _ => (), Result::ok _ _ b => { #let _ <- free b; #let _ <- IO::panic "PLaMo math invalid accepted"; }, }
}
#entrypoint main;
#fn main : () #with IO {
 #let status <- IO::cu_init 0i32; #let _ <- check status;
 #let (status,device) <- IO::cu_device_get 0i32; #let _ <- check status;
 #let (status,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check status;
'''
    records=[];body=[];stats={'norm':0,'swiglu':0,'rotary':0,'values':0}
    rng=random.Random(3011)
    def values(n):return [f32(rng.uniform(-3,3)) for _ in range(n)]
    def add_data(x):records.extend(map(f32,x))
    for rows,width in ((1,1),(3,5),(2,127),(65,128),(3,129),(2,1536),(1,6144)):
        for offset in (1.0,0.2,5**-1.5):
            offset=f32(offset);eps=f32(1e-6);x=values(rows*width);w=values(width)
            if width==1:x[0]=0.0
            expected=[]
            for row in range(rows):
                a=x[row*width:(row+1)*width];denom=math.sqrt(sum(v*v for v in a)/width+eps)
                expected += [(offset+b)*(v/denom) for b,v in zip(w,a)]
            add_data(x);add_data(w);add_data(expected);add_data(expected)
            body.append(f'''#let host <- read_array {len(x)}i32; #let x <- upload host;
#let host <- read_array {width}i32; #let w <- upload host;
#let (x,w,bad) <- norm_checked x w 0i32 {width}i32 {eps:.25f}f32 {offset:.20f}f32; #let _ <- rejected bad;
#let (x,w,bad) <- norm_checked x w {rows}i32 {width}i32 0.0f32 {offset:.20f}f32; #let _ <- rejected bad;
#let (x,w,bad) <- norm_checked x w {rows}i32 {width}i32 -1.0f32 {offset:.20f}f32; #let _ <- rejected bad;
#let (x,w,bad) <- norm_checked x w {rows}i32 {width}i32 (std_core::primitive::f32::f32_from_bits_i32 2139095040i32) {offset:.20f}f32; #let _ <- rejected bad;
#let (x,w,bad) <- norm_checked x w {rows}i32 {width}i32 (std_core::primitive::f32::f32_from_bits_i32 2143289344i32) {offset:.20f}f32; #let _ <- rejected bad;
#let (x,w,bad) <- norm_checked x w {rows}i32 {width}i32 {eps:.25f}f32 (std_core::primitive::f32::f32_from_bits_i32 2143289344i32); #let _ <- rejected bad;
''')
            for _ in range(2):body.append(f'''#let (x,w,result) <- norm_checked x w {rows}i32 {width}i32 {eps:.25f}f32 {offset:.20f}f32;
#let out <- output result; #let (out,host) <- download out;
#let _ <- compare_host host {len(x)}i32; #let _ <- free out;
''')
            body.append('#let _ <- free x; #let _ <- free w;\n')
            stats['norm']+=1;stats['values']+=2*len(expected)
    for rows,inner in ((1,1),(3,7),(2,129),(1,6144)):
        x=values(2*rows*inner)
        if inner>7:x[:8]=[-100,-20,-1,0,1,20,100,0.0001]
        expected=[]
        for row in range(rows):
            start=2*row*inner
            for i in range(inner):
                gate,up=x[start+i],x[start+inner+i]
                sigmoid=1/(1+math.exp(-gate))
                expected.append(gate*sigmoid*up)
        add_data(x);add_data(expected);add_data(expected)
        body.append(f'''#let host <- read_array {len(x)}i32; #let x <- upload host;
#let (x,bad) <- swiglu_checked x 2147483647i32 {inner}i32; #let _ <- rejected bad;
''')
        for _ in range(2):body.append(f'''#let (x,result) <- swiglu_checked x {rows}i32 {inner}i32;
#let out <- output result; #let (out,host) <- download out;
#let _ <- compare_host host {len(expected)}i32; #let _ <- free out;
''')
        body.append('#let _ <- free x;\n');stats['swiglu']+=1;stats['values']+=2*len(expected)
    for dim in (2,6,128):
        for yarn in (False,True):
            positions=[0,1,2047,2048,4096,32767];rows=len(positions);x=values(rows*dim);table=[];expected=[]
            base=1000000 if yarn else 10000;half=dim//2
            for row,pos in enumerate(positions):
                inv=[1/base**(2*j/dim) for j in range(half)]
                concentration=1
                if yarn:
                    low=half*math.log(4096/(32*2*math.pi))/math.log(base)
                    high=half*math.log(4096/(2*math.pi))/math.log(base)
                    mask=[1-min(1,max(0,(j-low)/(high-low))) for j in range(half)]
                    inv=[v/256*(1-m)+v*m for v,m in zip(inv,mask)]
                    concentration=1+0.1*math.log(256)
                cs=[f32(math.cos(pos*v)*concentration) for v in inv]
                ss=[f32(math.sin(pos*v)*concentration) for v in inv]
                table+=cs+ss;a=x[row*dim:row*dim+half];b=x[row*dim+half:(row+1)*dim]
                expected += [v*c-z*s for v,z,c,s in zip(a,b,cs,ss)]+[z*c+v*s for v,z,c,s in zip(a,b,cs,ss)]
            add_data(x);add_data(table);add_data(expected);add_data(expected)
            body.append(f'''#let host <- read_array {len(x)}i32; #let x <- upload host; #let host <- read_array {len(table)}i32; #let table <- upload host;
#let (x,table,bad) <- rotary_checked x table {rows}i32 3i32; #let _ <- rejected bad;
''')
            for _ in range(2):body.append(f'''#let (x,table,result) <- rotary_checked x table {rows}i32 {dim}i32;
#let out <- output result; #let (out,host) <- download out;
#let _ <- compare_host host {len(x)}i32; #let _ <- free out;
''')
            body.append('#let _ <- free x; #let _ <- free table;\n');stats['rotary']+=1;stats['values']+=2*len(expected)
    body.append('#let status <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check status; ()\n}\n')
    (package/'src/main.fe').write_text(helpers+''.join(body))
    with (d/'input.bin').open('xb') as f:f.write(struct.pack('<'+'f'*len(records),*records))
    stats['tolerance']='3e-6 + 2e-5*abs(expected)';stats['source_revision']='8b4d42855622093e610ba9b90c2d2b59f8d5c15d'
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    subprocess.run([str(cli),'build',str(package)],check=True,timeout=600)
    print(d,flush=True);print(json.dumps(stats),flush=True);return d


def execute(d,observer=None,report=None):
    env=os.environ.copy()
    if observer:
        if not report:raise ValueError('observer requires fresh report')
        if os.path.lexists(report):raise FileExistsError(report)
        env['LD_PRELOAD']=str(observer.resolve());env['GPT2_CUDA_TRACE']=str(report.resolve())
    with (d/'input.bin').open('rb') as source:
        subprocess.run([str(d/'plamo-math-check/.neco/main')],stdin=source,check=True,timeout=180,env=env)
    trace=env.get('GPT2_CUDA_TRACE')
    if trace:
        observed=json.loads(Path(trace).read_text());stats=json.loads((d/'expectations.json').read_text())
        assert observed['live_bytes']==0 and observed['allocations']==observed['frees'],observed
        assert observed['allocations']==4*stats['norm']+3*stats['swiglu']+4*stats['rotary'],observed
        assert observed['launches']==2*(stats['norm']+stats['swiglu']+stats['rotary']),observed
        print(json.dumps(observed),flush=True)
    print('synthetic CUDA math/rejection/reuse passed',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--cli',type=Path)
    p.add_argument('--name');p.add_argument('--run',type=Path)
    p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path)
    a=p.parse_args()
    if a.run:execute(a.run.resolve(),a.observer,a.report)
    elif a.cli and a.name:prepare(a.name,a.cli.resolve())
    else:p.error('use --cli CLI --name FRESH_NAME to build, or --run WORKSPACE for CUDA')
