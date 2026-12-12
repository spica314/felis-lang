"""Explicit independent F32 block/attention checks, stdlib only.

Build and --cpu do not execute CUDA. --run needs a GPU allocation and CUDA
permission. Synthetic expected values come from Python math/struct, never Felis.
No model/framework/network needed. No full-model/session/translation claims.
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
from contract_tools import ROOT, real_directory

REVISION = '8b4d42855622093e610ba9b90c2d2b59f8d5c15d'

def f32(x): return struct.unpack('<f', struct.pack('<f', x))[0]
def bf16(x):
    bits = struct.unpack('<I', struct.pack('<f', x))[0] & 0xffff0000
    return struct.unpack('<f', struct.pack('<I', bits))[0]

def table(positions, full):
    """Direct trig on F32 angles; constants derive independently from equations."""
    out = []
    theta = 1000000 if full else 10000
    low = 64*math.log(4096/(32*2*math.pi))/math.log(theta)
    high = 64*math.log(4096/(2*math.pi))/math.log(theta)
    scale = f32(1+0.1*math.log(256)) if full else 1
    for pos in positions:
        angles = []
        for i in range(64):
            inv = theta**(-i/64)
            if full:
                mask = 1-min(1,max(0,(i-low)/(high-low)))
                inv = inv*(mask+(1-mask)/256)
            angles.append(f32(pos*f32(inv)))
        out += [f32(math.cos(a)*scale) for a in angles]
        out += [f32(math.sin(a)*scale) for a in angles]
    return out

def rotate(x, tab, rows, heads, start=0):
    out = []
    for r in range(rows):
        c = tab[(r+start)*128:(r+start)*128+64]
        s = tab[(r+start)*128+64:(r+start+1)*128]
        for h in range(heads):
            p=(r*heads+h)*128; a=x[p:p+64]; b=x[p+64:p+128]
            out += [v*cv-w*sv for v,w,cv,sv in zip(a,b,c,s)]
            out += [w*cv+v*sv for v,w,cv,sv in zip(a,b,c,s)]
    return out

def attention(q,k,v,rows,heads,used,window):
    out=[]
    for row in range(rows):
        pos=used-rows+row
        keys=range(max(0,pos-window+1),pos+1)
        for head in range(heads):
            a=q[(row*heads+head)*128:(row*heads+head+1)*128]
            scores=[sum(x*y for x,y in zip(a,k[j*128:(j+1)*128]))/math.sqrt(128) for j in keys]
            maximum=max(scores);exp=[math.exp(x-maximum) for x in scores];denom=sum(exp)
            for d in range(128):out.append(sum(p*v[j*128+d] for j,p in zip(keys,exp))/denom)
    return out

def norm(x,w,offset=1):
    d=math.sqrt(sum(v*v for v in x)/len(x)+f32(1e-6))
    return [(f32(offset)+a)*v/d for a,v in zip(w,x)]

def project(x,w,width):
    return [sum(a*b for a,b in zip(x,w[i:i+width])) for i in range(0,len(w),width)]

def block_reference(inputs,w,hidden,heads,inner,full,window):
    """Recompute full-prefix Q/K/V from original inputs for each output.

    Uses absolute prefix coordinates even for local masks. Cache implementation
    crops unrotated keys then uses coordinates starting at zero; their relative
    rotary products must agree. Thus oracle does not reproduce cache updates.
    """
    pre,qkv,qw,kw,op,post,prem,gate,down,postm=w
    qs=[];ks=[];vs=[]
    for x in inputs:
        a=project(norm(x,pre),qkv,hidden);width=heads*128
        qs+=sum((norm(a[i:i+128],qw) for i in range(0,width,128)),[])
        ks+=norm(a[width:width+128],kw);vs+=a[width+128:]
    tab=table(range(len(inputs)),full)
    q=rotate(qs,tab,len(inputs),heads);k=rotate(ks,tab,len(inputs),1)
    contexts=attention(q,k,vs,len(inputs),heads,len(inputs),window)
    out=[]
    for r,x in enumerate(inputs):
        a=project(contexts[r*heads*128:(r+1)*heads*128],op,heads*128)
        y=[a+b for a,b in zip(x,norm(a,post,0.2))]
        a=project(norm(y,prem),gate,hidden)
        a=[g/(1+math.exp(-g))*u for g,u in zip(a[:inner],a[inner:])]
        a=norm(project(a,down,inner),postm,5**-1.5)
        out.append([a+b for a,b in zip(y,a)])
    return out

HELPERS = '''
#use plamo-math::Buffer;
#use plamo-math::upload;
#use plamo-math::download;
#use plamo-math::free;
#use plamo-math::ops::require;
#use plamo-math::ops::project_checked;
#use plamo-math::ops::rotate_checked;
#use plamo-math::ops::attention_checked;
#use plamo-math::block::Cache;
#use plamo-math::block::Weights;
#use plamo-math::block::Block;
#use plamo-math::block::cache_new;
#use plamo-math::block::cache_free;
#use plamo-math::block::cache_reset;
#use plamo-math::block::cache_position;
#use plamo-math::block::cached_attention_checked;
#use plamo-math::block::block_new_checked;
#use plamo-math::block::block_step_checked;
#use plamo-math::block::block_free;
#use plamo-math::block::weights_free;
#fn rejected : (r : Result Buffer ()) -> () #with IO {
 #match r { Result::err _ _ _ => (), Result::ok _ _ b => { #let _ <- free b; #let _ <- IO::panic "invalid inference accepted"; }, }
}
#fn rejected_cache : (r : Result Cache ()) -> () #with IO {
 #match r { Result::err _ _ _ => (), Result::ok _ _ c => { #let _ <- cache_free c; #let _ <- IO::panic "invalid cache accepted"; }, }
}
#fn cached : (r : Result Cache ()) -> Cache #with IO {
 #match r { Result::ok _ _ b => b, Result::err _ _ _ => { #let _ <- IO::panic "valid cache rejected"; }, }
}
#fn blocked : (r : Result Block Weights) -> Block #with IO {
 #match r { Result::ok _ _ b => b, Result::err _ _ w => { #let _ <- weights_free w; #let _ <- IO::panic "valid block rejected"; }, }
}
#fn inspect : (b : Buffer) -> Buffer #with IO {
 #let (b,n) = plamo-math::ops::length b;
 #let (b,host) <- download b; #let _ <- compare_host host n; b
}
#fn require_true : (b : bool) -> () #with IO {
 #if bool_not b { #let _ <- IO::panic "inference state mismatch"; }; ()
}
'''

def prepare(name,cli):
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('workspace name')
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    members=['plamo-math','plamo-weights','inference-check','rope-check']
    for pkg in members[:2]:shutil.copytree(ROOT/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':members}})+'\n')
    helpers=(ROOT/'fixtures/math_fixture.fe').read_text()
    stats={'source_revision':REVISION,'table_tolerance':'3e-6 + 2e-5*abs(expected)',
           'inference_tolerance':'5e-5 + 8e-5*abs(expected)','allocations':0,'launches':0,'values':0}
    def package(name,body,cuda):
        p=d/name;(p/'src').mkdir(parents=True)
        manifest={'name':name,'native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']}
        if cuda:manifest['native-libraries']=['cuda']
        (p/'neco-package.json').write_text(json.dumps(manifest)+'\n')
        (p/'src/main.fe').write_text(body)
    cpu=[];records=[]
    for full in (False,True):
        for pos,rows in ((0,2),(2047,3),(4096,1),(32767,1)):
            expected=table(range(pos,pos+rows),full);records+=expected
            cpu.append(f'''#let r = plamo-math::rope::table_checked {pos}i32 {rows}i32 {str(full).lower()};
#let a <- #match r {{ Result::ok _ _ a => a, Result::err _ _ _ => {{ #let _ <- IO::panic "table rejected"; }}, }};
#let _ <- compare_host a {len(expected)}i32;
''')
    for start,rows in ((-1,1),(32768,1),(32767,2),(0,0),(0,2147483647),(2147483647,2147483647)):
        cpu.append(f'''#let r = plamo-math::rope::table_checked {start}i32 {rows}i32 false;
#let _ <- #match r {{ Result::err _ _ _ => (), Result::ok _ _ a => {{ array_free a; #let _ <- IO::panic "table invalid accepted"; }}, }};
''')
    package('rope-check',helpers+'\n#entrypoint main;\n#fn main : () #with IO {\n'+''.join(cpu)+' ()\n}\n',False)
    (d/'table.bin').write_bytes(struct.pack('<'+'f'*len(records),*records));stats['table_values']=len(records)
    rng=random.Random(30411);data=[];code=[]
    for cap,window,layer in ((0,1,0),(2147483647,1,0),(1,0,0),(1,2,0),(1,1,-1),(1,1,16),(1,2147483647,7)):
        code.append(f'#let bad <- cache_new {cap}i32 {window}i32 {layer}i32; #let _ <- rejected_cache bad;\n')
    def values(n,scale=0.3):return [bf16(rng.uniform(-scale,scale)) for _ in range(n)]
    def read(var,vs):
        data.extend(vs);code.append(f'#let host <- read_array {len(vs)}i32; #let {var} <- upload host;\n');stats['allocations']+=1
    def compare(var,expected):
        data.extend(expected);code.append(f'#let {var} <- inspect {var};\n');stats['values']+=len(expected)
    def discard(var):code.append(f'#let _ <- free {var};\n')
    # Non-square matrices, multi-row, real projection input widths. All normal
    # invocations preserve their input owners and run twice after rejections.
    for rows,ins,outs in ((3,7,11),(2,31,3),(2,32,4),(2,33,5),(1,1536,19),(1,6144,3),(1,12288,1)):
        x=values(rows*ins);w=values(outs*ins,0.02);read('x',x);read('w',w)
        code.append(f'#let (x,w,bad) <- project_checked x w 2147483647i32 {ins}i32 {outs}i32; #let _ <- rejected bad;\n')
        for r,iw,ow in ((rows,2147483647,outs),(rows,ins,2147483647),(rows,ins+1,outs)):
            code.append(f'#let (x,w,bad) <- project_checked x w {r}i32 {iw}i32 {ow}i32; #let _ <- rejected bad;\n')
        expected=sum((project(x[r*ins:(r+1)*ins],w,ins) for r in range(rows)),[])
        for _ in range(2):
            code.append(f'#let (x,w,r) <- project_checked x w {rows}i32 {ins}i32 {outs}i32; #let out <- require r;\n')
            compare('out',expected);discard('out');stats['allocations']+=1;stats['launches']+=1
        discard('x');discard('w')
    # Direct full-prefix (both masks, absolute nonzero tables) vs mathematical
    # attention; high-score singleton masking excludes every competing score.
    attention_cases = (
        (False, 0, 4, 0.4, 9, 9),
        (True, 2047, 9, 0.4, 9, 9),
        (False, 4096, 1, 80, 9, 9),
        # Include the dispatch boundary, causal tail alignment, partial CTAs,
        # sliding windows, and a large full-attention row.
        (False, 3, 63, 0.4, 3, 63),
        (True, 0, 64, 0.4, 4, 64),
        (False, 32, 64, 0.4, 3, 65),
        (False, 25, 64, 0.4, 5, 143),
        (False, 31, 63, 0.4, 4, 143),
        (True, 17, 257, 0.4, 3, 257),
        (True, 0, 2048, 0.4, 2, 2048),
    )
    for full, start, window, scale, rows, used in attention_cases:
        heads = 2
        q=values(rows*heads*128,scale);k=values(used*128,scale);v=values(used*128)
        tab=table(range(start,start+used),full)
        expected=attention(rotate(q,tab,rows,heads),rotate(k,tab,used,1),v,rows,heads,used,window)
        read('q',q);read('k',k);read('v',v)
        code.append(f'''#let host <- #match plamo-math::rope::table_checked {start}i32 {used}i32 {str(full).lower()} {{ Result::ok _ _ a => a, Result::err _ _ _ => {{ #let _ <- IO::panic "table"; }}, }};
#let table <- upload host;
#let (q,table,r) <- rotate_checked q table {rows}i32 {heads}i32 0i32; #let qr <- require r;
#let (k,table,r) <- rotate_checked k table {used}i32 1i32 0i32; #let kr <- require r;
#let (qr,kr,v,bad) <- attention_checked qr kr v {used+1}i32 {heads}i32 {used}i32 {window}i32; #let _ <- rejected bad;
#let (qr,kr,v,bad) <- attention_checked qr kr v {rows}i32 {heads}i32 {used}i32 0i32; #let _ <- rejected bad;
#let (qr,kr,v,r) <- attention_checked qr kr v {rows}i32 {heads}i32 {used}i32 {window}i32; #let out <- require r;
''')
        compare('out',expected)
        for var in ('q','k','v','table','qr','kr','out'):discard(var)
        stats['allocations']+=6;stats['launches']+=5
    # One complete decoder block, repeated A -> B -> A with reset, fresh cache,
    # invalid position and shape then valid reuse. Tiny geometry retains true
    # head dimension 128 and combined gate/up/projection layouts.
    for layer in (0,7):
        hidden=7;heads=2;inner=9;full=layer==7;window=4 if not full else 12
        shapes=[hidden,(heads*128+256)*hidden,128,128,hidden*heads*128,hidden,hidden,2*inner*hidden,hidden*inner,hidden]
        w=[values(n,0.08) for n in shapes]
        for var,vs in zip('abcdefghij',w):read(var,vs)
        code.append(f'''#let weights = Weights::weights a b c d e f g h i j;
#let weights <- #match block_new_checked weights 2147483647i32 2i32 9i32 {layer}i32 {{ Result::err _ _ w => w, Result::ok _ _ b => {{ #let _ <- block_free b; #let _ <- IO::panic "geometry accepted"; }}, }};
#let block <- blocked (block_new_checked weights 7i32 2i32 9i32 {layer}i32);
#let result <- cache_new 12i32 4i32 {layer}i32; #let cache <- cached result;
''')
        stats['allocations']+=3;stats['launches']+=1
        a=[values(hidden,1.2) for _ in range(9)];b=[values(hidden,1.2) for _ in range(2)]
        for sequence in (a,b,a):
            # Each expected output recomputes the complete prefix independently.
            expected=block_reference(sequence,w,hidden,heads,inner,full,window)
            for pos,(x,out) in enumerate(zip(sequence,expected)):
                read('x',x)
                code.append(f'''#let (block,cache,x,bad) <- block_step_checked block cache x -1i32; #let _ <- rejected bad;
#let (block,cache,x,bad) <- block_step_checked block cache x {pos+1}i32; #let _ <- rejected bad;
#let (block,cache,x,r) <- block_step_checked block cache x {pos}i32; #let out <- require r;
#let (cache,pos) = cache_position cache; #let _ <- require_true (i32_eq pos {pos+1}i32);
''')
                compare('out',out);discard('x');discard('out');stats['allocations']+=23;stats['launches']+=23
            code.append('#let cache <- cache_reset cache;\n');stats['allocations']+=2
        # Wrong input length, followed by valid first token, checks rejection does
        # not advance the now-reset cache. Different full/local cache rejected.
        read('x',values(8));code.append('#let (block,cache,x,bad) <- block_step_checked block cache x 0i32; #let _ <- rejected bad;\n');discard('x')
        code.append('#let _ <- cache_free cache; #let _ <- block_free block;\n')
    # Direct cache checked full capacity exhaustion (must not overwrite K/V).
    for full in (False,True):
        read('q',values(256));read('k',values(128));read('v',values(128))
        code.append(f'#let result <- cache_new 1i32 1i32 {7 if full else 0}i32; #let cache <- cached result;\n');stats['allocations']+=3;stats['launches']+=1
        code.append(f'#let (cache,q,k,v,bad) <- cached_attention_checked cache q k v 2i32 0i32 {15 if full else 1}i32; #let _ <- rejected bad;\n')
        code.append(f'#let (cache,q,k,v,r) <- cached_attention_checked cache q k v 2i32 0i32 {7 if full else 0}i32; #let out <- require r;\n')
        # A one-key attention is exactly repeated V, regardless of rotary scores.
        expected=data[-128:]*2;compare('out',expected);discard('out');stats['allocations']+=7;stats['launches']+=7
        if full:
            code.append('#let (cache,q,k,v,bad) <- cached_attention_checked cache q k v 2i32 1i32 7i32; #let _ <- rejected bad;\n')
        else:
            code.append('#let (cache,q,k,v,r) <- cached_attention_checked cache q k v 2i32 1i32 0i32; #let out <- require r;\n')
            compare('out',expected);discard('out');stats['allocations']+=7;stats['launches']+=7
        code.append('#let _ <- cache_free cache;\n')
        for var in ('q','k','v'):discard(var)
    gpuhelpers=helpers.replace('0.000003f32','0.00005f32').replace('0.00002f32','0.00008f32')+HELPERS
    prefix='''#entrypoint main;
#fn main : () #with IO {
 #let s <- IO::cu_init 0i32; #let _ <- check s;
 #let (s,device) <- IO::cu_device_get 0i32; #let _ <- check s;
 #let (s,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check s;
'''
    package('inference-check',gpuhelpers+prefix+''.join(code)+'#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()\n}\n',True)
    (d/'input.bin').write_bytes(struct.pack('<'+'f'*len(data),*map(f32,data)))
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    for pkg in ('rope-check','inference-check'):
        subprocess.run([str(cli),'build',str(d/pkg)],check=True,timeout=600)
    print(d,flush=True);print(json.dumps(stats),flush=True)
    return d

def execute(d,cpu=False,observer=None,report=None,timeout=180):
    if not 0 < timeout <= 180:raise ValueError("child timeout must be 1..180s")
    env=os.environ.copy()
    if observer:
        if cpu:raise ValueError('CPU mode has no CUDA observer')
        if not report:raise ValueError('observer requires report')
        if os.path.lexists(report):raise FileExistsError(report)
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(report.resolve()))
    with (d/('table.bin' if cpu else 'input.bin')).open('rb') as source:
        subprocess.run([str(d/('rope-check' if cpu else 'inference-check')/'.neco/main')],stdin=source,env=env,check=True,timeout=timeout)
    if observer:
        actual=json.loads(report.read_text());stats=json.loads((d/'expectations.json').read_text())
        assert actual['live_bytes']==0 and actual['allocations']==actual['frees'],actual
        assert actual['allocations']==stats['allocations'],(actual,stats)
        assert actual['launches']==stats['launches'],(actual,stats)
        print(json.dumps(actual),flush=True)
    print('CPU RoPE passed' if cpu else 'GPU inference block/attention/rejection/reset passed',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--cli',type=Path);p.add_argument('--name')
    p.add_argument('--run',type=Path);p.add_argument('--cpu',action='store_true')
    p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path);p.add_argument('--timeout',type=int,default=180);a=p.parse_args()
    if a.run:execute(a.run.resolve(),a.cpu,a.observer,a.report,a.timeout)
    elif a.cli and a.name:prepare(a.name,a.cli.resolve())
    else:p.error('use --cli CLI --name FRESH or --run WORKSPACE [--cpu]')
