"""Standalone lossless BF16 projection owner checks (no session integration).

Prepare/--cpu use no CUDA. --gpu needs a device grant and elevated permission.
Fresh workspaces only. Python struct supplies packed-bit and numerical oracles.
"""
import argparse
import json
import math
import os
from pathlib import Path
import shutil
import struct
import subprocess
from contract_tools import ROOT, real_directory


def word(bits):
    return struct.unpack('<f', struct.pack('<I', bits))[0]


def signed(bits):
    return bits if bits < 2**31 else bits - 2**32


EXTRA = '''
#use std_core::primitive::i32::i32_bits_from_f32;
#use std_core::primitive::f32::f32_from_bits_i32;
#use std_core::primitive::u32::u32_from_i32;
#use std_core::primitive::u32::u32_eq;
#use plamo-math::packed::HostWeight;
#use plamo-math::packed::Weight;
#fn packed : (r : Result HostWeight ()) -> HostWeight #with IO {
 #match r { Result::ok _ _ w => w, Result::err _ _ _ => { #let _ <- IO::panic "pack rejected"; }, }
}
#fn pack_rejected : (r : Result HostWeight ()) -> () #with IO {
 #match r { Result::err _ _ _ => (), Result::ok _ _ w => { plamo-math::packed::host_free w; #let _ <- IO::panic "invalid pack accepted"; }, }
}
#fn rejected : (r : Result plamo-math::Buffer ()) -> () #with IO {
 #match r { Result::err _ _ _ => (), Result::ok _ _ b => { #let _ <- plamo-math::free b; #let _ <- IO::panic "invalid project accepted"; }, }
}
#fn exact : (a : ArrayVL f32) -> (b : ArrayVL f32) -> (n : i32) -> (ArrayVL f32,ArrayVL f32) #with IO {
 #loop (a : ArrayVL f32 = a) (b : ArrayVL f32 = b) (i : i32 = 0i32) {
 #if i32_lt i n { #let (a,x) = array_get a i; #let (b,y) = array_get b i;
 #if bool_not (i32_eq (i32_bits_from_f32 x) (i32_bits_from_f32 y)) { #let _ <- IO::panic "exact bits differ"; };
 #continue a b (i32_add i 1i32);
 } #else { #break (a,b); }; }
}
'''


def prepare(name, cli, input_mode="rounded"):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('fresh workspace name required')
    d = real_directory(ROOT/'.local', create=True)/name
    d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    members = ['plamo-math', 'plamo-weights', 'packed-cpu', 'packed-gpu']
    for pkg in members[:2]:
        shutil.copytree(ROOT/pkg, d/pkg, ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace': {'members': members}})+'\n')
    helpers = (ROOT/'fixtures/math_fixture.fe').read_text()+EXTRA
    # Every finite BF16 bit pattern, including signed zeros/subnormals/extremes.
    bits = [i << 16 for i in range(65536) if (i >> 7) & 255 != 255]
    assert len(bits) == 65280
    cpu_data = bytearray(struct.pack('<'+'I'*len(bits), *bits))
    packed_words = [(bits[i] >> 16) | bits[i+1] for i in range(0, len(bits), 2)]
    cpu_data += struct.pack('<'+'I'*len(packed_words), *packed_words)
    cpu = '''#let a <- read_array 65280i32;
#let (a,r) = plamo-math::packed::pack_checked a 256i32 255i32;
#let w <- packed r;
#let (w,b) = plamo-math::packed::host_unpack w;
#let (a,b) <- exact a b 65280i32; array_free a; array_free b;
#let expected <- read_array 32640i32;
#let (w,expected) <- #loop (w : HostWeight = w) (expected : ArrayVL f32 = expected) (i : i32 = 0i32) {
 #if i32_lt i 32640i32 { #let (w,r) = plamo-math::packed::host_word w i;
 #let v <- #match r { Result::ok _ _ v => v, Result::err _ _ _ => { #let _ <- IO::panic "missing packed word"; }, };
 #let (expected,e) = array_get expected i;
 #if bool_not (u32_eq v (u32_from_i32 (i32_bits_from_f32 e))) { #let _ <- IO::panic "packed oracle differs"; };
 #continue w expected (i32_add i 1i32);
 } #else { #break (w,expected); }; }; plamo-math::packed::host_free w; array_free expected;
'''
    for n in (1, 3, 31, 33, 129):
        # Cross-word ordering and zero padding on the final odd logical element.
        vals = [((i*193+32768) % 65280) << 16 for i in range(n)]
        vals = [b if b & 0x7f800000 != 0x7f800000 else 0 for b in vals]
        cpu_data += struct.pack('<'+'I'*n, *vals)
        cpu += f'''#let a <- read_array {n}i32;
#let (a,r) = plamo-math::packed::pack_checked a {n}i32 1i32;
#let w <- packed r; #let (w,b) = plamo-math::packed::host_unpack w;
#let (a,b) <- exact a b {n}i32; array_free a; array_free b;
#let (w,r) = plamo-math::packed::host_word w {n//2}i32;
#let last <- #match r {{ Result::ok _ _ v => v, Result::err _ _ _ => {{ #let _ <- IO::panic "missing odd word"; }}, }};
#if bool_not (u32_eq last {vals[-1] >> 16}u32) {{ #let _ <- IO::panic "odd padding differs"; }};
plamo-math::packed::host_free w;
'''
    invalid = [0x3f800001, 0x80000001, 0x00000001, 0x7f800000, 0xff800000,
               0x7fc00000, 0x7f810000, 0xffc10000]
    for b in invalid:
        cpu += f'''#let a = array_set (arrayvl_new f32 1i32) 0i32 (f32_from_bits_i32 {signed(b)}i32);
#let (a,r) = plamo-math::packed::pack_checked a 1i32 1i32;
#let _ <- pack_rejected r; array_free a;
'''
    for wi, wo in ((0,1),(-1,1),(1,0),(12289,1),(1,12289),(2147483647,2147483647),(2,1)):
        cpu += f'''#let a = array_set (arrayvl_new f32 1i32) 0i32 1.0f32;
#let (a,r) = plamo-math::packed::pack_checked a {wi}i32 {wo}i32;
#let _ <- pack_rejected r;
#let (a,r) = plamo-math::packed::pack_checked a 1i32 1i32;
#let w <- packed r; plamo-math::packed::host_free w; array_free a;
'''
    gpu_data = bytearray()
    order_sensitive = 0
    f32 = lambda v: struct.unpack("<f", struct.pack("<f", v))[0]
    gpu = '''#let s <- IO::cu_init 0i32; #let _ <- check s;
#let (s,dev) <- IO::cu_device_get 0i32; #let _ <- check s;
#let (s,ctx) <- IO::cu_ctx_create_v2 0i32 dev; #let _ <- check s;
'''
    cases = [(2,1,1),(2,3,3),(1,31,5),(2,32,3),(2,33,5),(1,127,3),(2,128,5),(2,129,3)]
    for rows, wi, wo in cases:
        if input_mode == 'dyadic':
            x = [((i*17 % 31)-15)/16 for i in range(rows*wi)]
            w = [((i*13 % 29)-14)/32 for i in range(wi*wo)]
        else:
            # Non-dyadic F32 inputs; exact BF16 weights with signs/exponent gaps.
            x = [f32(math.sin(i*1.17+0.13)+0.1*math.cos(i*0.31)) for i in range(rows*wi)]
            w = [(-1 if i%3 else 1)*(1+(i%7)/8)*2.0**((i*11%9)-8) for i in range(wi*wo)]
        expected = [math.fsum(x[r*wi+j]*w[o*wi+j] for j in range(wi)) for r in range(rows) for o in range(wo)]
        # Diagnostic proves these inputs distinguish accumulation orders. The
        # actual oracle above is an independent double sum, not this simulation.
        for r in range(rows):
            for o in range(wo):
                products = [f32(x[r*wi+j]*w[o*wi+j]) for j in range(wi)]
                sequential = 0.0
                for value in products: sequential = f32(sequential+value)
                lanes=[]
                for lane in range(32):
                    value=0.0
                    for j in range(lane,wi,32): value=f32(value+products[j])
                    lanes.append(value)
                cooperative=0.0
                for value in lanes: cooperative=f32(cooperative+value)
                order_sensitive += sequential != cooperative
        gpu_data += struct.pack('<'+'f'*len(x), *x)
        gpu_data += struct.pack('<'+'f'*len(w), *w)
        gpu_data += struct.pack('<'+'f'*(len(expected)*2), *(expected*2))
        gpu += f'''#let a <- read_array {rows*wi}i32; #let x <- plamo-math::upload a;
#let a <- read_array {wi*wo}i32;
#let (a,r) = plamo-math::packed::pack_checked a {wi}i32 {wo}i32;
#let host <- packed r; #let w <- plamo-math::packed::upload host;
#let fw <- plamo-math::upload a;
'''
        for rr, ii, oo in ((0,wi,wo),(-1,wi,wo),(4097,wi,wo),(rows,0,wo),(rows,wi,0),(rows,wi+1,wo),(rows,wi,wo+1),(2147483647,2147483647,2147483647)):
            gpu += f'''#let (x,w,r) <- plamo-math::packed::project_checked x w {rr}i32 {ii}i32 {oo}i32; #let _ <- rejected r;
'''
        gpu += f'''#let (x,fw,r) <- plamo-math::ops::project_checked x fw {rows}i32 {wi}i32 {wo}i32;
#let baseline <- plamo-math::ops::require r;
#let (baseline,b) <- plamo-math::download baseline;
'''
        for _ in range(2):
            gpu += f'''#let (x,w,r) <- plamo-math::packed::project_checked x w {rows}i32 {wi}i32 {wo}i32;
#let out <- plamo-math::ops::require r; #let (out,a) <- plamo-math::download out;
#let (a,b) <- exact a b {rows*wo}i32; #let _ <- compare_host a {rows*wo}i32;
#let _ <- plamo-math::free out;
'''
        gpu += '''array_free b; #let _ <- plamo-math::free baseline;
#let _ <- plamo-math::free fw; #let _ <- plamo-math::free x; #let _ <- plamo-math::packed::free w;
'''
    gpu += '#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s;\n'
    for pkg, body in [('packed-cpu',cpu),('packed-gpu',gpu)]:
        p=d/pkg; (p/'src').mkdir(parents=True)
        manifest={'name':pkg,'native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']}
        if pkg=='packed-gpu': manifest['native-libraries']=['cuda']
        (p/'neco-package.json').write_text(json.dumps(manifest)+'\n')
        (p/'src/main.fe').write_text(helpers+'\n#entrypoint main;\n#fn main : () #with IO {\n'+body+' ()\n}\n')
    (d/'cpu.bin').write_bytes(cpu_data); (d/'gpu.bin').write_bytes(gpu_data)
    stats={'input_mode':input_mode,'order_sensitive_values':order_sensitive,'cpu_finite_patterns':65280,'odd_lengths':[1,3,31,33,129], 'invalid_values':len(invalid),'invalid_shapes':7,
           'gpu_cases':cases,'allocations':6*len(cases),'launches':3*len(cases),'uploads':3*len(cases),'downloads':3*len(cases),'peak_bytes':4944,
           'tolerance':'3e-6 + 2e-5*abs(expected), plus exact F32 baseline bits', 'session_integration':False}
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    for pkg in ('packed-cpu','packed-gpu'):
        subprocess.run([str(cli),'build',str(d/pkg)],check=True,timeout=180)
    print(d,flush=True)
    return d


def ownership(workspace, cli):
    manifest=workspace/'neco-package.json'
    doc=json.loads(manifest.read_text())
    cases={
        'packed-drop-host': '#fn invalid : (w : plamo-math::packed::HostWeight) -> () { () }',
        'packed-duplicate-host': '#fn invalid : (w : plamo-math::packed::HostWeight) -> (plamo-math::packed::HostWeight,plamo-math::packed::HostWeight) { (w,w) }',
        'packed-drop-device': '#fn invalid : (w : plamo-math::packed::Weight) -> () { () }',
        'packed-duplicate-device': '#fn invalid : (w : plamo-math::packed::Weight) -> (plamo-math::packed::Weight,plamo-math::packed::Weight) { (w,w) }',
    }
    for name, body in cases.items():
        p=workspace/name; (p/'src').mkdir(parents=True,exist_ok=False)
        (p/'neco-package.json').write_text(json.dumps({'name':name,'native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
        (p/'src/main.fe').write_text(body+'\n#entrypoint main;\n#fn main : () { () }\n')
        doc['workspace']['members'].append(name); manifest.write_text(json.dumps(doc)+'\n')
        result=subprocess.run([str(cli),'build',str(p)],capture_output=True,text=True,timeout=120)
        assert result.returncode and 'ownership:' in result.stderr,(name,result.returncode,result.stderr)
        assert any(x in result.stderr for x in ('not consumed','more than once','already consumed','must be consumed','consumed twice','reused at')),(name,result.stderr)
        print(name+': '+result.stderr.strip(),flush=True)
    print('4 packed ownership rejection checks passed',flush=True)


def execute(d, gpu=False, observer=None, report=None):
    env=os.environ.copy()
    if observer:
        if not gpu or not report: raise ValueError('GPU observer requires report')
        if os.path.lexists(report): raise FileExistsError(report)
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(report.resolve()))
    with (d/('gpu.bin' if gpu else 'cpu.bin')).open('rb') as stream:
        subprocess.run([str(d/('packed-gpu' if gpu else 'packed-cpu')/'.neco/main')],stdin=stream,env=env,check=True,timeout=120)
    if observer:
        actual=json.loads(report.read_text()); expected=json.loads((d/'expectations.json').read_text())
        for key in ('allocations','launches','uploads','downloads','peak_bytes'): assert actual[key]==expected[key],(actual,expected)
        assert actual['allocations']==actual['frees'] and actual['live_bytes']==0,actual
    print('packed GPU checks passed' if gpu else 'packed CPU exact-bit/rejection checks passed',flush=True)


if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--cli',type=Path);p.add_argument('--name');p.add_argument('--run',type=Path)
    p.add_argument('--input-mode',choices=('dyadic','rounded'),default='rounded');p.add_argument('--ownership',type=Path);p.add_argument('--gpu',action='store_true');p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path)
    a=p.parse_args()
    if a.ownership and a.cli: ownership(a.ownership.resolve(),a.cli.resolve())
    elif a.run: execute(a.run.resolve(),a.gpu,a.observer,a.report)
    elif a.cli and a.name: prepare(a.name,a.cli.resolve(),a.input_mode)
    else: p.error('use --cli CLI --name FRESH or --run WORKSPACE [--gpu]')
