"""Explicit BF16 Tensor Core projection oracle; preparation is CPU only.

GPU execution uses verify_packed_projection.execute and requires a GPU grant.
The independent expected dot uses full F32 activation and Python double sums.
"""
import argparse
import json
import math
from pathlib import Path
import shutil
import struct
import subprocess
from contract_tools import ROOT, real_directory
from verify_packed_projection import EXTRA, execute


def f32(x):
    return struct.unpack('<f', struct.pack('<f', x))[0]


def prepare(name, cli):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('fresh workspace name required')
    d = real_directory(ROOT/'.local', create=True)/name
    d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    for pkg in ('plamo-math', 'plamo-weights'):
        shutil.copytree(ROOT/pkg, d/pkg, ignore=shutil.ignore_patterns('.neco'))
    members = ['plamo-math', 'plamo-weights', 'packed-gpu']
    (d/'neco-package.json').write_text(json.dumps({'workspace': {'members': members}})+'\n')
    helpers = (ROOT/'fixtures/math_fixture.fe').read_text()+EXTRA+'''
#fn zeros : (n : i32) -> ArrayVL f32 {
 #loop (a : ArrayVL f32 = arrayvl_new f32 n) (i : i32 = 0i32) {
 #if i32_lt i n { #continue (array_set a i 0.0f32) (i32_add i 1i32); } #else { #break a; }; }
}
'''
    gpu = '''#let s <- IO::cu_init 0i32; #let _ <- check s;
#let (s,dev) <- IO::cu_device_get 0i32; #let _ <- check s;
#let (s,ctx) <- IO::cu_ctx_create_v2 0i32 dev; #let _ <- check s;
'''
    data = bytearray()
    # Odd/tile boundaries, decode M=1, multiple M/N/K tiles, cancellation/signs.
    cases = [(1,1,1),(1,15,7),(1,16,8),(2,17,9),(15,31,15),
             (16,32,16),(17,33,17),(1,129,33),(1,1536,16),
             (1,16,32),(1,32,48),(1,32,64),(2,16,32),
             (1,64,32),(1,256,64)]
    # Cover one and multiple four-warp CTAs, a tiled N8-only width, and
    # tiled multirow fallback. The original cases still exercise row-major.
    down_cases = {(1,16,32),(1,64,32),(1,256,64)}
    tiled_cases = {(1,16,32),(1,32,48),(1,32,64),(2,16,32)} | down_cases
    peak = 0
    count = 0
    for rows, wi, wo in cases:
        down = (rows, wi, wo) in down_cases
        route = ('tensor_down_project_checked x w' if down else
                 f'tensor_project_checked x w {rows}i32')
        x = [f32(math.sin(i*1.17+.13)+.1*math.cos(i*.31)) for i in range(rows*wi)]
        if wi == 17:
            # Explicit halfway ties exercise even/odd BF16 mantissas and signs.
            x[:8] = [struct.unpack('<f',struct.pack('<I',b))[0] for b in
                     (0x3f808000,0x3f818000,0xbf808000,0xbf818000,0,0x80000000,0x3f7f8000,0xbf7f8000)]
        w = [(-1 if i%3 else 1)*(1+(i%7)/8)*2.0**((i*11%9)-8) for i in range(wi*wo)]
        expected = [math.fsum(x[r*wi+j]*w[o*wi+j] for j in range(wi))
                    for r in range(rows) for o in range(wo)]
        for vals in (x,w,expected,expected):
            data += struct.pack('<'+'f'*len(vals),*vals)
        gpu += f'''#let a <- read_array {rows*wi}i32; #let x <- plamo-math::upload a;
#let a <- read_array {wi*wo}i32;
'''
        if (rows, wi, wo) in tiled_cases:
            gpu += f'''#let source <- plamo-math::upload a;
#let (source,r) <- plamo-math::packed::pack_expanded_bf16 source {wi}i32 {wo}i32;
#let _ <- plamo-math::free source;
#let w <- #match r {{
Result::ok _ _ w => w, Result::err _ _ _ => {{ #let _ <- IO::panic "device packing failed"; }}, }};
'''
        else:
            gpu += f'''#let (a,r) = plamo-math::packed::pack_checked a {wi}i32 {wo}i32;
array_free a; #let host <- packed r; #let w <- plamo-math::packed::upload host;
'''
        for rr, ii, oo in ((0,wi,wo),(-1,wi,wo),(4097,wi,wo),(rows,0,wo),(rows,wi,0),(rows,wi+1,wo),(rows,wi,wo+1),(2147483647,2147483647,2147483647)):
            gpu += f'''#let (x,w,r) <- plamo-math::packed::tensor_project_checked x w {rr}i32 {ii}i32 {oo}i32;
#let _ <- rejected r;
'''
        if down:
            for ii, oo in ((0, wo), (wi, 0), (wi + 1, wo), (wi, wo + 1)):
                gpu += f'''#let (x,w,r) <- plamo-math::packed::{route} {ii}i32 {oo}i32;
#let _ <- rejected r;
'''
        for _ in range(2):
            gpu += f'''#let (x,w,r) <- plamo-math::packed::{route} {wi}i32 {wo}i32;
#let out <- plamo-math::ops::require r; #let (out,a) <- plamo-math::download out;
#let _ <- compare_host a {rows*wo}i32; #let _ <- plamo-math::free out;
'''
        gpu += '#let _ <- plamo-math::free x; #let _ <- plamo-math::packed::free w;\n'
        packed_bytes = ((wi*wo+1)//2)*4
        peak=max(peak,len(x)*16+packed_bytes+rows*wo*4)
        if (rows, wi, wo) in tiled_cases:
            peak = max(peak, len(x)*4 + len(w)*4 + packed_bytes)
        count += rows*wo*2
    # Checked gate installation: wrong shape and duplicate installation preserve
    # the block and supplied weight. No kernel is launched by installation.
    gpu += """#let a <- plamo-math::upload (array_set (arrayvl_new f32 1i32) 0i32 0.0f32);
"""
    for var,n in [('b',384),('c',128),('d',128),('e',128),('f',1),('g',1),('h',2),('i',1),('j',1)]:
        gpu += f'#let {var} <- plamo-math::upload (zeros {n}i32);\n'
    gpu += """#let block <- #match plamo-math::block::block_new_checked (plamo-math::block::Weights::weights a b c d e f g h i j) 1i32 1i32 1i32 0i32 {
Result::ok _ _ block => block, Result::err _ _ ws => { #let _ <- plamo-math::block::weights_free ws; #let _ <- IO::panic "gate test block rejected"; }, };
"""
    for index,wo in enumerate((1,2,2)):
        gpu += f"""#let host = zeros {wo}i32;
#let (host,r) = plamo-math::packed::pack_checked host 1i32 {wo}i32;
array_free host; #let host <- packed r; #let gate <- plamo-math::packed::upload host;
"""
        if index == 1:
            gpu += """#let block <- #match plamo-math::block::with_tensor_gate_checked block gate {
Result::ok _ _ block => block, Result::err _ _ (block,gate) => { #let _ <- plamo-math::block::block_free block; #let _ <- plamo-math::packed::free gate; #let _ <- IO::panic "valid gate rejected"; }, };
"""
        else:
            gpu += """#let (block,gate) <- #match plamo-math::block::with_tensor_gate_checked block gate {
Result::err _ _ owners => owners, Result::ok _ _ block => { #let _ <- plamo-math::block::block_free block; #let _ <- IO::panic "invalid gate accepted"; }, };
#let _ <- plamo-math::packed::free gate;
"""
    gpu += '#let _ <- plamo-math::block::block_free block;\n'
    gpu += '#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s;\n'
    p=d/'packed-gpu'; (p/'src').mkdir(parents=True)
    (p/'neco-package.json').write_text(json.dumps({'name':'packed-gpu','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    (p/'src/main.fe').write_text(helpers+'\n#entrypoint main;\n#fn main : () #with IO {\n'+gpu+' ()\n}\n')
    (d/'gpu.bin').write_bytes(data)
    allocations = 6*len(cases)+13+len(tiled_cases)
    stats={'gpu_cases':cases,'tiled_cases':sorted(tiled_cases),'down_cases':sorted(down_cases),'values':count,'allocations':allocations,'frees':allocations,
           'launches':4*len(cases)+len(tiled_cases),'uploads':2*len(cases)+13,'downloads':2*len(cases),'peak_bytes':peak,
           'tolerance':'3e-6 + 2e-5*abs(expected)','oracle':'Python full F32 activation double dot; exact BF16 weights',
           'gate_install_rejections':2,'session_integration':False,'dtype':'BF16 hi/mid/lo activation x BF16 -> F32 accumulation/output'}
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    subprocess.run([str(cli),'build',str(p)],check=True,timeout=120)
    # Require the actual MMA opcode in the artifact loaded by the test binary.
    binary=(p/'.neco/main').read_bytes()
    assert b'mma.sync.aligned.m16n8k16.row.col.f32.bf16.bf16.f32' in binary
    print(d,flush=True)
    return d


if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--cli',type=Path);p.add_argument('--name');p.add_argument('--run',type=Path)
    p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path)
    a=p.parse_args()
    if a.run: execute(a.run.resolve(),True,a.observer,a.report)
    elif a.cli and a.name: prepare(a.name,a.cli.resolve())
    else: p.error('use --cli CLI --name FRESH or --run WORKSPACE')
