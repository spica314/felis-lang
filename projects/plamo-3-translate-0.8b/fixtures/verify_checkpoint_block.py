"""Explicit fixed-checkpoint F32 block check, independent stdlib CPU oracle.

--prepare verifies pinned sources, builds expected block outputs and compiles
without CUDA. --run requires an allocated GPU and explicit CUDA permission.
Tests layers 0 and 7 separately, not a model session or logits. Full strict
checkpoint loader supplies real resident weights. Inputs are checkpoint embedding
rows; expected computations use Python double math on exact BF16 values.
"""
import argparse
from array import array
import json
import os
from pathlib import Path
import shutil
import struct
import subprocess
import sys
from contract_tools import ROOT, real_directory, pins, verify_file
from verify_inference import block_reference, HELPERS, f32

SUFFIXES=('pre_mixer_norm.weight','mixer.qkv_proj.weight','mixer.q_norm.weight',
          'mixer.k_norm.weight','mixer.o_proj.weight','post_mixer_norm.weight',
          'pre_mlp_norm.weight','mlp.gate_up_proj.weight','mlp.down_proj.weight','post_mlp_norm.weight')

def read_bf16(f,start,elements):
    f.seek(19208+start);raw=f.read(elements*2)
    if len(raw)!=elements*2:raise ValueError('short checkpoint')
    out=bytearray(elements*4);out[2::4]=raw[0::2];out[3::4]=raw[1::2]
    a=array('f');a.frombytes(out)
    if sys.byteorder!='little':a.byteswap()
    return a

def prepare(name,cli):
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('workspace name')
    for name_source in ('model.safetensors','modeling_plamo.py'):
        verify_file(ROOT/'.local'/name_source,pins()['files'][name_source])
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    for pkg in ('plamo-math','plamo-weights'):shutil.copytree(ROOT/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    p=d/'checkpoint-block-check';(p/'src').mkdir(parents=True)
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-math','plamo-weights','checkpoint-block-check']}})+'\n')
    (p/'neco-package.json').write_text(json.dumps({'name':'checkpoint-block-check','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True},'plamo-weights':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    helpers=(ROOT/'fixtures/math_fixture.fe').read_text().replace('0.000003f32','0.0005f32').replace('0.00002f32','0.0003f32')+HELPERS
    helpers+='''#use std_core::path::pathbuf_new;
#use std_core::path::pathbuf_push;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#fn model_path : (unit : ()) -> std_core::path::PathBuf {
 #let p = pathbuf_new 64i32;
 #let text = string_from_static "projects/plamo-3-translate-0.8b/.local/model.safetensors";
 #let (p,text) = pathbuf_push p text; string_free text; p
}
#use plamo-math::weights::load_block_checked;
#entrypoint main;
#fn main : () #with IO {
 #let s <- IO::cu_init 0i32; #let _ <- check s;
 #let (s,device) <- IO::cu_device_get 0i32; #let _ <- check s;
 #let (s,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check s;
'''
    schema=json.loads((ROOT/'weight-schema.json').read_text())['tensors'];data=[];code=[]
    stats={'layers':[0,7],'input_embedding_ids':[1,400,900],'passes':2,'values':0,
           'tolerance':'5e-4 + 3e-4*abs(expected)','oracle':'Python double math/struct, exact BF16 checkpoint values',
           'allocations':0,'launches':0,'checkpoint_sha256':pins()['files']['model.safetensors']['sha256']}
    with (ROOT/'.local/model.safetensors').open('rb') as f:
        embed=schema['model.embed_tokens.weight']['data_offsets'][0]
        inputs=[read_bf16(f,embed+id*1536*2,1536) for id in stats['input_embedding_ids']]
        for layer in stats['layers']:
            weights=[]
            for suffix in SUFFIXES:
                spec=schema[f'model.layers.layers.{layer}.{suffix}'];start,end=spec['data_offsets']
                weights.append(read_bf16(f,start,(end-start)//2))
            expected=block_reference(inputs,weights,1536,16,6144,layer==7,2048)
            del weights
            full=str(layer==7).lower()
            code.append(f'''#let loaded <- load_block_checked (model_path ()) {layer}i32;
#let block <- #match loaded {{ Result::ok _ _ b => b, Result::err _ _ _ => {{ #let _ <- IO::panic "checkpoint block load failed"; }}, }};
#let result <- plamo-math::block::model_cache_new {layer}i32 2048i32; #let cache <- cached result;
''')
            # Ten resident weights plus K/V and retained RoPE table.
            stats['allocations']+=13;stats['launches']+=1
            for _ in range(2):
                for pos,(x,y) in enumerate(zip(inputs,expected)):
                    data+=x;data+=list(map(f32,y))
                    code.append(f'''#let host <- read_array 1536i32; #let x <- upload host;
#let (block,cache,x,r) <- block_step_checked block cache x {pos}i32; #let out <- require r;
#let out <- inspect out; #let _ <- free out; #let _ <- free x;
''')
                    stats['allocations']+=30;stats['launches']+=23;stats['values']+=1536
                code.append('#let cache <- cache_reset cache;\n');stats['allocations']+=2
            code.append('#let _ <- cache_free cache; #let _ <- block_free block;\n')
    code.append('#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()\n}\n')
    (p/'src/main.fe').write_text(helpers+''.join(code))
    (d/'input.bin').write_bytes(struct.pack('<'+'f'*len(data),*data))
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    subprocess.run([str(cli),'build',str(p)],check=True,timeout=600)
    print(d,flush=True);print(json.dumps(stats),flush=True)

def execute(d,observer=None,report=None):
    env=os.environ.copy()
    if observer:
        if not report:raise ValueError('report required')
        if os.path.lexists(report):raise FileExistsError(report)
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(report.resolve()))
    with (d/'input.bin').open('rb') as source:
        subprocess.run([str(d/'checkpoint-block-check/.neco/main')],stdin=source,env=env,check=True,timeout=600,cwd=ROOT.parents[1])
    if observer:
        a=json.loads(report.read_text());s=json.loads((d/'expectations.json').read_text())
        assert a['live_bytes']==0 and a['allocations']==a['frees'],a
        assert a['allocations']==s['allocations'] and a['launches']==s['launches'],(a,s)
        print(json.dumps(a),flush=True)
    print('fixed-checkpoint individual blocks passed; no full model/logits claim',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--cli',type=Path);p.add_argument('--name')
    p.add_argument('--run',type=Path);p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path);a=p.parse_args()
    if a.run:execute(a.run.resolve(),a.observer,a.report)
    elif a.cli and a.name:prepare(a.name,a.cli.resolve())
    else:p.error('use --cli CLI --name FRESH or --run WORKSPACE')
