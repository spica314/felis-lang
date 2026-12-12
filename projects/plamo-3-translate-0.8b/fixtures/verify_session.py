"""Explicit independent full-prefix oracle for the owned 16-layer F32 session.

Preparation uses only Python stdlib and CPU, never CUDA/framework execution.
--run requires a separately granted GPU interval. Fresh private workspaces only.
"""
import argparse
import hashlib
from array import array
import json
import os
from pathlib import Path
import random
import shutil
import struct
import subprocess
import time
from contract_tools import ROOT, real_directory, pins, verify_file
from verify_inference import block_reference, norm, project, f32, bf16, HELPERS
from verify_checkpoint_block import read_bf16, SUFFIXES

SYNTHETIC_TOLERANCE=(2e-4,3e-4)
CHECKPOINT_TOLERANCE=(2e-3,1e-3)

def oracle(ids,embedding,weights,final,head,hidden,heads,inner,window,layers=False):
    xs=[list(embedding[i*hidden:(i+1)*hidden]) for i in ids]
    traces=[[] for _ in ids]
    for layer,w in enumerate(weights):
        xs=block_reference(xs,w,hidden,heads,inner,layer in (7,15),len(xs) if layer in (7,15) else window)
        if layers:
            for trace,x in zip(traces,xs):trace.extend(x)
    ys=[norm(x,final) for x in xs]
    return [(y,project(y,head,hidden),trace) if layers else (y,project(y,head,hidden)) for y,trace in zip(ys,traces)]


def prepare(name,cli,checkpoint=False,trial=False,generation=False,layers=False,prefix_length=None,tensor_core=False,tensor_down=False):
    tensor_core = tensor_core or tensor_down
    if prefix_length is not None and (not checkpoint or trial or not 1<=prefix_length<=2048):
        raise ValueError("--prefix-length requires checkpoint, no trial, and 1..2048")
    if generation and prefix_length == 2048:
        raise ValueError("--generation needs room for one selected token; use prefix length <=2047")
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('workspace name')
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    for pkg in ('plamo-math','plamo-weights'):shutil.copytree(ROOT/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-math','plamo-weights','session-check']}})+'\n')
    p=d/'session-check';(p/'src').mkdir(parents=True)
    (p/'neco-package.json').write_text(json.dumps({'name':'session-check','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True},'plamo-weights':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    # Each cache constructs K/V plus one retained RoPE table (48 allocations
    # for 16 layers); a block step now allocates 29 buffers, reset still 32.
    hidden,heads,inner,vocab,window,cap=(1536,16,6144,107520,2048,2048) if checkpoint else (32,1,64,23,3,6) if tensor_down else (8,1,12,23,3,6)
    atol,rtol=CHECKPOINT_TOLERANCE if checkpoint else SYNTHETIC_TOLERANCE
    helpers=(ROOT/'fixtures/math_fixture.fe').read_text().replace('0.000003f32',f'{atol}f32').replace('0.00002f32',f'{rtol}f32')+HELPERS
    helpers+='''
#use plamo-math::session::Session;
#use plamo-math::session::Blocks;
#use plamo-math::session::new_checked;
#use plamo-math::session::step_checked;
#use plamo-math::session::step_hidden_checked;
#use plamo-math::session::session_free;
#use plamo-math::session::reset;
#use plamo-math::session::position;
#use plamo-math::session::greedy_checked;
#fn session : (r : Result Session (Buffer,Buffer,Buffer,Blocks)) -> Session #with IO {
 #match r { Result::ok _ _ s => s, Result::err _ _ (e,n,h,bs) => {
 #let _ <- free e; #let _ <- free n; #let _ <- free h; #let _ <- plamo-math::session::blocks_free bs;
 #let _ <- IO::panic "session construct rejected";
 }, }
}
'''
    code=['''#entrypoint main;
#fn main : () #with IO {
 #let s <- IO::cu_init 0i32; #let _ <- check s;
 #let (s,device) <- IO::cu_device_get 0i32; #let _ <- check s;
 #let (s,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check s;
'''];data=array('f');stats={'checkpoint':checkpoint,'hidden':hidden,'heads':heads,'inner':inner,'vocab':vocab,'layers':16,'window':window,'capacity':cap,'absolute_tolerance':atol,'relative_tolerance':rtol,'oracle':'independent Python double math/struct full-prefix equations; BF16 authored inputs','allocations':0,'launches':0,'values':0,'steps':0}
    rng=random.Random(30511)
    def vals(n,scale=.2):return [bf16(rng.uniform(-scale,scale)) for _ in range(n)]
    def upload(var,values,check_down_rejections=False):
        data.extend(values);code.append(f'#let host <- read_array {len(values)}i32;\n')
        packed = []
        if tensor_core and var == 'h':
            packed.append(('packed_gate', 'pack_checked', hidden, inner*2))
        if tensor_down and var == 'i':
            packed.append(('packed_down', 'pack_tensor_checked', inner, hidden))
            if check_down_rejections:
                packed.extend([
                    ('row_major_down', 'pack_checked', inner, hidden),
                    ('wrong_shape_down', 'pack_tensor_checked', hidden, inner),
                    ('duplicate_down', 'pack_tensor_checked', inner, hidden),
                ])
        for owner, pack, wi, wo in packed:
            code.append(f'''#let (host,r) = plamo-math::packed::{pack} host {wi}i32 {wo}i32;
#let {owner} <- #match r {{ Result::ok _ _ host_packed => plamo-math::packed::upload host_packed, Result::err _ _ _ => {{ #let _ <- IO::panic "synthetic exact BF16 projection"; }}, }};
''')
        code.append(f'#let {var} <- upload host;\n');stats['allocations']+=1
    def inspect(var,expected):
        data.extend(map(f32,expected));code.append(f'#let {var} <- inspect {var};\n');stats['values']+=len(expected)
    before=time.monotonic()
    sequences=[[1]] if trial else ([[1,400,900],[900,400],[1,400,900]] if checkpoint else [[2,3,4,5,6,7],[7,3],[2,3,4,5,6,7]])
    if prefix_length is not None:
        a=([1,400,900,42,107,2048,51871,3166]*((prefix_length+7)//8))[:prefix_length]
        sequences=[a,[900,400],a]
    stats['layer_snapshots']=layers
    if checkpoint:
        for source in ('model.safetensors','modeling_plamo.py'):verify_file(ROOT/'.local'/source,pins()['files'][source])
        schema=json.loads((ROOT/'weight-schema.json').read_text())['tensors']
        # Read one layer at a time: host reference never retains all checkpoint weights.
        # Compute duplicate A only once, retain independent full-prefix equations.
        unique=list(dict.fromkeys(tuple(ids) for ids in sequences))
        traces=[[[] for _ in ids] for ids in unique]
        xs=[[None] for _ in unique];expected=[]
        with (ROOT/'.local/model.safetensors').open('rb') as f:
            def tensor(name):
                a,b=schema[name]['data_offsets'];return read_bf16(f,a,(b-a)//2)
            offset=schema['model.embed_tokens.weight']['data_offsets'][0]
            xs=[ [list(read_bf16(f,offset+i*hidden*2,hidden)) for i in ids] for ids in unique]
            # CPU small trial: exact real geometry first block+head, measured independently.
            for layer in range(16):
                weights=[tensor(f'model.layers.layers.{layer}.{suffix}') for suffix in SUFFIXES]
                xs=[block_reference(x,weights,hidden,heads,inner,layer in (7,15),len(x) if layer in (7,15) else window) for x in xs]
                if layers:
                    for seq,trace_seq in zip(xs,traces):
                        for x,trace in zip(seq,trace_seq):trace.extend(x)
                del weights
                print(f'CPU reference layer {layer} {time.monotonic()-before:.3f}s',flush=True)
            final=tensor('model.norm.weight');head=tensor('lm_head.weight')
            unique_expected=[[(norm(x,final),project(norm(x,final),head,hidden),trace) if layers else (norm(x,final),project(norm(x,final),head,hidden)) for x,trace in zip(seq,trace_seq)] for seq,trace_seq in zip(xs,traces)]
            expected=[unique_expected[unique.index(tuple(ids))] for ids in sequences]
        helpers+='''#use std_core::path::pathbuf_new;
#use std_core::path::pathbuf_push;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#fn path : (unit : ()) -> std_core::path::PathBuf {
 #let p = pathbuf_new 64i32; #let t = string_from_static "projects/plamo-3-translate-0.8b/.local/model.safetensors";
 #let (p,t) = pathbuf_push p t; string_free t; p
}
'''
        code.append('''#let r <- plamo-math::session::load_checked (path ()) 2048i32;
#let model <- #match r { Result::ok _ _ s => s, Result::err _ _ _ => { #let _ <- IO::panic "session load failed"; }, };
''');stats['allocations']+=163+48;stats['launches']+=16
        if tensor_core:
            loader = 'load_tensor_down_checked' if tensor_down else 'load_tensor_checked'
            code[-1]=code[-1].replace('session::load_checked',f'session::{loader}')
    else:
        embedding=vals(hidden*vocab);head=vals(hidden*vocab);final=vals(hidden,.05)
        weights=[[vals(hidden,.05),vals((heads*128+256)*hidden),vals(128,.05),vals(128,.05),vals(hidden*heads*128),vals(hidden,.05),vals(hidden,.05),vals(inner*2*hidden),vals(hidden*inner),vals(hidden,.05)] for _ in range(16)]
        expected=[oracle(ids,embedding,weights,final,head,hidden,heads,inner,window,layers) for ids in sequences]
        upload('embedding',embedding);upload('final',final);upload('head',head)
        
        for layer in reversed(range(16)):
            for c,w in zip('abcdefghij',weights[layer]):upload(c,w,layer==0)
            code.append(f'''#let block{layer} <- blocked (block_new_checked (Weights::weights a b c d e f g h i j) {hidden}i32 {heads}i32 {inner}i32 {layer}i32);

''')
            if tensor_core:
                code.append(f'''#let block{layer} <- #match plamo-math::block::with_tensor_gate_checked block{layer} packed_gate {{
Result::ok _ _ b => b, Result::err _ _ (b,w) => {{ #let _ <- plamo-math::block::block_free b; #let _ <- plamo-math::packed::free w; #let _ <- IO::panic "synthetic Tensor gate rejected"; }}, }};
''')
            if tensor_down:
                def reject_down(owner):
                    code.append(f'''#let (block{layer},{owner}) <- #match plamo-math::block::with_tensor_down_checked block{layer} {owner} {{
Result::err _ _ owners => owners, Result::ok _ _ b => {{ #let _ <- plamo-math::block::block_free b; #let _ <- IO::panic "invalid Tensor down accepted"; }}, }};
#let _ <- plamo-math::packed::free {owner};
''')
                if layer == 0:
                    reject_down('row_major_down')
                    reject_down('wrong_shape_down')
                code.append(f'''#let block{layer} <- #match plamo-math::block::with_tensor_down_checked block{layer} packed_down {{
Result::ok _ _ b => b, Result::err _ _ (b,w) => {{ #let _ <- plamo-math::block::block_free b; #let _ <- plamo-math::packed::free w; #let _ <- IO::panic "synthetic Tensor down rejected"; }}, }};
''')
                if layer == 0:
                    reject_down('duplicate_down')
                    stats['allocations']+=3
        code.append('#let blocks = Blocks::blocks '+ ' '.join(f'block{i}' for i in range(16))+';\n')
        # Full stack and geometry rejections preserve owners; then reuse for valid construction.
        for badhidden,badvocab,badcap,badwindow in ((hidden,vocab,0,window),(hidden,vocab,cap,cap+1),(2147483647,vocab,cap,window),(hidden,2147483647,cap,window),(hidden,vocab+1,cap,window)):
            code.append(f'''#let r <- new_checked embedding final head blocks {badhidden}i32 {badvocab}i32 {badcap}i32 {badwindow}i32;
#let (embedding,final,head,blocks) <- #match r {{ Result::err _ _ owners => owners, Result::ok _ _ s => {{ #let _ <- session_free s; #let _ <- IO::panic "bad session accepted"; }}, }};
''')
        code.append(f'#let r <- new_checked embedding final head blocks {hidden}i32 {vocab}i32 {cap}i32 {window}i32; #let model <- session r;\n');stats['allocations']+=48;stats['launches']+=16
    stats['cpu_reference_seconds']=time.monotonic()-before
    stats['sequences']=sequences
    for ids,outputs in zip(sequences,expected):
        # Invalid inputs before each sequence, then recover unchanged at pos0.
        for token,pos in ((-1,0),(vocab,0),(2147483647,0),(0,-1),(0,1),(0,2147483647)):
            code.append(f'#let (model,r) <- step_checked model {token}i32 {pos}i32; #let _ <- rejected r;\n')
        code.append('#let (model,pos) = position model; #let _ <- require_true (i32_eq pos 0i32);\n')
        if layers:
            # Rejected diagnostics preserve the owner/position, with no output owner.
            for token,pos in ((-1,0),(vocab,0),(0,1),(0,-1)):
                code.append(f'''#let (model,r) <- plamo-math::session::step_layers_checked model {token}i32 {pos}i32;
#let _ <- #match r {{ Result::err _ _ _ => (), Result::ok _ _ (trace,y,out) => {{ array_free trace; #let _ <- free y; #let _ <- free out; #let _ <- IO::panic "bad diagnostic accepted"; }}, }};
''')
        for pos,(token,output) in enumerate(zip(ids,outputs)):
            y,logits=output[:2]
            code.append(f'''#let (model,r) <- step_hidden_checked model {token}i32 {pos}i32;
#let (y,out) <- #match r {{ Result::ok _ _ pair => pair, Result::err _ _ _ => {{ #let _ <- IO::panic "valid step rejected"; }}, }};
''')
            if layers:
                code[-1]=code[-1].replace('step_hidden_checked','plamo-math::session::step_layers_checked').replace('(y,out)','(trace,y,out)')
                data.extend(map(f32,output[2]));code.append(f'#let _ <- compare_host trace {16*hidden}i32;\n');stats['values']+=16*hidden
            inspect('y',y);inspect('out',logits)
            # Compare independent full-vocabulary greedy id, stable lowest ID tie.
            best=max(range(vocab),key=lambda i:logits[i])
            code.append(f'''#let (out,host) <- download out; #let (host,r) = greedy_checked host;
#let id <- #match r {{ Result::ok _ _ id => id, Result::err _ _ _ => {{ #let _ <- IO::panic "finite greedy rejected"; }}, }};
array_free host; #let _ <- require_true (i32_eq id {best}i32);
#let _ <- free y; #let _ <- free out;
''')
            stats['allocations']+=16*21+3;stats['launches']+=16*17+3;stats['steps']+=1
        code.append(f'#let (model,pos) = position model; #let _ <- require_true (i32_eq pos {len(ids)}i32);\n')
        if len(ids)==cap:
            code.append(f'#let (model,r) <- step_checked model 0i32 {cap}i32; #let _ <- rejected r;\n')
        code.append('#let model <- reset model;\n');stats['allocations']+=32
    # Optimized prefill must equal independent full-prefix final logits for A/B/A,
    # including window crop; diagnostic steps above still inspect every position.
    for ids,outputs in zip(sequences,expected):
        code.append(f'#let ids = arrayvl_new i32 {len(ids)}i32;\n')
        for i,id in enumerate(ids):code.append(f'#let ids = array_set ids {i}i32 {id}i32;\n')
        code.append(f'''#let (model,ids,r) <- plamo-math::session::prefill_checked model ids {len(ids)}i32;
array_free ids; #let out <- require r;
''')
        inspect('out',outputs[-1][1])
        best=max(range(vocab),key=lambda i:outputs[-1][1][i])
        code.append(f'''#let (out,host) <- download out; #let (host,r) = greedy_checked host;
array_free host; #let id <- #match r {{ Result::ok _ _ id => id, Result::err _ _ _ => {{ #let _ <- IO::panic "prefill greedy rejected"; }}, }};
#let _ <- require_true (i32_eq id {best}i32); #let _ <- free out;
#let (model,pos) = position model; #let _ <- require_true (i32_eq pos {len(ids)}i32);
#let model <- reset model;
''')
        stats['allocations']+=len(ids)*(16*21+3)-2*(len(ids)-1)+32
        stats['launches']+=len(ids)*(16*17+3)-2*(len(ids)-1)
        stats['steps']+=len(ids)
    stats['prefill_requests']=len(sequences)
    stats['prefix_greedy_ids']=[max(range(vocab),key=lambda i:outputs[-1][1][i]) for outputs in expected]
    if layers:
        stats['intermediate_values']=sum(map(len,sequences))*16*hidden
    if not checkpoint and generation:
        # Complete-prefix rejection inspects a bad later token before any cache changes.
        code.append(f'''#let ids = array_set (array_set (arrayvl_new i32 2i32) 0i32 2i32) 1i32 {vocab}i32;
#let (model,ids,r) <- plamo-math::session::prefill_checked model ids 2i32; #let _ <- rejected r; array_free ids;
#let (model,pos) = position model; #let _ <- require_true (i32_eq pos 0i32);
''')
        # Actual greedy evolution is computed independently by full-prefix recomputation.
        for prompt,requested in (([2,3],3),([2],0),([7],4)):
            history=prompt[:];generated=[];reason=1
            for _ in range(requested):
                logits=oracle(history,embedding,weights,final,head,hidden,heads,inner,window)[-1][1]
                best=max(range(vocab),key=lambda i:logits[i]);generated.append(best)
                if best in (1,16):reason=2;break
                history.append(best)
            code.append(f'#let ids = arrayvl_new i32 {len(prompt)}i32;\n')
            for i,id in enumerate(prompt):code.append(f'#let ids = array_set ids {i}i32 {id}i32;\n')
            # Reject over-budget without mutating the empty owner; then valid generation.
            code.append(f'''#let (model,ids,r) <- plamo-math::session::generate_checked model ids {len(prompt)}i32 2147483647i32;
#let _ <- #match r {{ Result::err _ _ _ => (), Result::ok _ _ g => {{ #match g {{ plamo-math::session::Generation::generated a _ _ => {{ array_free a; #let _ <- IO::panic "invalid generation accepted"; }}, }} }}, }};
#let (model,ids,r) <- plamo-math::session::generate_checked model ids {len(prompt)}i32 {requested}i32; array_free ids;
#let g <- #match r {{ Result::ok _ _ g => g, Result::err _ _ _ => {{ #let _ <- IO::panic "valid generation rejected"; }}, }};
#let _ <- #match g {{ plamo-math::session::Generation::generated ids count reason => {{
#let _ <- require_true (i32_eq count {len(generated)}i32); #let _ <- require_true (i32_eq reason {reason}i32);
''')
            for i,id in enumerate(generated):code.append(f'#let (ids,id) = array_get ids {i}i32; #let _ <- require_true (i32_eq id {id}i32);\n')
            code.append('array_free ids; () }, };\n')
            steps=len(prompt)+max(0,len(generated)-1)
            stats['allocations']+=steps*(16*21+3)-2*(len(prompt)-1);stats['launches']+=steps*(16*17+3)-2*(len(prompt)-1);stats['steps']+=steps
            stats['allocations'] += 2 * len(generated)
            stats['launches'] += 2 * len(generated)
            code.append(f'#let (model,pos) = position model; #let _ <- require_true (i32_eq pos {steps}i32);\n')
            code.append('#let model <- reset model;\n');stats['allocations']+=32
        stats['generation_requests']=3
    if not checkpoint and generation:
        # Deterministic complete-engine EOS tests. Zero block projections preserve
        # embedding [1,0,...]; the sole positive head row forces exactly1 or16.
        main_counts=(stats['allocations'], stats['launches'])
        eos_code=[]
        eos_stats=dict(steps=4,allocations=0,launches=0,forced_eos_ids=[1,16])
        helpers+="""
#fn zero : (n : i32) -> Buffer #with IO {
 #let a = #loop (a : ArrayVL f32 = arrayvl_new f32 n) (i : i32 = 0i32) {
 #if i32_eq i n { #break a; }; #continue (array_set a i 0.0f32) (i32_add i 1i32);
 }; upload a
}
#fn zero_block : (layer : i32) -> Block #with IO {
 #let a <- zero 8i32; #let b <- zero 3072i32; #let c <- zero 128i32; #let d <- zero 128i32;
 #let e <- zero 1024i32; #let f <- zero 8i32; #let g <- zero 8i32; #let h <- zero 192i32;
 #let i <- zero 96i32; #let j <- zero 8i32;
 blocked (block_new_checked (Weights::weights a b c d e f g h i j) 8i32 1i32 12i32 layer)
}
#fn eos_model : (stop : i32) -> Session #with IO {
 #let e = #loop (a : ArrayVL f32 = arrayvl_new f32 184i32) (i : i32 = 0i32) {
 #if i32_eq i 184i32 { #break a; }; #continue (array_set a i (#if i32_eq (std_core::primitive::i32::i32_mod i 8i32) 0i32 { 1.0f32 } #else { 0.0f32 })) (i32_add i 1i32);
 };
 #let head = #loop (a : ArrayVL f32 = arrayvl_new f32 184i32) (i : i32 = 0i32) {
 #if i32_eq i 184i32 { #break a; }; #continue (array_set a i (#if i32_eq i (std_core::primitive::i32::i32_mul stop 8i32) { 1.0f32 } #else { 0.0f32 })) (i32_add i 1i32);
 };
 #let e <- upload e; #let head <- upload head; #let norm <- zero 8i32;
"""
        for i in range(16):helpers+=f'#let b{i} <- zero_block {i}i32;\n'
        helpers+='#let blocks = Blocks::blocks '+' '.join(f'b{i}' for i in range(16))+';\n#let r <- new_checked e norm head blocks 8i32 23i32 6i32 3i32; session r\n}\n'
        for stop in (1,16):
            eos_code.append(f'''#let eos <- eos_model {stop}i32;
#let ids = array_set (array_set (arrayvl_new i32 2i32) 0i32 2i32) 1i32 3i32;
#let (eos,ids,r) <- plamo-math::session::generate_checked eos ids 2i32 4i32; array_free ids;
#let g <- #match r {{ Result::ok _ _ g => g, Result::err _ _ _ => {{ #let _ <- IO::panic "EOS request rejected"; }}, }};
#let _ <- #match g {{ plamo-math::session::Generation::generated ids count reason => {{
#let _ <- require_true (i32_eq count 1i32); #let _ <- require_true (i32_eq reason 2i32);
#let (ids,id) = array_get ids 0i32; #let _ <- require_true (i32_eq id {stop}i32); array_free ids; ()
}}, }};
#let (eos,pos) = position eos; #let _ <- require_true (i32_eq pos 2i32); #let _ <- session_free eos;
''')
            eos_stats['allocations']+=163+48+2*(16*21+3)-2+2
            eos_stats['launches']+=16+2*(16*17+3)-2+2
        assert (stats['allocations'], stats['launches'])==main_counts, 'separate EOS fixture changed main resource ledger'
        stats['separate_forced_eos_ids']=[1,16]
    if checkpoint and generation:
        # The same actual model owner generates A/B/A after diagnostic A/B/A.
        # One selected token per request; multi-token feedback is tested synthetically.
        for ids,outputs in zip(sequences,expected):
            code.append(f'#let ids = arrayvl_new i32 {len(ids)}i32;\n')
            for i,id in enumerate(ids):code.append(f'#let ids = array_set ids {i}i32 {id}i32;\n')
            # Late invalid ID must reject the whole prefix without changing position0.
            code.append(f'''#let ids = array_set ids {len(ids)-1}i32 107520i32;
#let (model,ids,r) <- plamo-math::session::prefill_checked model ids {len(ids)}i32; #let _ <- rejected r;
#let (model,pos) = position model; #let _ <- require_true (i32_eq pos 0i32);
#let ids = array_set ids {len(ids)-1}i32 {ids[-1]}i32;
#let (model,ids,r) <- plamo-math::session::generate_checked model ids {len(ids)}i32 1i32; array_free ids;
#let g <- #match r {{ Result::ok _ _ g => g, Result::err _ _ _ => {{ #let _ <- IO::panic "actual generation rejected"; }}, }};
''')
            logits=outputs[-1][1];best=max(range(vocab),key=lambda i:logits[i]);reason=2 if best in (1,16) else 1
            code.append(f'''#let _ <- #match g {{ plamo-math::session::Generation::generated ids count reason => {{
#let _ <- require_true (i32_eq count 1i32); #let _ <- require_true (i32_eq reason {reason}i32);
#let (ids,id) = array_get ids 0i32; #let _ <- require_true (i32_eq id {best}i32); array_free ids; ()
}}, }};
#let (model,pos) = position model; #let _ <- require_true (i32_eq pos {len(ids)}i32);
#let model <- reset model;
''')
            stats['steps']+=len(ids);stats['allocations']+=len(ids)*(16*21+3)-2*(len(ids)-1)+32;stats['launches']+=len(ids)*(16*17+3)-2*(len(ids)-1)
            stats['allocations'] += 2
            stats['launches'] += 2
        stats['generation_requests']=3
    # CPU greedy controls including lowest-ID tie and actual EOS pair. ID2 is not stop.
    data.extend([2.,3.,3.,-1.]);code.append('''#let a <- read_array 4i32; #let (a,r) = greedy_checked a; array_free a;
#let id <- #match r { Result::ok _ _ id => id, Result::err _ _ _ => { #let _ <- IO::panic "tie greedy rejected"; }, };
#let _ <- require_true (i32_eq id 1i32);
#let _ <- require_true (plamo-math::session::is_stop 1i32);
#let _ <- require_true (plamo-math::session::is_stop 16i32);
#let _ <- require_true (bool_not (plamo-math::session::is_stop 2i32));
#let _ <- session_free model;
#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()
}
''')
    if not checkpoint and generation:
        eos=d/'eos-check';(eos/'src').mkdir(parents=True)
        eos_main='''#entrypoint main;
#fn main : () #with IO {
#let s <- IO::cu_init 0i32; #let _ <- check s;
#let (s,device) <- IO::cu_device_get 0i32; #let _ <- check s;
#let (s,ctx) <- IO::cu_ctx_create_v2 0i32 device; #let _ <- check s;
'''+''.join(eos_code)+'''#let s <- IO::cu_ctx_destroy_v2 ctx; #let _ <- check s; ()
}
'''
        (eos/'src/main.fe').write_text(helpers+eos_main)
        (eos/'neco-package.json').write_text(json.dumps({'name':'eos-check','native-link-mode':'libc-start','native-libraries':['cuda'],'dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
        manifest=json.loads((d/'neco-package.json').read_text());manifest['workspace']['members'].append('eos-check');(d/'neco-package.json').write_text(json.dumps(manifest)+'\n')
        (d/'eos.bin').write_bytes(b'');(d/'eos-expectations.json').write_text(json.dumps(eos_stats,indent=2)+'\n')
    (p/'src/main.fe').write_text(helpers+''.join(code))
    control=d/'control-check';(control/'src').mkdir(parents=True)
    manifest=json.loads((d/'neco-package.json').read_text());manifest['workspace']['members'].append('control-check');(d/'neco-package.json').write_text(json.dumps(manifest)+'\n')
    (control/'neco-package.json').write_text(json.dumps({'name':'control-check','native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
    control_code=(ROOT/'fixtures/math_fixture.fe').read_text()+HELPERS+"\n#entrypoint main;\n#fn main : () #with IO {\n"
    cases=[(1,0,1,True),(1,1,1,False),(0,0,1,False),(6,0,6,True),(6,1,6,False),(1,-1,6,False),(2147483647,2147483647,2048,False),(1,2147483647,2048,False),(1,0,2147483647,False),(1,0,0,False),(2047,1,2048,True),(2047,2,2048,False)]
    for n,count,cap,valid in cases:
        expression=f'plamo-math::session::budget_fits {n}i32 {count}i32 {cap}i32'
        if not valid:expression='bool_not ('+expression+')'
        control_code+=f'#let _ <- require_true ({expression});\n'
    control_data=[]
    for values,best in (([2.,3.,3.,-1.],1),([-5.,-4.,-1.,-1.],2),([float('nan')],None),([float('inf')],None),([-float('inf')],None),([],None)):
        control_data.extend(values)
        control_code+=f'#let a <- read_array {len(values)}i32; #let (a,r) = plamo-math::session::greedy_checked a; array_free a;\n'
        if best is None:control_code+='#let _ <- #match r { Result::err _ _ _ => (), Result::ok _ _ _ => { #let _ <- IO::panic "nonfinite/empty accepted"; }, };\n'
        else:control_code+=f'#let id <- #match r {{ Result::ok _ _ id => id, Result::err _ _ _ => {{ #let _ <- IO::panic "greedy rejected"; }}, }}; #let _ <- require_true (i32_eq id {best}i32);\n'
    for id in (-1,0,1,2,16,107519,2147483647):
        expr=f'plamo-math::session::is_stop {id}i32'
        if id not in (1,16):expr='bool_not ('+expr+')'
        control_code+=f'#let _ <- require_true ({expr});\n'
    control_code+=' ()\n}\n';(control/'src/main.fe').write_text(control_code)
    (d/'control.bin').write_bytes(struct.pack('<'+'f'*len(control_data),*control_data))
    subprocess.run([str(cli),'build',str(control)],check=True,timeout=600)
    (p/'src/main.fe').write_text(helpers+''.join(code))
    with (d/'input.bin').open('wb') as f:data.tofile(f)
    if tensor_core:
        stats['allocations']+=16+16*stats['steps']
        stats['launches']+=16*stats['steps']
    if tensor_down:
        stats['allocations']+=16+16*stats['steps']
        stats['launches']+=16*stats['steps']
    stats['tensor_gate']=tensor_core
    if tensor_down:stats['tensor_down']=True
    stats['source_revision']='8b4d42855622093e610ba9b90c2d2b59f8d5c15d'
    stats['source_sha256']={str(f.relative_to(d)):hashlib.sha256(f.read_bytes()).hexdigest() for pkg in ('plamo-math','plamo-weights') for f in sorted((d/pkg).rglob('*.fe'))}
    stats['input_sha256']=hashlib.sha256((d/'input.bin').read_bytes()).hexdigest()
    if checkpoint:stats['checkpoint_sha256']=pins()['files']['model.safetensors']['sha256']
    (d/'expectations.json').write_text(json.dumps(stats,indent=2)+'\n')
    subprocess.run([str(cli),'build',str(p)],check=True,timeout=600)
    if not checkpoint and generation:subprocess.run([str(cli),'build',str(d/'eos-check')],check=True,timeout=600)
    print(json.dumps(stats),flush=True);print(d,flush=True)


def execute(d,observer=None,report=None,timeout=180,eos=False):
    env=os.environ.copy()
    if observer:
        if not report or os.path.lexists(report):raise ValueError('fresh report required')
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(report.resolve()))
    before=time.monotonic()
    with (d/('eos.bin' if eos else 'input.bin')).open('rb') as f:
        subprocess.run([str(d/('eos-check/.neco/main' if eos else 'session-check/.neco/main'))],stdin=f,env=env,check=True,timeout=timeout,cwd=ROOT.parents[1])
    stats=json.loads((d/('eos-expectations.json' if eos else 'expectations.json')).read_text())
    if observer:
        a=json.loads(report.read_text())
        assert a['live_bytes']==0 and a['allocations']==a['frees'],a
        assert a['allocations']==stats['allocations'] and a['launches']==stats['launches'],(a,stats)
        print(json.dumps(a),flush=True)
    print(f'16-layer session independent full-prefix/cache check passed in {time.monotonic()-before:.3f}s',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--tensor',action='store_true',help='explicit three-term BF16 Tensor Core gate/up');p.add_argument('--tensor-down',action='store_true',help='explicit Tensor Core gate/up and aligned down');p.add_argument('--cli',type=Path);p.add_argument('--name');p.add_argument('--checkpoint',action='store_true');p.add_argument('--trial',action='store_true');p.add_argument('--layers',action='store_true',help='compare all16 post-block residuals');p.add_argument('--prefix-length',type=int,help='deterministic checkpoint prefix1..2048 (generation <=2047)');p.add_argument('--generation',action='store_true');p.add_argument('--run',type=Path);p.add_argument('--observer',type=Path);p.add_argument('--report',type=Path);p.add_argument('--timeout',type=int,default=180);p.add_argument('--cpu',action='store_true');p.add_argument('--eos',action='store_true');a=p.parse_args()
    if a.run and a.cpu:
        with (a.run/'control.bin').open('rb') as f:subprocess.run([str((a.run/'control-check/.neco/main').resolve())],stdin=f,check=True,timeout=30)
        print('25 CPU budget/finite/tie/EOS controls passed')
    elif a.run:execute(a.run.resolve(),a.observer,a.report,a.timeout,a.eos)
    elif a.cli and a.name:prepare(a.name,a.cli.resolve(),a.checkpoint,a.trial,a.generation,a.layers,a.prefix_length,a.tensor,a.tensor_down)
    else:p.error('use --cli CLI --name FRESH [--checkpoint --trial] or --run WORKSPACE')
