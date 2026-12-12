"""Explicit native CLI vs fixed independent CPU IDs/bytes/EOS, allocated GPU only.

--trace additionally requires ptrace permission. --short-output repeats the same
request with /dev/full after the normal comparison; normal device cleanup must
precede the checked output error. Each child has a fixed --timeout bound.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import time
from contract_tools import ROOT,real_directory,pins,verify_file


def check(binary,tokenizer,reference,name,observer,trace=False,short_output=False,timeout=300,only_short=False,verified_result=None,tensor=False,tensor_down=False,cpu_weights=False):
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('name')
    verify_file(ROOT/'.local/model.safetensors',pins()['files']['model.safetensors'])
    ref=json.loads(reference.read_text());d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    source=d/'input.txt';source.write_text(ref['source'],encoding='utf8')
    args=[str(tokenizer.resolve()),str((ROOT/'.local/model.safetensors').resolve()),ref['target_lang'],ref['source_lang'] or '-',str(ref['max_new_tokens']),str(source.resolve()),'--diagnostics']
    tensor = tensor or tensor_down
    if tensor: args.append('--tensor-core-down' if tensor_down else '--tensor-core')
    if cpu_weights: args.append('--cpu-weights')
    gpu_weights = not (tensor_down or cpu_weights)
    extra_step = 16*(int(tensor)+int(tensor_down))
    packed_head = int(gpu_weights and not tensor)
    # One persistent scratch set removes 18 allocations in each of 16 layers.
    scratch_alloc = 18 * packed_head
    # The packed path also holds two K/V pairs per layer and one spare residual.
    cache_alloc = 65 * packed_head
    step_allocations = 339 + extra_step - (16 * 21) * packed_head
    packed_projections = 64 * int(gpu_weights and not tensor)
    selection_buffers = 2 * len(ref['generated_ids'])
    extra_alloc = scratch_alloc + cache_alloc + extra_step + 2*int(gpu_weights) + packed_head + packed_projections + selection_buffers
    extra_launches = (16 if tensor and gpu_weights else 0) + packed_head + packed_projections + selection_buffers
    if gpu_weights:
        # Regular-file reads fill each 4 MiB staging request and stop at tensor boundaries.
        schema = json.loads((ROOT/'weight-schema.json').read_text())
        chunk = 4*1024*1024
        extra_launches += sum((end-start+chunk-1)//chunk
                             for start,end in (entry['data_offsets'] for entry in schema['tensors'].values()))
    device=d/'device.json';host=d/'host.json';out=d/'stdout.bin';env=os.environ.copy();before=time.monotonic()
    if only_short:
        if not verified_result:raise ValueError('prior verified normal result required')
        prior=json.loads(verified_result.read_text())
        assert prior['reference_sha256']==hashlib.sha256(reference.read_bytes()).hexdigest()
        assert prior.get('tensor_gate',False)==tensor and prior.get('tensor_down',False)==tensor_down
        assert prior.get('gpu_weights',False)==gpu_weights
        # The explicit source-only host cleanup change is reviewed separately;
        # this failure run must retain the exact case/input and model expectations.
        assert prior['input_sha256']==hashlib.sha256(source.read_bytes()).hexdigest()
        empty=d/'empty';empty.write_bytes(b'')
        command=[sys.executable,'-B',str(ROOT/'fixtures/trace_session.py'),str(binary.resolve()),str(empty),'--observer',str(observer.resolve()),'--device-report',str(device),'--host-report',str(host),'--expected-exit','101','--stdout-full','--arguments',*args]
        run=subprocess.run(command,env=env,cwd=ROOT.parents[1],capture_output=True,timeout=timeout,check=True)
        stderr=run.stderr.decode();expected_ids='ids='+','.join(map(str,ref['generated_ids']))+'\n'
        assert stderr.startswith(expected_ids) and 'short text output' in stderr,stderr
        steps=len(ref['prompt_ids'])+len(ref['generated_ids'])-1
        a=json.loads(device.read_text());h=json.loads(host.read_text())
        assert a['allocations']==a['frees']==(211+extra_alloc)+step_allocations*steps-2*(len(ref['prompt_ids'])-1) and a['live_bytes']==0 and a['launches']==16+extra_launches+(275+extra_step)*steps-2*(len(ref['prompt_ids'])-1),a
        assert h['exit']==101 and h['live_bytes']==0 and h['allocations']==h['frees'] and h['opens']==h['closes'],h
        result=dict(gpu_weights=gpu_weights,tensor_gate=tensor,source=ref['source'],target_lang=ref['target_lang'],generated_ids=ref['generated_ids'],expected_failure=101,seconds=time.monotonic()-before,device=a,host=h,stderr=stderr,binary_sha256=hashlib.sha256(binary.read_bytes()).hexdigest(),reference_sha256=hashlib.sha256(reference.read_bytes()).hexdigest(),prior_normal_result=str(verified_result))
        if tensor_down: result['tensor_down']=True
        (d/'result.json').write_text(json.dumps(result,ensure_ascii=False,indent=2)+'\n');print(json.dumps(result,ensure_ascii=False),flush=True);return

    if trace:
        empty=d/'empty';empty.write_bytes(b'')
        command=[sys.executable,'-B',str(ROOT/'fixtures/trace_session.py'),str(binary.resolve()),str(empty),'--observer',str(observer.resolve()),'--device-report',str(device),'--host-report',str(host),'--stdout',str(out),'--arguments',*args]
        run=subprocess.run(command,env=env,cwd=ROOT.parents[1],capture_output=True,timeout=timeout,check=True)
        raw=out.read_bytes();print(run.stdout.decode(),end='',flush=True)
    else:
        env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(device))
        run=subprocess.run([str(binary.resolve()),*args],env=env,capture_output=True,timeout=timeout,check=True)
        raw=run.stdout;out.write_bytes(raw)
    stderr=run.stderr.decode();(d/'stderr.txt').write_text(stderr)
    expected_ids='ids='+','.join(map(str,ref['generated_ids']))+'\n'
    assert stderr==expected_ids+'stop='+ref['stop']+'\n',(stderr,ref)
    assert raw==ref['output'].encode('utf8'),(raw,ref['output'])
    steps=len(ref['prompt_ids'])+len(ref['generated_ids'])-1
    # 163 weights + 16*(K,V,table); the per-step allocation count accounts for packed scratch reuse.
    # Nonfinal prefill omits the norm output and head buffers.
    def counts(path):
        a=json.loads(path.read_text());assert a['allocations']==a['frees']==(211+extra_alloc)+step_allocations*steps-2*(len(ref['prompt_ids'])-1) and a['live_bytes']==0 and a['launches']==16+extra_launches+(275+extra_step)*steps-2*(len(ref['prompt_ids'])-1),a;return a
    result=dict(gpu_weights=gpu_weights,tensor_gate=tensor,source=ref['source'],target_lang=ref['target_lang'],prompt_tokens=len(ref['prompt_ids']),generated_ids=ref['generated_ids'],stop=ref['stop'],output=ref['output'],model_steps=steps,seconds=time.monotonic()-before,device=counts(device),reference_sha256=hashlib.sha256(reference.read_bytes()).hexdigest(),binary_sha256=hashlib.sha256(binary.read_bytes()).hexdigest(),input_sha256=hashlib.sha256(source.read_bytes()).hexdigest())
    if tensor_down: result['tensor_down']=True
    if trace:result['host']=json.loads(host.read_text())
    if short_output:
        report=d/'output-error-device.json';env.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(report));before=time.monotonic()
        with open('/dev/full','wb') as sink:r=subprocess.run([str(binary.resolve()),*args],env=env,stdout=sink,stderr=subprocess.PIPE,timeout=timeout)
        assert r.returncode==101 and b'short text output' in r.stderr,(r.returncode,r.stderr)
        result['output_error']=dict(exit=r.returncode,seconds=time.monotonic()-before,device=counts(report),stderr=r.stderr.decode())
    (d/'result.json').write_text(json.dumps(result,ensure_ascii=False,indent=2)+'\n')
    print(json.dumps(result,ensure_ascii=False),flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);modes=p.add_mutually_exclusive_group();modes.add_argument('--tensor',action='store_true');modes.add_argument('--tensor-down',action='store_true');modes.add_argument('--cpu-weights',action='store_true');p.add_argument('--binary',type=Path,required=True);p.add_argument('--tokenizer',type=Path,required=True);p.add_argument('--reference',type=Path,required=True);p.add_argument('--name',required=True);p.add_argument('--observer',type=Path,required=True);p.add_argument('--trace',action='store_true');p.add_argument('--short-output',action='store_true');p.add_argument('--timeout',type=int,default=300);p.add_argument('--only-short-output',action='store_true');p.add_argument('--verified-result',type=Path);a=p.parse_args();check(a.binary.resolve(),a.tokenizer.resolve(),a.reference.resolve(),a.name,a.observer.resolve(),a.trace,a.short_output,a.timeout,a.only_short_output,a.verified_result,a.tensor,a.tensor_down,a.cpu_weights)
