"""Explicit stdlib CPU greedy oracle; never used by the Felis translation CLI.

Uses exact pinned BF16 weights with double scalar sums, absolute full-prefix K/V
and independent PFML3/tokenizer oracles. This is slow numerical verification,
not a translation runtime wrapper. No framework, network or GPU execution.
"""
import argparse
from array import array
import hashlib
import json
import math
from pathlib import Path
import time
from contract_tools import ROOT,pins,verify_file
from verify_checkpoint_block import read_bf16,SUFFIXES
from verify_inference import norm,project,table,rotate,attention,f32
from tokenizer_oracle import TokenizerOracle
from pfml3 import build_prompt

class Reference:
    def __init__(self):
        for source in ('model.safetensors','modeling_plamo.py','tokenizer.jsonl'):verify_file(ROOT/'.local'/source,pins()['files'][source])
        self.schema=json.loads((ROOT/'weight-schema.json').read_text())['tensors']
        self.file=(ROOT/'.local/model.safetensors').open('rb');self.keys=[[] for _ in range(16)];self.values=[[] for _ in range(16)];self.pos=0
    def tensor(self,name):
        a,b=self.schema[name]['data_offsets'];return read_bf16(self.file,a,(b-a)//2)
    def step(self,id,logits=True):
        if not 0<=id<107520:raise ValueError('ID')
        start=self.schema['model.embed_tokens.weight']['data_offsets'][0]
        x=list(read_bf16(self.file,start+id*1536*2,1536))
        for layer in range(16):
            pre,qkv,qw,kw,op,post,prem,gate,down,postm=[self.tensor(f'model.layers.layers.{layer}.{s}') for s in SUFFIXES]
            a=project(norm(x,pre),qkv,1536)
            q=sum((norm(a[i:i+128],qw) for i in range(0,2048,128)),[])
            self.keys[layer]+=norm(a[2048:2176],kw);self.values[layer]+=a[2176:]
            full=layer in (7,15);tab=table(range(self.pos+1),full)
            qr=rotate(q,tab,1,16,self.pos);kr=rotate(self.keys[layer],tab,self.pos+1,1)
            context=attention(qr,kr,self.values[layer],1,16,self.pos+1,self.pos+1 if full else 2048)
            a=project(context,op,2048);y=[v+w for v,w in zip(x,norm(a,post,.2))]
            a=project(norm(y,prem),gate,1536)
            activated=[g/(1+math.exp(-g))*u for g,u in zip(a[:6144],a[6144:])]
            a=norm(project(activated,down,6144),postm,5**-1.5);x=[v+w for v,w in zip(y,a)]
            del pre,qkv,qw,kw,op,post,prem,gate,down,postm
        self.pos+=1
        if not logits:return None
        y=norm(x,self.tensor('model.norm.weight'));out=project(y,self.tensor('lm_head.weight'),1536)
        if not all(math.isfinite(v) for v in y+out):raise ValueError('nonfinite reference')
        return y,out
    def close(self):self.file.close()


def check_prefix(workspace):
    """Cross-check independent incremental implementation against full-prefix data."""
    expected=array('f');expected.frombytes((workspace/'input.bin').read_bytes())
    r=Reference();before=time.monotonic();maximum=0.
    try:
        for index,id in enumerate((1,400,900)):
            y,logits=r.step(id);row=list(expected[index*109056:(index+1)*109056])
            for a,b in zip(y+logits,row):
                if not math.isfinite(a) or abs(a-b)>1e-5+2e-6*abs(b):raise AssertionError((index,a,b))
                maximum=max(maximum,abs(a-b))
            print(f'independent reference prefix{index+1} maxerror{maximum:.9g} seconds{time.monotonic()-before:.3f}',flush=True)
    finally:r.close()


def translate(source,target,from_lang,maximum,output):
    if output.exists():raise FileExistsError(output)
    if not 1<=maximum<=64:raise ValueError('maximum')
    before=time.monotonic();oracle=TokenizerOracle(ROOT/'.local/tokenizer.jsonl')
    prompt=build_prompt(source,target,from_lang);ids=oracle.encode(prompt)
    if len(ids)+maximum>2048:raise ValueError('budget')
    r=Reference();generated=[];reason='length'
    try:
        for i,id in enumerate(ids):
            result=r.step(id,logits=i==len(ids)-1)
            print(f'CPU prefill {i+1}/{len(ids)} seconds{time.monotonic()-before:.3f}',flush=True)
        for count in range(maximum):
            _,values=result;best=max(range(107520),key=lambda i:values[i]);generated.append(best)
            print(f'CPU greedy {generated} seconds{time.monotonic()-before:.3f}',flush=True)
            if best in (1,16):reason='eos';break
            if count+1<maximum:result=r.step(best)
    finally:r.close()
    text=oracle.decode(generated,skip_special_tokens=True)
    doc=dict(source=source,target_lang=target,source_lang=from_lang,max_new_tokens=maximum,prompt=prompt,prompt_ids=ids,generated_ids=generated,output=text,stop=reason,seconds=time.monotonic()-before,oracle='independent stdlib double scalar, absolute full-prefix normalized unrotated K/raw V; pinned BF16',checkpoint_sha256=pins()['files']['model.safetensors']['sha256'],source_revision='8b4d42855622093e610ba9b90c2d2b59f8d5c15d')
    with output.open('x') as f:json.dump(doc,f,ensure_ascii=False,indent=2);f.write('\n')
    print(json.dumps(doc,ensure_ascii=False),flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--check-prefix',type=Path);p.add_argument('--source');p.add_argument('--target');p.add_argument('--from-lang');p.add_argument('--maximum',type=int,default=8);p.add_argument('--output',type=Path);a=p.parse_args()
    if a.check_prefix:check_prefix(a.check_prefix)
    elif a.source and a.target and a.output:translate(a.source,a.target,a.from_lang,a.maximum,a.output)
    else:p.error('use --check-prefix WORKSPACE or --source TEXT --target LANG --output FRESH')
