"""Generate/check fixed F32 frequencies and canonical block weight IDs offline.

Only the checked-in fixed inventory and source equations are inputs. No model
files, network, framework or Felis output is read. Runtime builds no frequency
files; Felis constructs position tables itself.
"""
import argparse
import json
import math
import struct
from contract_tools import ROOT


def frequencies():
    out = '#fn inv_frequency : (i : i32) -> (full : bool) -> f32 {\n #if full {\n'
    for full in (True,False):
        if not full: out += ' } #else {\n'
        for i in range(64):
            v=1/(1000000 if full else 10000)**(2*i/128)
            if full:
                low=64*math.log(4096/(32*2*math.pi))/math.log(1000000)
                high=64*math.log(4096/(2*math.pi))/math.log(1000000)
                mask=1-min(1,max(0,(i-low)/(high-low)))
                v=v/256*(1-mask)+v*mask
            v=struct.unpack('<f',struct.pack('<f',v))[0]
            out+=f' #if i32_eq i {i}i32 {{ {v:.30f}f32 }} #else\n'
        out+=' { 0.0f32 }\n'
    return out+' }\n}\n'


def ids():
    schema=json.loads((ROOT/'weight-schema.json').read_text())
    if schema['revision']!='8b4d42855622093e610ba9b90c2d2b59f8d5c15d':raise ValueError('fixed revision')
    names=list(schema['tensors'])
    if len(names)!=163:raise ValueError('fixed schema')
    suffixes=('pre_mixer_norm.weight','mixer.qkv_proj.weight','mixer.q_norm.weight',
              'mixer.k_norm.weight','mixer.o_proj.weight','post_mixer_norm.weight',
              'pre_mlp_norm.weight','mlp.gate_up_proj.weight','mlp.down_proj.weight','post_mlp_norm.weight')
    out='#fn weight_id : (layer : i32) -> (kind : i32) -> i32 {\n'
    for layer in range(16):
        out+=f' #if i32_eq layer {layer}i32 {{\n'
        for kind,suffix in enumerate(suffixes):
            id=names.index(f'model.layers.layers.{layer}.{suffix}')
            out+=f' #if i32_eq kind {kind}i32 {{ {id}i32 }} #else\n'
        out+=' { -1i32 }\n } #else\n'
    return out+' { -1i32 }\n}\n'


def main(check):
    for name,start,end,expected in (
        ('rope.fe','#fn inv_frequency','// Cody-Waite',frequencies()),
        ('weights.fe','#fn weight_id','#pub #fn load_block_checked',ids()),
        ('inference_ptx.fe','#fn rope_inv_frequency','// Cody-Waite',
         frequencies().replace('#fn inv_frequency', '#fn rope_inv_frequency').replace('-> f32 {', '-> f32 #with PTX {')),
    ):
        p=ROOT/'plamo-math/src'/name;s=p.read_text();a=s.index(start);b=s.index(end,a)
        if s[a:b]!=expected:
            if check:raise ValueError(f'stale generated constants: {p}')
            p.write_text(s[:a]+expected+s[b:])
    # The PTX effect requires its own helper declaration. Keep its arithmetic
    # identical to the host implementation, rather than editing two polynomials.
    host=(ROOT/'plamo-math/src/rope.fe').read_text()
    expected=host[host.index('#fn sin_cos'):host.index('// Host table rows')].strip()
    expected=expected.replace('#fn sin_cos', '#fn rope_sin_cos').replace('-> (f32,f32) {', '-> (f32,f32) #with PTX {')
    p=ROOT/'plamo-math/src/inference_ptx.fe';text=p.read_text()
    a=text.index('#fn rope_sin_cos');b=text.index('// One lane',a)
    if text[a:b].strip()!=expected:
        if check:raise ValueError(f'stale device RoPE polynomial: {p}')
        p.write_text(text[:a]+expected+'\n\n'+text[b:])
    print('fixed inference constants and device RoPE equation current')

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--check',action='store_true');a=p.parse_args();main(a.check)
