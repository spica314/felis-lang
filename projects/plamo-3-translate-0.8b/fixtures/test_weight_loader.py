"""CPU integration tests. Specialize only generated schema sizes for tiny data.

The production source remains fixed at 163 BF16 tensors. No test selector or
fallback is added to the runtime. Requires the built neco CLI as its argument.
"""
import copy
import json
import math
import os
from pathlib import Path
import shutil
import struct
import subprocess
import sys
import tempfile
import generate_weight_schema as gen
from contract_tools import load

ROOT = Path(__file__).resolve().parents[1]
REPO = ROOT.parents[1]
CLI = Path(sys.argv[1]).resolve()

def run(args, cwd, code=0):
    p = subprocess.run(args, cwd=cwd, capture_output=True, timeout=int(os.environ.get("PLAMO_WEIGHT_TIMEOUT_SECONDS", "300")))
    if p.returncode != code:
        raise AssertionError((args, code, p.returncode, p.stdout.decode(), p.stderr.decode()))
    return p

def checkpoint(shapes, dtype='BF16', metadata=None, duplicate=False):
    header = {} if metadata is None else {'__metadata__': metadata}
    payload = bytearray()
    samples = []
    for id, (name, dims) in reversed(list(enumerate(shapes.items()))):
        start = len(payload)
        n = math.prod(dims)
        finite=[0,0x8000,1,0x7f,0x80,0x7f7f,0xff7f,0xbf80]
        bits = [finite[(id*7+i)%len(finite)] for i in range(n)]
        kind = dtype[name] if isinstance(dtype, dict) else dtype
        for v in bits: payload.extend(struct.pack('<H', v) if kind == 'BF16' else struct.pack('<I', v << 16))
        header[name] = dict(dtype=kind, shape=dims, data_offsets=[start, len(payload)])
        samples.append((id, n, bits))
    text = json.dumps(header, separators=(',', ':'))
    if duplicate:
        name = next(iter(shapes)); value = json.dumps(header[name])
        text = text[:-1]+','+json.dumps(name)+':'+value+'}'
    raw = text.encode()
    return struct.pack('<Q', len(raw))+raw+payload, samples

def probe(samples, byte_count):
    main = (ROOT/'plamo-load-check/src/main.fe').read_text()
    main = main.replace('projects/plamo-3-translate-0.8b/.local/model.safetensors','model.safetensors')
    table = ''.join(chr(65+((bits[offset]>>shift)&15))
                    for id,n,bits in sorted(samples)
                    for offset in (0,n//2,n-1) for shift in (12,8,4,0))
    checks = f'''#let (weights, samples_ok) = #loop (weights : PlamoHostWeights = weights) (id : i32 = 0i32) (sample : i32 = 0i32) {{
        #if i32_gte id 163i32 {{ #break (weights, true); }};
        #let rank = schema_rank id;
        #let length = #loop (axis : i32 = 0i32) (length : i32 = 1i32) {{
            #if i32_gte axis rank {{ #break length; }};
            #continue (i32_add axis 1i32) (i32_mul length (i32_from_i64 (schema_dimension id axis)));
        }};
        #let offset = #if i32_eq sample 0i32 {{ 0i32 }} #else #if i32_eq sample 1i32 {{ i32_div length 2i32 }} #else {{ i32_sub length 1i32 }};
        #let table : StaticBytes = "{table}";
        #let base = i32_mul (i32_add (i32_mul id 3i32) sample) 4i32;
        #let expected = #loop (j : i32 = 0i32) (v : i32 = 0i32) {{
            #if i32_gte j 4i32 {{ #break (i32_shl v 16i32); }};
            #let digit = i32_sub (i32_from_u8 (static_bytes_get table (i32_add base j))) 65i32;
            #continue (i32_add j 1i32) (i32_add (i32_mul v 16i32) digit);
        }};
        #let (weights, value) = plamo_host_weight_sample weights id offset;
        #if bool_not (i32_eq (i32_bits_from_f32 value) expected) {{ #break (weights, false); }};
        #if i32_eq sample 2i32 {{ #continue weights (i32_add id 1i32) 0i32; }};
        #continue weights id (i32_add sample 1i32);
    }};
    '''
    checks += """#let (weights, head) = plamo-weights::loader::plamo_host_weight_take weights (plamo-weights::plamo_lm_head_weight_id ());
    #let head_ok = #match head {
        Result::err _ _ _ => false,
        Result::ok _ _ values => { std_core::primitive::array::array_free values; true },
    };
    #let (weights, again) = plamo-weights::loader::plamo_host_weight_take weights (plamo-weights::plamo_lm_head_weight_id ());
    #let again_ok = #match again {
        Result::err _ _ _ => true,
        Result::ok _ _ values => { std_core::primitive::array::array_free values; false },
    };
    #let aliases = bool_not (i32_eq (plamo-weights::plamo_lm_head_weight_id ()) (plamo-weights::plamo_embedding_weight_id ()));
    #let (weights, embedding) = plamo-weights::loader::plamo_host_weight_take weights (plamo-weights::plamo_embedding_weight_id ());
    #let embedding_ok = #match embedding { Result::err _ _ _ => false, Result::ok _ _ values => { std_core::primitive::array::array_free values; true }, };
    #let aliases = std_core::primitive::bool::bool_and aliases embedding_ok;
    #let samples_ok = std_core::primitive::bool::bool_and samples_ok (std_core::primitive::bool::bool_and aliases (std_core::primitive::bool::bool_and head_ok again_ok));
    #let budget_ok = #match plamo-weights::loader::plamo_weight_budget_add 9223372036854775803i64 1i64 {
        Result::ok _ _ value => std_core::primitive::i64::i64_eq value 9223372036854775807i64,
        Result::err _ _ _ => false,
    };
    #let overflow_ok = #match plamo-weights::loader::plamo_weight_budget_add 9223372036854775804i64 1i64 {
        Result::ok _ _ _ => false, Result::err _ _ _ => true,
    };
    #let negative_ok = #match plamo-weights::loader::plamo_weight_budget_add 0i64 -1i64 {
        Result::ok _ _ _ => false, Result::err _ _ _ => true,
    };
    #let samples_ok = std_core::primitive::bool::bool_and samples_ok (std_core::primitive::bool::bool_and budget_ok (std_core::primitive::bool::bool_and overflow_ok negative_ok));
    """
    main = main.replace('            plamo_host_weights_free weights;',checks+'plamo_host_weights_free weights;')
    main = main.replace('(plamo-weights::schema::schema_host_bytes ())',f'{byte_count}i64').replace('#if okay { 0i32 }', '#if std_core::primitive::bool::bool_and okay samples_ok { 0i32 }')
    imports = ['#use plamo-weights::loader::plamo_host_weight_sample;', '#use plamo-weights::loader::PlamoHostWeights;']
    imports += ['#use plamo-weights::schema::'+n+';' for n in ('schema_rank','schema_dimension')]
    imports += ['#use std_core::primitive::i32::'+n+';' for n in ('i32_gte','i32_eq','i32_add','i32_sub','i32_mul','i32_div','i32_from_i64','i32_from_u8','i32_shl','i32_bits_from_f32')]
    imports += ['#use std_core::primitive::static_bytes::'+n+';' for n in ('StaticBytes','static_bytes_get')]
    imports += ['#use std_core::primitive::bool::bool_not;']
    main = '\n'.join(imports)+'\n'+main
    return main

if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='plamo-loader-') as tmp:
        d=Path(tmp)
        (d/'std').symlink_to(REPO/'std', target_is_directory=True)
        shutil.copytree(ROOT/'plamo-weights', d/'plamo-weights')
        shutil.copytree(ROOT/'plamo-load-check', d/'plamo-load-check')
        for member in ('plamo-weights','plamo-load-check'):
            manifest=d/member/'neco-package.json'
            doc=json.loads(manifest.read_text());doc['native-link-mode']='libc-start' if '--libc' in sys.argv else 'kernel-start'
            manifest.write_text(json.dumps(doc))
        (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-weights','plamo-load-check']}}))
        # Independent names and asymmetric shapes exercise every schema slot.
        shapes={f'tensor_{i:03d}': ([3] if i % 3 == 0 else [3,2] if i % 3 == 1 else [2,1,3]) for i in range(163)}
        data,samples=checkpoint(shapes,metadata={'format':'pt'})
        length=struct.unpack('<Q', data[:8])[0]
        tiny_schema=json.loads(data[8:8+length])
        tiny_schema={n:tiny_schema[n] for n in shapes}
        (d/'plamo-weights/src/schema.fe').write_text(gen.generate(tiny_schema))
        payload_size=sum(math.prod(s)*2 for s in shapes.values())
        (d/'plamo-load-check/src/main.fe').write_text(probe(samples,payload_size*2))
        run([CLI,'build',d/'plamo-load-check'],d)
        binary=d/'plamo-load-check/.neco/main'
        cases=[('valid',data,0),('empty',b'',5),('zero-header',bytes(8),1),('huge-header',b'\xff'*8,1),('short-header',data[:20],5),('duplicate',checkpoint(shapes,duplicate=True)[0],3),
               ('truncated',data[:-1],5),('trailing',data+b'x',6),
               ('unknown-metadata',checkpoint(shapes,metadata={'unexpected':'pt'})[0],3),
               ('bad-format',checkpoint(shapes,metadata={'format':'np'})[0],3)]
        for name in ('tensor_001','tensor_162'):
            bad=copy.deepcopy(shapes);bad.pop(name)
            cases.append(('missing-'+name,checkpoint(bad)[0],3)) # index payload size differs first
        names=list(shapes)
        for part, subset in enumerate((names[:81], names[81:])):
            cases.append((f'split-shard-{part}',checkpoint({n:shapes[n] for n in subset})[0],3))
        bad=copy.deepcopy(shapes);bad['extra.weight']=[3,2]
        cases.append(('extra',checkpoint(bad)[0],3))
        bad=copy.deepcopy(shapes);bad['tensor_001']=[2,3]
        cases.append(('transposed',checkpoint(bad)[0],3))
        cases.append(('wrong-dtype',checkpoint(shapes,'F32')[0],3))
        cases.append(('unknown', data.replace(b'tensor_000', b'other__000'), 3))
        # Out-of-range offset is rejected by the typed index, before allocation.
        raw=bytearray(data)
        prefix=struct.unpack('<Q', raw[:8])[0]
        h=json.loads(raw[8:8+prefix]); h['tensor_000']['data_offsets'][1]=9223372036854775807
        text=json.dumps(h,separators=(',', ':')).encode()
        cases.append(('offset-overflow',struct.pack('<Q',len(text))+text+raw[8+prefix:],3))
        # Valid sizes with exchanged physical offsets must still match the pin.
        h=json.loads(data[8:8+prefix])
        h['tensor_001']['data_offsets'], h['tensor_002']['data_offsets'] = h['tensor_002']['data_offsets'], h['tensor_001']['data_offsets']
        text=json.dumps(h,separators=(',', ':')).encode()
        cases.append(('offset-swap',struct.pack('<Q',len(text))+text+data[8+prefix:],3))
        h=json.loads(data[8:8+prefix]);h['tensor_001']['shape']=[9223372036854775807,2]
        text=json.dumps(h,separators=(',', ':')).encode()
        cases.append(('shape-overflow',struct.pack('<Q',len(text))+text+data[8+prefix:],3))
        for bits in (0x7f80,0xff80,0x7fc1):
            b=bytearray(data);b[-2:]=struct.pack('<H',bits)
            cases.append((f'nonfinite-{bits}',b,8))
        # Header grammar and schema rejection, independent Python-authored bytes.
        prefix=struct.unpack('<Q',data[:8])[0]
        raw_header=data[8:8+prefix];payload=data[8+prefix:]
        def from_text(text):
            return struct.pack('<Q',len(text))+text+payload
        h=json.loads(raw_header)
        # Reorder every descriptor field, add legal JSON whitespace, reorder tensors.
        reordered={k:dict(reversed(list(v.items()))) if k!='__metadata__' else v for k,v in reversed(list(h.items()))}
        cases.append(('reordered-whitespace',from_text(json.dumps(reordered,indent=2).encode()),0))
        cases.append(('without-metadata',checkpoint(shapes)[0],0))
        mutations=[
            ('empty-object',b'{}'),('trailing-json',raw_header+b'{}'),
            ('trailing-comma',raw_header[:-1]+b',}'),
            ('duplicate-metadata',raw_header[:-1]+b',"__metadata__":{"format":"pt"}}'),
            ('unknown-field',raw_header.replace(b'"dtype":"BF16"',b'"extra":0,"dtype":"BF16"',1)),
            ('duplicate-field',raw_header.replace(b'"dtype":"BF16"',b'"dtype":"BF16","dtype":"BF16"',1)),
            ('escaped-key',raw_header.replace(b'tensor_000',b'tensor_\\u003000',1)),
            ('negative-dimension',raw_header.replace(b'"shape":[3]',b'"shape":[-3]',1)),
            ('leading-zero',raw_header.replace(b'"shape":[3]',b'"shape":[03]',1)),
            ('fraction',raw_header.replace(b'"shape":[3]',b'"shape":[3.0]',1)),
            ('exponent',raw_header.replace(b'"shape":[3]',b'"shape":[3e0]',1)),
            ('null-dtype',raw_header.replace(b'"BF16"',b'null',1)),
            ('nonascii-name',raw_header.replace(b'tensor_000',b'tensor_\xff00',1)),
            ('missing-colon',raw_header.replace(b'"dtype":',b'"dtype"',1)),
            ('bad-whitespace',b'\v'+raw_header),
            ('negative-offset',raw_header.replace(b'"data_offsets":[0,',b'"data_offsets":[-0,',1)),
            ('integer-overflow',raw_header.replace(b'"shape":[3]',b'"shape":[18446744073709551616]',1)),
            ('signed-boundary',raw_header.replace(b'"shape":[3]',b'"shape":[9223372036854775807]',1)),
        ]
        for label,text in mutations: cases.append((label,from_text(text),3))
        for name,data,code in cases:
            (d/'model.safetensors').write_bytes(data)
            run([binary],d,code)
            print(name,'passed')
        if '--trace' in sys.argv:
            valid,_=checkpoint(shapes,metadata={'format':'pt'})
            (d/'model.safetensors').write_bytes(valid)
            header_length=struct.unpack('<Q',valid[:8])[0]
            baseline=None
            for limit,fail_after,code in ((1,-1,0),(3,-1,0),(3,8,4),(1,payload_size,4)):
                record=run([sys.executable,ROOT/'fixtures/trace_weights.py',binary,
                            str(8+header_length),str(limit),str(fail_after),str(code)],d)
                histogram=record.stdout.decode().splitlines()[1]
                assert histogram=='[]',histogram
                if baseline is None: baseline=histogram
                assert histogram==baseline,(histogram,baseline)
                print(record.stdout.decode(),end='')
            for name, content, code in cases:
                (d/'model.safetensors').write_bytes(content)
                record=run([sys.executable,ROOT/'fixtures/trace_weights.py',binary,
                            str(8+header_length), '0', '-1', str(code)],d)
                assert record.stdout.decode().splitlines()[1]==baseline
                print(name, record.stdout.decode(), end='')
        print('all small-schema CPU loader cases passed')
        original=(d/'plamo-load-check/src/main.fe').read_text()
        for bad in (
            '#fn lose : (w : plamo-weights::loader::PlamoHostWeights) -> () { () }',
            '#fn duplicate : (w : plamo-weights::loader::PlamoHostWeights) -> (plamo-weights::loader::PlamoHostWeights,plamo-weights::loader::PlamoHostWeights) { (w,w) }',
        ):
            (d/'plamo-load-check/src/main.fe').write_text(original+'\n'+bad)
            p=subprocess.run([CLI,'build',d/'plamo-load-check'],cwd=d,capture_output=True,timeout=300)
            assert p.returncode!=0 and b'ownership' in p.stderr,(p.returncode,p.stderr)
        print('weight owner drop/duplication rejected by compiler')
