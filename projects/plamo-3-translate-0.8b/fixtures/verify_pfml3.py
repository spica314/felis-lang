"""Compare the Felis PFML3 builder with the independent, upstream-checked oracle.

No model/framework/GPU. Each record runs twice with returned input owners.
Optional --tokenizer-binary additionally encodes Felis-built prompts against
retained upstream golden IDs with an explicitly prepared private PLT2 table.
"""
import argparse
import json
from pathlib import Path
import random
import struct
import subprocess
import tempfile
from contract_tools import ROOT
from pfml3 import build_prompt


def pack(values): return struct.pack('<'+'i'*len(values),*values)


def verify(binary, tokenizer=None, table=None):
    records=[];expected=[]; successful=[]
    def add(source=b'a',target=b'en',from_=b'',has=False,limit=4096,
            sn=None,tn=None,fn=None,wanted=None):
        sn=len(source) if sn is None else sn;tn=len(target) if tn is None else tn
        fn=(len(from_) if has else 0) if fn is None else fn
        if wanted is None:
            try:
                prompt=build_prompt(source[:sn].decode(),target[:tn].decode(),
                                    from_[:fn].decode() if has else None).encode()
                wanted=prompt if len(prompt)<=limit else -1
            except (ValueError,UnicodeError): wanted=-2
        records.append(pack([len(source),sn,len(target),tn,len(from_),fn,int(has),limit])+source+target+from_)
        expected.extend([wanted,wanted])
        if isinstance(wanted,bytes): successful.append(wanted)
    cases=json.loads((ROOT/'fixtures/reference_cases.json').read_text())['translations']
    for case in cases:
        add(case['source'].encode(),case['target_lang'].encode(),case.get('source_lang','').encode(),'source_lang' in case)
    rng=random.Random(1103)
    for _ in range(160):
        source='x'+''.join(rng.choices('日本語abc \n\t😀é\uee00\x00<>|',k=rng.randrange(100)))
        add(source.encode(),rng.choice(['en','ja','ja(easy)','abc-defg','zh-hant']).encode(),b'en',bool(rng.randrange(2)))
    # Exact capacity, then one byte short. Include CR/LF, NUL, unicode whitespace.
    size=len(build_prompt('a','en').encode());add(limit=size);add(limit=size-1)
    for c in [9,10,11,12,13,*range(28,33),133,160,5760,*range(8192,8203),8232,8233,8239,8287,12288]:
        add(chr(c).encode());add((' '+chr(c)+'x'+chr(c)+' ').encode())
    for value in ('','EN','e','engg','en-abc','en-abcde','en-US','ja(easy) ', ' en','en\n','en-1234','<|plamo:bos|>','éé'):
        add(target=value.encode());add(from_=value.encode(),has=True)
    for value in (b'', b'   ', b'\xff',b'\xed\xa0\x80',b'\xf4\x90\x80\x80',b'<|plamo:',b'a<|plamo:tag|>z'):
        add(source=value)
    for value in ('<|plamo','<|plamO:bos|>','<|plamo;', '\u200b', '\x00','x<|plamo:'):
        add(value.encode())
    for kwargs in ({'sn':-1},{'sn':2},{'tn':-1},{'tn':3},{'fn':-1,'has':True},
                   {'fn':2,'from_':b'e','has':True},{'fn':1},
                   {'limit':-1},{'limit':4097},{'source':b'a'*4097}):
        add(**kwargs,wanted=-2)
    overhead=size-1
    add(source=b'a'*(4096-overhead),limit=4096)
    add(source=b'a'*(4097-overhead),limit=4096)
    with tempfile.TemporaryDirectory(prefix='plamo-pfml3-') as tmp:
        d=Path(tmp);path=d/'requests';path.write_bytes(b''.join(records))
        p=subprocess.run([str(binary),str(path)],capture_output=True,timeout=120)
        assert p.returncode==0 and not p.stderr,(p.returncode,p.stderr)
        data=p.stdout;offset=0
        for i,wanted in enumerate(expected):
            assert offset+4<=len(data),(i,'missing result')
            count,=struct.unpack_from('<i',data,offset);offset+=4
            if isinstance(wanted,int): assert count==wanted,(i,count,wanted)
            else:
                assert count==len(wanted),(i,count,len(wanted))
                assert data[offset:offset+count]==wanted,(i,data[offset:offset+count],wanted)
                offset+=count
        assert offset==len(data),(offset,len(data))
        if tokenizer:
            from verify_tokenizer import Checks
            check=Checks(tokenizer,table,d)
            golden=json.loads((ROOT/'fixtures/reference-golden.json').read_text())['pfml3']
            for item in golden:
                assert item['prompt'].encode() in successful
                check.encode(item['prompt'],item['ids'])
            print('retained upstream PFML3 ID sequences:',check.run())
        print(f'PFML3: {len(records)} records x 2 owner reuses; bytes/rejections/capacity passed')
    return records

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--binary',type=Path,required=True)
    p.add_argument('--tokenizer-binary',type=Path);p.add_argument('--table',type=Path)
    p.add_argument('--requests-out',type=Path)
    a=p.parse_args()
    if bool(a.tokenizer_binary)!=bool(a.table):p.error('tokenizer binary/table must be provided together')
    records=verify(a.binary.resolve(),a.tokenizer_binary.resolve() if a.tokenizer_binary else None,a.table)
    if a.requests_out:
        with a.requests_out.open('xb') as stream:stream.write(b''.join(records))
