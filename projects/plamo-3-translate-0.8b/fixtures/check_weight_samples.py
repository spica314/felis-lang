"""Explicit fixed-checkpoint CPU loader check against independent raw BF16 bits.

Requires restored hash-verified checkpoint; no ML framework, GPU or network.
Every tensor is loaded and finite-checked; first/middle/last bits are independently
read with Python struct. This is loading correctness, not a numerical model test.
"""
import json
import math
from pathlib import Path
import shutil
import struct
import sys
import tempfile
import time
from contract_tools import ROOT, load, pins, verify_file, read_header, check_tracked_contracts
from test_weight_loader import probe, run, CLI, REPO


def main():
    check_tracked_contracts()
    source=ROOT/'.local/model.safetensors'
    verify_file(source,pins()['files']['model.safetensors'])
    length,header=read_header(source)
    schema=load(ROOT/'weight-schema.json')['tensors'];samples=[];total=0
    with source.open('rb') as stream:
        for id,(name,entry) in enumerate(schema.items()):
            assert header[name]==entry
            n=math.prod(entry['shape']);total+=n;bits={}
            for offset in {0,n//2,n-1}:
                stream.seek(8+length+entry['data_offsets'][0]+2*offset)
                bits[offset]=struct.unpack('<H',stream.read(2))[0]
            samples.append((id,n,bits))
    with tempfile.TemporaryDirectory(prefix='plamo-checkpoint-') as tmp:
        d=Path(tmp);(d/'std').symlink_to(REPO/'std',target_is_directory=True)
        for member in ('plamo-weights','plamo-load-check'):
            shutil.copytree(ROOT/member,d/member,ignore=shutil.ignore_patterns('.neco'))
        (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':['plamo-weights','plamo-load-check']}}))
        (d/'model.safetensors').symlink_to(source)
        (d/'plamo-load-check/src/main.fe').write_text(probe(samples,total*4))
        run([CLI,'build',d/'plamo-load-check'],d)
        start=time.monotonic();run([d/'plamo-load-check/.neco/main'],d)
        print(f'{len(samples)} tensors; {total} F32 elements; {3*len(samples)} independent samples; distinct head/embedding take/re-take passed; load+check {time.monotonic()-start:.3f}s')

if __name__=='__main__': main()
