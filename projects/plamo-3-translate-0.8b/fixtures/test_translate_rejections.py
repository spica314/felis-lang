"""CPU-only CLI preflight rejection with a cuInit trap; no CUDA driver executes.

The trap's positive control deliberately fails at initialization after a valid
preflight. This is not a model or GPU test. Uses an already prepared PLT2 file.
"""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile
from contract_tools import ROOT

def check(binary,tokenizer):
    with tempfile.TemporaryDirectory(prefix='cli-reject-',dir=ROOT/'.local') as name:
        d=Path(name);c=d/'trap.c';so=d/'trap.so'
        c.write_text('#include <unistd.h>\nint cuInit(unsigned x){(void)x;write(2,"CPU-cuInit-trap\\n",16);return 99;}\n')
        subprocess.run(['cc','-shared','-fPIC','-O2',str(c),'-o',str(so)],check=True,timeout=30)
        env=os.environ.copy();env.update(LD_PRELOAD=str(so),CUDA_VISIBLE_DEVICES='')
        files={}
        for label,raw in {'good':'猫'.encode(),'empty':b'','reserved':b'<|plamo:tag|>','utf8':b'\xff','oversize':b'a'*4097}.items():
            files[label]=d/label;files[label].write_bytes(raw)
        base=[str(tokenizer),str(d/'nonexistent-model'),'en','ja','1',str(files['good'])]
        cases=[[],base+['--unknown'],base+['--tensor-core','--tensor-core'],base+['--diagnostics','--diagnostics'],base+['--tensor-core','--unknown'],base[:4]+['99',base[-1]],base[:4]+['-1',base[-1]],base[:4]+['2147483647',base[-1]]]
        cases.extend(base+flags for flags in (
            ['--tensor-core-down','--tensor-core-down'],
            ['--tensor-core','--tensor-core-down'],
            ['--cpu-weights','--cpu-weights'],
            ['--cpu-weights','--tensor-core'],
            ['--tensor-core-down','--cpu-weights'],
            ['--tensor-core-down','--tensor-core'],
        ))
        for label in ('empty','reserved','utf8','oversize'):cases.append(base[:-1]+[str(files[label])])
        cases+=[base[:2]+['EN']+base[3:],base[:3]+['JA']+base[4:]]
        for args in cases:
            r=subprocess.run([str(binary),*args],env=env,capture_output=True,timeout=30)
            assert r.returncode==101 and not r.stdout and b'CPU-cuInit-trap' not in r.stderr,(args,r.returncode,r.stdout,r.stderr)
        valid_options = [[], ['--diagnostics']]
        for mode in ('--tensor-core','--tensor-core-down','--cpu-weights'):
            valid_options.extend(([mode],[mode,'--diagnostics'],['--diagnostics',mode]))
        for flags in valid_options:
            r=subprocess.run([str(binary),*base,*flags],env=env,capture_output=True,timeout=30)
            assert r.returncode==101 and b'CPU-cuInit-trap' in r.stderr and b'translation CUDA failure' in r.stderr and not r.stdout,(flags,r.returncode,r.stdout,r.stderr)
        print(f'{len(cases)} CLI preflight rejections and {len(valid_options)} cuInit-trap positive controls passed; no CUDA execution')

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('binary',type=Path);p.add_argument('tokenizer',type=Path);a=p.parse_args();check(a.binary.resolve(),a.tokenizer.resolve())
