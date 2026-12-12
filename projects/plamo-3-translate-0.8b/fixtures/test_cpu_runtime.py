"""Model-free project CPU loader/PFML3 regressions, both native startup modes.

Pass a built neco CLI. --trace explicitly enables Linux ptrace ownership/fault
observation and must run with ptrace permission. No GPU, network or framework.
"""
import argparse
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from contract_tools import ROOT
from runtime_workspace import MEMBERS


def run(args,cwd=None):
    p=subprocess.run([str(x) for x in args],cwd=cwd,capture_output=True,timeout=600)
    if p.returncode:raise AssertionError((args,p.returncode,p.stdout.decode(),p.stderr.decode()))
    print(p.stdout.decode(),end='',flush=True)


def main(cli,trace=False):
    run([sys.executable,'-B',ROOT/'fixtures/generate_weight_schema.py','--check'])
    for mode in ('kernel-start','libc-start'):
        print(mode,flush=True)
        args=[sys.executable,'-u','-B',ROOT/'fixtures/test_weight_loader.py',cli]
        if mode=='libc-start':args.append('--libc')
        if trace and mode=='kernel-start':args.append('--trace')
        run(args)
        with tempfile.TemporaryDirectory(prefix='plamo-runtime-') as tmp:
            d=Path(tmp);(d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
            (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':MEMBERS}}))
            for member in MEMBERS:
                shutil.copytree(ROOT/member,d/member,ignore=shutil.ignore_patterns('.neco'))
                manifest=d/member/'neco-package.json';doc=json.loads(manifest.read_text());doc['native-link-mode']=mode
                manifest.write_text(json.dumps(doc))
            shapes=d/'math-shapes';(shapes/'src').mkdir(parents=True)
            (shapes/'neco-package.json').write_text(json.dumps({'name':'math-shapes','native-link-mode':mode,'dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']}))
            shutil.copyfile(ROOT/'fixtures/math_shapes.fe',shapes/'src/main.fe')
            (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':[*MEMBERS,'math-shapes']}}))
            run([cli,'build',shapes],d);run([shapes/'.neco/main'],d)
            print('31 math shape/window bounds passed without CUDA',flush=True)
            manifest=d/'plamo-pfml3-check/neco-package.json';doc=json.loads(manifest.read_text());doc['dependencies']['plamo-math']={'workspace':True};manifest.write_text(json.dumps(doc))
            package=d/'plamo-pfml3-check';binary=package/'.neco/main';entry=package/'src/main.fe'
            run([cli,'build',package],d)
            requests=d/'requests'
            run([sys.executable,'-B',ROOT/'fixtures/verify_pfml3.py','--binary',binary,'--requests-out',requests],d)
            if trace:
                for extra in ([],['--short-read']):
                    run([sys.executable,'-B',ROOT/'fixtures/trace_pfml3.py',binary,requests,*extra],d)
            original=entry.read_text()
            for bad in (
                '#fn lose_buffer : (w : plamo-math::Buffer) -> () { () }',
                '#fn duplicate_buffer : (w : plamo-math::Buffer) -> (plamo-math::Buffer,plamo-math::Buffer) { (w,w) }',
                '#fn lose : (w : std_core::primitive::array::ArrayVL u8) -> () { () }',
                '#fn duplicate : (w : std_core::primitive::array::ArrayVL u8) -> (std_core::primitive::array::ArrayVL u8,std_core::primitive::array::ArrayVL u8) { (w,w) }',
            ):
                entry.write_text(original+'\n'+bad)
                p=subprocess.run([str(cli),'build',str(package)],cwd=d,capture_output=True,timeout=300)
                assert p.returncode!=0 and b'ownership' in p.stderr,(p.returncode,p.stderr)
            print('PFML3 input owner drop/duplication rejected',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('cli',type=Path)
    p.add_argument('--trace',action='store_true');a=p.parse_args();main(a.cli.resolve(),a.trace)
