"""Copy the CPU runtime packages into a fresh private build workspace.

Never overwrites a build or modifies public package manifests. No model inputs,
frameworks, networking or CUDA are used. --check checks public fixed schema.
"""
import argparse
import json
import shutil
from pathlib import Path
from contract_tools import ROOT, real_directory
from generate_weight_schema import generate

MEMBERS = ('plamo-weights', 'plamo-load-check', 'plamo-pfml3',
           'plamo-pfml3-check', 'plamo-tokenizer', 'plamo-math')

def prepare(name, mode='kernel-start'):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('workspace name must be one path component')
    if mode not in ('kernel-start', 'libc-start'): raise ValueError('link mode')
    if (ROOT/'plamo-weights/src/schema.fe').read_text()!=generate():
        raise ValueError('stale fixed schema')
    target=real_directory(ROOT/'.local',create=True)/name
    target.mkdir(exist_ok=False)
    (target/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    (target/'neco-package.json').write_text(json.dumps({'workspace':{'members':MEMBERS}})+'\n')
    for member in MEMBERS:
        shutil.copytree(ROOT/member,target/member,ignore=shutil.ignore_patterns('.neco'))
        manifest=target/member/'neco-package.json';doc=json.loads(manifest.read_text())
        doc['native-link-mode']=mode;manifest.write_text(json.dumps(doc)+'\n')
    return target

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('name')
    p.add_argument('--mode',default='kernel-start');a=p.parse_args();print(prepare(a.name,a.mode))
