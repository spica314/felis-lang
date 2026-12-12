"""CPU compile-only rejection checks for inference device/cache/block owners.

Uses a prepared private verify_inference workspace. No CUDA, ptrace, model or
framework executes. Compiler must identify ownership errors, not missing packages.
"""
import argparse
import json
from pathlib import Path
import subprocess


def check(workspace,cli):
    manifest=workspace/'neco-package.json';doc=json.loads(manifest.read_text())
    cases={
        'drop-cache':'#fn invalid : (c : plamo-math::block::Cache) -> () { () }',
        'duplicate-cache':'#fn invalid : (c : plamo-math::block::Cache) -> (plamo-math::block::Cache,plamo-math::block::Cache) { (c,c) }',
        'drop-block':'#fn invalid : (b : plamo-math::block::Block) -> () { () }',
        'duplicate-buffer':'#fn invalid : (b : plamo-math::Buffer) -> (plamo-math::Buffer,plamo-math::Buffer) { (b,b) }',
    }
    for name,source in cases.items():
        d=workspace/name;(d/'src').mkdir(parents=True,exist_ok=False)
        (d/'neco-package.json').write_text(json.dumps({'name':name,'native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
        (d/'src/main.fe').write_text(source+'\n#entrypoint main;\n#fn main : () { () }\n')
        doc['workspace']['members'].append(name);manifest.write_text(json.dumps(doc)+'\n')
        p=subprocess.run([str(cli),'build',str(d)],capture_output=True,text=True,timeout=180)
        if p.returncode==0 or 'ownership:' not in p.stderr:raise AssertionError((name,p.returncode,p.stderr))
        if not any(x in p.stderr for x in ('not consumed','more than once','already consumed','must be consumed','consumed twice','reused at')):
            raise AssertionError((name,p.stderr))
        print(name+': '+p.stderr.strip(),flush=True)
    print('4 inference owner rejection checks passed')

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('workspace',type=Path);p.add_argument('cli',type=Path);a=p.parse_args();check(a.workspace.resolve(),a.cli.resolve())
