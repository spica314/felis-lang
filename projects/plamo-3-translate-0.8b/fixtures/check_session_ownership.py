"""Compile-only session/stack/generation ownership rejection; no CUDA or ptrace."""
import argparse
import json
from pathlib import Path
import subprocess

def check(d,cli):
    manifest=d/'neco-package.json';doc=json.loads(manifest.read_text())
    for kind in ('Session','Blocks','Generation'):
        t='plamo-math::session::'+kind
        for mode,body,result in (('drop','()','()'),('duplicate','(x,x)',f'({t},{t})')):
            name=mode+'-'+kind.lower();p=d/name;(p/'src').mkdir(parents=True)
            (p/'neco-package.json').write_text(json.dumps({'name':name,'native-link-mode':'libc-start','dependencies':{'plamo-math':{'workspace':True}},'felis-bin-entrypoints':['src/main.fe']})+'\n')
            (p/'src/main.fe').write_text(f'#fn bad : (x : {t}) -> {result} {{ {body} }}\n#entrypoint main;\n#fn main : () {{ () }}\n')
            doc['workspace']['members'].append(name);manifest.write_text(json.dumps(doc)+'\n')
            r=subprocess.run([str(cli),'build',str(p)],capture_output=True,text=True,timeout=180)
            if r.returncode==0 or 'ownership:' not in r.stderr:raise AssertionError((name,r.returncode,r.stderr))
            if not any(x in r.stderr for x in ('not consumed','more than once','already consumed','must be consumed','consumed twice','reused at')):raise AssertionError(r.stderr)
            print(name+': '+r.stderr.strip(),flush=True)
    print('6 session ownership rejections passed')

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('workspace',type=Path);p.add_argument('cli',type=Path);a=p.parse_args();check(a.workspace.resolve(),a.cli.resolve())
