"""Prepare a fresh private native CLI build; no model/network/CUDA execution."""
import argparse
import json
from pathlib import Path
import shutil
import subprocess
from contract_tools import ROOT,real_directory


def instrument(d):
    # Private verification build only: never add protocol markers to public CLI.
    p=d/'plamo-translate/src/main.fe';s=p.read_text()
    def mark(label):
        text='PHASE '+label+'\\n'
        length=len('PHASE '+label)+1
        return f'#let err <- IO::stderr; #let _ <- IO::sys_write err "{text}" {length}i32;\n'
    s=s.replace(' #let s <- IO::cu_init', mark('tokenize')+' #let s <- IO::cu_init')
    s=s.replace(' #let (model,ids,r) <-', mark('initialize')+' #let (model,ids,r) <-')
    s=s.replace(' #let generated <-', mark('generate')+' #let generated <-')
    s=s.replace(' #let _ <- plamo-math::session::session_free', mark('decode')+' #let _ <- plamo-math::session::session_free')
    s=s.replace(' // Only generated tokens', mark('cleanup')+' // Only generated tokens')
    p.write_text(s)
    p=d/'plamo-math/src/session.fe';s=p.read_text()
    needle=' #let out = std_core::primitive::array::array_set out count id;'
    s=s.replace(needle,' #if i32_eq count 0i32 { '+mark('prefill')+' };\n'+needle)
    p.write_text(s)


def prepare(name,cli,runtime=ROOT,phase_probe=False):
    if not name or Path(name).name!=name or name in ('.','..'):raise ValueError('workspace name')
    d=real_directory(ROOT/'.local',create=True)/name;d.mkdir(exist_ok=False)
    (d/'std').symlink_to(ROOT.parents[1]/'std',target_is_directory=True)
    members=['plamo-math','plamo-weights','plamo-tokenizer','plamo-pfml3','plamo-translate']
    for pkg in members:shutil.copytree((runtime if pkg in ('plamo-math','plamo-weights') else ROOT)/pkg,d/pkg,ignore=shutil.ignore_patterns('.neco'))
    if phase_probe:
        instrument(d)
    (d/'neco-package.json').write_text(json.dumps({'workspace':{'members':members}})+'\n')
    subprocess.run([str(cli.resolve()),'build',str(d/'plamo-translate')],check=True,timeout=600)
    print(d,flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--name',required=True);p.add_argument('--cli',type=Path,required=True);p.add_argument('--runtime',type=Path,default=ROOT);p.add_argument('--phase-probe',action='store_true');a=p.parse_args();prepare(a.name,a.cli,a.runtime,a.phase_probe)
