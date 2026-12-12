"""Prepare a private tokenizer build workspace; never modifies public sources."""
import argparse
import json
from pathlib import Path
import shutil
from contract_tools import ROOT, real_directory


def prepare(name, mode='kernel-start'):
    if not name or Path(name).name != name or name in ('.', '..'):
        raise ValueError('workspace name must be one path component')
    if mode not in ('kernel-start', 'libc-start'): raise ValueError('link mode')
    local = real_directory(ROOT/'.local', create=True)
    target = local/name
    target.mkdir(exist_ok=False)
    (target/'std').symlink_to(ROOT.parents[1]/'std', target_is_directory=True)
    members = ['plamo-tokenizer', 'plamo-tokenizer-bin']
    (target/'neco-package.json').write_text(json.dumps({'workspace': {'members': members}})+'\n')
    for member in members:
        shutil.copytree(ROOT/member, target/member, ignore=shutil.ignore_patterns('.neco'))
        path = target/member/'neco-package.json'; doc = json.loads(path.read_text())
        doc['native-link-mode'] = mode
        path.write_text(json.dumps(doc)+'\n')
    return target

if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('name'); p.add_argument('--mode', default='kernel-start')
    a = p.parse_args(); print(prepare(a.name, a.mode))
