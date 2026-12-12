#!/usr/bin/env python3
"""Explicit acquisition; never imported by offline generation or builds."""
import argparse
import hashlib
import json
from pathlib import Path
import urllib.request

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--output-dir',type=Path,required=True)
    a=p.parse_args()
    root=Path(__file__).resolve().parents[1]
    manifest=json.loads((root/'manifest.json').read_text())
    for version,files in manifest['inputs'].items():
        for name,entry in files.items():
            destination=a.output_dir/version/name
            if destination.exists() or destination.is_symlink():
                raise FileExistsError(destination)
            raw=urllib.request.urlopen(entry['url'],timeout=60).read()
            if hashlib.sha256(raw).hexdigest()!=entry['sha256']:
                raise ValueError(f'hash mismatch: {destination}')
            destination.parent.mkdir(parents=True,exist_ok=True)
            with destination.open('xb') as out:out.write(raw)
if __name__=='__main__':main()
