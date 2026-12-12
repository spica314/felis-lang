#!/usr/bin/env python3
"""Offline Unicode tables. Only hashed, vendored UCD inputs are accepted."""
import argparse
import hashlib
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
CATEGORIES = set('Lu Ll Lt Lm Lo Mn Mc Me Nd Nl No Pc Pd Ps Pe Pi Pf Po Sm Sc Sk So Zs Zl Zp Cc Cf Cs Co Cn'.split())

def categories(text):
    out = bytearray(0x110000)
    previous = -1
    pending = None
    for line in text.splitlines():
        fields = line.split(';')
        if len(fields) != 15:
            raise ValueError('UnicodeData: expected 15 fields')
        cp = int(fields[0], 16)
        name, category = fields[1:3]
        if cp <= previous or cp > 0x10ffff or category not in CATEGORIES:
            raise ValueError('UnicodeData: duplicate, unordered, invalid code point/category')
        previous = cp
        kind = {'L': 1, 'N': 2}.get(category[0], 0)
        if name.endswith(', First>'):
            if pending is not None:
                raise ValueError('nested First')
            pending = (cp, name[:-8], category)
        elif name.endswith(', Last>'):
            if pending is None or pending[1:] != (name[:-7], category):
                raise ValueError('unmatched Last')
            start = pending[0]
            out[start:cp + 1] = bytes([kind]) * (cp + 1 - start)
            pending = None
        else:
            if pending is not None:
                raise ValueError('missing Last')
            out[cp] = kind
    if pending is not None:
        raise ValueError('missing Last')
    out[0xd800:0xe000] = bytes(0x800)
    return out

def whitespace(text):
    out = set()
    for line in text.splitlines():
        line = line.split('#')[0].strip()
        if not line:
            continue
        span, prop = map(str.strip, line.split(';'))
        if prop != 'White_Space':
            continue
        bounds = span.split('..')
        a, b = int(bounds[0], 16), int(bounds[-1], 16)
        if a > b or b > 0x10ffff or out.intersection(range(a, b + 1)):
            raise ValueError('invalid White_Space interval')
        out.update(range(a, b + 1))
    if not out:
        raise ValueError('missing White_Space')
    return out

def folding(text):
    result = {}
    for line in text.splitlines():
        line = line.split('#')[0].strip()
        if not line:
            continue
        cp, status, mapping, _ = map(str.strip, line.split(';'))
        if status in ('C', 'S'):
            source, target = int(cp, 16), int(mapping, 16)
            if source in result or source > 0x10ffff or target > 0x10ffff:
                raise ValueError('invalid simple fold')
            result[source] = target
    return result

def load():
    manifest = json.loads((ROOT / 'manifest.json').read_text())
    inputs = {}
    for version, files in manifest['inputs'].items():
        inputs[version] = {}
        for name, record in files.items():
            raw = (ROOT / 'data' / version / name).read_bytes()
            if hashlib.sha256(raw).hexdigest() != record['sha256']:
                raise ValueError(f'hash mismatch: {version}/{name}')
            inputs[version][name] = raw.decode('utf-8')
    return inputs

def profiles(inputs):
    values = {v: categories(f['UnicodeData.txt']) for v, f in inputs.items()}
    normal = values['16.0.0']
    # tokenizers 0.20.3 ByteLevel uses Unicode14 letters; Digits uses Unicode15 N.
    smol = bytearray(1 if a == 1 else 2 if b == 2 else 0
                     for a, b in zip(values['14.0.0'], values['15.0.0']))
    for version, table in [('16.0.0', normal), ('14.0.0', smol)]:
        for cp in whitespace(inputs[version]['PropList.txt']):
            if table[cp]:
                raise ValueError('L/N intersects whitespace')
            table[cp] = 3
    return {'category': normal, 'smollm2': smol}

def ranges(table):
    result = []
    start = 0
    for cp in range(1, len(table)):
        if table[cp] != table[start]:
            result.append((start, cp - 1, table[start]))
            start = cp
    result.append((start, len(table) - 1, table[start]))
    return result

HEADER = '// Generated from official Unicode data by ../tools/generate.py.\n// SPDX-License-Identifier: Unicode-3.0\n// Unicode 16.0.0; compatibility profile L14.0.0/N15.0.0/White_Space14.0.0.\n// Inputs and hashes: ../manifest.json; notice: ../UNICODE-LICENSE.txt.\n'

def generate(table):
    rs = ranges(table)
    encoded = ''.join(f'{x:06x}' for row in rs for x in row)
    return (HEADER + '#use std_core::primitive::static_bytes::StaticBytes;\n'
            + '#pub #fn encoded : (unit : ()) -> StaticBytes {\n    "' + encoded + '"\n}\n'
            + '#pub #fn count : (unit : ()) -> i32 { ' + str(len(rs)) + 'i32 }\n')

def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    inputs = load()
    for version, files in inputs.items():
        fold = folding(files['CaseFolding.txt'])
        aliases = {cp for cp in range(0x110000) if fold.get(cp, cp) in map(ord, 'strvemld')}
        if aliases != set(map(ord, 'strvemldSTRVEMLDſ')):
            raise ValueError(f'unexpected contraction aliases: {version}')
    for name, table in profiles(inputs).items():
        path = ROOT / 'src' / ({'category':'data16','smollm2':'data_smollm2'}[name] + '.fe')
        source = generate(table)
        if args.check:
            if path.read_bytes() != source.encode():
                raise ValueError(f'stale generated file: {path}')
        else:
            path.write_bytes(source.encode())
        print(f'{name}: {len(ranges(table))} intervals')

if __name__ == '__main__':
    main()
