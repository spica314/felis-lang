"""Explicit offline compiler of verified vocabulary into local PLT2 data.

No upstream executable code, framework, model weights or network is used.
The compiled vocabulary is private derived model data; never publish it.
"""
import argparse
import json
import math
from pathlib import Path
import struct
from contract_tools import ROOT, pins, verify_file, real_directory


def compile_rows(rows):
    if not 256 <= len(rows) <= 107520:
        raise ValueError('vocabulary count')
    nodes = [dict(children={}, token=-1, score=0)]
    raw = bytearray(); offsets = [0]; byte_ids = [-1] * 256; seen = set()
    for token, row in enumerate(rows):
        if not isinstance(row, list) or len(row) != 3:
            raise ValueError('row shape')
        piece, score, kind = row
        if (not isinstance(piece, str) or not piece or piece in seen or
                type(score) not in (int, float) or not math.isfinite(score) or
                kind not in ('BYTE', 'NORMAL', 'CONTROL', 'UNKNOWN')):
            raise ValueError('invalid/duplicate vocabulary row')
        seen.add(piece)
        score = round(score * 10000)
        if not -20000000 <= score <= 20000000:
            raise ValueError('score range')
        if kind == 'BYTE':
            import re
            if not re.fullmatch(r'<0x[0-9A-F]{2}>', piece):
                raise ValueError('byte spelling')
            value = int(piece[3:5], 16)
            if byte_ids[value] != -1: raise ValueError('duplicate byte')
            byte_ids[value] = token
            raw.append(value)
        else:
            raw.extend(piece.encode('utf-8', errors='strict'))
            node = 0
            for char in piece:
                cp = ord(char)
                if cp not in nodes[node]['children']:
                    nodes[node]['children'][cp] = len(nodes)
                    nodes.append(dict(children={}, token=-1, score=0))
                node = nodes[node]['children'][cp]
            nodes[node].update(token=token, score=score)
        offsets.append(len(raw))
    if -1 in byte_ids: raise ValueError('missing byte')
    edges = []; records = []
    for node in nodes:
        records.extend([len(edges)//2, len(node['children']), node['token'], node['score']])
        for cp, child in sorted(node['children'].items()): edges.extend([cp, child])
    if len(nodes) > 1000000 or len(raw) > 8388608:
        raise ValueError('compiled resource limit')
    header = [844385360, 1, len(rows), len(nodes), len(edges)//2, len(raw)]
    ints = header + records + edges + offsets + byte_ids
    result = struct.pack('<' + 'i'*len(ints), *ints) + raw
    if len(result) > 33554432: raise ValueError('compiled size limit')
    return result


def prepare(output):
    source = ROOT/'.local/tokenizer.jsonl'
    verify_file(source, pins()['files']['tokenizer.jsonl'])
    rows = [json.loads(line) for line in source.read_text().splitlines()]
    data = compile_rows(rows)
    real_directory(output.parent)
    with output.open('xb') as stream: stream.write(data)
    return len(data)

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    print(f'compiled {prepare(args.output)} bytes into {args.output}')
