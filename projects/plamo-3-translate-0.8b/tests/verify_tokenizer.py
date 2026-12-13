"""Exercise Felis tokenizer against synthetic and independent fixed references.

Model-free by default. --real uses explicitly restored, hash-verified vocabulary;
--all-pieces also compares every individual encode/decode with the independent
oracle previously verified against upstream. No ML package/code is imported.
"""
import argparse
import json
import random
from pathlib import Path
import struct
import subprocess
import tempfile
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'tools'))
from contract_tools import ROOT, pins, verify_file
from prepare_tokenizer import compile_rows
from tokenizer_oracle import TokenizerOracle


def pack(values): return struct.pack('<'+'i'*len(values), *values)


def synthetic_rows():
    rows = [[f'<0x{i:02X}>', -100, 'BYTE'] for i in range(256)]
    rows += [[piece, score, 'NORMAL'] for piece, score in [
        ('a', -1), ('b', -1), ('ab', -2), ('aba', -3), ('ba', -2),
        ('x', -2000), ('xx', -2000), ('z', -1000),
        ('round-even-positive', 0.00025), ('round-even-negative', -0.00025), ('界', -0.5), ('a界', -1.5), ('   ', -0.2), ('a  b', 0),
        ('aaaa', 0), ('baaaab', 0), ('<|plamo:bos|>', 0),
        ('a<|plamo:bos|>b', 0), ('\uee00a', 0), ('\n\n\n\n', 0)]]
    return rows


class Checks:
    def __init__(self, binary, table, directory):
        self.binary, self.table, self.directory = binary, table, directory
        self.records = []; self.expected = []
    def add(self, mode, payload, n, limit, expected):
        self.records.append(pack([mode, len(payload), n, limit])+payload)
        self.expected.append((mode, expected))
    def encode(self, text, ids, bos=False, limit=4097):
        data = text.encode(); self.add(int(bos), data, len(data), limit, ids)
    def decode(self, ids, text, skip=False, limit=65536):
        self.add(3 if skip else 2, pack(ids), len(ids), limit, text.encode())
    def run(self):
        path = self.directory/'requests.bin'; path.write_bytes(b''.join(self.records))
        result = subprocess.run([str(self.binary), 'batch', str(path), str(self.table)],
                                capture_output=True, timeout=180)
        assert result.returncode == 0 and not result.stderr, (result.returncode, result.stderr[:3000])
        data = result.stdout; p = 0
        for index, (mode, expected) in enumerate(self.expected):
            assert p+4 <= len(data), (index, 'missing result', p, len(data))
            count, = struct.unpack_from('<i', data, p); p += 4
            if type(expected) is int:
                assert count == expected, (index, count, expected)
                continue
            assert count >= 0, (index, count, expected)
            length = count*(4 if mode < 2 else 1)
            actual = data[p:p+length]; p += length
            wanted = pack(expected) if mode < 2 else expected
            assert actual == wanted, (index, mode, actual[:200], wanted[:200])
        assert p == len(data), (p, len(data))
        count = len(self.records); self.records.clear(); self.expected.clear()
        return count


def verify(binary, real=False, all_pieces=False):
    total = 0
    with tempfile.TemporaryDirectory(prefix='plamo-tokenizer-check-') as tmp:
        directory = Path(tmp); source = directory/'synthetic.jsonl'
        rows = synthetic_rows(); source.write_text('\n'.join(json.dumps(x) for x in rows)+'\n')
        compiled = compile_rows(rows)
        node_count, = struct.unpack_from('<i', compiled, 12)
        terminal_scores = {struct.unpack_from('<i', compiled, 24+16*i+8)[0]:
                           struct.unpack_from('<i', compiled, 24+16*i+12)[0]
                           for i in range(node_count)}
        assert terminal_scores[264] == 2 and terminal_scores[265] == -2
        table = directory/'synthetic.plt2'; table.write_bytes(compiled)
        oracle = TokenizerOracle(source); checks = Checks(binary, table, directory)
        texts = ['', 'a', 'ab', 'aba', 'abab', 'z', 'x', 'xx', '界', 'a界', '\U0010ffff',
                 'a  b', 'baaaab', '\n\n\n\n', 'a\uee00b', '\uee00'*4,
                 'a<|plamo:bos|>b', 'a<|plamo:aaaa|>b', '<|plamo:|>',
                 '<|plamo:'+'x'*64+'|>', '<|plamo:'+'x'*65+'|>',
                 '<|plamo:a\x1cb|>', '\x00\r\n\t', 'é𐀀\U0010ffff']
        rng = random.Random(903)
        texts += [''.join(rng.choices('abx界 \n\uee00', k=rng.randrange(50))) for _ in range(150)]
        for text in texts:
            for bos in (False, True): checks.encode(text, oracle.encode(text, bos), bos)
        for i in range(len(rows)): checks.decode([i], oracle.decode([i]))
        for ids in ([0, 1, 2, 3, 16], [0xE3, 0x81, 0x82], [0xF0, 0x90], [0xED, 0xA0, 0x80], [255, 0, 128]):
            for skip in (False, True): checks.decode(ids, oracle.decode(ids, skip), skip)
        # Exact token capacity, checked failure then valid reuse of the same owner.
        checks.encode('ab', [258], limit=1); checks.encode('', [], limit=0)
        for mode, data, n, limit, code in [
            (0,b'ab',2,0,-1), (1,b'',0,0,-1), (0,b'\xff',1,10,-2),
            (0,b'\xed\xa0\x80',3,10,-2), (0,b'\xf4\x90\x80\x80',4,10,-2),
            (0,b'a',-1,10,-2), (0,b'a',2,10,-2), (0,b'a',1,-1,-2),
            (0,b'a',1,4098,-2), (0,b'a'*4097,4097,4097,-2),
            (2,pack([-1]),1,100,-2), (2,pack([len(rows)]),1,100,-2),
            (2,pack([1]),2,100,-2), (2,pack([1]),-1,100,-2),
            (2,pack([1]),1,-1,-2), (2,pack([1]),1,65537,-2),
            (2,pack([255]),1,2,-1)]:
            checks.add(mode,data,n,limit,code)
            checks.encode('ab', oracle.encode('ab'))
        checks.encode('a'*4096, oracle.encode('a'*4096), limit=4096)
        checks.decode([255], '\ufffd', limit=3)
        # Maximum admitted UTF-8 bytes and fallback output, with/without BOS.
        fallback = '\U0010ffff'*1024
        checks.encode(fallback, oracle.encode(fallback), limit=4096)
        checks.encode(fallback, oracle.encode(fallback, True), bos=True, limit=4097)
        checks.add(1, fallback.encode(), 4096, 4096, -1)
        checks.add(2, pack([255]*4098), 4098, 65536, -2)
        checks.decode([255]*4097, oracle.decode([255]*4097))
        for _ in range(300):
            ids = [rng.randrange(256) for _ in range(rng.randrange(1, 40))]
            checks.decode(ids, oracle.decode(ids))
        # The compiler must reject malformed model data before writing a table.
        for wrong in (rows[1:]+[['new', 0, 'NORMAL']], [None]*107521, rows[:-256], rows+[rows[-1]], rows+[['bad', float('nan'), 'NORMAL']],
                      rows+[['bad', -2001, 'NORMAL']], rows+[['bad', 0, 'OTHER']],
                      rows+[['', 0, 'NORMAL']], rows+[['\ud800', 0, 'NORMAL']]):
            try:
                compile_rows(wrong)
            except (ValueError, UnicodeError):
                pass
            else:
                raise AssertionError('malformed vocabulary accepted')
        total += checks.run()
        # Structural malformed-data checks execute the actual Felis loader.
        good = table.read_bytes(); empty = directory/'empty'; empty.write_bytes(b'')
        bad = directory/'bad.plt2'
        mutations = [b'', good[:23], good[:-1], good+b'\x00']
        for offset,value in [(0,0),(4,2),(8,255),(12,1000001),(16,-1),(20,8388609),
                             (24,1),(28,2147483647),(32,len(rows)),(36,20000001)]:
            data=bytearray(good); struct.pack_into('<i',data,offset,value); mutations.append(data)
        n,e=struct.unpack_from('<ii',good,12)
        edge_start=24+16*n
        for offset,value in [(edge_start,-1),(edge_start+4,0),
                             (edge_start+8,0xD800), (edge_start,0x110000), (24+16*n+8*e,1),
                             (24+16*n+8*e+4*len(rows),8388609),
                             (24+16*n+8*e+4*(len(rows)+1),-1)]:
            data=bytearray(good);struct.pack_into('<i',data,offset,value);mutations.append(data)
        for data in mutations:
            bad.write_bytes(data)
            result=subprocess.run([str(binary),'batch',str(empty),str(bad)],capture_output=True,timeout=20)
            assert result.returncode==101 and not result.stdout, (result.returncode,result.stderr)
        print(f'synthetic: {total} records; {len(mutations)} malformed tables rejected',flush=True)
        if real:
            source=ROOT/'.local/tokenizer.jsonl';verify_file(source,pins()['files']['tokenizer.jsonl'])
            rows=[json.loads(x) for x in source.read_text().splitlines()]
            table=directory/'actual.plt2';table.write_bytes(compile_rows(rows));oracle=TokenizerOracle(source)
            checks=Checks(binary,table,directory)
            golden=json.loads((ROOT/'tests/reference-golden.json').read_text())
            for item in golden['tokenizer']:
                assert oracle.encode(item['text'])==item['ids']
                checks.encode(item['text'],item['ids'])
                checks.encode(item['text'],[1]+item['ids'],bos=True)
                checks.decode(item['ids'],item['decoded'])
            for item in golden['pfml3']:
                checks.encode(item['prompt'],item['ids'])
            texts=[''.join(rng.choices('日本語abc \n\t😀é\uee00',k=rng.randrange(120))) for _ in range(200)]
            texts += ['a<|plamo:'+ 'x'*k+'|>b' for k in (0,1,63,64,65)]
            texts += ['a<|plamo:a'+chr(c)+'b|>z' for c in (9,10,28,31,32,133,160,0x1680,0x2000,0x2028,0x202F,0x205F,0x3000)]
            for text in texts: checks.encode(text,oracle.encode(text))
            for ids in ([0,1,2,3,16], [4,5,6,14,15,17,18]):
                for skip in (False,True): checks.decode(ids,oracle.decode(ids,skip),skip)
            count=checks.run(); total+=count; print(f'fixed upstream golden/random/boundary: {count} records',flush=True)
            if all_pieces:
                for start in range(0,len(rows),4096):
                    for i in range(start,min(start+4096,len(rows))):
                        checks.encode(rows[i][0],oracle.encode(rows[i][0]))
                        checks.decode([i],oracle.decode([i]))
                    total+=checks.run()
                print(f'all {len(rows)} vocabulary spellings encode + individual decodes matched',flush=True)
    print(f'passed {total} records',flush=True)

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--binary',type=Path,required=True)
    p.add_argument('--real',action='store_true');p.add_argument('--all-pieces',action='store_true')
    a=p.parse_args();verify(a.binary.resolve(),a.real,a.all_pieces)
