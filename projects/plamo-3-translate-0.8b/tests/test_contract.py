"""Model-free offline positive/rejection coverage. Run with Python 3.11+."""
import copy
import hashlib
import json
import re
from pathlib import Path
import struct
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'tools'))
import contract_tools as c
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle


class ManifestTests(unittest.TestCase):
    def test_real_pins(self):
        self.assertEqual(len(c.pins()['files']), 12)
        c.check_tracked_contracts()

    def test_felis_checkpoint_pins(self):
        source = (c.ROOT / 'plamo-validate-checkpoint/src/main.fe').read_text()
        actual = re.findall(
            r'verify\s+([12])i32\s+"/([^"]+)"\s+(\d+)i32\s+"([0-9a-f]{64})"',
            source)
        expected = [('2', name, str(pin['size_bytes']), pin['sha256'])
                    for name, pin in c.pins()['files'].items()]
        for name in ('model-files.json', 'weight-schema.json', 'tokenizer-contract.json'):
            data = (c.ROOT / name).read_bytes()
            expected.append(('1', name, str(len(data)), hashlib.sha256(data).hexdigest()))
        self.assertCountEqual(actual, expected)

    def test_manifest_rejections(self):
        original = c.pins()
        mutations = [lambda p: p.update(revision='main'),
                     lambda p: p.update(repository='other/model'),
                     lambda p: p['files'].pop('LICENSE/ja'),
                     lambda p: p['files'].update({'../escape': p['files']['config.json']}),
                     lambda p: p['files']['config.json'].update(url='https://example.com/main'),
                     lambda p: p['files']['config.json'].update(size_bytes=True),
                     lambda p: p['files']['config.json'].update(sha256='bad')]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'manifest.json'
            for mutate in mutations:
                p = copy.deepcopy(original)
                mutate(p)
                path.write_text(json.dumps(p))
                with self.assertRaises(ValueError):
                    c.pins(path)

    def test_derived_contract_drift_rejected(self):
        original_load = c.load
        for key, value in [('generation_stop_ids', [2]), ('hf_skip_special_ids', [0,1,2,3,16]),
                           ('revision', 'main'), ('boundary_codepoint', 0), ('add_bos_token', 1)]:
            def changed(path):
                document = original_load(path)
                if Path(path).name == 'tokenizer-contract.json':
                    document[key] = value
                return document
            with patch.object(c, 'load', side_effect=changed):
                with self.assertRaises(ValueError):
                    c.check_tracked_contracts()

    def test_duplicate_json(self):
        with self.assertRaises(ValueError):
            json.loads('{"a":1,"a":2}', object_pairs_hook=c.unique_object)

    def test_golden_capture_provenance_drift_rejected(self):
        original_load = c.load
        for key in ('upstream_revision', 'source_manifest_sha256',
                    'reference_environment_sha256'):
            def changed(path):
                document = original_load(path)
                if Path(path).name == 'reference-golden.json':
                    document['provenance'][key] = 'changed'
                return document
            with patch.object(c, 'load', side_effect=changed):
                with self.assertRaisesRegex(ValueError, 'provenance mismatch'):
                    c.check_tracked_contracts()


class TensorTests(unittest.TestCase):
    def setUp(self):
        self.header = {'a': {'dtype': 'BF16', 'shape': [2, 2], 'data_offsets': [0, 8]},
                       'b': {'dtype': 'BF16', 'shape': [1], 'data_offsets': [8, 10]}}
        self.shapes = {'a': [2, 2], 'b': [1]}

    def check(self, header, size=118, shapes=None):
        return c.check_header(header, 100, size, self.shapes if shapes is None else shapes)

    def test_valid(self):
        self.assertEqual(len(self.check(self.header)), 2)
        self.assertEqual(len(c.expected_shapes()), 163)

    def test_tensor_rejections(self):
        for key, value in [('dtype', 'F32'), ('shape', [4]), ('shape', [True, 2]),
                           ('data_offsets', [0, 7]), ('data_offsets', [0, True]),
                           ('extra', 3)]:
            h = copy.deepcopy(self.header)
            h['a'][key] = value
            with self.assertRaises(ValueError):
                self.check(h)
        for offsets in ([7, 9], [9, 11], [0, 2], [-1, 1]):
            h = copy.deepcopy(self.header)
            h['b']['data_offsets'] = offsets
            with self.assertRaises(ValueError):
                self.check(h)
        for size in (117, 119):
            with self.assertRaises(ValueError):
                self.check(self.header, size)
        for h in ({'a': self.header['a']}, {**self.header, 'c': self.header['b']}):
            with self.assertRaises(ValueError):
                self.check(h)
        with self.assertRaises(ValueError):
            self.check({'a': {'dtype':'BF16', 'shape':[2**63], 'data_offsets':[0,2**64]}},
                       shapes={'a':[2**63]})

    def test_header_rejections(self):
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / 'model'
            for data in (b'', b'1234567', struct.pack('<Q', 0), struct.pack('<Q', 2**40),
                         struct.pack('<Q', 10) + b'{}', struct.pack('<Q', 13) + b'{"a":1,"a":2}'):
                p.write_bytes(data)
                with self.assertRaises((ValueError, json.JSONDecodeError)):
                    c.read_header(p)


class SourceTests(unittest.TestCase):
    def test_shell_acquisition_reuse_and_no_replace_rejections(self):
        result = subprocess.run(
            ['bash', str(c.ROOT / 'tests/test_model.sh')],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)


class PromptTests(unittest.TestCase):
    def test_preserve_and_source_option(self):
        p = build_prompt('  猫\n', 'en', 'ja')
        self.assertIn('<|plamo:msg|>  猫\n<|plamo:tag|>output', p)
        self.assertIn('input<|plamo:key|>lang<|plamo:val|>ja', p)
        self.assertTrue(p.startswith('<|plamo:bos|>'))
        self.assertTrue(build_prompt('Hello', 'ja(easy)').endswith('ja-easy<|plamo:msg|>'))

    def test_rejections(self):
        for source in ('', ' \n', '<|plamo:tag|>x', 'a<|plamo:unknown', None, 3, '\ud800'):
            with self.assertRaises((ValueError, UnicodeError)):
                build_prompt(source, 'en')
        for lang in ('EN', 'en-US', 'eng-abcd-extra', 'a', '', None, ' ja', 'ja\n'):
            with self.assertRaises(ValueError):
                build_prompt('Hello', lang)
        for option in ('history', 'context', 'glossary', 'form', 'messages', 'tools', 'anything'):
            with self.assertRaises(ValueError):
                build_prompt('Hello', 'ja', **{option:None})


class OracleTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        path = Path(self.temp.name) / 'vocab.jsonl'
        # The tie at 'abc' is ab+c versus a+bc; prefer the longest prefix.
        self.rows = [('a', -1, 'NORMAL'), ('ab', -2, 'NORMAL'), ('bc', -2, 'NORMAL'),
                     ('c', -1, 'NORMAL'), ('b', -1, 'NORMAL'),
                     ('  ', -1, 'NORMAL'), ('a  b', 0, 'NORMAL'),
                     ('aaaa', -1, 'NORMAL'), ('baaaab', 0, 'NORMAL'),
                     ('<|plamo:tag|>', 0, 'CONTROL'), ('b<|plamo:tag|>b', 0, 'NORMAL')]
        self.rows += [(f'<0x{i:02X}>', 0, 'BYTE') for i in range(256)]
        path.write_text(''.join(json.dumps(row)+'\n' for row in self.rows))
        self.oracle = TokenizerOracle(path)

    def test_minimum_cost_and_longest_tie(self):
        self.assertEqual(self.oracle.encode('abc'), [1, 3])

    def test_hard_boundaries(self):
        self.assertEqual(self.oracle.encode('a  b'), [0, 5, 4])
        self.assertEqual(self.oracle.encode('baaaab'), [4, 7, 4])
        self.assertEqual(self.oracle.encode('b<|plamo:tag|>b'), [4, 9, 4])
        self.assertEqual(self.oracle.encode('a\uee00b'), [0, 4])

    def test_utf8_byte_fallback_and_join(self):
        ids = self.oracle.encode('😀')
        self.assertEqual(len(ids), 4)
        self.assertEqual(self.oracle.decode(ids), '😀')
        self.assertEqual(self.oracle.decode(ids[:1]), '�')
        with self.assertRaises(ValueError):
            self.oracle.decode([-1])
        with self.assertRaises(ValueError):
            self.oracle.decode([True])
        with self.assertRaises(UnicodeError):
            self.oracle.encode('\ud800')
        self.assertEqual(self.oracle.encode(''), [])


if __name__ == '__main__':
    unittest.main()
