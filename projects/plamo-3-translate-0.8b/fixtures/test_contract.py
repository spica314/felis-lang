"""Model-free offline positive/rejection coverage. Run with Python 3.11+."""
import copy
import hashlib
import io
import json
import os
from pathlib import Path
import struct
import tempfile
import unittest
from unittest.mock import patch
import contract_tools as c
import source_files as s
from reference_environment import verify_tokenizers_files
from pfml3 import build_prompt
from tokenizer_oracle import TokenizerOracle


class ManifestTests(unittest.TestCase):
    def test_reference_pins(self):
        env = c.load(c.ROOT / 'reference-environment.json')
        requirements = (c.ROOT / 'fixtures/reference-requirements.txt').read_text().splitlines()
        self.assertEqual(sorted(requirements), sorted(
            f'{name}=={version}' for name, version in env['packages'].items()))
        self.assertEqual(env['packages']['tokenizers'], '0.23.1')
        self.assertIn('tokenizers.abi3.so', env['tokenizers_files'])

    def test_tokenizers_files(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            module = root / '__init__.py'
            expected = {module.name: hashlib.sha256(b'').hexdigest()}
            with self.assertRaises(ValueError):
                verify_tokenizers_files(root, expected)
            module.touch()
            verify_tokenizers_files(root, expected)
            module.write_bytes(b'changed')
            with self.assertRaises(ValueError):
                verify_tokenizers_files(root, expected)
            module.write_bytes(b'')
            extra = root / 'extra.py'
            extra.touch()
            with self.assertRaises(ValueError):
                verify_tokenizers_files(root, expected)
            extra.unlink()
            extra.symlink_to(module)
            with self.assertRaises(ValueError):
                verify_tokenizers_files(root, expected)

    def test_real_pins(self):
        self.assertEqual(len(c.pins()['files']), 12)
        c.check_tracked_contracts()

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
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.stage, self.cache, self.local = [self.root / n for n in ('stage', 'cache', 'local')]
        self.entries = {}
        for name, data in [('a.json', b'abc'), ('LICENSE/en', b'license')]:
            p = self.stage / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(data)
            self.entries[name] = {'size_bytes':len(data), 'sha256':hashlib.sha256(data).hexdigest(), 'url':'unused'}
        self.pins = patch.object(s, 'pins', return_value={'files':self.entries})
        self.pins.start()
        self.addCleanup(self.pins.stop)
        self.network = patch('urllib.request.urlopen', side_effect=AssertionError('offline network call'))
        self.network.start()
        self.addCleanup(self.network.stop)

    def publish(self):
        s.publish(self.stage, self.cache)

    def test_publish_restore_and_reuse(self):
        self.publish()
        self.publish()
        s.restore(self.cache, self.local)
        s.restore(self.cache, self.local)
        for name in self.entries:
            p = self.local / name
            self.assertTrue(p.is_symlink())
            self.assertEqual(os.readlink(p), str(self.cache / name))
        self.assertFalse(self.local.is_symlink())
        self.assertFalse((self.local / 'LICENSE').is_symlink())
        s.fetch(self.stage)  # Complete verified staging is reusable without network.

    def test_fetch_download_and_reuse(self):
        empty = self.root / 'download'
        data = {'a.json':b'abc', 'LICENSE/en':b'license'}
        entries = {name:{**entry, 'url':name} for name,entry in self.entries.items()}
        with patch.object(s, 'pins', return_value={'files':entries}), patch('urllib.request.urlopen', side_effect=lambda url,timeout: io.BytesIO(data[url])) as network:
            s.fetch(empty)
            self.assertEqual(network.call_count, 2)
            s.fetch(empty)
            self.assertEqual(network.call_count, 2)
        for name, content in data.items():
            self.assertEqual((empty/name).read_bytes(), content)
        self.assertEqual(sorted(p.name for p in empty.iterdir()), ['LICENSE','a.json'])

    def test_fetch_rejects_corrupt_download_and_cleans_temporary(self):
        empty = self.root / 'download'
        with patch('urllib.request.urlopen', return_value=io.BytesIO(b'bad')):
            with self.assertRaises(ValueError):
                s.fetch(empty)
        self.assertEqual(list(empty.iterdir()), [])

    def test_corrupt_existing_cache_no_publication(self):
        self.cache.mkdir()
        (self.cache / 'a.json').write_bytes(b'bad')
        with self.assertRaises(ValueError):
            self.publish()
        self.assertFalse((self.cache / 'LICENSE').exists())
        self.assertEqual((self.cache / 'a.json').read_bytes(), b'bad')

    def test_invalid_stage_no_cache(self):
        (self.stage / 'LICENSE/en').write_bytes(b'broken')
        with self.assertRaises(ValueError):
            self.publish()
        self.assertFalse(self.cache.exists())

    def test_source_symlink_and_directory_rejected(self):
        p = self.stage / 'a.json'
        p.unlink()
        p.symlink_to(self.stage / 'LICENSE/en')
        with self.assertRaises(ValueError):
            self.publish()
        p.unlink()
        p.mkdir()
        with self.assertRaises(ValueError):
            s.fetch(self.stage)
        self.assertFalse(self.cache.exists())

    def test_conflicts_preflight_all_before_links(self):
        self.publish()
        for kind in ('file', 'directory', 'relative', 'dangling', 'wrong'):
            local = self.root / kind
            occupied = local / 'LICENSE/en'
            occupied.parent.mkdir(parents=True)
            if kind == 'file': occupied.write_bytes(b'keep')
            elif kind == 'directory': occupied.mkdir()
            elif kind == 'relative': occupied.symlink_to('../../cache/LICENSE/en')
            elif kind == 'dangling': occupied.symlink_to('/missing/plamo')
            else: occupied.symlink_to(self.cache / 'a.json')
            with self.assertRaises(ValueError):
                s.restore(self.cache, local)
            self.assertFalse(os.path.lexists(local / 'a.json'))
            self.assertTrue(os.path.lexists(occupied))

    def test_missing_cache_no_local_mutation(self):
        with self.assertRaises(FileNotFoundError):
            s.restore(self.cache, self.local)
        self.assertFalse(self.local.exists())

    def test_corrupt_cache_no_local_mutation(self):
        self.publish()
        (self.cache / 'LICENSE/en').write_bytes(b'changed')
        with self.assertRaises(ValueError):
            s.restore(self.cache, self.local)
        self.assertFalse(self.local.exists())

    def test_symlink_ancestors_rejected(self):
        self.publish()
        alias = self.root / 'alias'
        alias.symlink_to(self.cache, target_is_directory=True)
        with self.assertRaises(ValueError):
            s.restore(alias, self.local)
        self.local.symlink_to(self.cache, target_is_directory=True)
        with self.assertRaises(ValueError):
            s.restore(self.cache, self.local)
        self.local.unlink()
        self.local.mkdir()
        (self.local / 'LICENSE').symlink_to(self.cache / 'LICENSE', target_is_directory=True)
        with self.assertRaises(ValueError):
            s.restore(self.cache, self.local)
        self.assertFalse(os.path.lexists(self.local / 'a.json'))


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
