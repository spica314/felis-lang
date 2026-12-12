"""Generator validation, independent of the host Unicode database."""
import hashlib
import importlib.util
import json
from pathlib import Path
import shutil
import tempfile
import unittest

spec = importlib.util.spec_from_file_location('ucd', Path(__file__).with_name('generate.py'))
g = importlib.util.module_from_spec(spec)
spec.loader.exec_module(g)

def row(cp, name='LETTER', category='Lu'):
    return ';'.join([cp, name, category] + [''] * 12)

class GeneratorTests(unittest.TestCase):
    def test_first_last_and_unassigned(self):
        table = g.categories(row('0041')+'\n'+row('10000','<Test, First>','Lo')+'\n'+row('10002','<Test, Last>','Lo'))
        self.assertEqual(table[65],1)
        self.assertEqual(table[0x10000:0x10004],b'\1\1\1\0')
        self.assertEqual(table[0xd800],0)
    def test_invalid_unicode_data(self):
        cases=[row('0041')+'\n'+row('0041'),row('0042')+'\n'+row('0041'),row('110000'),row('0041',category='XX'),row('0041','<Test, Last>'),row('0041','<Test, First>'),row('0041','<Test, First>')+'\n'+row('0042','<Other, Last>'),row('0041','<Test, First>')+'\n'+row('0042'),row('0041','<Test, First>')+'\n'+row('0042','<Test, Last>','Ll'),'broken']
        for text in cases:
            with self.subTest(text=text),self.assertRaises(ValueError):g.categories(text)
    def test_pinned_inputs_and_determinism(self):
        tables=g.profiles(g.load())
        for name,table in tables.items():
            source=g.generate(table)
            self.assertEqual(source,g.generate(table))
            self.assertEqual(source.encode(),(g.ROOT/'src'/({'category':'data16','smollm2':'data_smollm2'}[name]+'.fe')).read_bytes())
        table=tables['category']
        for cp,expected in [(0x41,1),(0x2160,2),(0xb2,2),(0x20000,1),(0x378,0),(0xd800,0),(0x10ffff,0)]:self.assertEqual(table[cp],expected)
    def test_missing_and_modified_inputs_rejected(self):
        original=g.ROOT
        with tempfile.TemporaryDirectory() as d:
            g.ROOT=Path(d)
            try:
                manifest={'inputs':{'test':{'UnicodeData.txt':{'sha256':hashlib.sha256(b'expected').hexdigest()}}}}
                (g.ROOT/'manifest.json').write_text(json.dumps(manifest))
                with self.assertRaises(FileNotFoundError):g.load()
                p=g.ROOT/'data/test/UnicodeData.txt';p.parent.mkdir(parents=True);p.write_bytes(b'changed')
                with self.assertRaisesRegex(ValueError,'hash mismatch'):g.load()
            finally:g.ROOT=original
    def test_whitespace_and_fold(self):
        self.assertEqual(g.whitespace('0009..000D ; White_Space # x\n0041 ; Other'),set(range(9,14)))
        with self.assertRaises(ValueError):g.whitespace('000D..0009 ; White_Space')
        self.assertEqual(g.folding('0041; C; 0061; # A\n0130; F; 0069 0307;'),{65:97})

if __name__=='__main__':unittest.main()
