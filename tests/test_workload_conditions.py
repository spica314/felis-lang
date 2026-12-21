import copy
from datetime import datetime, timezone
import hashlib
import json
from pathlib import Path
import tempfile
import unittest

import full_test_report as reports
import workload_conditions as load
from test_full_test_report import report


class Workload(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.sample = Path(self.tmp.name)/'samples.jsonl'
        self.sample.write_text('{"cpu":"observed","io":"observed","memory":"observed"}\n')

    def evidence(self, kind='isolated'):
        return dict(version=1, classification=kind, profile='manager-profile-1',
            manager_control='measurement-1', target='exact-patch-set', source_sha256='fixed',
            observed_start='2026-10-20T00:00:00+00:00', observed_end='2026-10-20T00:05:00+00:00',
            sample_path=str(self.sample), sample_sha256=hashlib.sha256(self.sample.read_bytes()).hexdigest(),
            resource_waits=[], intervals=[] if kind == 'isolated' else [dict(
                role='main',task='task-2',owner='main-command',target='main-change',command='cpu-local',
                cargo_jobs=1,uses_gpu=False,start='2026-10-20T00:01:00+00:00',end='2026-10-20T00:02:00+00:00')])

    def report(self, ident='a', kind='isolated'):
        r = report(report_id=ident)
        r.update(verification_target='exact-patch-set', started_at='2026-10-20T00:00:01+00:00', finished_at='2026-10-20T00:04:59+00:00', workload=self.evidence(kind))
        return r

    def test_unknown_load_preserves_functional_results(self):
        r = report()
        r['workload'] = dict(version=1, classification='unknown', reason='missing monitor')
        self.assertEqual(reports.report_values(r)['standard'], [250])
        self.assertEqual(load.comparison(r)['classification'], 'unknown')

    def test_intervals_window_hash_and_schema_refusals(self):
        r=self.report();load.capture(r['workload'],r['started_at'],r['finished_at'])
        for mutate in [lambda v:v.update(version=True), lambda v:v.update(classification='fast'),
                       lambda v:v.update(observed_end='2026-10-20T00:01:00+00:00'),
                       lambda v:v.update(intervals=self.evidence('concurrent-main-local')['intervals']),
                       lambda v:v.update(sample_sha256='0'*64)]:
            v=self.evidence();mutate(v)
            with self.assertRaises(ValueError):load.capture(v,r['started_at'],r['finished_at'])
        v=self.evidence('concurrent-main-local');v['intervals'][0]['uses_gpu']=True
        with self.assertRaises(ValueError):load.validate(v)
        v=self.evidence('concurrent-main-local');v['intervals'][0]['cargo_jobs']=True
        with self.assertRaises(ValueError):load.validate(v)
        self.sample.write_text('changed bytes')
        with self.assertRaises(ValueError):load.capture(r['workload'],r['started_at'],r['finished_at'])

    def test_concurrent_profile_is_exact_and_unknown_not_isolated(self):
        a=self.report('a','concurrent-main-local'); b=copy.deepcopy(a)
        b['workload']['profile']='different-approved-profile'
        self.assertNotEqual(load.comparison(a),load.comparison(b))
        wrong=copy.deepcopy(a);wrong['verification_target']='other'
        with self.assertRaises(ValueError):load.comparison(wrong)
        b['workload']['intervals']=[]
        with self.assertRaises(ValueError):load.comparison(b)

    def test_attachment_preserves_raw_and_prevents_duplicate_measurement(self):
        import subprocess
        import sys
        root=Path(self.tmp.name); raw=root/'raw.json'; ev=root/'load.json'; out=root/'attached.json'
        r=self.report();r['workload']=dict(version=1,classification='unknown',reason='monitor incomplete at exit')
        raw.write_text(json.dumps(r));before=raw.read_bytes();ev.write_text(json.dumps(self.evidence()))
        command=[sys.executable,'-B',str(Path(load.__file__)), '--report',str(raw),'--evidence',str(ev),'--output',str(out)]
        first=subprocess.run(command,capture_output=True,text=True)
        self.assertEqual(first.returncode,0,first.stderr)
        self.assertEqual(raw.read_bytes(),before)
        attached=json.loads(out.read_text());self.assertNotEqual(attached['report_id'],r['report_id'])
        self.assertEqual(attached['workload_parent']['sha256'],reports.digest(r))
        self.assertNotEqual(subprocess.run(command,capture_output=True).returncode,0)
        # Failed reports cannot acquire finalized observation evidence.
        failed = copy.deepcopy(r)
        failed['rows'][0]['exit_code'] = 1
        raw.write_text(json.dumps(failed))
        out.unlink()
        self.assertNotEqual(subprocess.run(command, capture_output=True).returncode, 0)
        self.assertFalse(out.exists())
