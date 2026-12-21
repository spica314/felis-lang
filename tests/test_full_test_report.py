import copy
import unittest

import full_test_report as reports
import full_test_duration as duration


def report(value=250, report_id='r1', cuda=None):
    inventory = [dict(target='package/unit', names=['one', 'audit'], ignored=['audit'])]
    row = dict(round=1, scope='standard', seconds=value, exit_code=0, all_ok=True,
               selection_complete=True, inventory_verified=True, passed=1, failed=0, ignored=1,
               standard_results=[dict(results=[['one', 'ok'], ['audit', 'ignored']],
                                     summary=['ok', '1', '0', '1'])])
    result = dict(report_id=report_id, environment=dict(platform='linux', cpu='CPU', gpu='GPU',
                    rustc='rust', cargo='cargo', profile='test-opt2', overrides={}),
                  boundary_version=2, source_sha256='fixed', cuda_threads=4,
                  inputs_unchanged=True, standard_inventory=inventory,
                  rows=[row], statistics={'standard': {}}, runner_wall_seconds=value+20)
    if cuda is not None:
        target = dict(package='p', target='gpu', target_kind=['lib'], names=['gpu'],
                      results=[['gpu', 'ok']], exit_code=0, selection_complete=True,
                      passed=1, failed=0, ignored=0)
        result['cuda_tests'] = [dict(package='p', target='gpu', target_kind=['lib'], names=['gpu'])]
        result['rows'].append(dict(round=1, scope='cuda', seconds=cuda, exit_code=0,
            all_ok=True, selection_complete=True, passed=1, failed=0, ignored=0,
            target_results=[target]))
        result['runner_wall_seconds'] += cuda
    return result


class ReportContracts(unittest.TestCase):
    def test_rejects_unstable_incomplete_duplicate_or_skipped_inventory(self):
        mutations = [lambda r: r.update(inputs_unchanged=False),
            lambda r: r['rows'][0].update(exit_code=1),
            lambda r: r['rows'][0].update(passed=0),
            lambda r: r['rows'][0].update(passed=True),
            lambda r: r['rows'][0].update(targets=0),
            lambda r: r['rows'][0].update(round=True),
            lambda r: r['rows'][0]['standard_results'][0]['summary'].__setitem__(0, 'FAILED'),
            lambda r: r['rows'].append(copy.deepcopy(r['rows'][0])),
            lambda r: r['rows'][0]['standard_results'][0]['results'].pop(),
            lambda r: r['rows'][0]['standard_results'][0]['results'].append(['one', 'ok']),
            lambda r: r['rows'][0]['standard_results'][0]['results'].__setitem__(0, ['one', 'ignored']),
            lambda r: r['rows'][1]['target_results'][0]['results'].append(['gpu', 'ok']),
            lambda r: r['rows'][1]['target_results'][0].update(ignored=1)]
        for change in mutations:
            r = report(cuda=500)
            change(r)
            with self.assertRaises(ValueError):
                reports.report_values(r)


    def test_cuda_result_inventory_must_match_independent_compiled_inventory(self):
        for mutation in ('missing', 'duplicate', 'other-name', 'other-target'):
            r = report(cuda=500)
            if mutation == 'missing':
                r['cuda_tests'] = []
            elif mutation == 'duplicate':
                r['cuda_tests'].append(copy.deepcopy(r['cuda_tests'][0]))
            elif mutation == 'other-name':
                target = r['rows'][1]['target_results'][0]
                target['names'] = ['other']
                target['results'] = [['other', 'ok']]
            else:
                r['cuda_tests'].append(dict(package='p', target='missing', target_kind=['lib'], names=['other']))
            with self.assertRaises(ValueError):
                reports.report_values(r)


    def test_decimal_total_is_exact(self):
        r = report(0.1, cuda=0.2)
        self.assertEqual(reports.report_values(r)['total'], [0.3])


    def test_total_round_pairing_and_runner_boundary(self):
        r = report(cuda=500)
        self.assertEqual(reports.report_values(r), dict(standard=[250], cuda=[500], total=[750], runner=[770]))
        r2 = copy.deepcopy(r['rows'])
        for row in r2:
            row['round'] = 2
        r['rows'] += r2
        values = reports.report_values(r)
        self.assertEqual(values['total'], [750, 750])
        self.assertNotIn('runner', values)  # Do not divide whole-run overhead.
        legacy = report(cuda=500)
        legacy['rows'][0].pop('inventory_verified')
        self.assertNotIn('standard', reports.report_values(legacy))
        self.assertNotIn('total', reports.report_values(legacy))


    def test_standard_inventory_validates_names_counts_and_ignored(self):
        inventory = report()['standard_inventory']
        log = 'test one ... ok\ntest audit ... ignored, audit only\ntest result: ok. 1 passed; 0 failed; 1 ignored;\n'
        self.assertTrue(duration.standard_results(log, inventory)[0])
        for bad in (log.replace('one', 'other'), log.replace('1 passed', '2 passed'),
                    log.replace('ignored, audit only', 'ok'), log+log):
            self.assertFalse(duration.standard_results(bad, inventory)[0])
        self.assertEqual(duration.listing_groups('one: test\naudit: test\n2 tests, 0 benchmarks\n'), [['one', 'audit']])
        with self.assertRaises(ValueError):
            duration.listing_groups('one: test\none: test\n2 tests, 0 benchmarks\n')
        docs = [dict(target='Doc-tests p', names=['file - f (line 1)'], ignored=[])]
        doc_log = 'test file - f (line 1) - compile fail ... ok\ntest result: ok. 1 passed; 0 failed; 0 ignored;\n'
        self.assertTrue(duration.standard_results(doc_log, docs)[0])
        self.assertFalse(duration.standard_results(doc_log.replace('line 1', 'line 2'), docs)[0])
        self.assertFalse(duration.standard_results(doc_log, [dict(docs[0], target='Running unittests')])[0])


if __name__ == "__main__":
    unittest.main()
