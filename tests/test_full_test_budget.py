import copy
from datetime import datetime, timedelta, timezone
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

import full_test_budget as budget
import full_test_duration as duration

NOW = datetime(2026, 10, 20, tzinfo=timezone.utc)


def state():
    return dict(version=1, tasks={}, epochs={}, reports={})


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


class BudgetContracts(unittest.TestCase):
    def test_exact_formula_and_strict_boundary(self):
        self.assertEqual(budget.limits(250, 250), dict(A=250, R=250, B=310, recent=280, cumulative=298))
        self.assertEqual(budget.ceil_scale(0.1, ['1.10', '5']), 6)
        s = state()
        budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        result = budget.review(s, [report(280, 'c'), report(280, 'd')], NOW)
        self.assertEqual(result['results']['standard']['status'], 'accepted')
        self.assertEqual(result['results']['standard']['previous']['recent'], 280)

    def test_cumulative_increase_cannot_lift_fixed_cap(self):
        s = state()
        budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        for n in range(5):
            budget.review(s, [report(270, f'grow{n}')], NOW)
        result = budget.review(s, [report(300, 'c'), report(301, 'd')], NOW)
        row = result['results']['standard']
        self.assertEqual(row['status'], 'confirmed')
        self.assertEqual(row['current']['A'], 250)
        self.assertEqual(row['current']['R'], 270)
        self.assertLessEqual(row['current']['B'], 335)
        self.assertTrue(row['exceeded']['cumulative'][0])

    def test_provisional_baseline_and_improvement(self):
        s = state()
        first = budget.review(s, [report()], NOW)
        self.assertTrue(first['results']['standard']['provisional'])
        second = budget.review(s, [report(240, 'r2')], NOW)
        self.assertFalse(second['results']['standard']['provisional'])
        self.assertEqual(second['results']['standard']['current']['A'], 245)
        for n in range(4):
            last = budget.review(s, [report(100, f'fast{n}')], NOW)
        self.assertLess(last['results']['standard']['current']['B'], 310)
        self.assertEqual(last['results']['standard']['current']['A'], 245)

    def test_changed_inputs_preserve_provisional_baseline_and_save_evidence(self):
        s = state()
        first = budget.review(s, [report()], NOW)
        epoch = s['epochs'][first['epoch']]
        baseline = copy.deepcopy(epoch['series'])
        changed = report(900, 'changed')
        changed['source_sha256'] = 'new source'
        result = budget.review(s, [changed], NOW + timedelta(days=1))
        self.assertEqual(result['results']['standard']['status'], 'incomparable')
        self.assertEqual(epoch['series'], baseline)
        self.assertEqual(s['reports']['changed']['report'], changed)
        self.assertEqual(len(s['epochs']), 1)
        self.assertEqual(budget.review(s, [changed], NOW)['status'], 'unchanged')
        final = budget.review(s, [report(240, 'same-input')], NOW)
        self.assertEqual(final['results']['standard']['status'], 'initialized')
        self.assertEqual(final['results']['standard']['current']['A'], 245)

    def test_candidate_confirmation_reuses_existing_report(self):
        s = state()
        budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        one = report(400, 'c')
        candidate = budget.review(s, [one], NOW)
        self.assertEqual(candidate['results']['standard']['status'], 'candidate')
        result = budget.review(s, [one, report(390, 'd')], NOW)
        self.assertEqual(result['results']['standard']['status'], 'confirmed')
        self.assertEqual(result['results']['standard']['current']['R'], 250)

    def test_confirmation_handles_other_accepted_series_without_double_window_update(self):
        s = state()
        budget.review(s, [report(report_id='a', cuda=500), report(report_id='b', cuda=500)], NOW)
        one = report(400, 'c', cuda=500)
        first = budget.review(s, [one], NOW)
        self.assertEqual(first['results']['standard']['status'], 'candidate')
        self.assertEqual(first['results']['cuda']['status'], 'accepted')
        final = budget.review(s, [one, report(390, 'd', cuda=490)], NOW)
        self.assertEqual(final['results']['standard']['status'], 'confirmed')
        self.assertEqual(final['results']['cuda']['representative'], 495)
        epoch = s['epochs'][final['epoch']]
        self.assertEqual(epoch['series']['cuda']['window'], [500, 495])
        self.assertEqual(epoch['series']['cuda']['R'], 497.5)
        self.assertEqual(epoch['records'][-2]['superseded_by'], ['c', 'd'])
        before = copy.deepcopy(s)
        self.assertEqual(budget.review(s, [one, report(390, 'd', cuda=490)], NOW)['status'], 'unchanged')
        self.assertEqual(s, before)

    def test_two_step_variation_reviews_keep_three_review_streak(self):
        s = state()
        budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        for n in range(3):
            first = report(400, f'high{n}')
            budget.review(s, [first], NOW)
            final = budget.review(s, [first, report(240, f'low{n}')], NOW)
        self.assertEqual(final['results']['standard']['status'], 'variation')
        self.assertTrue(final['results']['standard']['draft_required'])
        self.assertEqual(final['results']['standard']['current']['R'], 250)

    def test_provisional_baseline_finishes_with_second_sample_even_if_higher(self):
        s = state()
        first = budget.review(s, [report(report_id='a')], NOW)
        self.assertEqual(first['results']['standard']['current']['A'], 250)
        final = budget.review(s, [report(400, 'b')], NOW)
        self.assertEqual(final['results']['standard']['status'], 'initialized')
        self.assertEqual(final['results']['standard']['current']['A'], 325)
        self.assertFalse(final['results']['standard']['provisional'])

    def test_three_variations_require_environment_draft_without_window_update(self):
        s = state()
        budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        for n in range(3):
            result = budget.review(s, [report(400, f'high{n}'), report(240, f'low{n}')], NOW)
        row = result['results']['standard']
        self.assertEqual(row['status'], 'variation')
        self.assertTrue(row['draft_required'])
        self.assertEqual(row['current']['R'], 250)

    def test_duplicate_reports_ids_corruption_and_partial_scope(self):
        s = state()
        r = report()
        result = budget.review(s, [r], NOW)
        self.assertEqual(result['missing_series'], ['cuda', 'total', 'runner'])
        before = copy.deepcopy(s)
        self.assertEqual(budget.review(s, [r], NOW)['status'], 'unchanged')
        self.assertEqual(s, before)
        with self.assertRaises(ValueError):
            budget.review(s, [report(300)], NOW)
        due = budget.due_series(s, result['epoch'], NOW)
        self.assertFalse(due['standard'])
        self.assertTrue(due['cuda'])
        self.assertTrue(due['total'])
        for n in range(10):
            budget.record_task(s, str(n), NOW)
            budget.record_task(s, str(n), NOW)
        self.assertEqual(len(s['tasks']), 10)
        self.assertTrue(budget.due_series(s, result['epoch'], NOW)['standard'])
        self.assertTrue(budget.due_series(before, result['epoch'], NOW + timedelta(days=1))['standard'])
        with self.assertRaises(ValueError):
            budget.validate_state(s, NOW - timedelta(seconds=1))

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
                budget.report_values(r)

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
                budget.report_values(r)

    def test_decimal_total_and_median_do_not_round_integer_limits_up(self):
        r = report(0.1, cuda=0.2)
        self.assertEqual(budget.report_values(r)['total'], [0.3])
        self.assertEqual(budget.median([0.1, 0.2]), 0.15)
        self.assertEqual(budget.limits(250, 250)['B'], 310)

    def test_total_round_pairing_and_runner_boundary(self):
        r = report(cuda=500)
        self.assertEqual(budget.report_values(r), dict(standard=[250], cuda=[500], total=[750], runner=[770]))
        r2 = copy.deepcopy(r['rows'])
        for row in r2:
            row['round'] = 2
        r['rows'] += r2
        values = budget.report_values(r)
        self.assertEqual(values['total'], [750, 750])
        self.assertNotIn('runner', values)  # Do not divide whole-run overhead.
        legacy = report(cuda=500)
        legacy['rows'][0].pop('inventory_verified')
        self.assertNotIn('standard', budget.report_values(legacy))
        self.assertNotIn('total', budget.report_values(legacy))

    def test_new_environment_preserves_old_findings_and_requires_reason(self):
        s = state()
        first = budget.review(s, [report(report_id='a'), report(report_id='b')], NOW)
        budget.review(s, [report(400, 'c'), report(401, 'd')], NOW)
        r = report(report_id='e')
        r['environment']['cpu'] = 'new CPU'
        with self.assertRaises(ValueError):
            budget.review(s, [r], NOW)
        budget.review(s, [r], NOW, 'hardware replaced; old environment unavailable')
        self.assertEqual(len(s['epochs']), 2)
        self.assertEqual(s['epochs'][first['epoch']]['series']['standard']['finding']['status'], 'confirmed')

    def test_atomic_concurrent_task_writers_and_bad_state(self):
        with tempfile.TemporaryDirectory() as temporary:
            path = Path(temporary)/'state.json'
            processes = [subprocess.Popen([sys.executable, '-B', budget.__file__, '--state', str(path),
                          '--now', NOW.isoformat(), 'record-task', '--id', str(n)],
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE) for n in range(8)]
            for process in processes:
                out, err = process.communicate(timeout=10)
                self.assertEqual(process.returncode, 0, err)
            self.assertEqual(len(budget.load(path)['tasks']), 8)
            before = path.read_bytes()
            with self.assertRaises(RuntimeError):
                with budget.transaction(path, NOW) as value:
                    value['tasks']['bad'] = NOW.isoformat()
                    raise RuntimeError('interrupted before commit')
            self.assertEqual(path.read_bytes(), before)
            path.write_text('{bad')
            with self.assertRaises(ValueError):
                with budget.transaction(path, NOW):
                    pass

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


if __name__ == '__main__':
    unittest.main()
