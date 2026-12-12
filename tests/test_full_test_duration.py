import hashlib
import os
import json
import time
import signal
from contextlib import ExitStack
from unittest.mock import patch
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path

import full_test_duration as duration


class MeasurementContracts(unittest.TestCase):
    def run_measurement(self, directory, *, scope='standard', repeat=1,
                        run=None, readers=None, inventory=None, preparation=None):
        """Exercise main/report cleanup without Cargo, GPU probes or real sampling."""
        def measured(root, output, number, current, *args):
            log = output / f'{number}-{current}.log'
            log.write_text('test one ... ok\ntest result: ok. 1 passed; 0 failed; 0 ignored;\n')
            return dict(scope=current, round=number, seconds=1.0, exit_code=0,
                        all_ok=True, selection_complete=True, log=str(log))
        defaults = dict(fingerprint='source')
        with ExitStack() as stack:
            stack.enter_context(patch.object(sys, 'argv', [duration.__file__, '--scope', scope,
                '--repeat', str(repeat), '--output-dir', str(directory)]))
            for name, value in defaults.items():
                kwargs = (readers or {}).get(name, dict(return_value=value))
                stack.enter_context(patch.object(duration, name, **kwargs))
            stack.enter_context(patch.object(duration, 'cuda_inventory',
                **(preparation or dict(return_value=([], 0)))))
            stack.enter_context(patch.object(duration, 'standard_inventory',
                **(inventory or dict(return_value=[dict(target='p/test', names=['one'], ignored=[])]))))
            stack.enter_context(patch.object(duration, 'run_scope', side_effect=run or measured))
            sampler = stack.enter_context(patch.object(duration, 'sample_resources'))
            stack.enter_context(patch.object(duration, 'gpu_identity', return_value=None))
            stack.enter_context(patch.object(duration.subprocess, 'check_output', return_value='version'))
            stack.enter_context(patch('builtins.print'))
            result = duration.main()
        return result, json.loads((directory / 'report.json').read_text()), sampler

    def test_failed_scope_checks_all_inputs_and_keeps_failure_without_statistics(self):
        for changed in (None, 'fingerprint'):
            with self.subTest(changed=changed), tempfile.TemporaryDirectory() as temporary:
                output = Path(temporary)
                def failed(root, directory, number, scope, *args):
                    return dict(scope=scope, round=number, seconds=1, exit_code=7,
                                all_ok=False, selection_complete=True)
                readers = {} if changed is None else {changed: dict(side_effect=['before', 'after'])}
                result, report, sampler = self.run_measurement(output, scope='cuda', run=failed, readers=readers)
                self.assertEqual(result, 1)
                self.assertEqual(report['rows'][0]['exit_code'], 7)
                self.assertEqual(report['inputs_unchanged'], changed is None)
                self.assertEqual([c['input'] for c in report['input_checks']],
                                 ['source'])
                self.assertEqual(len(report['scopes_started']), 1)
                self.assertNotIn('statistics', report)
                sampler.assert_called_once()
                self.assertTrue(sampler.call_args.args[1].is_set())

    def test_check_error_does_not_mask_scope_failure(self):
        with tempfile.TemporaryDirectory() as temporary:
            def failed(*args):
                return dict(scope='cuda', round=1, seconds=1, exit_code=9,
                            all_ok=False, selection_complete=False)
            result, report, _ = self.run_measurement(Path(temporary), scope='cuda', run=failed,
                readers={'fingerprint': dict(side_effect=['before', OSError('unreadable')])})
            self.assertEqual(result, 1)
            self.assertEqual(report['rows'][0]['exit_code'], 9)
            self.assertIsNone(report['inputs_unchanged'])
            self.assertEqual([c['status'] for c in report['input_checks']],
                             ['unavailable'])
            self.assertIn('unreadable', report['input_checks'][0]['error'])

    def test_successful_tests_with_changed_or_unavailable_inputs_fail(self):
        for after, expected in [('changed', False), (OSError('gone'), None),
                                (KeyboardInterrupt('hash interrupted'), None)]:
            with self.subTest(after=after), tempfile.TemporaryDirectory() as temporary:
                result, report, _ = self.run_measurement(Path(temporary),
                    readers={'fingerprint': dict(side_effect=['before', after])})
                self.assertEqual(result, 1)
                self.assertIs(report['inputs_unchanged'], expected)
                self.assertTrue(report['rows'][0]['all_ok'])

    def test_preparation_failure_records_unavailable_without_postcheck_success(self):
        with tempfile.TemporaryDirectory() as temporary:
            output = Path(temporary)
            with self.assertRaisesRegex(OSError, 'initial failure'):
                self.run_measurement(output, scope='cuda',
                    readers={'fingerprint': dict(side_effect=OSError('initial failure'))})
            report = json.loads((output/'report.json').read_text())
            self.assertIsNone(report['inputs_unchanged'])
            self.assertFalse(report['scopes_started'])
            self.assertEqual([c['status'] for c in report['input_checks']], ['unavailable'])
            self.assertIn('initial failure', report['measurement_error'])

    def test_scope_or_inventory_exception_preserves_exception_and_checks_inputs(self):
        for where in ('scope', 'inventory'):
            for error in (ValueError('broken'), KeyboardInterrupt('SIGINT'), KeyboardInterrupt('SIGTERM')):
                with self.subTest(where=where, error=error), tempfile.TemporaryDirectory() as temporary:
                    output = Path(temporary)
                    def interrupted(*args):
                        raise error
                    kwargs = dict(run=interrupted) if where == 'scope' else dict(inventory=dict(side_effect=error))
                    with self.assertRaises(type(error)) as raised:
                        self.run_measurement(output, **kwargs)
                    self.assertIs(raised.exception, error)
                    report = json.loads((output/'report.json').read_text())
                    self.assertTrue(report['inputs_unchanged'])
                    self.assertEqual(report['input_checks'][0]['status'], 'unchanged')
                    self.assertEqual(len(report['rows']), int(where == 'inventory'))
                    self.assertIn(str(error), report['measurement_error'])

    def test_all_scopes_repeat_success_keeps_statistics_and_checks_each_round(self):
        with tempfile.TemporaryDirectory() as temporary:
            result, report, sampler = self.run_measurement(Path(temporary), scope='all', repeat=2)
            self.assertEqual(result, 0)
            self.assertTrue(report['inputs_unchanged'])
            self.assertEqual(report['statistics']['total']['values'], [2.0, 2.0])
            self.assertEqual([(c['input'], c['round']) for c in report['input_checks']],
                [('source', 1), ('source', 2)])
            self.assertEqual(len(report['rows']), 4)
            self.assertEqual(report['boundary_version'], 4)
            self.assertTrue(sampler.call_args.args[1].is_set())

    def test_lean_build_outputs_excluded_but_sources_packages_and_toolchain_are_inputs(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            lean = root/'verification/lean'
            lean.mkdir(parents=True)
            for name in ('Main.lean', 'lean-toolchain', 'lakefile.toml', 'lake-manifest.json',
                         '.lake/packages/dependency/Library.lean',
                         '.lake/packages/dependency/data.json'):
                path = lean/name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b'input')
                before = duration.fingerprint(root)
                path.write_bytes(b'other')
                self.assertNotEqual(duration.fingerprint(root), before, name)
            before = duration.fingerprint(root)
            for name in ('.lake/build/ir/Main.c', '.lake/build/lib/Main.ilean.json',
                         '.lake/packages/dependency/.lake/build/ir/Library.c'):
                path = lean/name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b'generated')
            self.assertEqual(duration.fingerprint(root), before)

    def test_failed_first_scope_does_not_start_later_scopes_or_rounds(self):
        with tempfile.TemporaryDirectory() as temporary:
            def failed(root, output, number, scope, *args):
                log = output/'failed.log'
                log.write_text('test one ... FAILED\ntest result: FAILED. 0 passed; 1 failed; 0 ignored;\n')
                return dict(scope=scope, round=number, seconds=1, exit_code=7,
                            all_ok=False, selection_complete=True, log=str(log))
            result, report, _ = self.run_measurement(Path(temporary), scope='all', repeat=2, run=failed)
            self.assertEqual(result, 1)
            self.assertEqual(report['scopes_started'], [dict(round=1, scope='standard')])
            self.assertEqual(len(report['rows']), 1)
            self.assertTrue(report['inputs_unchanged'])
            self.assertEqual(len(report['input_checks']), 1)

    def test_preparation_interrupt_does_not_claim_unperformed_checks(self):
        for error in (OSError('build failed'), KeyboardInterrupt('SIGINT'), KeyboardInterrupt('SIGTERM')):
            with self.subTest(error=error), tempfile.TemporaryDirectory() as temporary:
                output = Path(temporary)
                with self.assertRaises(type(error)):
                    self.run_measurement(output, scope='cuda', preparation=dict(side_effect=error))
                report = json.loads((output/'report.json').read_text())
                self.assertIsNone(report['inputs_unchanged'])
                self.assertFalse(report['scopes_started'])
                self.assertEqual([c['status'] for c in report['input_checks']], ['unavailable'])
                self.assertEqual(report['source_sha256'], 'source')

    def test_cleanup_read_failure_preserves_original_scope_exception(self):
        with tempfile.TemporaryDirectory() as temporary:
            output = Path(temporary)
            error = KeyboardInterrupt('original interruption')
            def interrupted(*args):
                raise error
            with self.assertRaises(KeyboardInterrupt) as raised:
                self.run_measurement(output, scope='cuda', run=interrupted,
                    readers={'fingerprint': dict(side_effect=['before', OSError('gone')])})
            self.assertIs(raised.exception, error)
            report = json.loads((output/'report.json').read_text())
            self.assertIsNone(report['inputs_unchanged'])
            self.assertIn('original interruption', report['measurement_error'])
            self.assertEqual([c['status'] for c in report['input_checks']],
                             ['unavailable'])

    def test_real_failed_or_interrupted_scope_finalizes_report_and_sampler(self):
        for mode in ('failed', 'changed', 'SIGINT', 'SIGTERM'):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as temporary:
                base = Path(temporary)
                source = base/'source'
                source.mkdir()
                (source/'input.fe').write_text('before')
                output = base/'output'
                # Keep real process ownership, sampler Thread and file hashing;
                # replace only external Cargo/tool/device discovery.
                driver = textwrap.dedent(f"""
                    import sys, signal, time, os
                    from pathlib import Path
                    from unittest.mock import patch
                    sys.path.insert(0, {str(Path(duration.__file__).parent)!r})
                    import full_test_duration as d
                    source, output = Path({str(source)!r}), Path({str(output)!r})
                    original_fingerprint = d.fingerprint
                    mode = {mode!r}
                    def sampler(path, stop):
                        stop.wait(10)
                        (output/'sampler-stopped').write_text(str(stop.is_set()))
                    def scope(root, directory, number, scope, *args):
                        body = 'import os,time; print(os.getpid(), flush=True); '
                        if mode.startswith('SIG'):
                            body += 'time.sleep(60)'
                        else:
                            body += 'print("test one ... FAILED"); print("test result: FAILED. 0 passed; 1 failed; 0 ignored;"); raise SystemExit(7)'
                        code = d.run_child([sys.executable, '-B', '-c', body], source,
                            os.environ.copy(), output/'child.log', output/'child.err')
                        if mode == 'changed':
                            (source/'input.fe').write_text('changed')
                        return dict(scope=scope, round=number, seconds=1, exit_code=code,
                            all_ok=False, selection_complete=True, log=str(output/'child.log'))
                    signal.signal(signal.SIGTERM, d.interrupted)
                    sys.argv = ['runner', '--scope', 'standard', '--output-dir', str(output)]
                    with patch.object(d, 'fingerprint', side_effect=lambda root: original_fingerprint(source)), \
                         patch.object(d, 'run_scope', side_effect=scope), \
                         patch.object(d, 'sample_resources', side_effect=sampler), \
                         patch.object(d, 'standard_inventory', return_value=[dict(target='p/t', names=['one'], ignored=[])]), \
                         patch.object(d, 'gpu_identity', return_value=None), \
                         patch.object(d.subprocess, 'check_output', return_value='version'):
                        sys.exit(d.main())
                    """)
                parent = subprocess.Popen([sys.executable, '-B', '-c', driver],
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE)
                try:
                    if mode.startswith('SIG'):
                        deadline = time.monotonic() + 10
                        while not (output/'child.log').exists() or not (output/'child.log').read_text().strip():
                            if parent.poll() is not None or time.monotonic() > deadline:
                                self.fail(f'child not ready: {parent.communicate(timeout=10)}')
                            time.sleep(0.01)
                        child_pid = int((output/'child.log').read_text().strip())
                        parent.send_signal(getattr(signal, mode))
                    stdout, stderr = parent.communicate(timeout=15)
                    self.assertNotEqual(parent.returncode, 0, (stdout, stderr))
                    self.assertTrue((output/'report.json').exists(), stderr)
                    report = json.loads((output/'report.json').read_text())
                    self.assertIs(report['inputs_unchanged'], mode != 'changed')
                    self.assertEqual((output/'sampler-stopped').read_text(), 'True')
                    if mode.startswith('SIG'):
                        self.assertIn('KeyboardInterrupt', report['measurement_error'])
                        with self.assertRaises(ProcessLookupError):
                            os.kill(child_pid, 0)
                    else:
                        self.assertEqual(parent.returncode, 1)
                        self.assertEqual(report['rows'][0]['exit_code'], 7)
                        self.assertTrue(report['rows'][0]['inventory_verified'])
                finally:
                    if parent.poll() is None:
                        parent.send_signal(signal.SIGTERM)
                    parent.communicate(timeout=10)

    def test_rejects_more_than_two_repetitions_before_measurement(self):
        result = subprocess.run([sys.executable, '-B', duration.__file__, '--repeat', '3'],
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 2)
        self.assertIn('invalid choice', result.stderr)
        self.assertEqual(duration.BUDGET, {})  # Measurement alone has no implicit policy.

    def test_positive_cuda_threads_and_invalid_cli_values(self):
        for value in ('1', '2', '4', '8'):
            self.assertEqual(duration.positive_int(value), int(value))
        for value in ('0', '-1', 'no', '1.5'):
            result = subprocess.run([sys.executable, '-B', duration.__file__,
                                     '--cuda-threads', value], capture_output=True, text=True)
            self.assertEqual(result.returncode, 2)

    def test_exact_target_results_failures_and_log_separation(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            targets = []
            for index, body in enumerate((
                    "print('test same::gpu ... ok'); print('test result: ok. 1 passed; 0 failed; 0 ignored;')",
                    "print('test same::gpu ... FAILED'); print('test result: FAILED. 0 passed; 1 failed; 0 ignored;'); sys.exit(1)",
                    "os.kill(os.getpid(), signal.SIGTERM)",
                    "print('test result: ok. 1 passed; 0 failed; 0 ignored;')",
                    "print('test same::gpu ... ok'); print('test same::gpu ... ok'); print('test result: ok. 2 passed; 0 failed; 0 ignored;')",
                    "print('test same::gpu ... ignored'); print('test result: ok. 0 passed; 0 failed; 1 ignored;')")):
                child = root / f'child-{index}'
                child.write_text(f'#!{sys.executable}\nimport sys, os, signal\n' + body + '\n')
                child.chmod(0o755)
                targets.append(dict(package=f'package-{index}', target='target',
                                    executable=str(child), names=['same::gpu']))
            targets.append(dict(package='missing', target='target',
                                executable=str(root / 'missing'), names=['same::gpu']))
            rows = duration.run_cuda(root, root, 1, targets, 4, os.environ.copy())
            self.assertEqual(len(rows), 7)  # Failures do not short-circuit other targets.
            self.assertTrue(rows[0]['selection_complete'])
            self.assertEqual(rows[0]['completion_events'][0]['name'], 'same::gpu')
            self.assertTrue(rows[1]['selection_complete'])
            self.assertFalse(rows[1]['all_ok'])
            self.assertEqual(rows[2]['exit_code'], -signal.SIGTERM)
            self.assertGreaterEqual(rows[4]['last_test_tail_seconds'], 0)
            for before, after in zip(rows, rows[1:]):
                self.assertLessEqual(before['finished_at'], after['started_at'])
            for row in rows[2:]:
                self.assertFalse(row['selection_complete'])
            self.assertIsNotNone(rows[-1]['error'])
            self.assertEqual(len({row['stdout'] for row in rows}), 7)
            for row in rows:
                self.assertIn('--test-threads=4', row['command'])
                self.assertEqual(row['command'].count('same::gpu'), 1)
                self.assertNotEqual(row['stdout'], row['stderr'])

    def test_rejects_result_lines_inconsistent_with_binary_summary(self):
        logs = [
            'test gpu ... FAILED\ntest result: ok. 1 passed; 0 failed; 0 ignored;\n',
            'test gpu ... ok\ntest result: FAILED. 0 passed; 1 failed; 0 ignored;\n',
            'test gpu ... ok\ntest result: ok. 0 passed; 0 failed; 0 ignored;\n',
            'test gpu ... ok\ntest result: ok. 1 passed; 0 failed; 1 ignored;\n',
            'test gpu ... ok\ntest result: ok. 1 passed; 0 failed; 0 ignored;\n'
            'test result: ok. 0 passed; 0 failed; 0 ignored;\n',
        ]
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            target = dict(package='p', target='t', executable='/fake', names=['gpu'])
            for log in logs:
                def run(command, cwd, env, stdout, stderr, callback):
                    stdout.write_text(log)
                    stderr.write_text('')
                    return 0
                with patch.object(duration, 'run_child', run):
                    rows = duration.run_cuda(root, root, 1, [target], 4, os.environ.copy())
                self.assertFalse(rows[0]['selection_complete'])

    def test_complete_failed_scope_still_fails_without_claiming_missing_tests(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            child = root/'child'
            child.write_text(f'#!{sys.executable}\n'
                'print("test gpu ... FAILED")\n'
                'print("test result: FAILED. 0 passed; 1 failed; 0 ignored;")\n'
                'raise SystemExit(1)\n')
            child.chmod(0o755)
            target = dict(package='p', target='t', executable=str(child), names=['gpu'])
            with patch('builtins.print'):
                row = duration.run_scope(root, root, 1, 'cuda', [target], 4)
            self.assertTrue(row['selection_complete'])
            self.assertFalse(row['all_ok'])
            self.assertNotEqual(row['exit_code'], 0)

    def test_interruption_kills_and_reaps_owned_process_group(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            def interrupt(line):
                raise KeyboardInterrupt()
            with patch.object(duration.os, 'killpg', wraps=os.killpg) as kill:
                with self.assertRaises(KeyboardInterrupt):
                    duration.run_child([sys.executable, '-c',
                        'import time; print("ready", flush=True); time.sleep(60)'],
                        root, os.environ.copy(), root/'out', root/'err', interrupt)
            self.assertEqual(kill.call_count, 1)
            self.assertEqual(kill.call_args.args[1], signal.SIGKILL)

    def test_sigterm_interrupts_and_reaps_active_child(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            code = (f'import sys, signal; sys.path.insert(0, {str(Path(duration.__file__).parent)!r}); '
                    'import full_test_duration as d; from pathlib import Path; import os; '
                    'signal.signal(signal.SIGTERM, d.interrupted); '
                    f'd.run_child([sys.executable, "-c", '
                    '\'import os,time; print(os.getpid(),flush=True); time.sleep(60)\'], '
                    f'Path({temporary!r}), os.environ.copy(), Path({str(root/"out")!r}), '
                    f'Path({str(root/"err")!r}))')
            parent = subprocess.Popen([sys.executable, '-B', '-c', code],
                                      stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            try:
                deadline = time.monotonic() + 10
                while not (root/'out').exists() or not (root/'out').read_text().strip():
                    if parent.poll() is not None or time.monotonic() > deadline:
                        self.fail('child did not become ready')
                    time.sleep(0.01)
                child_pid = int((root/'out').read_text())
                parent.send_signal(signal.SIGTERM)
                parent.communicate(timeout=10)
                self.assertNotEqual(parent.returncode, 0)
                with self.assertRaises(ProcessLookupError):
                    os.kill(child_pid, 0)
            finally:
                if parent.poll() is None:
                    parent.send_signal(signal.SIGTERM)
                parent.communicate(timeout=10)

    def test_inventory_uses_package_target_artifacts_and_keeps_duplicate_names(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root/'neco-rs').mkdir()
            (root/'neco-rs/tests.rs').write_text(
                '#[ignore = "requires GPU"]\nfn gpu() {}\n' * 2)
            artifacts = [dict(reason='compiler-artifact', executable=f'/{i}/actual',
                              package_id=f'package-{i}', target=dict(name='same', kind=['lib']),
                              profile=dict(test=True)) for i in range(2)]
            def run(command, cwd, env, stdout, stderr):
                text = ('\n'.join(json.dumps(a) for a in reversed(artifacts)) if command[0] == 'cargo'
                        else 'module::gpu: test\nmodule::audit: test\n')
                stdout.write_text(text)
                stderr.write_text('')
                return 0
            with patch.object(duration, 'run_child', run):
                targets, _ = duration.cuda_inventory(root, root)
                self.assertEqual([t['package'] for t in targets], ['package-0', 'package-1'])
                self.assertEqual([t['executable'] for t in targets], ['/0/actual', '/1/actual'])
                self.assertEqual([t['names'] for t in targets], [['module::gpu']] * 2)
                artifacts.pop()
                with self.assertRaises(ValueError):
                    duration.cuda_inventory(root, root)

    def test_shared_required_reason_matches_real_source_and_compiled_target_identity(self):
        root = Path(duration.__file__).resolve().parents[1]
        functions = duration.cuda_functions(root)
        name = 'shared_cuda_multiwarp_blocks_partial_tiles'
        self.assertEqual(functions.count(name), 1)
        shared_source = (root/'neco-rs/neco-rs/tests/ptx_shared.rs').read_text()
        shared_names = [function for _, function in duration.IGNORE.findall(shared_source)]
        self.assertEqual(shared_names, [name])
        with tempfile.TemporaryDirectory() as temporary:
            output = Path(temporary)
            artifact = dict(reason='compiler-artifact', executable='/built/ptx_shared',
                package_id='path+file:///source/neco-rs#0.1.0',
                target=dict(name='ptx_shared', kind=['test']), profile=dict(test=True))
            listing = (name + ': test\npublic_multiphase_partial_tile_examples_compile: test\n'
                       'shared_typed_loaded_launch_keeps_static_bytes_and_multiwarp_abi: test\n')
            def run(command, cwd, env, stdout, stderr):
                stdout.write_text(json.dumps(artifact) if command[0] == 'cargo' else listing)
                stderr.write_text('')
                return 0
            with patch.object(duration, 'run_child', run), \
                 patch.object(duration, 'cuda_functions', return_value=shared_names):
                targets, _ = duration.cuda_inventory(root, output)
                self.assertEqual(targets, [dict(package=artifact['package_id'],
                    target='ptx_shared', target_kind=['test'], executable='/built/ptx_shared',
                    names=[name])])
                listing = 'public_multiphase_partial_tile_examples_compile: test\n'
                with self.assertRaisesRegex(ValueError, 'compiled package/target inventory'):
                    duration.cuda_inventory(root, output)

    def test_source_fingerprint_tracks_official_ucd_text_inputs(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            data = root/'std/std_unicode/data/16.0.0'
            data.mkdir(parents=True)
            for name in ('UnicodeData.txt', 'PropList.txt', 'CaseFolding.txt'):
                (data/name).write_bytes(b'official input')
            before = duration.fingerprint(root)
            for name in ('UnicodeData.txt', 'PropList.txt', 'CaseFolding.txt'):
                (data/name).write_bytes(b'changed input')
                self.assertNotEqual(duration.fingerprint(root), before, name)
                (data/name).write_bytes(b'official input')
            local = root/'.local'
            local.mkdir()
            (local/'UnicodeData.txt').write_bytes(b'local output')
            self.assertEqual(duration.fingerprint(root), before)

    def test_default_dispatch_uses_verified_configuration(self):
        with tempfile.TemporaryDirectory() as directory:
            row = dict(scope='standard', round=1, seconds=1.0, exit_code=0,
                       all_ok=True, selection_complete=True, log=str(Path(directory)/'standard.log'))
            def run_fake(*args):
                (Path(directory)/'standard.log').write_text('')
                return row
            with patch.object(sys, 'argv', [duration.__file__, '--scope', 'standard',
                                           '--output-dir', directory]), \
                    patch.object(duration, 'fingerprint', return_value='fixed-input'), \
                    patch.object(duration, 'standard_inventory', return_value=[]), \
                    patch.object(duration, 'sample_resources'), \
                    patch.object(duration.platform, 'platform', return_value='unit-test'), \
                    patch.object(duration.subprocess, 'check_output', return_value='tool-version'), \
                    patch.object(duration, 'run_scope', side_effect=run_fake) as run, \
                    patch('builtins.print'):
                self.assertEqual(duration.main(), 0)
            self.assertEqual(run.call_args.args[5], 4)

    def test_inventory_follows_measured_cargo_and_snapshot_mismatch_is_not_finalized(self):
        import full_test_budget as budget
        with tempfile.TemporaryDirectory() as temporary:
            base = Path(temporary)
            snapshot = base/'snapshot.json'
            snapshot.write_text(json.dumps(dict(version=1, policy=budget.policy(),
                epoch='other', condition={}, budgets={'standard': 10, 'total': 17})))
            output = base/'output'
            events = []
            def measured(*args):
                events.append('cargo')
                log = output/'standard.log'
                log.write_text('test one ... ok\ntest result: ok. 1 passed; 0 failed; 0 ignored;\n')
                return dict(scope='standard', round=1, seconds=1.0, exit_code=0,
                    all_ok=True, selection_complete=True, log=str(log))
            def inventory(*args):
                events.append('list')
                return [dict(target='p/test', names=['one'], ignored=[])]
            with patch.object(sys, 'argv', [duration.__file__, '--scope', 'standard',
                    '--output-dir', str(output), '--budget-snapshot', str(snapshot)]), \
                    patch.object(duration, 'fingerprint', return_value='fixed'), \
                    patch.object(duration, 'standard_inventory', side_effect=inventory), \
                    patch.object(duration, 'run_scope', side_effect=measured), \
                    patch.object(duration, 'sample_resources'), \
                    patch.object(duration, 'gpu_identity', return_value=None), \
                    patch.object(duration.subprocess, 'check_output', return_value='version'), \
                    patch('builtins.print'):
                with self.assertRaisesRegex(ValueError, 'snapshot conditions differ'):
                    duration.main()
            self.assertEqual(events, ['cargo', 'list'])
            report = json.loads((output/'report.json').read_text())
            # Input evidence remains valid even when timing policy rejects a report.
            self.assertIs(report['inputs_unchanged'], True)
            self.assertTrue(report['rows'][0]['inventory_verified'])
            self.assertEqual(report['budget_snapshot']['budgets']['total'], 17)
            # A workload-only mismatch defers timing, retaining functional success.
            legacy_condition = budget.condition(report)
            legacy_condition.pop('workload')
            snapshot.write_text(json.dumps(dict(version=1, policy=budget.policy(),
                epoch='legacy', condition=legacy_condition, budgets={'standard': 10})))
            output = base/'load-output'
            with patch.object(sys, 'argv', [duration.__file__, '--scope', 'standard',
                    '--output-dir', str(output), '--budget-snapshot', str(snapshot)]), \
                    patch.object(duration, 'fingerprint', return_value='fixed'), \
                    patch.object(duration, 'standard_inventory', side_effect=inventory), \
                    patch.object(duration, 'run_scope', side_effect=measured), \
                    patch.object(duration, 'sample_resources'), \
                    patch.object(duration, 'gpu_identity', return_value=None), \
                    patch.object(duration.subprocess, 'check_output', return_value='version'), \
                    patch('builtins.print'):
                self.assertEqual(duration.main(), 0)
            report = json.loads((output/'report.json').read_text())
            self.assertIs(report['inputs_unchanged'], True)
            self.assertIsNone(report['statistics']['standard']['within_budget'])
            self.assertTrue(report['budget_comparison'].startswith('deferred'))
            duration.BUDGET = {}

    def test_parallel_fingerprint_preserves_canonical_bytes_and_symlink_targets(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / 'nested').mkdir()
            (root / 'nested/z.fe').write_bytes(b'last\x00')
            (root / 'a.rs').write_bytes(b'first')
            (root / 'copy.rs').write_bytes(b'first')
            (root / 'link.fe').symlink_to('a.rs')
            # Directory symlinks are not traversed by os.walk.
            (root / 'alias').symlink_to('nested', target_is_directory=True)
            expected = hashlib.sha256()
            for name, target, data in [
                    (b'a.rs', b'', b'first'), (b'copy.rs', b'', b'first'),
                    (b'link.fe', b'a.rs', b'first'), (b'nested/z.fe', b'', b'last\x00')]:
                for value in (name, target, data):
                    expected.update(len(value).to_bytes(8, 'little'))
                    expected.update(value)
            for workers in (1, 8):
                self.assertEqual(duration.fingerprint(root, workers), expected.hexdigest())
            (root / 'link.fe').unlink()
            (root / 'link.fe').symlink_to('copy.rs')
            self.assertNotEqual(duration.fingerprint(root), expected.hexdigest())
            (root / 'copy.rs').unlink()
            for workers in (1, 8):
                with self.assertRaises(FileNotFoundError):
                    duration.fingerprint(root, workers)

    def test_selects_only_compiled_gpu_inventory_with_qualified_names(self):
        listing = 'module::gpu: test\nmodule::gpu_audit: test\nother::plain: test\n'
        self.assertEqual(duration.select_cuda(['gpu'], listing), ['module::gpu'])
        # Missing or duplicated compiled tests must not turn into an empty success.
        for listing in ('other::plain: test\n', 'a::gpu: test\nb::gpu: test\n'):
            with self.assertRaises(ValueError):
                duration.select_cuda(['gpu'], listing)

    def test_classifies_ignore_reasons_and_keeps_checkpoint_tests(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / 'neco-rs').mkdir()
            (root / 'neco-rs/tests.rs').write_text('''
#[ignore = "requires CUDA device"]
fn device() {}
#[ignore = "requires pinned checkpoint, CUDA and libcuda.so.1"]
#[cfg(target_os = "linux")]
fn checkpoint() {}
#[ignore = "explicit CUDA GPU allocation and libcuda.so.1 required"]
fn shared() {}
#[ignore = "compile-only CUDA audit"]
fn audit() {}
#[ignore = "requires CPU resources"]
fn cpu() {}
#[ignore = "unrequired CUDA audit"]
fn substring() {}
''')
            self.assertEqual(duration.cuda_functions(root), ['device', 'checkpoint', 'shared'])

    def test_reports_failed_and_missing_results_without_success(self):
        success = 'test result: ok. 3 passed; 0 failed; 2 ignored;'
        failure = 'test result: FAILED. 1 passed; 1 failed; 0 ignored;'
        summary = duration.summarize(success + '\n' + failure)
        self.assertEqual(summary['passed'], 4)
        self.assertEqual(summary['failed'], 1)
        self.assertFalse(summary['all_ok'])
        self.assertFalse(duration.summarize('compiler failed before tests')['all_ok'])

    def test_fingerprint_tracks_source_manifest_dependencies_and_reference_changes(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name in ['source.fe', 'neco-package.json', 'dependency.fe', 'reference.json',
                         'compiler.rs', 'Cargo.toml', 'observer.c', 'tokenizer.bin']:
                path = root / name
                path.write_bytes(b'original')
                before = duration.fingerprint(root)
                path.write_bytes(b'changed!')  # Same size; no mtime-based reuse.
                self.assertNotEqual(duration.fingerprint(root), before, name)
                path.unlink()
                self.assertNotEqual(duration.fingerprint(root), before, name)
            before = duration.fingerprint(root)
            for name in ['target/output.bin', '.neco/output.bin', '.local/checkpoint.bin',
                         '__pycache__/generated.py']:
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b'local artifact')
            self.assertEqual(duration.fingerprint(root), before)


if __name__ == '__main__':
    unittest.main()
