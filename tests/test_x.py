"""Exercise x from outside the checkout and preserve child exit statuses."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


class QuickCommand(unittest.TestCase):
    def run_quick(self, *args, fail=''):
        with tempfile.TemporaryDirectory(prefix='felis-quick-') as temporary:
            directory = Path(temporary)
            log = directory / 'commands'
            for name in ('cargo', 'python3'):
                command = directory / name
                command.write_text('''#!/bin/sh
printf '%s|%s|%s\\n' "$PWD" "${0##*/}" "$*" >> "$QUICK_LOG"
if [ "${0##*/} $1" = "$FAIL_QUICK_COMMAND" ]; then exit 37; fi
''')
                command.chmod(0o755)
            env = dict(os.environ, PATH=f'{directory}:/usr/bin:/bin',
                       QUICK_LOG=str(log), FAIL_QUICK_COMMAND=fail)
            result = subprocess.run([str(ROOT / 'x'), 'test', 'quick', *args],
                                    cwd=directory, env=env, capture_output=True, timeout=10)
            return result, log.read_text().splitlines() if log.exists() else []

    def test_selection_uses_repository_cwd_and_finishes_with_wrapper_checks(self):
        result, lines = self.run_quick()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(len(lines), 9)
        self.assertTrue(all(line.startswith(str(ROOT) + '|') for line in lines))
        self.assertIn('|python3|-B tests/check_book.py', lines[0])
        self.assertIn('|cargo|check --offline --locked --workspace --all-targets', lines[1])
        self.assertTrue(lines[-1].endswith('-p test_x.py'))

    def test_failure_stops_later_checks_and_preserves_exit_code(self):
        for fail, expected_count in [('python3 -B', 1), ('cargo check', 2), ('cargo test', 3)]:
            with self.subTest(fail=fail):
                result, lines = self.run_quick(fail=fail)
                self.assertEqual(result.returncode, 37)
                self.assertEqual(len(lines), expected_count)

    def test_filters_are_rejected_before_checks(self):
        result, lines = self.run_quick('--', '--exact', 'anything')
        self.assertEqual(result.returncode, 2)
        self.assertEqual(lines, [])


class PlamoCommand(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix='felis-plamo-')
        self.addCleanup(temp.cleanup)
        self.directory = Path(temp.name)
        self.root = self.directory / 'test checkout'
        project = Path('projects/plamo-3-translate-0.8b')
        runner = project / 'tools/podman-run.sh'
        (self.root / runner.parent).mkdir(parents=True)
        shutil.copy(ROOT / runner, self.root / runner)
        shutil.copy(ROOT / 'x', self.root)
        self.x = self.directory / 'x'
        self.x.symlink_to(self.root / 'x')
        self.local = self.root / project / '.local'
        self.log = self.directory / 'log'
        for name in ('make', 'podman'):
            command = self.directory / name
            command.write_text("""#!/bin/sh
printf '%s\\n' "$PWD" "${0##*/}" "$@" > "$LOG"
exit 37
""")
            command.chmod(0o755)

    def invoke(self, *args):
        env = dict(os.environ, PATH=f'{self.directory}:/usr/bin:/bin', LOG=str(self.log))
        return subprocess.run([self.x, 'plamo', *args], cwd=self.directory, env=env,
                              capture_output=True, timeout=10)

    def test_build_needs_no_model(self):
        self.assertEqual(self.invoke('build').returncode, 37)
        self.assertEqual(self.log.read_text().splitlines(),
                         [str(self.root), 'make', 'plamo-3-translate-0.8b'])

    def test_run(self):
        self.local.mkdir()
        cache = self.directory / 'shared cache'
        cache.mkdir()
        weights = cache / 'model.safetensors'
        weights.touch()
        (self.local / weights.name).symlink_to(weights)
        tokenizer = self.local / 'tokenizer.jsonl'
        tokenizer.touch()
        for args, address, device, image, target, source in [
            ([], '127.0.0.1:8080', '0', 'localhost/plamo-openai:dev', 'en', '-'),
            (['--from', 'en', '--gpu', '1', '--port', '8081', '--to', 'ja',
              '--image', 'localhost/test:v1', '--host', '0.0.0.0'],
             '0.0.0.0:8081', '1', 'localhost/test:v1', 'ja', 'en'),
        ]:
            with self.subTest(args=args):
                result = self.invoke('run', *args)
                self.assertEqual(result.returncode, 37, result.stderr)
                self.assertEqual(self.log.read_text().splitlines(), [
                    str(self.root), 'podman', 'run', '--rm', '--init', '-p', address + ':8080',
                    '--device', 'nvidia.com/gpu=' + device,
                    '--userns=keep-id:uid=65532,gid=65532', '--read-only',
                    '--tmpfs', '/tmp:rw,nosuid,nodev,mode=1777',
                    '-v', f'{weights}:/model/model.safetensors:ro',
                    '-v', f'{tokenizer}:/model/tokenizer.jsonl:ro',
                    image, target, source, '8080',
                ])

    def test_missing_model_and_invalid_arguments_do_not_launch(self):
        for args in [(), ('build', 'extra'), ('run', '--to'), ('run', '--image', '-it'),
                     ('run', '--port', '0'), ('run', '--port', '65536'), ('run', '--gpu', '-1'),
                     ('run', '--host', '1.2.3.256'), ('run', '--unknown')]:
            with self.subTest(args=args):
                self.assertEqual(self.invoke(*args).returncode, 2)
        self.assertEqual(self.invoke('run', '--help').returncode, 0)
        result = self.invoke('run')
        self.assertEqual(result.returncode, 1)
        self.assertIn(b'model.safetensors', result.stderr)
        self.local.mkdir()
        (self.local / 'model.safetensors').touch()
        (self.local / 'tokenizer.jsonl').symlink_to(self.directory / 'absent')
        self.assertIn(b'tokenizer.jsonl', self.invoke('run').stderr)
        self.assertFalse(self.log.exists())


if __name__ == '__main__':
    unittest.main()
