"""Small correctness/failure-contract tests; no performance assertions."""
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import run as bench


class ReferenceChecks(unittest.TestCase):
    def test_known_checksums_and_zero_boundaries(self):
        self.assertEqual(bench.packet(0, 1000, 100000), bytes.fromhex('0000000003e80186a0'))
        for case in bench.LIMITS:
            self.assertEqual(bench.oracle(case, 0, 1000, 100000), 0)
            self.assertEqual(bench.oracle(case, bench.LIMITS[case], 1000, 0), 0)
        self.assertEqual(bench.oracle('scalar', 10, 0, 1), 4)
        self.assertEqual(bench.oracle('scalar', 1, 2, 1), 1)
        self.assertEqual(bench.oracle('matrix', 2, 0, 1), 66)
        self.assertEqual(bench.oracle('matrix', 1, 1, 2), 5)
        self.assertEqual(bench.oracle('matrix', 1, 1000, 1), 196)

    def test_child_failure_wrong_output_and_diagnostics_are_fatal(self):
        for code, expected in [('raise SystemExit(2)', b''),
                               ('print("wrong")', b'expected'),
                               ('import sys;sys.stderr.write("warning")', b'')]:
            with self.subTest(code=code), self.assertRaises(RuntimeError):
                bench.checked([sys.executable, '-c', code], b'', expected)
        self.assertGreaterEqual(bench.checked([sys.executable, '-c', 'pass'], b'', b''), 0)

    def test_timeout_and_missing_command_do_not_become_success(self):
        with self.assertRaises(subprocess.TimeoutExpired):
            bench.checked([sys.executable, '-c', 'import time; time.sleep(1)'], b'', b'', .02)
        with self.assertRaises(FileNotFoundError):
            bench.execute(['/no/such/cpu-benchmark-tool'])

    def test_non_elf_is_rejected(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory)/'bad'
            path.write_bytes(b'not executable')
            with self.assertRaises(RuntimeError):
                bench.executable_load_bytes(path)


if __name__ == '__main__':
    unittest.main()
