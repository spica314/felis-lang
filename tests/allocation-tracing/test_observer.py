"""Observer contract tests: corruption must fail, never become a zero count."""
import ctypes
import errno
import unittest
from unittest.mock import patch

import observer
from observer import Accounting, BEGIN, END


class AccountingTests(unittest.TestCase):
    def test_address_reuse_has_distinct_generations(self):
        a = Accounting()
        a.marker(BEGIN)
        a.memory('mmap', 0, 32, 4096, 10)
        a.memory('munmap', 4096, 32, 0, 20)
        a.memory('mmap', 0, 32, 4096, 10)
        a.marker(END)
        a.memory('munmap', 4096, 32, 0, 20)
        result = a.finish()
        self.assertEqual([e['generation'] for e in result['events']], [1, 1, 2, 2])
        self.assertEqual(result['phase_live'][0]['generation'], 2)
        self.assertEqual(result['phase']['munmap_calls'], 1)
        self.assertEqual(result['whole']['munmap_calls'], 2)
        self.assertEqual(result['whole']['requested_bytes'], 64)

    def test_missing_marker(self):
        for markers in ((), (BEGIN,)):
            a = Accounting()
            for marker in markers:
                a.marker(marker)
            with self.assertRaisesRegex(ValueError, 'missing phase marker'):
                a.finish()

    def test_marker_order_and_content(self):
        for markers in ((END,), (BEGIN, BEGIN), (BEGIN, END, END), (b'wrong',)):
            with self.subTest(markers=markers), self.assertRaisesRegex(ValueError, 'marker'):
                a = Accounting()
                for marker in markers:
                    a.marker(marker)

    def test_unknown_double_partial_and_failed_unmap(self):
        for address, size, result in ((99, 32, 0), (4096, 31, 0), (4096, 32, -1)):
            a = Accounting()
            a.memory('mmap', 0, 32, 4096, 10)
            with self.assertRaisesRegex(ValueError, 'munmap'):
                a.memory('munmap', address, size, result, 20)
        a = Accounting()
        a.memory('mmap', 0, 32, 4096, 10)
        a.memory('munmap', 4096, 32, 0, 20)
        with self.assertRaisesRegex(ValueError, 'munmap'):
            a.memory('munmap', 4096, 32, 0, 20)

    def test_overlap_and_live_mapping(self):
        a = Accounting()
        a.marker(BEGIN)
        a.memory('mmap', 0, 32, 4096, 10)
        with self.assertRaisesRegex(ValueError, 'overlapping'):
            a.memory('mmap', 0, 32, 4097, 10)
        a.marker(END)
        with self.assertRaisesRegex(ValueError, 'live mappings'):
            a.finish()

    def test_failed_mapping_is_an_attempt_not_a_success(self):
        a = Accounting()
        a.marker(BEGIN)
        a.memory('mmap', 0, 32, -12, 10)
        a.marker(END)
        s = a.finish()['phase']
        self.assertEqual((s['mmap_calls'], s['successful_mappings'], s['requested_bytes']), (1, 0, 32))

    def test_permission_denial_is_an_error(self):
        def denied(*args):
            ctypes.set_errno(errno.EPERM)
            return -1
        with patch.object(observer.LIBC, 'ptrace', side_effect=denied):
            with self.assertRaises(OSError) as error:
                observer.trace(0, 0)
            self.assertEqual(error.exception.errno, errno.EPERM)


if __name__ == '__main__':
    unittest.main()
