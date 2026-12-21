"""ABI and errno regressions; these mocks do not require ptrace permission."""
import ctypes
import errno
import unittest
from unittest.mock import patch

import ptrace_support as support


class PtraceSupport(unittest.TestCase):
    def test_linux_x86_64_register_layout(self):
        self.assertEqual(ctypes.sizeof(support.Registers), 216)
        for name, offset in [('r15', 0), ('rax', 80), ('orig_rax', 120),
                             ('rip', 128), ('rsp', 152), ('gs', 208)]:
            self.assertEqual(getattr(support.Registers, name).offset, offset)

    def test_all_ones_peek_word_is_data_and_stale_errno_is_cleared(self):
        ctypes.set_errno(errno.EPERM)
        with patch.object(support.LIBC, 'ptrace', return_value=-1):
            self.assertEqual(support.trace(2, 123, 4096), -1)
        self.assertEqual(ctypes.get_errno(), 0)

    def test_permission_error_preserves_errno(self):
        def denied(*args):
            ctypes.set_errno(errno.EPERM)
            return -1
        with patch.object(support.LIBC, 'ptrace', side_effect=denied):
            with self.assertRaises(OSError) as error:
                support.trace(0, 0)
        self.assertEqual(error.exception.errno, errno.EPERM)

    def test_address_and_register_buffer_are_not_truncated(self):
        address = 0x123456789abc
        registers = support.Registers()
        def read(request, pid, pointer, data):
            self.assertEqual((request, pid, pointer.value), (12, 123, address))
            ctypes.cast(data, ctypes.POINTER(support.Registers)).contents.rax = address
            return 0
        with patch.object(support.LIBC, 'ptrace', side_effect=read):
            self.assertEqual(support.trace(12, 123, address, ctypes.byref(registers)), 0)
        self.assertEqual(registers.rax, address)


if __name__ == '__main__':
    unittest.main()
