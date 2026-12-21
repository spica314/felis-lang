"""Observe one real socket owner and its one close, including allocator activity."""

from pathlib import Path as _Path
import sys as _sys
_sys.path.insert(0, str(_Path(__file__).resolve().parents[1]))
from ptrace_support import Registers, trace
import ctypes
import os
import signal
import sys

inject_error = sys.argv[2:] == ["--error"]
pid = os.fork()
if pid == 0:
    trace(0, 0)
    os.execv(sys.argv[1], [sys.argv[1]])
try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status)
    trace(0x4200, pid, 0, 1 | 0x100000)
    entering = True
    descriptor = None
    sockets = closes = 0
    pending = None
    while True:
        trace(24, pid)
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert os.WEXITSTATUS(status) == 37
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            pending = (regs.orig_rax, regs.rdi)
            if regs.orig_rax == 41:
                sockets += 1
                assert sockets == 1 and descriptor is None
                assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
            if regs.orig_rax == 3 and descriptor is not None:
                assert regs.rdi == descriptor
                closes += 1
                assert closes == 1
        else:
            number, argument = pending
            result = ctypes.c_longlong(regs.rax).value
            if number == 41:
                assert result >= 0
                descriptor = result
            if number == 3 and descriptor is not None:
                assert argument == descriptor and result == 0
                if inject_error:
                    # Actually close the OS descriptor, then report Linux -EIO.
                    # A source retry would be detected as a second close.
                    regs.rax = (-5) & ((1 << 64) - 1)
                    trace(13, pid, 0, ctypes.byref(regs))
        entering = not entering
    assert sockets == closes == 1 and descriptor is not None
    print('one socket owner, one close, exit37')
finally:
    try:
        os.kill(pid, signal.SIGKILL)
        os.waitpid(pid, 0)
    except (ProcessLookupError, ChildProcessError):
        pass
