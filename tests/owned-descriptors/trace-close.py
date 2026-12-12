"""Observe one real socket owner and its one close, including allocator activity."""
import ctypes
import os
import signal
import sys

inject_error = sys.argv[2:] == ["--error"]
libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
class Registers(ctypes.Structure):
    _fields_ = [(n, ctypes.c_ulonglong) for n in
        'r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs'.split()]
def trace(request, pid, address=0, data=0):
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), 'ptrace')
    return result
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
