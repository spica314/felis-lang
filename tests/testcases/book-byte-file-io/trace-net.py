"""Explicit ptrace test for std_core::net. No production dependency."""
import ctypes
import os
import signal
import sys

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
class Registers(ctypes.Structure):
    _fields_ = [(n, ctypes.c_ulonglong) for n in
        'r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs'.split()]
def trace(request, pid, address=0, data=0):
    r = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if r == -1:
        raise OSError(ctypes.get_errno(), 'ptrace')
    return r
def deadline(*args):
    raise TimeoutError('net helper exceeded 10 seconds')
signal.signal(signal.SIGALRM, deadline)
signal.alarm(10)
mode = sys.argv[2]
# Each tuple is (syscall, result, expected unsent bytes).
scenarios = {
    'full': [(41, 100, None), (44, 4, b'abcd')],
    'short': [(41, 100, None), (44, 1, b'abcd'), (44, -4, b'bcd'), (44, 2, b'bcd'), (44, 1, b'd')],
    'zero': [(41, 100, None), (44, 1, b'abcd'), (44, 0, b'bcd')],
    'error': [(41, 100, None), (44, 2, b'abcd'), (44, -32, b'cd')],
    'socket': [(41, -24, None)],
    'bind': [(41, 100, None), (49, -98, None)],
    'listen': [(41, 100, None), (49, 0, None), (50, -5, None)],
    'accept': [(41, 100, None), (43, -4, None), (43, 101, None)],
    'accept-error': [(41, 100, None), (43, -4, None), (43, -9, None)],
}
steps = scenarios[mode]
closed = []
live = {}
allocations = frees = index = 0
pid = os.fork()
if pid == 0:
    trace(0, 0)
    os.execv(sys.argv[1], [sys.argv[1]])
try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status)
    trace(0x4200, pid, 0, 1 | 0x100000)
    entering = True
    pending = None
    while True:
        trace(24, pid)
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert os.WEXITSTATUS(status) == 42, status
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            number = regs.orig_rax
            forced = None
            if number in (41, 49, 50, 43, 44):
                assert index < len(steps), (index, number)
                expected, forced, payload = steps[index]
                assert number == expected, (number, expected)
                index += 1
                if number == 44:
                    assert regs.rdi == 100 and regs.rdx == len(payload)
                    assert (regs.r10, regs.r8, regs.r9) == (0x4000, 0, 0)
                    raw = (trace(2, pid, regs.rsi) & ((1 << 64)-1)).to_bytes(8, 'little')
                    assert raw[:len(payload)] == payload, (raw, payload)
                elif number == 41:
                    assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
                elif number == 49:
                    assert regs.rdi == 100 and regs.rdx == 16
                    raw = b''.join((trace(2, pid, regs.rsi+i) & ((1<<64)-1)).to_bytes(8,'little') for i in (0,8))
                    assert raw == bytes([2,0,0x12,0x34,127,0,0,1]) + bytes(8)
                elif number == 50:
                    assert (regs.rdi, regs.rsi) == (100, 7)
                else:
                    assert (regs.rdi, regs.rsi, regs.rdx) == (100,0,0)
            if number == 3:
                closed.append(regs.rdi)
                forced = 0
            pending = (number, regs.rdi, regs.rsi, forced)
            if forced is not None:
                regs.orig_rax = (1<<64)-1
                trace(13, pid, 0, ctypes.byref(regs))
        else:
            number, a, b, forced = pending
            result = ctypes.c_longlong(regs.rax).value
            if forced is not None:
                regs.rax = forced & ((1<<64)-1)
                trace(13, pid, 0, ctypes.byref(regs))
            if number == 9 and result >= 0:
                assert result not in live
                live[result] = b
                allocations += 1
            if number == 11 and result == 0:
                assert live.pop(a) == b
                frees += 1
        entering = not entering
    assert index == len(steps) and not live and allocations == frees
    assert closed == ([100] if mode in ('bind','listen') else [101,100] if mode == 'accept' else [100] if mode.startswith('accept') or mode in ('full','short','zero','error') else []), closed
    print(f'{mode}: exit42, {index} calls, {allocations} allocations/{frees} frees, live0, closes={closed}')
finally:
    try:
        os.kill(pid, signal.SIGKILL)
        os.waitpid(pid, 0)
    except (ProcessLookupError, ChildProcessError):
        pass
