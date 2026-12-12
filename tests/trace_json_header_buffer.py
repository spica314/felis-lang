"""Observe new 512-byte header string buffers under kernel-start (Linux x86-64)."""
import ctypes
import json
import os
import resource
import signal
import sys

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
class Registers(ctypes.Structure):
    _fields_ = [(name, ctypes.c_ulonglong) for name in (
        'r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi '
        'orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs').split()]
def trace(request, pid, address=0, data=0):
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), 'ptrace')
    return result

def deadline(signum, frame):
    raise TimeoutError('header buffer observer exceeded 30 seconds')
signal.signal(signal.SIGALRM, deadline)
signal.alarm(30)
binary, case, fail_at = sys.argv[1:]
case, fail_at = int(case), int(fail_at)
assert case in (0, 1, 2, 3, 4) and fail_at in (0, 1, 2)
pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    trace(0, 0)
    os.execv(binary, [binary] + ['case'] * case)
try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status), status
    trace(0x4200, pid, 0, 1 | 0x100000)
    entering = True
    live = {}
    allocations = frees = buffers = 0
    injected = False
    while True:
        trace(24, pid)
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert fail_at == 0 and os.WEXITSTATUS(status) == 0, status
            assert buffers == 2 and not injected, buffers
            # Both 512-byte buffers are freed, including
            # invalid Unicode/resource-limit results. Only small mappings may remain.
            assert all(size <= 64 for size in live.values()), live
            break
        if os.WIFSIGNALED(status):
            assert injected and os.WTERMSIG(status) == signal.SIGILL, status
            # Fatal array OOM has no cleanup guarantee.
            break
        if os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGILL:
            assert injected, status
            trace(7, pid, 0, signal.SIGILL)
            _, status = os.waitpid(pid, 0)
            assert os.WIFSIGNALED(status) and os.WTERMSIG(status) == signal.SIGILL, status
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            pending = (regs.orig_rax, regs.rdi, regs.rsi)
            inject_this = False
            if regs.orig_rax == 9 and regs.rsi == 512:
                buffers += 1
                if buffers == fail_at:
                    assert not injected
                    regs.orig_rax = 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                    injected = inject_this = True
        else:
            syscall, address, size = pending
            if inject_this:
                regs.rax = (-12) & 0xffffffffffffffff
                trace(13, pid, 0, ctypes.byref(regs))
            elif syscall == 9 and regs.rax < 0xfffffffffffff000:
                assert regs.rax not in live
                live[regs.rax] = size
                allocations += 1
            elif syscall == 11:
                assert live.pop(address) == size and regs.rax == 0
                frees += 1
        entering = not entering
    print(json.dumps(dict(case=case, fail_at=fail_at, buffer_allocations=buffers,
                          allocations=allocations, frees=frees, live=len(live),
                          injected=injected), sort_keys=True))
finally:
    signal.alarm(0)
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        os.waitpid(pid, 0)
    except ChildProcessError:
        pass
