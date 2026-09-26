"""Trace only the fixture child; count actual mmap/munmap pairs and inject ENOMEM.

Linux x86-64 test harness, using only Python's standard library. No compiler
instrumentation, external tracing program, or process-global resource changes.
"""
import ctypes
import json
import os
import resource
import signal
import sys

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
class Registers(ctypes.Structure):
    _fields_ = [(n, ctypes.c_ulonglong) for n in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]

def trace(request, pid, address=0, data=0):
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), "ptrace")
    return result

pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_AS, (128 * 1024 * 1024,) * 2)
    trace(0, 0)  # TRACEME
    os.execv(sys.argv[1], [sys.argv[1]])

try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status), status
    trace(0x4200, pid, 0, 1 | 0x100000)  # TRACESYSGOOD | EXITKILL
    entering = True
    allocations = frees = attempts = 0
    live = {}
    pending = None
    injected = int(sys.argv[2]) if len(sys.argv) > 2 else 0
    while True:
        trace(24, pid)  # SYSCALL
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert not live, f"live allocations on normal exit: {live}"
            outcome = {"exit": os.WEXITSTATUS(status)}
            break
        if os.WIFSIGNALED(status):
            outcome = {"signal": os.WTERMSIG(status)}
            break
        sig = os.WSTOPSIG(status)
        if sig != signal.SIGTRAP | 0x80:
            assert sig == signal.SIGILL, f"unexpected signal: {sig}"
            trace(7, pid, 0, sig)  # deliver the trap
            _, status = os.waitpid(pid, 0)
            assert os.WIFSIGNALED(status), status
            outcome = {"signal": os.WTERMSIG(status)}
            break
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))  # GETREGS
        if entering:
            pending = (regs.orig_rax, regs.rdi, regs.rsi)
            if regs.orig_rax == 9:
                attempts += 1
                if attempts == injected:
                    regs.orig_rax = 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
        else:
            syscall, address, size = pending
            if syscall == 9:
                if attempts == injected:
                    regs.rax = (-12) & 0xffffffffffffffff  # ENOMEM
                    trace(13, pid, 0, ctypes.byref(regs))
                elif regs.rax < 0xfffffffffffff000:
                    assert regs.rax not in live, "overlapping allocation"
                    live[regs.rax] = size
                    allocations += 1
            elif syscall == 11:
                assert address in live, "unmap of non-owned/already freed memory"
                assert live.pop(address) == size, "unmap size mismatch"
                assert regs.rax == 0, "munmap failed"
                frees += 1
        entering = not entering
    outcome.update(allocations=allocations, frees=frees, live=len(live), attempts=attempts)
    print(json.dumps(outcome, sort_keys=True))
finally:
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        os.waitpid(pid, 0)
    except ChildProcessError:
        pass
