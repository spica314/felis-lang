"""Linux x86-64 bounded stdin short-read/EIO and allocation accounting checks."""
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

binary, input_path, limit, fail_after, expected = sys.argv[1:]
limit, fail_after, expected = map(int, (limit, fail_after, expected))
pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_AS, (1024 * 1024 * 1024,) * 2)
    os.dup2(os.open(input_path, os.O_RDONLY), 0)
    trace(0, 0)
    os.execv(binary, [binary])

try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status), status
    trace(0x4200, pid, 0, 1 | 0x100000)
    entering = True
    live = {}
    allocations = frees = read_bytes = short_reads = 0
    injected = False
    while True:
        trace(24, pid)
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert os.WEXITSTATUS(status) == expected, status
            assert not live, live
            assert allocations == frees
            if fail_after < 0:
                assert read_bytes == min(os.path.getsize(input_path), 10001), read_bytes
            else:
                assert read_bytes == fail_after, read_bytes
            assert injected == (fail_after >= 0)
            if limit > 0 and fail_after != 0:
                assert short_reads > 0
            print(json.dumps(dict(exit=expected, allocations=allocations, frees=frees,
                read_bytes=read_bytes, short_reads=short_reads, injected=injected), sort_keys=True), file=sys.stderr)
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            pending = (regs.orig_rax, regs.rdi, regs.rsi, regs.rdx)
            inject_this = False
            if regs.orig_rax == 0:
                assert regs.rdi == 0, regs.rdi
                assert regs.rdx == min(4096, max(1, 10000 - read_bytes)), regs.rdx
                if fail_after >= 0 and read_bytes >= fail_after:
                    assert fail_after == 0 or read_bytes > 0, "fault must follow actual read"
                    assert not injected
                    regs.orig_rax = 0xffffffffffffffff
                    injected = inject_this = True
                elif limit > 0:
                    regs.rdx = min(regs.rdx, limit)
                trace(13, pid, 0, ctypes.byref(regs))
        else:
            syscall, address, size, request = pending
            if syscall == 0:
                if inject_this:
                    regs.rax = (-5) & 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                elif regs.rax < 0xfffffffffffff000:
                    read_bytes += regs.rax
                    if 0 < regs.rax < request:
                        short_reads += 1
            elif syscall == 3:
                raise AssertionError("stdin/stdout descriptors must retain their lifetime")
            elif syscall == 9 and regs.rax < 0xfffffffffffff000:
                assert regs.rax not in live
                live[regs.rax] = size
                allocations += 1
            elif syscall == 11:
                assert live.pop(address) == size
                assert regs.rax == 0
                frees += 1
        entering = not entering
finally:
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        os.waitpid(pid, 0)
    except ChildProcessError:
        pass
