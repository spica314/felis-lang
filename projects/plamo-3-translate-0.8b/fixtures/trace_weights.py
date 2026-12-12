"""Linux x86-64 syscall checks for the PLaMo 3 Translate 0.8B weight loader.

Force positive short reads and optionally inject EIO after decoded payload data.
Track every mmap/munmap and open/close. Require zero live mappings and files
on success, malformed headers, short/trailing payloads and read/nonfinite errors.
"""
from collections import Counter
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

binary, payload_start, limit, fail_after, expected = sys.argv[1:]
payload_start, limit, fail_after, expected = map(int, (payload_start, limit, fail_after, expected))
pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    memory_limit = int(os.environ.get("PLAMO_TRACE_MEMORY_BYTES", 1024 * 1024 * 1024))
    resource.setrlimit(resource.RLIMIT_AS, (memory_limit,) * 2)
    trace(0, 0)
    os.execv(binary, [binary])

try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status), status
    trace(0x4200, pid, 0, 1 | 0x100000)
    entering = True
    live = {}
    descriptors = set()
    allocations = frees = opens = closes = read_bytes = short_reads = 0
    peak_bytes = live_bytes = 0
    injected = False
    while True:
        trace(24, pid)
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert os.WEXITSTATUS(status) == expected, status
            assert not descriptors, descriptors
            assert opens == closes == 1, (opens, closes)
            assert injected == (fail_after >= 0), injected
            assert not live, live
            if limit > 0:
                assert short_reads > 0
            if injected:
                assert read_bytes-payload_start >= 6
            print(json.dumps(dict(exit=expected, allocations=allocations, frees=frees,
                live_count=len(live), peak_bytes=peak_bytes, opens=opens, closes=closes,
                read_bytes=read_bytes, payload_bytes=max(0, read_bytes-payload_start),
                short_reads=short_reads, injected=injected), sort_keys=True))
            print(json.dumps(sorted(Counter(live.values()).items())))
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            pending = (regs.orig_rax, regs.rdi, regs.rsi, regs.rdx)
            inject_this = False
            if regs.orig_rax == 0:
                assert regs.rdi in descriptors, regs.rdi
                if fail_after >= 0 and read_bytes >= payload_start + fail_after:
                    assert read_bytes > payload_start, "fault must follow actual payload read"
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
            elif syscall == 2 and regs.rax < 0xfffffffffffff000:
                descriptors.add(regs.rax)
                opens += 1
            elif syscall == 3:
                assert address in descriptors and regs.rax == 0
                descriptors.remove(address)
                closes += 1
            elif syscall == 9 and regs.rax < 0xfffffffffffff000:
                assert regs.rax not in live
                live[regs.rax] = size
                live_bytes += size
                peak_bytes = max(peak_bytes, live_bytes)
                allocations += 1
            elif syscall == 11:
                assert live.pop(address) == size
                live_bytes -= size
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
