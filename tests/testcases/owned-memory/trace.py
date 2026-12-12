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
import struct

# Optional source-only accounting for libc-start fixtures: loader mappings are
# outside the generated program and must never receive the ENOMEM injection.
program_only = "--program-only" in sys.argv[4:]
allocation_sites = "--allocation-sites" in sys.argv[4:]
code_ranges = []
if program_only:
    with open(sys.argv[1], "rb") as executable:
        elf = executable.read()
    assert elf[:6] == b"\x7fELF\x02\x01"
    phoff = struct.unpack_from("<Q", elf, 32)[0]
    phsize, phnum = struct.unpack_from("<HH", elf, 54)
    for index in range(phnum):
        kind, flags, _, address, _, _, size, _ = struct.unpack_from("<IIQQQQQQ", elf, phoff + index * phsize)
        if kind == 1 and flags & 1:
            code_ranges.append((address, address + size))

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
    # Explicit migration observation only. Ordinary ownership tests keep strict
    # rejection of repeated unmaps; globals in the legacy source can alias slots.
    observe_aliases = os.environ.get("NECO_RS_OBSERVE_GLOBAL_ALIASES") == "1"
    released = {}
    repeated_unmaps = 0
    pending = None
    injected = int(sys.argv[2]) if len(sys.argv) > 2 else 0
    expected_live = int(sys.argv[3]) if len(sys.argv) > 3 else 0
    while True:
        trace(24, pid)  # SYSCALL
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert len(live) == expected_live, f"unexpected live allocations on normal exit: {live}"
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
            selected = not program_only or any(start <= regs.rip - 2 < end for start, end in code_ranges)
            pending = (regs.orig_rax if selected else None, regs.rdi, regs.rsi)
            if selected and regs.orig_rax == 9:
                attempts += 1
                if allocation_sites:
                    print(f"allocation-site {attempts} {len(live)} {regs.rsi}", file=sys.stderr)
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
                    if observe_aliases:
                        released.pop(regs.rax, None)
                    allocations += 1
            elif syscall == 11:
                if observe_aliases and address not in live:
                    assert released.get(address) == size, "unmap of unknown memory"
                    repeated_unmaps += 1
                else:
                    assert address in live, "unmap of non-owned/already freed memory"
                    assert live.pop(address) == size, "unmap size mismatch"
                    if observe_aliases:
                        released[address] = size
                assert regs.rax == 0, "munmap failed"
                frees += 1
        entering = not entering
    outcome.update(allocations=allocations, frees=frees, live=len(live), attempts=attempts)
    if observe_aliases:
        outcome.update(repeated_unmaps=repeated_unmaps)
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
