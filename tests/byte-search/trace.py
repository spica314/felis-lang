"""Linux x86-64 byte-search fault/owner observer; not a runtime dependency.
Reuses the ptrace/syscall and mmap/munmap method in tests/file-stats/trace.py.
Faults target file 2 of 3, checking preserved output and no later file access.
Usage: python3 trace.py BINARY INPUT MODE
"""
import ctypes
import json
import os
import resource
import signal
import struct
import sys
import tempfile

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long


class Registers(ctypes.Structure):
    _fields_ = [(name, ctypes.c_ulonglong) for name in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]


def trace(request, pid, address=0, data=0):
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), "ptrace")
    return result


binary, filename, mode = sys.argv[1:]
data = open(filename, "rb").read()
pattern = b"aba"
rejected = mode in ("invalid-limit", "invalid-number", "empty-pattern", "long-pattern", "empty-path", "no-args")
limit = len(data)
args = [binary, pattern.decode(), str(limit), filename, filename, filename]
if mode == "invalid-limit": args[2] = "-1"
if mode == "invalid-number": args[2] = "2147483648"
if mode == "empty-pattern": args[1] = ""
if mode == "long-pattern": args[1] = "a" * 257
if mode == "empty-path": args[-1] = ""
if mode == "no-args": args = [binary]
if mode == "missing-path": args[-2] += ".missing"
if mode in ("limit", "limit-close-error"):
    args[2] = str(len(data) - 1)
elf = open(binary, "rb").read()
phoff = struct.unpack_from("<Q", elf, 32)[0]
phsize, phnum = struct.unpack_from("<HH", elf, 54)
ranges = []
for i in range(phnum):
    kind, flags, _, address, _, _, size, _ = struct.unpack_from("<IIQQQQQQ", elf, phoff + i * phsize)
    if kind == 1 and flags & 1:
        ranges.append((address, address + size))


def record(ordinal, content):
    matches = sum(content[i:i + len(pattern)] == pattern for i in range(len(content)))
    return (json.dumps(dict(file=ordinal, matches=matches), separators=(",", ":")) + "\n").encode()


def deadline(signum, frame):
    raise TimeoutError("byte search observer exceeded 30 seconds")


signal.signal(signal.SIGALRM, deadline)
signal.alarm(30)
with tempfile.TemporaryFile() as stdout, tempfile.TemporaryFile() as stderr:
    pid = os.fork()
    if pid == 0:
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        os.dup2(stdout.fileno(), 1)
        os.dup2(stderr.fileno(), 2)
        trace(0, 0)
        os.execv(binary, args)
    try:
        _, status = os.waitpid(pid, 0)
        assert os.WIFSTOPPED(status), status
        trace(0x4200, pid, 0, 1 | 0x100000)
        entering = True
        live, fds = {}, set()
        reads = writes = allocations = frees = opens = closes = consumed = 0
        file_reads = file_writes = 0
        injected = False
        while True:
            trace(24, pid)
            _, status = os.waitpid(pid, 0)
            if os.WIFEXITED(status):
                code = os.WEXITSTATUS(status)
                break
            assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
            regs = Registers()
            trace(12, pid, 0, ctypes.byref(regs))
            if entering:
                selected = any(start <= regs.rip - 2 < end for start, end in ranges)
                number = regs.orig_rax if selected else None
                call_args = (regs.rdi, regs.rsi, regs.rdx)
                forced = None
                if number == 2:
                    opens += 1
                    consumed = file_reads = file_writes = 0
                    if mode == "open-error" and opens == 2:
                        forced = -13
                if number == 0:
                    assert regs.rdi in fds
                    reads += 1
                    file_reads += 1
                    maximum = int(args[2])
                    expected_request = min(maximum - consumed, 4096) if consumed < maximum else 1
                    assert regs.rdx == expected_request, (consumed, regs.rdx, expected_request)
                    if opens == 2 and not injected and (
                        mode in ("read-error", "read-eintr", "read-again", "read-close-error")
                        or mode == "read-probe" and consumed == maximum
                        or mode == "read-later" and file_reads == 2):
                        forced = -4 if mode == "read-eintr" else -11 if mode == "read-again" else -5
                    elif opens == 2 and mode == "read-eof" and file_reads == 2:
                        forced = 0
                    elif mode == "short" or opens == 2 and mode in ("read-later", "read-eof"):
                        regs.rdx = min(regs.rdx, 2)
                        trace(13, pid, 0, ctypes.byref(regs))
                if number == 1 and regs.rdi == 1:
                    writes += 1
                    file_writes += 1
                    if opens == 2 and not injected and (
                        mode in ("write-error", "write-zero", "write-eintr", "write-again")
                        or mode in ("write-later", "write-zero-later") and file_writes == 2):
                        forced = -4 if mode == "write-eintr" else -11 if mode == "write-again" else 0 if "zero" in mode else -5
                    elif mode == "short" or opens == 2 and mode in ("write-later", "write-zero-later"):
                        regs.rdx = min(regs.rdx, 3)
                        trace(13, pid, 0, ctypes.byref(regs))
                if forced is not None:
                    injected = True
                    regs.orig_rax = 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                pending = number, call_args, forced
            else:
                number, (arg0, arg1, arg2), forced = pending
                result = ctypes.c_longlong(regs.rax).value
                if number == 9 and result >= 0:
                    assert result not in live
                    live[result] = arg1
                    allocations += 1
                if number == 11:
                    assert result == 0 and live.pop(arg0) == arg1
                    frees += 1
                if number == 2 and result >= 0:
                    assert result not in fds
                    fds.add(result)
                if number == 3:
                    assert arg0 in fds and result == 0, (arg0, fds, result)
                    fds.remove(arg0)
                    closes += 1
                    if (opens == 2 and mode in ("close-error", "close-eintr", "read-close-error")) or mode == "limit-close-error":
                        # Real close releases fd; inject reported errno afterwards.
                        forced = -4 if mode == "close-eintr" else -5
                        injected = True
                if forced is not None:
                    regs.rax = forced & 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                    result = forced
                if number == 0 and result > 0:
                    consumed += result
            entering = not entering
        stdout.seek(0)
        stderr.seek(0)
        out, err = stdout.read(), stderr.read()
        assert not live and allocations == frees, (live, allocations, frees)
        assert not fds, fds
        expected_code = 0
        expected_out = b"".join(record(i, data[:2] if mode == "read-eof" and i == 2 else data) for i in range(1, 4))
        expected_opens = expected_closes = 3
        if rejected:
            expected_code, expected_out, expected_opens, expected_closes = 64, b"", 0, 0
        elif mode in ("limit", "limit-close-error"):
            expected_code, expected_out, expected_opens, expected_closes = 4, b"", 1, 1
        elif mode in ("open-error", "missing-path"):
            expected_code, expected_out, expected_opens, expected_closes = 1, record(1, data), 2, 1
        elif mode.startswith("read-") and mode != "read-eof":
            expected_code, expected_out, expected_opens, expected_closes = 2, record(1, data), 2, 2
        elif mode in ("close-error", "close-eintr"):
            expected_code, expected_out, expected_opens, expected_closes = 5, record(1, data), 2, 2
        elif mode in ("write-error", "write-zero", "write-again", "write-later", "write-zero-later"):
            expected_code, expected_opens, expected_closes = 3, 2, 2
            expected_out = record(1, data) + (record(2, data)[:3] if "later" in mode else b"")
        if not rejected and mode not in ("normal", "short", "missing-path", "limit"):
            assert injected, mode
        assert (opens, closes) == (expected_opens, expected_closes), (opens, closes, expected_opens, expected_closes)
        assert (code, out, err) == (expected_code, expected_out, b""), (mode, code, expected_code, out, expected_out, err)
        print(json.dumps(dict(mode=mode, exit=code, reads=reads, writes=writes, opens=opens,
                             closes=closes, allocations=allocations, frees=frees, live=len(live), injected=injected)))
    finally:
        signal.alarm(0)
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
