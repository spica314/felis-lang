"""Explicit bounded-reader fault/cleanup observer, adapted from book-byte-file-io.
Linux x86-64, Python standard library only. No production dependency.
Usage: trace-file.py BINARY INPUT LIMIT MODE
MODE: normal, short, eof, open-error, first:ERRNO, later:ERRNO, probe:ERRNO,
      alloc-reader. ERRNO is positive; short/eof change real syscall requests/results.
"""
import ctypes
import json
import os
import resource
import signal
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


import struct
binary, filename, limit_text, mode = sys.argv[1:]
limit = int(limit_text)
data = open(filename, "rb").read()
# Filter loader/libc syscalls by generated executable code ranges.
elf = open(binary, "rb").read()
phoff = struct.unpack_from("<Q", elf, 32)[0]
phsize, phnum = struct.unpack_from("<HH", elf, 54)
ranges = []
for i in range(phnum):
    kind, flags, _, address, _, _, size, _ = struct.unpack_from("<IIQQQQQQ", elf, phoff + i * phsize)
    if kind == 1 and flags & 1:
        ranges.append((address, address + size))

def deadline(signum, frame):
    raise TimeoutError("bounded reader observer exceeded 20 seconds")

signal.signal(signal.SIGALRM, deadline)
signal.alarm(20)
with tempfile.TemporaryFile() as stdout, tempfile.TemporaryFile() as stderr:
    pid = os.fork()
    if pid == 0:
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        os.dup2(stdout.fileno(), 1)
        os.dup2(stderr.fileno(), 2)
        trace(0, 0)
        os.execv(binary, [binary, filename, limit_text])
    try:
        _, status = os.waitpid(pid, 0)
        assert os.WIFSTOPPED(status), status
        trace(0x4200, pid, 0, 1 | 0x100000)
        entering = True
        live, fds = {}, set()
        reader_allocations = 0
        reads = allocations = frees = opens = closes = attempts = consumed = 0
        injected = False
        requests = []
        fatal_signal = None
        while True:
            trace(24, pid)
            _, status = os.waitpid(pid, 0)
            if os.WIFEXITED(status):
                code = os.WEXITSTATUS(status)
                break
            if os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGILL:
                assert mode == "alloc-reader" and injected
                trace(7, pid, 0, signal.SIGILL)
                _, status = os.waitpid(pid, 0)
                assert os.WIFSIGNALED(status) and os.WTERMSIG(status) == signal.SIGILL
                fatal_signal, code = signal.SIGILL, None
                break
            assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
            regs = Registers()
            trace(12, pid, 0, ctypes.byref(regs))
            if entering:
                selected = any(start <= regs.rip - 2 < end for start, end in ranges)
                number = regs.orig_rax if selected else None
                forced = None
                args = (regs.rdi, regs.rsi, regs.rdx)
                if number == 9:
                    attempts += 1
                    if mode == "alloc-reader" and opens == 1 and not injected:
                        reader_allocations += 1
                        if reader_allocations == 1:
                            assert regs.rsi == 16, "open Result shell must precede the reader arrays"
                        elif reader_allocations == 2:
                            forced = -12
                if number == 2:
                    opens += 1
                    if mode == "open-error" and opens == 1:
                        forced = -13
                if number == 0:
                    reads += 1
                    expected_request = min(limit - consumed, 4096) if consumed < limit else 1
                    assert regs.rdx == expected_request, (consumed, regs.rdx, expected_request)
                    requests.append(regs.rdx)
                    target = (mode.startswith("first:") and reads == 1
                              or mode.startswith("later:") and reads == 2
                              or mode.startswith("probe:") and consumed == limit)
                    if target and not injected:
                        forced = -int(mode.split(":")[1])
                    elif mode == "eof" and reads == 2:
                        forced = 0
                    else:
                        # Reduce the actual read request: never fake a short return
                        # after a longer read has advanced the real file offset.
                        if mode == "short" or mode.startswith("later:") or mode == "eof":
                            regs.rdx = min(regs.rdx, 3)
                            trace(13, pid, 0, ctypes.byref(regs))
                if forced is not None:
                    injected = True
                    regs.orig_rax = 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                pending = number, args, forced
            else:
                number, (arg0, arg1, arg2), forced = pending
                result = ctypes.c_longlong(regs.rax).value
                if forced is not None:
                    result = forced
                    regs.rax = result & 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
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
                    assert arg0 in fds and result == 0
                    fds.remove(arg0)
                    closes += 1
                if number == 0 and result > 0:
                    consumed += result
            entering = not entering
        stdout.seek(0)
        stderr.seek(0)
        out, err = stdout.read(), stderr.read()
        if mode == "alloc-reader":
            assert injected and fatal_signal == signal.SIGILL, (mode, code, fatal_signal)
            # Fatal allocation failure has no ordinary cleanup guarantee.
        else:
            expected = 1 if limit < 0 else 4 if len(data) > limit else 0
            expected_data = data if expected == 0 else b""
            if ":" in mode:
                assert injected
                expected, expected_data = int(mode.split(":")[1]), b""
            elif mode == "open-error":
                assert injected
                expected, expected_data = 13, b""
            elif mode == "eof":
                assert injected and consumed == 3
                expected, expected_data = 0, data[:3]
            assert code == expected and out == expected_data and not err, (mode, code, expected, out.hex(), err)
            assert not live and allocations == frees, (live, allocations, frees)
            assert not fds, f"unclosed file descriptors: {fds}"
            assert opens == (1 if limit < 0 else 2), opens
            assert closes == (1 if limit < 0 or mode == "open-error" else 2), closes
            if limit < 0 or mode == "open-error":
                assert reads == 0
        print(json.dumps(dict(mode=mode, exit=code, signal=fatal_signal, reads=reads,
                             request_min=min(requests) if requests else None,
                             request_max=max(requests) if requests else None,
                             opens=opens, closes=closes, allocations=allocations,
                             frees=frees, live=len(live), injected=injected)))
    finally:
        signal.alarm(0)
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
