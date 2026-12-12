"""File-stats/standard-write fault and cleanup checks (Linux x86-64).
Adapted from tests/testcases/bounded-file-read/trace-file.py and book-byte-file-io/trace-io.py.
Usage: trace.py BINARY INPUT LIMIT MODE [helper]
Runs only an explicitly traced child; Python is not a production dependency.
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


binary, filename, limit_text, mode, *extra = sys.argv[1:]
helper = extra == ["helper"]
assert not extra or helper
modes = ("normal", "short", "open-error", "read-error", "read-eintr", "read-later",
         "read-eof", "close-error", "read-close-error", "write-error", "write-zero",
         "write-eintr", "write-later", "write-zero-later", "write-again",
         "read-again", "read-probe", "close-eintr", "invalid-negative", "invalid-large", "empty", "invalid-limit", "invalid-number",
         "empty-path", "missing-path", "no-args", "extra-arg")
assert mode in modes
limit = int(limit_text)
data = open(filename, "rb").read()
elf = open(binary, "rb").read()
phoff = struct.unpack_from("<Q", elf, 32)[0]
phsize, phnum = struct.unpack_from("<HH", elf, 54)
ranges = []
for i in range(phnum):
    kind, flags, _, address, _, _, size, _ = struct.unpack_from("<IIQQQQQQ", elf, phoff + i * phsize)
    if kind == 1 and flags & 1:
        ranges.append((address, address + size))


def deadline(signum, frame):
    raise TimeoutError("file stats observer exceeded 30 seconds")


signal.signal(signal.SIGALRM, deadline)
signal.alarm(30)
with tempfile.TemporaryFile() as stdout, tempfile.TemporaryFile() as stderr:
    pid = os.fork()
    if pid == 0:
        resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
        os.dup2(stdout.fileno(), 1)
        os.dup2(stderr.fileno(), 2)
        trace(0, 0)
        args = [binary, filename, limit_text]
        if mode == "invalid-limit": args[-1] = "-1"
        if mode == "invalid-number": args[-1] = "bad"
        if mode == "empty-path": args[1] = ""
        if mode == "missing-path": args[1] += ".missing"
        if mode == "no-args": args = [binary]
        if mode == "extra-arg": args.append("extra")
        if helper:
            variant = {"normal": 3, "short": 3, "write-error": 4, "write-zero": 5,
                       "write-later": 6, "write-zero-later": 7, "write-eintr": 8,
                       "write-again": 9, "invalid-negative": 0, "invalid-large": 1, "empty": 2}[mode]
            args = [binary, str(variant)]
        os.execv(binary, args)
    try:
        _, status = os.waitpid(pid, 0)
        assert os.WIFSTOPPED(status), status
        trace(0x4200, pid, 0, 1 | 0x100000)
        entering = True
        live, fds = {}, set()
        reads = writes = allocations = frees = opens = closes = consumed = 0
        injected = False
        expected_request = None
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
                args = (regs.rdi, regs.rsi, regs.rdx)
                forced = None
                if number == 2:
                    opens += 1
                    if mode == "open-error":
                        forced = -13
                if number == 0:
                    reads += 1
                    expected_request = min(limit - consumed, 4096) if consumed < limit else 1
                    assert regs.rdx == expected_request, (consumed, regs.rdx, expected_request)
                    if not injected and (mode in ("read-error", "read-eintr", "read-again", "read-close-error")
                                         or mode == "read-probe" and consumed == limit
                                         or mode == "read-later" and reads == 2):
                        forced = -4 if mode == "read-eintr" else -11 if mode == "read-again" else -5
                    elif mode == "read-eof" and reads == 2:
                        forced = 0
                    elif mode in ("short", "read-later", "read-eof"):
                        regs.rdx = min(regs.rdx, 3)
                        trace(13, pid, 0, ctypes.byref(regs))
                if number == 1 and regs.rdi == 1:
                    writes += 1
                    if not injected and (mode in ("write-error", "write-zero", "write-eintr", "write-again")
                                         or mode in ("write-later", "write-zero-later") and writes == 2):
                        forced = -4 if mode == "write-eintr" else -11 if mode == "write-again" else 0 if "zero" in mode else -5
                    elif mode in ("short", "write-later", "write-zero-later"):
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
                    if mode in ("close-error", "close-eintr", "read-close-error"):
                        # Execute the real close, then report an error: Linux may release
                        # the descriptor despite failure. A retry must be detected.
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
        rejected = mode in ("invalid-limit", "invalid-number", "empty-path", "no-args", "extra-arg")
        assert not fds and closes == (0 if helper or rejected or mode in ("open-error", "missing-path") else 1), (fds, closes)
        assert opens == (0 if helper or rejected else 1), opens
        if helper and mode in ("invalid-negative", "invalid-large", "empty"):
            assert reads == writes == 0, (reads, writes)
        expected_data = data[:3] if mode == "read-eof" else data
        expected_code = 0 if len(expected_data) <= limit else 4
        expected_out = (json.dumps({"bytes": len(expected_data), "lines": expected_data.count(b"\n")},
                                   separators=(",", ":")) + "\n").encode() if expected_code == 0 else b""
        if rejected:
            expected_code, expected_out = 64, b""
        elif mode in ("open-error", "missing-path"):
            expected_code, expected_out = 1, b""
        elif mode.startswith("read-") and mode != "read-eof":
            expected_code, expected_out = 2, b""
        elif mode in ("close-error", "close-eintr"):
            expected_code, expected_out = 5, b""
        if helper:
            expected_code, expected_out = 0, b"" if mode in ("invalid-negative", "invalid-large", "empty") else b"abcdef"
        if mode in ("write-error", "write-zero", "write-later", "write-zero-later", "write-again"):
            expected_code = 0 if helper else 3
            expected_out = expected_out[:3] if "later" in mode else b""
        if not rejected and mode not in ("normal", "short", "invalid-negative", "invalid-large", "empty", "missing-path"):
            assert injected, mode
        assert code == expected_code and out == expected_out and not err, (mode, code, expected_code, out, expected_out, err)
        print(json.dumps(dict(mode=mode, helper=helper, exit=code, bytes_read=consumed,
                             reads=reads, writes=writes, opens=opens, closes=closes,
                             allocations=allocations, frees=frees, live=len(live), injected=injected)))
    finally:
        signal.alarm(0)
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
