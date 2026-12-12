"""Targeted Linux x86-64 IO faults; trace only this fixture child.

Usage: python3 trace-io.py BINARY INPUT MODE
Modes: short, zero-write, write-error, read-error, send:RESULT, tcp:SYSCALL:RESULT.
The send mode checks MSG_NOSIGNAL and injects one raw result. No production dependency.
"""
import ctypes
import json
import os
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

mode = sys.argv[3]
send_result = int(mode.split(":")[1]) if mode.startswith("send:") else None
tcp = tuple(map(int, mode.split(":")[1:])) if mode.startswith("tcp:") else None
assert tcp is not None or send_result is not None or mode in ("short", "zero-write", "write-error", "read-error")
if tcp is not None:
    def deadline(signum, frame):
        raise TimeoutError("TCP fault child exceeded 10 seconds")
    signal.signal(signal.SIGALRM, deadline)
    signal.alarm(10)
with tempfile.TemporaryFile() as stdout, tempfile.TemporaryFile() as stderr:
    pid = os.fork()
    if pid == 0:
        os.dup2(stdout.fileno(), 1)
        os.dup2(stderr.fileno(), 2)
        trace(0, 0)
        os.execv(sys.argv[1], [sys.argv[1], sys.argv[2]])
    try:
        _, status = os.waitpid(pid, 0)
        assert os.WIFSTOPPED(status)
        trace(0x4200, pid, 0, 1 | 0x100000)
        entering = True
        pending = None
        injected = False
        live = {}
        reads = writes = allocations = frees = closes = 0
        tcp_calls = 0
        descriptor = None
        socket_setups = 0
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
                pending = (regs.orig_rax, regs.rdi, regs.rsi)
                if regs.orig_rax == 0:
                    reads += 1
                if regs.orig_rax in (1, 44):
                    writes += 1
                if regs.orig_rax == 44:
                    assert send_result is not None
                    assert descriptor is not None and regs.rdi == descriptor and regs.rdx == 4
                    assert regs.r10 == 0x4000 and regs.r8 == 0 and regs.r9 == 0
                if regs.orig_rax == 41 and (tcp is None or tcp[0] != 41):
                    assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
                    socket_setups += 1
                    assert socket_setups == 1
                elif regs.orig_rax in (41, 42, 49, 50, 43):
                    assert tcp is not None and regs.orig_rax == tcp[0]
                    tcp_calls += 1
                    if regs.orig_rax == 41:
                        assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
                    elif regs.orig_rax in (42, 49):
                        assert descriptor is not None and regs.rdi == descriptor and regs.rdx == 16
                        # PEEKDATA: exact family, network-order port/address and zero padding.
                        raw = b"".join((trace(2, pid, regs.rsi + i) & ((1 << 64)-1)).to_bytes(8, "little") for i in (0, 8))
                        assert raw == bytes([2, 0, 0x12, 0x34, 1, 2, 3, 254]) + bytes(8), raw.hex()
                    elif regs.orig_rax == 50:
                        assert descriptor is not None and regs.rdi == descriptor and regs.rsi == 7
                    else:
                        assert descriptor is not None and regs.rdi == descriptor and regs.rsi == 0 and regs.rdx == 0
                if mode == "short" and regs.orig_rax in (0, 1):
                    regs.rdx = min(regs.rdx, 9 if regs.orig_rax == 0 else 3)
                    trace(13, pid, 0, ctypes.byref(regs))
                forced = (not injected and (
                    tcp is not None and regs.orig_rax == tcp[0]
                    or send_result is not None and regs.orig_rax == 44
                    or
                    mode in ("zero-write", "write-error") and regs.orig_rax == 1 and regs.rdi == 1
                    or mode == "read-error" and regs.orig_rax == 0))
                if forced:
                    injected = True
                    regs.orig_rax = 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                    pending += (tcp[1] if tcp is not None else send_result if send_result is not None else (0 if mode == "zero-write" else -5),)
            else:
                number, arg0, arg1, *forced = pending
                result = ctypes.c_longlong(regs.rax).value
                if forced:
                    regs.rax = forced[0] & 0xffffffffffffffff
                    trace(13, pid, 0, ctypes.byref(regs))
                if number == 41 and not forced:
                    assert result >= 0 and descriptor is None
                    descriptor = result
                if number == 9 and result >= 0:
                    assert result not in live
                    live[result] = arg1
                    allocations += 1
                if number == 11 and result == 0:
                    assert live.pop(arg0) == arg1
                    frees += 1
                if number == 3 and result == 0:
                    closes += 1
            entering = not entering
        stdout.seek(0)
        stderr.seek(0)
        out = stdout.read()
        err = stderr.read().decode()
        assert not live and allocations == frees and closes == (0 if tcp is not None and tcp[0] == 41 else 1)
        if tcp is not None:
            assert injected and tcp_calls == 1 and code == 42 and out == b"" and err == ""
        elif send_result is not None:
            assert injected and code == 42 and writes == 1 and out == b"" and err == ""
        elif mode == "short":
            with open(sys.argv[2], "rb") as source:
                expected = source.read()
            assert code == 0 and out == expected and err == str(len(expected))
            assert reads > 2 and writes > 2
        else:
            assert injected and code == (2 if mode == "read-error" else 3)
            assert out == b"" and err == "0"
        print(json.dumps(dict(exit=code, stdout=out.hex(), stderr=err,
                             reads=reads, writes=writes, live=len(live), allocations=allocations,
                             frees=frees, closes=closes, injected=injected)))
    finally:
        try:
            os.kill(pid, signal.SIGKILL)
            os.waitpid(pid, 0)
        except (ProcessLookupError, ChildProcessError):
            pass
