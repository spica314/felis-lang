"""Explicit Linux x86-64 HTTP fault/cleanup check, no production dependency.
Usage: python3 trace-http.py BINARY MODE
MODE: short, zero, send-error, read-error, eof, accept-error
"""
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
assert mode in ('short', 'zero', 'send-error', 'read-error', 'eof', 'accept-error')
response = b'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 13\r\nConnection: close\r\n\r\nhello, world\n'
chunks = [b'GET / HT', b'TP/1.1\r\n\r', b'\n']
read_results = [-4] + chunks
if mode == 'read-error':
    read_results = [chunks[0], -5]
if mode == 'eof':
    read_results = [chunks[0], 0]
send_results = [1, -4, 7, len(response)-8]
if mode == 'zero':
    send_results = [1, 0]
if mode == 'send-error':
    send_results = [1, -32]
closed = []
live = {}
allocations = frees = reads = sends = sent = accepts = 0
pid = os.fork()
if pid == 0:
    trace(0, 0)
    os.execv(sys.argv[1], [sys.argv[1], '4660', '1'])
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
            assert os.WEXITSTATUS(status) == (101 if mode == 'accept-error' else 0), status
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            number = regs.orig_rax
            forced = None
            if number == 41:
                assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
                forced = 100
            elif number in (49, 50):
                assert regs.rdi == 100
                forced = 0
            elif number == 43:
                assert regs.rdi == 100
                forced = -4 if accepts == 0 else (-9 if mode == 'accept-error' else 101)
                accepts += 1
                assert accepts <= 2
            elif number == 0:
                assert regs.rdi == 101 and reads < len(read_results)
                item = read_results[reads]
                reads += 1
                if isinstance(item, bytes):
                    assert len(item) <= regs.rdx
                    for offset in range(0, len(item), 8):
                        word = item[offset:offset+8].ljust(8, b'\0')
                        trace(5, pid, regs.rsi + offset, ctypes.c_void_p(int.from_bytes(word, 'little')))
                    forced = len(item)
                else:
                    forced = item
            elif number == 44:
                assert regs.rdi == 101 and sends < len(send_results)
                assert (regs.r10, regs.r8, regs.r9) == (0x4000, 0, 0)
                expected = response[sent:]
                assert regs.rdx == len(expected)
                raw = b''.join((trace(2, pid, regs.rsi+i) & ((1<<64)-1)).to_bytes(8, 'little') for i in range(0, len(expected), 8))
                assert raw[:len(expected)] == expected
                forced = send_results[sends]
                sends += 1
                sent += max(0, forced)
            elif number == 3:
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
    expected_reads = 0 if mode == 'accept-error' else len(read_results)
    expected_sends = 0 if mode in ('read-error', 'eof', 'accept-error') else len(send_results)
    assert reads == expected_reads and sends == expected_sends
    assert not live and allocations == frees
    assert closed == ([100] if mode == 'accept-error' else [101, 100]), closed
    print(f'{mode}: {reads} reads, {sends} sends, {allocations} allocations/{frees} frees, live0, closes={closed}')
finally:
    try:
        os.kill(pid, signal.SIGKILL)
        os.waitpid(pid, 0)
    except (ProcessLookupError, ChildProcessError):
        pass
