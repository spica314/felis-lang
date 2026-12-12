"""Explicit Linux x86-64 HTTP fault/cleanup check, no production dependency.
Usage: python3 trace-client.py BINARY MODE
MODE: see modes below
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
exits = {'short': 0, 'free': 0, 'zero': 15, 'send-error': 14, 'read-error': 16,
         'body-error': 16, 'eof': 20, 'socket-error': 12, 'connect-error': 13,
         'connect-eintr': 13, 'invalid': 17, 'unsupported': 18, 'limit': 19,
         'body-limit': 19, 'header-limit': 19}
assert mode in exits
request = b'GET /x?q=1 HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'
header = b'HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\n'
if mode == 'invalid': header = b'HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n'
if mode == 'unsupported': header = b'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n'
if mode == 'limit': header = b'HTTP/1.1 200 OK\r\nContent-Length: 4\r\n\r\n'
if mode == 'body-limit': header = b'HTTP/1.1 200 OK\r\n\r\n'
read_results = [-4] + [bytes([b]) for b in header] + [-4, b'a', b'bc']
if mode == 'body-limit': read_results += [b'd']
if mode in ('invalid', 'unsupported', 'limit'): read_results = read_results[:len(header)+1]
if mode == 'header-limit': read_results = read_results[:5]
if mode == 'read-error': read_results = [-4, b'H', -5]
if mode == 'eof': read_results = [-4, b'H', 0]
if mode == 'body-error': read_results = [-4] + [bytes([b]) for b in header] + [b'a', -5]
send_results = [1, -4, 7, len(request)-8]
if mode == 'zero': send_results = [1, 0]
if mode == 'send-error': send_results = [1, -32]
closed = []
live = {}
allocations = frees = reads = sends = sent = connects = sockets = 0
pid = os.fork()
if pid == 0:
    trace(0, 0)
    os.execv(sys.argv[1], [sys.argv[1], '4660', '4' if mode == 'header-limit' else '1024', '3', 'localhost', '/x?q=1', '2' if mode == 'free' else '0'])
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
            assert os.WEXITSTATUS(status) == exits[mode], status
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP | 0x80, status
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if entering:
            number = regs.orig_rax
            forced = None
            if number == 41:
                assert (regs.rdi, regs.rsi, regs.rdx) == (2, 1, 0)
                sockets += 1
                forced = -24 if mode == 'socket-error' else 100
            elif number == 42:
                connects += 1
                assert regs.rdi == 100 and regs.rdx == 16
                raw = b''.join((trace(2, pid, regs.rsi+i) & ((1<<64)-1)).to_bytes(8, 'little') for i in (0, 8))
                assert raw == bytes([2, 0, 0x12, 0x34, 127, 0, 0, 1]) + bytes(8), raw.hex()
                forced = -4 if mode == 'connect-eintr' else (-111 if mode == 'connect-error' else 0)
            elif number == 0:
                assert regs.rdi == 100 and reads < len(read_results)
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
                assert regs.rdi == 100 and sends < len(send_results)
                assert (regs.r10, regs.r8, regs.r9) == (0x4000, 0, 0)
                expected = request[sent:]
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
    connected = mode not in ('socket-error', 'connect-error', 'connect-eintr')
    assert sockets == 1 and connects == (0 if mode == 'socket-error' else 1)
    assert reads == (len(read_results) if connected and mode not in ('zero', 'send-error') else 0)
    assert sends == (len(send_results) if connected else 0)
    assert not live and allocations == frees, (live, allocations, frees)
    assert closed == ([] if mode == 'socket-error' else [100]), closed
    print(f'{mode}: {reads} reads, {sends} sends, {allocations} allocations/{frees} frees, live0, closes={closed}')
finally:
    try:
        os.kill(pid, signal.SIGKILL)
        os.waitpid(pid, 0)
    except (ProcessLookupError, ChildProcessError):
        pass
