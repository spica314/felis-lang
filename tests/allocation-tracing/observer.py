"""Child-only Linux x86-64 allocation observer, adapted from owned-memory/trace.py.

Explicit development tool; no instrumentation in the compiler or standard library.
Only syscalls made from executable ELF segments belong to the measured program.
"""
import ctypes
import os
import platform
import resource
import signal
import struct
import tempfile
from pathlib import Path

BEGIN = b"FELIS:BEGIN\n"
END = b"FELIS:END\n"
LIBC = ctypes.CDLL(None, use_errno=True)
LIBC.ptrace.restype = ctypes.c_long


class Registers(ctypes.Structure):
    _fields_ = [(n, ctypes.c_ulonglong) for n in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]


def trace(request, pid, address=0, data=0):
    result = LIBC.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), "ptrace")
    return result


def code_ranges(binary):
    elf = Path(binary).read_bytes()
    if elf[:6] != b"\x7fELF\x02\x01":
        raise ValueError("requires little-endian ELF64")
    phoff = struct.unpack_from("<Q", elf, 32)[0]
    size, count = struct.unpack_from("<HH", elf, 54)
    return [(v[3], v[3] + v[6]) for i in range(count)
            if (v := struct.unpack_from("<IIQQQQQQ", elf, phoff + size*i))[0] == 1 and v[1] & 1]


class Accounting:
    """Strict whole/phase accounting; mapping identity is a monotonic generation."""
    def __init__(self):
        self.state = "before"
        self.live = {}
        self.generation = 0
        self.events = []
        self.phase_live = None

    def marker(self, data):
        if (self.state, data) == ("before", BEGIN):
            self.state = "phase"
        elif (self.state, data) == ("phase", END):
            self.phase_live = self.snapshot()
            self.state = "after"
        else:
            raise ValueError("missing, duplicate or out-of-order phase marker")

    def snapshot(self):
        return [dict(address=address, **value) for address, value in sorted(self.live.items())]

    def memory(self, op, address, size, result, pc):
        event = dict(op=op, address=address, request=size, result=result, pc=hex(pc),
                     phase=self.state == "phase", generation=None)
        if op == "mmap" and result >= 0:
            if any(result < a + v['request'] and a < result + size for a, v in self.live.items()):
                raise ValueError("overlapping live mapping")
            self.generation += 1
            event['generation'] = self.generation
            self.live[result] = dict(request=size, generation=self.generation, pc=hex(pc))
        elif op == "munmap":
            if result != 0 or address not in self.live or self.live[address]['request'] != size:
                raise ValueError("failed, unknown, partial or double munmap")
            event['generation'] = self.live.pop(address)['generation']
        self.events.append(event)

    def finish(self):
        if self.state != "after":
            raise ValueError("missing phase marker")
        if self.live:
            raise ValueError(f"normal exit with live mappings: {self.live}")
        def summary(events):
            allocs = [e for e in events if e['op'] == 'mmap']
            frees = [e for e in events if e['op'] == 'munmap']
            sites = {}
            for e in allocs:
                site = sites.setdefault(e['pc'], dict(purpose=None, attempts=0, successes=0,
                                                      requested_bytes=0, sizes={}))
                site['attempts'] += 1
                site['successes'] += e['result'] >= 0
                site['requested_bytes'] += e['request']
                key = str(e['request'])
                site['sizes'][key] = site['sizes'].get(key, 0) + 1
            return dict(mmap_calls=len(allocs), munmap_calls=len(frees),
                        requested_bytes=sum(e['request'] for e in allocs),
                        successful_mappings=sum(e['result'] >= 0 for e in allocs),
                        sites=sites)
        return dict(whole=summary(self.events), phase=summary([e for e in self.events if e['phase']]),
                    phase_live=self.phase_live, live=[], events=self.events, copied_bytes=None)


def run(argv, timeout=45):
    if platform.system() != 'Linux' or platform.machine() != 'x86_64':
        raise RuntimeError('requires Linux x86-64')
    ranges = code_ranges(argv[0])
    accounting = Accounting()
    descriptors = set()
    marker_fd = None
    previous_handler = signal.getsignal(signal.SIGALRM)
    def deadline(*_):
        raise TimeoutError('allocation observer deadline exceeded')
    signal.signal(signal.SIGALRM, deadline)
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        pid = os.fork()
        if pid == 0:
            try:
                resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
                os.dup2(out.fileno(), 1)
                os.dup2(err.fileno(), 2)
                trace(0, 0)
                os.execv(argv[0], argv)
            except BaseException as error:
                os.write(2, f'tracee startup: {error!r}\n'.encode())
                os._exit(127)
        reaped = False
        signal.setitimer(signal.ITIMER_REAL, timeout)
        try:
            _, status = os.waitpid(pid, 0)
            if not os.WIFSTOPPED(status):
                reaped = True
                err.seek(0)
                raise RuntimeError(f'tracee startup/ptrace unavailable: {err.read()!r}')
            trace(0x4200, pid, 0, 1 | 0x100000)
            entering = True
            while True:
                trace(24, pid)
                _, status = os.waitpid(pid, 0)
                if os.WIFEXITED(status):
                    reaped = True
                    if os.WEXITSTATUS(status) != 0:
                        raise RuntimeError(f'fixture exit {os.WEXITSTATUS(status)}')
                    break
                if os.WIFSIGNALED(status):
                    reaped = True
                    raise RuntimeError(f'tracee signal {os.WTERMSIG(status)}')
                if not os.WIFSTOPPED(status) or os.WSTOPSIG(status) != (signal.SIGTRAP | 0x80):
                    raise RuntimeError(f'unexpected tracee stop/signal: {status}')
                regs = Registers()
                trace(12, pid, 0, ctypes.byref(regs))
                if entering:
                    selected = any(a <= regs.rip - 2 < b for a, b in ranges)
                    number = regs.orig_rax if selected else None
                    if regs.orig_rax in (56, 57, 58, 59, 322, 435):
                        raise RuntimeError('fork/clone/re-exec is unsupported')
                    data = None
                    if number == 1 and regs.rdi != 1:
                        if regs.rdx > 64:
                            raise ValueError('oversized marker')
                        with open(f'/proc/{pid}/mem', 'rb', buffering=0) as memory:
                            data = os.pread(memory.fileno(), regs.rdx, regs.rsi)
                    pending = number, regs.rdi, regs.rsi, regs.rdx, regs.rip - 2, data
                else:
                    number, arg0, arg1, arg2, pc, data = pending
                    result = ctypes.c_longlong(regs.rax).value
                    if number in (2, 257) and result >= 0:
                        if result in descriptors:
                            raise ValueError('descriptor still live')
                        descriptors.add(result)
                    elif number == 3:
                        if result or arg0 not in descriptors:
                            raise ValueError('failed or unknown close')
                        descriptors.remove(arg0)
                    elif number in (9, 11):
                        accounting.memory('mmap' if number == 9 else 'munmap', arg0, arg1, result, pc)
                    elif data is not None:
                        if result != len(data) or arg0 not in descriptors:
                            raise ValueError('marker write failed or descriptor not owned')
                        if marker_fd is None:
                            marker_fd = arg0
                        if marker_fd != arg0:
                            raise ValueError('marker descriptor changed')
                        accounting.marker(data)
                entering = not entering
            if descriptors:
                raise ValueError(f'normal exit with live descriptors: {descriptors}')
            result = accounting.finish()
            out.seek(0)
            err.seek(0)
            result.update(stdout=out.read(), stderr=err.read(), live_descriptors=0)
            return result
        finally:
            signal.setitimer(signal.ITIMER_REAL, 0)
            signal.signal(signal.SIGALRM, previous_handler)
            if not reaped:
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                try:
                    os.waitpid(pid, 0)
                except ChildProcessError:
                    pass
