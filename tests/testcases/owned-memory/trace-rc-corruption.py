"""Fixture-only Linux x86-64 Rc corruption test; the verified IR stays intact."""
import ctypes
import json
import os
import resource
import signal
import sys

allow_arrays = len(sys.argv) > 3 and sys.argv[3] == "with-array"

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long

class Registers(ctypes.Structure):
    _fields_ = [(name, ctypes.c_ulonglong) for name in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]

def trace(request, pid, address=0, data=0):
    ctypes.set_errno(0)
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1 and ctypes.get_errno():
        raise OSError(ctypes.get_errno(), "ptrace")
    return result

pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    trace(0, 0)
    os.execv(sys.argv[1], [sys.argv[1]])

try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status)
    address = None
    injected = False
    steps = 0
    while True:
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        # Inject immediately after this fixture's single Rc initializes count=1.
        if address is not None and not injected and trace(2, pid, address) == 1:
            trace(5, pid, address, ctypes.c_void_p(int(sys.argv[2]) & ((1 << 64) - 1)))
            injected = True
        allocation = trace(2, pid, regs.rip) & 0xffff == 0x050f and regs.rax == 9
        rc_allocation = allocation and regs.rsi == 32
        if allocation and not allow_arrays:
            assert address is None and rc_allocation, "unexpected fixture allocation"
        if rc_allocation:
            assert address is None, "fixture must have a single Rc body"
        trace(9, pid)
        _, status = os.waitpid(pid, 0)
        steps += 1
        assert steps < 10000, "fixture did not terminate"
        assert not os.WIFEXITED(status), "corrupt Rc count was accepted"
        assert os.WIFSTOPPED(status), status
        if os.WSTOPSIG(status) == signal.SIGILL:
            assert injected and address is not None
            print(json.dumps({"signal": signal.SIGILL, "injected": int(sys.argv[2])}))
            break
        assert os.WSTOPSIG(status) == signal.SIGTRAP, status
        if rc_allocation:
            trace(12, pid, 0, ctypes.byref(regs))
            assert regs.rax < 0xfffffffffffff000
            address = regs.rax
finally:
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        os.waitpid(pid, 0)
    except ChildProcessError:
        pass
