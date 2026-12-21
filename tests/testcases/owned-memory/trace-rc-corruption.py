"""Fixture-only Linux x86-64 Rc corruption test; the verified IR stays intact."""

from pathlib import Path as _Path
import sys as _sys
_sys.path.insert(0, str(_Path(__file__).resolve().parents[2]))
from ptrace_support import Registers, trace
import ctypes
import json
import os
import resource
import signal
import sys

allow_arrays = len(sys.argv) > 3 and sys.argv[3] == "with-array"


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
