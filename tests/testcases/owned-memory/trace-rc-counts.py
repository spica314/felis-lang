"""Single-step a fixture and measure actual Rc count writes.

Callback Rc bodies are identified by the selected size (default: 32 bytes,
or comma-separated sizes in the second argument) and two initialized code pointers in their
private descriptor tail. Same-sized arrays and ADT shells are excluded.
This is fixture-specific instrumentation,
not a general allocation classifier. Linux x86-64 only.
"""
import ctypes
import json
import os
import resource
import signal
import sys
import struct

# Read executable load ranges from the actual fixture ELF.
with open(sys.argv[1], "rb") as executable:
    elf = executable.read()
assert elf[:5] == b"\x7fELF\x02"
phoff = struct.unpack_from("<Q", elf, 32)[0]
phsize, phnum = struct.unpack_from("<HH", elf, 54)
code_ranges = []
for index in range(phnum):
    kind, flags, _, address, _, _, size, _ = struct.unpack_from("<IIQQQQQQ", elf, phoff + index * phsize)
    if kind == 1 and flags & 1:
        code_ranges.append((address, address + size))
def code_pointer(value):
    return any(start <= value < end for start, end in code_ranges)

# Explicit dedicated Copy-Rc mode: normally every allocation is a selected
# shell. The CFG corpus can opt into its known non-Rc sum allocations.
# It has zero callback tails, so the normal descriptor classifier cannot see it.
copy_only = "--copy-only" in sys.argv[2:]
allow_other_allocations = "--allow-other-allocations" in sys.argv[2:]
assert not allow_other_allocations or copy_only
program_only = "--program-only" in sys.argv[2:]

rc_sizes = {int(size) for size in sys.argv[2].split(",")} if len(sys.argv) > 2 else {32}
assert rc_sizes and all(size >= 24 and size % 8 == 0 for size in rc_sizes)

libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long


class Registers(ctypes.Structure):
    _fields_ = [(name, ctypes.c_ulonglong) for name in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]


assert ctypes.sizeof(Registers) == 27 * 8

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
    if program_only:
        # exec stops at the interpreter for libc-start. Break at the fixed ELF
        # entry before counting instructions/resources, rather than tracing the
        # dynamic loader as if it were generated Felis code.
        entry = struct.unpack_from("<Q", elf, 24)[0]
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        if regs.rip != entry:
            original = trace(2, pid, entry) & ((1 << 64) - 1)
            trace(5, pid, entry, ctypes.c_void_p((original & ~255) | 0xcc))
            trace(7, pid)
            _, status = os.waitpid(pid, 0)
            assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP, status
            trace(12, pid, 0, ctypes.byref(regs))
            assert regs.rip == entry + 1, hex(regs.rip)
            trace(5, pid, entry, ctypes.c_void_p(original))
            regs.rip = entry
            trace(13, pid, 0, ctypes.byref(regs))
    live = {}
    counts = {}
    candidates = {}
    allocations = frees = initializes = retains = releases = steps = 0
    while True:
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))
        for address, rc_bytes in list(candidates.items()):
            if (copy_only and trace(2, pid, address) == 1) or (
                not copy_only
                and code_pointer(trace(2, pid, address + rc_bytes - 16))
                and code_pointer(trace(2, pid, address + rc_bytes - 8))
            ):
                assert trace(2, pid, address) == 1, "Rc initialization must precede first retain"
                candidates.pop(address)
                counts[address] = 1
                initializes += 1
        for address, old in list(counts.items()):
            new = trace(2, pid, address)
            if new != old:
                if old == 0 and new == 1:
                    initializes += 1
                elif new == old + 1:
                    retains += 1
                elif new == old - 1:
                    releases += 1
                else:
                    raise AssertionError((address, old, new))
                counts[address] = new
        syscall = None
        if (not program_only or code_pointer(regs.rip)) and trace(2, pid, regs.rip) & 0xffff == 0x050f:
            syscall = (regs.rax, regs.rdi, regs.rsi)
        trace(9, pid)  # SINGLESTEP
        _, status = os.waitpid(pid, 0)
        steps += 1
        assert steps < 100000, "fixture unexpectedly failed to terminate"
        if os.WIFEXITED(status):
            assert not live and not counts, (live, counts)
            outcome = {"exit": os.WEXITSTATUS(status)}
            break
        assert os.WIFSTOPPED(status) and os.WSTOPSIG(status) == signal.SIGTRAP, status
        if syscall:
            number, address, size = syscall
            after = Registers()
            trace(12, pid, 0, ctypes.byref(after))
            if number == 9:
                assert after.rax < 0xfffffffffffff000
                live[after.rax] = size
                allocations += 1
                if copy_only and not allow_other_allocations:
                    assert size in rc_sizes, "unexpected allocation in Copy-only fixture"
                if size in rc_sizes:
                    candidates[after.rax] = size
            elif number == 11:
                assert after.rax == 0 and live.pop(address) == size
                if copy_only and size in rc_sizes:
                    assert address not in candidates and address in counts, "missing Copy Rc count trace"
                candidates.pop(address, None)
                if address in counts:
                    assert counts.pop(address) == 0, "free before final Rc release"
                frees += 1
    outcome.update(allocations=allocations, frees=frees, initializes=initializes,
                   retains=retains, releases=releases)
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
