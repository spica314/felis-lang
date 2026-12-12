"""Explicit Linux x86-64 tokenizer mmap cleanup/short-read observer.

Usage: python3 trace_tokenizer.py BINARY batch REQUESTS PLT2 [--short-read]
Only generated-program syscalls are counted; loader mappings are excluded.
Normal completion must free every generated-program mapping. A batch can
include successful operations, checked failures and reuse of the same owner.
"""
import ctypes, json, os, resource, signal, sys, struct
binary, mode, input_path, tokenizer = sys.argv[1:5]
short = '--short-read' in sys.argv[5:]
with open(binary,'rb') as f: elf=f.read()
phoff=struct.unpack_from('<Q',elf,32)[0]
phsize,phnum=struct.unpack_from('<HH',elf,54)
ranges=[]
for i in range(phnum):
    kind,flags,_,addr,_,_,size,_=struct.unpack_from('<IIQQQQQQ',elf,phoff+i*phsize)
    if kind==1 and flags&1:ranges.append((addr,addr+size))
libc = ctypes.CDLL(None, use_errno=True)
libc.ptrace.restype = ctypes.c_long
class Registers(ctypes.Structure):
    _fields_ = [(n, ctypes.c_ulonglong) for n in (
        "r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi "
        "orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs").split()]

def trace(request, pid, address=0, data=0):
    result = libc.ptrace(request, pid, ctypes.c_void_p(address), data)
    if result == -1:
        raise OSError(ctypes.get_errno(), "ptrace")
    return result

pid = os.fork()
if pid == 0:
    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    resource.setrlimit(resource.RLIMIT_AS, (1024 * 1024 * 1024,) * 2)
    trace(0, 0)  # TRACEME
    with open(os.devnull,'wb') as sink:os.dup2(sink.fileno(),1)
    os.execv(binary, [binary,input_path,tokenizer] if mode == "corpus" else [binary,mode,input_path,tokenizer])

try:
    _, status = os.waitpid(pid, 0)
    assert os.WIFSTOPPED(status), status
    trace(0x4200, pid, 0, 1 | 0x100000)  # TRACESYSGOOD | EXITKILL
    entering = True
    allocations = frees = attempts = reads = 0
    live = {}
    descriptors = set()
    file_opens = file_closes = 0
    pending = None
    peak = live_bytes = 0
    short_reads = 0
    while True:
        trace(24, pid)  # SYSCALL
        _, status = os.waitpid(pid, 0)
        if os.WIFEXITED(status):
            assert all(size <= 64 for size in live.values()), 'live tokenizer/scratch owner'
            outcome = {"exit": os.WEXITSTATUS(status)}
            break
        if os.WIFSIGNALED(status):
            outcome = {"signal": os.WTERMSIG(status)}
            break
        sig = os.WSTOPSIG(status)
        if sig != signal.SIGTRAP | 0x80:
            assert sig == signal.SIGILL, f"unexpected signal: {sig}"
            trace(7, pid, 0, sig)  # deliver the trap
            _, status = os.waitpid(pid, 0)
            assert os.WIFSIGNALED(status), status
            outcome = {"signal": os.WTERMSIG(status)}
            break
        regs = Registers()
        trace(12, pid, 0, ctypes.byref(regs))  # GETREGS
        if entering:
            program = any(a <= regs.rip < z for a,z in ranges)
            pending = (regs.orig_rax, regs.rdi, regs.rsi, program)
            if program and regs.orig_rax == 9:attempts += 1
            if program and regs.orig_rax == 0:
                reads += 1
                if short and regs.rdx > 257:
                    regs.rdx = 257
                    short_reads += 1
                    trace(13,pid,0,ctypes.byref(regs))
        else:
            syscall, address, size, program = pending
            if program and syscall == 9 and regs.rax < 0xfffffffffffff000:
                assert regs.rax not in live, 'overlapping allocation'
                live[regs.rax] = size
                allocations += 1
                live_bytes += size
                peak=max(peak,live_bytes)
            elif program and syscall in (2, 257) and regs.rax < 0xfffffffffffff000:
                assert regs.rax not in descriptors
                descriptors.add(regs.rax)
                file_opens += 1
            elif program and syscall == 3:
                assert address in descriptors, 'close of unowned descriptor'
                assert regs.rax == 0, 'close failed'
                descriptors.remove(address)
                file_closes += 1
            elif program and syscall == 11:
                assert address in live, 'unmap of non-owned/already freed memory'
                assert live.pop(address) == size, 'unmap size mismatch'
                live_bytes -= size
                assert live_bytes >= 0
                assert regs.rax == 0, 'munmap failed'
                frees += 1
        entering = not entering
    assert live_bytes == sum(live.values()), "live-byte accounting mismatch"
    assert outcome == {"exit": 0}, outcome
    assert not live, "tokenizer retained generated-program mappings"
    assert not descriptors, "tokenizer retained file descriptors"
    if short: assert short_reads > 0, "short-read injection was not observed"
    outcome.update(file_opens=file_opens, file_closes=file_closes, live_files=len(descriptors), allocations=allocations, frees=frees, live=len(live), live_requested_bytes=sum(live.values()), peak_requested_bytes=peak, attempts=attempts, reads=reads, short_reads=short_reads)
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
