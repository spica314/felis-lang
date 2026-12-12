"""Explicit Linux x86-64 ptrace ownership observer for prepared session fixtures.

Tracks only direct syscalls from generated executable text, excluding dynamic
loader/CUDA driver mappings. Requires ptrace permission, and CUDA permission and
an allocated GPU interval for session-check. control-check is CPU only.
"""
import argparse
import ctypes
import json
import os
from pathlib import Path
import resource
import signal
import struct
import sys


def observe(binary,input_file,observer=None,device_report=None,arguments=(),stdout=None,expected_exit=0,stdout_full=False):
    raw=binary.read_bytes();phoff=struct.unpack_from('<Q',raw,32)[0];phsize,phnum=struct.unpack_from('<HH',raw,54)
    ranges=[]
    for i in range(phnum):
        kind,flags,_,address,_,_,size,_=struct.unpack_from('<IIQQQQQQ',raw,phoff+i*phsize)
        if kind==1 and flags&1:ranges.append((address,address+size))
    libc=ctypes.CDLL(None,use_errno=True);libc.ptrace.restype=ctypes.c_long
    class Registers(ctypes.Structure):
        _fields_=[(n,ctypes.c_ulonglong) for n in 'r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs'.split()]
    def trace(request,pid,address=0,data=0):
        result=libc.ptrace(request,pid,ctypes.c_void_p(address),data)
        if result==-1:raise OSError(ctypes.get_errno(),'ptrace')
        return result
    if observer and (not device_report or os.path.lexists(device_report)):raise ValueError('fresh device report required')
    pid=os.fork()
    if pid==0:
        resource.setrlimit(resource.RLIMIT_CORE,(0,0))
        with input_file.open('rb') as f:os.dup2(f.fileno(),0)
        if stdout_full:
            with open('/dev/full','wb') as f:os.dup2(f.fileno(),1)
        elif stdout:
            with stdout.open('xb') as f:os.dup2(f.fileno(),1)
        if observer:os.environ.update(LD_PRELOAD=str(observer.resolve()),GPT2_CUDA_TRACE=str(device_report.resolve()))
        trace(0,0);os.execv(str(binary),[str(binary),*arguments])
    try:
        _,status=os.waitpid(pid,0);assert os.WIFSTOPPED(status),status
        trace(0x4200,pid,0,1|0x100000)
        entering=True;live={};files=set();allocations=frees=opens=closes=live_bytes=peak=reads=0
        while True:
            trace(24,pid);_,status=os.waitpid(pid,0)
            if os.WIFEXITED(status):
                assert os.WEXITSTATUS(status)==expected_exit,status
                break
            if os.WIFSIGNALED(status):raise AssertionError(('signal',os.WTERMSIG(status)))
            assert os.WIFSTOPPED(status) and os.WSTOPSIG(status)==signal.SIGTRAP|0x80,status
            r=Registers();trace(12,pid,0,ctypes.byref(r))
            if entering:pending=(r.orig_rax,r.rdi,r.rsi,any(a<=r.rip<z for a,z in ranges))
            else:
                syscall,address,size,program=pending
                if program:
                    if syscall==9 and r.rax<0xfffffffffffff000:
                        assert r.rax not in live;live[r.rax]=size;allocations+=1;live_bytes+=size;peak=max(peak,live_bytes)
                    elif syscall==11:
                        assert live.pop(address)==size and r.rax==0;frees+=1;live_bytes-=size
                    elif syscall in (2,257) and r.rax<0xfffffffffffff000:
                        assert r.rax not in files;files.add(r.rax);opens+=1
                    elif syscall==3:
                        assert address in files and r.rax==0;files.remove(address);closes+=1
                    elif syscall==0:reads+=1
            entering=not entering
        assert not live and live_bytes==0,(live,live_bytes)
        assert not files and opens==closes,(files,opens,closes)
        assert allocations==frees
        result=dict(exit=expected_exit,allocations=allocations,frees=frees,live_bytes=live_bytes,peak_bytes=peak,opens=opens,closes=closes,reads=reads)
        print(json.dumps(result,sort_keys=True),flush=True)
        return result
    finally:
        try:os.kill(pid,signal.SIGKILL)
        except ProcessLookupError:pass
        try:os.waitpid(pid,0)
        except ChildProcessError:pass

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('binary',type=Path);p.add_argument('input',type=Path);p.add_argument('--observer',type=Path);p.add_argument('--device-report',type=Path);p.add_argument('--host-report',type=Path);p.add_argument('--stdout',type=Path);p.add_argument('--expected-exit',type=int,default=0);p.add_argument('--stdout-full',action='store_true');p.add_argument('--arguments',nargs=argparse.REMAINDER,default=[]);a=p.parse_args()
    if a.host_report and os.path.lexists(a.host_report):raise FileExistsError(a.host_report)
    result=observe(a.binary.resolve(),a.input.resolve(),a.observer,a.device_report,a.arguments,a.stdout,a.expected_exit,a.stdout_full)
    if a.host_report:
        with a.host_report.open('x') as f:json.dump(result,f,indent=2);f.write('\n')
