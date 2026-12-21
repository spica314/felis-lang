"""Shared Linux x86-64 ptrace ABI for explicit fixture observers.

Observers retain their own process lifetime, fault injection and accounting.
This module neither starts a child nor changes signal handlers on import.
"""
import ctypes

LIBC = ctypes.CDLL(None, use_errno=True)
LIBC.ptrace.restype = ctypes.c_long


class Registers(ctypes.Structure):
    _fields_ = [(name, ctypes.c_ulonglong) for name in (
        'r15 r14 r13 r12 rbp rbx r11 r10 r9 r8 rax rcx rdx rsi rdi '
        'orig_rax rip cs eflags rsp ss fs_base gs_base ds es fs gs').split()]


def trace(request, pid, address=0, data=0):
    # PEEK requests may successfully return an all-ones word (-1). Only errno
    # distinguishes that data from failure; stale errno must be cleared first.
    ctypes.set_errno(0)
    result = LIBC.ptrace(request, pid, ctypes.c_void_p(address), data)
    error = ctypes.get_errno()
    if result == -1 and error:
        raise OSError(error, 'ptrace')
    return result
