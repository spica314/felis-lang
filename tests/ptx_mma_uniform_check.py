"""Independent matrix-indexed reference for the runtime-shape MMA fixture."""
import ctypes as c
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
from ptx_mma_check import bf16, bits, value


def main():
    cuda = c.CDLL('libcuda.so.1')
    ptr, u32, u64 = c.c_void_p, c.c_uint, c.c_uint64

    def call(name, types, *args):
        fn = getattr(cuda, name)
        fn.argtypes, fn.restype = types, c.c_int
        status = fn(*args)
        assert status == 0, (name, status)

    call('cuInit', [u32], 0)
    dev = c.c_int()
    call('cuDeviceGet', [c.POINTER(c.c_int), c.c_int], c.byref(dev), 0)
    ctx, module, link = ptr(), ptr(), ptr()
    call('cuCtxCreate_v2', [c.POINTER(ptr), u32, c.c_int], c.byref(ctx), 0, dev)
    try:
        ptx = c.create_string_buffer(Path(sys.argv[1]).read_bytes())
        call('cuLinkCreate_v2', [u32, ptr, ptr, c.POINTER(ptr)], 0, None, None, c.byref(link))
        call('cuLinkAddData_v2', [ptr, c.c_int, ptr, c.c_size_t, c.c_char_p, u32, ptr, ptr], link, 1, ptx, len(ptx), b'uniform.ptx', 0, None, None)
        cubin, size = ptr(), c.c_size_t()
        call('cuLinkComplete', [ptr, c.POINTER(ptr), c.POINTER(c.c_size_t)], link, c.byref(cubin), c.byref(size))
        with tempfile.TemporaryDirectory(prefix='uniform-mma-jit-') as tmp:
            binary = Path(tmp) / 'kernel.cubin'
            binary.write_bytes(c.string_at(cubin, size.value))
            sass = subprocess.run(['cuobjdump', '--dump-sass', str(binary)], check=True, text=True, capture_output=True).stdout
            assert 'HMMA' in sass and 'BF16' in sass, sass
        call('cuModuleLoadData', [c.POINTER(ptr), ptr], c.byref(module), cubin)
        function = ptr()
        call('cuModuleGetFunction', [c.POINTER(ptr), ptr, c.c_char_p], c.byref(function), module, b'kernel')
        for m, n, k in [(1, 1, 1), (13, 5, 27), (17, 9, 33), (16, 8, 32), (3, 2, 0), (0, 5, 17), (7, 0, 17)]:
            # Signed asymmetric exact binary fractions: finite sums are exact F32.
            a = [[bf16(((r * 13 + j * 7) % 23 - 11) / 8) for j in range(k)] for r in range(m)]
            b = [[bf16(((r * 5 + j * 11) % 19 - 9) / 16) for j in range(n)] for r in range(k)]
            expected = [bits(sum(value(a[r][j]) * value(b[j][col]) for j in range(k))) for r in range(m) for col in range(n)]
            prefix = [0x7fc12345] + [x for row in a for x in row] + [x for row in b for x in row]
            words = prefix + [0x7fc54321] * (m*n + 128)
            raw = struct.pack(f'<{len(words)}I', *words)
            host = c.create_string_buffer(raw, len(raw))
            allocation = u64()
            call('cuMemAlloc_v2', [c.POINTER(u64), c.c_size_t], c.byref(allocation), len(raw))
            try:
                call('cuMemcpyHtoD_v2', [u64, ptr, c.c_size_t], allocation, host, len(raw))
                dims = [c.c_int(x) for x in (m, n, k)]
                args = (ptr * 4)(c.cast(c.byref(allocation), ptr), *(c.cast(c.byref(x), ptr) for x in dims))
                call('cuLaunchKernel', [ptr, u32, u32, u32, u32, u32, u32, u32, ptr, ptr, ptr], function, max(1, (n+7)//8), max(1, (m+15)//16), 1, 32, 1, 1, 0, None, args, None)
                call('cuCtxSynchronize', [])
                call('cuMemcpyDtoH_v2', [ptr, u64, c.c_size_t], host, allocation, len(raw))
                got = list(struct.unpack(f'<{len(words)}I', host.raw))
                assert got[:len(prefix)] == prefix, ('input changed', m, n, k)
                assert got[len(prefix):len(prefix)+m*n] == expected, (m, n, k, got[len(prefix):len(prefix)+m*n], expected)
                assert got[len(prefix)+m*n:] == words[len(prefix)+m*n:], ('invalid output write', m, n, k)
                print(f'{m}x{k} @ {k}x{n}: exact; input and output guards unchanged')
            finally:
                call('cuMemFree_v2', [u64], allocation)
        print('runtime uniform loop and guarded helper paths: JIT HMMA BF16 confirmed')
    finally:
        if module.value:
            call('cuModuleUnload', [ptr], module)
        if link.value:
            call('cuLinkDestroy', [ptr], link)
        call('cuCtxDestroy_v2', [ptr], ctx)


if __name__ == '__main__':
    main()
