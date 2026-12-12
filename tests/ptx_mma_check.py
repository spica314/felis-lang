"""Independent BF16 MMA reference and JIT instruction/launch checks (CUDA required)."""
import ctypes as c
import math
from pathlib import Path
import struct
import subprocess
import sys
import tempfile


def bits(x):
    return struct.unpack('<I', struct.pack('<f', x))[0]


def bf16(x):
    u = bits(x)
    # Caller chooses round-to-nearest-even, before packing, not inside MMA.
    return ((u + 0x7fff + ((u >> 16) & 1)) >> 16) & 0xffff


def value(u):
    return struct.unpack('<f', struct.pack('<I', u << 16))[0]


def reference_case(case):
    a = [[bf16(((r * 13 + k * 7) % 23 - 11) / 8) for k in range(16)] for r in range(16)]
    b = [[bf16(((k * 5 + j * 11) % 19 - 9) / 16) for j in range(8)] for k in range(16)]
    a1 = [[bf16(((r * 3 + k * 11) % 17 - 8) / 16) for k in range(16)] for r in range(16)]
    b1 = [[bf16(((k * 13 + j * 3) % 29 - 14) / 8) for j in range(8)] for k in range(16)]
    if case == 'padding':
        for r in range(16):
            for k in range(16):
                if r >= 13 or k >= 11:
                    a[r][k] = a1[r][k] = 0
        for k in range(16):
            for j in range(8):
                if k >= 11 or j >= 5:
                    b[k][j] = b1[k][j] = 0
    elif case == 'rounding':
        a = [[bf16(1.00390625 if (r + k) % 2 else -1.01171875) for k in range(16)] for r in range(16)]
    elif case in ('inf', 'nan'):
        a[0][0] = 0x7f80 if case == 'inf' else 0x7fc1
        b[0] = [bf16(1.0)] * 8
    acc = [[(r * 8 + j - 64) / 32 for j in range(8)] for r in range(16)]
    expected = [[acc[r][j] + sum(value(a[r][k]) * value(b[k][j]) for k in range(16)) + sum(value(a1[r][k]) * value(b1[k][j]) for k in range(16)) for j in range(8)] for r in range(16)]
    words = []
    coordinates = []
    for lane in range(32):
        g, t = divmod(lane, 4)
        aa = [a[g + (8 if i % 4 >= 2 else 0)][2*t + i%2 + (8 if i >= 4 else 0)] for i in range(8)]
        bb = [b[2*t + i%2 + (8 if i >= 2 else 0)][g] for i in range(4)]
        aa1 = [a1[g + (8 if i % 4 >= 2 else 0)][2*t + i%2 + (8 if i >= 4 else 0)] for i in range(8)]
        bb1 = [b1[2*t + i%2 + (8 if i >= 2 else 0)][g] for i in range(4)]
        coords = [(g + (8 if i >= 2 else 0), 2*t + i%2) for i in range(4)]
        coordinates.extend(coords)
        words.extend([aa[i] | (aa[i+1] << 16) for i in range(0, 8, 2)])
        words.extend([bb[i] | (bb[i+1] << 16) for i in range(0, 4, 2)])
        words.extend([aa1[i] | (aa1[i+1] << 16) for i in range(0, 8, 2)])
        words.extend([bb1[i] | (bb1[i+1] << 16) for i in range(0, 4, 2)])
        words.extend(bits(acc[r][j]) for r, j in coords)
    return struct.pack('<512I', *words), expected, coordinates


def main():
    ptx = Path(sys.argv[1])
    block_x = int(sys.argv[2]) if len(sys.argv) > 2 else 32
    assert block_x in (32, 128)
    cuda = c.CDLL('libcuda.so.1')
    def call(name, types, *args):
        fn = getattr(cuda, name)
        fn.argtypes, fn.restype = types, c.c_int
        code = fn(*args)
        assert code == 0, (name, code)
    ptr, uint = c.c_void_p, c.c_uint
    call('cuInit', [uint], 0)
    dev = c.c_int()
    call('cuDeviceGet', [c.POINTER(c.c_int), c.c_int], c.byref(dev), 0)
    major = c.c_int()
    call('cuDeviceGetAttribute', [c.POINTER(c.c_int), c.c_int, c.c_int], c.byref(major), 75, dev)
    assert major.value >= 8, 'BF16 MMA requires sm_80 or newer'
    ctx, link = ptr(), ptr()
    call('cuCtxCreate_v2', [c.POINTER(ptr), uint, c.c_int], c.byref(ctx), 0, dev)
    try:
        call('cuLinkCreate_v2', [uint, ptr, ptr, c.POINTER(ptr)], 0, None, None, c.byref(link))
        data = c.create_string_buffer(ptx.read_bytes())
        call('cuLinkAddData_v2', [ptr, c.c_int, ptr, c.c_size_t, c.c_char_p, uint, ptr, ptr], link, 1, data, len(data), b'mma.ptx', 0, None, None)
        cubin, size = ptr(), c.c_size_t()
        call('cuLinkComplete', [ptr, c.POINTER(ptr), c.POINTER(c.c_size_t)], link, c.byref(cubin), c.byref(size))
        with tempfile.TemporaryDirectory(prefix='mma-jit-') as tmp:
            binary = Path(tmp) / 'kernel.cubin'
            binary.write_bytes(c.string_at(cubin, size.value))
            sass = subprocess.run(['cuobjdump', '--dump-sass', str(binary)], check=True, text=True, capture_output=True).stdout
            assert 'HMMA' in sass and 'BF16' in sass, sass
            print('Driver JIT: HMMA BF16 confirmed')
    finally:
        if link.value:
            call('cuLinkDestroy', [ptr], link)
        call('cuCtxDestroy_v2', [ptr], ctx)
    # Separate execution uses the shared driver observer and frees module/context/buffer.
    helper = Path(__file__).with_name('ptx_driver_check.py')
    cases = ['asymmetric', 'padding', 'rounding', 'inf', 'nan']
    for case_index, case in enumerate(cases):
        inputs = [reference_case(cases[(case_index + warp) % len(cases)])
                  for warp in range(block_x // 32)]
        initial = b''.join(data for data, _, _ in inputs)
        result = subprocess.run([sys.executable, str(helper), str(ptx), initial.hex(), '-', str(block_x)], check=True, text=True, capture_output=True)
        got = bytes.fromhex(result.stdout.strip())
        assert len(got) == len(initial)
        for warp, (_, expected, coords) in enumerate(inputs):
            for lane in range(32):
                offset = (warp*32 + lane)*64
                assert got[offset:offset+48] == initial[offset:offset+48]
                for i in range(4):
                    r, j = coords[lane*4+i]
                    actual = struct.unpack_from('<f', got, offset+48+i*4)[0]
                    want = expected[r][j]
                    assert (math.isnan(actual) if math.isnan(want) else actual == want), (case, warp, lane, i, actual, want)
        print(case, f'{block_x*4} results checked; all {block_x} lanes observed')
    one_warp, _, _ = reference_case('asymmetric')
    initial = one_warp * (block_x // 32)
    half = block_x // 2
    for bx, by, bz in [(1,1,1), (half,1,1), (block_x-1,1,1), (block_x+1,1,1),
                       (block_x*2,1,1), (half,2,1), (half,1,2)]:
        result = subprocess.run([sys.executable, str(helper), str(ptx), initial.hex(), '-', str(bx), 'kernel', str(by), str(bz)], text=True, capture_output=True)
        assert result.returncode != 0 and ('cuLaunchKernel returned CUDA error' in result.stderr or 'cuCtxSynchronize returned CUDA error' in result.stderr), result
    print('invalid block sizes rejected before execution')

if __name__ == '__main__':
    main()
