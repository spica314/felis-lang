"""Explicit CUDA checks for public static-shared examples; no Python dependencies.

Compile the three testcases first, then pass exchange/shared/global PTX paths.
Default is a short correctness trial. --benchmark adds matched measurements.
Run under an external timeout (and Compute Sanitizer when available).
"""
import argparse
import ctypes as c
import json
import math
from pathlib import Path
import statistics
import struct
import time


def inputs(n, floating):
    if not floating:
        values = [17 * i - 91 for i in range(n)]
        expected = [values[(i // 64) * 64 + 63 - i % 64]
                    if (i // 64) * 64 + 63 - i % 64 < n else 0 for i in range(n)]
        return struct.pack(f'<{2*n}i', *(values + [-99999] * n)), struct.pack(f'<{2*n}i', *(values + expected))
    # Multiples of 1/8 keep these bounded sequential f32 sums exactly representable.
    # CPU reference sums each tile in increasing index, then the three phases.
    values = [((i * 13 + phase * 7) % 31 - 15) / 8 for phase in range(3) for i in range(n)]
    expected = [sum(sum(values[p*n + k] for k in range((i//64)*64, min((i//64+1)*64, n)))
                    for p in range(3)) for i in range(n)]
    return struct.pack(f'<{4*n}f', *(values + [-99999.] * n)), struct.pack(f'<{4*n}f', *(values + expected))


class Driver:
    ptr, uint, devptr = c.c_void_p, c.c_uint, c.c_uint64

    def call(self, name, types, *args):
        f = getattr(self.cuda, name)
        f.argtypes, f.restype = types, c.c_int
        status = f(*args)
        if status:
            raise RuntimeError(f'{name} returned CUDA error {status}')

    def __init__(self):
        self.cuda = c.CDLL('libcuda.so.1')
        self.ctx = self.ptr()
        self.modules = []
        self.call('cuInit', [self.uint], 0)
        dev = c.c_int()
        self.call('cuDeviceGet', [c.POINTER(c.c_int), c.c_int], c.byref(dev), 0)
        name = c.create_string_buffer(256)
        self.call('cuDeviceGetName', [self.ptr, c.c_int, c.c_int], name, len(name), dev)
        version = c.c_int()
        self.call('cuDriverGetVersion', [c.POINTER(c.c_int)], c.byref(version))
        self.metadata = {'device': name.value.decode(), 'driver_version': version.value}
        self.call('cuCtxCreate_v2', [c.POINTER(self.ptr), self.uint, c.c_int], c.byref(self.ctx), 0, dev)

    def load(self, path):
        module, function = self.ptr(), self.ptr()
        blob = c.create_string_buffer(Path(path).read_bytes())
        self.call('cuModuleLoadData', [c.POINTER(self.ptr), self.ptr], c.byref(module), blob)
        self.modules.append(module)
        self.call('cuModuleGetFunction', [c.POINTER(self.ptr), self.ptr, c.c_char_p], c.byref(function), module, b'kernel')
        return function

    def launch(self, function, allocation, n, block):
        length = c.c_int(n)
        args = (self.ptr * 2)(c.cast(c.byref(allocation), self.ptr), c.cast(c.byref(length), self.ptr))
        self.call('cuLaunchKernel', [self.ptr] + [self.uint]*7 + [self.ptr]*3,
                  function, (n+63)//64, 1, 1, *block, 0, None, args, None)

    def run(self, function, n, block, floating, benchmark=False):
        assert math.prod(block) == 64
        initial, expected = inputs(n, floating)
        host = c.create_string_buffer(initial, len(initial))
        allocation = self.devptr()
        self.call('cuMemAlloc_v2', [c.POINTER(self.devptr), c.c_size_t], c.byref(allocation), len(initial))
        try:
            self.call('cuMemcpyHtoD_v2', [self.devptr, self.ptr, c.c_size_t], allocation, host, len(initial))
            self.launch(function, allocation, n, block)
            self.call('cuCtxSynchronize', [])
            self.call('cuMemcpyDtoH_v2', [self.ptr, self.devptr, c.c_size_t], host, allocation, len(initial))
            # Integers exact. The specified f32 reference has exact representable sums;
            # require unchanged inputs and absolute error <=1e-5 (rtol 0) in output.
            prefix = (3 if floating else 1)*n*4
            assert host.raw[:prefix] == initial[:prefix], 'input modified'
            if floating:
                got = struct.unpack(f'<{n}f', host.raw[prefix:])
                want = struct.unpack(f'<{n}f', expected[prefix:])
                assert all(math.isfinite(a) and abs(a-b) <= 1e-5 for a,b in zip(got,want)), (n, block, got, want)
            else:
                assert host.raw == expected, (n, block, host.raw.hex(), expected.hex())
            if not benchmark:
                return {'n': n, 'block': block, 'grid': [(n+63)//64, 1, 1], 'correct': True}
            # Primary metric: median synchronized launch wall microseconds, including
            # identical Python/ctypes launch overhead. Allocation/transfers/JIT excluded.
            for _ in range(5):
                self.launch(function, allocation, n, block)
                self.call('cuCtxSynchronize', [])
            samples = []
            for _ in range(21):
                start = time.perf_counter_ns()
                self.launch(function, allocation, n, block)
                self.call('cuCtxSynchronize', [])
                samples.append((time.perf_counter_ns()-start)/1000)
            return {'n': n, 'block': block, 'grid': [(n+63)//64, 1, 1],
                    'warmup': 5, 'samples_us': samples, 'median_us': statistics.median(samples),
                    'metric': 'synchronized launch wall time; JIT/allocation/transfers excluded'}
        finally:
            self.call('cuMemFree_v2', [self.devptr], allocation)

    def close(self):
        try:
            for module in reversed(self.modules):
                self.call('cuModuleUnload', [self.ptr], module)
        finally:
            self.call('cuCtxDestroy_v2', [self.ptr], self.ctx)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('exchange')
    p.add_argument('shared')
    p.add_argument('global_only')
    p.add_argument('--rotation', help='optional one-block cyclic copy test')
    p.add_argument('--benchmark', action='store_true')
    args = p.parse_args()
    driver = Driver()
    result = {'metadata': driver.metadata, 'checks': []}
    try:
        functions = [driver.load(path) for path in (args.exchange, args.shared, args.global_only)]
        for label, function, floating in zip(('exchange', 'shared', 'global'), functions, (False, True, True)):
            for n, block in [(64,(64,1,1)), (128,(32,2,1)), (173,(8,4,2)), (65,(8,8,1))]:
                result['checks'].append({'kernel': label, **driver.run(function,n,block,floating)})
        if args.rotation:
            result['checks'].append({'kernel': 'rotation', **driver.run(
                driver.load(args.rotation), 64, (64, 1, 1), False)})
        if args.benchmark:
            result['benchmarks'] = []
            # Alternate global/shared order across sizes. Each sample synchronizes.
            for n in (8192, 65537):
                for index, label in ([(2,'global'),(1,'shared')] if n == 8192 else [(1,'shared'),(2,'global')]):
                    result['benchmarks'].append({'kernel': label, **driver.run(functions[index],n,(64,1,1),True,True)})
    finally:
        driver.close()
    print(json.dumps(result, indent=2))


if __name__ == '__main__':
    main()
