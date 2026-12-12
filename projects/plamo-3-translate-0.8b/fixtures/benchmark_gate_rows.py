"""Benchmark the actual Felis gate/up PTX with captured checkpoint activations."""
import argparse
import ctypes as C
import hashlib
import json
from pathlib import Path
import statistics
import struct

import numpy as np

HANDLE = C.c_void_p
PTR = C.c_uint64
UINT = C.c_uint
INT = C.c_int
K, N = 1536, 12288

class Driver:
    def __init__(self):
        self.lib = C.CDLL('libcuda.so.1')
        self.call('cuInit', [UINT], 0)
        device = INT()
        self.call('cuDeviceGet', [C.POINTER(INT), INT], C.byref(device), 0)
        self.context = HANDLE()
        self.call('cuCtxCreate_v2', [C.POINTER(HANDLE), UINT, INT], C.byref(self.context), 0, device)
        self.addresses, self.modules, self.events = [], [], []

    def call(self, name, types, *args):
        function = getattr(self.lib, name)
        function.argtypes = types
        function.restype = INT
        status = function(*args)
        if status:
            raise RuntimeError(f'{name} returned CUDA {status}')

    def module(self, directory, name):
        module, function = HANDLE(), HANDLE()
        self.call('cuModuleLoad', [C.POINTER(HANDLE), C.c_char_p],
                  C.byref(module), bytes(directory / (name + '.ptx')))
        self.modules.append(module)
        self.call('cuModuleGetFunction', [C.POINTER(HANDLE), HANDLE, C.c_char_p], C.byref(function), module, name.encode())
        return function

    def alloc(self, size):
        address = PTR()
        self.call('cuMemAlloc_v2', [C.POINTER(PTR), C.c_size_t], C.byref(address), size)
        self.addresses.append(address)
        return address

    def upload(self, host):
        assert host.flags.c_contiguous
        address = self.alloc(host.nbytes)
        self.call('cuMemcpyHtoD_v2', [PTR, HANDLE, C.c_size_t], address, host.ctypes.data, host.nbytes)
        return address

    def download(self, address, shape):
        host = np.empty(shape, np.float32)
        self.call('cuMemcpyDtoH_v2', [HANDLE, PTR, C.c_size_t], host.ctypes.data, address, host.nbytes)
        return host

    def launch(self, kernel, grid, block, *args):
        params = (HANDLE * len(args))(*(C.addressof(arg) for arg in args))
        self.call('cuLaunchKernel', [HANDLE]+[UINT]*7+[HANDLE, C.POINTER(HANDLE), HANDLE],
                  kernel, *grid, 1, block, 1, 1, 0, None, params, None)

    def event(self):
        event = HANDLE()
        self.call('cuEventCreate', [C.POINTER(HANDLE), UINT], C.byref(event), 0)
        self.events.append(event)
        return event

    def record(self, event):
        self.call('cuEventRecord', [HANDLE, HANDLE], event, None)

    def elapsed(self, begin, end):
        elapsed = C.c_float()
        self.call('cuEventSynchronize', [HANDLE], end)
        self.call('cuEventElapsedTime', [C.POINTER(C.c_float), HANDLE, HANDLE], C.byref(elapsed), begin, end)
        return elapsed.value

    def close(self):
        for event in self.events:
            self.call('cuEventDestroy_v2', [HANDLE], event)
        for address in self.addresses:
            self.call('cuMemFree_v2', [PTR], address)
        for module in self.modules:
            self.call('cuModuleUnload', [HANDLE], module)
        self.call('cuCtxDestroy_v2', [HANDLE], self.context)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_weight(file, tensor):
    with file.open('rb') as f:
        size = struct.unpack('<Q', f.read(8))[0]
        item = json.loads(f.read(size))[tensor]
        assert item['dtype'] == 'BF16' and item['shape'] == [N, K]
        start, end = item['data_offsets']
        f.seek(8+size+start)
        return np.frombuffer(f.read(end-start), dtype='<u2').reshape(N,K)


def replay(driver, ptx, x, reference, weights):
    weights = np.ascontiguousarray(weights).view('<u4')
    tiles = np.ascontiguousarray(weights.reshape(N//8, 8, K//16, 2, 4).transpose(0,2,3,1,4))
    row_weight, tiled_weight = driver.upload(weights), driver.upload(tiles)
    input_gpu = driver.upload(x)
    output = driver.alloc(reference.nbytes)
    rounded = driver.alloc(x.nbytes * 3)
    gate, round_input, mma = ptx
    zero = PTR(0)
    begin, end = driver.event(), driver.event()
    result = {}
    for rows in (8, 16):
        def scalar():
            for row in range(rows):
                params = [zero] * 35 + [INT(0)] * 7
                params[27:30] = [PTR(input_gpu.value + row*K*4), row_weight, PTR(output.value + row*N*4)]
                driver.launch(gate, (N//4,1), 128, *params)

        def matrix(layout):
            driver.launch(round_input, ((rows*K+127)//128,1), 128, input_gpu, rounded, INT(rows*K))
            driver.launch(mma, (N//8,1), 32, rounded, (row_weight,tiled_weight)[layout],
                          output, INT(rows), INT(N), INT(K), INT(layout))

        modes = {'scalar':scalar, 'mma-row-major':lambda:matrix(0), 'mma-tiled':lambda:matrix(1)}
        stats = {k:[] for k in modes}
        error = {}
        ref = reference[:rows]
        for name, operation in modes.items():
            operation()
            actual = driver.download(output, (rows,N))
            delta = abs(actual-ref)
            if name == 'scalar':
                assert np.array_equal(actual.view('u4'), ref.view('u4')), np.max(delta)
            assert np.all(np.isfinite(actual)) and np.all(delta <= 2e-3+1e-3*abs(ref)), (name, np.max(delta))
            error[name] = {'max_abs':float(np.max(delta)), 'values':actual.size}
        for _ in range(3):
            for operation in modes.values():
                operation()
        names = list(modes)
        for repeat in range(12):
            for name in names if repeat%2==0 else reversed(names):
                driver.record(begin)
                # Each event encloses one full batch of rows and the input conversion.
                modes[name]()
                driver.record(end)
                stats[name].append(driver.elapsed(begin, end))
        result[rows] = {name:{'samples_ms':stats[name], 'median_ms':statistics.median(stats[name]), **error[name]}
                        for name in names}
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('checkpoint','ptx','capture','report'):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    capture = np.fromfile(args.capture, dtype=[('layer','<u4'),('input','<f4',K),('output','<f4',N)])
    assert len(capture) == 32
    assert np.array_equal(capture['layer'], np.tile([0,7],16))
    names = ['joined_gate','round_input','bf16_mma']
    driver = Driver()
    try:
        kernels = [driver.module(args.ptx, name) for name in names]
        results = {}
        for layer in (0,7):
            data = capture[capture['layer']==layer]
            weights = read_weight(args.checkpoint, f'model.layers.layers.{layer}.mlp.gate_up_proj.weight')
            results[layer] = replay(driver, kernels, np.ascontiguousarray(data['input']), data['output'], weights)
    finally:
        driver.close()
    report = {'capture_sha256':sha(args.capture), 'ptx_sha256':{n:sha(args.ptx/(n+'.ptx')) for n in names}, 'layers':results}
    with args.report.open('x') as out:
        json.dump(report, out, indent=2)
        out.write('\n')
    print({layer:{n:{m:round(v['median_ms'],4) for m,v in modes.items()} for n,modes in rows.items()} for layer,rows in results.items()})


if __name__ == '__main__':
    main()
