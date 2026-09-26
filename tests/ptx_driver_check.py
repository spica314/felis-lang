"""Execute a compiler-generated `kernel` and compare device output byte for byte.

Used by the ignored Rust PTX tests. Requires Python 3 and libcuda.so.1, no
third-party Python packages. Arguments: PTX path, input hex, expected hex, threads.
Use `-` for expected hex to print the output when comparing migration baselines.
"""

import ctypes as c
from pathlib import Path
import sys


def main():
    cuda = c.CDLL("libcuda.so.1")

    def call(name, argtypes, *args):
        fn = getattr(cuda, name)
        fn.argtypes = argtypes
        fn.restype = c.c_int
        code = fn(*args)
        if code:
            raise RuntimeError(f"{name} returned CUDA error {code}")

    pointer = c.c_void_p
    uint = c.c_uint
    device_ptr = c.c_uint64
    ctx = pointer()
    module = pointer()
    allocation = device_ptr()
    call("cuInit", [uint], 0)
    device = c.c_int()
    call("cuDeviceGet", [c.POINTER(c.c_int), c.c_int], c.byref(device), 0)
    call("cuCtxCreate_v2", [c.POINTER(pointer), uint, c.c_int], c.byref(ctx), 0, device)
    try:
        ptx = c.create_string_buffer(Path(sys.argv[1]).read_bytes())
        call("cuModuleLoadData", [c.POINTER(pointer), pointer], c.byref(module), ptx)
        function = pointer()
        call("cuModuleGetFunction", [c.POINTER(pointer), pointer, c.c_char_p],
             c.byref(function), module, b"kernel")
        initial = bytes.fromhex(sys.argv[2])
        expected = None if sys.argv[3] == "-" else bytes.fromhex(sys.argv[3])
        assert expected is None or len(initial) == len(expected)
        host = c.create_string_buffer(initial, len(initial))
        call("cuMemAlloc_v2", [c.POINTER(device_ptr), c.c_size_t],
             c.byref(allocation), len(initial))
        call("cuMemcpyHtoD_v2", [device_ptr, pointer, c.c_size_t], allocation, host, len(initial))
        arguments = (pointer * 1)(c.cast(c.byref(allocation), pointer))
        call("cuLaunchKernel", [pointer, uint, uint, uint, uint, uint, uint, uint, pointer, pointer, pointer],
             function, 1, 1, 1, int(sys.argv[4]), 1, 1, 0, None, arguments, None)
        call("cuCtxSynchronize", [])
        call("cuMemcpyDtoH_v2", [pointer, device_ptr, c.c_size_t], host, allocation, len(initial))
        if expected is None:
            print(host.raw.hex())
        else:
            assert host.raw == expected, f"expected {expected.hex()}, got {host.raw.hex()}"
    finally:
        if allocation.value:
            call("cuMemFree_v2", [device_ptr], allocation)
        if module.value:
            call("cuModuleUnload", [pointer], module)
        call("cuCtxDestroy_v2", [pointer], ctx)


if __name__ == "__main__":
    main()
