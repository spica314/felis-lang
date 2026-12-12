"""Run generated BVH and linear sphere traversal on the same CUDA rays."""

import ctypes as c
import struct
import sys
from pathlib import Path

OUTPUT = 110592
SPHERES = OUTPUT
NODES = SPHERES + 512 * 16
TABLE = 128506
LENGTH = TABLE + 10


def scene(spheres):
    assert len(spheres) <= 512
    values = [0.0] * LENGTH
    values[0] = float(len(spheres))
    values[TABLE] = 1.0  # identity instance
    for index, (x, y, z, dy, radius, material) in enumerate(spheres):
        base = SPHERES + index * 16
        values[base:base + 13] = [x, y, z, x, y + dy, z, radius,
                                  material, 0.5, 0.4, 0.3, 0.0, 1.5]
    for index in range(512):
        base = NODES + (511 + index) * 8
        if index < len(spheres):
            x, y, z, dy, radius, _ = spheres[index]
            values[base:base + 6] = [x-radius, x+radius,
                                      min(y, y+dy)-radius, max(y, y+dy)+radius,
                                      z-radius, z+radius]
        else:
            values[base:base + 6] = [1e6, -1e6, 1e6, -1e6, 1e6, -1e6]
    for index in range(510, -1, -1):
        left = NODES + (2 * index + 1) * 8
        right = NODES + (2 * index + 2) * 8
        base = NODES + index * 8
        values[base:base + 6] = [min(values[left], values[right]),
                                  max(values[left+1], values[right+1]),
                                  min(values[left+2], values[right+2]),
                                  max(values[left+3], values[right+3]),
                                  min(values[left+4], values[right+4]),
                                  max(values[left+5], values[right+5])]
    return struct.pack(f"<{LENGTH}f", *values)


def transformed_quad_scene():
    values = [0.0] * LENGTH
    values[0] = 1.0
    # A 2x2 quad at z=-2, rotated +30 degrees and translated +1 on X.
    values[SPHERES:SPHERES + 16] = [-1.0, -1.0, -2.0, 2.0, 0.0, 0.0,
                                    0.0, 2.0, 0.0, 0.0, 0.5, 0.4, 0.3,
                                    0.0, 1.0, 1.0]
    values[TABLE] = 1.0
    values[TABLE + 5:TABLE + 10] = [
        0.8660254, 0.5, 1.0, 0.0, 0.0]
    for index in range(512):
        base = NODES + (511 + index) * 8
        values[base:base + 6] = ([-0.867, 0.867, -1.001, 1.001,
                                  -2.733, -0.732] if index == 0 else
                                 [1e6, -1e6, 1e6, -1e6, 1e6, -1e6])
    for index in range(510, -1, -1):
        left = NODES + (2 * index + 1) * 8
        right = NODES + (2 * index + 2) * 8
        base = NODES + index * 8
        values[base:base + 6] = [min(values[left], values[right]),
                                  max(values[left+1], values[right+1]),
                                  min(values[left+2], values[right+2]),
                                  max(values[left+3], values[right+3]),
                                  min(values[left+4], values[right+4]),
                                  max(values[left+5], values[right+5])]
    return struct.pack(f"<{LENGTH}f", *values)


def run(ptx, initial):
    cuda = c.CDLL("libcuda.so.1")
    def call(name, types, *args):
        fn = getattr(cuda, name)
        fn.argtypes = types
        fn.restype = c.c_int
        code = fn(*args)
        if code:
            raise RuntimeError(f"{name}: CUDA error {code}")
    ptr = c.c_void_p
    uint = c.c_uint
    device_ptr = c.c_uint64
    context, module, allocation = ptr(), ptr(), device_ptr()
    call("cuInit", [uint], 0)
    device = c.c_int()
    call("cuDeviceGet", [c.POINTER(c.c_int), c.c_int], c.byref(device), 0)
    call("cuCtxCreate_v2", [c.POINTER(ptr), uint, c.c_int], c.byref(context), 0, device)
    try:
        ptx_buffer = c.create_string_buffer(ptx)
        call("cuModuleLoadData", [c.POINTER(ptr), ptr], c.byref(module), ptx_buffer)
        function = ptr()
        call("cuModuleGetFunction", [c.POINTER(ptr), ptr, c.c_char_p],
             c.byref(function), module, b"bvh_probe_kernel")
        host = c.create_string_buffer(initial, len(initial))
        call("cuMemAlloc_v2", [c.POINTER(device_ptr), c.c_size_t],
             c.byref(allocation), len(initial))
        call("cuMemcpyHtoD_v2", [device_ptr, ptr, c.c_size_t], allocation, host, len(initial))
        arguments = (ptr * 1)(c.cast(c.byref(allocation), ptr))
        call("cuLaunchKernel", [ptr, uint, uint, uint, uint, uint, uint, uint, ptr, ptr, ptr],
             function, 1, 1, 1, 1, 1, 1, 0, None, arguments, None)
        call("cuCtxSynchronize", [])
        call("cuMemcpyDtoH_v2", [ptr, device_ptr, c.c_size_t], host, allocation, len(initial))
        result = struct.unpack_from("<10f", host.raw)
        assert result == (0.0,) * 10, result
    finally:
        if allocation.value:
            call("cuMemFree_v2", [device_ptr], allocation)
        if module.value:
            call("cuModuleUnload", [ptr], module)
        call("cuCtxDestroy_v2", [ptr], context)


def main():
    ptx = Path(sys.argv[1]).read_bytes()
    cases = [
        [],
        [(0.0, 0.0, -2.0, 0.0, 0.5, 0.0)],
        [(0.0, 0.0, -2.0, 1.0, 0.5, 0.0),
         (0.0, 0.0, -2.0, 0.0, 0.5, 1.0),
         (1.0, 0.0, -2.0, 0.0, 0.00001, 2.0)],
        [(float(i % 22 - 11), 0.2, float(i // 22 - 11),
          0.5 if i % 3 == 0 else 0.0, 0.2, float(i % 3))
         for i in range(488)],
    ]
    for spheres in cases:
        run(ptx, scene(spheres))
    run(ptx, transformed_quad_scene())
    print("BVH agrees with linear traversal for spheres and a rotated translated quad")


if __name__ == "__main__":
    main()
