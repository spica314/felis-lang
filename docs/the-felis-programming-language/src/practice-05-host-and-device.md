# Practice: Host and Device

Goal: add two integer arrays on the GPU and compare the result with a CPU
reference. Features: DeviceView, bounds guard, multiple buffers, typed launch,
synchronous transfers, status handling, cleanup. Evidence: **CPU executed**,
**PTX generated**, and **CUDA executed** on a working Linux x86-64 CUDA host.

Complete [GPU source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/src/main.fe),
[GPU manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/neco-package.json),
[CPU source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/cpu/src/main.fe),
[CPU manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/cpu/neco-package.json), and
[README](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/README.md).
From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-host-device/cpu -o /tmp/book-cpu
/tmp/book-cpu
./target/debug/neco-rs build tests/testcases/book-host-device -o /tmp/book-gpu
/tmp/book-gpu
```

Both programs expect exit 0 and no output. The CPU package has no CUDA native
library dependency, so it can run without a driver. GPU build emits embedded
PTX and a libc-start ELF; GPU execution additionally needs `libcuda.so.1` and a
device. The test is ignored in the GPU-independent suite and opted into on CUDA
hosts. A build success alone is not a CUDA execution claim.

## Define the computation and its bounds

The input arrays are `[0,1,2,3]` and `[10,10,10,10]`, expecting
`[10,11,12,13]`. The CPU reference writes and reads these expected values,
checking their sum 46; the GPU checks every copied-back element.
Both exercise zero length as well. GPU `run 0i32` bypasses driver setup,
allocation, and launch entirely.

Kernel `add` accepts `a`, `b`, `out` views and i32 `n`. Within `tid_x < n`, it
reads both values and updates out, returning all three views on both branches.
The launch uses one block with `n` threads (here n=4); no claim is made for
sizes exceeding device block limits. DeviceView is not a race or bounds proof.
For multiple blocks, use block coordinates in the index rather than repeating
`tid_x` accesses across blocks.

## Carry status and owners together

`run` checks initialization, device lookup, and context creation before creating
resources. It creates host arrays, fills inputs, and allocates three device
owners. Allocation failure still returns a consumable invalid owner; that path
skips transfer/launch and reaches `device_free` safely. Transfer failure returns
the original owners and skips subsequent work. Typed launch returns
`((ga,gb,go,n),status)` after synchronization. Successful launch is followed by
readback, then element assertions. Each failure branch returns the same live
host/device owners with an error code.

After the last synchronous operation, all host arrays and all device owners
are freed, and context destruction is checked last. Typed launch internally
loads, looks up, and unloads the embedded module; there is no separately loaded
module owner in this example. Status codes 2/3/4/5 identify allocation/transfer/
launch/readback failures; 6 is context destruction, 7/8/9 are setup failures.
Assertion mismatch is 1. Context destroy failure is reported after resource
cleanup. Module lookup, synchronization, unload, and device free may trap under
the current contract; fatal-path cleanup is not promised. Status failures that
return normally preserve the owners as documented.

For the API read [PTX and CUDA](ch-12-ptx-and-cuda.md) and
[owned IO/PTX](reference/owned-io-ptx.md). Next, explore
[ray tracing](https://github.com/spica314/felis-lang/tree/main/projects/ray-tracing-in-one-weekend-using-ptx) or
[PLaMo](https://github.com/spica314/felis-lang/blob/main/projects/plamo-3-translate-0.8b/README.md); their larger workloads are not
prerequisites for this small example.
