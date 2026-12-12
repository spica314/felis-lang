# PTX and CUDA

External CUDA operations use the IO effect. CUDA host functions return status
and output values as tuples, with ABI output pointers confined to compiler
shims. Device buffers are owned values; transfers and kernel launches return
the owners they consume. The host API contract and synchronization behavior are
documented in [Owned IO and CUDA/PTX](reference/owned-io-ptx.md).

## DeviceView in PTX

A PTX function receives a `DeviceView T`, a per-thread capability to access one
device buffer. `device_get` returns `(view, element)` and `device_set` returns
the updated view. Move the view through helpers, branches, and loop state:

```felis
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_get;
#use std_core::ptx::device_set;
#use std_core::ptx::tid_x;
#use std_core::primitive::i32::i32_add;

#fn increment : (view : DeviceView i32) -> DeviceView i32 #with PTX {
    #let (view, current) <- device_get view tid_x;
    device_set view tid_x (i32_add current 1i32)
}
```

`#compile_ptx` produces StaticBytes. The generated kernel entry receives the
device pointer, constructs the view, calls the source function, and consumes the
returned view. A DeviceView cannot be constructed or stored in host code. The
view does not enforce bounds or prevent races between GPU threads.

Source reference types, `#letref`, and `#alloca` are rejected in PTX and CPU
source. Internal compiler storage and CUDA ABI shim pointers are implementation
details and are not Felis reference values.

## Multiple buffers and dimensions

A compiled kernel can receive several named DeviceView parameters and i32
sizes. `IO::cu_launch_typed kernel (a, b, out, n) gx gy gz bx by bz` checks the
flat pack against the named compiled kernel and returns `(pack, status)` after
synchronization. Return the views as a tuple from the PTX function. Each view
retains its own device pointer through helpers, branches, and loop state.
The existing single-buffer `IO::cu_launch_kernel` remains available. See the
[typed launch contract](reference/owned-io-ptx.md#typed-multiple-buffer-launch)
and the [host/device fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-host-device/src/main.fe)
for a complete bounds-guarded addition kernel and host transfers.

## A small complete host/device example

[Host and Device Practice](practice-05-host-and-device.md) provides a guarded
integer addition kernel with three views and an i32 size, a CPU reference, and
complete host ownership tracking. Zero length bypasses allocation and launch.
The host checks allocation/transfer/launch status, uses synchronous readback,
frees all device and host owners, and destroys the context last. Typed launch
loads and unloads its embedded module internally. Module lookup, synchronization,
unload, and free failures can trap: no fatal-path cleanup guarantee is implied.

PTX generation is a separate check from running the CUDA ELF. A successful
build does not locate `libcuda.so.1` or prove a device is usable. CPU runtime ADT
`#match`, Rc, LeakBox, and host arrays do not become valid device code merely
by adding `#with PTX`. A view does not check indexes or prove race freedom;
this example uses one block and one thread per element, with an explicit guard.
For larger grids, account for block coordinates in the index.
