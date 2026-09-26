# PTX and CUDA

External CUDA operations use the IO effect. CUDA host functions return status
and output values as tuples, with ABI output pointers confined to compiler
shims. Device buffers are owned values; transfers and kernel launches return
the owners they consume. The host API contract and synchronization behavior are
documented in [Owned IO and CUDA/PTX](../../owned-io-ptx.md).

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
