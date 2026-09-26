# Owned IO and CUDA/PTX

Use `neco-rs build <package>` (also `run` and `test`), or
`compile_path_to_elf`, for Felis compilation. Every loaded function is checked,
including unused functions and unselected branches. The language has no
reference-based source IO or PTX APIs. See [Owned values](owned-values.md) for
the ownership rules used by these interfaces.

## Host IO

Import `IO`, `FileDescriptor`, and `file_descriptor_code` from `std_core::io`;
use `std_core::string` and `std_core::path` for String and PathBuf.

| Operation | Result |
| --- | --- |
| `IO::stdin`, `IO::stdout`, `IO::stderr` | copyable FileDescriptor |
| `IO::sys_read fd bytes length` | `(bytes, count)` |
| `IO::sys_write fd bytes length` | `(bytes, count)` |
| `IO::sys_write fd static_bytes length` | count |
| `IO::sys_open path flags mode` | `(path, FileDescriptor)` |
| `IO::sys_close fd` | `()` |
| `IO::arg index` | owned String |
| `IO::panic message` | does not return |

These operations require `#with IO` and `<-` bindings. Byte buffers are owned
`Array u8 N` or `ArrayVL u8`; both read and write consume and return the owner.
The scalar result is i32. A single Linux syscall is performed: read returns
zero for EOF, read/write may return a short count, and negative results are
`-errno`. Failed open returns the original path and a descriptor containing the
negative syscall result; `file_descriptor_code fd` exposes that copyable i32
without IO. Test it before using the descriptor. Close retains the existing
copyable descriptor contract and discards the close status; file resources are
not linearized by this change.

```felis
#let fd <- IO::stdin;
#let buffer = arrayvl_new u8 4096i32;
#let (buffer, count) <- IO::sys_read fd buffer 4096i32;
// Inspect count, then use or free the returned owner on every normal path.
array_free buffer;
```

IO lengths must be nonnegative and at most the buffer's capacity (StaticBytes:
logical length). Invalid lengths trap before the syscall. Open checks the
PathBuf's logical length against its storage and writes its terminating NUL
before passing the private pointer to the kernel. Embedded NUL retains Linux
path semantics. argv is copied into independent owned storage; modifying or
freeing the String does not modify argv. Invalid argv indexes retain runtime
exit status 101. Panic accepts StaticBytes or an owned String, writes the bytes
to stderr once, and exits 101. Non-returning failures do not promise cleanup.

## CUDA ABI and ownership

CUDA operations remain IO. Driver out pointers address compiler-owned temporary
slots and never appear as source references or `#alloca`. Output slots are
initialized before each call and reset on failure, even if the driver wrote
before returning an error. CUdevice failure is -1; context/module/function
failure is 0. Status is the CUDA i32 result (zero means success).

| Operation | Result |
| --- | --- |
| `IO::cu_init flags` | status |
| `IO::cu_device_get ordinal` | `(status, device i32)` |
| `IO::cu_ctx_create_v2 flags device` | `(status, context i64)` |
| `IO::cu_module_load_data static_ptx` | `(status, module i64)` |
| `IO::cu_module_get_function module static_name` | `(status, function i64)` |
| `IO::arrayvlptx_new T length` | `(status, ArrayVLPTX T)` |
| `IO::arrayvl_to_ptx host device length` | `(host, device, status)` |
| `IO::arrayvl_from_ptx device host length` | `(device, host, status)` |
| `IO::cu_launch_kernel function device gx gy gz bx by bz` | `(device, status)` |
| `IO::cu_ctx_synchronize` | status |
| `IO::device_free device` | `()` |

`T` is i32, i64, f32, or u8. Device owners are linear, including an invalid owner
returned by allocation failure. The invalid owner has a null internal pointer;
free consumes it without calling the driver. Transferring or launching with it
traps. Negative allocation lengths trap; zero-byte allocation retains the CUDA
error result. Transfer lengths are checked against both owners before the call.

Transfer and launch wait with `cuCtxSynchronize` before returning ownership,
including when the preceding call reported an error. Synchronization failure
traps instead of exposing a possibly in-use owner. Device free failure also
traps. No implicit cleanup, concurrent reuse, stream argument, asynchronous
API, or in-flight token is provided. Launch uses stream 0 and no dynamic shared
memory. This makes launch synchronous and may reduce overlap and throughput
compared with the old API; context-wide synchronization can also wait for other
work in the same context. The external CUDA C ABI is unchanged.

## DeviceView and kernel entry

Import `DeviceView`, `device_get`, and `device_set` from `std_core::ptx`.
`#compile_ptx` produces immutable, copyable StaticBytes, including a private
terminating NUL outside its logical length.

```felis
#fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {
    #let (view, old) <- device_get view tid_x;
    #let view <- device_set view tid_x (i32_add old 1i32);
    view
}
#compile_ptx kernel #to kernel_ptx;
```

The initial kernel ABI accepts one device array. The generated `.entry` receives
its pointer, supplies a view to the source kernel, and consumes the returned
view; the physical PTX entry still returns void. Views move linearly through
helpers, tuple bindings, if expressions and explicit loop state/results. Host
functions cannot construct, return, store, or free views; user struct/ADT
storage for views is rejected. `device_get` and `device_set` require PTX and
return the view. Source reference types and local `#letref`/`#alloca` syntax
are rejected by the parser.

A DeviceView is a per-thread access capability to shared device memory. It does
not establish uniqueness across threads, prevent races, add memory ordering, or
check device indexes at runtime. Kernel authors remain responsible for bounds,
launch geometry, and inter-thread access ordering. Multiple buffers and
asynchronous execution are outside this implementation.

## Migrated consumers

The ray tracer carries framebuffer and line-buffer owners through loops. Pixel
formatting is IO-free; writes and CUDA driver operations remain IO. Its kernel
returns DeviceView on both active and out-of-image branches. GPU tests retain
the four-pixel/four-sample reference image rather than rendering the full
6016×3384, 100-sample scene.

GPT-2 currently reads only the first eight bytes of a safetensors file and checks
the existing header-length value. It frees path/string/buffer storage and rejects
short reads. The standard safetensors header helper also consumes an owned path
and returns a `Result`; neither path loads model tensors or runs inference.
