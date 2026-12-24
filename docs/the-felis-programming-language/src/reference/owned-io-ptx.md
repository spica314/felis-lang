# Owned IO and CUDA/PTX

Use `neco-rs build <package>` (also `run` and `test`), or
`compile_path_to_elf`, for Felis compilation. Every loaded function is checked,
including unused functions and unselected branches. `#compile_ptx` directives in
reachable dependency library modules are registered and compiled alongside
the selected executable; the library can launch its own compiled wrapper.
The language has no reference-based source IO or PTX APIs. See [Owned values](owned-values.md) for
the ownership rules used by these interfaces.

## Host IO

Import `IO`, `FileDescriptor`, `StandardDescriptor`, and `file_descriptor_code`
from `std_core::io`, and `Result` from `std_core::result`. File descriptors are
opaque, CPU-only linear owners. Each successful open/socket/accept creates one
owner; a failed acquisition returns a negative errno with no descriptor owner.
Standard input/output/error instead provide Copy `StandardDescriptor` capabilities
with no close right. Neither type can be constructed from an integer or converted
from the other.

All calls below require `#with IO` and `<-`, except the pure code accessor.
`bytes` means an owned `Array u8 N` or `ArrayVL u8`; counts and errno are i32.

| Operation | Descriptor input | Result |
| --- | --- | --- |
| `IO::stdin`, `IO::stdout`, `IO::stderr` | none | `StandardDescriptor` |
| `IO::sys_read fd bytes length` | `FileDescriptor` | `(fd, bytes, count)` |
| `IO::sys_write fd bytes length` | `FileDescriptor` | `(fd, bytes, count)` |
| `IO::sys_write fd static_bytes length` | `FileDescriptor` | `(fd, count)` |
| `IO::sys_read fd bytes length` | `StandardDescriptor` | `(bytes, count)` |
| `IO::sys_write fd bytes length` | `StandardDescriptor` | `(bytes, count)` |
| `IO::sys_write fd static_bytes length` | `StandardDescriptor` | count |
| `IO::sys_send fd bytes length` | `FileDescriptor` | `(fd, bytes, count)` |
| `IO::sys_send fd static_bytes length` | `FileDescriptor` | `(fd, count)` |
| `IO::sys_open path flags mode` | none | `(path, Result FileDescriptor i32)` |
| `IO::socket_tcp4 ()` | none | `Result FileDescriptor i32` |
| `IO::bind_tcp4 fd a b c d port` | `FileDescriptor` | `(fd, status)` |
| `IO::connect_tcp4 fd a b c d port` | `FileDescriptor` | `(fd, status)` |
| `IO::listen fd backlog` | `FileDescriptor` | `(fd, status)` |
| `IO::accept listener` | `FileDescriptor` | `(listener, Result FileDescriptor i32)` |
| `IO::sys_close fd` | `FileDescriptor` | `Result () i32` |
| `file_descriptor_code fd` | `FileDescriptor` | `(fd, i32)` |
| `file_descriptor_code fd` | `StandardDescriptor` | i32 |
| `IO::arg index` | none | owned String |
| `IO::argc ()` | none | i32 count, including argv[0] |
| `IO::panic message`, `IO::sys_exit code` | none | does not return |

Every returning read/write/send/bind/connect/listen path returns the same owner,
including short counts, EOF and negative errno. Accept also returns the listener
on failure. Pass descriptors through loop state and return them from helpers;
unused functions and unselected arms must obey the same ownership rules.
FileDescriptor cannot be copied, implicitly dropped, or hidden in RcPayload,
LeakBox or a Copy aggregate. StandardDescriptor supports only the standard-stream
read/write entries and code accessor; close and socket operations reject it.

Close consumes the descriptor on both outcomes. Success is `Result::ok () i32 ()`;
failure is `Result::err () i32 negative_errno`. On Linux a close error can occur
after the number has been released for reuse: do not retry or recreate an owner.
There is no implicit Drop, pure Finish that closes, integer constructor, dup API,
or fatal-exit cleanup guarantee. Code access is one-way and preserves the owned
handle; it does not make a Copy alias. Closing or replacing inherited standard
streams from outside checked code is outside this ownership contract.

Read returns zero for EOF; read/write/send can return short counts or negative
`-errno`. Each low-level operation performs one syscall without EINTR retry.
Lengths must be nonnegative and at most physical capacity (StaticBytes: logical
length); invalid lengths trap before the syscall. Open returns the original path
on either outcome, checks `0 <= logical_length < capacity`, and writes its NUL
terminator before the syscall. Embedded NUL retains Linux path semantics.
Argv is copied into independent owned storage. Invalid argv indexes exit 101;
panic writes the logical StaticBytes/String bytes to stderr once and exits 101.

```felis
#let input <- IO::stdin;
#let buffer = arrayvl_new u8 4096i32;
#let (buffer, count) <- IO::sys_read input buffer 4096i32;
// Use count and consume the returned buffer on every normal path.
array_free buffer;
```

### Blocking IPv4 TCP connections and listeners

These operations target Linux x86-64 CPU. `socket_tcp4 ()` uses
AF_INET/SOCK_STREAM/protocol 0. Bind/connect accept i32 octets 0..255 and port
0..65535 and construct a fully initialized 16-byte sockaddr_in in network byte
order. Listen requires a positive backlog. Invalid arguments trap before the
syscall. Bind/connect/listen status is zero on success or negative errno; the
returned descriptor must be closed even after failure. Accept blocks, supplies
no peer address, and returns a new owner only on success.

`sys_send` uses `sendto(fd, bytes, length, MSG_NOSIGNAL, NULL, 0)`, including for
zero lengths. It suppresses SIGPIPE for that call without changing process signal
settings or `sys_write`. Returned buffers retain their storage and contents.
Non-socket descriptors return the OS error. No flags or destination address are
exposed. StandardDescriptor is not a socket capability, even if stdout happens
to be redirected to a socket.

There is no automatic close, SO_REUSEADDR, getsockname, nonblocking mode or
fatal-path cleanup. High-level `net::connect_ipv4` requires port 1..65535, reports
`TcpStage::connect`, and attempts close once after failed connect, including
EINTR. The [standard TCP helpers](standard-library.md#blocking-tcp-helpers) add
explicit retry/full-send policies. The [HTTP client](http-client.md) and
[server](http-server.md) use the same linear descriptor contract.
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
| `IO::cu_launch_typed kernel (owners_and_i32s) gx gy gz bx by bz` | `(pack, status)` |
| `IO::cu_ctx_synchronize` | status |
| `IO::cu_module_unload module` | status |
| `IO::cu_ctx_destroy_v2 context` | status |
| `IO::device_free device` | `()` |

`T` is i32, i64, u32, u64, f32, or u8. Device owners are linear, including an invalid owner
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

The kernel ABI accepts named DeviceView and primitive scalar parameters in
declaration order. Each view becomes a 64-bit device pointer; i32 dimensions
use 32-bit parameter slots. Source kernels return unit, a view, or a tuple of
views, consuming every linear view; the physical PTX entry returns void. Views move linearly through
helpers, tuple bindings, if expressions and explicit loop state/results. Host
functions cannot construct, return, store, or free views; user struct/ADT
storage for views is rejected. `device_get` and `device_set` require PTX and
return the view. Source reference types and local `#letref`/`#alloca` syntax
are rejected by the parser.

For scalar data read once, import `device_get_streaming` from `std_core::ptx`.
It has the same arguments and linear result as `device_get`. It emits the
PTX `ld.global.cs` cache hint, which favors early eviction of streaming data.
The hint leaves memory ordering unchanged. Use the ordinary load when
the same data is likely to be reused.

A DeviceView is a per-thread access capability to global device memory. It does
not establish uniqueness across threads, prevent races, add memory ordering, or
check device indexes at runtime. Kernel authors remain responsible for bounds,
launch geometry, and inter-thread access ordering. Asynchronous execution is
outside this implementation.

## Typed multiple-buffer launch

```felis
#fn add : (a : DeviceView f32) -> (b : DeviceView f32)
    -> (out : DeviceView f32) -> (n : i32)
    -> (DeviceView f32, DeviceView f32, DeviceView f32) #with PTX {
    #if i32_lt tid_x n {
        #let (a, x) <- device_get a tid_x;
        #let (b, y) <- device_get b tid_x;
        #let out <- device_set out tid_x (f32_add x y);
        (a, b, out)
    } #else { (a, b, out) }
}
#compile_ptx add #to add_ptx;
// ga, gb, and go are distinct ArrayVLPTX f32 owners.
#let ((ga, gb, go, n), status) <- IO::cu_launch_typed add
    (ga, gb, go, n) 1i32 1i32 1i32 4i32 1i32 1i32;
```

The first argument names a PTX function compiled with `#compile_ptx` in the
current package. It is a compile-time kernel selection, not a runtime handle
or a local binding. The flat tuple must match that function's parameters:
DeviceView T maps to ArrayVLPTX T, and i32/u32/u64 map to the identical host
scalar type. u32 uses a 32-bit slot and u64 a 64-bit slot; same-width signedness
is checked. Other parameter types
are rejected by this launch path. Types, count, order, and duplicate owner use
are checked before code generation. The tuple is flattened into separate CUDA
arguments; it is not passed as a PTX aggregate. Host code cannot substitute an
unrelated raw function handle for the selected kernel.

This initial path loads the selected embedded PTX module, obtains the named
function, launches on stream 0, synchronizes, and unloads the module on every
call. Module load, function lookup, synchronization, and unload failures trap;
launch status is returned with the original pack. The compiler keeps the
argument storage and pointer table valid through the driver call. Buffers are
never reallocated by launch, so weights and activation/scratch storage can
persist across calls. Repeated module loading has a performance cost; persistent
`cu_launch_typed` module caching is not provided; the explicit selected-module
path below supports caller-managed reuse. Keep input weights unchanged in kernel
code and reuse only buffers intended as output or scratch. Linear ownership
rejects passing one buffer twice; it does not establish read-only views.

Check every allocation/transfer/launch status. Free device owners after their
last synchronous use, unload explicitly loaded modules, and destroy the context
last. Context/module handles retain their copyable i64 representation, so the
caller is responsible for their lifetime and checking destroy/unload status.
The legacy `cu_launch_kernel` still accepts one device owner and a raw i64
function handle; its historical signature is unchanged.

## Device owners in host value graphs

An ordinary `ArrayVLPTX T` stays Linear when moved through tuples, nominal
structs, ADT constructors and pattern decomposition, recursive calls, or loop
state/results. A process-lifetime host array captured from a zero-argument pure
import can share such a value with an ordinary device owner. The host field
keeps its alias contract; the device field still requires exactly one explicit
`IO::device_free`. Moving or reconstructing the parent adds no retain, clone,
or implicit device release. An independent CPU `Rc` sibling keeps its own
explicit share/release contract.

`Rc` payloads cannot contain device owners or views, including through nested
tuples, structs or ADTs and in unused function signatures. Device release is
external IO, whereas an immutable CPU Rc's clone/drop callbacks do not supply a
CUDA context or an IO lifetime. The diagnostic asks for explicit
`IO::device_free`; it does not grant device ownership to a Copy pointer.
A zero-argument **pure** import cannot allocate a device by hiding CUDA IO in
its initializer. Importing an IO function names a callable function instead;
it does not establish a global device owner.

Context/module/function handles remain Copy `i64` values. Passing them through
an aggregate, capturing them, or putting their integer representation in an Rc
adds no checked relationship to a device or its context. Their creation, status
checks, synchronization, module unload and context destruction remain explicit
external IO obligations. Release device buffers before destroying their context.
The compiler does not diagnose a copied handle being destroyed twice or a
context being destroyed while a device is live. Fatal traps and driver failures
that trap do not guarantee cleanup; this is not a general CUDA lifetime proof.
CUDA native libraries require the manifest's `libc-start` mode; `kernel-start`
rejects a manifest that requests native libraries.

## Migrated consumers

The ray tracer carries framebuffer and line-buffer owners through loops. Pixel
formatting is IO-free; writes and CUDA driver operations remain IO. Its kernel
returns DeviceView on both active and out-of-image branches. GPU tests retain
the four-pixel/four-sample reference image rather than rendering the full
6016×3384, 100-sample scene.

PLaMo has a bounded Safetensors loader with a fixed weight schema and explicit
owner cleanup. See the [PLaMo project guide](https://github.com/spica314/felis-lang/blob/main/projects/plamo-3-translate-0.8b/README.md)
for checkpoint validation and GPU inference.

Unsigned `DeviceView u32/u64` and `ArrayVLPTX u32/u64` retain exact 4/8-byte
elements through allocation, device access and host/device transfers. Their
arithmetic and faults follow [numeric contracts](numeric-contracts.md).
Existing resource ownership, synchronization and failure handling apply.

### Bounded finite-file helper

`std_core::file::read_file_bytes path max_bytes` requires IO and returns the same
PathBuf with a Result of owned bytes or ReadFileError. Caller frees the returned
path and any successful array. Ordinary errors free partial storage and scratch;
an opened fd receives one close call. Invalid negative limits do not open,
open failures do not close, and EINTR/EAGAIN are returned without retry.
The exact-limit check reads one byte into scratch, so even a zero limit may
block on a non-finite input. Close has no observable status, and fatal
allocation/trap cleanup is not guaranteed. See the [complete API contract](standard-library.md#bounded-file-reading).

## Per-artifact targets and BF16 module selection

`#compile_ptx kernel #to bytes;` keeps PTX ISA 7.0 and `sm_52`.
`#compile_ptx kernel #to bytes #with sm_80;` emits PTX ISA 7.0 and
`sm_80` for that artifact alone. Explicit `sm_52` is also accepted; other names
are rejected. Both targets may coexist in one executable, including two
artifacts of the same function. The target is in each immutable PTX header.
This declaration alone does not establish warp uniformity. The BF16 MMA subset
below requires an explicit sm_80 artifact.

New CPU IO operations use private Driver output cells:

| Operation | Result | Driver call |
| --- | --- | --- |
| `IO::cu_ctx_get_device` | `(status, device i32)` | `cuCtxGetDevice` |
| `IO::cu_device_get_attribute device attribute` | `(status, value i32)` | `cuDeviceGetAttribute` |

On failure, the value/device is always -1, even if the Driver writes another
value. Attribute 75 is compute capability major; 76 is minor. Query the device
of the **current context**, rather than assuming ordinal 0 is executing the
kernel. These calls retain Driver status without interpreting errors as support.
See NVIDIA's [device API](https://docs.nvidia.com/cuda/cuda-driver-api/group__CUDA__DEVICE.html)
and [context API](https://docs.nvidia.com/cuda/cuda-driver-api/group__CUDA__CTX.html).

`std_core::cuda::load_bf16_module scalar candidate mode` is an IO operation for
session preparation, before any launch. Its `Bf16Mode` is `scalar`, `automatic`,
or `tensor_core`. The scalar artifact must begin with the compiler's exact
PTX 7.0/sm_52 header, the candidate with PTX 7.0/sm_80. A short or mismatched
selected artifact returns `Bf16LoadError::invalid_artifact` before module load.
This checks the declared requirement, not arbitrary PTX instruction semantics.

Automatic mode queries the current context's device and both capability fields.
It considers the candidate only after successful queries with major >= 8 and
minor in 0..9. Unknown, failed, malformed or older capabilities select scalar;
`Bf16Fallback` preserves query stage/status or actual capability. Query
stages are 0 (current context), 1 (major) and 2 (minor). A failed
candidate load falls back only for Driver errors 209 (no binary for GPU),
218 (invalid PTX), or 222 (unsupported PTX version). Its original status is
preserved by `incompatible_ptx`. Other load errors, including allocation failure,
are returned without retry. Scalar load failure is returned separately.
Forced Tensor Core mode returns the query, unsupported-capability or load error
and never silently selects scalar. Scalar mode does not query capability or
load the candidate. Hardware capability alone does not establish Driver PTX
compatibility; the successful JIT load is a separate boundary.

Success returns `Result::ok Bf16Module Bf16LoadError selection` where selection
contains `module`, `tensor_core`, and `fallback`. The caller owns the successful
module cleanup obligation: look up functions only after success, unload the
module after the last synchronous use, free device buffers, then destroy the
context. Failed loads publish no usable module. No module is allocated by the
selector before a supported candidate or scalar path is chosen.

To launch from that selected module, first call `IO::cu_module_get_function`,
check status, then use:

```felis
#let (pack, status) <- IO::cu_launch_loaded kernel function
    (device, n) gx gy gz bx by bz;
```

`kernel` is a compiled PTX declaration giving the same flat argument contract
as `cu_launch_typed`. `function` is an i64 Driver handle. The new entry does
not load, look up, or unload a module; it validates pack types and Linear owner
use, launches on stream 0 and synchronizes before returning `(pack, status)`.
Existing `cu_launch_typed` retains its automatic load/lookup/unload behavior.
A raw handle does not encode declaration identity, target or context affinity:
the caller must obtain it from the selected module for the named signature,
keep that context current, and keep the module alive through synchronization.
This is the same explicit handle responsibility as the existing raw CUDA API;
no general CUDA lifetime proof or safe arbitrary-handle conversion is claimed.
Never retry a failed launch on scalar using possibly modified state. The
selector performs no execution-time fallback and must not be used to recover
an already failed asynchronous session. Fatal synchronization/free errors keep
the existing cleanup limitations. BF16 arithmetic kernels and model-specific shape and performance policies
are outside this selection layer.

### Three loaded kernels in one stream

```felis
#let (pack, status) <- IO::cu_launch_loaded_sequence3 first second third
    first_handle second_handle third_handle (device, n) gx1 gx2 gx3 bx by bz;
```

The three compiled declarations must accept the same flat parameter types.
Each phase has its own grid X dimension. Grid Y and Z are 1 and the block
dimensions are shared. The three launches use stream 0 and the same owner pack.
The pack is returned after one context synchronization. If a launch returns a
nonzero status, later launches are skipped and synchronization drains earlier
work before returning that launch status. Each handle and its module must stay
valid in the current context until the sequence returns.

`IO::cu_launch_loaded_sequence7`, `IO::cu_launch_loaded_sequence9` and
`IO::cu_launch_loaded_sequence10` accept the indicated number of declarations,
corresponding handles and grid X dimensions. They use one shared owner pack
and common block X/Y/Z dimensions with the same stream and error rules.

## CPU return and PTX boundary

CPU functions may use `#return value;` after sequencing required IO with `<-`.
The statement itself adds no IO effect and inserts no cleanup. PTX functions
reject it during source validation, with the function and source range in the
diagnostic; existing PTX tail expressions and loop controls remain supported.

## Vector device access

`std_core::ptx::device_get_v4 view index` returns the view and a tuple of
four consecutive elements. `device_set_v4 view index values` stores the
four-element tuple and returns the view. Both use a `DeviceView` of `i32`,
`u32`, or `f32` and preserve the element bits.

These per-thread operations emit `ld.global.v4.b32` and `st.global.v4.b32`.
The caller provides a 16-byte-aligned base address, an index that is a
multiple of four, and four accessible elements. The index counts elements.

The two-element variants `device_get_v2` and `device_set_v2` use pairs
and emit `ld.global.v2.b32` and `st.global.v2.b32`. They require an
8-byte-aligned base, an even element index and two accessible elements.

## Floating-point maximum

`std_core::ptx::max_f32 a b` takes two `f32` values in PTX and returns an
`f32`. It emits `max.f32` with the instruction's signed-zero and NaN
semantics. A single NaN yields the other operand. This can differ from a
comparison followed by conditional selection.

## Approximate floating-point operations

`std_core::ptx::exp2_approx_f32 value` takes and returns an `f32` in PTX.
`std_core::ptx::div_approx_f32 numerator denominator` takes two `f32` values
and returns an `f32`. These emit `ex2.approx.f32` and `div.approx.f32`
respectively and use the instructions' precision and special-value behavior.

## Warp shuffle

`std_core::ptx::warp_shuffle_xor_f32 value lane_mask` exchanges the bit pattern
of an `f32` within one warp. Each lane reads the value of its lane ID XOR the
low five bits of the `i32` mask. The generated `shfl.sync.bfly.b32` names
all 32 lanes. The verifier enforces the warp collective control rules described
below, including when the shuffle appears in a helper.

Shuffle kernels support both `sm_52` and `sm_80`. They use a fixed block of
`(32,1,1)` by default. Use `#block_x` to select a multiple of 32 through 1024.
Typed launches and the emitted kernel enforce the same dimensions.

## BF16 warp MMA

`std_core::ptx::mma_bf16 a b c` is PTX-only and returns four F32 values.
A is `(u32,u32,u32,u32)`, B is `(u32,u32)`, and C/result are
`(f32,f32,f32,f32)`. Ordinary tuple construction/destructuring provides the
fragment interface. `std_core::ptx::lane_id : i32` reads the hardware lane ID.
These numeric Copy values confer no DeviceView or host allocation ownership.
CPU calls, incorrect tuple widths/types and owner operands are rejected,
including unused function bodies.

The operation emits `mma.sync.aligned.m16n8k16.row.col.f32.bf16.bf16.f32`.
The packed low/high 16-bit halves represent successive BF16 elements, without
conversion. The caller chooses any F32-to-BF16 rounding before packing.
For lane `l`, let `g=l/4`, `t=l%4`. Number the unpacked A elements 0..7:
A[i] maps to row `g + (8 if i%4>=2 else 0)`, column
`2*t+i%2+(8 if i>=4 else 0)`. B[i], i=0..3, maps to row
`2*t+i%2+(8 if i>=2 else 0)`, column `g`. C/D[i], i=0..3,
maps to row `g+(8 if i>=2 else 0)`, column `2*t+i%2`.
See the [NVIDIA fragment specification](https://docs.nvidia.com/cuda/archive/11.8.0/parallel-thread-execution/index.html#warp-level-matrix-fragment-mma-16816-float).
For this BF16 instruction, PTX specifies multiplication at the operand precision
and accumulation with at least single precision. Reduction order, rounding and
subnormal-input handling are unspecified. Felis adds no scalar-FMA equivalence
or extra rounding guarantee.
Nonfinite values retain hardware semantics; NaN payloads are not guaranteed.
The focused reference checks exact representable finite sums and nonfinite
classification, not arbitrary floating-point error bounds.

The verifier derives uniform values from scalar kernel arguments, constants,
block IDs (`ctaid_*`), block dimensions (`ntid_*`), and pure arithmetic,
comparisons, conversions and aggregates of uniform values. The
`std_core::ptx::warp_index : i32` builtin gives the CTA-local index of a warp
in linear CUDA thread order (x first). It is uniform for MMA, `ldmatrix`, and
warp shuffles, but varies between warps for `block_barrier`. Thread/lane IDs,
device loads and unsupported operations are varying. Uniformity is a conservative
whole-value property: projecting a tuple with a varying field does not recover
uniformity. Block parameters, including loop-carried values, satisfy a finite
fixed-point equation over all incoming edges. A varying choice between different
values makes the resulting phi varying even when both operands are uniform.
Unknown values never justify collective control.

Warp-uniform branches and loops may contain MMA. All lanes in each warp
execute the same dynamic collective sequence. This admits runtime K tile loops
without unrolling. A lane-varying branch is accepted only when every path
reaches a common merge through an acyclic region without a warp collective,
early return, trap, or a call that can loop or execute a warp collective. This provides guarded load/store
helpers for tail tiles: invalid lanes skip the access, supply zero fragments and
rejoin before MMA. It does not permit a load outside the caller's valid allocation
followed by selecting zero. Raw pointer validity, nonnegative dimensions and
nonoverflowing indices remain caller obligations.

Nonrecursive helpers are analyzed with each call's actual uniform/varying
argument facts; the cache key includes that vector. Their result facts feed the
caller. A proof from a uniform caller cannot justify a varying caller. Explicit
traps and operations that lower to conditional traps (currently unsigned
integer division/remainder) remain outside the collective subset. A varying
loop, asymmetric break/continue, early exit or collective under control that
varies within its participant group is rejected with source origin. Finite branch helpers may run inside a divergent region;
helpers with loops are restricted to uniform control.

All functions are structurally verified before this interprocedural check.
Ownership checks still enforce each DeviceView's consumption and return across
branches and loops. After helper expansion the common verifier and emitter check
participation again. No optimizer may treat MMA as a movable pure scalar
operation: its canonical IR effect remains external. This analysis is not a
termination proof for uniform loops.

MMA artifacts require PTX 7.0/sm_80. Their default block shape is exactly
`(32,1,1)`. An artifact declaration can select a different fixed width with
`#compile_ptx kernel #to bytes #with sm_80 #block_x 128;`. Valid widths are
multiples of 32 from 32 through 1024. The other block dimensions are 1 and grid
dimensions may vary. An artifact without a warp collective rejects a `#block_x` declaration.
Artifacts for the same MMA function must agree on its fixed block width.
Each warp runs an independent MMA. The verifier requires uniform participation
within each warp. Block barriers still require uniform participation across
the entire block.

Both typed launch forms check dynamic block dimensions **before** any
Driver launch (and before automatic module load for `cu_launch_typed`). Failure
traps with the existing fatal-cleanup boundary. Artifact metadata carries this
requirement into host lowering. The kernel independently checks all three uniform
`%ntid` dimensions before any source instruction and traps on mismatch; its
`.maxntid` also limits the compiled block size. A `.reqntid` declaration
alone is not used as validation. This protects the collective even for raw Driver
calls, but does not validate arbitrary raw pointers or provide a new CUDA lifetime
guarantee. Tail tiles supply zero packed inputs without dropping lanes.

Other PTX kernels retain their existing target, registers, ABI and launch rules.
MMA support adds no scalar BF16 type or automatic performance selection. Static shared storage and block barriers have a separate contract
below. Lean models do
not prove warp execution, MMA numerics, or CUDA Driver behavior.
The [straight-line fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/ptx-bf16-mma/main.fe),
[runtime-shape fixture](https://github.com/spica314/felis-lang/blob/main/tests/ptx-mma-uniform.fe) and
[verification commands](https://github.com/spica314/felis-lang/blob/main/tests/README.md#bf16-warp-mma) exercise this subset.

Static CTA-local storage, typed shared access, block barriers and caller obligations
are documented in [Static shared memory and block synchronization](ptx-shared-memory.md).
