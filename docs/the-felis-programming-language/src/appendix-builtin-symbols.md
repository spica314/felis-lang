# Appendix: Builtin Symbols

Builtin symbols are compiler-provided values exposed through `#bind_builtin`
in `std_core`. Import them through the documented module paths. This appendix
summarizes the central types; the complete public library APIs are documented in
[Standard Library Surface](reference/standard-library.md),
[Owned values](reference/owned-values.md), and
[Owned IO and CUDA/PTX](reference/owned-io-ptx.md).

## Types and Effects

| Symbol | Description |
| --- | --- |
| `i32`, `i64`, `u32`, `u64`, `f32`, `u8`, `bool` | Primitive numeric and boolean types. |
| `never` | Uninhabited CPU function result; import `std_core::primitive::never::never`. |
| `Array T N`, `ArrayVL T` | Linear CPU array owners. |
| `ArrayVLPTX T` | Owned CUDA device buffer used at the host boundary. |
| `DeviceView T` | Linear per-thread view used inside PTX functions. |
| `StaticBytes` | Immutable, copyable bytes with program lifetime. |
| `Rc T` | Explicit, linear handle for immutable shared payloads. |
| `IO` | Effect required for external IO and CUDA driver operations. |
| `PTX` | Effect required for PTX functions. |

## Arrays and Device Access

`std_core::primitive::array` exports `array_new`, `arrayvl_new`, `array_get`,
`array_set`, `array_len`, `array_clone`, `array_free`, and `arrayvl_resize`.
These operations use owner-returning contracts and do not require IO. See
[Owned values](reference/owned-values.md#owned-array-api).

`std_core::ptx` exports `DeviceView`, `device_get`, and `device_set`. A device
read returns `(view, element)`; a device write returns the updated view.

## Primitive Operations

`std_core::primitive::i32`, `i64`, `u32`, `u64`, `f32`, `u8`, and `bool` export their arithmetic,
comparison, and conversion functions. The `ctaid_*`, `ntid_*`, and `tid_*`
special-register functions are available in PTX functions.

## IO and CUDA

`std_core::io::IO` exposes owner-returning buffer operations, owned path opening,
argument copies, panic, process exit, and CUDA driver operations. CUDA out
pointers remain inside compiler-generated ABI shims. See
[Owned IO and CUDA/PTX](reference/owned-io-ptx.md) for signatures, error results,
transfer bounds, and synchronization.

`IO::sys_send fd bytes length` performs a single socket send with
`MSG_NOSIGNAL` on Linux x86-64 CPU, returning the buffer owner and raw count
(or just the count for StaticBytes). It requires IO and does not retry.

`IO::cu_launch_typed` selects a named `#compile_ptx` kernel and accepts a flat
pack of device owners and i32 dimensions, returning the pack and launch status.
`IO::cu_module_unload` and `IO::cu_ctx_destroy_v2` return driver status for
explicit cleanup after the last synchronous use.

## LeakBox and shared-array access

`std_core::primitive::leak_box` exports `LeakBox`, `leak_box_new`, and
`leak_box_read`. Its immutable allocations intentionally persist; only the
handle is Copy. `std_core::primitive::rc` exports Rc new/share/read/release,
`rc_read_shared` and the compiler-owned `RcPayload` constraint;
`rc_read:ConcreteType` bindings support eligible immutable payloads containing
child Rc owners. Arrays additionally export explicit `array_share_get` and
`array_share_clone`; vectors export `vec_share_get` and `vec_share_copy_into`.

`std_core::Clone` and `std_core::Copy` are standard compile-time contracts,
not runtime dictionary values. Vec, String, PathBuf, Option, and Result are
public library definitions rather than a claim that every such value is a
primitive builtin. An exported name alone does not establish an admissible
payload or target; use the [feature boundaries](appendix-feature-boundaries.md)
and linked API tables before generalizing an example.

The unsigned modules export `uN_add/sub/mul/div/mod/xor/shl/shr`,
`uN_eq/lt/lte/gt/gte`, and conversions `{dest}_from_{source}` between u32/u64
and other integer types. Identity and unsigned/f32 conversions are unavailable.
[Numeric contracts](reference/numeric-contracts.md) describe widths and failures.

The IO binding also exposes CPU-only blocking IPv4 TCP setup:
`IO::socket_tcp4 () -> Result FileDescriptor i32`,
`IO::bind_tcp4 fd a b c d port -> (FileDescriptor, i32)`,
`IO::connect_tcp4 fd a b c d port -> (FileDescriptor, i32)`,
`IO::listen fd backlog -> (FileDescriptor, i32)`,
and `IO::accept fd -> (FileDescriptor, Result FileDescriptor i32)` (all require IO and `<-`).
Octets must be 0..255, port 0..65535, and backlog positive; violations trap.
Acquisition errors carry negative errno without an owner. Other operations
return the original descriptor alongside status. Close consumes the owner and
returns `Result () i32`; it never retries or reissues a handle. Standard streams
use Copy StandardDescriptor with no close or socket rights. See [Owned IO](reference/owned-io-ptx.md#blocking-ipv4-tcp-connections-and-listeners) for
byte order, cleanup, and blocking constraints.


`std_core::owned_slots` はCPU専用のopaqueな `OwnedSlots T` とnew/len/take/put/
free_emptyを公開します。内部のoccupied/take_full/put_empty primitiveは型付きownerを
消費・返却し、空/満の前提違反でtrapします。source参照や暗黙Dropは提供しません。


A never result promises that a helper has no normal return. Bind it directly with
`#bind_builtin "never" #as Bottom;`, or import the standard `never` name, then
write `#fn forever : (u:()) -> Bottom { #loop { () } }`. The body is checked even
when unused, and calls propagate non-returning control flow. Ordinary never
calls require other Linear owners to be consumed first; IO sequencing is still
explicit. PTX never signatures and runtime storage containing never are not
supported. See [the full contract](reference/declaration-forms.md#explicit-never-type).
