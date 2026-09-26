# Appendix: Builtin Symbols

Builtin symbols are compiler-provided values exposed through `#bind_builtin`
in `std_core`. Import them through the documented module paths. This appendix
summarizes the central types; the complete public library APIs are documented in
[Standard Library Surface](../../standard-library.md),
[Owned values](../../owned-values.md), and
[Owned IO and CUDA/PTX](../../owned-io-ptx.md).

## Types and Effects

| Symbol | Description |
| --- | --- |
| `i32`, `i64`, `f32`, `u8`, `bool` | Primitive numeric and boolean types. |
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
[Owned values](../../owned-values.md#owned-array-api).

`std_core::ptx` exports `DeviceView`, `device_get`, and `device_set`. A device
read returns `(view, element)`; a device write returns the updated view.

## Primitive Operations

`std_core::primitive::i32`, `i64`, `f32`, `u8`, and `bool` export their arithmetic,
comparison, and conversion functions. The `ctaid_*`, `ntid_*`, and `tid_*`
special-register functions are available in PTX functions.

## IO and CUDA

`std_core::io::IO` exposes owner-returning buffer operations, owned path opening,
argument copies, panic, process exit, and CUDA driver operations. CUDA out
pointers remain inside compiler-generated ABI shims. See
[Owned IO and CUDA/PTX](../../owned-io-ptx.md) for signatures, error results,
transfer bounds, and synchronization.
