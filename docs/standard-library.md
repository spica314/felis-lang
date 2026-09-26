# Standard Library Surface

The ordinary compiler path uses [owned IO and CUDA/PTX](owned-io-ptx.md),
including IO tuple results and linear DeviceView kernels. Arrays, Vec, String,
and PathBuf use explicit owner-returning operations. See [Owned CPU values](owned-values.md)
and the [migration guide](migrate-to-owned-values.md) for the ownership rules.

This document records the currently documented public surface of the Felis
standard library.

## Workspace Layout

The standard library is now split into two workspace packages:

- [`std/std_core/`](../std/std_core/)
- [`std/std_math/`](../std/std_math/)

`std_core` exposes `primitive`, `io`, `path`, `string`, `option`, and `result`.

`std_math` exposes `math`.

## Value-based memory operations

Array allocation, reads, writes, resizing, cloning, and freeing are pure memory
operations and do not require IO. Reads return the owner and value; updates
return the new owner. IO calls still require `#with IO` and `<-`.

For example, the next Vec capacity is selected without a temporary reference:

```felis
#let next_capacity : i32 = #if i32_gt capacity 0i32 {
    i32_mul capacity 2i32
} #else {
    1i32
};
```

The Rust bootstrap checks ownership across functions, aggregates, branches,
loops, IO, and PTX in the current compiler path.

## Primitive Module

The `primitive` branch exposes compiler-provided builtin bindings as ordinary
source-level symbols.

[`std/std_core/src/primitive/array.fe`](../std/std_core/src/primitive/array.fe)
currently re-exports:

- `Array`
- `ArrayVL`
- `ArrayVLPTX`
- `array_new`
- `arrayvl_new`
- `array_get`
- `array_set`
- `array_len`
- `array_clone`
- `array_free`
- `arrayvl_resize`

[`std/std_core/src/primitive/vec.fe`](../std/std_core/src/primitive/vec.fe)
currently re-exports:

- `Vec`
- `vec_arrayvl`
- `vec_capacity`
- `vec_len`
- `vec_get`
- `vec_set`
- `vec_push`

[`vec.fe`](../std/std_core/src/primitive/vec.fe)
exports `Vec`, `vec_new`, `vec_arrayvl`, `vec_capacity`, `vec_len`, `vec_get`,
`vec_set`, `vec_push`, `vec_copy_into`, and `vec_free`. Read calls return the
vector with the scalar result; update calls return the new vector. The owned
implementation supports the current scalar array element types.

[`string.fe`](../std/std_core/src/primitive/string.fe) exports
`String`, `string_new`, `string_from_vec`, `string_from_arrayvl`,
`string_with_len`, `string_as_vec`, `string_as_arrayvl`, `string_len`,
`string_capacity`, `string_get_u8`, `string_set_u8`, `string_push_u8`, and
`string_free` in the standard compiler path. It also exports `string_from_static`,
`string_substring`, `string_copy_from_string_range_into`,
`string_copy_from_vec_range_into`, `mark_string_eq`, `mark_string_span_eq`,
`mark_string_starts_with`, `mark_string_starts_with_at`, and `string_scan_u8`.
These return all input owners and require no IO. See [Owned CPU values](owned-values.md)
for bounds, capacity, and result contracts.

`std_core::primitive::static_bytes` exports `StaticBytes`, `static_bytes_len`,
and `static_bytes_get`. `std_core::primitive::rc` exports explicit `Rc`,
`rc_new`, `rc_share`, `rc_read`, and `rc_release`. Both are supported in owned
compilation units. The independent owned JSON entry is `std_json`, whose
`json_parse` returns the source with `Result (Rc Json) JsonParseError`. Its
`json_read`, `json_string_read`, `json_array_read`, and `json_object_read`
explicitly retain child handles.

[`path.fe`](../std/std_core/src/primitive/path.fe) exports
`PathBuf`, `pathbuf_new`, `pathbuf_push`, `pathbuf_pop`, and `pathbuf_free` in
owned compilation units. Push returns both the updated path and its input
string; pop preserves the terminating NUL.

[`std/std_core/src/primitive/bool.fe`](../std/std_core/src/primitive/bool.fe)
currently re-exports:

- `bool`
- `true`
- `false`
- `bool_and`
- `bool_or`
- `bool_not`

[`std/std_core/src/primitive/f32.fe`](../std/std_core/src/primitive/f32.fe)
currently re-exports:

- `f32`
- `f32_add`
- `f32_sub`
- `f32_mul`
- `f32_div`
- `f32_sqrt`
- `f32_eq`
- `f32_lte`
- `f32_lt`
- `f32_gte`
- `f32_gt`
- `f32_from_i32`
- `f32_from_i64`
- `f32_from_u8`

[`std/std_core/src/primitive/i32.fe`](../std/std_core/src/primitive/i32.fe)
currently re-exports:

- `i32`
- `i32_add`
- `i32_sub`
- `i32_mul`
- `i32_div`
- `i32_mod`
- `i32_xor`
- `i32_shl`
- `i32_shr`
- `i32_eq`
- `i32_lte`
- `i32_lt`
- `i32_gte`
- `i32_gt`
- `i32_from_u8`
- `i32_from_i64`
- `i32_from_f32`

[`std/std_core/src/primitive/i64.fe`](../std/std_core/src/primitive/i64.fe)
currently re-exports:

- `i64`
- `i64_add`
- `i64_sub`
- `i64_mul`
- `i64_div`
- `i64_mod`
- `i64_eq`
- `i64_lte`
- `i64_lt`
- `i64_gte`
- `i64_gt`
- `i64_from_i32`
- `i64_from_u8`
- `i64_from_f32`

[`std/std_core/src/primitive/u8.fe`](../std/std_core/src/primitive/u8.fe)
currently re-exports:

- `u8`
- `u8_add`
- `u8_sub`
- `u8_mul`
- `u8_div`
- `u8_mod`
- `u8_eq`
- `u8_lte`
- `u8_lt`
- `u8_gte`
- `u8_gt`
- `u8_from_i32`
- `u8_from_i64`
- `u8_from_f32`

## IO Module

The `io` branch exposes the builtin `IO` effect as an ordinary public symbol.

[`std/std_core/src/io.fe`](../std/std_core/src/io.fe) currently re-exports:

- `IO`
- `FileDescriptor`

The `hello-world` testcase shows this binding being imported as
`std_core::io::IO` and used in a function declaration with `#with IO`. In this
context, `#with` attaches an Algebraic Effects `Effect` to the function
declaration.

## PTX Module

[`std/std_core/src/ptx.fe`](../std/std_core/src/ptx.fe) exposes the PTX effect
and special-register helpers used by GPU fixtures:

- `PTX`
- `ctaid_x`
- `ctaid_y`
- `ctaid_z`
- `ntid_x`
- `ntid_y`
- `ntid_z`
- `tid_x`
- `tid_y`
- `tid_z`

## Path Module

[`std/std_core/src/path.fe`](../std/std_core/src/path.fe) exposes the builtin
`PathBuf` type and helper functions for NUL-terminated path buffers:

- `PathBuf`
- `pathbuf_new`
- `pathbuf_push`
- `pathbuf_pop`

## String Module

[`std/std_core/src/string.fe`](../std/std_core/src/string.fe) defines a public
`String` type backed by `Vec u8` and currently re-exports:

- `String`
- `string_from_vec`
- `string_from_arrayvl_parts`
- `string_with_len`
- `string_copy_from_vec_range_into`
- `string_copy_from_string_range_into`
- `string_copy_from_string_range`
- `string_as_vec`
- `string_as_arrayvl`
- `string_len`
- `string_capacity`
- `string_get_u8`
- `string_set_u8`
- `string_push_u8_unchecked`
- `mark_string_eq`
- `mark_string_span_eq`
- `mark_string_starts_with`
- `mark_string_starts_with_at`

## Option And Result

[`std/std_core/src/option.fe`](../std/std_core/src/option.fe) defines a public
generic `Option` type with the public constructors:

- `some`
- `none`

[`std/std_core/src/result.fe`](../std/std_core/src/result.fe) defines a public
generic `Result` type with the public constructors:

- `ok`
- `err`

## Mathematics Modules

The `math` branch currently exposes `nat` and `eq`.

### Natural Numbers

[`std/std_math/src/math/nat/nat.fe`](../std/std_math/src/math/nat/nat.fe)
defines a public type
`Nat` with the public constructors:

- `zero`
- `succ`

[`std/std_math/src/math/nat/nat_add.fe`](../std/std_math/src/math/nat/nat_add.fe)
defines:

- `nat_add`
- `nat_add_zero_x_eq_x`
- `nat_add_x_zero_eq_x`

These declarations show that the standard library surface is not limited to
primitive bindings. It can also expose ordinary functions and proof-oriented
artifacts as public symbols.

The declaration forms used for these exports are summarized in
[`docs/declaration-forms.md`](./declaration-forms.md).

### Equality

[`std/std_math/src/math/eq/eq.fe`](../std/std_math/src/math/eq/eq.fe) defines
a public proposition `Eq[u]` with the public constructor:

- `eq_refl`

## Package-Qualified References Inside `std`

Standard library modules may reference each other through package-qualified
paths rooted at `#package::`.

For example,
[`std/std_math/src/math/nat/nat_add.fe`](../std/std_math/src/math/nat/nat_add.fe)
imports `Eq` and `Nat` through fully qualified package paths before re-exported
definitions depend on them.
