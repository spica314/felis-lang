# Arrays, ArrayVL, and Strings

Arrays and strings are owned values. Creating or updating local storage does not
require IO. External communication with files, terminals, or CUDA does require
IO; see [Functions and IO](ch-05-functions-and-io.md) and
[PTX and CUDA](ch-12-ptx-and-cuda.md).

## Array and ArrayVL

`Array T N` has a fixed length and `ArrayVL T` carries a runtime length. Both are
linear owners. `array_new` and `arrayvl_new` allocate zero-initialized storage;
`array_get` returns `(owner, element)`, `array_set` returns the updated owner,
and `array_free` consumes it. `array_clone` is the explicit way to produce two
independent owners. `arrayvl_resize` consumes the old owner and returns the
resized one. Invalid lengths, failed allocation, and invalid indexes trap.

```felis
#let values = arrayvl_new i32 2i32;
#let values = array_set values 0i32 10i32;
#let (values, first) = array_get values 0i32;
#let values = arrayvl_resize values 4i32;
array_free values;
```

The supported element types and exact bounds are listed in
[Owned values](../../owned-values.md).

## Vec

`std_core::primitive::vec` exports the linear `Vec T` API. `vec_new` creates an
empty vector with capacity. `vec_push` returns an updated owner and grows its
storage when needed. `vec_get`, `vec_len`, and `vec_capacity` return the owner
with their scalar result. `vec_set` returns the updated owner; `vec_free`
consumes it.

```felis
#let values = std_core::primitive::vec::vec_new i32 0i32;
#let values = std_core::primitive::vec::vec_push i32 values 10i32;
#let (values, first) = std_core::primitive::vec::vec_get i32 values 0i32;
std_core::primitive::vec::vec_free i32 values;
```

## String and StaticBytes

`std_core::string` exposes an owned byte `String`. Reads return `(String,
result)` and updates return a new String. `string_from_static` copies a
`StaticBytes` literal into mutable owned storage. Range copies and substrings
make independent copies. String bytes are not validated as UTF-8.

String literals have type `StaticBytes`: immutable, copyable data with program
lifetime. They can be written to IO directly, but cannot be modified, freed, or
converted to an address. See [Owned values](../../owned-values.md) for the full
API and trap behavior.
