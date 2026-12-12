# Arrays, ArrayVL, and Strings

Arrays and strings are owned values. Creating or updating local storage does not
require IO. External communication with files, terminals, or CUDA does require
IO; see [Functions and IO](ch-05-functions-and-io.md) and
[PTX and CUDA](ch-12-ptx-and-cuda.md).

## Array and ArrayVL

`Array T N` has a fixed length and `ArrayVL T` carries a runtime length. Both are
linear owners. For scalar elements, `array_new` and `arrayvl_new` allocate zero-initialized storage;
Copy-element `array_get` returns `(owner, element)`, `array_set` returns the updated owner,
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
[Owned values](reference/owned-values.md).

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

## Explicitly shared Rc elements

CPU arrays and vectors also store concrete immutable `Rc T` handles. New and
extended slots start empty; reading an empty slot traps. Set/push move a handle,
while replacement, shrink, and free release initialized handles.

```felis
#let values = arrayvl_new (Rc i32) 2i32;
#let values = array_set values 1i32 (rc_new i32 37i32);
#let (values, shared) = array_share_get values 1i32;
array_free values;
#let (shared, number) = rc_read i32 shared;
rc_release i32 shared;
```

Import these operations from `std_core::primitive::array` and
`std_core::primitive::rc`. The retained `shared` owner survives array free.
`array_share_clone` creates independent slot storage sharing the payloads.
For vectors, use `vec_share_get (Rc T)` and `vec_share_copy_into (Rc T)`;
legacy get/clone/copy APIs reject Rc elements. Containers remain linear and
sharing is explicit. Host Rc handles cannot be used as PTX/CUDA elements.
See [Owned values](reference/owned-values.md) for the complete contracts.

## String and StaticBytes

`std_core::string` exposes an owned byte `String`. Reads return `(String,
result)` and updates return a new String. `string_from_static` copies a
`StaticBytes` literal into mutable owned storage. Range copies and substrings
make independent copies. String bytes are not validated as UTF-8.

String literals have type `StaticBytes`: immutable, copyable data with program
lifetime. They can be written to IO directly, but cannot be modified, freed, or
converted to an address. See [Owned values](reference/owned-values.md) for the full
API and trap behavior.

## Capacity, initialized elements, and ranges

`Vec T` distinguishes logical length from allocation capacity. Read/set indexes
must be below length; spare capacity is not a populated element. Standard
scalar Clone copies the initialized prefix while preserving capacity.
`Array T N` fixes length in its type; `ArrayVL T` keeps it in the runtime owner.
Scalar storage is zero-initialized. LeakBox slots require explicit initialization
before read. Explicit Rc array/vector operations have their own empty-slot and
retain/release rules; ordinary scalar `get` and `clone` do not apply to them.

The [owned API reference](reference/owned-values.md) is the source of truth for
scalar i32/i64/f32/u8, LeakBox, and concrete Rc storage. There is no general array
of arbitrary struct or unresolved type. PTX/device storage accepts only its
numeric element set; CPU handles cannot be transferred as device elements.

`String` is a byte collection with owner-returning length/read/update operations.
Range copies create independent bytes, not a source reference. String does not
validate Unicode or make a byte index into a character index. `StaticBytes`
is immutable program-lifetime storage and has no free operation. `PathBuf`
is an owned NUL-terminated path representation; path opening returns it on
success and failure. See [the file practice](practice-03-byte-file-io.md).
