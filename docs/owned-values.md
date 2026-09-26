# Owned values

The Rust bootstrap and `neco-rs` CLI apply linear ownership checking to every
compiled source unit. `neco_rs::compile_path_to_elf(input, output)` is the public
Rust entry point. Every function in the selected package and its explicit
dependencies is checked, including unused functions and unselected branches,
before lowering.

Standard builtin declarations are available from `std_core::primitive::array`.
`Vec`, `String`, and `PathBuf` use the canonical modules
`std_core::primitive::vec`, `std_core::string`, and `std_core::path`.
External buffer IO and CUDA use ownership-preserving contracts. Explicit
immutable `Rc T` and `StaticBytes` are available. `IO::sys_exit` remains an IO
operation. The existing restrictions on generic runtime recursion remain.

## Owned Vec

`std_core::primitive::vec` provides a linear `Vec T` over `ArrayVL T`,
currently for the four scalar array element types. `vec_new T capacity` creates
an empty vector with an allocated capacity. `vec_push T vec value` returns the
updated vector and grows capacity from zero to one, then doubles it as needed.
`vec_get`, `vec_len`, and `vec_capacity` return `(Vec T, result)`;
`vec_set` returns the updated vector. Indexes are checked against the initialized
length, not just the backing array's capacity. `vec_arrayvl` consumes the vector
and returns its backing array. `vec_copy_into` receives and returns both a vector
and a destination array, and `vec_free` consumes the vector and frees its array.
The destination of `vec_copy_into` must have enough capacity. Invalid indexes,
negative capacity, and failed allocation follow the owned-array trap contract.

`std_core::string` exposes an owned byte string backed by that
vector. `string_new`, `string_from_vec`, `string_from_arrayvl`, and
`string_with_len` each produce one owner; the latter two consume their input.
`string_get_u8`, `string_len`, and `string_capacity` return the owner with the
requested scalar. `string_set_u8` and `string_push_u8` return the updated owner.
`string_as_vec` and `string_as_arrayvl` transfer storage out of the string, and
`string_free` releases it. `string_with_len` accepts lengths from zero through
capacity; out-of-range lengths trap. String bytes are not validated as UTF-8.

`std_core::path` provides `pathbuf_new capacity`,
`pathbuf_push path string -> (path, string)`, `pathbuf_pop path -> path`, and
`pathbuf_free path -> ()`. The path owns a byte array with a NUL at its logical
length. Push grows the array when needed and returns the input string owner.
Pop truncates at the last slash, or empties a path with no slash, then writes
the NUL at the new end. These operations require no IO effect.

## Static bytes and owned string operations

Import `StaticBytes`, `static_bytes_len`, and `static_bytes_get` from
`std_core::primitive::static_bytes`. In owned units a string literal has type
`StaticBytes`, an immutable, copyable byte sequence with program lifetime.
`static_bytes_len bytes` returns i32; `static_bytes_get bytes index` accepts an
i32 index and returns u8. Indexes outside `[0, length)` trap, including negative
indexes and reads from an empty literal. The terminating NUL used by the backend
is outside the logical length. There is no mutable access, address extraction,
free, or conversion from owned arrays to static bytes.

`string_from_static bytes` explicitly copies into an owned String.
The following IO-free operations extend that module:

| Call | Result |
| --- | --- |
| `string_substring source start end` | `(source, independent String)` |
| `string_copy_from_string_range_into source start end dest` | `(source, dest)` |
| `string_copy_from_vec_range_into source start end dest` | `(source Vec u8, dest String)` |
| `mark_string_eq left right` | `(left, right, i32)` |
| `mark_string_starts_with source prefix` | `(source, prefix, i32)` |
| `mark_string_starts_with_at source start prefix` | `(source, prefix, i32)` |
| `mark_string_span_eq value source start end` | `(value String, source Vec u8, i32)` |
| `string_scan_u8 source start byte` | `(source, i32)` |

Ranges are half-open and checked against logical length before copying, even
when empty. Copy-into requires sufficient destination capacity and sets its
logical length to `end - start`. Invalid ranges or insufficient capacity trap.
The two inputs must be independent owners. Marks return 1 for a match and 0
otherwise; starts-with-at returns 0 for an invalid start. Span comparison traps
on an invalid range. Scan returns the first matching index or -1, accepts
`start == length`, and traps for starts outside `[0, length]`. String bytes may
contain NUL or non-UTF-8 data. Substring owns a separate copy, so later updates
or frees of either string do not affect the other.

## Explicit immutable Rc

Import `Rc`, `rc_new`, `rc_share`, `rc_read`, and `rc_release` from
`std_core::primitive::rc`. Calls currently take an explicit, concrete payload
type argument, for example `rc_new i32 7i32`. These calls are IO-free:

| Call | Result |
| --- | --- |
| `rc_new T value` | `Rc T`, consuming value |
| `rc_share T owner` | `(Rc T, Rc T)`, incrementing the count once |
| `rc_read T owner` | `(Rc T, T)`, only when T is copyable |
| `rc_release T owner` | `()`, decrementing once and freeing the last owner |

Handles are linear. Moving through tuples, structs, branches, loops, and
function boundaries does not retain or release them. Payloads are immutable
combinations of copyable fields and other Rc handles. Unique mutable storage
such as arrays, Vec, String, and PathBuf is rejected transitively, including in
unused function signatures. The initial implementation requires concrete RC
payload types; unconstrained generic RC helpers are not supported.

A type-specific read is declared with an explicit builtin ID, for example
`#bind_builtin "rc_read:List" #as list_read;` for a concrete nominal `List`.
`list_read owner` returns `(Rc List, List)`: it copies scalar fields, explicitly
retains child Rc handles, and reconstructs any ordinary owned ADT boxes. This
is an explicit sharing operation, not implicit cloning. The owned JSON module
exports `json_read`, `json_string_read`, `json_array_read`, and
`json_object_read` using this mechanism. Release recursively releases child
handles and ordinary payload boxes on the last reference. It exposes no
reference counts, identity, mutation, Weak, cycles, or atomic sharing.

Counts are signed 32-bit positive values; overflow traps with UD2. RC/ADT
allocation uses the existing mmap ABI and exits with status 101 on allocation
failure. Non-returning failures do not promise cleanup. Copyable ADTs use an
inline tag and variant fields, so their returned values can be reused after
releasing the original Rc without sharing a freed box.

## Owned JSON

`std_json::json_parse source` is IO-free and returns
`(String, Result (Rc Json) JsonParseError)`. Success and failure both return the
input owner. Failure releases partially built values. Json stores strings,
arrays, and objects as immutable Rc lists; the source String is not retained by
the parsed tree. Lists preserve input order. Free the returned source with
`string_free` and the parsed value with `rc_release Json` when finished.

The current parser accepts null/booleans, i32 integer text, quoted byte strings
with simple escapes, arrays, and objects, including recursive nesting. It
requires full input consumption except JSON whitespace and rejects malformed
compound values and unterminated strings. It does not implement Unicode escape
decoding, floating-point/exponent numbers, UTF-8 validation, or checked integer
overflow; integer accumulation uses existing i32 arithmetic. It is not a full
JSON conformance implementation. Recursive parsing and release use the runtime
stack and do not promise a bounded stack for arbitrary nesting.

The ordinary compiler path uses the owned `std_json` implementation. Nat,
Tokens, safetensors, SAT, the ray tracer, and GPT-2 source consumers have been
migrated to value and owner-returning APIs. The public owned-library fixture
demonstrates standard-library imports through the normal ELF path.

## Ownership rules

Unit, bool, numeric values, and ordinary aggregates containing only copyable
fields can be reused. `Array T N`, `ArrayVL T`, resource handles, and aggregates
containing them are linear. Unknown type parameters are not assumed copyable.
Array element parameters carry the scalar-element restriction; calls check it
again after substitution. No user-visible Copy trait or implicit Drop is added.

Binding, passing, returning, and placing a linear value in an aggregate moves
it. Every normal path must consume each owner once. Reusing a moved binding,
passing it twice, shadowing a live owner, ignoring a returned owner, or binding
one to `_` is rejected. The diagnostics identify the function and available
binding/use source positions, including the first move and subsequent use.
Parameter definitions are identified by their function declaration.

Branches start with the same ownership environment and must agree on remaining
owners when they rejoin. Loop owners must be explicit state parameters;
`#continue` transfers them together and `#break` transfers the result out.
A loop cannot repeatedly consume an owner captured from its outer scope.
Non-returning termination and infinite execution do not promise cleanup.

Tuple and named struct patterns decompose the complete value in one binding:

```felis
#let (array, element) = array_get array 0i32;
#let Pair { left = a, right = b } = pair;
```

Every struct field must occur exactly once; fields may be written in any order.
Nested tuple/struct patterns are supported. ADTs use constructor `#match` arms.
For runtime ADTs, use successive matches to decompose nested ADTs. Projecting a
field from a linear struct consumes the entire struct and is rejected if other
linear fields would be discarded. Partial-move states are not exposed.
`#let` types may be omitted when inferred from the value. Explicit annotations
continue to be checked.

## Owned array API

Import these names from `std_core::primitive::array`. In an owned unit, the
resolved builtin IDs have these contracts; a user function with the same
spelling is still a function, not a memory builtin. `A` below is `Array T N` or
`ArrayVL T`. Elements are restricted to `i32`, `i64`, `f32`, and `u8`.

| Call | Result |
| --- | --- |
| `array_new T N` | `Array T N`; `N` is a nonnegative constant i32 length |
| `arrayvl_new T length` | `ArrayVL T`; length is i32 |
| `array_get owner index` | `(owner, element)` |
| `array_len owner` | `(owner, length)`; length is i32 |
| `array_set owner index value` | updated owner |
| `array_clone owner` | `(original owner, independent copy)` |
| `array_free owner` | `()` |
| `arrayvl_resize owner length` | resized `ArrayVL T` owner |

Indexes accept i32 or i64. All of these operations use ordinary `=` bindings
and can run in functions without `#with IO`:

```felis
#fn example : (length : i32) -> i32 {
    #let a = arrayvl_new i32 length;
    #let a = array_set a 0i32 7i32;
    #let (a, result) = array_get a 0i32;
    array_free a;
    result
}
```

New storage is zero-initialized, including positive zero for f32. Empty arrays
are valid owners and still require consumption. Resize preserves the first
`min(old_length, new_length)` elements and zeroes the extension. Set consumes
the old value; it is not a persistent-array update. Clone is required to retain
both independent versions. Read results and lengths are captured before later
updates. Arguments are evaluated left to right once; IO arguments must first be
evaluated through explicit IO bindings, and cannot be hidden inside memory
operations. An IO helper may perform these memory operations with `=`.

Statically known invalid lengths/indexes are rejected. Dynamic negative lengths,
out-of-range indexes, allocation failure, and size overflow trap without a
required message, unwinding, or recovery value. The x86-64 owned-array emitter
uses `UD2` for these traps. Valid i32 lengths times the largest eight-byte element
fit a 64-bit allocation size; the emitter nevertheless checks multiplication.

## Runtime and IR boundaries

CPU payloads use anonymous zero-filled mappings and explicit `munmap`. A
zero-length array maps one byte to keep its lifetime explicit. Descriptors are
private frame values holding a pointer and length. Moving an array copies those
bits into independent descriptor slots; it does not create a source-level alias.
Function arguments/results and simultaneous loop updates preserve this rule.
Linear ADT payloads are boxed when needed, store array descriptors by value, and
release the ADT box after transferring its fields during a match. References,
addresses, and reference counts are not exposed by this API. StaticBytes uses
private immutable pointer/length descriptors; those descriptors also move through
the internal function ABI. RC uses a count header followed by private value cells.

The existing lowering IR has explicit allocation, bounds-check, copy, and free
operations. These execute in order and are not removed or reordered as pure
expressions. The independent common IR has matching owned-array intrinsic
contracts and a separate `verify_owned` boundary; see [Compiler IR](compiler-ir.md).
Normal CPU compilation has not been migrated to the common IR.

## Verification

`owned_memory` tests exercise all element types, empty and nonempty arrays,
resize, clone independence, generic helpers, recursive calls, aggregate and loop
transfers, whole-unit rejection, qualified builtins, effect boundaries, and the
public compilation API. `core_ir::ownership_tests` exercises the independent IR
contract. Source fixtures are in `tests/testcases/owned-memory/` and
`tests/testcases/owned-library/`. Additional tests exercise static-byte copies,
RC sharing and recursive release, copyable ADT reuse, and owned JSON success
and failure with actual allocation/free tracing.

On Linux x86-64, `trace.py` traces only its own fixture child using Python's
standard library and ptrace. It checks actual mmap/munmap addresses and sizes,
rejects double frees and live allocations on normal exit, and can inject ENOMEM
at a selected allocation. It requires Python 3 and permission to trace a child;
those tests are not silently skipped if tracing fails. CUDA tests retain their
existing explicit hardware requirements.

```sh
cargo test --workspace --offline --target-dir /tmp/felis-linear-target -- --test-threads=1
cargo fmt --all -- --check
```
