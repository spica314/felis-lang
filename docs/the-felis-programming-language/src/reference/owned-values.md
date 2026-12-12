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

## Returning early on CPU

`#return value;` transfers the result to the current function's caller. Consume
all other live owners with the existing explicit operations before that edge;
this includes loop state. Returning a tuple can transfer several owners together.
A returned owner cannot also be used in the caller's earlier binding. Branches
merge only their normal continuations, while each return independently checks
the declared result and remaining owners. Unused functions and unselected arms
are checked too. There is no automatic cleanup on return or on fatal exit.
See [CPU early return](declaration-forms.md#cpu-early-return).

## Ownership in CPU match guards

`pattern #if condition => result` evaluates a pure bool only after the pattern
matches. Only the pattern binders used by the guard must be Copy; nested
patterns may bind Linear siblings for the body. The compiler reads checked
Copy field paths without decomposing the root. Linear payload and outer
owners remain live across a false guard and are unavailable to the guard,
including through imported captures in pure helpers. No payload owner is moved,
freed or retained before the guard succeeds. The selected body uses the existing
explicit move/free/release rules and can return an owner or escape a loop.
Guards neither insert cleanup nor extend fatal-error cleanup guarantees.
See [match guards](declaration-forms.md#cpu-match-guards).

## CPU arrays of immutable Rc handles

`Array (Rc T) N` and `ArrayVL (Rc T)` are linear owners. Their slots hold
owning Rc handles, while the immutable payload is shared. The payload must obey
the existing concrete Rc restrictions; mutable arrays/Vec/String cannot be Rc
payloads. CPU Rc handles cannot be transferred to CUDA or used as PTX elements.

New arrays and newly extended slots are empty. Length counts accessible slots,
including empty ones. Sparse initialization is supported. Empty slots are an
internal runtime state, never a source Rc value.

| Operation | Rc element behavior |
| --- | --- |
| `array_set array index handle` | Moves the handle into a slot and releases a previously initialized handle once |
| `array_share_get array index` | Returns `(array, Rc T)` and retains the initialized handle once; empty or invalid slots trap |
| `array_share_clone array` | Returns `(array, new_array)` with independent slot storage, preserving empty slots and retaining each initialized handle once |
| `arrayvl_resize array length` | Moves kept slots, releases removed initialized handles, and makes extended slots empty |
| `array_free array` | Releases every initialized handle, including recursive payload children, then frees slot storage |
| `array_len array` | Returns the same owner and slot count |

Ordinary moves and growth do not retain. `array_get` and `array_clone` reject Rc
arrays; use the explicitly named sharing APIs. `vec_share_get (Rc T) vector index`
returns `(Vec (Rc T), Rc T)` after checking the logical initialized prefix.
`vec_share_copy_into (Rc T) source destination` returns both owners, retains the
source's logical prefix into the destination, releases overwritten handles, and
preserves destination slots after that prefix. Insufficient destination capacity
traps before writes. Legacy `vec_get`/`vec_copy_into` reject Rc elements.

Use `vec_push`/`vec_set` to move handles into vectors. `vec_arrayvl` transfers the
whole capacity with its initialization state. A handle obtained by sharing stays
valid after the container is freed; consume it by release, return, or storage.
Imported process aliases must be explicitly shared before storing a new owning
handle. An owning Rc parent may contain imported alias children and can share an
array with parents containing ordinary owning children. Each Rc object preserves
its concrete payload clone/release behavior through storage, sharing, calls and
control flow. Keep each process owner alive while its aliased children are in
use. Releasing a parent leaves those children owned by the process;
explicitly release that process owner when finished. Reading an immutable parent
obtains independent child owners through the existing type-specific read API.
A distinct explicitly shared ownership of the same payload may safely replace
an existing slot. Type fields remain frontend evidence: storing, sharing and
releasing metadata-bearing Rc is supported, but a read after homogeneous array
storage still requires proved frontend evidence. An unsupported read receives
a diagnostic; no runtime descriptor supplies a source Type value.
Indexes accept i32/i64; length is nonnegative i32. Bounds,
allocation, capacity doubling, and Rc count overflow follow non-returning trap
contracts. Fatal-path cleanup is not guaranteed. These operations require no IO.

## Owned Vec

`std_core::primitive::vec` provides a linear `Vec T` over `ArrayVL T`,
for the four scalar element types and CPU `LeakBox T` and concrete immutable `Rc T` handles. `vec_new T capacity` creates
an empty vector with an allocated capacity. `vec_push T vec value` returns the
updated vector and grows capacity from zero to one, then doubles it as needed.
Growth traps before doubling would overflow `i32`.
`vec_get`, `vec_len`, and `vec_capacity` return `(Vec T, result)`;
`vec_set` returns the updated vector. Indexes are checked against the initialized
length, not just the backing array's capacity. `vec_arrayvl` consumes the vector
and returns its backing array. `vec_copy_into` receives and returns both a vector
and a destination array, and `vec_free` consumes the vector and frees its array.
The destination of `vec_copy_into` must have enough capacity; insufficient
capacity traps before any element is written. Public `Vec::vec` construction
can supply an invalid logical length, so `vec_len`, `vec_capacity`, `vec_get`,
`vec_set`, `vec_push`, `vec_copy_into`, `vec_share_get`,
`vec_share_copy_into`, and `vec_arrayvl` check
`0 <= len <= capacity` and read the initialized prefix before using the backing
array. A missing `LeakBox` or `Rc` handle traps on that read. Invalid indexes, negative capacity,
and failed allocation follow the owned-array trap contract.
For Rc elements, `vec_free` frees the backing array using its initialized slots,
regardless of the public constructor's supplied logical length. Scalar and
LeakBox vectors retain their existing length/prefix checks on free.
For `LeakBox` and `Rc` elements, prefix validation scans the current logical length on
each operation; repeated `vec_push` calls therefore have quadratic validation
cost in the number of elements.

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
| `string_eq left right` | `(left, right, bool)` |
| `string_starts_with source prefix` | `(source, prefix, bool)` |
| `string_ends_with source suffix` | `(source, suffix, bool)` |
| `string_find_u8 source byte start` | `(source, Option i32)` |
| `string_find source needle start` | `(source, needle, Option i32)` |

Ranges are half-open and checked against logical length before copying, even
when empty. Copy-into requires sufficient destination capacity and sets its
logical length to `end - start`. Invalid ranges or insufficient capacity trap.
The two inputs must be independent owners. Marks return 1 for a match and 0
otherwise; starts-with-at returns 0 for an invalid start. Span comparison traps
on an invalid range. Scan returns the first matching index or -1, accepts
`start == length`, and traps for starts outside `[0, length]`. String bytes may
contain NUL or non-UTF-8 data. Substring owns a separate copy, so later updates
or frees of either string do not affect the other.

The bool comparisons and Option searches do not allocate byte arrays or mutate their inputs.
They inspect logical bytes only. Searches return the first absolute byte index;
invalid starts return `none` without a read. Empty needles match at any valid
start, including length; a byte or nonempty needle cannot match there. Empty
prefixes and suffixes match. See [String Module](standard-library.md#string-module)
for signatures and complexity.

## Explicit immutable Rc

Import `Rc`, `RcPayload`, `rc_new`, `rc_share`, `rc_read`,
`rc_read_shared`, and `rc_release` from
`std_core::primitive::rc`. Calls take an explicit payload
type argument, for example `rc_new i32 7i32`. These calls are IO-free:

| Call | Result |
| --- | --- |
| `rc_new T value` | `Rc T`, consuming value |
| `rc_share T owner` | `(Rc T, Rc T)`, incrementing the count once |
| `rc_read T owner` | `(Rc T, T)`, only when T is copyable |
| `rc_read_shared T owner` | `(Rc T, T)`, explicitly cloning the immutable payload and retaining child handles |
| `rc_release T owner` | `()`, decrementing once and freeing the last owner |

Handles are linear. Moving through tuples, structs, branches, loops, and
function boundaries does not retain or release them. Payloads are immutable
combinations of copyable fields and other Rc handles. Unique mutable storage
such as arrays, Vec, String, PathBuf, and CUDA device owners/views is rejected
transitively, including in unused function signatures. Generic helpers declare
`#requires RcPayload t`; this compiler-owned structural marker cannot be
implemented by user code. It permits only the existing immutable payload subset,
not mutable storage. The compiler checks unused generic bodies, propagates the
requirement across calls, and checks concrete payloads again at specialization.
`rc_read t` additionally requires `#requires Copy t`; `rc_read_shared t` explicitly
shares non-Copy immutable payloads. For example:

```felis
#fn shared : (t : Type[0]) -> (x : Rc t) -> (Rc t,t)
    #requires RcPayload t { rc_read_shared t x }
#fn release : (t : Type[0]) -> (x : Rc t) -> ()
    #requires RcPayload t { rc_release t x }
```

These are CPU helpers; there is no dictionary, mutable payload, Weak/cycle,
thread or PTX support. Metadata-bearing payload reads still need the existing
static evidence: a constraint does not reconstruct lost Type/Kind evidence.

A type-specific read is declared with an explicit builtin ID, for example
`#bind_builtin "rc_read:List" #as list_read;` for a concrete nominal `List`.
`list_read owner` returns `(Rc List, List)`: it copies scalar fields, explicitly
retains child Rc handles, and reconstructs any ordinary owned ADT boxes. This
is an explicit sharing operation, not implicit cloning. Release recursively
releases child handles and ordinary payload boxes on the last reference. It exposes no
reference counts, identity, mutation, Weak, cycles, or atomic sharing.

Counts are signed 32-bit positive values; overflow traps with UD2. RC/ADT
allocation uses the existing mmap ABI and exits with status 101 on allocation
failure. Non-returning failures do not promise cleanup. Copyable ADTs use an
inline tag and variant fields, so their returned values can be reused after
releasing the original Rc without sharing a freed box.

## Explicit leaked boxes

`std_core::primitive::leak_box` exports `LeakBox`, `leak_box_new`, and
`leak_box_read`. `leak_box_new T value` consumes a concrete immutable value and
returns a CPU `LeakBox T`; `leak_box_read T handle` returns a copy of its
payload. Neither operation needs IO. The handle is Copy: assigning it, passing
it to a function, and reading it repeatedly copy only the pointer. The payload
and every reachable `LeakBox` remain allocated until process exit, including
normal exit. There is no free, Drop, reference count, identity, address, or
mutation API. Allocation failure follows the existing non-returning mmap
failure path.

Payloads may contain scalars, copyable tuples and ordinary aggregates, and
recursive `LeakBox` children. `Rc`, arrays, Vec, String, PathBuf, external
resources, and types containing them are rejected. Unknown payload type
parameters are not accepted. Choose `Rc` when explicit sharing and release are
needed. CPU arrays and Vec also accept `LeakBox T` as an eight-byte handle
element. Copying or freeing a container never releases its payloads.
`std_json` now uses `LeakBox` for its JSON tree.

## Owned JSON

`std_json::json_parse source` is IO-free and returns
`(String, Result (LeakBox Json) JsonParseError)`. Success and failure both return the
input owner. Json stores strings, arrays, and objects as immutable `LeakBox`
lists; the source String is not retained by the parsed tree. Lists preserve
input order. Free the returned source with `string_free`. The legacy entry can be called
again in the same process while earlier results remain live, including after
freeing an earlier returned source. The JSON tree and
partial nodes from failed parses remain allocated until process exit. Repeated
parses in a long-lived process therefore accumulate memory; bound the number
and size of inputs or use this API in a short-lived process.

The current parser accepts null/booleans, i32 integer text, quoted byte strings
with simple escapes, arrays, and objects, including recursive nesting. It
requires full input consumption except JSON whitespace and rejects malformed
compound values and unterminated strings. It does not implement Unicode escape
decoding, floating-point/exponent numbers, UTF-8 validation, or checked integer
overflow; integer accumulation uses existing i32 arithmetic. It is not a full
JSON conformance implementation. Recursive parsing and release use the runtime
stack and do not promise a bounded stack for arbitrary nesting.

The ordinary compiler path uses the owned `std_json` implementation. Nat,
Tokens, safetensors, SAT, and ray tracer source consumers have been
migrated to value and owner-returning APIs. The public owned-library fixture
demonstrates standard-library imports through the normal ELF path.

## Ownership rules

Unit, bool, numeric values, and ordinary aggregates containing only copyable
fields can be reused. `Array T N`, `ArrayVL T`, resource handles, and aggregates
containing them are linear. Unknown type parameters are not assumed copyable.
Array element parameters accept the four scalar types or concrete CPU `LeakBox T`
and `Rc T` handles. Calls check storage and operation-specific requirements after
substitution, including through generic wrappers in unused functions and
unselected branches. Generic element reuse/discard and the old get/clone/copy
operations require Copy elements; sharing operations require Rc elements. `std_core::Copy` exposes this structural classification as a generic constraint. No implicit Drop is added.

`#requires Copy t` allows a generic function to reuse or discard values of `t`.
The compiler validates the obligation again after specialization. Copy implies
Clone with prescribed value-copy semantics; a manual Clone implementation for a
structurally Copy type conflicts with that prescription. Explicit `#impl Copy T {}`
for a local ordinary aggregate is permitted only when every payload field is Copy.
Arrays, Vec, String, Rc, device owners/views and their containing aggregates remain
linear, and a marker implementation cannot change that classification.

`std_core::Clone::clone T value` returns `(original, clone)`. For linear values it
consumes the old binding, and both returned owners must be passed on or explicitly
freed. Copy values retain their usual reuse rules. Scalar/Copy aggregate clones
copy values, and LeakBox clones copy only the immutable pointer. Fixed and variable
arrays of i32/i64/u32/u64/f32/u8 or LeakBox use `array_clone` to allocate independent backing
storage. Rc arrays require an explicit type-specific implementation; Clone never
introduces an implicit retain during assignment or argument passing.

The standard library explicitly implements Clone for Vec i32/i64/u32/u64/f32/u8 and String
with independent storage, preserving logical length and capacity. Clone for Rc
of i32/i64/u32/u64/f32/u8/bool explicitly uses `rc_share` and adds one owner count; release
both returned owners normally. Other Vec/Rc payloads need a valid concrete
implementation in a permitted package. Clone allocation failure retains the
existing fatal allocation contract (no recoverable Result or cleanup guarantee).

```felis
#use std_core::Clone;
#use std_core::Copy;
#fn duplicate : (t : Type[0]) -> (value : t) -> (t,t) #requires Copy t {
    (value,value)
}
#fn duplicate_owner : (t : Type[0]) -> (value : t) -> (t,t) #requires Clone t {
    Clone::clone t value
}
```

Existing `array_clone` and `rc_share` APIs remain available. Replace
`array_clone array` with `Clone::clone (ArrayVL u8) array` when that is its type;
the same explicit pair of owners is returned.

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
Nested tuple/struct bindings are supported. CPU `#match` combines constructor,
tuple and named struct patterns recursively. A failed candidate preserves the
entire root; only the selected arm receives its Linear fields. Wildcards cannot
discard Linear fields. All nested alternatives must be covered, and redundant
arms are rejected. Projecting a
field from a linear struct consumes the entire struct and is rejected if other
linear fields would be discarded. Partial-move states are not exposed.
`#let` types may be omitted when inferred from the value. Explicit annotations
continue to be checked.

## Owned array API

Import these names from `std_core::primitive::array`. In an owned unit, the
resolved builtin IDs have these contracts; a user function with the same
spelling is still a function, not a memory builtin. `A` below is `Array T N` or
`ArrayVL T`. Elements are `i32`, `i64`, `u32`, `u64`, `f32`, `u8`, or concrete CPU `LeakBox T`
and immutable `Rc T` handles. Rc elements use the sharing APIs above.

| Call | Result |
| --- | --- |
| `array_new T N` | `Array T N`; `N` is a nonnegative constant i32 length |
| `arrayvl_new T length` | `ArrayVL T`; length is i32 |
| `array_get owner index` | `(owner, Copy element)`; Rc elements require `array_share_get` |
| `array_len owner` | `(owner, length)`; length is i32 |
| `array_set owner index value` | updated owner |
| `array_clone owner` | `(original owner, independent copy)`; Rc elements require `array_share_clone` |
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

Scalar storage is zero-initialized, including positive zero for f32. `LeakBox`
slots start invalid and reading one traps until `array_set` writes a handle. Empty arrays
are valid owners and still require consumption. Resize preserves the first
`min(old_length, new_length)` elements and zeroes the extension; new `LeakBox`
slots remain invalid. Rc extensions are also empty, with the lifetime rules
described above. Set consumes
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
contracts and a separate `verify_owned` boundary; see [Compiler IR](https://github.com/spica314/felis-lang/blob/main/docs/compiler-ir.md).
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

## Integer text conversions

`std_core::integer_text::parse_i32_decimal source start end` returns the original
String owner with `Result i32 ParseIntError` on every ordinary path.
`write_i32_decimal_into dest offset value` returns the original ArrayVL owner
with `Result i32 FormatIntError`, preserving the buffer on failure. Both are
pure functions; callers must thread or free the returned owner rather than
reuse the consumed input binding. See [Integer Text Module](standard-library.md#integer-text-module)
for byte grammar, error priority, range and capacity contracts.

## Binary integer conversions

`std_core::binary::read_u32_le` and `read_u32_be` consume a String and return
its unchanged owner with `Result i64 BinaryError`. `write_u32_le` and
`write_u32_be` consume an `ArrayVL u8` and return its owner with
`Result () BinaryError`. They require no IO. Reusing the consumed binding is
an ownership error; continue with or free the returned owner on both success
and failure. Writes preserve the buffer on error and change only four bytes
on success. See the [binary integer contract](standard-library.md#binary-integer-module)
for range checks, error precedence and byte order.

## Base64 owner returns

`std_core::base64` length validation consumes and returns its String;
`base64_encode_into` and `base64_decode_into` consume and return both String
and ArrayVL owners even on error. Match the returned Result and explicitly
free both returned owners, or consume the output array with
`string_from_arrayvl dest written` after success. The old bindings cannot be
reused. No byte buffer is retained, grown, replaced or implicitly freed.
See the [Base64 contract and cleanup example](standard-library.md#base64-module).

### Appending owned strings

`string_append_static dest suffix` returns the updated destination.
`string_append_string dest source` returns `(updated dest, original source)`;
source must be an independent owner and retains bytes, length and capacity.
Free each returned owner explicitly. Arbitrary bytes are copied without UTF-8
conversion, and the StaticBytes implementation terminator is excluded. Input
length invariants are checked even for empty appends. Capacity is selected once
before copying, following Vec doubling; length-sum/doubling overflow and allocation
failure are non-returning, with no fatal cleanup guarantee. See the complete
[String append contract](standard-library.md#string-module) for CPU and cost limits.

## Reserving Vec capacity

`vec_reserve T vector additional` consumes the vector and returns its updated
owner with the same len, order and values. Rc resize transfers actual callbacks
and owner masks without sharing existing elements. Empty new slots must be
initialized before reading; use `vec_share_get` for Rc. Length and initialized
prefix validation also run for zero additional or existing spare capacity.
A no-growth reserve keeps backing storage but may allocate a wrapper. Prefix
validation can cost O(len); arithmetic/allocation failures are nonreturning and
do not promise fatal cleanup. See the [complete capacity contract](standard-library.md#reserving-vec-capacity).

## Explicit owner termination with Finish

Import `std_core::Finish` and call `Finish::finish String text`, or use a
generic helper:

```felis
#fn finish_value : (t : Type[0]) -> (value : t) -> () #requires Finish t {
    Finish::finish t value
}
```

The call consumes a Linear value once. Reusing it is an error; leaving a live
owner unconsumed remains an error even when Finish is implemented. There is no
automatic cleanup on scope exit or control transfer. User ADTs must explicitly
decompose and finish their owned fields. The
[standard library](standard-library.md#explicit-finish) lists concrete instances.
Finish is pure, does not imply Copy/Clone, and cannot hide IO cleanup. It adds
no fatal-path cleanup, process-alias ownership, or recursive stack guarantee.

## Type aliases and ownership

A closed `#type_alias` is transparent to ownership. For example, an alias of
`(String, i32)` transfers and must consume the String just as the written-out
tuple does; an alias of `ArrayVL i32` remains a linear array owner. Aliases do
not clone, drop, allocate or grant an extra share. The same rules apply inside
existing generic containers and when passing a type argument. See
[syntax and visibility](declaration-forms.md#transparent-closed-type-aliases)
and the [String/array example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/type-aliases/src/main.fe).

## Explicit representation visibility

`Vec`, `String` and `PathBuf` keep their representation constructors private.
Consume and return these owners through their public operations. A checked
`vec_from_arrayvl` transfers the initialized array prefix; `pathbuf_into_parts`
consumes a path and transfers its NUL-terminated backing array and length.
Constructor and field privacy prevents source clients from bypassing these
factory contracts; it adds no implicit cleanup or external-memory guarantee.
See the [access rules](module-visibility.md#constructors-and-struct-fields).

## Reading source ownership paths

Ownership errors keep their existing first diagnostic line and add a source
witness for branch mismatches, unconsumed bindings, loop captures, rebinds and
reuse. `subject package::module::function binding#N` identifies a declaration
and a binding generation in this function check. The number is local to this
check, not a persistent ID. Tuple/pattern children and same-named rebindings
have distinct numbers. `Definition`, `Parameter`, `Decompose`, `StateTransfer`,
`Rebind` and `Move` events explain how that generation received or moved its
owner; a direct source binding links a decomposition/state transfer to its
input's history. An arbitrary expression is not treated as an alias of its last
argument.

A merge lists the first and other source branch as `live` or `moved`, their
move events, and the static then/else or constructor-arm path. Conditions and
arms are shown using their retained parser ranges. These are paths checked in
the source, including literal-false arms, rather than a runtime execution trace.
Never branches remain excluded from normal ownership joins. The checker still
reports its first error; added information does not select a different error or
make a previously invalid type/effect valid.

`exit: live owner must be consumed or transferred` points at the actual end of
the block's closing-brace range, or at the break/continue statement range. It
never substitutes the last variable use for the scope end. For a loop capture,
the witness identifies the outside definition and loop header; pass the owner
as explicit loop state. A state witness records its binder and the exit where
it must have moved to the next state/result or been explicitly consumed.
Loops show one static iteration; witnesses do not unroll a backedge.

Locations use snapshot logical filenames, one-based Unicode scalar line/column
and UTF-8 half-open byte ranges, with the same CRLF rules as
[source provenance](https://github.com/spica314/felis-lang/blob/main/docs/source-provenance.md). A missing source snapshot/range is
`position unavailable`, including generated ASTs; no neighboring position is
invented. A witness path shows at most 32 recent events and 16 branch frames,
in source order, and states how many older entries were omitted. The limits
apply to display, not checker recursion or source acceptance. Arena parent links
share history prefixes instead of enumerating all paths. For a merge, the
subject and each compared branch have separate bounded views.

This is a source-checker explanation, available before SSA construction. It
is separate from IR verifier origins, physical allocation counts and Rc
reference counts. It adds no implicit cleanup, runtime tracing, machine-readable
public diagnostic ABI, or broader Lean guarantee.


## Abstract aggregate resource verification

The independent [Lean aggregate model](https://github.com/spica314/felis-lang/blob/main/verification/lean/README.md#finite-aggregate-resource-extension)
proves conservation of atomic leaf rights when assembling/decomposing finite
products and binary tagged sums. Copy field projection may retain the parent;
Linear fields must be moved. Its checked finite executions preserve unique live
identities and their separation from retired identities. A successful checked
Copy-result program retires all created leaf rights. These are abstract stack
semantics theorems, separate from the existing v1/call proofs and source checker.
The extension also has its own typed stack CFG safety/progress theorem with
whole-stack edges and nondeterministic branches; it does not prove a translation
from named SSA or the source compiler.
They do not prove native memory safety, count Rc references, model callback
payloads or ensure cleanup after fatal failure/infinite execution. Explicit
correspondence fixtures additionally run generated kernel-start CPU programs
under the existing allocation observer; those observations are tests, not proofs.


The separate [Copy-Rc proof model](https://github.com/spica314/felis-lang/blob/main/verification/lean/README.md#copy-payload-rc-rights-and-counts)
now accounts for explicit share/read/release rights and stored object counts.
It erases Copy payload data and proves zero-root normal retirement for its checked
straight-line subset. Native Bool comparisons separately test owner-return tuples,
actual counts, normal live0 and all allocation failure sites. The additional heap
ledger counts stored handles and proves acyclic reachability. The separate
[typed snapshot extension](https://github.com/spica314/felis-lang/blob/main/verification/lean/README.md#typed-heap-snapshots-and-scoped-payload-operations)
checks nominal schema, live object/count and full root/payload location
correspondence; saved caller frames and stored children do not authorize a read.
It proves an owner-return read/retain step, typed allocation and scoped accounting
disposal protecting unrelated roots. Composable allocation/read operations also
have a restricted checked CFG and result-rooted normal-return theorem. A separate
typed drop work-frame machine preserves saved callers and terminates without a
depth bound; final release moves the payload out of its retired slot exactly once.
Opaque ownership requires a mapped primitive and is rejected at that entry.
The separate scoped read frame freezes the whole parent and caller frames while
non-owning cursors select fields/variants and clone one leaf at a time. Its
checked execution terminates with the exact ordered clone tree, exact count
increments and a safe pair of original owner and clone; stored child rights keep
their old hosts. This abstract recipe machine does not translate native callbacks.
Closed abstract clone/drop recipes consume only their operand leaves. General
callback/call translation and returned-heap guarantees beyond the restricted CFG
remain unproved; native callback tests are finite observations. These results
do not extend the source ownership checker, guarantee physical frees or change
the fatal-cleanup/process-alias/CUDA boundary.


## Typed owning slots

`std_core::owned_slots` exports the opaque linear CPU type `OwnedSlots T`.
It stores finite runtime values including String, tuples, structs, recursive
ADT shells and immutable Rc handles. Each slot starts empty, including slots
for Copy elements. The container has no public constructor or fields.

| Operation | Result and ownership |
| --- | --- |
| `owned_slots_new T capacity` | Empty `OwnedSlots T`, nonnegative i32 capacity |
| `owned_slots_len slots` | `(slots, capacity)` |
| `owned_slots_take T slots index` | `(slots, Option T)`, clearing the slot |
| `owned_slots_put T slots index value` | `(slots, Option T)`, returning the previous value |
| `owned_slots_free_empty slots` | Unit; requires every slot empty |

Indexes are i32. Out-of-range access and nonempty free trap. The caller must
consume every returned owner, including an overwritten value, and empty all
slots before freeing storage. Take and put move values without implicit clone,
retain or drop. Allocation failure is fatal: descriptor allocation traps and
payload/ADT shell allocation uses the existing heap failure policy. Fatal-path
cleanup is not guaranteed. Negative literal capacities may be rejected earlier.

The descriptor carries capacity, slot occupancy pointers and the specialized
payload byte width. Each occupied slot owns one payload mapping; taking a value
frees that mapping after moving every ABI word. Rc object callback tails remain
in their original objects. CPU finite layouts are required. Frontend Type/Kind
evidence without a proved storage graph, device capabilities and source references
are rejected. General process-alias/RcAlternative evidence is not inferred from
an empty slot or a canonical source type. PTX operations are unsupported.

The container uses a mapping per occupied slot rather than contiguous element
payloads. Take/put are constant-time excluding payload size and allocation;
free_empty scans capacity. This API adds no implicit finalization or iteration.

## OwnedVec CPU container

`std_core::owned_vec` provides an opaque, dense, move-only container using
OwnedSlots. Push/reserve return the owner; pop and replace transfer removed
values to the caller. Drain values explicitly before free_empty. Growth does
not clone or retain; fatal failure has no cleanup guarantee.
See [the complete API and costs](standard-library.md#ownedvec-cpu-container).

## Key operations

`KeyEq::key_eq T` returns both input owners in their original order;
`KeyHash::key_hash T` returns its input owner. Neither changes the logical value
nor creates a clone. String equality/hashing observes logical bytes only, including
embedded zero and invalid UTF-8. Callers must explicitly free the returned String
owners. Custom instances must preserve these laws; they are not algebraically
proved by the compiler. See the [key contract](standard-library.md#runtime-key-equality-and-hashing).

## Owning hash map

`std_core::collections::hash_map::HashMap K V` is a linear CPU owner with a
private constructor. Insert returns the replaced **key and value**; remove
returns the query plus the removed pair. Contains returns its query unchanged.
Every removed/replaced pair must be consumed explicitly. A query String is a
separate owner from a stored String, even if their bytes agree. Pop moves one
pair without KeyEq/KeyHash/Clone/Finish requirements; free_empty requires all
entries removed. Get_clone returns its query and only the added value owner:
String bytes are independent, supported Rc retains exactly one handle, and misses
create no value. The original entry stays owned by the map. Clear/free require
Finish on keys and values, explicitly consuming every live pair once without
key/Clone constraints; clear preserves capacity for reuse. A clone can outlive
the map and still needs explicit termination. No implicit cleanup is inserted.
Growth and tombstone cleanup move entries without retain or
implicit release. The existing OwnedSlots element and fatal-failure boundaries
apply. See the [API contracts](standard-library.md#owning-cpu-hash-map) and
[String cleanup fixture](https://github.com/spica314/felis-lang/blob/main/tests/hash-map/strings.fe).

## Stable CPU arena IDs

`std_core::arena` provides linear `Arena T` and Copy `ArenaId T` with private
constructors. Edges own IDs, while the arena owns nodes. Take/put updates a node
without invalidating its ID; insert never reuses a slot. Foreign and stale IDs
trap through a process-local, checked u64 identity. Drain moves each node to its
caller for explicit cleanup before free_empty. String-owning ASTs and ID cycles
need no shared mutable Rc. See [the arena contract](standard-library.md#stable-cpu-arena-ids)
for signatures, bounds, complexity, element restrictions and fatal cleanup limits.

### Finishing nested owning vectors

`std_core::owned_vec::owned_vec_finish t value` and the explicit
`Finish::finish (OwnedVec t) value` require `Finish t`. They pop each element,
finish it exactly once and free the empty container. Nested vectors use the same
constrained impl recursively. This remains a pure, explicit operation: no scope
exit cleanup or IO finalization is inserted. A non-returning element Finish does
not promise cleanup of the remaining elements. No Lean guarantee is extended.

## Owned file and socket descriptors

`FileDescriptor` is a CPU-only linear owner. Open/socket/accept return an owner
only in the success arm of Result; all ordinary read/write/socket-operation
outcomes return their input descriptor. Pass it through loop state and helper
results. `file_descriptor_code` returns `(fd, code)` and provides no constructor
or alias. Explicit IO close consumes the owner even when it reports errno;
Linux close must not be retried. It has no pure Finish or implicit Drop.
Standard streams use Copy `StandardDescriptor`, with read/write and code access
but no close or socket rights. See the [complete signatures](owned-io-ptx.md#host-io).
These resource checks add no Lean proof of Linux syscalls, Rust or the backend,
and do not guarantee cleanup after traps or process exit.
