# Standard Library Surface

The ordinary compiler path uses [owned IO and CUDA/PTX](owned-io-ptx.md),
including IO tuple results and linear DeviceView kernels. Arrays, Vec, String,
and PathBuf use explicit owner-returning operations. See [Owned CPU values](owned-values.md)
and the [migration guide](migrate-to-owned-values.md) for the ownership rules.

This document records the currently documented public surface of the Felis
standard library.

## Workspace Layout

The standard library is split into these workspace packages:

- [`std/std_core/`](https://github.com/spica314/felis-lang/tree/main/std/std_core)
- [`std/std_math/`](https://github.com/spica314/felis-lang/tree/main/std/std_math)
- [`std/std_json/`](https://github.com/spica314/felis-lang/tree/main/std/std_json)
- [`std/std_safetensors/`](https://github.com/spica314/felis-lang/tree/main/std/std_safetensors)
- [`std/std_http/`](https://github.com/spica314/felis-lang/tree/main/std/std_http)
- [`std/std_inference/`](https://github.com/spica314/felis-lang/tree/main/std/std_inference)
- [`std/std_tensor/`](https://github.com/spica314/felis-lang/tree/main/std/std_tensor)
- [`std/std_tokenizers/`](https://github.com/spica314/felis-lang/tree/main/std/std_tokenizers)

`std_core` exposes `primitive`, `io`, `path`, `string`, `option`, `result`, `ascii`, `integer_text`, `binary`, `base64`, `random`, `net`, and `file`.

`std_math` exposes logical `math` and runtime `approx::ptx`.
`std_tensor` exposes PTX kernels in `ptx` and CPU validation in `shape`.

## Shared model building blocks

These modules provide bounded operations with explicit owner return. Model packages can compose them into tokenizers, loaders, sessions and CLI or HTTP backends.

| Shared operation | Standard module | Model package responsibility |
| --- | --- | --- |
| UTF-8 scanning/replacement and bounded JSON strings | `std_core::utf8`, `std_json` | Unicode preprocessing, schema and caller-selected limits |
| Byte vocabulary validation, piece BPE and raw-byte decoding | `std_tokenizers::byte_bpe` | Pinned vocab/merges, special tokens, normalization and piece boundaries |
| Checked F32/BF16 payload reading | `std_safetensors` | Tensor schema, IDs, layout, tied weights and selection plan |
| Shared F32 PTX operations | `std_math::approx::ptx`, `std_tensor::ptx` | Model equations, block/session composition, launch dimensions and device resources |
| Generation budget and stop reason | `std_inference::control` | EOS IDs, capacity policy, prefill/decode and session state |
| Minimal HTTP schema, routing and response serialization | `std_inference::http` | Model ID, backend preparation/generation and accept-loop state |

The detailed contracts below describe the public limits and error behavior. Standard modules do not import model
projects or ship their upstream data. Fetching, fixed reference environments,
and derived artifacts follow [local model data](https://github.com/spica314/felis-lang/blob/main/docs/local-model-data.md); they are
development tools rather than runtime standard-library dependencies.

The existing legacy JSON header nodes remain process-lifetime allocations.
Normal owner cleanup does not imply cleanup after fatal allocation/Driver
failure or signals, automatic CUDA handle lifetimes, or a wider Lean guarantee.

## Byte-level BPE

`std_tokenizers::byte_bpe` is pure CPU code with a private `ByteBpe` constructor.
`find_range(table, bytes, start, end, ordinary_vocab_limit)` returns both owners
and the first exact whole-piece token ID, or -1 for no match/invalid bounds. It
searches only IDs below the supplied limit with a bounded linear scan; callers
use it before ranked merges when their model has whole-piece vocabulary priority.
Added-token recognition and normalization remain project policy.

Projects retain vocabulary acquisition, Unicode pretokenization, normalization,
special-token policy and UTF-8 replacement. No model data is shipped in std.
Standard imports resolve this package without cross-workspace manifest dependencies.

- `new(offsets, raw, byte_ids, records, limits)` consumes four array owners and
  returns `Result ByteBpe BpeBuildError`. Offsets have vocab+1 entries, start at
  zero, are nondecreasing and end at raw length. All 256 byte IDs must name their
  exact single-byte spelling. Records are flat i32 `(left, right, output, rank)`
  quadruples; all IDs are in range, ranks are nonnegative and unique, pairs are
  unique, and output bytes equal the nonempty left/right concatenation.
  Limits are `(max_vocab, max_merges, max_raw_bytes, hash_slots)`; invalid lengths,
  limits, slot capacity and signed-i32 slot-array overflow give `invalid`.
  All inputs and temporary tables are freed on ordinary construction errors.
- `new_sparse` explicitly permits byte ID `vocab_size` as an absent-byte marker.
  Such bytes are omitted by encoding, matching SmolLM2's pinned incomplete
  alphabet. All other mappings and records receive the same validation. `new`
  rejects this marker. This opt-in behavior is not a lossless arbitrary-byte codec.
- `encode_piece(table, bytes, n, max_tokens)` returns both input owners and
  `Result (ArrayVL i32, i32) BpeError`. `encode_range(table, bytes, start, end,
  max_tokens)` applies the same operation to a half-open piece without copying
  its input. Output length must fit the limit after merging. Each pass selects
  the smallest rank, with the leftmost candidate winning ties, and replaces
  nonoverlapping occurrences of that pair left to right. Pieces never merge
  across calls. Repeated scanning can take quadratic time in piece length;
  hash probing takes at most hash_slots steps, including full-table misses.
- `decode_bytes(table, ids, n, max_bytes)` returns both input owners and
  `Result (ArrayVL u8, i32) BpeError`. It validates IDs and the complete checked
  byte budget before allocating output, then concatenates raw spellings.
  It performs no UTF-8 replacement or special-token removal.
- Encode/decode errors are `invalid_argument` or `capacity`, with no partial
  output owner. Successful output arrays are independent and explicitly freed
  by the caller. Input owners remain usable after either result.
- `matches_at(table, text, n, position, id)` returns `(table, text, end)` with
  `end=position` for invalid arguments or no nonempty exact spelling match.
  Projects use it for their own special-token allowlists. `free(table)` releases
  every internal array. Allocation failure remains non-returning and has no
  cleanup guarantee; this API adds no compiler/IR or Lean guarantee.

## Minimal model HTTP wire

`std_inference::http` contains the pure CPU schema, routing and response code
shared by the three model adapters. It depends on `std_core` and `std_json`;
transport stays in `std_http::server`, and generation/state stay in projects.
Standard packages are resolved by public imports, without adding a cross-workspace
`workspace: true` dependency to a project manifest.

- `parse_request(body, expected_model)` returns both input owners and
  `Result ChatRequest RequestError`. Invalid schema gives `invalid_request` and
  frees partial prompt storage. `ChatRequest` has a private constructor;
  `into_parts` consumes it into `(prompt_bytes, length, requested_count)`, and
  `free` consumes an unused request. The content bound is 1..4096 decoded bytes.
- `response(generated, n, reason, model)` returns both input owners and
  `Result (ArrayVL u8, i32) ResponseError`. It replaces invalid UTF-8 across the
  complete byte sequence, then JSON escapes content and model. Only
  `StopReason::eos` and `requested` are valid; `continue`/`capacity` give
  `invalid_reason`. Invalid input length gives `invalid_length`; conservative
  43600-byte UTF-8 or 262144-byte response limits give `overflow`. Errors expose
  no partial body. The caller frees the successful independent response buffer.
- `route(method, mn, target, tn, headers, hn)` accepts received request parts
  from `std_http::server::into_parts` and returns the three buffer owners plus
  status: path 404, then method 405, then Content-Type 415, otherwise 200.
  It does not perform transport framing validation or consume the body.
- `error_body(internal)` returns an owned JSON buffer and used length. Callers
  free it after sending. All these functions are pure and perform no model work.

Backends use `control::budget_fits` before prefill; HTTP requested counts must be positive.
Fatal allocation/Driver failures retain the existing cleanup limitations.

## Pure generation control

`std_inference::control` is a CPU-only pure module depending only on `std_core`.
It has no allocation, IO, model IDs, tokenizer, CUDA or HTTP dependency.

- `budget_fits(prompt, requested, capacity, allow_zero) -> bool` takes i32 counts.
  Capacity and prompt must be positive. Requested must be nonnegative when
  `allow_zero` is true, otherwise positive. It checks requested against capacity
  before comparing prompt with `capacity - requested`; no sum can overflow.
- `stop_reason(tokens, generated, requested, capacity, generated_eos)` returns
  `Result StopReason ControlError`. Negative counts, nonpositive capacity and
  `generated > tokens` return `ControlError::invalid_arguments`. Otherwise it
  chooses `StopReason::eos` when generated is positive and generated_eos is true,
  then `requested` when generated >= requested, then `capacity` when tokens >=
  capacity, then `continue`. Counts already beyond requested/capacity are valid.
  A prompt EOS with generated=0 does not stop generation. EOS wins simultaneous
  requested/capacity limits. All constructors are public and Copy.

Callers supply their EOS predicate and capacity policy. For bounded generation counts, `std_core::integer_text::parse_i32_decimal` provides signed decimal parsing.

## Safetensors header reader

`std_safetensors` exposes `safetensors_read_header`,
`safetensors_read_header_with_limit`, `safetensors_header_max_len`, and the
`SafetensorsHeader` and `SafetensorsReadError` types in owned compilation units.
The default maximum header length is 16 MiB. Callers can choose a smaller
positive limit with `safetensors_read_header_with_limit`; a limit above the
published maximum is rejected.

The reader consumes a `PathBuf` and requires `#with IO`. It reads the complete
8-byte little-endian length and header, retrying positive short reads. On
success, `SafetensorsHeader::header` contains the owned header bytes and the
payload start offset as `i32`. The reader rejects zero, lengths outside the
selected limit, values that cannot be represented safely, and incomplete
prefixes or headers. `SafetensorsReadError` distinguishes open failures, read
failures, unexpected EOF, and an out-of-range length. A successfully opened
file descriptor is closed on each ordinary success and error path.
The legacy `unknown_error` constructor remains for compatibility; this reader
does not produce it.

This API only reads bounded header bytes. It does not parse or validate their
JSON, inspect tensor metadata, or read payload data. The older
`safetensors_read_header_len` API remains available and delegates to the checked
reader before returning the header length.

## Safetensors tensor index

`std_safetensors::safetensors_tensor_index` consumes an owned `ArrayVL u8`
containing header bytes, an explicit `header_len` (`i32`), and a payload length
(`i64`). It returns the header owner together with
`Result SafetensorsTensorIndex SafetensorsIndexError`. This pure API performs no
file access and does not allocate or inspect tensor payload bytes. The caller
must establish that the stated payload length is backed by actual bytes.
`header_len` must be within the array capacity. The header must start with `{`
and may end with ASCII space padding; other trailing whitespace is rejected.
The strict JSON parser imposes its 1 MiB input and other published limits, so
this index API accepts at most that much header text even though the byte reader
can read up to 16 MiB.
Escaped JSON names and values are decoded by the strict parser before schema
validation. Tensor names, descriptor fields, and metadata keys are compared after
decoding, so equivalent escaped and literal spellings count as duplicates.

The returned index owns flat `Vec` storage. `SafetensorsTensorIndex::index`
contains, in order, name bytes (`Vec u8`), cumulative name ends (`Vec i32`),
shape dimensions (`Vec i64`), cumulative shape ends (`Vec i32`), pairs of
payload-relative start/end offsets (`Vec i64`), metadata key/value bytes
(`Vec u8`), and cumulative metadata string ends (`Vec i32`). Each tensor has
one name end, one shape end, and one start/end pair; each metadata pair has
two string ends. Names and metadata strings are decoded UTF-8 bytes copied out
of the JSON tree. The caller releases all index vectors with
`safetensors_tensor_index_free`. The header owner remains separately owned and
must be released with `array_free`. JSON nodes allocated by `json_parse_header`
remain until process exit on both success and failure; repeated indexing
therefore accumulates process memory even when the index and header are freed.

The index accepts only F32. `unsupported_dtype` identifies a string dtype
other than `F32`; `invalid_json` and `resource_limit_exceeded` come from the
strict parser, and `invalid_schema` covers all other schema and range failures.
Tensor names, descriptor fields, and metadata keys must be unique. Each
descriptor requires `dtype`, `shape`, and a two-element `data_offsets` array. Dimensions and offsets must be nonnegative. Rank zero
has one element; any zero dimension makes the byte count zero. Shape product
and byte count are checked before multiplication, and payload start plus
payload length is checked for signed 64-bit overflow. Each range must match
its F32 byte count, lie within the declared payload, and collectively cover
that payload exactly once. Empty ranges must lie on a payload boundary.
Tensor order in JSON does not matter. Model-specific names and shapes are outside this
API's contract.

## Safetensors F32 payload reader

`std_safetensors::safetensors_read_f32_tensor` consumes a `PathBuf`, a static
UTF-8 tensor name, and a nonnegative `max_elements` budget. It returns an owned
`ArrayVL f32` or `SafetensorsPayloadError` under `#with IO`. The caller frees a
successful array with `array_free`. The reader opens the file once, validates the
bounded header and F32 index, resolves the name, checks its element count before
allocation, then streams the full payload through a 4096-byte scratch buffer.
It reconstructs selected values across read boundaries and discards unselected
bytes. It checks for premature EOF and trailing bytes before returning the
array. The file must remain unchanged while it is read. This API selects one
name per call. Use the batch API below to select several names in one read.

The error type distinguishes open/read failures, premature EOF, trailing bytes,
invalid header/index, unsupported dtype, missing or duplicate name, capacity
exhaustion, and an invalid batch selection position.
A successfully opened descriptor and temporary allocations are released on
ordinary success and error paths. The existing pure tensor index retains its
explicit payload length API; the reader uses an internal index variant that
infers the expected length from the largest end offset.

### F32 batch selection

Build a `SafetensorsSelection` with `safetensors_selection_new ()` and
`safetensors_selection_push selection "name"`. The builder owns flat UTF-8
bytes and end positions; `safetensors_selection_free` releases an unused
selection. `safetensors_read_f32_batch path selection max_elements` consumes
both the path and selection and returns `Result SafetensorsF32Batch
SafetensorsPayloadError` under `#with IO`.

`SafetensorsPayloadError` adds `duplicate_tensor` and `invalid_selection` for
these APIs; callers with exhaustive matches must include the added variants.
The single-tensor reader keeps its signature and selection behavior.

The batch preserves the requested order and the index's decoded names and i64
shape dimensions. Duplicate resolved names return `duplicate_tensor`; absent
names return `missing_tensor`. These checks run in selection order, so the
first offending name determines the error. An empty selection is valid and
still checks every payload byte and EOF. The nonnegative `max_elements` budget
bounds the sum of selected element counts. Each selected byte length and the
sum must fit the owned array allocation limit (at most 536870909 F32 values);
checks precede the F32 allocation. Unselected tensors are also validated by the
index and read sequentially, without retaining their payload.

The reader opens one descriptor and performs one forward pass through the
payload in offset order, using 4096-byte scratch and a four-byte word buffer.
Positive short reads, including splits inside a F32 value, are supported. It
publishes the batch only after checking the full payload and EOF; premature
EOF, trailing bytes, and negative reads release all batch storage and close the
descriptor. Header JSON `LeakBox` nodes retain their existing process-lifetime
allocation contract; the header byte array, flat index storage, selection,
F32 storage and scratch are explicitly freed on failure.

`safetensors_f32_batch_len batch` returns `(batch, count)`.
`safetensors_f32_batch_get batch position` returns `(batch, Result
SafetensorsF32Tensor SafetensorsPayloadError)`; a negative or out-of-range
position returns `invalid_selection`. It copies the selected name bytes,
shape dimensions and values into three independent owned arrays, exposed as
`SafetensorsF32Tensor::tensor name shape values`. The name has no NUL terminator.
Extraction costs O(name bytes + shape rank + element count) memory and time.
Repeated extraction makes independent copies; the caller must budget this
additional memory separately from the loader's `max_elements` budget.
`safetensors_f32_tensor_free` frees all three arrays, or the caller may
destructure the tensor and consume/free each array separately.
`safetensors_f32_batch_free` frees the batch. Extracted tensors remain valid
after it is freed. Both the batch and the extracted tensor use linear ownership.
The file must remain unchanged throughout the read; this API does not verify a
checkpoint hash or model schema.

### Explicit BF16/F32 loading

`safetensors_typed_index header header_len payload_len` is the pure, explicit
mixed-dtype entry. It returns the original header owner and `Result
SafetensorsTypedIndex SafetensorsIndexError`. `SafetensorsTypedIndex::typed_index`
contains the existing flat `SafetensorsTensorIndex` and a `Vec i32` of element
widths in tensor/name order: 2 means BF16, 4 means F32. Free both with
`safetensors_typed_index_free`; free the returned header separately. Only these
two dtypes are accepted, including for unselected tensors. Shape multiplication
is checked against signed i64 divided by the element width; offsets must be
aligned to that width, match the byte count, not overlap and cover the payload
completely. Explicit payload length and header-plus-payload overflow are checked.
The existing JSON/header limits and process-lifetime JSON allocations also apply.
The public index entry requires a nonnegative explicit payload length. Internally,
range validation reads an unchanged array with the original logical vector count;
it restores the same vector after all overlap, coverage and empty-range checks.
Batch streaming similarly retains its private range/selection arrays and logical
lengths across reads, restoring both owners on ordinary success and error. This
avoids temporary vector shells without omitting validation or payload reads.
Public constructors do not protect against callers fabricating invalid indexes.

`safetensors_read_bf16_f32_batch path selection max_elements` explicitly permits
BF16 and F32 tensors together. Its output is the same owned `SafetensorsF32Batch`
as the F32-only reader, with the same selection order, extraction/free operations,
errors and one-file-pass/EOF contract. The selected count budget and hard limit
of 536870909 elements apply to **expanded F32** storage (four bytes per element),
independently of the two-byte BF16 input size. Metadata/selection and extraction
allocations are separate from that budget. Unselected payload is streamed without
conversion or retained values. Short reads may split either byte of a BF16 word.

BF16 little-endian bytes become bits 16..31 of F32, with bits 0..15 zero. No
numeric conversion, F16 decoding or rounding occurs. Signed zero, subnormals,
Inf and NaN payloads are preserved. This format reader permits nonfinite values;
model loaders must reject them when their model contract requires finite weights.
All index, dtype-vector, partial value, selection and scratch owners are released
on ordinary errors, and an opened descriptor is closed. Header JSON nodes still
live until process exit; fatal allocation/termination cleanup is not guaranteed.
The file must remain unchanged while reading. This API does not check a model
schema or checkpoint hash, and adds no GPU BF16 arithmetic.

### Checked model loading

`safetensors_read_bf16_f32_batch_checked path selection max_elements
max_string_bytes policy` consumes the path and selection and returns
`Result SafetensorsF32Batch SafetensorsCheckedError` with IO. The policy is
`SafetensorsValuePolicy::preserve_bits` or `::finite_only`. The legacy mixed
batch entry points delegate to the same reader with `preserve_bits`, retaining
their existing error type and exact bit behavior.

`SafetensorsCheckedError::payload error` wraps the existing
`SafetensorsPayloadError`; `::nonfinite` rejects any selected F32/BF16 value
whose expanded F32 exponent is all ones (both signs of Inf and every NaN).
Signed zero, subnormals and all finite bits are preserved. Header, index and
selection validation precede payload IO. Selected values are checked as they
are decoded in physical file order, before final EOF validation; a nonfinite
value already read wins over a later EOF error or trailing byte. Unselected
values are consumed without value validation. Ordinary failure closes the
file and frees the partial batch and temporary arrays. Existing small header
JSON LeakBox allocations still have process lifetime.

For schema-specific streaming without a second full-weight copy,
`safetensors_read_tensor_into fd values width policy` consumes and returns the
caller-provided `FileDescriptor` and `ArrayVL f32` plus `Result i32 SafetensorsCheckedError` (written
count on success), with IO. Width is 2 for BF16 or 4 for F32; other widths fail
before reading. The caller must validate its immutable file/schema and position
the descriptor at the tensor start. The function reads exactly the array length
in elements, shares the batch reader's 4096-byte scratch and split-word decoder,
and neither closes nor reads EOF. After failure the array can be partially
initialized: free it and abandon the stream; do not read its contents or retry.
`safetensors_skip_bytes fd amount` consumes exactly a nonnegative byte count;
`safetensors_expect_eof fd` checks a single final read. Both return
`(FileDescriptor, Result () SafetensorsPayloadError)` with IO and leave close to the caller.
The descriptor is a linear owner on success and failure. These low-level functions
do not prove file position or schema, or validate arbitrary forged schema ADTs.
Batch get retains its independent-copy contract; no destructive take API is
needed by these model wrappers.

The existing `safetensors_tensor_index`, `safetensors_read_f32_tensor` and
`safetensors_read_f32_batch` remain F32-only and reject BF16, even if it appears
only in an unselected tensor. Their signatures and public index/batch constructors
are unchanged.

## Value-based memory operations

Array allocation, reads, writes, resizing, cloning, and freeing are pure memory
operations and do not require IO. Reads return the owner and value; updates
return the new owner. IO calls still require `#with IO` and `<-`.

For example, Vec growth selects the next capacity without a temporary reference.
The implementation checks `capacity > 1073741823` before doubling and traps in
that case. The following excerpt shows the normal capacity choice after that
check:

```felis
#let next_capacity : i32 = #if i32_gt capacity 0i32 {
    i32_mul capacity 2i32
} #else {
    1i32
};
```

The Rust bootstrap checks ownership across functions, aggregates, branches,
loops, IO, and PTX in the current compiler path.

## Typed owning storage

`std_core::owned_slots` provides `OwnedSlots T`, `owned_slots_new`,
`owned_slots_len`, `owned_slots_take`, `owned_slots_put` and
`owned_slots_free_empty`. Take and replacement return `Option T` and transfer
ownership even for Copy elements. String, mixed structs, tuples and recursive
ADT/Rc values can be stored without extending the older Array/Vec get/set
contracts. Capacity is a nonnegative i32 and all slots begin empty. Callers
explicitly consume returned values and empty the container before freeing it.
See [owning slots](owned-values.md#typed-owning-slots) for bounds, layout and
fatal-failure limits. Type evidence and host/device capabilities are not erased
into arbitrary stored data.

## Primitive Module

The `primitive` branch exposes compiler-provided builtin bindings as ordinary
source-level symbols.

[`std/std_core/src/primitive/array.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/array.fe)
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
- `array_share_get`
- `array_share_clone`
- `array_free`
- `arrayvl_resize`

[`std/std_core/src/primitive/vec.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/vec.fe)
currently re-exports:

- `Vec`
- `vec_arrayvl`
- `vec_capacity`
- `vec_len`
- `vec_get`
- `vec_set`
- `vec_push`

[`vec.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/vec.fe)
exports `Vec`, `vec_new`, `vec_arrayvl`, `vec_capacity`, `vec_len`, `vec_get`,
`vec_set`, `vec_push`, `vec_reserve`, `vec_copy_into`, `vec_share_get`, `vec_share_copy_into`,
and `vec_free`. Read calls return the
vector with the scalar result; update calls return the new vector. The owned
implementation supports the four scalar array element types and CPU `LeakBox T`
and concrete immutable `Rc T` handles. Reads, updates, push, copy, and conversion
validate the public constructor's logical length and initialized prefix. Free
uses the backing array's initialization state. For Rc elements it does so
independently of the supplied len; scalar/LeakBox vectors retain their existing
length/prefix checks on free.
`vec_copy_into`
checks destination capacity before writing any element. Rc elements use
`array_share_get`/`array_share_clone` and `vec_share_get`/`vec_share_copy_into`;
the old get/clone/copy APIs reject them. Slot moves do not retain, sharing does,
and replacement/shrink/free release initialized slots. New and extended Rc
slots are empty and cannot be read. See [Owned values](owned-values.md) for
payload restrictions, sparse storage, ownership, and CPU/GPU boundaries.

[`string.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/string.fe) exports
`String`, `string_new`, `string_from_vec`, `string_from_arrayvl`,
`string_with_len`, `string_as_vec`, `string_as_arrayvl`, `string_len`,
`string_capacity`, `string_get_u8`, `string_set_u8`, `string_push_u8`,
`string_append_static`, `string_append_string`, and
`string_free` in the standard compiler path. It also exports `string_from_static`,
`string_substring`, `string_copy_from_string_range_into`,
`string_copy_from_vec_range_into`, `mark_string_eq`, `mark_string_span_eq`,
`mark_string_starts_with`, `mark_string_starts_with_at`, and `string_scan_u8`.
These return all input owners and require no IO. See [Owned CPU values](owned-values.md)
for bounds, capacity, and result contracts.

`std_core::primitive::leak_box` exports `LeakBox`, `leak_box_new`, and
`leak_box_read`. The CPU handle is Copy; its immutable payload survives until
process exit, with no release operation. Payloads cannot own mutable storage,
`Rc`, or external resources. CPU arrays and Vec store `LeakBox T` handles by
eight-byte value copy; freeing a container does not release their payloads.

`std_core::primitive::static_bytes` exports `StaticBytes`, `static_bytes_len`,
and `static_bytes_get`. `std_core::primitive::rc` exports explicit `Rc`,
`RcPayload`, `rc_new`, `rc_share`, `rc_read`, `rc_read_shared`, and `rc_release`.
Both families are supported in owned compilation units. The independent owned JSON entry is `std_json`, whose
`json_parse` returns the source with `Result (LeakBox Json) JsonParseError`.
The JSON tree is immutable and survives until process exit. Use
`leak_box_read` for `Json` and its string, array, and object nodes; each read
copies the payload and child handles. `Json::number_i32` and the legacy
`json_parse` syntax remain available. The strict `json_parse_header` entry returns the source with
the same result shape and accepts objects, arrays, strings, signed i64
integers, booleans, and null. It rejects decimal and exponent numbers, integers
outside i64, leading zeroes, malformed strings or UTF-8, and trailing input.
Unicode escapes are decoded, including valid surrogate pairs, and duplicate
object keys are retained in source order for callers to validate after
decoding. Successful strict parses represent integers as `Json::number_i64`.
The strict parser limits input to 1 MiB, nesting to 4 levels, values to 4096,
direct entries in each array to 64 and each object to 512, each decoded string
to 512 bytes, and total decoded string data to 32 KiB. CPU fixtures verify
valid inputs at these limits and `resource_limit_exceeded` above them.
`json_parse_header_with_string_limit source max_string_bytes` explicitly sets
only the aggregate decoded string budget (0..1048576); out-of-range budgets
return `resource_limit_exceeded`. The default entry still uses 32768. All other
syntax, UTF-8, per-string, container, depth and value limits are identical.
`safetensors_typed_index_with_string_limit` adds that final budget argument to
the mixed typed-index API; `safetensors_read_bf16_f32_batch_with_string_limit`
adds it after `max_elements`. Existing index and batch entries keep 32768.

Malformed input returns `JsonParseError::invalid_json`; a limit violation
returns `JsonParseError::resource_limit_exceeded`. All parser entries return the
source owner. Failed parses leave partial JSON nodes allocated until process
exit. Long-lived callers must bound repeated parses and input sizes.

Tree parsers preserve the source's logical byte length, backing capacity and
contents on success and error. Their private read-only source view holds the
array owner and logical length directly, avoiding temporary String/Vec heap
shells per byte. Every byte access retains the logical-length check, including
when the backing array has spare capacity. This changes neither the public
String API nor UTF-8, syntax, resource-limit or process-lifetime tree contracts.

Bounded header-string parsing shares the cursor's Unicode decoder. It uses at
most 512 temporary bytes, with the smaller remaining total-string budget when
applicable, then constructs the final `JsonString` chain once. The temporary
array is freed on every ordinary success/error return. Created JSON nodes still
have process lifetime; repeated parsing still accumulates those result nodes.
The logical source length, decoded bytes, error priority, Unicode/surrogate
checks and all published limits are preserved. Array allocation failure follows
the existing fatal trap contract, without a cleanup guarantee.

For fixed schemas with large dictionaries, `json_cursor_source bytes` validates
UTF-8 for the whole owned `ArrayVL u8`; its capacity is the input length.
`json_cursor_bytes bytes start` decodes a JSON string starting at a quote and
returns `(bytes, next, decoded, used, status)`. `decoded` is an owned byte array
(capacity 512 on an attempted string); use only its first `used` bytes.
`json_cursor_string` wraps the same decoder as `(bytes, next, String, status)`.
Statuses are 0 success, 1 malformed input/index, 2 decoded length above 512.
Both source and output owners are returned on failure and must be freed. These
cursor entries allocate no LeakBox tree. Validate the whole input first, enforce
schema/container/count bounds separately, and check status and trailing input;
a decoded string alone is not validation of a complete JSON document. The
existing JSON tree APIs and all their resource limits remain unchanged.

### UTF-8 and bounded JSON strings

`std_core::utf8` provides pure CPU byte operations; ordinary `String` values
remain arbitrary bytes. `utf8_next bytes n p` returns `(bytes, scalar, next)`
with `scalar = -1` on malformed UTF-8. Its precondition is
`0 <= p < n <= array_len(bytes)`; it consumes the maximal valid prefix of a
malformed sequence, so `p < next <= n` even for truncated input.
`utf8_replace bytes n` returns `(bytes, Result (ArrayVL u8, i32) Utf8Error)`.
It preserves the input and replaces malformed subsequences with U+FFFD in an
independent output owner. Concatenate token bytes before replacing. Negative or
out-of-array lengths return `invalid_length` before allocating; a `3*n` capacity
above i32 returns `size_overflow`. `utf8_replacement_capacity n` exposes the same
checked capacity calculation without allocation.

`json_cursor_bytes_into source start out` returns
`(source, next, out, used, status)`. Validate the source with
`json_cursor_source` first. Supply the opening quote's byte index and a
reusable byte array. Its length is the decoded byte limit. Status 0 means
success, 1 indicates invalid input or index, and 2 indicates insufficient
capacity. On success, `next` follows the closing quote and only the first
`used` bytes of `out` belong to the decoded string. On failure the buffer
may contain partial output. Both arrays remain available for reuse.

`json_cursor_bytes_with_limits source start max_decoded remaining_total`
returns `(source, Result (next, decoded, used, remaining_total) JsonStringError)`.
Validate the complete source with `json_cursor_source` first. `start` must point
at a quote, and both budgets must be nonnegative. Invalid arguments return
`invalid_argument`; string syntax/escape/surrogate errors return `malformed`;
each decoded append checks both budgets and returns `limit` if exhausted.
Parsing proceeds left to right, checking syntax before the corresponding append.
Success subtracts `used` from the aggregate budget. Failure returns only the
source owner and frees temporary output; the caller's aggregate budget is not
consumed. The old cursor and header APIs retain their 512-byte string limits,
header aggregate default 32768, and explicit model-specific budgets.

`json_escape_utf8_into source n dest used limit` returns
`(source, dest, Result i32 JsonStringError)`, where success contains the new used
length. It validates lengths (`0 <= n <= source length` and
`0 <= used <= limit <= dest length`), then complete UTF-8 for the first `n`
bytes, then exact escaped capacity using subtraction before addition. Errors
are `invalid_argument`, `malformed`, and `limit`, respectively. Every failure
preserves the entire destination, including bytes before/after `used`. Success
writes JSON string content without enclosing quotes: quote/backslash gain a
backslash, control bytes become lowercase `\u00xx`, and other UTF-8 bytes are
copied. Both owners return on all normal outcomes. These APIs allocate no JSON
tree and introduce no automatic cleanup on fatal allocation failure or signals.

[`path.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/path.fe) exports
`PathBuf`, `pathbuf_new`, `pathbuf_push`, `pathbuf_pop`, and `pathbuf_free` in
owned compilation units. Push returns both the updated path and its input
string; pop preserves the terminating NUL.

[`std/std_core/src/primitive/bool.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/bool.fe)
currently re-exports:

- `bool`
- `true`
- `false`
- `bool_and`
- `bool_or`
- `bool_not`

[`std/std_core/src/primitive/f32.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/f32.fe)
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
- `f32_from_bits_i32` (CPU and PTX: reinterpret the 32 bits without numeric conversion)

[`std/std_core/src/primitive/f32_bytes.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/f32_bytes.fe)
exports `f32_from_le_bytes : ArrayVL u8 -> i32 -> (ArrayVL u8, Result f32 F32DecodeError)`.
The offset is a byte index and may be unaligned. It returns the input owner on
both paths. A negative offset, an offset beyond the logical length, or fewer
than four remaining bytes returns `F32DecodeError::invalid_offset` before any
read. Valid bytes are interpreted as a little-endian IEEE 754 binary32 bit
pattern, including signed zero, subnormals, infinities, and NaN payloads.
The CPU and PTX bit reinterpretation builtins preserve the 32-bit pattern
without numeric conversion.

[`std/std_core/src/primitive/i32.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/i32.fe)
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
- `i32_from_u32`
- `i32_from_u64`
- `i32_from_f32`
- `i32_bits_from_f32` (CPU and PTX: observe the exact F32 bit pattern)

The same i32 module exports two pure Felis functions:

- `i32_checked_add : i32 -> i32 -> Option i32`
- `i32_checked_mul : i32 -> i32 -> Option i32`

They return `Option::some i32 result` exactly when the mathematical sum or
product fits in signed i32, and `Option::none i32` for arithmetic overflow.
Inputs are Copy and each argument is evaluated once under normal call rules;
no IO is required. Both operands are sign-extended to i64 before arithmetic,
then checked against -2147483648 and 2147483647 before narrowing. Every possible
i32 sum and product fits in that intermediate i64. This reasoning does not
provide a checked i64 API. Existing `i32_add` and `i32_mul` keep their wrapping
behavior. The initial checked-function guarantee is Linux x86-64 CPU; existing
PTX i64 comparison/Option restrictions are unchanged.

For example, a caller can match `i32_checked_mul count 4i32`, then use
`i32_checked_add bytes 16i32` in the `Option::some` arm to calculate a byte
allocation size while propagating `Option::none` from either step. See the
[executable example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/checked-integer-arithmetic/src/main.fe).

[`std/std_core/src/primitive/i64.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/i64.fe)
currently re-exports:

- `i64`
- `i64_add`
- `i64_sub`
- `i64_mul`
- `i64_div`
- `i64_mod`
- `i64_xor`
- `i64_shl`
- `i64_shr`
- `i64_eq`
- `i64_lte`
- `i64_lt`
- `i64_gte`
- `i64_gt`
- `i64_from_i32`
- `i64_from_u8`
- `i64_from_u32`
- `i64_from_u64`
- `i64_from_f32`

`i64_xor`, `i64_shl`, and `i64_shr` are pure operations with signature
`i64 -> i64 -> i64`, available to ordinary CPU functions and PTX functions.
They preserve 64-bit patterns. Right shift is logical (zero fill); left shift
retains the low 64 bits. Shift counts use their low 6 bits on both targets,
including negative counts: 64 and 128 mean no shift, and -1 means 63.
The existing i32 shift behavior is unchanged.

[`std/std_core/src/primitive/u8.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/u8.fe)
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
- `u8_from_u32`
- `u8_from_u64`
- `u8_from_f32`

### Unsigned 32/64-bit integers

[`primitive/u32.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/u32.fe) and
[`primitive/u64.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/u64.fe) export independent Copy
primitive types `u32` (0 through 4294967295) and `u64` (0 through
18446744073709551615). Decimal and hexadecimal literals use `u32`/`u64`
suffixes, for example `4294967295u32`, `0xffffffffu32`, and
`18446744073709551615u64`. Negative literals and values above the type's maximum
are rejected. Existing literal syntax has no digit separators, binary or octal
prefixes. Unsuffixed and signed literals retain their existing interpretation.

Each module exports `uN_add/sub/mul/div/mod/xor/shl/shr` (`U -> U -> U`)
and `uN_eq/lt/lte/gt/gte` (`U -> U -> bool`), where N is 32 or 64 and U is
`u32` or `u64`. Arithmetic retains the low N bits. Division, remainder and
comparisons are unsigned. Right shift fills with zeros; left shift discards high
bits. The count has the same unsigned type and is masked to 5 or 6 bits on both
CPU and PTX. Zero division/remainder, when evaluated, exits with 101 on CPU and
executes an explicit PTX trap; the CUDA caller uses the existing fatal Driver API
failure path. Unselected branches do not evaluate their operations. Source
bindings retain the language's existing demand evaluation; scalar arithmetic is
not constant folded.

Named `{dest}_from_{source}` conversions connect u32/u64 to i32/i64/u8 in
both directions, and u32 to u64 in both directions. Narrowing retains low bits;
same-width signedness changes retain the bit pattern. Unsigned widening zero
extends; signed widening sign extends before interpreting the destination bits.
For example `i64_from_u32 4294967295u32` is 4294967295i64 and
`u64_from_i32 (-1i32)` is the u64 maximum. These are bit conversions without
range checks. Identity and unsigned/f32 conversions are unavailable. No implicit
mixed arithmetic, signedness conversion or bool coercion is provided.

Both types work in CPU aggregates, function/loop values, Array/ArrayVL, Vec,
Copy payloads of Rc/LeakBox, and DeviceView/ArrayVLPTX transfers. Clone instances
for Vec and Rc include both types. Typed CUDA launch accepts u32/u64 scalar
arguments with their exact types and 32/64-bit slots. Indices and lengths retain
the existing i32/i64 contracts. Existing binary `read_u32_*` APIs still return
i64; file formats and external C ABI receive no new guarantees.
See [numeric contracts](numeric-contracts.md) and the
[unsigned runtime tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/unsigned.rs).

## IO Module

The `io` branch exposes the builtin `IO` effect as an ordinary public symbol.

[`std/std_core/src/io.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/io.fe) currently re-exports:

- `IO`
- `FileDescriptor` (linear owned handle)
- `StandardDescriptor` (Copy standard-stream capability)

The `hello-world` testcase shows this binding being imported as
`std_core::io::IO` and used in a function declaration with `#with IO`. In this
context, `#with` attaches an Algebraic Effects `Effect` to the function
declaration.

## PTX Module

[`std/std_core/src/ptx.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/ptx.fe) exposes the PTX effect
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

[`std/std_core/src/path.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/path.fe) defines the owned
`PathBuf` ADT and helper functions for NUL-terminated path buffers:

- `PathBuf`
- `pathbuf_new`
- `pathbuf_push`
- `pathbuf_pop`
- `pathbuf_free`

## String Module

[`std/std_core/src/string.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/string.fe) defines a public
`String` type backed by `Vec u8`. Construction, conversion, byte access,
range-copy, and legacy mark/scan operations are described above and in
[Owned CPU values](owned-values.md).

The IO-free append APIs consume the destination and return its updated owner:

| Call | Result |
| --- | --- |
| `string_append_static dest suffix` | updated `String` |
| `string_append_string dest source` | `(updated dest, original source)` |

The String form requires separate owners and preserves source bytes, length and
capacity. Both forms preserve the destination prefix and append logical bytes,
including embedded NUL and non-UTF-8. A static literal's implementation terminator
is excluded; no UTF-8 normalization is performed. Both input invariants are
validated even for an empty append. Reusing a consumed owner is rejected.

Before copying, append checks the length sum and chooses capacity once: retain
sufficient capacity, otherwise follow the existing Vec 0→1/doubling sequence
until sufficient. Overflow of either the sum or the doubling sequence fails
without returning, even when the requested length itself fits i32. There is no
saturation to i32::MAX or exact-size fallback. At most one backing resize occurs;
byte copying uses arrays directly without rebuilding String/Vec wrappers per
byte. Work is O(appended length) plus any resize copy and existing validation;
backing address/capacity identity and zero aggregate allocations are not promised.
Invalid input, capacity overflow and allocation failure use the existing
non-returning array/String contract, without Result recovery or fatal cleanup.
The initial execution guarantee is Linux x86-64 CPU.

The module also exports these IO-free comparisons and searches. Every call
consumes and returns each input String owner without changing its contents or
allocating byte arrays:

| Call | Result |
| --- | --- |
| `string_eq left right` | `(left, right, bool)` |
| `string_starts_with source prefix` | `(source, prefix, bool)` |
| `string_ends_with source suffix` | `(source, suffix, bool)` |
| `string_find_u8 source byte start` | `(source, Option i32)` |
| `string_find source needle start` | `(source, needle, Option i32)` |

These operate on arbitrary bytes, including NUL and non-UTF-8, and inspect only
logical length, never unused capacity. Search returns the first matching absolute
byte position at or after `start`. A start outside `[0, length]` returns `none`
without reading. An empty needle returns `some start` for a valid start; empty
prefixes and suffixes match. At `start == length`, a byte or nonempty needle
returns `none`. Match an Option with `Option::some _ index` and `Option::none _`.
Inputs must have valid logical lengths and must be separate owners when two
Strings are passed. Comparisons and byte search take linear time; substring
search takes worst-case O(n*m) time, with O(1) auxiliary space.

Existing `mark_string_*` calls retain their owner-return and 0/1 result contracts.
`string_scan_u8 source start byte` retains its -1 result for a miss and traps for
an invalid start; the new `string_find_u8` takes byte before start and returns
Option instead.

## Option And Result

[`std/std_core/src/option.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/option.fe) defines a public
generic `Option` type with the public constructors:

- `some`
- `none`

[`std/std_core/src/result.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/result.fe) defines a public
generic `Result` type with the public constructors:

- `ok`
- `err`

## Mathematics Modules

The `math` branch exposes `nat`, `eq` and `list`. The explicit
[proof audit](proof-checking.md) checks the actual standard declarations:
four equality helpers, five Nat addition laws and four List laws.
Ordinary compilation checks all loaded top-level theorems before publication.
Public workspace imports of Nat, `nat_add`, List, `append` and `reverse` can
execute on CPU. The [List example](https://github.com/spica314/felis-lang/blob/main/std/std_math/examples/list/src/main.fe)
uses the same public List functions that occur in the checked theorems.
This does not provide an owning-list length view or a backend/allocator proof.

### Natural Numbers

[`std/std_math/src/math/nat/nat.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/nat/nat.fe)
defines a public type
`Nat` with the public constructors:

- `zero`
- `succ`

[`std/std_math/src/math/nat/nat_add.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/nat/nat_add.fe)
defines:

- `nat_add`
- `nat_add_zero_x_eq_x`
- `nat_add_x_zero_eq_x`
- `nat_add_x_succ_y_eq_succ_add_x_y`
- `nat_add_assoc`
- `nat_add_comm`

These declarations show that the standard library surface is not limited to
primitive bindings. It can also expose ordinary functions and proof-oriented
artifacts as public symbols.

The declaration forms used for these exports are summarized in
[`docs/the-felis-programming-language/src/reference/declaration-forms.md`](declaration-forms.md).

### Equality

[`std/std_math/src/math/eq/eq.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/eq/eq.fe) defines
a public proposition `Eq[u]` with the public constructor:

- `eq_refl`

The same public module exports checked theorems (explicit arguments in order):

| Theorem | Parameters after universe arguments | Result |
| --- | --- | --- |
| `eq_sym[u]` | `a : Type[u]`, `x y : a`, `e : Eq[u] a x y` | `Eq[u] a y x` |
| `eq_trans[u]` | `a : Type[u]`, `x y z : a`, `e : Eq[u] a x y`, `f : Eq[u] a y z` | `Eq[u] a x z` |
| `eq_congr[u][v]` | `a : Type[u]`, `b : Type[v]`, `f : a -> b`, `x y : a`, `e : Eq[u] a x y` | `Eq[v] b (f x) (f y)` |
| `eq_transport[u]` | `a : Type[u]`, `family : a -> Prop[0]`, `x y : a`, `e : Eq[u] a x y`, `px : family x` | `family y` |

Import through `std_math::math::eq::eq`, for example:

```felis
#use std_math::math::eq::eq::Eq;
#use std_math::math::eq::eq::eq_congr;
#use std_math::math::nat::nat::Nat;
// Given x, y : Nat and e : Eq[0] Nat x y:
// eq_congr[0][0] Nat Nat Nat::succ x y e
// has type Eq[0] Nat (Nat::succ x) (Nat::succ y).
```

`eq_transport` follows the equality from left to right; use `eq_sym` to
transport backwards. Its family ends in `Prop[0]`, not arbitrary `Type[v]`.
Congruence takes a nondependent function and independent source/target universe
levels. These logical parameters do not supply runtime closures, function
extensionality, proof irrelevance or equality reflection. Every theorem is
proved by checked equality elimination; no new axiom or builtin is involved.

`nat_add_assoc x y z` proves
`Eq[0] Nat (nat_add (nat_add x y) z) (nat_add x (nat_add y z))`;
`nat_add_comm x y` proves `Eq[0] Nat (nat_add x y) (nat_add y x)`.
The right-successor lemma proves
`Eq[0] Nat (nat_add x (Nat::succ y)) (Nat::succ (nat_add x y))`.
All quantify over arbitrary Nat values and use structurally decreasing
induction. The right-zero theorem shares `eq_congr` with these proofs.

The separate [equality example package](https://github.com/spica314/felis-lang/blob/main/std/std_math/examples/equality/src/lib.fe)
uses public imports for all four helpers at symbolic universes, compares
`Type[0]` values at universe 1, composes associativity and commutativity, and transports a proposition family
to replace the right addend in a sum.
From `felis-lang/` run:

```sh
cargo run --offline -p neco-rs -- check-proofs std/std_math/examples/equality
```

It is registered in the `std/neco-package.json` workspace with a
`"std_math": { "workspace": true }` dependency. For a separate workspace,
register the standard `std_math` and `std_core` packages alongside the consumer;
this dependency mechanism requires a containing workspace. The logical audit
checks seven target and eight referenced dependency theorems, including every
public Eq helper. The [List runtime regression](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/verified_standard_list.rs)
also imports the actual public Nat and addition declarations for CPU execution.

### Owning List and checked reverse

[`std_math::math::list::list`](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/list/list.fe) exports:

```felis
List : (a : Type[0]) -> Type[0]
List::nil : (a : Type[0]) -> List a
List::cons : (a : Type[0]) -> a -> List a -> List a
append : (a : Type[0]) -> (xs : List a) -> (ys : List a) -> List a
reverse : (a : Type[0]) -> (xs : List a) -> List a
length : (a : Type[0]) -> (xs : List a) -> (List a, Nat)
```

`append` and `reverse` consume their input lists and transfer each element once into
the result. The caller must consume that result; there is no implicit element
drop, owner clone, retain, borrow or cleanup. Pattern matching consumes the list
shell and transfers its payloads to the branch. Uniform leading Type[0]
parameters can be omitted in runtime patterns (`List::cons x tail`), matching
the logical syntax; explicit `List::cons _ x tail` remains accepted at runtime.
This inference fills only erased type slots from the known nominal type.
Nonuniform parameters, payload fields and incorrect arities are not inferred.

`length` consumes the input and returns a reconstructed list containing every
original element in the same order, together with its unary `Nat` count. Consume
both results: for example, `#let (xs, n) = length i32 xs;` transfers the elements
back into `xs`; recursively match `n` to read its count. This operation rebuilds
list shells and allocates a unary count; it does not preserve shell identity or
provide a constant time borrow. Arbitrary elements are never cloned or dropped.

The general theorems `append_nil`, `append_assoc`, `reverse_append` and
`reverse_reverse` remain available. `length_owner` additionally proves structural
equality of the list returned by `length` and its input. `append_length` and
`reverse_length` prove addition of lengths and preservation under reverse.
Their length observation is `({#let (_, n) = length a xs; n})` inside an erased
proposition/proof. It projects the count from the same `length` body compiled
for the CPU, with no second counting implementation. A wildcard in such a
logical statement has no runtime effect; runtime code must consume the returned
list owner. These proofs use the standard Eq and Nat addition helpers.

From `felis-lang/`:

```sh
cargo run --offline -p neco-rs -- check-proofs std/std_math/examples/list
cargo run --offline -p neco-rs -- run std/std_math/examples/list
```

The separate consumer checks all three List laws and the owner-return theorem,
then reads lengths and elements of empty, singleton, appended/reversed and
twice-reversed lists of i32/u8. The regression target exercises owning Rc
elements under allocation and Rc observers on both CPU startups. Changing the
checked length/reverse bodies or making recursion nondecreasing blocks ordinary
compilation before artifact publication.

Reverse appends a singleton at each step and takes quadratic time. `length`
takes linear time and rebuilds shells. Large lists can exhaust recursion depth;
there is no performance or fatal-cleanup guarantee. A consuming
`length : (a : Type[0]) -> List a -> Nat` remains rejected because dropping an
arbitrary element loses an owner. The older
[mathematical List fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/verified-list/src/lib.fe) uses
separate declarations. Parameterized local runtime proof witnesses remain
outside the [erasure subset](proof-checking.md#erased-runtime-witnesses).

## Package-Qualified References Inside `std`

Standard library modules may reference each other through package-qualified
paths rooted at `#package::`.

For example,
[`std/std_math/src/math/nat/nat_add.fe`](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/nat/nat_add.fe)
imports `Eq` and `Nat` through fully qualified package paths before re-exported
definitions depend on them.

## ASCII bytes

[`std_core::ascii`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/ascii.fe) exports pure functions on `u8`:

| Function | Result | Contract |
| --- | --- | --- |
| `ascii_is_digit` | `bool` | `0` through `9` |
| `ascii_is_alpha` | `bool` | `A` through `Z` or `a` through `z` |
| `ascii_is_alphanumeric` | `bool` | Digit or alphabetic byte |
| `ascii_is_whitespace` | `bool` | HT, LF, VT, FF, CR, SPACE (9–13 and 32) |
| `ascii_to_lower` | `u8` | Converts only `A` through `Z` |
| `ascii_to_upper` | `u8` | Converts only `a` through `z` |
| `ascii_decimal_value` | `Option i32` | `some i32 0` through `some i32 9`, otherwise `none i32` |

Bytes 128–255 return false from every classification and remain unchanged by
case conversion. NUL is an ordinary byte. These functions require no IO,
allocation, or locale and do not decode UTF-8. Case arithmetic happens only
after a range check. Linux x86-64 with the Rust bootstrap compiler is tested;
PTX support is not verified.

JSON permits only SPACE, HT, LF, and CR, so its parser keeps its own whitespace
rule. DIMACS retains its existing separator and line handling as well: its
space helper skips SPACE, HT, and CR, LF is handled separately, and the clause
parser permissively skips other non-digit bytes, including VT and FF.

## Integer Text Module

[`std_core::integer_text`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/integer_text.fe) exports pure,
owner-returning decimal conversion functions for the full i32 range.

| Call | Result |
| --- | --- |
| `parse_i32_decimal source start end` | `(String, Result i32 ParseIntError)` |
| `write_i32_decimal_into dest offset value` | `(ArrayVL u8, Result i32 FormatIntError)` |

Parsing validates `0 <= start <= end <= string_len source` before reading the
half-open range `[start, end)`. Errors have no payload: `invalid_range` takes
priority, followed by `empty` for an empty valid range. A single leading `+` or
`-` is allowed; a sign alone gives `invalid_digit`. All remaining bytes must be
ASCII digits; leading zeros are accepted. Whitespace, NUL and non-ASCII bytes
are invalid. The first invalid digit or overflowing accumulation encountered
from left to right determines `invalid_digit` or `overflow`. Parsing consumes
the whole selected range, never trims or stops at a delimiter, and does not
change, allocate or retain input byte storage. It checks arithmetic before
multiplication/subtraction, accumulating negatively to handle -2147483648.

Writing emits ASCII decimal without a positive sign, leading zeros, NUL or
newline; zero is `0`. Success returns the number of bytes written (1–11), not
an end offset. A negative offset or one beyond capacity gives `invalid_offset`
before capacity checks. An offset equal to capacity is valid but always gives
`insufficient_capacity`. The required length is compared with
`capacity - offset` before any write. Failure preserves the entire buffer;
success preserves bytes outside the output range. The backing allocation and
handle stay unchanged: no resize, free, replacement or byte allocation occurs.
The caller updates its logical length and releases the returned owner on both
success and error. Existing aggregate results may allocate runtime shells.

These functions require no IO. Parsing takes linear time in bytes inspected;
writing takes at most 11 bytes of output and constant space. JSON and DIMACS
callers must keep their own token boundaries and grammar checks. Existing
parsers and ray-tracing pixel helpers retain their current behavior. i64,
floating point, other radices and allocating String formatting are outside
this API.

## Binary Integer Module

[`std_core::binary`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/binary.fe) exports pure functions for
unsigned 32-bit byte representations, with values represented as i64 in
0–4294967295. No new u32 type is introduced.

| Call | Result |
| --- | --- |
| `read_u32_le source offset` | `(String, Result i64 BinaryError)` |
| `read_u32_be source offset` | `(String, Result i64 BinaryError)` |
| `write_u32_le dest offset value` | `(ArrayVL u8, Result () BinaryError)` |
| `write_u32_be dest offset value` | `(ArrayVL u8, Result () BinaryError)` |

`BinaryError` has payload-free public variants `invalid_offset`,
`insufficient_bytes`, and `value_out_of_range`. Reads use String logical length;
writes use array capacity. Negative offsets and offsets beyond that boundary
are rejected first. Next, fewer than four remaining bytes gives
`insufficient_bytes`, including an offset exactly at the boundary. Writes then
validate the value range. All validation precedes byte access, and remaining
space is checked by subtraction before calculating any subsequent indices.

LE stores the least significant byte first; BE stores the most significant byte
first. Reads widen bytes to i64 before arithmetic; writes use division and
remainder. Host byte order, alignment, signed i32 shifts, UTF-8 and NUL
termination play no role. Valid String `len <= capacity` remains a caller
invariant.

Both success and error return the input owner. Reads preserve every input byte;
failed writes preserve the entire destination; successful writes change exactly
four bytes, preserving the exterior. These functions never retain or free the
input, allocate or grow byte storage, or replace its backing handle. Existing
aggregate result shells may allocate. Callers must release the returned owner
on either outcome and update any logical length themselves. Calls require no
IO and take constant time and space.

The initial target is the Rust bootstrap compiler on Linux x86-64. Existing
Safetensors APIs remain unchanged: this module does not provide file reads,
eight-byte lengths, F32 decoding, or format validation. Signed representations,
full-width unsigned 64-bit values, varints, automatic serialization, PTX and
self-host compiler extensions are outside this API.

## Deterministic xorshift transitions

CPU imports come from `std_core::random`; GPU imports come from
`std_core::random::ptx`. The four names are `xorshift32`, `xorshift64`,
`xorshift96` and `xorshift128`. CPU functions are pure; GPU functions require
only `#with PTX`. Both use the same public Copy state types from
`std_core::random`, with no implicit conversion:

| Function | Input and returned next state | Output |
| --- | --- | --- |
| `xorshift32` | `i32` | the next 32-bit state |
| `xorshift64` | `Xorshift64State { lo : i32, hi : i32 }` | both words, low word first |
| `xorshift96` | `Xorshift96State { x : i32, y : i32, z : i32 }` | next `z`, 32 bits |
| `xorshift128` | `Xorshift128State { x : i32, y : i32, z : i32, w : i32 }` | next `w`, 32 bits |

Negative i32 values represent unsigned 32-bit patterns. Left shifts discard
bits beyond the word; right shifts fill with zero. These exact transitions
use old fields on the right unless an intermediate is shown:

```text
32:  a = x XOR (x << 13); b = a XOR (a >> 17); next = b XOR (b << 5)
64:  X = concat(hi, lo); A = X XOR (X << 13); B = A XOR (A >> 7)
     N = B XOR (B << 17); next = {lo = low32(N), hi = high32(N)}
96:  t = x XOR (x << 13); n = (z XOR (z >> 3)) XOR (t XOR (t >> 19))
     next = {x = y, y = z, z = n}
128: t = x XOR (x << 11); n = (w XOR (w >> 19)) XOR (t XOR (t >> 8))
     next = {x = y, y = z, z = w, w = n}
```

The 64-bit implementation uses two i32 words and private helpers; it requires
neither unsigned types nor i64 conversions. CPU and PTX return identical bit
patterns from the same input.

```felis
#use std_core::random::Xorshift64State;
#use std_core::random::xorshift64;
#fn example : Xorshift64State {
    xorshift64 (Xorshift64State { lo = 1i32, hi = 0i32 })
}
// Inside a #with PTX function:
// std_core::random::ptx::xorshift64 (Xorshift64State { lo = 1i32, hi = 0i32 })
```

These are explicit state transitions: inputs remain available, with no global
state, time, IO or hidden seed update. Restore a sequence by constructing the
state from its saved fields in the listed order. Memory layout is not a
persistent format. Copying a state copies its sequence and does not establish
independent streams. All-zero input is accepted and stays zero; ordinary seeds
must be nonzero as a whole, while individual fields may be zero. There is no
automatic seed, checked constructor or default seed.

The selected nonzero-state periods are `2^32-1`, `2^64-1`, `2^96-1` and
`2^128-1`, following Marsaglia's [Xorshift RNGs (2003)](https://www.jstatsoft.org/article/view/v008i14),
sections 3, 3.1 and 4. Vector tests verify the selected transitions; they do not
enumerate these periods. The APIs provide no cryptographic or statistical
independence guarantee and do not substitute scrambled variants.

## Base64 Module

[`std_core::base64`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/base64.fe) exports pure conversions
for arbitrary bytes using the [RFC 4648](https://www.rfc-editor.org/rfc/rfc4648)
standard (`+/`) or URL-safe (`-_`) alphabet. Choose both options explicitly:
`Base64Alphabet::{standard,url_safe}` and `Base64Padding::{required,omitted}`.
There is no automatic detection or default. Encoding adds neither whitespace,
newline nor a NUL terminator. Decoded bytes need not be UTF-8.

| Call | Result |
| --- | --- |
| `base64_encoded_len length padding` | `Result i32 Base64Error` |
| `base64_decoded_len source alphabet padding` | `(String, Result i32 Base64Error)` |
| `base64_encode_into source dest offset alphabet padding` | `(String, ArrayVL u8, Result i32 Base64Error)` |
| `base64_decode_into source dest offset alphabet padding` | `(String, ArrayVL u8, Result i32 Base64Error)` |

Success returns the exact output byte count, rather than the end offset.
All conversions read only the input String's logical length. A valid initialized
String with `0 <= len <= capacity` is a caller precondition. Negative input
length for `encoded_len` gives `invalid_input`. Length arithmetic uses i64 and
rejects results above 2147483647 before narrowing. The maximum encodable input
length is 1610612733 with required padding, or 1610612735 without it.
There is no smaller fixed byte limit; destination capacity is the actual limit.

Decode is strict and checks the entire input even for `decoded_len`: no spaces,
CR/LF, NUL, non-ASCII bytes, or symbols from the other alphabet are accepted.
Required padding accepts a multiple-of-four input with 0–2 trailing `=` as
needed; missing, internal, excess padding and characters after padding fail.
Omitted padding rejects every `=` and lengths congruent to 1 modulo 4.
The last sextet must have zero low four bits for two final symbols, or zero
low two bits for three. Thus `Zh==`, `Zm9=`, `Zh` and `Zm9` fail even when their
padding mode would otherwise fit. Empty input is valid in all four configurations.

`Base64Error` has payload-free variants. Into calls apply this priority:

1. `invalid_offset` for an offset below zero or above destination capacity.
2. `invalid_input` for any malformed decode input.
3. `output_too_large` if the output length cannot fit a nonnegative i32.
4. `insufficient_capacity` if the length exceeds `capacity - offset`.

An offset at capacity is valid for empty output. All checks finish before the
first destination write, including a separate complete decode validation pass.
Failures preserve the entire destination. Success changes only
`[offset, offset + written)`. Both outcomes return both owners; input contents,
logical length and capacity stay unchanged. Neither byte allocation, growth,
replacement, retention nor implicit freeing occurs. Aggregate tuple/Result
shells may allocate; their ENOMEM retains the existing fatal allocation contract,
without a recoverable Base64 error or fatal-exit cleanup guarantee.
Time is O(n), extra byte working storage O(1), and no IO effect is required.

For example, encoding `foo` gives `Zm9v` (4 bytes). This code consumes both
returned owners on success and error; it requires no IO:

```felis
#use std_core::base64::Base64Alphabet;
#use std_core::base64::Base64Padding;
#use std_core::base64::base64_encode_into;
#use std_core::result::Result;
#use std_core::string::string_from_static;
#use std_core::string::string_from_arrayvl;
#use std_core::string::string_free;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_free;

#fn example : (unit : ()) -> () {
    #let (source, dest, result) = base64_encode_into
        (string_from_static "foo") (arrayvl_new u8 4i32) 0i32
        Base64Alphabet::standard Base64Padding::required;
    string_free source;
    #match result {
        Result::ok _ _ written => string_free (string_from_arrayvl dest written),
        Result::err _ _ _ => array_free dest,
    }
}
```

Array inputs use `string_from_arrayvl array logical_len`; Vec inputs use
`string_from_vec`. These consume the existing owner. The initial supported
target is Rust bootstrap Linux x86-64 CPU. Streaming, in-place conversion,
automatic output allocation, custom alphabets, MIME/PEM, PTX and self-host
extensions are outside this API. Base64 supplies neither encryption nor authentication.

## Clone and Copy

`std_core::Clone` and `std_core::Copy` are public compile-time contracts, also
available from `std_core::clone`. `Clone::clone T value : (T,T)` returns the
original and the clone; it does not change implicit moves or introduce Drop.
`#requires Copy t` permits generic reuse, and also satisfies Clone.
Copy follows the compiler's structural payload rules; unsafe marker declarations
and custom Clone semantics on a Copy type are rejected.

| Target | Clone semantics |
| --- | --- |
| Unit, bool, numeric scalars, StaticBytes, StandardDescriptor, Copy tuples/ordinary aggregates | Prescribed value copy; existing non-owning handle semantics remain |
| LeakBox T | Shallow immutable pointer copy; payload lives until process exit |
| Array/ArrayVL of i32/i64/f32/u8 or LeakBox T | Independent backing storage via array_clone |
| Vec i32/i64/f32/u8 | Explicit independent copy, preserving length and capacity |
| String | Explicit independent byte storage, preserving length and capacity |
| Rc i32/i64/f32/u8/bool | Explicit rc_share, increasing the owner count once |

Other resource types have no automatic Clone implementation. Allocation failures
retain the existing fatal contract; no recoverable clone-error value is added.
Both owners returned by a linear Clone must be consumed normally. See
[ownership rules](owned-values.md#ownership-rules) for generic and migration examples.

## Blocking TCP helpers

`std_core::net` provides Linux x86-64 CPU helpers written in Felis. All require
`#with IO` and effectful `<-` calls:

- `connect_ipv4 a b c d port -> Result FileDescriptor TcpError` validates
  octets 0..255 and port 1..65535 before creating a socket. It connects once,
  returning the successful descriptor to the caller. Connect failure, including
  EINTR, closes the created descriptor once and returns `TcpStage::connect`.
- `listen_loopback port backlog -> Result FileDescriptor TcpError` validates
  port 1..65535 and positive backlog before allocating, then binds 127.0.0.1.
  Failed bind/listen closes the newly created descriptor once.
- `listen_any_ipv4 port backlog -> Result FileDescriptor TcpError` binds
  0.0.0.0 on all IPv4 interfaces with the same validation and cleanup.
- `accept listener -> (FileDescriptor, Result FileDescriptor TcpError)` retries only EINTR (-4).
- `send_all fd buffer length -> (FileDescriptor, ArrayVL u8, Result i32 TcpError)` accepts
  an owned `ArrayVL u8`, requires 0 <= length <= capacity, and returns the same
  storage on success or error. Zero length succeeds without sending. Partial
  sends compact the remaining prefix in place; contents may change. No extra
  buffer is allocated or freed. EINTR retries, zero progress fails, and other
  negative errno values fail immediately. A successful count equals length.
- `close fd -> Result () i32` consumes the owner, calls close once and reports
  negative errno on failure. It returns no descriptor and never retries.

`TcpError::invalid_argument` reports validation failure. `TcpError::os stage
errno completed` retains a negative errno and completed byte count (zero for
non-send operations). `TcpStage` has `socket`, `bind`, `listen`, `accept`, `send`, `connect`.
`TcpError::zero_progress completed` distinguishes a zero-byte send.

```felis
#use std_core::net::send_all;
#use std_core::net::close;
// In an IO function, with an owned ArrayVL u8 payload and accepted fd:
#let (fd, payload, result) <- send_all fd payload length;
// Inspect Result; payload remains owned even on failure.
array_free payload;
#let _ <- close fd;
```

Descriptors are linear. Accept returns the listener on every outcome; send_all
returns the original fd and buffer even on validation failure. Callers must close a successful
connected socket, listener and each accepted descriptor exactly once; wrappers never close a
successfully returned fd automatically. Reads use `IO::sys_read`. These are
blocking sequential operations with no timeout, TLS, DNS or HTTP parser.
A stalled peer can block indefinitely. Fatal termination does not guarantee
cleanup. See the [low-level IO table](owned-io-ptx.md#host-io) for typed owner-return; PTX is unsupported.

## Reserving Vec capacity

`vec_reserve T vector additional` consumes and returns the linear vector without
changing its logical length, element order or values. `additional` counts from
len, not capacity. It validates length and the initialized prefix even for zero
or a request within capacity. Negative additional, len+additional overflow and
an unrepresentable doubling trap under the existing nonreturning array contract.
Insufficient capacity follows push's 0→1/doubling sequence, using one backing
resize after deciding the capacity; it does not saturate to i32::MAX. Push and
reserve share the capacity arithmetic. A request within capacity keeps the
backing mapping, but may allocate an ADT wrapper. Scalar initialization and
LeakBox/Rc empty slots follow existing array rules. Rc slots transfer their
actual callback/owner graph without retaining/releasing existing handles; use
`vec_share_get` to read them. Prefix validation may be linear in len. No IO,
recoverable allocator error or fatal cleanup guarantee is added. This API targets
the existing concrete Linux x86-64 CPU Vec element types.

## Bounded file reading

[`std_core::file`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/file.fe) exports:

```text
read_file_bytes : PathBuf -> i32 -> (PathBuf, Result (ArrayVL u8) ReadFileError) #with IO
```

`ReadFileError` has `invalid_limit`, `open_failed negative_errno`,
`read_failed negative_errno`, and `limit_exceeded`. The path owner and contents
are returned on both success and ordinary error. Negative limits are rejected
before opening. A zero limit succeeds only at immediate EOF. Success returns
an owned byte array whose physical length/capacity equals the bytes read; call
`array_free` on it. Errors return no partial data.

Short positive reads continue, zero means EOF, and negative results are errors;
EINTR/EAGAIN are returned without retry. A 4096-byte scratch buffer receives
`min(remaining, 4096)` bytes. At the limit a separate one-byte probe distinguishes
EOF, excess data and read failure without computing `max_bytes + 1` or writing
outside destination storage. Destination capacity starts at zero and grows only
when needed: double with a pre-overflow check, clamp to the limit, then take at
least the required length. It is resized to actual length at EOF. The API does
not reserve the entire limit up front; scratch, old/new storage and wrapper
allocations mean max_bytes alone is not a peak-memory bound.

Every opened fd receives one close call on ordinary success/error, and temporary
arrays are freed. Open failure creates no descriptor owner and does not close.
The helper consumes each successful descriptor with one close attempt, retaining
its existing result/error priority rather than reporting close errors;
the type checker does not enforce close, and the existing unit-valued close
cannot report close failure. Allocation/trap failures do not return owners or
guarantee cleanup, and there is no allocation-error variant.

The initial target is finite files on Linux x86-64 CPU. Concurrent file changes
have no snapshot guarantee: the result is the sequentially observed bytes.
Pipes/devices, including the final probe, may block; this is not a general
stream API. Existing Path/IO and Safetensors contracts are unchanged.

## Explicit Finish

`std_core::Finish` (also `std_core::finish::Finish`) is an ordinary pure trait
with `finish : t -> ()`. Call `Finish::finish Target value` explicitly to
consume an owner using its existing free/release operation. Instances are
provided for `String`, `ArrayVL T` and `Vec T` where T is i32, i64, u8, u32,
u64 or f32, and `Rc T` for those types plus bool. Explicit no-op instances
also exist for i32, i64, u8, u32, u64 and bool. There is no blanket instance,
including for Copy values. A constrained generic instance for `OwnedVec T`
requires `Finish T` and explicitly pops/finishes each element. Fixed-length
`Array T n` uses its existing explicit `array_free` API.

User structs/ADTs can implement Finish by decomposing the value and explicitly
finishing owned fields. Copy fields may be discarded normally. A generic caller
uses `#requires Finish t`; Finish implies neither Copy nor Clone. Resources
requiring IO (file descriptors, CUDA allocations) keep their explicit IO APIs.
Scope exit and control transfer never invoke Finish automatically. Fatal exit,
OOM, traps and unbounded recursive destruction retain their existing limits.

## Generic immutable Rc operations

`std_core::primitive::rc::RcPayload` is a compiler-managed structural constraint
for the existing immutable CPU payload subset. Generic share/release helpers
require it; `rc_read` also requires Copy, while `rc_read_shared` returns the
original owner and a payload with explicitly retained children. User impls
cannot extend this marker. Mutable arrays/Vec/String/device storage remain
ineligible. See [the ownership contract](owned-values.md#explicit-immutable-rc)
and [the public fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/generic-rc/src/main.fe).

## HTTP GET client

`std_http::{get,status,into_parts,free,Response,HttpError}` implements bounded
blocking HTTP/1.0/1.1 GET over numeric IPv4 on Linux x86-64 CPU. Host and target
owners are returned on every ordinary path; successful responses own raw header
and body buffers. See the [HTTP client guide](http-client.md) for signatures,
framing, limits, error stages, explicit cleanup and the Felis-to-Felis example.
HTTPS, DNS, chunked transfer and runtime deadlines are outside this subset.


## HTTP request server

`std_http::server::{Request,ServerError,receive,into_parts,free,error_status,send_json}`
adds blocking HTTP/1.1 origin-form request framing on caller-owned descriptors.
Limits are 8192 header bytes, 64 fields and 65536 body bytes. Request buffers
are explicitly consumed; JSON send returns the unchanged body owner. The
[server guide](http-server.md) defines signatures, CL/TE/Expect rejection, error
status mapping, accepted response statuses, cleanup and test procedures. Routing,
JSON/schema validation and descriptor close remain caller responsibilities.

## Naming closed library result types

Repeated library types can use a transparent alias:

```felis
#use std_core::result::Result;
#use std_core::string::String;
#use std_core::primitive::i32::i32;
#type_alias TextResult = Result String i32;
```

`TextResult` keeps the original Result/String identity and linear ownership.
Construct and match with the original `Result::ok`/`Result::err` constructors;
consume the returned String explicitly. An alias does not extend the supported
element types of Array/Vec or add new library operations. See the
[closed alias contract](declaration-forms.md#transparent-closed-type-aliases).

## Explicit representation visibility

`Vec`, `String` and `PathBuf` have private constructors. Existing public
operations remain available, with these additional consuming boundaries:

| Operation | Input and result | Invalid input |
| --- | --- | --- |
| `std_core::primitive::vec::vec_from_arrayvl` | `t`, `ArrayVL t`, `i32 len` → `Vec t`; moves the array without retain/clone | Invalid initialized prefix traps through `array_validate_prefix` |
| `std_core::path::pathbuf_into_parts` | `PathBuf` → `(ArrayVL u8, i32)`; transfers the complete backing array and logical length | Does not accept unchecked parts |

The array returned from a path includes its NUL terminator; consume it explicitly.
String factories use checked vector construction. See
[module visibility](module-visibility.md#constructors-and-struct-fields) for the
member syntax and migration from raw constructors. Fatal cleanup and the
independent Lean guarantees are unchanged.

## OwnedVec CPU container

`std_core::owned_vec` exports `OwnedVec T` and `owned_vec_new t capacity`,
`owned_vec_len t owner`, `owned_vec_reserve t owner additional`,
`owned_vec_push t owner value`, `owned_vec_pop t owner`,
`owned_vec_replace t owner index value`, and `owned_vec_free_empty t owner`.
The constructor is private. Len returns `(owner, i32)`; pop returns
`(owner, Option T)`; replace returns `(owner, previous T)`. Reserve and push
return the updated owner. Pop removes the last element; empty pop returns none.
Replace requires `0 <= index < len`, even when capacity is larger. Free requires
an empty container. Callers explicitly consume every removed value.

The dense initialized prefix is stored in OwnedSlots. Growth moves values with
full take/empty put, without Clone, retain, or implicit cleanup. Reserve measures
additional capacity relative to len, uses max(required, twice capacity), and
traps on negative requests, checked i32 overflow (including doubling), byte-size
overflow, or allocation failure. Zero capacity is legal. The current storage
uses a pointer table plus individual occupied-slot mappings, rather than a
contiguous native T buffer; growth is O(len + new capacity), and pop/replace
also map/unmap slot payload storage. It does not promise Rust Vec performance.
Fatal failure has no rollback or cleanup guarantee. Existing Vec APIs remain
available. `owned_vec_finish t owner` requires `Finish t`, pops and explicitly finishes
every element, then frees the empty storage. `Finish (OwnedVec t)` uses this
helper; nested OwnedVec values resolve the element constraint recursively.
PTX, iterators and sorting are outside this API.
OwnedSlots element/evidence restrictions apply; no Lean guarantee is expanded.

## Runtime key equality and hashing

`std_core::key::KeyEq` provides `key_eq T left right -> (left,right,bool)`;
`KeyHash` provides `key_hash T value -> (value,u64)`. Both are pure CPU
operations and return the original logical values in argument order. Use
`#requires KeyEq t` / `#requires KeyHash t` on generic functions. Instances
are supplied for i32, i64, u8, u32, u64, bool and String. A user nominal type
can implement them explicitly under the usual package/orphan rules. No float,
pointer-identity, aggregate derive or generic blanket instance is supplied.
These runtime traits are separate from the logical equality in `std_math`.

Equality must be reflexive, symmetric and transitive; equal keys must have equal
hashes. Collisions are legal and require equality checks. Implementations must
preserve logical contents and returned owners; keys must not change their
hash/equality while stored. The compiler checks signatures and ownership, not
these algebraic laws. The hash map retains bounded probing even for invalid
instances; logical lookup correctness then cannot be guaranteed.

Initial hashes use FNV-1a 64: offset 14695981039346656037, xor each byte then
multiply by 1099511628211 modulo 2^64. Integers use their full-width little-endian
two's-complement bits; bool uses one byte (0/1). String uses exactly its logical
bytes, including zero and invalid UTF-8, ignoring spare capacity and normalization.
An empty String hashes to the offset. Bucket selection must use unsigned u64
modulo before narrowing the result. Hashes are deterministic within the same
implementation, but are neither a stable persistence/wire format nor a
cryptographic or HashDoS-resistant hash. The algorithm may change.

See the [public fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/std-key/src/main.fe) for explicit
String cleanup and a custom key with deliberately colliding hashes. These APIs
add no IO, hidden clone/drop, PTX support or new Lean guarantee.

## Owning CPU hash map

`std_core::collections::hash_map` exports opaque `HashMap K V`. K and V may
be any finite CPU values accepted by OwnedSlots, including String, owning ADTs
and supported Rc payloads. Import functions explicitly and pass K/V as the first
two arguments. Contains/insert/remove/get_clone require `KeyEq K` and `KeyHash K`;
Clone, Copy and Finish are not requirements on the container.

| Function (after K V) | Result |
| --- | --- |
| `hash_map_new ()` | empty map, capacity 0 |
| `hash_map_with_capacity n` | empty map holding at least n entries before growth |
| `hash_map_len map` | `(map, live_entry_count)` |
| `hash_map_capacity map` | `(map, live_entry_capacity)` |
| `hash_map_contains_key map query` | `(map, query, bool)` |
| `hash_map_insert map key value` | `(map, Option (K,V))`, returning the complete old pair on replacement |
| `hash_map_remove map query` | `(map, query, Option (K,V))`, moving the matched pair out |
| `hash_map_pop_entry map` | `(map, Option (K,V))`, moving any one pair out |
| `hash_map_free_empty map` | `()`, requiring no live entries |
| `hash_map_get_clone map query` | `(map, query, Option V)`, additionally requiring `Clone V` |
| `hash_map_clear map` | empty map with the same capacity, requiring `Finish K` and `Finish V` |
| `hash_map_free map` | `()`, requiring `Finish K` and `Finish V` |

Queries are independent owners and are returned on both hit and miss. Insert
replaces both the old key and value, with no implicit destruction. The caller
must consume all returned owners. Pop requires no key traits. Drain by popping,
explicitly finishing each pair, then call free_empty, or use clear/free.
Get_clone invokes Clone on the matched value exactly once, restores the original
owner into its entry and returns the added owner; misses do not invoke Clone.
It never clones the key, and preserves len, keys and capacity. Copy values are
copied, String gets independent bytes and supported Rc gets one retained owner.
The returned owner remains valid after map termination and must be finished.
Clear visits every bucket once, explicitly finishes each live key then value,
resets all states to Empty and len/used to zero, and retains bucket capacity.
Free clears then frees all storage. Neither operation needs key traits or Clone;
Finish is pure and its order across entries is unspecified. A non-returning
Finish does not guarantee termination of remaining entries. There is no blanket
Finish instance for the map. See the [String fixture](https://github.com/spica314/felis-lang/blob/main/tests/hash-map/access-strings.fe)
and [word-count example](https://github.com/spica314/felis-lang/blob/main/tests/hash-map/access-count.fe) for explicit owner cleanup.

The initial implementation uses linear probing, unsigned u64 hash modulo the
bucket count, and equality after matching the cached hash. The bucket count B
is zero or a power of two at least eight; public capacity is B/2. Full buckets
own pairs in OwnedSlots; Empty and Deleted buckets own nothing. Searches pass
Deleted buckets, remembering the first reusable bucket, and stop after at most
B visits. Replacing an equal key preserves len and capacity. New entries grow
B when len+1 exceeds B/2, or rehash at the same B when insertion into Empty
would make Full+Deleted exceed B/2. Rehash moves pairs using cached hashes,
without Clone, retain, Finish, or repeated user hashing/equality.

Numeric state/hash arrays are zero-initialized. Entry access uses the existing
OwnedSlots take/put mappings, including during equality checks. Expected probe
cost is constant with a suitable hash, worst-case O(B); rehash is worst-case
O(B²). Clear/free scan O(B), plus each entry’s Finish cost. Pop scans O(B), so repeatedly popping a whole map can cost O(B²).
String hashing/equality also scans bytes. No iteration order, stable address,
cryptographic protection or Rust HashMap performance is promised.

Negative capacity, checked bucket/byte-size overflow and freeing a nonempty
map with free_empty are non-returning errors. Existing storage traps and allocation failure
contracts apply; fatal rollback/cleanup is not guaranteed. The private
constructor prevents direct state forgery. This CPU-only library adds no
compiler primitive, source borrow, implicit Drop, PTX or Lean guarantee.

## Stable CPU arena IDs

`std_core::arena` exports linear `Arena T` and Copy `ArenaId T`. Both have private
constructors. IDs contain a process-local arena identity and an i32 slot number;
copying an ID never copies or owns a node. Moving an arena or growing its storage
keeps every existing ID valid. IDs are never reused, including after freeing an
arena. An ID from another arena traps even when its type and slot number match.
There is no static lifetime invalidation, cross-process identity, thread safety,
compaction, deletion, ID reuse, PTX support or automatic graph cleanup.

All functions take an explicit Type[0] argument `t` first:

| Call after `t` | Result and contract |
| --- | --- |
| `arena_new capacity` | Empty arena; nonnegative capacity, including zero |
| `arena_len owner` | `(owner, i32)`; allocated slot count, including empty slots |
| `arena_insert owner value` | `(owner, ArenaId T)`; append a new occupied slot |
| `arena_take owner id` | `(owner, Option T)`; empty the slot, preserving the ID |
| `arena_put owner id value` | Updated owner; requires an empty slot |
| `arena_drain_next owner cursor` | `(owner, next_cursor, Option T)`; remove the first occupied slot at or after cursor |
| `arena_free_empty owner` | Unit; requires every slot empty |

Drain starts at zero. A returned value advances the cursor to its slot plus one;
none means the end and returns the allocated slot count. Cursor must be between
zero and that count inclusive. Foreign/stale IDs, out-of-range slots/cursors,
full-slot put and nonempty free trap. Allocation/size overflow also traps. Fatal
failure has no rollback or cleanup guarantee; consume every returned owner
explicitly. For a graph, take a node, reconstruct it and put it back before using
its ID again. Drain and explicitly finish every node before freeing the arena;
ID cycles do not cause recursive destruction or keep nodes alive.

The implementation uses `OwnedVec (Option T)` with its existing CPU element and
layout restrictions. Growth moves nodes without cloning/retaining their owners.
Access replaces a slot's Option and can allocate/unmap payloads, including for an
empty take. Drain scans holes linearly; free scans all slots. Growth inherits
OwnedVec's allocation and complexity bounds. No Rust arena performance or new
Lean/backend formal guarantee is claimed. The internal checked u64 identity
counter is shared by all arena element types in one executable; exhaustion traps
before wrapping. It does not store node pointers or allocate heap memory.

See the public [AST example](https://github.com/spica314/felis-lang/blob/main/tests/arena/graph.fe) for a String-owning expression
graph and symbol table; [the cycle example](https://github.com/spica314/felis-lang/blob/main/tests/arena/cycle.fe) shows mutually
referencing IDs and explicit node cleanup.

## F32 PTX approximations and tensors

`std_math::approx::ptx::exp_negative` is a PTX-only approximation for finite
`x <= 0`. It preserves the eighth-degree polynomial, range halving and repeated
squaring order; `x < -104` returns zero. Positive inputs, NaN/Inf and correctly
rounded exp are outside its contract. Importing this module does not require the
logical Nat/Eq modules. This extraction adds no mathematical error-bound proof.

`std_tensor::ptx::matmul_rhs_rows_f32 x w out m k n` uses contiguous X `[m,k]`,
W `[n,k]`, Out `[m,n]`, accumulating from zero in ascending j order. It has no
bias or transpose step. `causal_softmax_f32 scores out tokens heads` uses
`[heads,tokens,tokens]`, subtracts each causal row's maximum, evaluates exp,
accumulates and divides in ascending key order, and writes zero to future keys.
Inputs must be finite and dimensions positive. Rectangular cached attention is
outside this interface.

Both kernels have PTX effect, return every DeviceView, and perform no allocation,
free or IO. Read-only inputs may alias each other; output must not overlap any
input. Launch sufficient x threads (one per output element for matmul, one per
head/query row for softmax); extra threads are guarded. The caller must keep the
linear thread-index computation within signed i32 range.

Before allocating or launching, use the pure CPU predicates in `std_tensor::shape`:
`matmul_rhs_rows_f32_valid m k n x_len w_len out_len` and
`causal_softmax_f32_valid tokens heads scores_len out_len`. They reject nonpositive
dimensions, products exceeding signed i32 and buffers shorter than the required
element count. Extra buffer elements are permitted and untouched. Counts are
in elements; allocation byte-size bounds and alias checks remain caller duties.
Invalid arguments must not be launched. These low-level predicates impose no
model-specific token/head limits. Existing model entrypoints retain their own
capacity and byte-budget validation.

### CUDA BF16 module preparation

`std_core::cuda` provides `Bf16Mode`, `Bf16Fallback`, `Bf16LoadError`,
`Bf16Module`, and IO `load_bf16_module scalar candidate mode`. It queries the
current context's device, selects PTX 7.0/sm_80 only with confirmed capability,
and reports pre-execution compatibility fallback separately from other load
failures. Successful modules require explicit unload. See the
[CUDA selection contract](owned-io-ptx.md#per-artifact-targets-and-bf16-module-selection)
for exact modes, status preservation, typed loaded launch and caller obligations.


## Unicode classification

`std_unicode::category::is_letter cp` and `is_number cp` return `bool` for
Unicode16.0.0 General_Category L (Lu/Ll/Lt/Lm/Lo) and N (Nd/Nl/No). Invalid
scalar integers, surrogates and unassigned points return false. The functions
search static intervals without allocation. `is_white_space` uses the separate
official property; `std_unicode::unicode_version ()` returns static bytes
`16.0.0`. UTF-8 decoding stays in `std_core::utf8`.

Tokenizers choose their splitting rules and owner-return contracts.
`std_unicode::smollm2` preserves
L14/N15/White_Space14. The shared `ranges` adapter allocates only when a tokenizer
is loaded, never during a predicate call. See [official data, profiles, offline
regeneration and notices](https://github.com/spica314/felis-lang/blob/main/std/std_unicode/README.md).


## Packed BF16 warp MMA

`std_core::ptx` also exports `lane_id : i32`, the CTA-local `warp_index : i32`,
and `mma_bf16`, taking A/B packed
U32 tuples and an F32 accumulator tuple and returning an F32 tuple. This is
PTX-only with explicit sm_80, uniform loops and finite collective-free
reconvergence (including helper call contexts), and a checked block shape.
The default is `(32,1,1)`. An MMA artifact can declare a fixed wider block
with `#block_x`. See [the complete contract](owned-io-ptx.md#bf16-warp-mma).
It does not allocate or duplicate a DeviceView and adds no scalar BF16 type.

## Small CLI owner and IO contracts

The [file-statistics CLI and contract table](stdlib-cli-contracts.md) connects
ArrayVL/Vec/String/PathBuf ownership, bounded byte counting, EOF/errno, close
policy and integer/JSON output. `std_core::file::write_all_standard` completes
bounded standard-stream writes, returns the original array on every ordinary
outcome, and reports invalid length, errno plus completed count, or zero
progress. Positive short writes can compact the buffer; EINTR retries. See the
linked contract for exact signatures, cleanup and fatal-failure boundaries.


### Non-returning type

[`std_core::primitive::never::never`](https://github.com/spica314/felis-lang/blob/main/std/std_core/src/primitive/never.fe)
exports the builtin uninhabited type. Use
`#use std_core::primitive::never::never;` for a CPU helper that cannot return
normally. The same type can be bound directly with
`#bind_builtin "never" #as Bottom;`; aliases do not introduce values or a new
runtime representation. See [the never contract](declaration-forms.md#explicit-never-type)
for ownership, effect, PTX and composite-layout boundaries. There is no additional
automatic import and no change to existing IO builtin signatures.
