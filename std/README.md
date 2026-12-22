# Standard Library

This directory is reserved for the Felis standard library.

## Purpose

- Place source files that define the standard library under `std/`.
- Keep compiler tests, design notes, and requirement documents outside this
  directory.

## Directory Policy

- `std/` is the canonical top-level location for standard library code.
- Subdirectories may be added here as the standard library grows.
- Documentation about language or repository design should remain in `docs/`.
- Compiler test cases should remain in `tests/`.

## Current Layout

The [shared model building blocks](../docs/the-felis-programming-language/src/reference/standard-library.md#shared-model-building-blocks)
map the six common operations used by GPT-2, SmolLM2 and Qwen to their standard
modules and describe which decisions remain in each model project.

- `neco-package.json` is a workspace root manifest.
- `std_core/` contains pure ASCII byte helpers, primitive builtin bindings including full-width u32/u64 (including CPU Rc arrays and Vec sharing), CPU/PTX xorshift state transitions, CPU little-endian F32 decoding, and the `IO` effect package.
- `std_inference/` also exposes `http` for shared minimal model schema, routing,
  owner-return response serialization and private-constructor chat requests; see
  [the standard library API](../docs/the-felis-programming-language/src/reference/standard-library.md#minimal-model-http-wire).
  It contains CPU-only pure generation budget and stop-reason
  calculations in `control`, with no model, CUDA or HTTP dependency. See the
  [generation control contract](../docs/the-felis-programming-language/src/reference/standard-library.md#pure-generation-control).
- `std_http/` contains a bounded blocking numeric-IPv4 GET client in Felis; see
  the [HTTP client contract and example](../docs/the-felis-programming-language/src/reference/http-client.md). Its `server`
  module adds [bounded request receive and JSON send](../docs/the-felis-programming-language/src/reference/http-server.md).
- `std_math/` contains mathematics-oriented modules such as natural numbers
  and equality, shared proof/CPU owning lists, and runtime PTX approximations in `approx::ptx`.
- `std_unicode/` provides allocation-free official Unicode16.0.0 L/N and White_Space
  predicates, offline regeneration, and an explicit SmolLM2 compatibility profile.
  See [data and licenses](std_unicode/README.md).
- `std_tokenizers/` contains the validated, owner-returning pure CPU `byte_bpe`
  table, piece encoder and raw-byte decoder. See [its API](../docs/the-felis-programming-language/src/reference/standard-library.md#byte-level-bpe),
  including the explicit sparse-alphabet constructor.
- `std_tensor/` contains F32 PTX row-major tensor kernels and pure CPU
  shape/length validation in `shape`.
- `std_felis_parser/` provides an owned, lossless Felis lexer and a complete path
  fragment parser written in Felis. See [the API and grammar coverage](../docs/the-felis-programming-language/src/reference/felis-parser.md).
- `std_json/` contains the legacy JSON parser and a bounded strict parser for
  Safetensors headers, plus owned UTF-8/JSON-string byte cursors for large fixed
  schemas; it does not read files or decode tensor payloads. See
  [the JSON API contract](../docs/the-felis-programming-language/src/reference/standard-library.md) for cursor ownership,
  statuses and the 512-byte decoded-string limit. Bounded header strings share
  that decoder and construct their final chain once; their temporary 512-byte array is freed on ordinary success and error.
- `std_safetensors/` contains bounded Safetensors header byte reading, a pure F32 tensor index,
  and streaming single-tensor and batch F32 payload readers.
  The explicit `safetensors_typed_index` / `safetensors_read_bf16_f32_batch`
  entries also accept BF16/F32 mixtures and expand BF16 bits exactly to owned
  F32 arrays; existing F32 entries still reject BF16.
  `safetensors_read_f32_batch` consumes a path and selection, preserves request
  order and bounds the sum of selected elements. The owned batch is freed with
  `safetensors_f32_batch_free`; `safetensors_f32_batch_get` returns the batch
  and an independent owned tensor copy, freed with `safetensors_f32_tensor_free`.
  The single-tensor API remains available. Header JSON LeakBox nodes retain
  their process-lifetime contract. Private range/streaming tables are read as
  arrays with their original logical lengths and returned as the same vector
  owners, avoiding repeated temporary shells. See the [payload and batch contracts](../docs/the-felis-programming-language/src/reference/standard-library.md#safetensors-f32-payload-reader)
  for validation, error cleanup and extraction costs.

## Random state transitions

`std_core::random` exports pure `xorshift32/64/96/128`; the same names in
`std_core::random::ptx` require `#with PTX`. Both use the common public states:
`i32`, `Xorshift64State { lo, hi }`, `Xorshift96State { x, y, z }`, and
`Xorshift128State { x, y, z, w }`. Every field is i32 and Copy. Results are the
next state; 96/128-bit outputs are its final `z`/`w` word, while 64-bit output
is both `lo/hi` words. Whole-state nonzero seeds are required for ordinary
sequences; zero is accepted and remains zero. Save and restore field bit
patterns and their order, rather than relying on memory layout.

For exact coefficients, transitions, output widths, imports and examples, see
[the public random API contract](../docs/the-felis-programming-language/src/reference/standard-library.md#deterministic-xorshift-transitions).
There is no automatic seed, IO, hidden global state or independent-stream guarantee.

## Base64

`std_core::base64` provides `base64_encoded_len`, `base64_decoded_len`,
`base64_encode_into` and `base64_decode_into` without IO. Explicit
`Base64Alphabet::{standard,url_safe}` and `Base64Padding::{required,omitted}`
select four configurations. Decode validates every byte, padding placement and
canonical trailing bits. No whitespace skipping or automatic detection occurs.
Into calls return the source and destination owners on success and failure;
failures preserve the whole destination and success returns the byte count.
Byte storage never grows or gets replaced; aggregate shells may allocate.
For error priority, limits, strict format rules and a complete owner cleanup
example, see [the public Base64 contract](../docs/the-felis-programming-language/src/reference/standard-library.md#base64-module).

`std_core::Clone` / `std_core::Copy` expose explicit owner-pair cloning and structural
generic reuse. Supported owned implementations and failure/cleanup rules are
documented in [the standard library guide](../docs/the-felis-programming-language/src/reference/standard-library.md#clone-and-copy).

`std_core::primitive::u32` and `u64` expose unsigned Copy types, modulo
arithmetic, unsigned comparisons, normalized shifts and explicit integer bit
conversions on CPU/PTX. Vec/Rc Clone instances include them; owned arrays and
typed CUDA transfers preserve all bits. See the
[public numeric API](../docs/the-felis-programming-language/src/reference/standard-library.md#unsigned-3264-bit-integers).
Existing binary u32 readers retain their i64 return values.

`std_core::net` exports blocking Linux CPU `connect_ipv4`, `listen_loopback`, `listen_any_ipv4`, `accept`,
`send_all`, `close`, `TcpError` and `TcpStage`. For example, in an IO function,
`#let (fd, buffer, result) <- std_core::net::send_all fd buffer length;` returns
owned `ArrayVL u8` storage even on error; inspect the Result, free the buffer,
and close the descriptor explicitly. `send_all` may compact buffer contents.
Connect accepts a numeric IPv4 address and nonzero port; connect failure
closes the socket without retrying EINTR. Both listeners require nonzero ports.
`listen_loopback` binds 127.0.0.1 and `listen_any_ipv4` binds 0.0.0.0.
Accept and send retry EINTR only,
and errors retain negative errno plus bytes completed. FileDescriptor is linear: send_all and accept return the original owner; close
consumes it and reports `Result () i32` without retry. StandardDescriptor provides
Copy standard streams without close rights. No timeout or fatal-exit cleanup is guaranteed.
See [the TCP contract](../docs/the-felis-programming-language/src/reference/standard-library.md#blocking-tcp-helpers).

## Checked i32 arithmetic

`std_core::primitive::i32` also exports pure Felis functions `i32_checked_add`
and `i32_checked_mul`, each taking two Copy i32 arguments and returning
`Option i32`. `some` contains the exact in-range result; `none` means arithmetic
overflow. They widen both operands to i64 before computing and check the i32
bounds before narrowing. No IO is required. The initial guarantee is Linux
x86-64 CPU; PTX support is not extended. Existing wrapping `i32_add`/`i32_mul`
are unchanged. See the [API and size-calculation example](../docs/the-felis-programming-language/src/reference/standard-library.md#primitive-module).

## Owned byte-string append

`std_core::string::string_append_static dest suffix` returns the updated String;
`string_append_string dest source` returns `(updated dest, original source)`.
Pass independent owners and free both returned Strings. These IO-free operations
copy arbitrary logical bytes (including NUL/non-UTF-8), exclude static storage's
terminator and preserve the source length/capacity. Empty appends still validate
inputs. Capacity is decided before copying with existing Vec doubling, using at
most one backing resize and no per-byte String/Vec reconstruction. Invalid input,
size/doubling overflow and allocation failure do not return; fatal cleanup is
not guaranteed. Initial support is Linux x86-64 CPU. See the
[String contract](../docs/the-felis-programming-language/src/reference/standard-library.md#string-module).

## Reserving Vec capacity

`std_core::primitive::vec::vec_reserve T vector additional` reserves space for
additional elements beyond len and returns the updated owner. It preserves
length, values and Rc ownership. See the [capacity and failure contract](../docs/the-felis-programming-language/src/reference/standard-library.md#reserving-vec-capacity)
and [runtime checks](../tests/README.md#vec-reserve).

`std_core::file::read_file_bytes path max_bytes` reads a bounded finite file on
Linux x86-64 CPU with `#with IO`, returning `(PathBuf, Result (ArrayVL u8)
ReadFileError)`. Both ordinary outcomes return the original path owner. Success
has exactly the observed byte length and must be freed by the caller; errors
return no partial array. Negative limits fail before open; zero accepts only
empty input. See [the file contract](../docs/the-felis-programming-language/src/reference/standard-library.md#bounded-file-reading)
for growth, error and cleanup boundaries.

The strict JSON and mixed Safetensors APIs also provide explicit aggregate
header string budgets: `json_parse_header_with_string_limit`,
`safetensors_typed_index_with_string_limit`, and
`safetensors_read_bf16_f32_batch_with_string_limit`. See the
[standard library guide](../docs/the-felis-programming-language/src/reference/standard-library.md) for bounds. Existing
entries retain their 32 KiB default; Qwen explicitly uses 64 KiB.

## Explicit Finish

`std_core::Finish` exposes pure, explicit owner termination through ordinary
trait dispatch. Concrete String, numeric ArrayVL/Vec and scalar-payload Rc
instances wrap their existing free/release APIs. Explicit no-op Finish instances
cover i32/i64/u8/u32/u64/bool. User types can implement the
same contract; generic callers use `#requires Finish t`. There is no implicit
Drop or blanket implementation. `std_core::owned_vec::owned_vec_finish` and
`Finish (OwnedVec t)` require `Finish t`, pop and finish each element explicitly,
and free the empty storage; nested owning vectors use the same rule. See the [instance list and limits](../docs/the-felis-programming-language/src/reference/standard-library.md#explicit-finish).

`std_core::primitive::rc` also exports the compiler-owned `RcPayload` constraint
and `rc_read_shared`. They support explicit generic CPU share/read/release
helpers over immutable payloads; read retains child Rc handles through the
existing callback. Ordinary `rc_read` requires Copy. See the
[ownership guide](../docs/the-felis-programming-language/src/reference/owned-values.md#explicit-immutable-rc).

`Vec`, `String` and `PathBuf` expose factory/consuming operations and keep their
constructors private. Use `std_core::primitive::vec::vec_from_arrayvl` for a checked
initialized prefix and `std_core::path::pathbuf_into_parts` to consume a path into
its backing NUL-terminated array and length. See the
[module access rules](../docs/the-felis-programming-language/src/reference/module-visibility.md#constructors-and-struct-fields).

## Logical Nat and equality checking

From `felis-lang/`, `cargo run --offline -p neco-rs -- check-proofs std/std_math`
checks thirteen theorems: four Eq helpers, five Nat addition laws and four
List laws (append right identity/associativity, reverse of append, and reverse
involution). The separate public-import example package
`std_math/examples/equality` is a member of this workspace; audit it with
`cargo run --offline -p neco-rs -- check-proofs std/std_math/examples/equality`.
See the [equality API](../docs/the-felis-programming-language/src/reference/standard-library.md#equality) for argument order,
universes and transport limitations.
It requires no entrypoint, Lean or GPU. Structural recursion and an explicit
indexed equality motive are described in the [proof guide](../docs/the-felis-programming-language/src/reference/proof-checking.md).
Public Nat/addition and owning List append/reverse imports execute on CPU;
`std_math/examples/list` is the separate public consumer for shared List proofs
and runtime operations. See the [List API](../docs/the-felis-programming-language/src/reference/standard-library.md#owning-list-and-checked-reverse).
Generic owning length and parameterized local proof witnesses remain unsupported.


`std_core::owned_slots` adds opaque typed CPU storage for owned elements. Its
new/len/take/put/free_empty API returns owners explicitly and uses Option for empty
slots and overwritten values. See [the ownership contract](../docs/the-felis-programming-language/src/reference/owned-values.md#typed-owning-slots).

## OwnedVec CPU container

`std_core::owned_vec` provides an opaque, dense, move-only container using
OwnedSlots. Push/reserve return the owner; pop and replace transfer removed
values to the caller. Drain values explicitly before free_empty. Growth does
not clone or retain; fatal failure has no cleanup guarantee.
See [the complete API and costs](../docs/the-felis-programming-language/src/reference/standard-library.md#ownedvec-cpu-container).

## Runtime keys

`std_core::key::{KeyEq,KeyHash}` provides pure owner-return equality and hashing
for i32/i64/u8/u32/u64/bool/String and explicit user-defined instances. See the
[runtime key contract](../docs/the-felis-programming-language/src/reference/standard-library.md#runtime-key-equality-and-hashing)
for laws, exact byte hashing and the nonpersistent/noncryptographic boundary.

## Owning hash map

`std_core::collections::hash_map` provides opaque `HashMap K V` and explicit
new/with_capacity/len/capacity/contains_key/insert/remove/pop_entry/free_empty/
get_clone/clear/free
operations (function names start with `hash_map_`, with K/V as first arguments).
Only key lookup operations require KeyEq/KeyHash. Insert returns a replaced
pair; remove returns the query and removed pair; callers finish every owner.
Pop and free_empty need no Clone/Finish or key traits. Storage uses bounded
linear probing and move-only rehash over OwnedSlots. Get_clone requires Clone V,
returning the query and a new value owner while preserving the stored pair.
Clear/free need only Finish K/V and scan once; clear retains capacity. See
[contracts and complexity](../docs/the-felis-programming-language/src/reference/standard-library.md#owning-cpu-hash-map) and
the [String example](../tests/hash-map/strings.fe). CPU only; no automatic Drop
or new Lean guarantee.

## Stable CPU arena IDs

`std_core::arena` provides linear `Arena T` and Copy `ArenaId T` with private
constructors. Edges own IDs, while the arena owns nodes. Take/put updates a node
without invalidating its ID; insert never reuses a slot. Foreign and stale IDs
trap through a process-local, checked u64 identity. Drain moves each node to its
caller for explicit cleanup before free_empty. String-owning ASTs and ID cycles
need no shared mutable Rc. See [the arena contract](../docs/the-felis-programming-language/src/reference/standard-library.md#stable-cpu-arena-ids)
for signatures, bounds, complexity, element restrictions and fatal cleanup limits.

## UTF-8 and bounded JSON string codecs

`std_core::utf8` supplies pure scalar scanning and checked replacement.
`std_json::json_cursor_bytes_into` decodes into a caller-owned buffer. Its
length sets the byte budget. Reuse both arrays and read only the returned
prefix after a successful decode.

`std_json::json_cursor_bytes_with_limits` makes per-string/aggregate budgets
explicit, while the old cursors retain their 512-byte limit.
`json_escape_utf8_into` validates the whole source prefix and capacity before
writing, and preserves the destination on failure. See the
[codec API and ownership contract](../docs/the-felis-programming-language/src/reference/standard-library.md#utf-8-and-bounded-json-strings).
These CPU APIs require neither model data nor CUDA.

The runtime PTX helpers `std_math::approx::ptx::exp_negative` and
`std_tensor::ptx::{matmul_rhs_rows_f32,causal_softmax_f32}` share model-independent
F32 operations. `std_tensor::shape` provides CPU dimension/length checks before
allocation and launch. See [the standard library guide](../docs/the-felis-programming-language/src/reference/standard-library.md#f32-ptx-approximations-and-tensors)
for layout, finite-input, overflow and non-overlap requirements. Approximation
imports do not require the logical Nat/Eq library.

The Safetensors checked mixed-batch reader has explicit `preserve_bits` and
`finite_only` policies and a separate checked error type. Model wrappers share
its split-word F32/BF16 range decoder through `safetensors_read_tensor_into`,
plus skip/EOF helpers, while retaining their own schemas and weight ordering.
See [the API contracts](../docs/the-felis-programming-language/src/reference/standard-library.md#checked-model-loading) for
partial-array, descriptor and cleanup responsibilities.

## Small CPU CLI and complete standard-stream writes

The [file-statistics example](../examples/file-stats/README.md) counts raw bytes
and LF bytes with bounded streaming reads and explicit close/error handling.
`std_core::file::write_all_standard` returns the original byte-array owner and
`Result i32 WriteAllError`, completes short writes and retries EINTR. See the
[owner/IO contract table](../docs/the-felis-programming-language/src/reference/stdlib-cli-contracts.md) for compaction,
progress, failure, cleanup and allocation limits. No model data or GPU is needed.

## SHA-256

`std_core::sha256::digest data n` hashes the first `n` bytes of an
`ArrayVL u8`. It returns the unchanged array and a new 32-byte digest in
big-endian order. A negative length or a length beyond the array returns
an empty digest. The caller owns both arrays.

`std_core::sha256::matches data n expected` returns the unchanged array
and a boolean. The expected digest is a `StaticBytes` literal with exactly
64 lowercase hexadecimal characters. Invalid lengths and malformed values
return false. Use this for public checksums. Comparison can stop at the
first difference.

`std_core::sha256::matches_reader fd n expected` checks a stream from its
current position with a 64 KiB buffer. It requires exactly `n` bytes followed
by EOF. Read errors, extra bytes and premature EOF return false. The caller
receives the descriptor back and must close it.
