# Small CLI ownership and IO contracts

The [file-statistics CLI](https://github.com/spica314/felis-lang/blob/main/examples/file-stats/README.md) and
[multiple-file byte search](https://github.com/spica314/felis-lang/blob/main/examples/byte-search/README.md) combine existing
byte/collection/path APIs with explicit IO ownership. These are Linux x86-64 CPU
contracts. Ownership is explicit; there is no automatic Drop or error unwinding.

| API family | Owner flow and success | Recoverable failure / termination |
| --- | --- | --- |
| `arrayvl_new`, `array_get/set/len`, `array_free` | Factory owns storage; accessors return the same array; free consumes it | Invalid size/index or OOM is fatal, rather than Result; no fatal cleanup guarantee |
| `vec_new/push/reserve/len/capacity`, `vec_arrayvl` | Owner is first after element type; updates return Vec; consuming conversion transfers backing storage | Invalid sizes, overflow/growth failure and OOM are fatal; reserve does not change logical length |
| `string_new/push_u8/append_static/len/free` | Destination first; returned String owns bytes; append_string also returns the independent source owner | Bytes need not be UTF-8; invalid capacity/overflow/OOM is fatal |
| `string_get_u8`, `string_find` | Byte accessor returns String plus byte; find returns both String owners and Option byte offset | get outside logical length traps; find returns none for invalid starts or no match; empty needle matches a valid start, including EOF |
| `pathbuf_new/push/into_parts/free` | Path first; push returns both path and source String; into_parts transfers the NUL-terminated backing array | Invalid sizes/overflow/OOM are fatal; do not assume a recoverable path allocation error |
| `parse_i32_decimal source start end` | Returns the original String and Result; no source mutation | Invalid range, empty, invalid digit and overflow return errors; caller frees returned String |
| `write_i32_decimal_into dest offset value` | Returns array and Result byte length; writes only the formatted range | Invalid offset/capacity returns unchanged array; caller frees it |
| `IO::sys_open path flags mode` | Returns original PathBuf plus new linear FileDescriptor | Negative errno in Result, original path retained, no descriptor acquired |
| `IO::sys_read fd bytes length` | Returns same descriptor and byte array plus count | Zero is EOF; positive short count is data; negative errno preserves both owners |
| `IO::sys_write fd bytes length` | Returns same descriptor/array and count (Copy standard descriptors do not need returning) | Positive short write is progress; zero is no progress; negative errno retains owner; one syscall, no automatic EINTR retry |
| `IO::sys_close fd` | Consumes descriptor, returns `Result () i32` | Consumes even on negative errno; never retry using a reconstructed owner |
| `file::read_file_bytes path maximum` | Returns PathBuf and Result of exact-length owned bytes | Invalid limit/open/read/limit errors return path and no partial array; attempts close once, ignores close error |
| `file::write_all_standard fd bytes length` | Returns same array and Result of completed byte count | Invalid length, OS errno/progress or zero-progress error retains array; see below |

The table summarizes existing contracts; it does not change low-level IO,
`read_file_bytes`, Vec, String, PathBuf or integer formatting behavior. See
[owned values](owned-values.md), [owned IO](owned-io-ptx.md) and the
[standard library API](standard-library.md) for full signatures and limits.
The CLI uses streaming IO instead of `read_file_bytes` because counting does not
need an owned copy of the whole file and must report close failures. Its private
serializer handles only fixed JSON keys and integers; general JSON text belongs
to `std_json`, with its own UTF-8 and string-budget rules.

## Complete writes to standard streams

```felis
#use std_core::file::write_all_standard;
#use std_core::file::WriteAllError;
// In an IO function; buffer is an independent ArrayVL u8 owner.
#let stdout <- IO::stdout;
#let (buffer, result) <- write_all_standard stdout buffer length;
// Inspect Result, then free buffer on either outcome.
array_free buffer;
```

Signature:

```text
write_all_standard : StandardDescriptor -> ArrayVL u8 -> i32
                  -> (ArrayVL u8, Result i32 WriteAllError) #with IO
WriteAllError::invalid_length
WriteAllError::os negative_errno completed_bytes
WriteAllError::zero_progress completed_bytes
```

This is a bounded helper, not an additional descriptor or raw syscall API. Pass
`IO::stdout`, `IO::stderr`, or another existing Copy StandardDescriptor. Owned
file/socket descriptors continue to use their explicit owner-return APIs;
`net::send_all` remains the socket counterpart with MSG_NOSIGNAL. No existing
entrypoint is renamed, removed or changed. File statistics and byte search are call sites;
legacy teaching examples retain their local write policy.

The helper validates `0 <= length <= physical array capacity` before any write.
Invalid lengths return `invalid_length` and leave the entire array unchanged.
Zero length succeeds with zero without a syscall and also preserves all bytes.
Success contains exactly length. Positive short writes compact the unsent prefix
forward in the same array; no backing storage resize/copy allocation occurs.
Compaction may change the contents even on a later failure; callers must not
assume the original bytes remain. Failure returns only the same array owner;
`os` carries the negative errno and total completed bytes, while zero progress
carries the total completed bytes. Previously written output cannot be rolled
back. The suffix beyond the requested length is never written or compacted.

EINTR (`-4`) retries without changing progress; other errors (including EAGAIN)
return immediately. A zero write returns `zero_progress` instead of spinning.
All progress arithmetic is bounded by the validated length, at most i32::MAX.
The helper does not close the Copy standard descriptor. It requires IO and is
CPU-only; neither PTX support nor Lean proof guarantees are added.

Like `net::send_all`, compaction can recopy an unsent suffix repeatedly when the
OS produces many short writes. Use bounded output buffers, as the CLI does;
this is not an unbounded streaming-output optimization. Result/tuple shells can
allocate, but the buffer is never replaced or resized. OOM, invalid runtime
state, SIGPIPE or process termination need not return or clean up. This helper
uses ordinary write, so it does not suppress SIGPIPE as socket send does.

## Observed API friction and scope

Existing owner-first collection, String and PathBuf operations, the integer
formatter and explicit descriptor return already suffice for this CLI. No new
container, counting trait, integer-width API, general serializer, rename or
implicit cleanup is needed. Documenting byte/LF semantics, EOF probes, error
priority and the difference between fatal allocation and recoverable IO failure
resolves the main contract ambiguity. Positive short writes needed a small
shared owner-return operation; the helper follows `net::send_all`'s progress and
EINTR conventions while using a standard descriptor.

The current compiler selects ordinary owned stdlib modules through a fixed
module list. The initial file-statistics delivery extended the existing file
module without adding a stream module or changing compiler dispatch. Byte
search reuses that module unchanged.

## Multiple-file byte search: a second API check

The byte-search example validates all arguments before IO, retains one pattern
owner across files and frees each temporary argv/path owner independently.
`String` exposes byte access without requiring UTF-8, so a byte pattern needs no
new text type. `string_find` already covers an owned in-memory haystack with
owner return, a byte offset and recoverable invalid-start/no-match results.
It does not carry partial matching state across independent read buffers.
Converting whole files to String merely to use it would add storage and weaken
the explicit close-error policy. A private streaming KMP state (pattern plus
ArrayVL prefix table) solves that example requirement without a new public
search framework, borrow type or collection API. This is application-specific
state, rather than evidence of inconsistent String ownership.

The example also makes partial failure observable: each successfully read and
closed file produces an ordinal/count record; the first failure stops later
opens and preserves prior records. Read/limit errors outrank close errors;
close consumes its owner once on every outcome. `read_file_bytes` retains its
existing close-error policy and whole-file allocation; no second read helper
is added to conceal that policy difference. Shared `write_all_standard` handles
both CLIs' bounded records, including partial writes and returned buffer owners.

The second example finds documentation and composition needs, but no additional
common helper whose semantics have been demonstrated at multiple call sites.
No public API changes or migrations are necessary for this delivery. A broader
organization of stdlib IO and comparison of more APIs remain future work; two
examples do not establish that every stdlib API is uniform.
