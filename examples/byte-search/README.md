# Byte search

A small Linux x86-64 CPU CLI that counts overlapping literal byte matches in
one or more files. It needs no model data, Python, GPU or network to run.

From the published `felis-lang/` root:

```sh
cargo build --offline -j2 -p neco-rs
cargo run --offline -j2 -p neco-rs -- build examples/byte-search
printf 'ababa' > /tmp/byte-search-one
printf 'nothing' > /tmp/byte-search-two
./examples/byte-search/.neco/main aba 100 /tmp/byte-search-one /tmp/byte-search-two
# {"file":1,"matches":2}
# {"file":2,"matches":0}
```

Usage: `main PATTERN MAX_BYTES PATH...`. PATTERN is 1..256 raw argv bytes;
MAX_BYTES is a required decimal i32 in 0..2147483647, applied independently to
each file. A leading `+`, leading zeroes and `-0` are accepted. Negative values,
whitespace, empty numbers, trailing characters and overflow are rejected.
At least one nonempty literal path is required. Every argument is validated
before any file is opened or output is produced. There are no flags: `-` and
`--help` are literal paths. There is no stdin, directory traversal or regex.

Patterns and input are compared byte for byte without decoding, normalization,
case folding or newline processing. Valid UTF-8 strings therefore match their
encoded bytes; invalid UTF-8 is accepted too. Input can contain NUL; argv cannot
contain NUL. LF/CR bytes have no special meaning. Matches may overlap (`aaa`
contains two `aa` matches), cross read boundaries and span lines. Empty files
have zero matches. Match state resets for each file, including repeated paths.

Output is JSON Lines with exactly `file` then `matches`, decimal integers and a
final LF per file. `file` is the 1-based position in PATH..., not a path string;
path/text escaping and UTF-8 validation are unnecessary. A zero match count is
a successful result. File order is argument order.

| Exit | Meaning |
| --- | --- |
| 0 | All files reached EOF, closed successfully and produced complete records |
| 1 | Open failed |
| 2 | Read failed, including EINTR/EAGAIN |
| 3 | Output failed or made zero progress |
| 4 | A file exceeds MAX_BYTES |
| 5 | Close failed after otherwise successful reading |
| 64 | Invalid arguments |

Processing stops at the first failure. Previous complete records remain on
stdout; no subsequent file is opened. Open/read/limit/close failure produces no
record for the failing file. Output failure can leave a prefix of its record;
consumers must inspect exit status and must not treat a prefix as a complete
result. No stderr diagnostics are emitted. Read/limit errors take priority over
close errors. Each acquired descriptor is closed once, including on read/limit
failure; close is never retried, including EINTR. Output begins only after that
file's close succeeds. Writes finish positive short writes, retry EINTR and
stop on zero progress or other errno using `file::write_all_standard`.

A 4096-byte input buffer, an at-most-256-entry i32 prefix table and a bounded
pattern owner implement streaming KMP search. The prefix table is built once,
reused across files and freed with the pattern on success or recoverable
failure. There is no whole-file copy, growing line buffer or per-byte storage
resize. The transition examines only initialized prefix entries. Matches <=
bytes <= MAX_BYTES, so checked remaining-byte reads also bound match arithmetic.
At the exact limit a one-byte probe distinguishes EOF from excess input; an
excess probe consumes one byte. Ordinals fit i32 because they derive from argc.
A 64-byte output buffer holds the record (at most 41 bytes). Temporary owner and
result shells can allocate; this is not a zero-allocation claim.

Files are observed streams, not snapshots. Changing files, special files and
FIFOs follow blocking Linux read behavior; even the EOF probe can block. There
is no timeout/cancellation. Directories fail on read. SIGPIPE, forced process
termination, OOM and fatal runtime traps have no ordinary cleanup guarantee.
Only success and recoverable outcomes promise explicit buffer/string/path
cleanup and descriptor close. PTX and i32-maximum-sized real files are untested.

This example reuses existing ArrayVL, String byte access, integer text, PathBuf
and IO APIs. Its streaming matcher and fixed-schema serializer remain private;
no new public helper or API rename is justified by this example. See the
[owner and IO contract table](../../docs/the-felis-programming-language/src/reference/stdlib-cli-contracts.md).

Targeted checks from `felis-lang/`:

```sh
cargo test --offline -j2 -p neco-rs --test byte_search -- --nocapture
```

Both kernel-start and libc-start are covered: binary/UTF-8 input and patterns,
overlaps, KMP fallback, long and boundary inputs, exact/exceeded/zero limits,
multiple files, argument rejection and partial failure. The tests' observer uses
Python 3 and ptrace of its own child for short read/write, early EOF, errno,
EINTR/EAGAIN, probe and close faults. It checks the preserved first record,
absence of later opens, matching allocation/free counts, zero live observed
allocations and exactly one close per acquired descriptor. Python and ptrace
are test dependencies only. Whole-project verification belongs to the auditor.
