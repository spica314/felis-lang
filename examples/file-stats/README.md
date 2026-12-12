# File statistics

A small, CPU-only Felis CLI for Linux x86-64. It reads one file as raw bytes and
writes one JSON object containing its byte count and LF count. It needs no model
data, Python, GPU or network.

From the published `felis-lang/` root:

```sh
cargo build --offline -j2 -p neco-rs
cargo run --offline -j2 -p neco-rs -- build examples/file-stats
printf 'one\ntwo' > /tmp/file-stats-input
./examples/file-stats/.neco/main /tmp/file-stats-input
# {"bytes":7,"lines":1}
./examples/file-stats/.neco/main /tmp/file-stats-input 7
```

Usage: `main PATH [MAX_BYTES]`. PATH is a single nonempty literal file path;
there are no flags, stdin mode, multiple files, or directory traversal. `-` is
a literal filename. MAX_BYTES is an optional decimal i32 in 0..2147483647,
default 2147483647. A leading `+` and leading zeroes are accepted; spaces, an
empty number, trailing characters, negative values and out-of-range numbers
are rejected. The decimal parser also accepts `-0`, which means zero.

`bytes` includes every byte, including NUL, CR, and invalid UTF-8. `lines` counts
LF (`0x0a`) bytes, as `wc -l` does: an unterminated final line adds no LF;
CRLF adds one. Empty input produces `{"bytes":0,"lines":0}` and a newline.
The JSON has fixed keys, decimal integers and a final LF. It contains no input
path or input text, so no UTF-8 decoding or JSON string escaping is needed.

| Exit | Meaning |
| --- | --- |
| 0 | EOF observed, close succeeded, complete JSON written |
| 1 | Open failed |
| 2 | Read failed, including EINTR/EAGAIN |
| 3 | Output failed or made zero progress |
| 4 | Input exceeds MAX_BYTES |
| 5 | Close failed after otherwise successful reading |
| 64 | Invalid arguments |

Failures before output leave stdout empty. A write failure may leave a JSON
prefix; consumers must check the exit status. This example emits no stderr
messages. A read/limit error takes priority over a simultaneous close error.
Close is attempted once and never retried, including EINTR. Stdout writes retry
EINTR, complete positive short writes, and stop on zero progress or other errno.
SIGPIPE, external termination, allocation failure and fatal runtime traps have
no ordinary cleanup or exit-code guarantee.

The scan owns one 4096-byte buffer and retains only two checked counters. It
handles arbitrarily long lines without accumulating them or resizing storage.
It reads up to the remaining limit, then probes one byte to distinguish exact
EOF from excess input. The probe consumes one excess byte on failure. Both
counters fit i32 because LF count <= byte count <= MAX_BYTES; additions occur
only after checking the remaining range. Memory does not grow with file size.
A 64-byte buffer holds the final JSON (at most 40 bytes). Aggregate owner/result
shells can allocate; this is not a zero-allocation claim. Ordinary outcomes free
all owned buffers, argv strings and path storage and close every acquired file.

The file is an observed stream, not a filesystem snapshot. Files changing during
reading, special files and FIFOs follow blocking Linux read behavior. There is
no timeout or cancellation; reading/probing can block. A directory opens but
fails at read. Permission and other open/read errors use the corresponding
status above.

See [the owner and IO contract table](../../docs/the-felis-programming-language/src/reference/stdlib-cli-contracts.md) and the
[public source](src/main.fe). The only new shared API is
`std_core::file::write_all_standard`, a bounded standard-stream counterpart to
`std_core::net::send_all`. File counting and fixed-schema serialization remain
private example code.

Targeted checks from `felis-lang/`:

```sh
cargo test --offline -j2 -p neco-rs --test file_stats -- --nocapture
```

These compile the CLI and helper contract fixture for kernel-start and
libc-start. Python 3 and permission to ptrace the test's own child are required
for injected IO faults and allocation/descriptor observations. Tests include
empty/binary/UTF-8 input, CRLF, long lines, 4096-byte boundaries, exact/exceeded
limits, arguments, missing files, directories, short reads/writes, EOF, EINTR,
zero writes, errno before/after progress, close failure and error priority.
They require allocation/free/live-zero and exactly one close on ordinary
post-open outcomes. No whole-project suite or fatal-cleanup guarantee is implied.
