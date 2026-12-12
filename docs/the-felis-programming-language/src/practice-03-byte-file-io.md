# Practice: Byte File IO

Goal: copy file bytes to stdout and report the completed byte count in decimal
on stderr. Features: argv, String/PathBuf, syscall status, reusable buffer,
pure compaction and IO loops. Evidence: **CPU executed** on Linux x86-64.
Complete [source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-byte-file-io/src/main.fe),
[manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-byte-file-io/neco-package.json), and
[README](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-byte-file-io/README.md).

From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-byte-file-io -o /tmp/book-byte-file-io
printf 'hello' > /tmp/book-input
/tmp/book-byte-file-io /tmp/book-input
```

Expected: stdout `hello`, stderr `5` (no newline), exit 0. Empty input returns
stdout empty and stderr `0`; the multi-buffer test checks 200 binary bytes.
No argument exits 64, a nonexistent path exits 1, with no output in either case.

## Open only after checking argv

`main` checks `IO::argc ()` before `IO::arg 1i32`. It creates PathBuf, pushes
the copied argument String, frees the String, then opens the path. Open returns
`(path, Result FileDescriptor i32)`; the path is freed before matching the
Result. A failed open has no owner to close. A successful open is
closed once after `copy_file` returns `(input, status)`, including read/write errors.
String and path operations work on bytes, not a Unicode parser. Embedded NUL
retains Linux path semantics; this sample does not add path validation.

## Reuse bounded storage and complete each write

`copy_file` allocates one 64-byte buffer. It does not trust file size. Read
returns `(input, bytes, count)`; negative count exits the loop with status 2, zero is
EOF, and positive count goes to `write_all`. Each completed chunk contributes
to the total. Before writing, the helper checks total-count overflow against
i32 max and returns status 4 rather than wrapping.

`write_all` owns the buffer and a remaining count. A short positive write is
followed by the pure `compact` helper, which moves remaining bytes to the front
using owner-returning array reads/sets. The next syscall writes only that prefix.
Negative or zero write returns status 3 instead of looping forever. Syscalls
perform one operation; retry here is the application's policy. EINTR is treated
as an error, not automatically retried. A partial final failed chunk is not
included in the completed-byte count.

EOF/error break returns the buffer owner; `copy_file` frees it and formats the
count into a separate 11-byte buffer. The same write loop handles stderr output,
and the report buffer is freed even if reporting fails. Report failure returns
status 3. Descriptor close has the existing unit result, so close failures are
not reported by this API. The source has no normal return leaving path or byte
owners behind. Runtime traps/fatal exit do not guarantee all cleanup.

[IO fault tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/src/tests/owned_io.rs) establish the
single-syscall negative/partial-result contract. This chapter's regular-file
runs do not claim to have naturally forced every possible short or zero write;
the book fixture's targeted fault tests inject those cases separately.
See [Functions and IO](ch-05-functions-and-io.md),
[arrays and strings](ch-09-arrays-arrayvl-and-strings.md), and
[the IO reference](reference/owned-io-ptx.md).
