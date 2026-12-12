# book-byte-file-io

Complete teaching source for [practice-03-byte-file-io](../../../docs/the-felis-programming-language/src/practice-03-byte-file-io.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-byte-file-io -o /tmp/book-byte-file-io
/tmp/book-byte-file-io /tmp/book-input
```

Prepare `/tmp/book-input` with the bytes to copy.

Copy argv[1] bytes to stdout; completed count on stderr, without newline. Empty/5/200 bytes give 0/5/200. Exit 64 for no argument, 1 for missing file, 2 read error, 3 write/report error, 4 counter overflow.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.
