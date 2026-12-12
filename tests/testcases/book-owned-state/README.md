# book-owned-state

Complete teaching source for [practice-01-owned-state](../../../docs/the-felis-programming-language/src/practice-01-owned-state.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-owned-state -o /tmp/book-owned-state
/tmp/book-owned-state
```

Zero and four elements; original sum 4, independently updated clone sum 8.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.
