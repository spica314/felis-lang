# book-data-sharing

Complete teaching source for [practice-02-data-and-sharing](../../../docs/the-felis-programming-language/src/practice-02-data-and-sharing.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-data-sharing -o /tmp/book-data-sharing
/tmp/book-data-sharing
```

Consuming List fold and Parent Rc read both yield 42; LeakBox intentionally retains its allocation.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.
