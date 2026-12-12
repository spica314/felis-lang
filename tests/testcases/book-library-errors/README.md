# book-library-errors

Complete teaching source for [practice-04-library-and-errors](../../../docs/the-felis-programming-language/src/practice-04-library-and-errors.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-library-errors -o /tmp/book-library-errors
/tmp/book-library-errors
```

Library classifies '7' as ok 7 and 'x' as Error::invalid; app asserts both.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.
