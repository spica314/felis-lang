# book-reject-moved

Negative ownership example for [Owned State](../../../docs/the-felis-programming-language/src/practice-01-owned-state.md).

From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-reject-moved -o /tmp/book-reject-moved
```

Expected: build rejects reusing an already freed owner. No executable is produced.
