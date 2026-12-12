# book-reject-branch

Negative ownership example for [Owned State](../../../docs/the-felis-programming-language/src/practice-01-owned-state.md).

From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-reject-branch -o /tmp/book-reject-branch
```

Expected: build rejects freeing an owner on only one branch. No executable is produced.
