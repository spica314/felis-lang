# book-nat

Complete teaching source for [ch-13-propositions-and-proofs](../../../docs/the-felis-programming-language/src/ch-13-propositions-and-proofs.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-nat -o /tmp/book-nat
/tmp/book-nat
```

Local copies of ordinary Nat and nat_add run without theorem terms. Two additions each produce 2; final exit is 0. Public std_math Nat import is currently rejected as unknown type; this does not verify proofs.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.
