# Type metadata boundary

[Generics](../../../docs/the-felis-programming-language/src/ch-10-generics.md)
shows this parsed source as a public-path rejection, not an executable program.

From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-reject-type-metadata -o /tmp/book-meta
```

Expected build rejection: local `T = meta i32` does not establish the annotation
`value : T` on the public path. The lower-level compiler's metadata experiments
must not be substituted for this public-path result.
