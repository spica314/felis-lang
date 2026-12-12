# Function Generics

This complete package specializes `id` at i32. The public Rust bootstrap
compiles and executes it; expected exit status is 42 with no output. It is not
limited to parser validation. Run from `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/function-generics -o /tmp/function-generics
/tmp/function-generics
```

See [Generics](../../../docs/the-felis-programming-language/src/ch-10-generics.md)
for explicit type arguments and unknown-value ownership constraints.
