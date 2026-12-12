# book-host-device

Complete teaching source for [practice-05-host-and-device](../../../docs/the-felis-programming-language/src/practice-05-host-and-device.md).

From `felis-lang/`, on Linux x86-64:

```sh
./target/debug/neco-rs build tests/testcases/book-host-device -o /tmp/book-host-device
/tmp/book-host-device
```

GPU adds [0,1,2,3] and [10,10,10,10], checks [10,11,12,13]. Empty input skips launch. CUDA requires a Driver/device; CPU subpackage has no CUDA dependency.

CPU assertions return exit 0 with no output, except for the file copier's documented byte output.
Source and manifest in this directory are the canonical complete example; the book uses excerpts.
The `runtime_fixtures::book` tests compile through the public compiler and check results.

GPU-independent reference:

```sh
./target/debug/neco-rs build tests/testcases/book-host-device/cpu -o /tmp/book-cpu
/tmp/book-cpu
```

The ordinary suite checks PTX generation. The ignored CUDA test checks actual
launch/readback; use `cargo test -p neco-rs --test runtime_fixtures
book::book_cuda_addition_matches_cpu_values -- --ignored --exact` on a CUDA host.
