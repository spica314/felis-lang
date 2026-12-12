# CPU addition reference

[Host and Device Practice](../../../../docs/the-felis-programming-language/src/practice-05-host-and-device.md).
Run from `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-host-device/cpu -o /tmp/book-cpu
/tmp/book-cpu
```

Exit 0, no output. Zero and four elements; expected [10,11,12,13], sum 46.
No CUDA library is needed by this separate package.
