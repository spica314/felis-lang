# Explicit native library SONAMEs

This libc-start fixture resolves `m` to an explicit `libc.so.6` override and
`custom` to `libm.so.6`. It checks library order, deduplication and retention of
an unused dependency. `src/main.fe` is both the binary and test entrypoint.

Run from `felis-lang/`:

```sh
cargo run -p neco-rs -- build tests/testcases/native-sonames
cargo run -p neco-rs -- test tests/testcases/native-sonames
cargo test -p neco-rs --test native_direct
```

Felis emission uses no C toolchain; executing the resulting ELF requires Linux
x86-64/glibc, `/lib64/ld-linux-x86-64.so.2`, `libc.so.6` and `libm.so.6`.
The integration test uses `readelf` to inspect DT_NEEDED. Negative manifest
fixtures under `manifest-invalid/sonames-*` cover unresolved and unlisted names,
invalid SONAME values, and workspace misuse.
