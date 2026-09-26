# Tests

This directory contains compiler-facing Felis programs and package fixtures.
Source-level fixtures live under [`testcases/`](./testcases/); production Felis
code such as the standard library lives under [`std/`](../std/).

## Runtime fixtures

`cargo test -p neco-rs --test runtime_fixtures` compiles and runs Linux x86-64
ELF fixtures for values, control flow, arrays, standard-library code, IO, SAT,
and the host ray-tracing path. On other hosts, set `NECO_RS_TEST_QEMU` to a
compatible runner such as `qemu-x86_64`.

CUDA Driver API fixtures are ignored by default because they require a CUDA
driver and `libcuda.so` at link and run time. On a CUDA-capable host, run an
ignored fixture with `NECO_RS_TEST_CUDA=1`:

```sh
NECO_RS_TEST_CUDA=1 cargo test -p neco-rs compiles_and_runs_cuda_cu_init_fixture -- --ignored --exact
```

## Ownership, IO, and PTX

The `owned_memory` tests cover linear arrays, strings, paths, explicit Rc,
JSON, allocation failures, and normal-path release. Several tracing checks use
Python 3 and `ptrace` to count actual mmap/munmap calls and inject allocation
failure. `owned_io` tests cover owner returns on syscall success and failure,
EOF, short reads and writes, argv copies, panic, and DeviceView PTX generation.

CUDA tests for owned buffers, all supported element types, transfers, repeated
launches, and driver failures are ignored unless a CUDA driver is available:

```sh
cargo test -p neco-rs owned_io_cuda_ -- --ignored --test-threads=1
NECO_RS_TEST_CUDA=1 cargo test --workspace cuda -- --ignored --test-threads=1
```

The host ray-tracing test lowers the complete project and generates PTX without
requiring a GPU. GPU image checks keep the four-pixel, four-sample golden image;
they do not render the full scene. GPT-2 checks use synthetic short safetensors
prefixes and do not download or run a model.

The compiler now checks ownership in the normal path. The former unit suites
that asserted reference operations or their intermediate lowering IR were
removed; the migrated source fixtures and owned memory/IO tests exercise the
current contracts.
