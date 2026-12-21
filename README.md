# The Felis Programming Language

A language for correct, efficient computation.

Felis is a hobbyist-created, experimental programming language. Rust provides
the bootstrap implementation of neco, and the first Felis implementation
can compile a small subset to Linux x86-64.

Learn to write and run Felis programs in
[The Felis Programming Language](docs/the-felis-programming-language/src/SUMMARY.md).

## Build with Podman or Docker

From this directory on Linux x86-64, use GNU Make and a local container
engine. The neco-rs image builds the compiler with Rust and includes the standard library
under `/felis/std`. Each project compiles its sources inside that image.
Building needs no GPU, model files, host compiler or Cargo cache.

```sh
make neco-rs
make neco-sat
printf 'p cnf 1 1\n1 0\n' | podman run --rm -i localhost/neco-sat:dev
# SAT prints SAT and returns status 10.
make all
make ENGINE=docker all
```

Use a Docker builder with access to the local image store. The neco-rs image tag is
passed as the `NECO_RS_IMAGE` build argument. Override `TAG=dev` to keep builds
separate. Each project directory name is a Make target and image name
under `localhost/`, with these entry points:

- `finite-model-checking` runs the default mutex example.
- `neco-sat` reads DIMACS on stdin.
- `plamo-3-translate-0.8b` builds [plamo-openai](projects/plamo-3-translate-0.8b/OPENAI.md#run-with-rootless-podman).
- `ray-tracing-in-one-weekend-using-ptx` and
  `ray-tracing-the-next-week-using-ptx` write PPM to stdout. Pass the
  NVIDIA device at runtime, for example
  `podman run --rm --device nvidia.com/gpu=0 localhost/ray-tracing-the-next-week-using-ptx:dev smoke quick > smoke.ppm`.
  For scenes using Earth, mount the texture read-only at
  `/projects/ray-tracing-the-next-week-using-ptx/assets/earth.ppm`.

For the PLaMo server, use `./x plamo build` and then `./x plamo run`
after [preparing the model](projects/plamo-3-translate-0.8b/README.md#prepare-the-model).
See `./x plamo run --help` for language, port, GPU and image options.

### Check reproducible builds

```sh
./x test reproducible
./x test reproducible -- neco-rs
./x test reproducible -- --engine docker --runs 3 neco-sat plamo-3-translate-0.8b
```

By default this builds neco-rs and all five projects twice with Podman.
Use `ENGINE=docker` or `--engine docker` to switch engines. Project names
after `--` limit the check to those projects and their compiler. Each round
runs Make with `--no-cache` and fresh local tags, extracts the installed
executables from stopped containers, and reports their SHA-256 hashes.
The check exits nonzero if a build or extraction fails or any hash differs
from the first round. It never runs the binaries and needs no GPU or model.

Keep sources and base images unchanged during the check. This tests binary
reproducibility on one host. Image metadata and layer digests are outside
the comparison. The test removes its temporary containers and tags. The
engine may retain build layers.

## Repository Layout

- [`website/`](./website/) contains the single-page HTML/CSS site and its
  [static delivery and local preview guide](./website/README.md).
- [`docs/`](./docs/) contains project documentation and design notes.
- [`Cargo.toml`](./Cargo.toml) defines the Cargo workspace for the current
  Rust bootstrap implementation of neco.
- [`neco-rs/`](./neco-rs/) contains the Rust bootstrap crates and
  [standard library lookup instructions](neco-rs/README.md#standard-library-lookup).
- [`neco-felis/`](./neco-felis/) contains the first Felis compiler workspace,
  its bootstrap instructions and comparison fixtures.
- [`std/`](./std/) is the top-level location for the Felis standard library.
- [`tests/`](./tests/) contains compiler-facing test cases.

## Build and Test

From this directory, build and test the Rust bootstrap workspace with:

```sh
cargo build --offline --workspace
cargo test --offline --workspace
```

`./x` uses a POSIX shell and provides shortcuts for common development commands:

```sh
./x build
./x check
./x lint
./x test
./x test quick
./x test frontend -- --nocapture
./x test diagnostics
./x fmt --check
./x fmt felis examples/hello-http --check
```

Use `./x --help` to list commands. `./x lint` runs Clippy on all Rust workspace
targets. Paths for Felis formatting are relative to this directory. Remove
`--check` to write formatting changes. `./x test quick` runs the short CPU
regression selection described in the [test guide](tests/README.md#quick-cpu-regression).
It and `./x test reproducible` require Python 3; individual test suites may also
require Python and other prerequisites described in the test guide.

The workspace requires Rust **1.100.1** or later. The public root
[`rust-toolchain.toml`](rust-toolchain.toml) pins **1.100.1**, including rustfmt
and Clippy, for commands here and in every member directory. Explicit
`cargo +VERSION`, `RUSTUP_TOOLCHAIN`, or rustup directory overrides can select
another toolchain; record the actual version when reproducing checks:

```sh
rustup toolchain install 1.100.1 --profile minimal --component rustfmt --component clippy
cargo +1.100.1 check --offline --workspace --all-targets
```

This checks compilation; run the workspace tests above for runtime validation.
`--offline` requires the dependencies and selected toolchain to be installed.
See the [compiler boundaries](docs/compiler-ir.md), [standard library APIs](docs/the-felis-programming-language/src/reference/standard-library.md)
and [test guide](tests/README.md) for supported source forms, Linux x86-64/native
prerequisites, and separate CUDA and stock-audit commands.

The [language conformance index](docs/language-conformance.md) maps primary
contracts to implementation and executable evidence, including CPU evaluation,
ownership, numeric boundaries, and the limits of target/proof coverage.

Format a package or every declared workspace member with `neco-rs fmt [<root>]`;
use `--check` for a write-free CI check. See the [source-formatting guide](docs/the-felis-programming-language/src/reference/source-formatting.md)
for target selection, initial style, exit codes and Linux write-safety scope.

The [examples directory](examples/README.md) contains runnable samples for TCP,
file IO, byte search, and owned data structures.

The [PLaMo 3 Translate 0.8B project](projects/plamo-3-translate-0.8b/README.md) documents model preparation, CUDA inference and translation. Its [HTTP guide](projects/plamo-3-translate-0.8b/OPENAI.md) covers the Chat Completions endpoint.

## License

Licensed under either of

 * Apache License, Version 2.0
   ([LICENSE-APACHE](LICENSE-APACHE) or http://www.apache.org/licenses/LICENSE-2.0)
 * MIT license
   ([LICENSE-MIT](LICENSE-MIT) or http://opensource.org/licenses/MIT)

at your option.

Third-party material and files generated from it may be subject to their own
copyright notices and license terms. Consult the notices accompanying those
materials and the upstream licenses of model data before using or distributing
them. The choice above applies to the project's own contributions.

See [third-party notices](THIRD-PARTY-NOTICES.md) for file-specific Unicode and reference-tool notices.
