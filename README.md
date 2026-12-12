# The Felis Programming Language

A language for correct, efficient computation.

Felis is a hobbyist-created, experimental programming language. Rust provides
the bootstrap implementation of neco, and the first Felis implementation
can compile a small subset to Linux x86-64.

Learn to write and run Felis programs in
[The Felis Programming Language](docs/the-felis-programming-language/src/SUMMARY.md).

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

With Python 3, `./x` provides shortcuts for common development commands:

```sh
./x build
./x check
./x lint
./x test
./x test frontend -- --nocapture
./x test diagnostics
./x fmt --check
./x fmt felis examples/hello-http --check
```

Use `./x --help` to list commands. `./x lint` runs Clippy on all Rust workspace
targets. Paths for Felis formatting are relative to this directory. Remove
`--check` to write formatting changes.

The workspace requires Rust **1.99.1** or later. The public root
[`rust-toolchain.toml`](rust-toolchain.toml) pins **1.99.1**, including rustfmt
and Clippy, for commands here and in every member directory. Explicit
`cargo +VERSION`, `RUSTUP_TOOLCHAIN`, or rustup directory overrides can select
another toolchain; record the actual version when reproducing checks:

```sh
rustup toolchain install 1.99.1 --profile minimal --component rustfmt --component clippy
cargo +1.99.1 check --offline --workspace --all-targets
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
