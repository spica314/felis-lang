# Documentation

## The Felis Programming Language

Start with the [book's table of contents](the-felis-programming-language/src/SUMMARY.md).
It includes tutorials, executable practices, and a reference for syntax,
packages, ownership, IO, PTX, proof checking, and the standard library.

The [official site source](../website/README.md) provides a short introduction
and links to the guides. Its README describes static delivery and local preview.

## Compiler and conformance

- [Compiler IR](compiler-ir.md) describes the IR, its verification boundary,
  and target-specific numerical behavior.
- [Language conformance](language-conformance.md) connects public contracts
  with compiler entry points and executable evidence.
- [Proof and declaration evidence](proof-declaration-contracts.md) records
  what the proof and metadata checks establish.
- [Source provenance](source-provenance.md) describes retained UTF-8 ranges,
  origin dumps, and versioned CPU code-segment sidecars.

## Model projects

- [Local model data across workspaces](local-model-data.md) covers the verified
  shared source cache, workspace symlinks, and local generation.
- [PLaMo translation over HTTP](../projects/plamo-3-translate-0.8b/OPENAI.md) documents the Chat Completions endpoint.

## Repository conventions

- Compiler implementation and bootstrap in this repository follow a strict
  dependency policy:
  building neco should not require anything beyond a Rust compiler, and the
  repository should not depend on external Rust crates or other non-Rust build
  tooling.
  The independent [website](../website/README.md) uses plain HTML/CSS and needs
  no build tooling or external dependencies.
  Independent [Lean ownership verification](../verification/lean/README.md) is
  another limited exception: developers running formal verification use a pinned
  Lean/Lake toolchain and its bundled libraries. No external Lean packages are
  used, and ordinary Rust build/test paths never invoke Lean, Lake, or elan or
  consume their generated outputs.
  This policy exists to keep behavior under project control as much as
  possible and to reduce supply-chain and security risk. The current compiler
  implementation is the Rust bootstrap in [`neco-rs/`](../neco-rs/); a
  self-hosted Felis compiler is a future direction. Build and test the
  bootstrap workspace from the repository root (`felis-lang/`) with
  `cargo build --offline --workspace` and `cargo test --offline --workspace`.
  The [root build guide](../README.md#build-and-test) explains the declared
  Rust minimum and root versus subdirectory toolchain selection.
- [`std/`](../std/) is reserved for the Felis standard library.
- [`tests/`](../tests/) is reserved for compiler test cases.
- Documentation about how `std/` is organized should live in
  [`std/README.md`](../std/README.md) and in this `docs/` directory when broader
  repository context is needed.
- Documentation about how tests are organized should live in
  [`tests/README.md`](../tests/README.md) when repository-level guidance is
  needed.
