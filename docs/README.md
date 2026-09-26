# Documentation

The current ownership, IO, and CUDA/PTX contracts are documented in
[Migrating to owned values](migrate-to-owned-values.md),
[Owned values](owned-values.md), and [Owned IO and CUDA/PTX](owned-io-ptx.md).

This directory contains project documentation.

## User Guide

- The Felis Programming Language: [`docs/the-felis-programming-language/`](./the-felis-programming-language/)

## Design Notes

- Compiler IR model, verification boundary, and numerical contracts:
  [`docs/compiler-ir.md`](./compiler-ir.md).

- Language design rationale: [`docs/language-design.md`](./language-design.md)
- Builtin types and functions are documented as explicit source-level bindings
  in [`docs/language-design.md`](./language-design.md).
- Declaration forms used by the standard library are documented in
  [`docs/declaration-forms.md`](./declaration-forms.md).
- Module visibility and public re-exports are documented in
  [`docs/module-visibility.md`](./module-visibility.md).
- The documented standard-library surface is summarized in
  [`docs/standard-library.md`](./standard-library.md).
- Package manifest structure is documented in
  [`docs/package-manifest.md`](./package-manifest.md).

## Repository Conventions

- Compiler implementation and bootstrap in this repository follow a strict
  dependency policy:
  building neco should not require anything beyond a Rust compiler, and the
  repository should not depend on external Rust crates or other non-Rust build
  tooling.
  This policy exists to keep behavior under project control as much as
  possible and to reduce supply-chain and security risk. The current compiler
  implementation is the Rust bootstrap in [`neco-rs/`](../neco-rs/); a
  self-hosted Felis compiler is a future direction. Build and test the
  bootstrap workspace from the repository root (`felis-lang/`) with
  `cargo build --offline --workspace` and `cargo test --offline --workspace`.
- [`std/`](../std/) is reserved for the Felis standard library.
- [`tests/`](../tests/) is reserved for compiler test cases.
- Documentation about how `std/` is organized should live in
  [`std/README.md`](../std/README.md) and in this `docs/` directory when broader
  repository context is needed.
- Documentation about how tests are organized should live in
  [`tests/README.md`](../tests/README.md) when repository-level guidance is
  needed.

- [Owned values](owned-values.md): whole-unit ownership checking and IO-free array memory.
