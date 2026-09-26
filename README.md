# The Felis Programming Language

Hobbyist-created programming language (Felis) and compiler (neco)

## Repository Layout

- [`docs/`](./docs/) contains project documentation and design notes.
- [`Cargo.toml`](./Cargo.toml) defines the Cargo workspace for the current
  Rust bootstrap implementation of neco.
- [`neco-rs/`](./neco-rs/) contains the Rust bootstrap crates; a self-hosted
  Felis compiler remains a future direction.
- [`std/`](./std/) is the top-level location for the Felis standard library.
- [`tests/`](./tests/) contains compiler-facing test cases.

## Build and Test

From this directory, build and test the Rust bootstrap workspace with:

```sh
cargo build --offline --workspace
cargo test --offline --workspace
```

## License

Licensed under either of

 * Apache License, Version 2.0
   ([LICENSE-APACHE](LICENSE-APACHE) or http://www.apache.org/licenses/LICENSE-2.0)
 * MIT license
   ([LICENSE-MIT](LICENSE-MIT) or http://opensource.org/licenses/MIT)

at your option.
