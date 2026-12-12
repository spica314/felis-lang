# Examples and Project Guides

The [practice chapters](../practice-01-owned-state.md) contain complete
packages. The following examples and guides show the same ownership and IO
rules in programs with more specific tasks.

- [File statistics](https://github.com/spica314/felis-lang/blob/main/examples/file-stats/README.md)
  reads files with bounded buffering and computes byte-level statistics.
- [Multiple-file byte search](https://github.com/spica314/felis-lang/blob/main/examples/byte-search/README.md)
  handles arguments, byte search, and complete writes to standard streams.
- [Owned stack and queue](https://github.com/spica314/felis-lang/blob/main/examples/owned-data-structures/README.md)
  implements fixed-capacity work lists with explicit owner return and release.
- [Owned allocation observations](https://github.com/spica314/felis-lang/blob/main/tests/allocation-tracing/README.md)
  measures Vec and String push and reserve operations.
- [Hello HTTP server](https://github.com/spica314/felis-lang/blob/main/examples/hello-http/README.md)
  builds and runs a local TCP server with a fixed HTTP response, explicit
  cleanup, and blocking limits.
- [Finite-state model checking](https://github.com/spica314/felis-lang/blob/main/projects/finite-model-checking/README.md)
  explores state spaces and finds shortest counterexamples and deadlocks.
