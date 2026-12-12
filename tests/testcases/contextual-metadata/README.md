# Contextual metadata fixtures

These source snippets are compiled as the `frontend_metadata` package by
`source_frontend_metadata_uses_public_api_and_cli_in_both_startup_modes`.
They exercise the public compile API and CLI with kernel-start and libc-start.
They are not a standalone package and do not add entries to the stock inventory.

The original five probes cover changed unused Type captures, fresh recursive Rc
results, tag-widening loops, recursive constructor results and an unused
higher-order kind declaration. Additional probes cover lexical field annotations,
Rc loop state, Type evidence after recursive results and array reads, nominal
constructor arity, and ordinary/alias children in a new Rc parent.

`contextual-allocation.fe` calls the same body with i32 and u8 capture snapshots.
The resource tests observe 4-byte and 1-byte allocations rather than assuming
that equal runtime signatures permit reusing the original preparation.

Run from the public repository root:

```sh
cargo test --offline -p neco-rs --lib source_frontend_metadata_uses_public_api_and_cli_in_both_startup_modes
cargo test --offline -p neco-rs --lib contextual_tests
```

The second command needs Linux x86-64 and permission to trace child processes.
It checks normal allocation/free counts and each allocation failure in both
startup modes; direct Rc count writes are observed with kernel-start.
