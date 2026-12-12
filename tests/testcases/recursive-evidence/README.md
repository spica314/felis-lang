# Recursive evidence fixtures

The public API/CLI metadata acceptance test compiles the nineteen positive snippets
as package `frontend_metadata` in both native startup modes. No package manifest
is added here, so the stock package inventory is unchanged.

The six original probes cover shared-array evidence, a higher-order nominal,
recursive owning-array returns, recursive Chain loop state, fresh recursive
Rc/ADT results, and recursive captured Type results. Additional sources exercise
reading a recursive payload's Type, ordinary/mixed child callbacks, higher-order
annotations and forwarding with name shadowing, per-recursion effects, and the
original/shadowed capture contexts (4-byte versus 1-byte arrays). Captured Type
evidence also drives work in each recursive parent invocation. Constructor
pattern binders support local aliases and generic reconstruction. A kind-valued
if expression also verifies that frontend proof retains the branch's runtime
allocation effect.

`source_regular_evidence_graphs_preserve_layouts_counts_and_all_fault_sites`
checks seventeen fixtures with both startups. It observes actual allocation sizes,
normal allocation/free/live counts and every allocation's ENOMEM outcome. With
kernel-start it also counts actual Rc initialize/retain/release writes. Heap
failure exits 101; array failure signals SIGILL. Existing fatal child residue
is recorded explicitly, not counted as successful cleanup.

`unproved/` includes conflicting writes, different aliases and aliases recovered
through CFG joins, as well as kind and ownership violations. `shared-loop-poison`
now makes an actual conflicting write in a loop. The empty-loop case is positive
in the [writer/universe fixtures](../canonical-evidence/README.md).

Run from the public root (resource observation needs Linux x86-64 ptrace):

```sh
cargo test --offline -p neco-rs --lib source_frontend_metadata_uses_public_api_and_cli_in_both_startup_modes
cargo test --offline -p neco-rs --lib source_regular_evidence
```
