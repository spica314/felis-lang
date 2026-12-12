# Contextual writer and universe evidence

The positive snippets compile through the public API and CLI build/run in
both native startup modes and exit 37. They have no package manifest, so the
stock inventory remains unchanged.

- `global-loop-uniform-proof.fe`: a no-write loop preserves a known shared-array proof.
- `recursive-array-writer.fe`: uniform writes and normal recursive whole-array results retain evidence, with actual inputs checked at each contextual call.
- `dependent-type-result.fe`: an uncalled signature can use a pure `select info` Type-result projection from an earlier Copy parameter.
- `nonzero-universe.fe`: an uncalled `Type[1] -> Type[1]` identity retains its exact universe.

`source_regular_evidence_graphs_preserve_layouts_counts_and_all_fault_sites` adds
the first two cases to the existing resource matrix. Both startups observe all
allocation sites, normal free/live0 and each allocation's ENOMEM. Kernel-start
also counts actual Rc initialize/retain/release writes. The loop case has three
allocations (8, 32, 32 bytes) and Rc counts 2/2/4; recursive writes have five
allocations (8, 32, 32, 32, 32 bytes) and Rc counts 4/2/6. Heap failures exit 101;
the array allocation failure signals SIGILL. Existing fatal residue is retained.

`contextual_tests` additionally checks universe literals, fields and nominal kind
domains; mismatches in uncalled declarations; dependent literal/binding/shadow
violations; conflicting recursive writes; unknown global aliases; literal versus
shadowed bool demand; and finite versus structurally growing capture contexts.

`recursive-captured-rc-tail.fe` returns either a borrowed global base or fresh
recursive parents. Exact runtime cases and release bits preserve both rights:
normal 6 allocations/6 frees/live0, actual RC 3/0/3. The read variant clones a
payload with one real retain (7/7/live0, RC 3/1/4); the base variant reads the
borrowed root without releasing its process owner (3/3/live0, RC 1/0/1).
Direct and mutual recursion, loop-carried results, nested break targets, and
branch case embeddings also have normal 6/6/live0 and RC 3/0/3 checks.
Case-order regression tests also reverse the tables. The object callback
descriptor tail remains unchanged; the conditional handle itself is two words.

`disjoint-storage-roots.fe` preserves one fresh array's proof while conflicting
writes poison a different fresh array (6/6/live0, RC 4/2/6). Unknown roots still
may overlap all visible cells. These cases join the resource matrix with both
startups and every allocation site's ENOMEM. `trace-rc-counts.py` accepts explicit
comma-separated body sizes, so a 40-byte conditional-child payload is observed
alongside ordinary 32-byte Rc bodies.

`process-return-release.fe` separately preserves explicit process release through
an alias-only function result (2/2/live0, RC 1/0/1). A provisional ABI anchor is
not counted as a real normal owner. `recursive-rc-parameter-origin.fe` also preserves a checked Rc input snapshot
through a parameter recursion (6/6/live0, RC 3/0/3). This input specialization is
limited to metadata-bearing arrays/Rc and validates the actual runtime handle;
scalar and arbitrary Copy inputs are not specialized.

The `type-result-*-owner-flow.fe` and `kind-result-argument-break-owner-flow.fe`
fixtures retain owner/control edges through erased metadata. They cover the
original argument-break case, metadata blocks, Unit statement blocks, both
branches, Type[1] results, conditions, struct fields, loop backedges and normal
Type-helper effects. The branch fixture's two arms both break; it does not
claim support for the partial-normal mixed case below. The nine resource cases
are in the same matrix: eight have six allocations/frees and actual RC 3/0/3;
the normal-effect case additionally allocates and frees a one-byte array once
per recursive invocation, for eight allocations/frees. Every allocation site's
ENOMEM and both startups are checked. The two array failures signal SIGILL;
heap-shell failures retain exit 101 and existing fatal residue.
`type-result-argument-exit.fe` separately checks an IO-bound exiting argument;
it has no normal completion or allocation and exits 37 under both startups.
The public API/CLI matrix includes all ten cases.

`unproved/type-result-partial-normal-mixed-metadata.fe` preserves a remaining
positive request: one metadata branch can complete, allowing a fallback with a
different erased Type field and an alias-only child beside a recursive owning
child. `unproved/type-result-partial-normal-owner-flow.fe` fixes both fields to
i32 and independently exposes the remaining actual owner/layout mismatch.
Current metadata and actual owner/layout equations cannot establish the same
result. It remains unsupported; opaque evidence, layout casts or invented
owner-case equivalence must not conceal that boundary.

Checker equations, source-return projections, SSA metadata shapes and runtime
owner/callback graphs are still separate analyses. These tests do not establish a
single canonical graph, arbitrary writer/root SCCs or general dependent equality.

```sh
cargo test --offline -p neco-rs --lib contextual_tests
cargo test --offline -p neco-rs --lib source_frontend_metadata_uses_public_api_and_cli_in_both_startup_modes
```

Resource observation requires Linux x86-64 and ptrace permission.
