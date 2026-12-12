# Static trait contract evidence

The primary rules are [trait declarations and implementations](declaration-forms.md#trait-declarations),
including [constrained generic implementations](declaration-forms.md#constrained-generic-implementations).
The standalone [trait contract tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/trait_contracts.rs)
connect a finite group of those rules to source compilation and execution.
They complement the existing [trait fixtures](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/traits.rs);
they do not define a new trait system or certify every possible specialization.

## Identity and concrete execution

A trait alias retains the original contract identity. Method lookup uses that
identity and the resolved target, rather than just a method or type's last name.
`trait_aliases_and_same_named_methods_dispatch_by_resolved_identity` defines two
modules with same-named `Read` traits, `read` methods and `Word` types. One is
imported through a public facade and renamed again; a transparent type alias
names its target. The two implementations and an ordinary `read` function
produce distinguishable values. A separate IO trait method writes exactly
`trait`; the program exits 41. Both module orders execute the same observations.
Calling the first trait with the second module's nominal target fails despite
the matching spellings. Restoring the valid call restores the original artifacts
and execution.

`nested_constraints_resolve_and_invalid_inactive_calls_preserve_artifacts`
executes a generic forwarding call through `Box (Box i32)`, resolving the nested
premises to the concrete leaf implementation. Missing generic premises and a
concrete leaf without an implementation are rejected in unused functions and
in an inactive branch. Runtime branch selection cannot satisfy a missing
compile-time constraint.

## Implementation and coherence checks

| Contract | Executable test and controls |
| --- | --- |
| Every method exactly once, no extras, substituted signature and effect | `unused_impls_require_complete_exact_signatures_and_effects_then_repair` separately rejects missing, extra, duplicate, wrong result ordering, wrong effect, and public implementation methods. Each source is repaired and both methods execute, including a renamed method-local type binder and explicit type argument |
| Alias expansion preserves the same implementation target | `coherence_rejects_alias_duplicates_and_potential_generic_overlap_in_either_order` rejects implementations for both `i32` and a transparent alias of `i32` |
| Potential overlap is rejected regardless of premises or declaration order | The same test reverses each pair: generic/concrete targets, repeated-parameter patterns with a common instance, and equal patterns with different premises. Each implementation compiles independently. A diagonal `Pair a a` and the disjoint concrete `Pair i32 bool` coexist and both methods execute |
| Generic premises decrease structurally | `generic_premises_must_be_proper_structural_parts_even_when_unused` rejects same-sized and growing premises on unused implementations. Its repaired proper-part constraint resolves through two nested boxes and executes |
| Trait or outer nominal target belongs to the implementation package | `package_orphan_rule_uses_outer_nominal_owner_and_loaded_impls` uses three packages. An extension cannot implement a foreign trait for a foreign target or for `Rc Local`; the outer builtin remains foreign. An implementation for the extension's own nominal type succeeds and executes from the consumer. The trait's defining package can implement the foreign builtin `i32` |

These tests check ordinary user contracts. Standard Copy/Clone/RcPayload and
Finish retain their separate [ownership rules](owned-values.md), structural
admission checks and existing resource tests. Empty user marker traits in the
coherence cases neither grant copying nor change runtime layout.

## Failure and artifact observations

Every case compiles through the public Rust API and an actual CLI subprocess
under both `kernel-start` and `libc-start` on Linux x86-64. Successful builds
compare API/CLI ELF and PTX bytes and execute both ELF files, checking exact exit
status, stdout and empty stderr. Negative builds require a cause-specific error
from both paths, rather than any nonzero runtime exit. Every malformed source
has a successful executable control or repair.

A valid sibling kernel is present even in the rejected cases. Fresh failures
must publish neither an ELF nor its PTX file. The nested-constraint and nominal
identity cases also rebuild over prior successful outputs: both paths must
report failure, leave those earlier ELF/PTX bytes unchanged, and create no ELF
at fresh output paths. These observations concern source-checking rejection;
they do not promise filesystem transactions after IO failures, remove earlier
successful artifacts, or make an old executable evidence of a successful rebuild.

PTX here is driver-free generation of an independent valid kernel. These tests
do not execute a trait method on a GPU or prove CPU/PTX equivalence. No CUDA,
ptrace, model files, proof audit, or compiler production changes are involved.
The existing CUDA and owning-value tests establish their separately stated
observations; these scalar/nominal cases add no allocator or fatal-cleanup claim.

From the public repository root:

```sh
CARGO_BUILD_JOBS=2 cargo test --offline -p neco-rs --test trait_contracts -- --test-threads=2
cargo test --offline -p neco-rs --test trait_contracts -- --list
```

Cargo discovers this normal, non-ignored integration target automatically.
The standard audit runner inventories workspace targets dynamically; the tests
belong to its CPU scope and add no CUDA selector or stock execution fixture.
See the [conformance index](https://github.com/spica314/felis-lang/blob/main/docs/language-conformance.md) for neighboring contracts.
