# Language contract and conformance index

Use this index to find the primary public contract, its implementation, and
executable evidence. It is a starting map, not a complete language specification
or a certification of every supported program. The linked guides remain the
primary contracts; a passing regression does not settle an unresolved language
design question. Source checks, direct-IR checks, native execution, and abstract
proofs establish different things.

Paths below are relative to this public repository. CPU execution means Linux
x86-64; `kernel-start` and `libc-start` are tested separately where stated.
PTX generation alone does not establish GPU runtime behavior.

| Area | Primary contract | Implementation entry points | Executable evidence / limit |
| --- | --- | --- | --- |
| Syntax and declarations | [Declaration forms](the-felis-programming-language/src/reference/declaration-forms.md) | [Parser](../neco-rs/neco-rs-parser/src/parser.rs), [declaration collection](../neco-rs/neco-rs-frontend/src/lowering/declarations.rs) | Parser crate tests and [proof source checks](../neco-rs/neco-rs/tests/proof_checking.rs); not a complete grammar/acceptance matrix |
| Names, imports, visibility | [Module visibility](the-felis-programming-language/src/reference/module-visibility.md) | [Package loading](../neco-rs/neco-rs/src/lowering/package.rs), [visibility](../neco-rs/neco-rs/src/lowering/visibility.rs) | [Visibility fixtures](../neco-rs/neco-rs/tests/runtime_fixtures/visibility.rs), [resolved identities](../neco-rs/neco-rs/tests/runtime_fixtures/resolved_identities.rs), [dependency/scope contracts](../neco-rs/neco-rs/tests/module_contracts.rs); CPU execution and selected driver-free PTX checks are distinct |
| Evaluation and control flow | [CPU early return](the-felis-programming-language/src/reference/declaration-forms.md#cpu-early-return), [checked source and IR](compiler-ir.md) | [Checked source](../neco-rs/neco-rs-frontend/src/lowering/checked_source.rs), [source SSA](../neco-rs/neco-rs/src/lowering/source_ssa.rs) | [Early-return tests](../neco-rs/neco-rs/tests/early_return.rs), [control-flow fixtures](../neco-rs/neco-rs/tests/runtime_fixtures/control_flow.rs); detailed CPU scope below |
| Types, effects, proofs | [Type/effect contracts](the-felis-programming-language/src/reference/type-effect-contracts.md), [declaration forms](the-felis-programming-language/src/reference/declaration-forms.md), [owned IO and PTX](the-felis-programming-language/src/reference/owned-io-ptx.md) | [Source types](../neco-rs/neco-rs-frontend/src/lowering/source_types.rs), [proof checker](../neco-rs/neco-rs/src/lowering/proofs.rs) | [Proof checking](../neco-rs/neco-rs/tests/proof_checking.rs), [proof erasure](../neco-rs/neco-rs/tests/proof_erasure.rs), [imported type/effect contracts](../neco-rs/neco-rs/tests/module_contracts.rs), early-return effect negatives; not a complete type/effect metatheory |
| Shared owning List proof/CPU bodies | [List API](the-felis-programming-language/src/reference/standard-library.md#owning-list-and-checked-reverse) | [Public List](../std/std_math/src/math/list/list.fe), source type/ownership checks above | [List regression](../neco-rs/neco-rs/tests/verified_standard_list.rs): arbitrary-element structural involution, i32/u8/Rc CPU cases, independent normal-exit owners; generic length/view remains unsupported |
| Data declarations and CPU patterns | [Data/pattern evidence](the-felis-programming-language/src/reference/data-pattern-contracts.md), [match rules](the-felis-programming-language/src/reference/declaration-forms.md#match-expressions) | [Declaration checks](../neco-rs/neco-rs-frontend/src/lowering/declarations.rs), [source ownership/pattern checks](../neco-rs/neco-rs-frontend/src/lowering/ownership.rs), [checked source](../neco-rs/neco-rs-frontend/src/lowering/checked_source.rs) | [Dedicated data/pattern contracts](../neco-rs/neco-rs/tests/data_pattern_contracts.rs): finite nested choices, recursive/generic ADT examples, unused declaration/coverage/type rejections and executable repairs; CPU API/CLI, both startups; PTX sibling generation only |
| Static trait contracts | [Trait evidence](the-felis-programming-language/src/reference/trait-contracts.md), [declarations and coherence](the-felis-programming-language/src/reference/declaration-forms.md#trait-implementations-and-constraints) | [Trait resolution](../neco-rs/neco-rs-frontend/src/lowering/traits.rs), [implementation selection](../neco-rs/neco-rs-frontend/src/lowering/traits/implementations.rs) | [Dedicated trait contracts](../neco-rs/neco-rs/tests/trait_contracts.rs): identity, nested premises, exact implementations, coherence and orphan boundaries; API/CLI CPU execution in both startups, driver-free sibling PTX publication only |
| Ownership and moves | [Owned values](the-felis-programming-language/src/reference/owned-values.md) | [Source ownership](../neco-rs/neco-rs-frontend/src/lowering/ownership.rs), [owned IR verification](../neco-rs/neco-rs-ir/src/core_ir/ownership.rs) | [Ownership paths](../neco-rs/neco-rs/tests/ownership_paths.rs), early-return resource checks; normal cleanup observations do not imply fatal cleanup |
| Numeric values and traps | [Numeric contracts](the-felis-programming-language/src/reference/numeric-contracts.md), [target profiles](compiler-ir.md#numerical-contract-and-existing-target-differences) | [Numeric literals](../neco-rs/neco-rs/src/lowering/numeric_literals.rs), [CPU emitter](../neco-rs/neco-rs-codegen/src/common_ir.rs), [PTX emitter](../neco-rs/neco-rs-codegen/src/ptx.rs) | [Direct-IR CPU matrix](../neco-rs/neco-rs/tests/common_ir_cpu.rs), [source boundaries](../neco-rs/neco-rs/tests/runtime_fixtures/signed_numeric.rs), [i64 bits](../neco-rs/neco-rs/tests/runtime_fixtures/i64_bits.rs), [unsigned vectors](../neco-rs/neco-rs/tests/runtime_fixtures/unsigned.rs); retain target differences |

## Names, dependency surfaces, and type/effect evidence

The [source type/effect guide](the-felis-programming-language/src/reference/type-effect-contracts.md) and
[module visibility](the-felis-programming-language/src/reference/module-visibility.md#executable-dependency-and-scope-contracts)
connect the ordinary function rules to
[module contract tests](../neco-rs/neco-rs/tests/module_contracts.rs).
These fixtures combine an origin, a facade dependency, and a consumer instead
of checking isolated names only. Public aliases preserve nominal declaration
identity, generic argument/result types, and IO effects. Parent/sibling privacy,
private constructors, and public signature exposure have separate negative
cases, including unused imports/definitions and inactive branches. Every
rejection is paired with a valid repair; accepted CPU sources execute through
API and CLI under both startup modes with exact output and status checks.

Imported CPU/PTX helpers also retain target restrictions. Their negative
fixtures check cause-specific diagnostics and absence of fresh ELF/PTX
artifacts; repaired fixtures emit PTX without invoking CUDA. This finite group
does not establish a complete namespace/type/effect theory or GPU execution.

## Data and CPU pattern evidence

The [data/pattern guide](the-felis-programming-language/src/reference/data-pattern-contracts.md) connects ordinary declaration
kind/field/constructor checks to complete nested CPU patterns, ordered guards,
and exact scrutinee/caller output. Dedicated API/CLI tests execute all four
finite nested choices and recursive/generic ADT examples under both startups.
Overlapping guards on the same struct show that the first eligible arm
executes. Exact output and exit status distinguish IO and loop transfers in
the selected bodies. Paired unused-function cases reject IO, control
transfers and `never` calls inside the guard itself.
Unused and inactive invalid source is rejected with executable repairs;
selected rebuild failures preserve previous artifacts. Inferred bare structs
with unused kind parameters add nested binding/match,
nominal/field rejection and explicit-owner consumption evidence; independent
ptrace observations cover both API/CLI artifacts and startups. A guard can read
a Copy binder inside a tuple field while the sibling Rc remains available to
the selected arm. Both guard outcomes have resource observations, and passing
the Rc to a guard helper is rejected in an unused function. The same pattern
on an explicitly applied struct is currently rejected even when its fields
are independent of the parameter. Applied ADT evidence
also covers distinct ordered type arguments, nested applications, aliases,
pattern-bound type arguments and stored versus phantom owners. Constructor
results in this finite group repeat their type binders in order; permuted results
have an unresolved implementation inconsistency and are not certified.
Argument-bearing struct patterns, arbitrary metadata,
PTX match and GPU execution are outside this finite group.

## Static trait contract evidence

The [trait evidence guide](the-felis-programming-language/src/reference/trait-contracts.md) maps six dedicated tests to
resolved trait/target identity, method-local type arguments, nested generic
constraints, implementation completeness/effects, potential overlap and the
package orphan rule. Rejections include unused declarations and inactive calls;
valid repairs execute. Fresh outputs stay absent on rejection, while selected
rebuild cases preserve earlier successful ELF/PTX bytes and still report failure.
The finite CPU group adds no GPU execution, ownership resource observation or
formal proof guarantee.

## Proof, declaration, and metadata evidence

The [proof/declaration evidence guide](proof-declaration-contracts.md) connects
[dedicated public-path tests](../neco-rs/neco-rs/tests/proof_declaration_contracts.rs)
to theorem auditing, ordinary compilation, witness relevance, closed aliases
and proved Type fields. It distinguishes successful logical audits from rejected
runtime witnesses, and finite static metadata from arbitrary local type
computation. CPU positives execute through API/CLI under both startups;
negatives check ELF/source-map/PTX publication and repaired controls.
The [proof guide](the-felis-programming-language/src/reference/proof-checking.md) remains the primary logical contract.

## Focused CPU contract evidence

The following additions complement existing tests instead of repeating their
full matrices. The source tests compile through the public Rust API and CLI,
compare ELF bytes, and execute both artifacts under both startup modes.

| Contract / boundary | Specific executable evidence |
| --- | --- |
| Return transfers control out of its enclosing function, evaluates its operand once, and leaves no normal continuation on that edge | Existing `early_return_scalar`, `early_return_effect_order_and_once`, `early_return_nested_operands_and_unit`; invalid/unreachable source has separate negatives |
| An earlier returning call operand stops later argument evaluation; typed conditional return in a tuple stops later fields | `early_return_skips_later_call_tuple_and_boolean_operands`: later zero/overflow division would fault if evaluated. `early_return_tuple_fields_preserve_effect_prefix_and_skip_suffix`: exact `abd` on return vs `abcd` on fallthrough observes ordered IO field effects and the caller continuation |
| `bool_and`/`bool_or` select their RHS by the first bool; an evaluated RHS can return from the enclosing function | `early_return_skips_later_call_tuple_and_boolean_operands` covers both skipped and selected RHS, with return and division/remainder faults as distinguishable observations. This is the compiler's bool-builtin handling, not a rule that arbitrary function arguments are lazy |
| Returning and normally continuing branches check their owners independently; loop state must transfer or be consumed on every edge | `early_return_owner_branch_preserves_only_normal_continuation` selects different-sized arrays on return/fallthrough and exercises zero/two continue edges before returning loop state. Independent child-ptrace checks require 2/2 and 1/1 allocations/frees respectively, with live0. `early_return_owner_branches_still_check_unused_paths` rejects dropped/reused owners in unused functions and a literal-false return arm |
| CPU i32 shift counts use low five bits, right shifts zero-fill; signed division truncates toward zero with dividend-signed remainder; width truncation remains explicit | `signed_numeric_source_boundaries_through_parameters_and_returns`: 21 word-valued examples plus a narrowing-before-u8-division example, compared at the original width; includes counts 31/32/33/-1 and i64 wrap/high-word values. Complements the larger direct-IR and i64/unsigned vector tests |
| Selected CPU signed i32/i64 division **and remainder** by zero or MIN/-1 signal SIGFPE | `signed_numeric_selected_source_division_and_remainder_signal`: eight source cases, checking signal 8 and absence of a normal exit code. Exact `selected` stdout before the operation distinguishes operation execution from startup failure; the safe boundary test requires normal exit and `pass` |

CPU lowering also accepts a source-checked tuple field whose expression has no
normal result, such as `(7i32, ({ #return 37i32; }), 0i32)` in an i32-returning
function. This previously failed during runtime type preparation. The unfinished
tuple has no runtime layout; lowering evaluates the prefix and transfers control
at the field instead of trying to construct it. This fixes an implementation bug
without adding implicit owner cleanup or changing the source-checking rules.

`early_return_unconditional_tuple_fields` covers the original reachable example,
first/last fields, nested products, and skipped division traps.
`early_return_unconditional_tuple_effect_order` observes exact `ad`, `abd`, and
`abcd` output for first/middle/last returns and `abd` for a nested return, with
`d` emitted by the caller. Metadata prefixes, both branch return edges, and
break/continue inside a return operand have separate regressions.
`early_return_unconditional_tuple_owner_transfer` and
`early_return_unconditional_tuple_returns_multiple_owners` each require exactly
two allocations and frees, live0, and distinguish the returned array lengths;
later allocations must not run. Missing consumption, reuse, wrong return type,
and an unsequenced IO suffix still fail source checks in unused definitions.
A reachable temporary owner in the evaluated prefix must also be consumed:
`early_return_unconditional_tuple_does_not_drop_prefix_owner` rejects its escape
at the return edge through core ownership verification. Successful CPU cases do
not establish PTX support or complete reachability analysis for indirect transfers.

From this directory's parent (`felis-lang/`), the focused CPU checks are:

```sh
cargo test --offline -p neco-rs --test early_return -- --nocapture
cargo test --offline -p neco-rs --test ownership_paths
cargo test --offline -p neco-rs --test runtime_fixtures signed_numeric:: -- --nocapture
cargo test --offline -p neco-rs --test common_ir_cpu numeric_operations_conversions_and_boundaries
cargo test --offline -p neco-rs --test common_ir_cpu selected_integer_division_and_remainder_trap
```

Resource observations in `early_return` require Python 3 and child-ptrace
permission; lack of permission is an unverified resource check, not evidence of
an ownership leak. See the [test guide](../tests/README.md#cpu-early-return).
These focused commands do not run the full suite or CUDA. The finite
[robustness oracle](../tests/compiler-robustness/README.md) supplies broader
seeded i32/structure comparisons with independent evaluation and subprocess
limits; it is not a substitute for named conformance examples or negative checks.

## Target and proof boundaries

- CPU return support does not imply PTX return support: PTX `#return` is rejected
  by the existing source tests. GPU memory/effects have their own
  [IO/PTX contracts](the-felis-programming-language/src/reference/owned-io-ptx.md).
- CPU i32 out-of-range shift masking is not a shared PTX rule. i64 shifts and
  unsigned arithmetic have their own documented vectors. GPU execution needs
  the explicitly documented CUDA environment and is not inferred from CPU or
  PTX-text success.
- Preserve the documented CPU/PTX differences for float comparisons and
  exceptional values. Finite arithmetic examples do not establish a complete
  NaN, rounding, signed-zero, or exceptional conversion policy.
- [Lean ownership models](../verification/lean/README.md) prove their stated
  abstract-machine properties. Native tests observe concrete executions; neither
  claims a proof of the Rust compiler, Linux syscalls, all source translations,
  or automatic cleanup on fatal exit.

For a discrepancy, retain the source, target/startup, expected contract, actual
compile/runtime outcome, and compiler revision. Distinguish an implementation
bug, stale documentation, an intentional target difference, and an unresolved
contract before changing behavior. The remaining syntax/name/type/effect and
book/builtin coverage needs systematic review; this initial index does not
claim those areas fully audited.


## Explicit builtin never

[Explicit never](the-felis-programming-language/src/reference/declaration-forms.md#explicit-never-type) is covered by
`builtin_never` unit tests in [source SSA](../neco-rs/neco-rs/src/lowering/source_ssa/tests.rs)
and [core IR](../neco-rs/neco-rs/src/core_ir/tests.rs), the dependency alias and
generic and metadata argument/capture tests in [module contracts](../neco-rs/neco-rs/tests/module_contracts.rs),
and the explicit array and metadata-owner cleanup tests in [early return](../neco-rs/neco-rs/tests/early_return.rs).
These check CPU non-returning calls and both startup modes, static rejection,
argument evaluation, metadata body expansion, terminal process descriptor
specialization (including pure recursion), dependent input evidence before
metadata erasure, tuple metadata and non-returning return operands, explicit
array/Rc release rights in mixed ADTs, preservation of scalar traps before later
argument IO, owner transfer and source-level PTX
rejection. Recursive frontend-only metadata graphs remain explicit diagnostics;
IO recursion and static Type-field provenance retain their existing restrictions.
They do not
claim CUDA execution or a general runtime layout for composites containing never.
