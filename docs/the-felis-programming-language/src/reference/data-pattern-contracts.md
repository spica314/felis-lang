# Data declarations and CPU pattern evidence

The primary syntax and semantic rules remain in [declaration forms](declaration-forms.md#public-type-declarations),
[match expressions](declaration-forms.md#match-expressions), and
[ownership](owned-values.md). This guide connects a finite set of ordinary data
contracts to [public API/CLI tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/data_pattern_contracts.rs).
It does not certify all data layouts, recursive types, or generic metadata.

An ordinary algebraic declaration lists constructors returning its declared
nominal type; an ordinary struct lists named typed fields. Their kinds end in
`Type[0]`. Duplicate struct fields and duplicate named constructor parameters
are invalid, even in unused declarations. These checks have independent
negative examples, each followed by a repaired declaration whose value is
constructed, decomposed, and executed. Constructor and field visibility remain
subject to [module visibility](module-visibility.md); these local examples do
not replace the dependency tests.

CPU patterns recursively combine constructors, tuples, and complete named
struct fields. Field spelling, type, and nominal identity matter. Reordering
named pattern fields preserves their names, rather than changing their
positions. The tests exercise every combination of two two-constructor choices
inside a wrapper/product and distinguish all four results (21, 22, 24, 28).
They also exercise leaf and both nested-node shapes of a recursive Tree, plus
both constructors of a generic ADT containing an ordinary struct.

The effectful scrutinee fixture emits `a` then `b`, passes its result through a
pure matching function, and emits `c` in the caller. Exact output `abc` and exit
37 check the executed prefix once and the caller continuation. A mismatched
pattern has a trapping guard, a false guard has a trapping body, and the final
fallback traps: successful execution distinguishes these skipped paths from
the selected guard/body. The tests do not add effects to guards; guards retain
the existing pure-bool restriction.

Two guarded arms match the same struct. The first arm takes precedence when
both conditions are true. A Copy outer parameter controls whether the first
body writes `a` and continues the loop or the second body writes `b` and
breaks. The caller writes `c`. Exact output and exit status distinguish
`bc` (36) from `abc` (37), and a later trapping guard is skipped on both paths.

Another fixture checks unused IO functions with a sequenced IO call, a
`#return`, a `#break`, a `#continue`, or a pure call returning `never` in a
guard. Each fails before writing any fresh output artifacts. A pure bool guard
repairs each case. The repaired programs execute the IO and control transfers
in the selected body, and the repair for the `never` call executes a finite
body.

Coverage uses all preceding **unguarded** patterns: a union can make a later
arm unreachable, while a constant-true guarded arm still does not establish
exhaustiveness. Negative helpers are unused, and selected examples place an
invalid body behind a false guard or an inactive branch. Checking still rejects
nested coverage gaps, union-covered arms, duplicate bindings, tuple arity,
incomplete/extra struct fields, incompatible constructor patterns, wrong guard
and arm types, and nominal payload mismatches. Every negative has a valid
executable repair, so unrelated loading failures cannot satisfy the checks.

The tests compile through the Rust API and an actual CLI subprocess under
`kernel-start` and `libc-start`. Successful ELF and source-map bytes agree;
normal execution checks status, stdout, and stderr. An independent trivial PTX
sibling is generated without a CUDA driver. Rejections leave fresh ELF,
source-map, and sibling PTX paths absent. Selected coverage failures also
preserve the exact bytes of an earlier successful build after API and CLI
rejection separately. This is evidence about these rejected source builds,
not a transaction guarantee for arbitrary filesystem or IO failures.

## Applied ADTs with ordered constructor type parameters

Five additional `generic_adts_` tests exercise applied ADTs whose constructors
repeat all kind parameters in order in their result. Constructor binder names
may differ from declaration binder names. For example:

```felis
#type Choice : (a : Type[0]) -> (b : Type[0]) -> Type[0] {
    left : (x : Type[0]) -> (y : Type[0]) -> x -> Choice x y,
    right : (x : Type[0]) -> (y : Type[0]) -> y -> Choice x y,
}
```

The tests distinguish `Choice Pair bool` from `Choice bool Pair`, execute both
constructors and all finite `Bit` payload choices, swap the applied arguments
through a generic function, and forward a closed alias through a type parameter.
An enclosing two-parameter ADT contains a tuple of nested applications with
different payloads. A separate test binds constructor type arguments in a
pattern and uses those local type binders to reconstruct a different applied
instance; both resulting runtime branches execute.

Negative unused helpers check reversed result arguments, wrong payload types,
nominal payload identity, nested coverage gaps, redundant arms and incompatible
arm results. An inactive branch still has its constructor argument checked.
Each helper is repaired and then actually called, rather than merely removed.
Fresh API/CLI rejections publish no ELF, source map or sibling PTX; all eight
of these cases also preserve previous successful bytes on a rejected rebuild.

A `Parcel (Rc i32) (Rc i32)` forwards through a generic helper and a false
guarded candidate before both owners are read and explicitly released. Its
normal runs have exactly three allocations and three frees (one Parcel shell
and two Rc bodies), zero live allocations, and exit 37. Unused helpers that
discard, leave unconsumed, reuse a field, or reuse the forwarded aggregate are
rejected; their repaired helpers execute. Independently, a phantom argument
`Phantom (ArrayVL i32)` stores only an `i32`: the value is Copy and can be used
as an Rc payload. Repeated reads execute and ptrace observes only one Rc body
allocation/free, no ArrayVL allocation, and zero live allocations. These counts
are checked for both API/CLI executables under both startups. They are normal
execution evidence, not a fatal-cleanup guarantee.

This group does **not** establish arbitrary constructor-result substitution.
There is an unresolved implementation inconsistency when constructor result
arguments permute the constructor binders: a result written as `Flip y x` can
be treated positionally as `Flip x y`. That acceptance is not a supported
language contract. Neither such permutations nor indexed/existential
constructors are certified by this evidence. Argument-bearing struct
specialization still has the separate unresolved boundary described below;
ordinary generic ADT execution does not establish it.

## Inferred bare structs with unused kind parameters

A declaration may have kind parameters unused by its concrete fields. The
existing bare instance can be constructed without written type arguments and
keeps its nominal identity:

```felis
#struct Cell : (t : Type[0]) -> Type[0] { number : i32, }
#let cell = Cell { number = 37i32 };
#let Cell { number = n } = cell;
```

This is an inferred bare instance, not an application `Cell i32`. The dedicated
tests execute construction, field projection, local value forwarding, complete
binding and match patterns under both startups through API and real CLI. They
include an ordinary closed alias in a concrete field type, nested ordinary
struct fields and an enclosing tuple. Closed aliases to the bare parameterized
struct itself and bare parameterized names in function annotations are not
established by these examples. Same-shaped distinct nominal declarations do
not become interchangeable, field types remain checked, and nested matches
still require coverage. Each new negative example is in an unused helper and
has an executable repair.

An inferred bare struct may also contain an explicit `Rc i32` owner. The tests
consume it through a reordered binding or a match with a false guarded
candidate, read the payload and release it. They reject discarded, unconsumed
and reused owners, including projection that would discard an owned sibling.
For each successful form, the existing independent
[allocation observer](https://github.com/spica314/felis-lang/blob/main/tests/testcases/owned-memory/trace.py) traces both API
and CLI executables under both startups: one allocation, one free, zero live
allocations, exit 37. The observation needs Linux ptrace permissions and
`--program-only` excludes loader activity. It does not establish fatal-exit
cleanup or arbitrary generic owner layouts.

In an inferred bare struct, a guard can read a Copy binder nested inside a
tuple field, and the sibling Rc stays available to the selected body. The
`bare_unused_kind_structs_guard_nested_copy_field_without_moving_owner` test
passes two keys to the same function. Both match the first pattern, and the
keys select opposite guard outcomes. The arm results distinguish the paths,
and each API/CLI executable records one allocation, one free and zero live
allocations under both startups. Replacing the Copy predicate with a call that
consumes the Rc is rejected even in an unused function, before publishing
ELF, source map or sibling PTX outputs. See the
[CPU match guard ownership rule](owned-values.md#ownership-in-cpu-match-guards).

In a current compiler probe, an unused identity function over `Guarded i32`
builds under both startups. A separate unused function that matches the same
named fields on a `Guarded i32` parameter reports
`struct pattern identity mismatch`, even though its fields have concrete types.
Only the entrypoint runs in the identity probe. Argument-bearing struct
construction, projection, patterns and executable specialization still need a
coordinated parameter/substitution contract.

PTX match remains unsupported, including unused PTX definitions. Driver-free
sibling generation is not match support or GPU execution. The bare-instance
observations above supplement the
existing nested-pattern and guard stock fixtures and their independent
resource observations in the [test guide](https://github.com/spica314/felis-lang/blob/main/tests/README.md#cpu-nested-constructor-and-product-patterns).
Argument-bearing struct patterns and arbitrary recursive/contextual metadata are
outside this finite group; ordinary generic ADT examples do not establish
those capabilities.

From the public repository root:

```sh
cargo test --offline -p neco-rs --test data_pattern_contracts -- --nocapture
```

The integration target participates in the standard workspace test selection;
it has no ignored or CUDA tests and adds no stock fixture inventory entry.
The two bare-owner and two generic-owner tests invoke ptrace and require tracing
permission.
Each fixture makes a byte-checked read-only CLI copy before execution. For
controlled probes, `FELIS_CONFORMANCE_COMPILER` can select an already fixed
compiler built from the same sources as the test API. Finish build/list steps
before execution and do not relink the source compiler during copying.
