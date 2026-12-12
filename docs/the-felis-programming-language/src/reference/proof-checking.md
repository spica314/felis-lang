# Proof checking

From `felis-lang/`, run the Rust bootstrap's separate proof audit:

```sh
cargo run --offline -p neco-rs -- check-proofs tests/testcases/proof-checking
```

The input must be one package directory, not a workspace or manifest file.
No executable entrypoint, native linker, GPU, checkpoint, network or Lean is
required. This command emits no ELF/PTX or persistent proof cache. It checks
all top-level theorems in the package's parsed source files, including unused
theorems and module theorems. Nested theorem declarations are rejected rather
than omitted.

Ordinary `build`, `run`, `test` and the public source compile APIs also require
proof checking before ELF, PTX or source-map publication and before execution.
They check all top-level theorems, including unused modules and loaded dependency
packages, on the same parsed snapshot consumed by runtime lowering. Unsupported
or invalid proofs fail compilation; existing outputs are never reused as a
successful build. Packages without theorems are allowed here; the explicit audit
still rejects a zero-theorem target. No persistent proof cache or skip option is
provided. Logical-only packages can use `check-proofs` without satisfying the
separate runtime entrypoint and lowering requirements.

## Dependent logical subset

The checker has a separate logical kernel with sorts, declaration references,
dependent function types (Pi), explicitly typed functions (lambda), application
and let. Source `#forall x : A, B` and `(x : A) -> B` denote the same Pi; an
unnamed arrow binds an unused variable. Names resolve to distinct binder IDs.
Shadowing selects the innermost binder and cannot make different variables equal.
For example:

```felis
#pub #prop P : Prop[0] { p : P, }
#fn identity : (a : Prop[0]) -> (x : a) -> a { x }
#theorem dependent_identity : #forall a : Prop[0], a -> a {
    #fn proof : (b : Prop[0]) -> (x : b) -> b { identity b x }
}
#theorem inhabited : P {
    #fn proof : P {
        #let a = P;
        #let witness : a = P::p;
        identity a witness
    }
}
```

The [complete kernel example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/proof-kernel/src/lib.fe) also
checks symbolic universes. Run it with `cargo run --offline -p neco-rs --
check-proofs tests/testcases/proof-kernel` from `felis-lang/`.

Theorem statements must inhabit `Prop[0]`. Each theorem body still contains
exactly one private pure `#fn proof`, whose annotation must equal the statement.
Function parameters have explicit typed names; proof bodies additionally allow
pure named `#let` bindings (inferred or annotated) and local explicitly typed
functions subject to the same structural recursion rule. Every such statement is checked, even when unused.
No generic runtime closure support is implied by logical lambda terms.

Definitional equality includes alpha-renaming, beta reduction, function eta, let substitution,
and delta reduction of referenced **checked pure functions (structurally decreasing when recursive)**.
Function eta identifies `f` with a lambda that applies `f` to its bound argument.
Proof irrelevance identifies two terms when their types are definitionally equal
propositions. This permits conversion in types indexed by proofs.
A referenced helper's type and body are checked before its body can be unfolded;
nondecreasing or mutual dependency cycles, IO/PTX, constraints, loops, mutation, FFI and
unsupported syntax are rejected. Only referenced top-level helpers enter the
logical audit; unrelated runtime functions are not certified. Checked theorems
are opaque: their types may be used, but their proof bodies are not unfolded.
There is no equality reflection, runtime execution,
layout comparison or finite-example inference of logical equality.

## Inductive families, elimination and totality

The actual standard Eq, Nat and List declarations, four Eq helper theorems,
five addition theorems and four List theorems are checked
without an entrypoint:

```sh
cargo run --offline -p neco-rs -- check-proofs std/std_math
```

This audits all thirteen theorems and their referenced definitions with the same
package/module identities as the standard source. It checks variable statements,
not just concrete additions. Ordinary builds check loaded theorems too.
The [public List consumer](https://github.com/spica314/felis-lang/blob/main/std/std_math/examples/list/src/main.fe) executes
standard imports. The existing CPU book-Nat fixture remains a separate local
copy; public Nat/addition CPU imports now have a direct regression.

The [public equality API](standard-library.md#equality) provides `eq_sym[u]`,
`eq_trans[u]`, `eq_congr[u][v]` and `eq_transport[u]` as checked, opaque theorems.
Transport accepts a family `a -> Prop[0]` for `a : Type[u]`; general Type-valued dependent
transport is not part of this API. Nat addition also exports right-successor,
associativity and commutativity, each proved for arbitrary Nat arguments.
The separate `std/std_math/examples/equality` package audits all four helpers at
symbolic universes and composes the Nat laws through public imports:

```sh
cargo run --offline -p neco-rs -- check-proofs std/std_math/examples/equality
cargo test --offline -p neco-rs --test standard_equality_proofs
```

The regression target rejects changed endpoints, transitivity middles,
congruence functions/types, transport direction/family, universe mismatches,
and a distinct module's same-spelled Eq. It mutates the actual checked helper
and Nat proof bodies and verifies success after restoration. Ordinary build
API/CLI checks load the actual declarations in one package, run a valid CPU executable,
and reject invalid proofs before creating or overwriting ELF/source-map files.
This establishes the proof publication gate, not runtime correctness of Nat.

Single inductive families may end in `Type[u]` or `Prop[0]`. Initial named
arrow domains are **uniform parameters**; subsequent anonymous domains are
**indices**. For example, `(a : Type[u]) -> a -> a -> Prop[0]` gives equality
one parameter and two indices. Constructor binders repeat the parameters first,
with the same domains and in the same order; results apply the same resolved
family and universes to those parameters and well-typed indices. Closed
nullary propositions remain supported. Constructor paths use the family prefix
(`P::p`, `Eq[0]::eq_refl`); constructors remain private by default, independently
of family visibility.

The checker verifies constructor sorts, closedness, arity, universes and uniform
parameters. A Type family's nonparameter fields must fit its universe. Recursive
fields must directly apply the same family to the uniform parameters. Negative
occurrences, recursion hidden under other constructors or transparent type
helpers, mutual inductives and cyclic family kinds are rejected. This is a
conservative direct-recursion subset, not an inference of positivity for unknown
constructors or support for nested/mutual inductives.

A logical `#match` requires an expected result type from its function result or
an annotated let. It checks every constructor exactly once, all branch bodies,
and plain field binders/wildcards. It constructs a motive by abstracting a
variable scrutinee in the expected type. Guards, nested patterns and inferred
indexed motives are outside this initial logical syntax; ordinary runtime match
support is unchanged. Indexed elimination uses the explicit proof-only form:

```felis
proof_eliminate motive scrutinee branch_for_first_constructor branch_for_second_constructor
```

`motive` is a checked function taking the family's indices, then the scrutinee;
uniform parameters are fixed by the scrutinee type. Supply branch functions in
**constructor declaration order**. Each branch takes the constructor fields
excluding uniform parameters and returns the motive at that constructor's indices
and value. This spelling is recognized only during logical proof checking, when no
local or visible declaration shadows it. It is not a runtime builtin or FFI.
The standard right-zero theorem provides a complete single-branch equality
example using named, explicitly typed local functions.

The kernel checks motive applications, constructor-specialized branch types and
result sorts. Constructor-headed elimination has an iota reduction; elimination
of a neutral variable remains neutral. General Prop elimination is restricted to
Prop results. Transport into Type is allowed only for the checked reflexive
shape of equality: one Type parameter, two indices of that type, and precisely
one constructor with a single value and identical result indices. A name such
as `Eq`, or having one constructor, grants no privilege. Forming a function type
with a proof domain is allowed; this does not authorize eliminating that proof
into Type. There is no equality reflection or arbitrary cast.

Referenced recursive functions and local proof functions must decrease a single
structural argument at every self call. The checker tries the explicit arguments
in order and accepts one consistent position; it traces direct recursive fields
from constructor matches, nested matches and let aliases. Recursive universe
arguments must explicitly equal the current definition's levels; polymorphic
recursion at changed levels is rejected. Pattern fields obtain their types and
universes from the scrutinee and its checked constructor schema. The original argument,
an increased argument, argument swaps, partial bare self references and mutual
recursion cannot supply a decrease. All branches are checked, including unused
ones. General runtime recursion, loop and IO remain separate and are never
normalized by this audit. Reduction unfolds a checked fixpoint only when its
structural argument is constructor-headed; neutral calls are compared without
unbounded unfolding. The step budget below is still only a resource guard.

These are logical finite values, independent of machine layout and linear
runtime consumption. General proof-argument erasure, indexed runtime storage, general totality
inference, well-founded/mutual recursion and backend correctness are not provided.

## Verified list functions


The public [owning List API](standard-library.md#owning-list-and-checked-reverse)
uses the same parameterized List, append, reverse and owner-return length bodies
in the kernel and CPU compiler. `append_nil`, `append_assoc`, `reverse_append`,
`reverse_reverse`, `length_owner`, `append_length` and `reverse_length` are
general structural proofs. Audit the external consumer with
`check-proofs std/std_math/examples/list`, or execute it with
`run std/std_math/examples/list`. It imports standard Eq/Nat helpers.
`length a xs` returns `(List a, Nat)`; its count is observed inside propositions
as `({#let (_, n) = length a xs; n})`. Runtime consumers must consume the returned
list and Nat. This is a projection of the executable body, not a proof-only
length implementation or permission to discard owners. The following older
fixture demonstrates mathematical length laws using separate declarations.

The logical subset supports nondependent tuples of Type fields, tuple values
and nested tuple let patterns with exact arity. Field universes are checked and
combined by maximum; proof-valued fields and recursive occurrences nested in product
constructor fields remain rejected. Projection reduces only a checked tuple
value. There is no tuple eta rule, dependent pair, field mutation or runtime
borrow introduced by this support. It participates in capture avoiding
substitution, universe instantiation, positivity and structural recursion checks.

From `felis-lang/`, run:

```sh
cargo run --offline -p neco-rs -- check-proofs tests/testcases/verified-list
```

The [complete package](https://github.com/spica314/felis-lang/blob/main/tests/testcases/verified-list/src/lib.fe) defines its
own mathematical Nat, Eq and parameterized `List A`, then checks five theorems.
`append_length` states that append adds lengths for arbitrary lists;
`reverse_length` states length preservation for every element type and list.
These statements reference the very same checked `length`, `append`, `reverse`
and `add` declarations whose bodies the kernel unfolds, without a runtime copy.
Empty and singleton calculations supplement the general proofs.

Reverse recursively appends a singleton to the reversed tail; this simple
quadratic algorithm is intentional. Its proof combines append length, the
structurally recursive `add_one` lemma, successor congruence and equality
transitivity. Congruence and transitivity are checked functions using explicit
Eq elimination, not trusted theorem names or additional axioms.

The API/CLI regression mutates reverse to discard elements, corrupts the addition
lemma, introduces unresolved and non-total helpers and substitutes a different module's
same-spelled reverse. Each must fail with no checked result or persistent
artifact; restoring the definitions must pass. There is no persistent proof cache.
The package is an independent logical example, not a new runtime standard List.
It provides no proof erasure, linear resource handling, machine arithmetic,
allocator/Rc safety or ELF/backend guarantee, and requires no Lean or new crate.

## Erased runtime witnesses

Ordinary compilation accepts explicitly typed local proof witnesses in free
functions and their nested functions/blocks:

```felis
#let evidence : Eq Bit x x = Eq::refl Bit x;
#let _ : Eq Bit x x = evidence;
```

The annotation must directly resolve to a checked `#prop` family (possibly
applied to arguments). The kernel checks its sort and the entire pure proof
term, including referenced helpers and structural decrease, before either
statement is removed. Named witnesses may be used by later proof witnesses;
they cannot occur in runtime values or runtime types. The wildcard form binds
nothing. Neither form adds a Unit operand, function argument, allocation,
retain, release or runtime proof representation.

A witness may be closed, or mention explicitly typed runtime parameters,
locals and loop parameters of a direct, monomorphic `Type[0]` inductive family.
Constructor payload fields must themselves be such families, with direct
unnamed field domains and exact nominal results. Direct recursion is allowed;
mutual families, parameterized/indexed families, aliases, builtin machine
values, arrays and explicit Rc payloads do not cross this boundary. The whole
schema is checked for positivity, sorts and constructor identities before any
symbol is introduced. A constructor pattern over a known symbol also supplies
fresh symbols for its eligible fields, including nested constructor patterns.
The pattern does not create an equation identifying the scrutinee with that
constructor.

Each source binding gets a fresh logical symbol with that exact nominal family
identity. The initializer still executes normally; its value is **not** assumed
by the kernel. Shadowing creates a distinct symbol. Inferred locals remain
outside this boundary. These immutable mathematical mentions do not consume,
clone or release the runtime payload; the normal ownership checker still checks
every runtime use and normal return. An abrupt process exit retains its existing
fatal-resource contract.
Proof variables may be repeated without making runtime owner rights. Using a
proof after a runtime binding shadows its name follows the new runtime binding;
using an erased name cannot fall back to a same-spelled global declaration.

The [executable finite example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/verified-runtime/src/main.fe)
proves `flip (flip x) = x` for every `Bit` using the same `flip` declaration that
runs on the CPU. `flip` itself contains an erased reflexive witness about its
parameter. The theorem audit sees its original checked body; runtime lowering
receives that body's syntax with only checked witnesses removed. Package/module
and declaration identities, parameter order, remaining syntax and source spans
are preserved. Logical symbols are compilation-local and are not runtime SSA IDs
or reusable proof tokens. This connection does not require a canonical frontend
arena or assert formal correctness of the lowering/backend.

The [recursive payload example](https://github.com/spica314/felis-lang/blob/main/tests/proof-data/recursive.fe) uses the same
`identity` declaration in its variable theorem and runtime call. It mentions
an owning Nat symbol without duplicating the owner, then deconstructs the
six input/output shells. The same recursive body reconstructs Nat and is proved equal by structural
induction. Witness removal preserves the executable bytes.
This does not interpret machine integers or establish an Rc/list ghost view.

The normal proof audit runs first on the original parsed snapshot. Witness
checking additionally visits unused free functions and loaded modules/dependencies,
including both branches and loop bodies. It never selects a branch by evaluating
a runtime scalar. The explicit `check-proofs` command remains a theorem audit;
normal compilation additionally checks runtime witnesses. A runtime effect,
`break`, `return`, `exit` or loop inside an erased proof is rejected rather than
executed or discarded. Surrounding runtime initializers, operands and control
are preserved. The erasure walk does not introduce a proof-argument ABI, equality
transport/casts or general dependent data views. The top-level List length
proofs above do not add local certificates over parameterized runtime lists.
Proofs about runtime Rc contents and borrowed List views remain unsupported. The independent runtime ownership
verifier still rejects owner duplication and implicit drop.

## Universes

`Type[n] : Type[succ n]`, with checked u64 levels, and `Prop[0] : Type[1]`.
`Prop[0]` and `Type[0]` are distinct sorts; neither is silently coerced to the
other. There is no cumulativity or `Type : Type`. A Pi returning a proposition
has sort `Prop[0]` over the supported domains. A Pi returning a Type has the
maximum domain/result level; a proposition domain contributes no larger Type
level. Proof elimination has the separate restriction described above.
Only `Prop[0]` is supported. These are the explicit logical rules, not claims
about arbitrary dependent runtime programs.

Functions and theorems may bind explicit level parameters with `[u][v]`.
Levels are unsigned decimal u64 constants, bound level names, `succ u`, or
`max u v` (parenthesize nested expressions). `Type`, `Prop`, `succ`, `max` are
reserved universe binder names. For example:

```felis
#fn identity[u] : (a : Type[u]) -> (x : a) -> a { x }
#fn maximum_identity[u][v] : (a : Type[max u v]) -> (x : a) -> a {
    identity[max v u] a x
}
```

Every level argument is explicit, in declaration order: for example,
`maximum_identity[2][1] Type[1] Type[0]`. The parser represents bracket suffixes
and ordinary arguments uniformly; the first declared number of arguments are
interpreted as levels. Bare polymorphic references require those level arguments.
There is no implicit universe inference or relational constraint syntax.

The kernel normalizes successor/max expressions into a maximum of constants and
parameter offsets. Definitional level equations must hold symbolically; a helper
with unequal `u` and `v` is not rescued by one later call setting both to zero.
Unknown/cyclic level expressions fail. Instantiation substitutes level expressions
through the checked type and transparent body, checks addition overflow, and
rechecks sort/type constraints before exposing the reference. Symbolic successors
can therefore be checked generically yet fail at a particular overflowing level.
Concrete/symbolic level support does not make arbitrary higher-kind source
computation available to the runtime compiler.

## Identity, coverage and limits

References use the existing trait namespace's package, module, import and public
re-export checks. Same-spelled declarations in different modules remain distinct.
Private imports and private module paths are rejected. The shared private rule
allows the declaring module and its descendants. This does not generalize the
ordinary runtime visibility boundary. Imports in the target package resolve even
when unused. The explicit audit checks only referenced dependency theorems/helpers;
normal compilation checks all theorems in every loaded package. Unrelated runtime
functions are not required to satisfy logical totality.

Checking, checked and unchecked definitions are distinguished. No checked result
is returned after an invalid proof, unsupported form, cycle or incomplete check.
Each kernel operation has a 200,000-step budget; exhaustion is an unsupported,
incomplete check, never evidence of equality, inequality or theorem validity.
This budget is a resource guard, not a termination proof. The source adapter
uses compilation-local IDs, with capture-avoiding substitution during reduction;
there is no persistent proof cache or new frontend runtime evidence graph.

## API and results

`neco_rs::proofs::check_proofs(&Path)` returns `CheckedProofs` or `ProofError`.
The result has private fields and read-only `target_theorems()` and
`dependency_theorems()` lists of qualified declaration names. It describes this
in-memory audit only; it is not a reusable proof token for later compilations.
The CLI prints the two counts and every checked target theorem. Nothing is
reported checked on failure. Error categories distinguish input/parse errors,
zero-theorem audits, name/visibility resolution, unsupported forms and invalid
proofs; all CLI failures have a nonzero exit status.

The trusted implementation is the Rust logical kernel, source adapter, its parser
and namespace resolver, and the execution environment. No formal soundness
proof of that implementation is claimed. The theorem audit alone adds no runtime
ABI changes, general termination checker or guarantee about native code, memory safety,
Rc, CUDA or the independent Lean ownership model.
