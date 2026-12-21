# Declaration Forms

This document records declaration and expression forms that are already used by
the Felis standard library and repository test cases.

It is intentionally narrow: it describes the currently documented source forms
that are observable in [`std/`](https://github.com/spica314/felis-lang/tree/main/std) and
[`tests/testcases/hello-world/`](https://github.com/spica314/felis-lang/tree/main/tests/testcases/hello-world) rather than
trying to define the whole language grammar at once.

## Entrypoint Declarations

`#entrypoint` marks a named function as a binary entrypoint. The declaration
must end with `;`.

Example:

```felis
#entrypoint main;
```

The documented shape is:

```felis
#entrypoint <name>;
```

## CPU early return

`#return expression;` returns from the lexically enclosing `#fn`. The operand
is evaluated once and checked against its declared result type. Unit is written
`#return ();`; `#return;` and return outside a function are errors. A body whose
paths all return can omit its tail. Normal fallthrough still needs a matching
tail result. Statements and tails after a directly transferring statement are
rejected in bodies using return, including when every arm of a branch transfers
control. Unselected arms and unused declarations still receive source checks.

```felis
#fn choose : (n : i32) -> i32 {
    #if i32_eq n 0i32 { #return 37i32; };
    n
}
```

CPU tuple fields evaluate from left to right. A field can contain an
unconditional return, including in a nested tuple: the evaluated prefix runs
once, the return exits the enclosing function, and later fields do not run.
The unfinished tuple is never constructed. Source checks still apply to later
fields and to subsequent syntax; a field-level transfer does not exempt them
from type, effect, or ownership checking. The
[conformance tests](https://github.com/spica314/felis-lang/blob/main/docs/language-conformance.md#focused-cpu-contract-evidence)
exercise these cases through both CPU startup modes.

A return moves its result owners; every other live Linear value must be consumed
explicitly before returning. Loop state must also be returned or explicitly
finished. No implicit drop, unwinding, or process-exit cleanup is added. Return
is not allowed in match guards or PTX bodies. IO results must first be sequenced
with `<-` in an IO function; return does not make an effectful expression pure.
Type/Kind results retain frontend evidence and have no runtime Type operand.
Existing higher-kind and dependent-equality restrictions still apply.

## Public Function Declarations

`#fn` declares a function. `#pub #fn` declares a public function that becomes
part of the enclosing module surface.

Function declarations can also carry a `#with` clause between the type
annotation and body. In current sources, `#with` attaches an Algebraic Effects
`Effect` to the declaration.

Example:

```felis
#pub #fn nat_add : (x : Nat) -> (y : Nat) -> Nat {
    #match x {
        Nat::zero => y
        Nat::succ p => {
            Nat::succ (nat_add p y)
        }
    }
}
```

```felis
#fn main : () #with IO {
    ()
}
```

The documented shape is:

```felis
#fn <name> : <type> {
    <body>
}
```

or, when exported:

```felis
#pub #fn <name> : <type> {
    <body>
}
```

or, with an effect annotation:

```felis
#fn <name> : <type> #with <effect> {
    <body>
}
```

## Model Declarations

A module can declare a named state model. An initial-state member returns a
value of the model state type. Invariants and terminal predicates each receive
one state and return `bool`.

```felis
#model Counter : CounterState {
    #init initial : CounterState {
        CounterState { n = 0i32 }
    }

    #action increment : (s : CounterState) -?> CounterState
        #when (i32_lt s.n 3i32) {
        CounterState { n = (i32_add s.n 1i32) }
    }

    #invariant bounded : (s : CounterState) -> bool {
        i32_lte s.n 3i32
    }

    #terminal done : (s : CounterState) -> bool {
        i32_eq s.n 3i32
    }
}
```

Member names are unique within a model. An action ends its signature with
`-?>`. This arrow is reserved for the final arrow of an action signature.
A parenthesized `#when` after the signature gives a pure Boolean expression in
scope of the action's parameters. Each action call evaluates its guard once.
A true guard runs the body to produce the successor. A false guard disables the
transition and skips the body. An omitted guard enables the action. The
compiler checks all member bodies and guards for type, effects and ownership,
including the body of an action with a false guard.

The CPU implementation currently accepts a structurally `Copy` state type
and actions with one named state parameter. Within the declaring module,
`Counter::initial`, `Counter::bounded s` and `Counter::done s` return the
corresponding declared results. A call to `Counter::increment s` returns
`(enabled, successor)` of type `(bool, CounterState)`. With a false enabled
flag the second field is the input state and the caller must omit the
transition. With a true flag an unchanged successor is an enabled self-loop.

The [finite-state checker](https://github.com/spica314/felis-lang/blob/main/projects/finite-model-checking/README.md)
shows how to adapt these calls to `Model` callbacks. The adapter chooses
candidate order and provides state equality. `Option` and recoverable
evaluation errors belong to the adapter's library interface. A trap or
nonterminating evaluation follows host execution behavior.

## Public Type Declarations

`#type` declares an algebraic type with constructors listed in a declaration
body. Use ordinary declarations without a modifier.

Example:

```felis
#pub #type Nat : Type[0] {
    #pub zero : Nat,
    #pub succ : Nat -> Nat,
}
```

The documented shape is:

```felis
#type <name> : <type> {
    <constructors>
}
```

The documented observable properties are:

- A declaration has a name and a type-level annotation after `:`.
- The body lists constructors, each private by default.
- `#pub #type` makes the declared type part of the module's public surface.
- Constructor visibility is independent of type visibility: add `#pub` to each
  constructor that consumers may call or match. Private constructors remain
  accessible in their declaring module and descendants. See
  [constructors and struct fields](module-visibility.md#constructors-and-struct-fields).

For applied ADTs, the finite [data/pattern evidence](data-pattern-contracts.md#applied-adts-with-ordered-constructor-type-parameters)
covers constructors that repeat their kind parameters in order in the result,
including renamed binders, nested applications and pattern-bound type arguments.
Arbitrary constructor-result permutations currently have an unresolved
implementation inconsistency; their positional acceptance is not a language
contract. Applied ADTs do not establish argument-bearing struct specialization.

Automatic `rc` type modifiers are no longer accepted. Immutable shared payloads
use explicit `Rc T` handles; see the [migration guide](migrate-to-owned-values.md).

## Trait Declarations

`#trait` declares a compile-time contract with exactly one named `Type[0]`
parameter and a `Type[0]` result. Each method has a name and type signature,
followed by a comma. Empty contracts are allowed.

```felis
#pub #trait Duplicate : (t : Type[0]) -> Type[0] {
    duplicate : t -> (t, t),
}
```

`#pub`, `#use`, and `#pub #use` expose and import contracts through the module
surface. Other names in signatures resolve in the declaring module, including
its imports. Unknown names, private imports, duplicate declarations or method
names, invalid kinds, and incorrect type constructor arity are errors even when
the contract is unused. Methods stay within their trait's namespace; an ordinary
function and methods in different traits can share a name.

A method signature can end with `#with IO` or `#with PTX` before its comma;
omitting an effect declares a pure method. Bodies belong in `#impl`, never in
the contract. A contract is neither a runtime value nor a type alias. Declaring
or implementing an ordinary user trait named `Copy` or `Clone` does not change ownership. The standard `std_core::Copy` and `std_core::Clone` contracts use the structural rules in [owned values](owned-values.md#ownership-rules).

## Trait Implementations and Constraints

```felis
#trait Step : (t : Type[0]) -> Type[0] { step : t -> t, }
#impl Step i32 {
    #fn step : (value : i32) -> i32 { i32_add value 1i32 }
}
#fn twice : (t : Type[0]) -> (value : t) -> t #requires Step t {
    Step::step t (Step::step t value)
}
```

Import `i32` and `i32_add` as for ordinary functions. The implementation target
must be a value type or the generic constructor pattern described below. An implementation defines every method exactly
once, with no extras and with the contract's substituted types and effect.
Parameter names can differ; method-local `Type[0]` binders remain explicit.
Implementation methods have ordinary function bodies, named parameters and the
same ownership, effect and target checks, including when unused. They have no
`#pub`, name suffixes or additional constraints.

The declaring package must define the trait or the outer nominal target type.
Wrapping a local type in a foreign builtin does not make that builtin local.
Across all loaded packages, each resolved trait/target pair has one implementation;
conflicting implementations are errors rather than import-order choices.
Trait visibility and module visibility still apply. Methods with the same name
in different contracts and ordinary functions remain distinct.

Place each `#requires Trait Target` after the complete function type and before
`#with` or the body. Repeat `#requires` for multiple constraints. The constraints
are part of the function's compile-time signature. A call must provide a concrete
implementation or carry the corresponding constraint in its own signature.
Unused functions and unselected branches are checked; concrete specialization
checks the constraints again. Call `Trait::method Target ...` with the target
as its first explicit type argument, followed by any method-local type arguments
and ordinary arguments. Bare contracts cannot be used as types or runtime values.

CPU calls resolve to existing direct calls after concrete type specialization.
PTX calls with concrete targets resolve to existing PTX helpers and obey the
current PTX signature, body and recursion restrictions. No runtime dictionaries,
trait objects, ABI parameters or new layouts are introduced. Implementations
cannot implicitly copy linear values. Bare-parameter blanket implementations, specialization,
associated types and default methods remain unsupported. Standard Copy is structural and provides a prescribed value-copy Clone; owned Clone implementations remain explicit.

### Constrained generic implementations

```felis
#impl (t : Type[0]) : Finish (OwnedVec t) #requires Finish t {
    #fn finish : (value : OwnedVec t) -> () { owned_vec_finish t value }
}
```

Import the trait, constructor and helper normally. Impl binders are distinct
Type[0] parameters, all present in the target pattern. The outer target is a
nominal or builtin constructor, never a bare parameter. Repeat binders before
`:` and repeat `#requires` after the target for multiple premises. Each premise
target must be a proper structural part of the impl target; same-sized and
growing cycles are rejected at declaration time, including unused impls.
Caller constraints can satisfy leaves while generic impls resolve outer layers.

Coherence unifies resolved target heads, including repeated parameters, across
all loaded packages. Potential overlap with generic or concrete impls is rejected
even when premises differ; source/import order never chooses a winner. The usual
outer-nominal orphan rule applies. Methods are checked with impl parameters and
premises in scope, and specialized by inserting inferred impl type arguments
before method-local type arguments. No runtime dictionary is emitted. Generic
Copy/Clone implementations that could conflict with structural Copy or prescribed
Clone are rejected. Associated types, defaults and specialization remain outside
this feature.

The [finite trait contract evidence](trait-contracts.md) connects resolved
identity, nested premises, implementation signatures/effects, coherence and
package ownership to positive/negative source tests and CPU execution.

## Erased local proof witnesses

An explicit `#let p : P = proof_term;` or `#let _ : P = proof_term;` in a free
function can be erased after checking when `P` directly resolves to a proposition
family. Named witnesses can be reused only in other proof witnesses. Runtime
values/types cannot depend on them. The [proof guide](proof-checking.md#erased-runtime-witnesses)
defines the closed/inductive-symbol subset, shadowing, purity and ownership limits;
this is not a general proof-argument or indexed-resource feature.

## Public Theorem Declarations

Ordinary build/run/test requires valid theorem proofs before publishing artifacts.
The same parsed snapshot covers unused and loaded dependency theorems. The explicit
[proof checker](proof-checking.md) checks dependent Pi/forall, pure helpers,
let, explicit universes and single inductive families, with exactly one pure,
typed `#fn proof`. Recursive logical functions require structural decrease.
The standard Eq/Nat addition theorems are checked by `check-proofs std/std_math`.
The [verified List example](proof-checking.md#verified-list-functions) checks
general append/reverse length theorems with the same referenced logical bodies.
Indexed elimination uses the explicit `proof_eliminate motive scrutinee branches...`
form described in that guide; this form is separate from ordinary runtime calls.

Local explicitly annotated proof witnesses may mention eligible monomorphic
inductive data symbols, including direct recursive payload fields. They do not
introduce owner rights or assume runtime initializer values. See the exact
[schema and relevance boundary](proof-checking.md#erased-runtime-witnesses).

`#theorem` declares a named theorem. `#pub #theorem` makes that theorem part of
the enclosing module's public surface.

Example:

```felis
#pub #theorem nat_add_zero_x_eq_x : #forall x : Nat, Eq[0] Nat (nat_add Nat::zero x) x {
    #fn proof : (x : Nat) -> Eq[0] Nat (nat_add Nat::zero x) x {
        Eq[0]::eq_refl Nat x
    }
}
```

The documented shape is:

```felis
#theorem <name> : <statement> {
    #fn proof : <same statement type> { <checked pure proof term> }
}
```

or, when exported:

```felis
#pub #theorem <name> : <statement> {
    #fn proof : <same statement type> { <checked pure proof term> }
}
```

The standard library currently uses `#forall` inside theorem statements to bind
universally quantified variables.

The executable logical subset requires exactly one private pure `#fn proof`
whose annotation equals the proposition-valued statement. The broader parsed
syntax does not authorize arbitrary declarations or expressions in that body.
See [proof checking](proof-checking.md#dependent-logical-subset) for the rules and
[proof/declaration evidence](https://github.com/spica314/felis-lang/blob/main/docs/proof-declaration-contracts.md) for public API/CLI
controls, including unused invalid declarations.

## Public Proposition Declarations

`#prop` declares a proposition-valued entity. `#pub #prop` makes that
declaration part of the enclosing module's public surface.

Example:

```felis
#pub #prop Eq[u] : (t : Type[u]) -> t -> t -> Prop[0] {
    eq_refl : (t : Type[u]) -> (x : t) -> Eq[u] t x x,
}
```

The documented observable properties are:

- A proposition declaration has a name and a type annotation.
- The body can list public constructors.
- `#pub #prop` exposes the proposition through the module surface.

## Match Expressions

`#match` performs case analysis on a value.

Example:

```felis
#match x {
    Nat::zero => y
    Nat::succ p => {
        Nat::succ (nat_add p y)
    }
}
```

The documented shape is:

```felis
#match <scrutinee> {
    <pattern> => <result>
    ...
}
```

The CPU grammar supports binders, `_`, constructor applications, tuple patterns
`(p, q)` (including `()` and `(p,)`), and complete named struct patterns
`Pair { left = p, right = q }`. These forms nest recursively. Parenthesize a
constructor application used as one argument of another constructor to make its
boundary explicit: `Tree::node (Tree::leaf n) right`. Existing unparenthesized
constructor chains remain accepted. Named fields may be reordered, but each
must occur exactly once. A binding name may occur only once per arm.

```felis
#match pair {
    (Option::some _ value, Pair { left = x, right = y }) => value,
    (Option::none _, Pair { left = x, right = y }) => x,
}
```

The scrutinee is evaluated once, from left to right. Candidates are tested in
source order; only the first matching arm executes. Tests inspect tags without
moving, retaining or freeing payloads. Selection then decomposes all owned
fields exactly once. `_` may discard Copy values and erased type binders, but
cannot discard Linear fields. All arms are checked, including unreachable and
unselected arms. A finite pattern matrix rejects missing nested alternatives
and arms covered by the union of preceding unguarded patterns; recursive types
do not cause infinite value enumeration. Or/literal/range patterns and partial
moves remain unsupported. PTX does not support `#match`.

For finite API/CLI execution and rejection/repair examples, see the
[data declaration and CPU pattern evidence](data-pattern-contracts.md).
The guide also checks inferred bare structs whose kind parameters are unused
by concrete fields, including owner decomposition. These examples do not
establish argument-bearing struct patterns or arbitrary recursive metadata.

The public Rust `Pattern` AST includes `Tuple` and `Struct` variants. Consumers
must visit their nested fields and preserve struct paths during resolution.

### CPU match guards

An arm may use `pattern #if condition => result,`. The condition is a pure
`bool` expression evaluated once, only after the pattern matches. False proceeds
to the next candidate in source order. For example:

```felis
#match token {
    Token::int n #if i32_eq n 0i32 => 10i32,
    Token::int n => n,
    Token::end => 0i32,
}
```

A guard may inspect Copy binders from a nested constructor, tuple or struct
pattern even when other fields own String, Array or Rc values. For example,
`Token::text n text #if i32_eq n 0i32 => ...` may inspect `n` while the body
must consume `text`. Linear binders are unavailable in the condition; passing
an aggregate containing them to a helper is also rejected. Abstract fields
need the existing Copy constraint. A constant guard may accompany a Linear
binding, but cannot inspect that binding. `_` still cannot discard an owner.
Guards may use Copy outer bindings and pure helpers; Linear values, including
transitively accessed Linear imported captures, IO, Never and control escapes
are rejected. Arm bodies retain normal ownership and loop-control rules.
Guarded arms do not establish exhaustiveness, including constant-true guards.
Earlier unguarded patterns make covered later arms unreachable in guarded and
unguarded matches. All guards and bodies are checked even when unselected.
PTX match remains unsupported.

The public Rust parser AST now has `MatchArm::guard: Option<Box<Term>>`.
Consumers constructing or walking arms must preserve the optional expression.

## Let Bindings

`#let` introduces a local binding inside a declaration body or expression block.

Example:

```felis
#let s : Eq[0] Nat (nat_add p Nat::zero) p = proof p;
#let stdout : StandardDescriptor <- IO::stdout;
#let hello_world = "Hello, world!";
```

The documented shape is:

```felis
#let <name> : <type> = <value>;
```

The currently observed variations are:

- `#let <name> : <type> <- <value>;` for binding the result of an effectful expression.
- Resource-valued bindings are linear: each normal path must return, store, or
  explicitly free the owner exactly once.

The source does not support reference bindings. The former `#letref`, `#excl`,
and `#borrow` forms are rejected.

## String Literals And Reserved Method Calls

Current sources also use these expression forms:

- String literals such as `"Hello, world!"`.

The parser also recognizes reserved method-call syntax in the form
`<value> .> <method>`, but the Rust bootstrap lowering pipeline does not
currently support it. Source programs that use `.>` parse successfully and are
then rejected during lowering.

Reserved example:

```felis
#let hello_world_length = static_bytes_len hello_world;
```

This means `.>` is not a currently usable expression form. Use the existing
builtin function-call forms instead, such as owned array and string helpers.

## Universal Quantification

`#forall` introduces universally quantified binders in theorem statements.

Example:

```felis
#forall x : Nat, Eq[0] Nat (nat_add Nat::zero x) x
```

The documented shape is:

```felis
#forall <name> : <type>, <statement>
```

## Scope

These supporting forms are documented here only to the extent needed to read
the current standard-library declarations. A fuller expression-level syntax
document can be added separately when needed.

## Removed Local Reference Storage

Source local storage is value-based. `& T`, `&^ T`, `#letref`, `#excl`,
`#borrow`, and `#alloca` are rejected by the parser. Use function results,
`#if`/`#match` values, tuples, and `#loop` state to carry updates. Array
allocation and mutation are IO-free and return the updated owner. See the
[owned values migration guide](migrate-to-owned-values.md).

## Function and builtin identity

Ordinary functions and builtin bindings retain separate declaration identities.
A function named `i32_add` can coexist with
`std_core::primitive::i32::i32_add`: the former uses its declared signature and
body, while the qualified builtin uses the primitive contract. A
`#bind_builtin "i32_add" #as sum_builtin;` binding provides another spelling of
that primitive. The same rule applies to owned array operations.

Functions with the same name in different modules are distinct. Qualified calls
select the declaring module; `#package::module::function` names the current
package explicitly. A `#use package::module::function;` makes that declaration
available by its last component. Two different function/builtin imports using
the same local name, or an import conflicting with a local function/builtin,
are rejected. Reordering declarations or imports does not select a winner.
Value and simple call positions both respect the innermost lexical binding:
parameters, let/pattern binders and loop state hide a same-named function or
builtin. A noncallable local stops lookup and is diagnosed with its definition
and call site, even in unused functions and unselected arms. Runtime function
values are not supported. A let binding starts after its right-hand side, so
`#let f = f 1i32;` can call the previously visible function. Nested bindings
end with their scope. Live Linear owners still cannot be shadowed.

Qualified calls such as `#package::module::function` retain their declaration
identity despite a same-named simple local. A renamed import can also provide an
unshadowed spelling. Programs that previously called through a noncallable local
must rename that local or use an explicit qualified/renamed declaration. This
rule does not merge type/constructor/trait namespaces or add member calls on
local values. The explicit logical kernel retains its existing callable local
function rules and also stops at noncallable locals.

Checking, specialization and CPU/PTX lowering use the checked callee identity;
a normal function is not reclassified as a primitive by its last component.
Internal IDs and normalized names are compilation details, not a persistent ABI.
An explicit alias, `#use package::module::name #as local_name;`, changes only
its lexical binding. Functions, builtins, nominal types and traits keep their
original declaration identity. `#pub #use ... #as ...;` exports the alias name
only. `LocalType::constructor` works in expressions and patterns; same-named
nominal types in different modules remain distinct, including through generic
specialization and trait dispatch. A globally ambiguous simple type name is not
resolved by declaration order.

Aliases cannot name modules, use glob/group syntax, conflict with declarations
or other imports, import private declarations across their access boundary, or
re-export a private source/path. Source and alias tokens retain separate
positions for diagnostics. `#as` also retains its existing builtin-binding use.
No transparent type alias or new ABI name is introduced. See
[module visibility](module-visibility.md) for the remaining visibility boundary.

## Standard Finish contract

`std_core::Finish` is declared as an ordinary pure one-parameter trait with
`finish : t -> ()`. Concrete `#impl Finish Target` methods obey the same
coherence, effect, body and ownership checks as other implementations, even
when unused. Generic helpers require `#requires Finish t`. The compiler never
inserts a Finish call. See [explicit termination](owned-values.md#explicit-owner-termination-with-finish).

## Compiler-managed RcPayload constraint

Import `RcPayload` from `std_core::primitive::rc`. A function with an abstract
`Rc t` parameter/result must declare `#requires RcPayload t`. Constraints follow
resolved declaration identities, not marker names. They are checked in unused
functions and propagated through generic calls; concrete instantiations must
be structurally immutable. `#impl RcPayload ...` is rejected. Ordinary
`rc_read t` additionally requires `#requires Copy t`; explicit `rc_read_shared t`
uses the existing payload clone callback and supports immutable child Rc owners.
RcPayload remains compiler-managed; generic impl selection does not extend its payload subset.

## Transparent closed type aliases

```felis
#use std_core::primitive::i32::i32;
#use std_core::string::String;
#pub #type_alias ParseResult = (String, i32);
#type_alias Text = String;
#type_alias ValueKind = Type[0];
```

`#type_alias Name = TypeExpression;` binds a closed type expression in the
module namespace. `#pub`, ordinary imports, renamed imports and re-exports
apply. Names in the target resolve in the declaring module; a consumer's
same-named type or builtin cannot change the target. Alias chains expand
transparently. Parameters and local bindings still shadow alias names.

An alias can appear in annotations, tuple/container element types, concrete
trait targets and type arguments. It introduces no nominal type, constructor,
runtime value, layout, ownership rule or ABI symbol. Use the original nominal
constructor/field names to construct or decompose a value. Copy/Linear behavior
and duplicate impl detection are exactly those of the expanded type. CPU and
PTX use the existing admission rules for that type; an alias does not add PTX
support to a CPU-only type. Universe aliases remain frontend metadata.

All top-level aliases are checked, including unused declarations and aliases in
loaded dependencies. Unknown names, declaration/import conflicts, direct or
indirect expansion cycles, incomplete constructor applications, non-type
values, and arbitrary Type-returning function calls are rejected. Generic and
recursive aliases, local alias declarations and dependent value expressions
are not supported. Closed applications of existing generic types are allowed.
The existing universe overflow and type argument/kind checks still apply.

A public alias (including a self re-export) may reference only publicly
reachable types/aliases/builtin bindings, recursively through its target
arguments and tuples. Private aliases are accessible in their module and its
descendants. Access checks include every module on the source path. Ordinary function signatures and public constructor/field signatures also
check private type exposure. Constructors and fields have separate visibility
as described in [module visibility](module-visibility.md).

Errors while checking an alias identify its name token and target. Subsequent
source-checking errors include the aliases' names, declaration file/positions
and expanded targets as context; this context is not a claim that every listed
alias caused the error. Runtime IR diagnostics retain their own identity.
See the [public fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/type-aliases/src/main.fe).

## Explicit representation visibility

Constructor and field declarations accept a leading `#pub`. Without it they
are private, independently of the enclosing type's visibility. Public member
signatures and ordinary public function signatures must not expose private types.
See [module visibility](module-visibility.md#constructors-and-struct-fields) for
path, re-export, construction, projection and pattern access rules. Rust parser
consumers must supply the new `token_keyword_pub` field when constructing
`ConstructorDeclaration` or `StructFieldDeclaration` values.


## Opaque owning storage type

`OwnedSlots T` from `std_core::owned_slots` is a compiler-provided CPU type with
one Type[0] argument. It has no source constructor or accessible fields, and is
linear even when T is Copy. Its generic take/put functions return `Option T`;
normal name, type, effect and ownership checks also apply to unused declarations
and unselected branches. See [owning slots](owned-values.md#typed-owning-slots).

OwnedVec is a CPU standard-library type built from OwnedSlots with a private
constructor and explicit move/free operations. It adds no IR operation or
implicit ownership rule; see [the container API](standard-library.md#ownedvec-cpu-container).

## Stable CPU arena IDs

`std_core::arena` provides linear `Arena T` and Copy `ArenaId T` with private
constructors. Edges own IDs, while the arena owns nodes. Take/put updates a node
without invalidating its ID; insert never reuses a slot. Foreign and stale IDs
trap through a process-local, checked u64 identity. Drain moves each node to its
caller for explicit cleanup before free_empty. String-owning ASTs and ID cycles
need no shared mutable Rc. See [the arena contract](standard-library.md#stable-cpu-arena-ids)
for signatures, bounds, complexity, element restrictions and fatal cleanup limits.

### PTX artifact architecture

`#compile_ptx kernel #to blob` accepts optional `#with sm_52` or
`#with sm_80` before its semicolon. Omission retains sm_52; both emit PTX ISA
7.0. Targets apply to individual immutable artifacts, not all functions in a
binary. An sm_80 MMA artifact can declare its exact block width with
`#compile_ptx kernel #to blob #with sm_80 #block_x 128;`. The width is a decimal
integer from 32 through 1024 in multiples of 32. The public parser AST's
`CompilePtxDeclaration` includes `target: Option<String>` and
`block_x: Option<i32>`.
See [Owned IO and CUDA/PTX](owned-io-ptx.md#per-artifact-targets-and-bf16-module-selection)
for current-context checks, Driver compatibility and module selection.


`std_core::ptx::mma_bf16` is a PTX-only, explicitly typed tuple intrinsic;
`lane_id` is the PTX hardware lane index. MMA use requires an explicit sm_80
artifact and the uniform-loop/finite-reconvergence, fixed block shape contract
in [Owned IO and CUDA/PTX](owned-io-ptx.md#bf16-warp-mma).


## Explicit never type

The builtin `"never"` names the existing uninhabited, non-returning type.
Bind it explicitly, or import `std_core::primitive::never::never`:

```felis
#bind_builtin "never" #as never;

#fn forever : (u : ()) -> never {
    #loop { () }
}
```

`never` is not a reserved word. Builtin aliases, closed `#type_alias` targets,
imports and re-exports preserve its identity; a user-defined type also named
`never` remains that user's type. It has kind `Type[0]`, and diagnostics keep
the existing `<never>` spelling. No value, zero, unit conversion or constructor
inhabits this type.

A CPU function with a never result must not complete normally. A normal tail,
fallthrough or `#return` of unit/integer is rejected, including in unused
functions. A never expression in a return operand does not return from the
function. Recursive calls need no termination proof; existing restrictions on
recursive IO statement calls still apply. A call with a never result
has no normal successor; if/match continuations use the returning arm's type.
Arguments evaluate in order, so a non-returning argument prevents entry to the
callee and evaluation of later operands. A declared never parameter is a type
contract, not a runtime argument one can manufacture.

IO calls still need the IO effect and `<-` sequencing. Match guards still reject
non-returning expressions. Unselected branches, unused functions and later source
syntax retain their static checks. As with existing non-returning bindings,
a let initializer that transfers control creates no initialized value for later
source references.

An ordinary never call transfers only its explicit arguments. Any other live
Linear owner must be consumed before that call; there is no implicit drop or
cleanup. For example a never helper may take an array, explicitly `array_free`
it, and then sequence `IO::sys_exit`. Direct process exit and directly divergent
loops retain their existing contracts; the helper signature does not turn an
ordinary function call into a license to abandon caller-owned values.

The CPU IR uses a never result contract and a terminal call without a result
value, return buffer or normal continuation. Explicit never function parameters
and results in PTX are currently rejected with a source diagnostic; this is not
CUDA runtime support. Type-level aliases and unused signatures may mention
never in composites, but runtime storage containing never (tuple/nominal fields,
Rc payloads and containers) has no supported layout and is rejected. A tuple
expression whose evaluated operand diverges remains governed by the existing
non-returning tuple rules and does not materialize that storage.


CPU never calls use modular terminal calls when their parameters and captures
have a runtime ABI. Ordinary frontend type parameters such as `(T:Type[0])`
are erased and can specialize the result to never. A Copy struct containing
metadata can use its erased runtime fields through this ABI when the checked
body does not demand Type values. Capture-free pure functions that call
themselves at the same type specialization can also read and forward
symbolic `Type[0]` fields from non-generic Copy structs whose other fields
are scalars or unit, when runtime parameter types are independent of those
fields. The frontend reconstructs field evidence from each activation's
parameters. Only the erased runtime fields cross the recursive call. Generic
instantiation still requires concrete type provenance.

Other metadata aggregates and metadata captures use frontend body expansion
for non-recursive calls. Type handles stay in the frontend, and the expanded
body still has no normal return edge. Recursive calls that need a frontend
value graph beyond the scope above continue to receive an explicit diagnostic.

Terminal calls use the same process-capability parameter specialization as
ordinary CPU calls, including recursive pure functions. The registered
specialization retains its actual owner/descriptor graph and its never result;
it does not return a dummy unit or transfer an extra unique owner. Existing
restrictions on recursive IO functions remain in force. All paths retain
input-shape, dependent-type, effect and ownership checks before erasing source
metadata for the terminal ABI. Runtime argument components are materialized in
source order while metadata evidence is preserved for those checks; a scalar
trap in an earlier runtime argument cannot move after a later argument's IO.
Reading a Type field does not in itself prove the static provenance needed to use it as a generic
type argument; the existing frontend provenance rules still apply. In particular,
a global capture is not an initialized local Copy binding for a field type
argument. A checked dependent parameter may state its Type-field dependency
explicitly in its signature.
