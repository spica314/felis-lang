# Propositions and Proofs

This chapter explains the standard mathematical source. The explicit
[`check-proofs` command](reference/proof-checking.md) checks dependent Pi/forall,
pure helpers, let, universes, single inductive families and structurally
recursive functions. From `felis-lang/`, run
`cargo run --offline -p neco-rs -- check-proofs std/std_math` to check the actual
Eq/Nat definitions, the zero-addition theorems below, and the
[public equality helpers and addition laws](reference/standard-library.md#equality).
Normal compilation checks all loaded top-level theorem bodies with this kernel,
including unused modules and dependency theorems, before publishing ELF/PTX or
running a program. An undefined `missing_name` in a proof now fails the build.
Packages with no theorem remain valid compilation inputs. Logical checking does
not make proof terms executable or certify the machine-code backend.

The separate [Lean verification project](https://github.com/spica314/felis-lang/blob/main/verification/lean/README.md)
checks an abstract compiler ownership model and compares fixtures with the Rust
verifier. Its proofs are written in Lean; they do not validate Felis `#theorem`
bodies or complete Felis's proof checker. It is independent of normal builds.

## Universes and quantified statements

`Type[0]` appears in the executable generic signatures in chapter 10.
`Type[u]` names a universe parameter in declarations; `Prop[u]` denotes a
proposition universe. The standard equality declaration is
[the complete Eq source](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/eq/eq.fe):

```felis
#pub #prop Eq[u] : (t : Type[u]) -> t -> t -> Prop[0] {
    #pub eq_refl : (t : Type[u]) -> (x : t) -> Eq[u] t x x,
}
```

`Eq[u] t x y` is a proposition about two values of `t`. Its constructor
`eq_refl` describes reflexive equality of `x` with itself. It is not the
primitive `i32_eq x y`, which computes a runtime bool for a branch.
A parsed universe binder does not establish that arbitrary universe-polymorphic
or dependent values can be lowered to ELF or PTX.

## A theorem and its proof function

[The Nat addition source](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/math/nat/nat_add.fe) declares:

```felis
#pub #theorem nat_add_zero_x_eq_x : #forall x : Nat, Eq[0] Nat (nat_add Nat::zero x) x {
    #fn proof : (x : Nat) -> Eq[0] Nat (nat_add Nat::zero x) x {
        Eq[0]::eq_refl Nat x
    }
}
```

`#forall` binds `x` for the statement. The local `proof` function describes how
to produce its proof for each `x`. The ordinary addition function matches its
first argument; `nat_add Nat::zero x` reduces to `x`, which explains the intended
use of reflexivity. The explicit proof audit checks this delta/iota equality for arbitrary `x`.

The second theorem, `nat_add_x_zero_eq_x`, recurses on `x`. For `zero` it uses
reflexivity. For `succ p` it calls `proof p` on the direct subvalue, then
uses `proof_eliminate` with an explicit equality motive to construct successor
equality. The kernel checks the specialized branch type and structural decrease.
Read the source for the complete argument. Ordinary runtime recursion on Nat is a separate
operation; [the executable Nat fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-nat/src/main.fe)
copies the ordinary Nat and nat_add definitions, and checks zero and successor
addition without calling either theorem. That local fixture does not establish
public imports. The separate [standard List regression](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/verified_standard_list.rs)
now also executes direct public standard Nat and addition imports.

## Checked witnesses and inductive runtime values

The [runtime witness subset](reference/proof-checking.md#erased-runtime-witnesses)
checks an explicit local `#let p : P = term;` before erasing it. A later proof
may mention `p`; runtime values and types may not. Closed proofs and symbolic
mentions of explicitly typed, direct monomorphic inductive data are supported,
including eligible recursive constructor payloads. Source
initializers still run, and the checker never assumes their values. No runtime
owner, fake Unit argument or proof representation is created.

The [finite executable example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/verified-runtime/src/main.fe)
checks a variable involution theorem about the same `flip` body that executes.
That body includes an erased witness about its parameter. The
[recursive payload example](https://github.com/spica314/felis-lang/blob/main/tests/proof-data/recursive.fe) similarly
connects an owning Nat symbol to the exact executed identity declaration. The separate logical
List fixture remains independent. The [public owning List example](https://github.com/spica314/felis-lang/blob/main/std/std_math/examples/list/src/main.fe)
connects the actual standard append/reverse bodies to general structural
involution proofs and CPU execution. Its operations transfer each element once;
the same owner-return `length` body is checked by general length and
returned-list laws. Machine-code execution tests do not constitute
a formal backend or allocator proof.

## Verification boundary

| Question | Current evidence |
| --- | --- |
| Can the public Eq, Nat, `#forall`, and equality/addition theorem bodies be parsed? | The dedicated `book_mathematical_sources_parse_without_claiming_proof_checking` parser test reads the actual three public files and checks proposition/theorem names separately; it does not check proof validity |
| Can the same ordinary Nat addition definition run on CPU? | The book-nat package keeps its local example; `verified_standard_list::imported_nat_executes_without_duplicate_standard_declarations` separately executes public Nat/addition imports |
| Are theorem statements and proof terms semantically checked? | `check-proofs std/std_math` checks the standard equality helpers, five addition theorems (including both zero-addition laws), and their referenced definitions |
| Are proof terms erased or generated correctly? | Not established by those parser or runtime checks |
| Is arbitrary universe/dependent runtime programming executable? | Only concrete generic cases elsewhere in the book are executed; broader forms are unverified |
| Are all recursive proofs terminating and logically sound? | Only the direct structural subset is checked; no formal soundness proof of the Rust checker is claimed |

A named local proof call does not establish first-class proof functions,
closures, or higher-order runtime calls. The logical audit and executable subset have separate guarantees. [Declaration forms](reference/declaration-forms.md) lists the grammar;
[std_math](https://github.com/spica314/felis-lang/blob/main/std/std_math/src/lib.fe) is the source of the examples.

## Proving list length preservation

The [public List API](reference/standard-library.md#owning-list-and-checked-reverse)
uses one executable owner-return `length : (a : Type[0]) -> List a -> (List a, Nat)`
body. `append_length` and `reverse_length` prove its count laws for arbitrary
lists; `length_owner` proves that the returned list equals the input, including
its elements and order. A theorem observes the count with
`({#let (_, n) = length a xs; n})`. Runtime code consumes both returned values;
this logical projection does not grant permission to discard an owner.
The [external consumer](https://github.com/spica314/felis-lang/blob/main/std/std_math/examples/list/src/main.fe)
proves these statements through public imports and executes the same operations.

The older [mathematical fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/verified-list/src/lib.fe)
uses separate declarations and remains a logical example. Its finite examples
are not the general proof or evidence about runtime storage or Rc. The public
API's CPU and independent owner observers are regression tests, not a formal
proof of the allocator or backend.
