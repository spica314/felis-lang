# Generics

Felis expresses generics by passing types as arguments. The type of a type is written as `Type[0]`.

## Generic Functions

An identity function can be written like this:

```felis
#fn id : (t : Type[0]) -> (value : t) -> t {
    value
}
```

Call it by passing the type first, then the value.

```felis
#let value : i32 = id i32 42i32;
```

## Generic Types

Type definitions can also take type parameters.

```felis
#type LocalResult : (t : Type[0]) -> (e : Type[0]) -> Type[0] {
    ok : (t : Type[0]) -> (e : Type[0]) -> t -> LocalResult t e,
    err : (t : Type[0]) -> (e : Type[0]) -> e -> LocalResult t e,
}
```

In a match, constructor type arguments appear in the pattern. Use `_` when they are not needed.

```felis
#fn result_code : (value : LocalResult i32 i32) -> i32 {
    #match value {
        LocalResult::ok _ _ x => x,
        LocalResult::err _ _ _ => 0i32,
    }
}
```

The standard library provides `Option` and `Result`.

```felis
#use std_core::option::Option;
#use std_core::result::Result;

#let maybe_code : Option i32 = Option::some i32 42i32;
#let error_code : Result i32 i32 = Result::err i32 i32 42i32;
```

Use `#match` to inspect `Option` and `Result`.

```felis
#match maybe_code {
    Option::some _ x => x,
    Option::none _ => 0i32,
}
```

## Declaring Trait Contracts

A trait names operations a type would need to provide:

```felis
#pub #trait Duplicate : (t : Type[0]) -> Type[0] {
    duplicate : t -> (t, t),
}
```

A trait has exactly one named
`Type[0]` parameter, and its methods contain signatures followed by commas.
Signatures use types visible in the declaring module. `#pub` exports a contract;
`#use` imports a public contract and `#pub #use` re-exports it. Method names are
scoped to the trait and do not conflict with ordinary functions or other traits'
methods. Unused declarations are checked too.

Implement a contract for a concrete type and put constraints after a function's
complete signature:

```felis
#impl Duplicate i32 {
    #fn duplicate : (value : i32) -> (i32, i32) { (value, value) }
}
#fn duplicate_twice : (t : Type[0]) -> (value : t) -> (t, t, t, t)
    #requires Duplicate t {
    #let (left, right) = Duplicate::duplicate t value;
    #let (a, b) = Duplicate::duplicate t left;
    #let (c, d) = Duplicate::duplicate t right;
    (a, b, c, d)
}
```

Every call must satisfy the callee's constraints, using concrete implementations
or the caller's declared constraints. Implementations are unique for a resolved
trait/type pair and belong to the package defining the trait or target type.
Calls specialize statically to ordinary functions. Contracts cannot be passed
as values or used as types. Declaring or implementing an ordinary user trait named `Copy` or `Clone` does not
make a linear value copyable. `std_core::Copy` is the structural marker contract,
and `std_core::Clone::clone T value` returns `(original, clone)` with normal owner
rules. A generic `#requires Copy t` allows reuse and implies the prescribed Clone.
Array/Vec/String clones allocate independent storage; the supported concrete Rc
clones explicitly retain one owner. Marker declarations cannot make an owned
payload Copy, and manual Clone semantics on a Copy type are rejected.
See [declaration forms](reference/declaration-forms.md#trait-declarations) for the
supported surface.

## Unknown values still have ownership

A type argument makes specialization explicit: `id (ArrayVL i32) values`
moves the array, while `id i32 42i32` passes a Copy scalar. The generic body
must consume an unknown `t` exactly once. `ArrayVL t` in a signature does not
by itself make another value of type `t` Copy. Require the standard marker:

```felis
#use std_core::Copy;
#fn duplicate : (t : Type[0]) -> (value : t) -> (t, t)
    #requires Copy t { (value, value) }
```

After substitution, arrays/Rc cannot satisfy Copy. A user trait with the same
short name has no compiler ownership effect. The [Clone/Copy fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/clone-copy-traits/src/main.fe)
exercises explicit obligations and Copy implying standard Clone.

Constructors also receive explicit type arguments: `Result::ok i32 Error 7i32`.
In a match, the `_` type binders differ from an unused resource payload; the
latter cannot be discarded. [The library practice](practice-04-library-and-errors.md)
shows Option and Result specialized to concrete scalar and error types.

`Type[0]` supports these type parameters and concrete specializations. It does
not establish arbitrary dependent runtime types, all universe-polymorphic
lowering, first-class function values, higher-order calls, or closures. The
[boundary table](appendix-feature-boundaries.md) distinguishes executable
specialization from proof syntax and unverified type-level programs. Rc read
helpers containing linear children bind a concrete payload type; a generic
signature alone does not make a type-specific read available for arbitrary `T`.

## Type-returning functions need their own public-path check

A parsed `#fn meta : (t : Type[0]) -> Type[0] { t }` declaration does not by
itself make the following local type annotation executable:

```felis
#let T = meta i32;
#let value : T = identity T 37i32;
```

[The complete rejection fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-reject-type-metadata/src/main.fe)
is parsed, then rejected because `T` in the annotation is not established as the
concrete i32 type on this public path. Passing a concrete type directly to
`identity i32 37i32` is the executable alternative. This observation describes
that source form, not every conceivable type-returning or dependent function.
This rejection does not cover the field evidence described below. Arbitrary
universe parameters and value-dependent runtime shapes remain outside the
verified examples in this book.


## Static Type fields and constructor values on CPU

A declared `Type[0]` field of an initialized Copy struct can supply an explicit
type argument. The CPU public API and CLI preserve proved fields through finite
recursive reconstruction and Copy loop results. A signature can also use a Type
field of an earlier Copy parameter: `(info : Info) -> (x : info.kind) -> info.kind`.
Calling it requires static evidence for `info.kind`; an unknown field does not
justify passing an i32 literal. The body is checked for every declaration and
must consume an unknown `x` exactly once unless its contract establishes Copy.
Local `: info.kind` annotations also work when `info` is an initialized Copy
binding with proved Type-field evidence; lexical shadows must establish their
own proof. This does not make the `#let value : T` annotation above executable
or establish arbitrary dependent equality.

Constructor values with the exact `Type[0] -> Type[0]` kind may be returned by a
function and carried in Copy tuple/struct fields or initialized local aliases.
They identify `Rc`, `LeakBox`, or a nominal type constructor with that kind.
They can be passed to a declared kind parameter and applied to a concrete type;
they are frontend values, with no runtime function pointer or implicit clone.
Recursive constructor results are supported when proved normal returns agree
on one declaration identity. Nominal constructors can have multiple Type[0]
domains and exact higher-order arrow domains, including forwarding and erased
constructor-pattern binders. This does not provide partial application or
arbitrary higher-order computation. Nonzero universe parameters retain exact
levels (`Type[n] : Type[n+1]`); level and kind mismatches are rejected. Nominal
result kinds beyond Type[0] remain unsupported. A pure single-parameter function
whose normal Type result is a proved field projection can supply an annotation
such as `select info`; this uses the same earlier-Copy-parameter evidence as
`info.kind`, rather than arbitrary dependent computation.
The [contextual metadata](https://github.com/spica314/felis-lang/blob/main/tests/testcases/contextual-metadata/README.md)
and [recursive evidence fixtures](https://github.com/spica314/felis-lang/blob/main/tests/testcases/recursive-evidence/README.md)
exercise these finite forms through the public API/CLI with both startups.
[The compiler guide](https://github.com/spica314/felis-lang/blob/main/docs/compiler-ir.md) records the detailed metadata and
runtime ownership boundaries.

### Generic impl headers

An implementation may bind Type[0] parameters before the trait:
`#impl (t : Type[0]) : Finish (OwnedVec t) #requires Finish t { ... }`.
Its methods use `t` directly; callers still supply the complete target type.
Premises must target proper structural parts of the head. Potentially overlapping
impls are rejected regardless of their premises. Bare-parameter blanket impls,
specialization and associated types are unsupported. See
[the declaration rules](reference/declaration-forms.md#constrained-generic-implementations).
The explicit `owned_vec_finish` helper and this Finish instance terminate nested
owning vectors when their element types implement Finish.
