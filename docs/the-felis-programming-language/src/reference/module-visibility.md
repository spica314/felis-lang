# Module Visibility

This document explains how Felis source code makes modules and imported symbols
part of a public module surface.

## Public Module Declarations

`#pub #mod` declares a child module and exposes that child module through the
current module's public surface.

This allows a module to define structure and export that structure at the same
time.

For example:

```felis
#pub #mod primitive;
```

## Public Re-Exports

`#pub #use` exposes a symbol through the current module's public surface.

This allows a module to import or bind a symbol locally and then make that
symbol visible to users of the module.

For example:

```felis
#bind_builtin "i32" #as i32;
#pub #use i32;
```

## Package-Qualified Imports

`#use` can also reference a symbol through a package-qualified path that starts
from `#package::`.

This gives source code an explicit way to name public modules and symbols from
the current package root without depending on relative lookup rules.

For example:

```felis
#use #package::math::nat::nat::Nat;
```

## Design Direction

Public module declarations and public re-exports provide explicit control over
which modules and symbols become part of a package's observable module surface.

They should remain explicit in source code so the exported API can be read from
module definitions without relying on implicit export rules.

Package-qualified imports follow the same direction: source code should be able
to spell out where a public symbol comes from when that improves readability or
stability.

## Trait Contracts

`#pub #trait` exposes a compile-time contract through the same module
surface. `#use` imports the contract and `#pub #use` re-exports it; importing
private contracts or crossing private module surfaces is rejected. Methods
belong to the contract and are not imported as ordinary functions. `#impl`
resolves the trait and target signature in its own declaring module. An
implementation must be in the package defining the trait or the outer nominal
target type. Importing a contract does not grant permission to implement a
foreign contract for a foreign type. Implementations are checked across all
loaded packages, independent of import order. See
[trait declarations](declaration-forms.md#trait-declarations).

## Ordinary function resolution boundary

Same-named functions in different modules have distinct identities. Fully
qualified calls and function imports select the declaration in the named
module, including an imported zero-argument pure initializer. Conflicting
function/builtin imports are rejected before source checking; declaration order
does not resolve ambiguity. See [declaration forms](declaration-forms.md#function-and-builtin-identity).

Ordinary functions, types and builtin bindings use the same access checks as
traits, including unused imports and direct qualified references. A private
item is available in its declaring module and descendants. Sibling modules,
parents and other packages require a public item and an accessible module path.
A public re-export checks the complete source path; a private module cannot
be used to publish an otherwise public item outside that path.

## Explicit import aliases

```felis
#use first::Number #as FirstNumber;
#use second::Number #as SecondNumber;
#pub #use first::calculate #as calculate_first;
```

The alias binds an existing function, builtin, type or trait. Constructors use
that type binding as their prefix, for example `FirstNumber::number 3i32`.
An alias never creates a second nominal type or implementation. A re-export
exposes only its alias; consumers cannot import the original spelling through
that facade unless it is separately exported.

Alias imports check the entire source module path, including unused imports.
Private items are accessible from their defining module and descendants;
private modules/items cannot be crossed from sibling, parent or other-package
scopes. Public alias re-exports require a public source and public module path.
Builtin bindings deliberately exposed by `#pub #use local;` are public sources.
Module aliases, group/glob imports, duplicate aliases and collisions with local
declarations are rejected. Simple calls respect lexical local shadowing, including
aliases; qualified declaration paths remain explicit. Aliases do not change imported initializer
order, effects, ownership or trait coherence.

## Type alias surfaces

`#type_alias` uses the same module/package namespace and private access rule
as compile-time trait declarations. Both normal and renamed imports check
alias access even when unused. Public alias targets, including tuple and
constructor arguments, must be publicly reachable; `#pub #use Alias;` performs
the same check as `#pub #type_alias Alias = ...;`. Alias expansion retains the
original resolved declaration identity across imports and re-exports.
Public function signatures and public representation members also reject private
types. See
[closed type aliases](declaration-forms.md#transparent-closed-type-aliases).

## Constructors and struct fields

Type visibility and representation visibility are independent. Constructors and
struct fields default to private; write `#pub` on each member that forms part
of the public API:

```felis
#pub #type Event : Type[0] {
    #pub number : i32 -> Event,
}
#pub #struct Point : Type[0] {
    #pub x : i32,
    #pub y : i32,
}
```

Constructor calls and patterns check member access. A direct import such as
`#use package::module::Type::private_constructor;` is rejected even when unused,
renamed, or re-exported; a public type does not make its constructors public. Field construction,
projection and complete decomposition check access to every field used, including
fields used as frontend type evidence. Private fields may contain private types;
public signatures, aliases, re-exports and public members may not expose them.
The checks run before runtime demand can discard unused declarations or branches.
They preserve declaration identity through imports, aliases and specialization.
The proof audit applies constructor privacy to proposition witnesses too.

`Vec`, `String` and `PathBuf` have private constructors. Use the public factories
and consuming accessors. `vec_from_arrayvl t array len` validates the initialized
prefix before constructing a vector; invalid lengths trap. `string_from_vec` and
`string_from_arrayvl` build strings through checked vector storage.
`pathbuf_into_parts` transfers the array and logical length, including the backing
NUL terminator, out of a path. It does not construct a path from unchecked parts.
No unsafe constructor, implicit clone or implicit cleanup is introduced.

Rust parser consumers must handle the added `token_keyword_pub` fields in
`ConstructorDeclaration` and `StructFieldDeclaration`. These are source-level
access checks, not a memory-safety guarantee against arbitrary external machine
code or a new Lean theorem about the compiler.

## Executable dependency and scope contracts

[Module conformance tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/module_contracts.rs) exercise
an origin package, a facade dependency, and a consumer under both CPU startup
modes through the Rust API and CLI entry. They distinguish same-spelled nominal
types, retain generic parameter and IO contracts across re-exports, reject
private modules/functions/constructors and missing original spellings, and run
valid repairs. Private function access from a defining module's child is valid;
parent and sibling references, including unused imports and unselected branches,
require a public declaration. Public signatures cannot expose private types.
See [type and effect contracts](type-effect-contracts.md) for the paired checks,
artifact rejection boundary, and CPU/PTX limits.
