# Proof, declaration, and type metadata evidence

The [proof guide](the-felis-programming-language/src/reference/proof-checking.md) defines the logical subset and witness
relevance rules. [Declaration forms](the-felis-programming-language/src/reference/declaration-forms.md#transparent-closed-type-aliases)
defines closed aliases, while the [generics chapter](the-felis-programming-language/src/ch-10-generics.md#type-returning-functions-need-their-own-public-path-check)
distinguishes concrete specialization, proved Type fields, and unsupported
local type annotations. The dedicated
[contract tests](../neco-rs/neco-rs/tests/proof_declaration_contracts.rs) connect
these boundaries through public APIs and the real CLI.

## What each check establishes

| Check | Evidence | Limit |
| --- | --- | --- |
| `check-proofs` and `proofs::check_proofs` | Checks the theorem statements, proof bodies and referenced helpers in its logical subset | Does not certify unrelated runtime expressions or local proof witnesses in unrelated functions; success is not permission to skip ordinary compilation |
| Ordinary compilation | Checks top-level theorems and local runtime witnesses before publishing executable artifacts | Success is not a proof of native lowering, machine arithmetic, memory safety, or every language construct |
| Local proof witness erasure | Named evidence can feed multiple later witnesses; no runtime value is created | An erased name cannot become a runtime operand or fall back to a same-spelled global; a later runtime binding shadows it normally |
| Closed aliases | A chain ending in a concrete type is transparent in explicit generic arguments and annotations | Even unused aliases reject unresolved targets, expansion cycles, scalar values and arbitrary Type-returning calls |
| Static Type field evidence | An initialized Copy struct field can establish a local annotation and explicit type argument | A local `T = meta i32` does not establish `value : T`; arbitrary dependent runtime computation is not implied |

Field type arguments must name an existing Type-valued field. Scalar/missing
fields fail independently. An unknown parameter field cannot justify an i32
argument merely because one caller supplies i32; the repaired function exposes
that dependency in its signature. A runtime conditional joining i32 and u8 field
evidence fails even when the scalar condition happens to select i32; making both
arms agree supplies the positive control.

Constructor kind arguments also retain their exact universe domains and results.
A nominal `Type[0] -> Type[0]` constructor is accepted by a helper with that kind;
changing either domain or result to `Type[1]` rejects calls in an unused function
and an inactive branch. This finite check does not imply universe inference or
arbitrary higher-order runtime functions.

The finite executable group uses a monomorphic two-constructor type with a
checked identity helper and alpha-renamed theorem binders. Changing the helper
body invalidates the next audit and compilation; an earlier successful check is
not a reusable certificate. A well-typed constant replacement fails the original
identity theorem; supplying its honest constant-result theorem compiles and
executes with a different exit code. This distinguishes changed semantics from
a missing-name rejection and from accidentally executing a stale binary.
The theorem-shape cases reject unused declarations
with a public/effectful proof function, mismatched annotation, non-propositional
statement, or extra proof-body declaration. Each case has a valid declaration
that is audited, compiled and executed.

For unrelated runtime witnesses, both direct and inactive-branch false witnesses
leave the theorem audit valid but fail ordinary compilation. The witness reuse
case compares executable bytes with a version without witnesses; runtime
shadowing is also executed. These observations supplement the broader
[proof checking](../neco-rs/neco-rs/tests/proof_checking.rs) and
[proof erasure](../neco-rs/neco-rs/tests/proof_erasure.rs) matrices rather than
claiming a complete proof or type metatheory.

## Artifacts and targets

The tests compile via the Rust source-map API and CLI `build --source-map`,
execute the API/CLI ELF files under both `kernel-start` and `libc-start`, and
require exact exit status and empty output. A valid sibling PTX declaration
provides a driver-free publication control. Rejections check that fresh ELF,
source-map and PTX files remain absent; selected rebuilds preserve all earlier
successful bytes while still returning failure. Restoring the source must
compile and execute again. Earlier files are evidence of the earlier build,
not success for the rejected source. This does not establish transactional
publication for arbitrary IO failures or GPU behavior.

From `felis-lang/`:

```sh
CARGO_BUILD_JOBS=2 cargo test --offline -p neco-rs --test proof_declaration_contracts -- --test-threads=2
cargo test --offline -p neco-rs --test proof_declaration_contracts -- --list
```

These ordinary integration tests require Linux x86-64 and a native libc linker
for `libc-start`. They use no CUDA, ptrace, model input, Lean or network. PTX is
emitted and inspected, never executed. No production compiler semantics are
changed by this evidence group.
