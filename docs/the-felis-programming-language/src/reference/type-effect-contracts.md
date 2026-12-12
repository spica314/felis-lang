# Source types, effects, and imported contracts

This guide collects the ordinary function contracts exercised by the
[module conformance tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/module_contracts.rs).
It complements [declaration forms](declaration-forms.md),
[module visibility](module-visibility.md), and [owned IO/PTX](owned-io-ptx.md).
It does not define a general effect calculus or prove compiler correctness.

## Imported types retain declaration identity

An import or renamed public re-export selects an existing declaration. It does
not create a new nominal type, erase a function's parameter/result types, or
change its effect. Two modules can each declare a type called `Value`; their
values remain distinct even if their constructors have identical shapes.
A generic function's explicit type argument determines the required value type.
Local annotations, return values, call arguments, and both conditional arms are
checked against these types even in unused definitions and literal-false arms.

For example, given public `Value`, `extract`, and `emit` declarations in an
`origin::api` module, a facade can expose them under different spellings:

```felis
#pub #use origin::api::Value #as Exported;
#pub #use origin::api::extract #as read;
#pub #use origin::api::emit #as write;
```

A consumer can import `facade::Exported #as Local` and call the exported
constructor as `Local::value 42i32` when that constructor is public. It cannot
substitute an unrelated module's `Value`. The facade exposes `read`, not the
original `extract` spelling unless it explicitly exports that too. Private
constructors remain private through these aliases; a public factory can return
an abstract value without exposing its representation.

## IO declarations require explicit sequencing

An ordinary `#fn` without an effect annotation is a value function. Calling an
IO function from it is rejected, including in an unused definition. In an IO
function, bind an IO call result with `<-`:

```felis
#fn forward : (n:i32) -> i32 #with IO {
    #let result <- write n;
    result
}
```

Here `write` is an import of an IO declaration, such as the facade above.
Writing `#let result = write n;` is rejected. Nesting the IO call inside a pure
argument, such as `#let result = i32_add (write n) 2i32;`, does not hide its
effect. Sequence the IO call first, then use its bound result in the pure call.
Renaming and re-exporting a function do not remove this obligation. The tests
distinguish same-spelled pure and IO `emit` declarations in different modules
and observe exact output from selected and unselected calls through facade
aliases. An inactive branch also receives these source checks; runtime
nonselection is a separate property. Adding `<-` inside a value function is insufficient: that function
must also declare the appropriate effect.

These examples establish particular supported binding positions. They do not
claim that every pure expression can be bound with `<-`, or that arbitrary
nested effectful expressions are supported. Ownership and explicit consumption
remain separate obligations; see [owned values](owned-values.md).

## CPU and PTX helpers retain target boundaries

CPU functions cannot call a PTX helper. PTX functions cannot call a CPU helper,
even when the CPU helper is pure, imported through a public facade, and the
call occurs in an unselected arm of an unused PTX definition. `#with PTX`
therefore does not mean an ordinary host function with optional GPU effects.
Use supported operations and helpers for the selected target. Existing
[PTX ABI and type restrictions](owned-io-ptx.md#deviceview-and-kernel-entry)
also apply.

The module conformance test emits a separate valid PTX kernel only after each
target rejection has been repaired. Its checks of the `sm_52` target and kernel
entry establish driver-free artifact generation. The executed ELF checks are
Linux x86-64 CPU evidence under `kernel-start` and `libc-start`; they establish
no CUDA execution, device memory safety, or CPU/PTX numerical equivalence.

## Executable evidence

From the public repository root:

```sh
cargo test --offline -p neco-rs --test module_contracts -- --test-threads=2
```

The tests create ordinary three-package workspace fixtures, compile through
`compile_path_to_elf` and the CLI's `run_cli` entry, compare accepted ELF bytes,
and execute both outputs under both startup modes. Negative cases require the
specific visibility, type, effect, or target failure cause, and fresh rejected
ELF outputs must not exist. Target-negative fixtures also contain a valid
`#compile_ptx` declaration and require that no new kernel file is published.
Each rejected source has a valid repair that is then compiled and executed;
an unrelated package-loading failure cannot satisfy the matrix.

This checks fresh artifact publication on rejection. It does not promise
transactional removal of artifacts from an earlier successful build, or
complete coverage of all name resolution, type inference, proof, or effect
rules. [Proof checking](proof-checking.md) describes the separate proof boundary.
