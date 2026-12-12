# Syntax Basics

Many declarations and control forms in Felis use `#`-prefixed keywords.

```felis
#use std_core::io::IO;
#entrypoint main;

#fn main : () #with IO {
    #let x : i32 = 42i32;
    ()
}
```

## Imports

Use `#use` to bring a name into scope. Add `#as` to choose a local name:

```felis
#use std_core::primitive::i32::i32_add #as add;
```

The alias keeps the source declaration's type and identity. Types and traits
can also be renamed; `LocalType::constructor` uses a renamed type.
`#pub #use ... #as ...;` re-exports only the alias. Module aliases and private
source/path re-exports are rejected. See the
[visibility reference](reference/module-visibility.md#explicit-import-aliases).

```felis
#use std_core::primitive::i32::i32;
#use std_core::primitive::i32::i32_add;
```

Public names from packages in the same workspace, or from dependency packages, use the same form.

```felis
#use workspace-lib::choice_code;
```

## Bindings

Bind ordinary values with `#let name : Type = expression;`.

```felis
#let a : i32 = 3i32;
#let b : i32 = 7i32;
#let sum : i32 = i32_add a b;
```

Use `<-` when binding a value produced by an effect such as IO.

```felis
#let stdout : StandardDescriptor <- IO::stdout;
#let _ <- IO::sys_write stdout message 14i32;
```

Bind to `_` when the returned Copy value is intentionally ignored. An owner
cannot be discarded this way; explicitly consume or return it.

Destructure a tuple with a pattern. A whole-tuple annotation is optional when
the right-hand side determines the type:

```felis
#let (x, (_, y)) : (i32, ((), i32)) = (3i32, ((), 7i32));
#let (single,) : (i32,) = (i32_add x y,);
```

Patterns contain names, `_`, and nested tuples. Duplicate names and mismatched
shapes are errors. `(x)` groups a pattern; `(x,)` matches a one-element tuple.
The right-hand side is evaluated once before any names are bound. Existing outer
names can be shadowed. Simple function/builtin calls also respect those names:
`#let i32_add = 7i32;` makes `i32_add 1i32 2i32` an error because the local is
not callable. Use an unshadowed import alias or an explicit declaration path such
as `std_core::primitive::i32::i32_add`. The initializer itself still sees the
previous scope, and inner block bindings end at the block boundary.
An IO-producing right-hand side uses `<-`; destructuring
itself adds no effect. Function parameters and loop headers still bind one name.

## Expressions and Blocks

The final expression in a block becomes the value of that block. `()` is the unit value.

```felis
#fn f : () {
    ()
}
```

Function calls use prefix notation.

```felis
i32_add 20i32 22i32
```

Parentheses can group an argument expression.

```felis
i32_add sum 1i32
```

## Comments

Felis supports line comments and block comments.

```felis
#use std_core::io::IO; // line comment

/* block comment */
#entrypoint main;
```

## Read prefix applications and owner bindings

`i32_add (i32_mul 2i32 3i32) 4i32` gives `i32_add` two arguments;
parentheses delimit the nested call. An unparenthesized sequence is not an
infix expression. Arguments and tuple elements are evaluated in source order.
A block normally returns its final expression; statements ending in `;` precede it.
CPU `#return expression;` instead exits the current function. Unit requires
`#return ();`.
`=` binds an ordinary result, while `<-` sequences a result requiring an effect.

Names can be rebound, including inferred tuple patterns:

```felis
#let values = arrayvl_new i32 1i32;
#let values = array_set values 0i32 42i32;
#let (values, answer) = array_get values 0i32;
array_free values;
```

Each right-hand side consumes the preceding owner before the replacement is
bound. Shadowing a live, unconsumed owner hides its cleanup obligation and is
rejected. Numeric values can be shadowed without such an obligation.

A named struct binding must consume the complete shape:

```felis
#let State { values = values, total = total } = update values n;
```

This fragment comes from [the complete owned-state source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-owned-state/src/main.fe).
Nested tuple/struct bindings decompose products. CPU `#match` also supports
nested constructor/product patterns. Or/literal/range patterns remain
unsupported. Fields cannot be silently omitted.
Repeated pattern names and shape mismatches are errors. See
[owned binding patterns](reference/owned-values.md) for the precise restrictions.
