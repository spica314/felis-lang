# Structs and Algebraic Data Types

## Structs

Use `#struct` to define a type with named fields.

```felis
#struct Span : Type[0] {
    start : i32,
    end : i32,
}
```

Construct a value with `TypeName { field = value }`.

```felis
#let span : Span = Span { start = 1i32, end = 2i32 };
```

Access fields with `value.field`.

```felis
#let sum : i32 = i32_add span.start span.end;
```

Resource fields move with their containing struct; a struct containing an owner
is itself linear. Automatic `#struct(rc)` declarations have been removed. Use
an explicit `Rc T` handle for immutable shared payloads.

```felis
#struct Point : Type[0] {
    x : i32,
    y : i32,
}
```

## Algebraic Data Types

Use `#type` to define a type with multiple constructors.

```felis
#type Value : Type[0] {
    single : i32 -> Value,
    pair : i32 -> i32 -> Value,
}
```

Call constructors with `TypeName::constructor`.

```felis
#let value : Value = Value::pair 20i32 22i32;
```

Use `#match` to inspect values.

```felis
#fn value_code : (value : Value) -> i32 {
    #match value {
        Value::single x => x,
        Value::pair x y => i32_add x y,
    }
}
```

Recursive types use ordinary algebraic declarations. Automatic `#type(rc)`
reference counting has been removed; shared immutable values use explicit
`Rc T` operations documented in [Owned Values and Memory](./ch-08-owned-values-and-memory.md).

```felis
#type List : Type[0] {
    nil : List,
    cons : i32 -> List -> List,
}
```

```felis
#fn list_sum : (list : List) -> i32 {
    #match list {
        List::nil => 0i32,
        List::cons x xs => {
            #let tail_sum : i32 = list_sum xs;
            i32_add x tail_sum
        }
    }
}
```

Use `_` only for an unused Copy payload (or an entire Copy alternative). A
linear payload still needs to be bound and explicitly consumed.

```felis
#match value {
    Value::single x => x,
    Value::pair _ _ => 0i32,
}
```

## Representation and consumption

A struct is nominal: another declaration with the same fields is a different
type. Its payload is a product; an ADT selects one of several alternatives.
Copy payloads permit reuse and wildcard discard. An ordinary recursive list
containing a recursive owner is consumed by `list_sum`; each successive match
moves the tail into the next call. This is different from an explicit `Rc List`
which retains a shared allocation until its owners are released.

Runtime nested alternatives may use successive matches or nested constructor/product patterns:

```felis
#match classify byte {
    Result::ok _ _ n => n,
    Result::err _ _ error => #match error {
        Error::invalid _ => -1i32,
    },
}
```

This fragment is [the complete library app's `code` helper](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/app/src/main.fe).
This example uses successive matches; a nested pattern may instead place an `Error` constructor
inside the outer `Result` pattern. Exhaustive matches must cover all variants,
with compatible normal results. A wildcard cannot throw away owned data.
For owned structs, consume a complete named-field binding rather than pretending
field projections are borrowing.

## Closed type aliases

Use `#type_alias` to name a repeated type expression without introducing a new
nominal type:

```felis
#use std_core::string::String;
#use std_core::primitive::i32::i32;
#pub #type_alias TextResult = (String, i32);
```

The alias has the same type equality, layout and ownership as its target.
Imports and re-exports preserve the original type identity. Public aliases
cannot expose private types. Alias targets are closed, fully applied type
expressions; generic alias parameters, recursive aliases and arbitrary
Type-returning calls are rejected. Use the original nominal constructors to
build values. The [declaration reference](reference/declaration-forms.md#transparent-closed-type-aliases)
contains the full boundary and diagnostics contract.
