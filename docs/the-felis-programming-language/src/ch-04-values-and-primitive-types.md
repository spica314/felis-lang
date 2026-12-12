# Values and Primitive Types

Felis provides primitive types such as `i32`, `i64`, `u32`, `u64`, `f32`, `u8`, `bool`, `()`, `Array`, and `ArrayVL`.

## Integers

Integer literals include a type suffix.

```felis
#let a : i32 = 42i32;
#let b : i64 = 42i64;
#let c : u8 = 42u8;
```

Hex literals use the same suffix style.

```felis
#let byte : u8 = 0x41u8;
#let len : i32 = 0x2i32;
```

Negative signed integer literals are supported for `i32` and `i64`, including
signed hexadecimal literals.

```felis
#let min_i32 : i32 = -0x80000000i32;
#let minus_one : i64 = -1i64;
```

Arithmetic operations are standard library functions.

```felis
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_mul;
#use std_core::primitive::i32::i32_div;
#use std_core::primitive::i32::i32_mod;

#let x1 : i32 = i32_add 3i32 7i32;
#let x2 : i32 = i32_sub x1 4i32;
#let x3 : i32 = i32_mul x2 61i32;
#let x4 : i32 = i32_div x3 3i32;
#let x5 : i32 = i32_mod x4 80i32;
```

`i64` and `u8` provide the same style of arithmetic, such as `i64_add` and `u8_add`.
The i64 module also exports `i64_xor`, `i64_shl`, and `i64_shr`, each taking two
i64 values and returning i64. They operate on all 64 bits; right shift uses
zero fill. On CPU and PTX the shift count is masked to its low 6 bits, so 64
means no shift and -1 means 63. This does not change existing i32 shifts.

### Unsigned integers

`u32` and `u64` are distinct unsigned Copy types. Write `4294967295u32` or
`18446744073709551615u64`; hexadecimal suffixes work too. Negative and out-of-range
unsigned literals are rejected. Import operations from
`std_core::primitive::u32` or `u64`; there are no implicit mixed integer operations.
Their add/subtract/multiply wrap at their width, right shifts fill with zeros,
and shift counts use their low 5/6 bits. Explicit integer conversions preserve
or truncate bits and extend signed/unsigned inputs according to their source
signedness. Evaluated division by zero is fatal. See the
[complete unsigned contracts](reference/standard-library.md#unsigned-3264-bit-integers).

## Floating-Point Numbers

`f32` values use the `f32` suffix. They may be written with or without a
fractional part.

```felis
#let one : f32 = 1f32;
#let a : f32 = 3.5f32;
#let b : f32 = 7.5f32;
```

`f32` provides arithmetic and comparison functions with the same naming style as integer primitives, except that there is no `f32_mod`.

```felis
#use std_core::primitive::f32::f32_add;
#use std_core::primitive::f32::f32_div;
#use std_core::primitive::f32::f32_gt;

#let sum : f32 = f32_add 3.5f32 7.5f32;
#let half : f32 = f32_div sum 2.0f32;
#let large : bool = f32_gt half 5.0f32;
```

Primitive conversion functions convert between `f32` and the supported signed
integer and u8 types. u32/u64 conversions with f32 are unavailable.

```felis
#use std_core::primitive::f32::f32_from_i32;
#use std_core::primitive::i32::i32_from_f32;

#let x : f32 = f32_from_i32 42i32;
#let y : i32 = i32_from_f32 x;
```

## bool

Import `bool`, `true`, and `false` from the standard library.

```felis
#use std_core::primitive::bool::bool;
#use std_core::primitive::bool::true;
#use std_core::primitive::bool::false;
#use std_core::primitive::i32::i32_eq;

#let literal_true : bool = true;
#let comparison_true : bool = i32_eq 7i32 7i32;
```

Comparison functions return `bool` and can be used as `#if` conditions.

## Equality

Primitive equality is provided as standard library functions.

```felis
#use std_core::primitive::i32::i32_eq;

#let same : bool = i32_eq 42i32 42i32;
```

For structs and algebraic data types, define equality by comparing the relevant fields and constructors.

```felis
#struct Code : Type[0] {
    value : i32,
}

#fn code_eq : (left : Code) -> (right : Code) -> bool {
    i32_eq left.value right.value
}
```

```felis
#type Token : Type[0] {
    eof : Token,
    int : i32 -> Token,
}

#fn token_eq : (left : Token) -> (right : Token) -> bool {
    #match left {
        Token::eof => #match right {
            Token::eof => true,
            _ => false,
        },
        Token::int x => #match right {
            Token::int y => i32_eq x y,
            _ => false,
        },
    }
}
```

## Characters and String Literals

Character literals can be used as `u8` values. They are byte-oriented: an
unescaped character must be ASCII. The supported escapes are `\'`, `\"`, `\\`,
`\0`, `\n`, `\r`, and `\t`.

```felis
#let c : u8 = 'f';
#let newline : u8 = '\n';
```

String literals are immutable `StaticBytes` values. Use
`string_from_static` when an owned `String` is required.

```felis
#let message : StaticBytes = "Hello, world!\n";
```

## Tuples

A tuple is an ordered, fixed-size product: `(i32, bool)` is a type and
`(42i32, true)` is a value. `(x)` groups an expression, while `(x,)` is a
one-element tuple. Multiple elements may also have a trailing comma. `()` remains
unit. Each element is a complete expression, so `(i32_add x y, true)` is valid.
Elements are evaluated and saved once, from left to right.

Tuple types match structurally by arity, order, and element types, with no implicit
conversion or flattening. Struct elements still use nominal type identity.
Tuples can carry scalars, ordinary structs, ADTs, and owned resources accepted by
the target. `(ArrayVL i32, i32)` is the owner-return shape used throughout this
book. A tuple is Copy exactly when its elements are structurally Copy; putting
an array or Rc in it makes the tuple linear. Returning `(owner, result)` transfers
one owner; it does not duplicate storage. Nominal structs retain their declared
identity even when their fields match another struct.

Use an inferred or annotated `#let` pattern to extract elements. Numeric
projections such as `.0` are rejected on the current
public path. Use named field access for Copy structs and complete binding
patterns when taking apart an owned struct.

## Numeric contracts and target limits

The [numeric API reference](reference/standard-library.md#primitive-module)
and [numeric contracts](reference/numeric-contracts.md) distinguish tested bit
operations from unverified cross-target behavior. Literal suffixes select a
type, not an implicit conversion. The i64 zero-fill and low-six-bit shift-count
rules above have CPU and PTX coverage. Do not infer those rules for all other
shifts, out-of-range float conversions, division faults, overflow, or NaN.
Primitive equality returns `bool`; propositional `Eq` in
[chapter 13](ch-13-propositions-and-proofs.md) describes a proof type.
