# neco-felis

This Felis workspace contains the first Felis implementation of neco. The
`cli` package handles arguments and file I/O. The `compiler` package
recognizes two entrypoint forms and writes a static Linux x86-64 ELF directly
from the checked program. Both forms use a single owned file AST from
[`std_felis_parser`](../docs/the-felis-programming-language/src/reference/felis-parser.md).

## Bootstrap and run

On Linux x86-64, run these commands from the public repository root (the
directory containing `Cargo.toml`, `std/` and `neco-felis/`):

```sh
cargo +1.99.1 build --release --offline --locked -p neco-rs
work=$(mktemp -d)
cp target/release/neco-rs "$work/neco-rs-stage0"
chmod a-w "$work/neco-rs-stage0"
"$work/neco-rs-stage0" build neco-felis -o "$work/neco-felis"
"$work/neco-felis" build neco-felis/tests/fixtures/exit-37.fe > "$work/program" &&
  chmod u+x "$work/program"
"$work/program"
# Expected process exit status: 37.
```

The verification runner allows 600 seconds for the stage-1 build.
The [bootstrap timing](COMPATIBILITY.md#bootstrap-timing) records earlier
measurements from the declaration AST implementation.

The bootstrap compiler reads the workspace manifests and builds `neco-felis`.
The resulting CLI reads a single source file and emits the ELF on standard
output. Run the generated file directly on Linux x86-64 after marking it
executable. The CLI and its output run without a Rust compiler, assembler,
linker or package manifest at runtime.

## Source forms

A pure unit entrypoint exits with status 0:

```felis
#entrypoint start_here;
#pub #fn start_here : () {
    (())
}
```

The explicit exit form can compute its status using local bindings, as in
[locals-42.fe](tests/fixtures/locals-42.fe):

```felis
#use std_core::io::IO;
#entrypoint main;
#fn main : () #with IO {
    #let x = 10i32;
    #let y = 32i32;
    #let z = i32_add x y;
    #let _ <- IO::sys_exit z;
    ()
}
```

Local bindings infer `i32`, `u8`, `bool`, `StaticBytes` or an option of one of these types. Optional type annotations are checked,
as in `#let x : i32 = 10i32;` or `#let ready : bool = i32_gt x 0i32;`.
Initializers see earlier bindings. A new binding with the same name shadows
the previous one after its initializer. Expressions support local names,
signed decimal literals and the binary operations `i32_add`, `i32_sub`,
`i32_mul`, `i32_div` and `i32_mod`. Group nested calls with parentheses,
for example `IO::sys_exit (i32_mul x (i32_sub y 1i32))`.

An `#if` expression selects one of two expressions of the same type. For example,
[conditional.fe](tests/fixtures/conditional.fe) computes a magnitude using
`#if i32_lt x 0i32 { i32_sub 0i32 x } #else { x }`.
The condition requires a `bool` value, such as `true`, `false`, a boolean
local or the result of applying `i32_eq`, `i32_lt`, `i32_lte`, `i32_gt` or
`i32_gte` to two i32 operands. The exit status must be an i32. Both arms are checked and only the selected arm
runs. Each arm may declare its own locals before its result expression.
For example, `#if i32_lt x y { #let z = i32_add x y; z } #else { x }`
makes `z` visible only within the first arm. Nested expressions and
`#else #if` are supported.

Boolean operations include `bool_not`, `bool_and` and `bool_or`. AND skips
its right operand when the left is false, and OR skips it when the left is
true. A skipped operand must still type check.

The bit operations `i32_xor`, `i32_shl` and `i32_shr` work on 32-bit words.
Shifts use the low five bits of the shift count. Right shift fills with zeros.

Addition, subtraction and multiplication wrap to 32 bits. Signed division
truncates toward zero. Both division and remainder raise SIGFPE on Linux
x86-64 for a zero divisor or the pair `-2147483648i32` and `-1i32`.

Each signed literal requires an adjacent `i32` suffix, permits an optional leading
minus and must fit in `i32`. Linux reports the low eight bits of the status.

Byte literals use decimal or hexadecimal notation, as in `42u8` or `0x2au8`.
They must be unsigned and in range 0–255. Use `u8_from_i32` to keep the
low eight bits of a signed value and `i32_from_u8` to zero-extend a byte.
The `u8_` operations support the five arithmetic operations and five
comparisons listed above. Arithmetic wraps to eight bits.

## Static bytes

String literals have type `StaticBytes`. The executable stores the byte
length and UTF-8 payload in its read-only segment. `static_bytes_len`
counts bytes, including embedded NULs. `static_bytes_get "abc" 1i32`
returns `98u8`. A negative index or an index at or beyond the length
traps with SIGILL.

## Options and pattern matching

`Option i32`, `Option u8`, `Option StaticBytes` and `Option bool` use explicit type arguments on
constructors. A match checks both variants, in either order. A final
wildcard can replace the second pattern. Both arms must have the same
result type. The payload name is local to the matching arm.

```felis
#fn or_zero : (value : Option i32) -> i32 {
    #match value {
        Option::some _ n => n,
        Option::none _ => 0i32,
    }
}
```

## File structure

The single `#entrypoint` directive, imports and functions can appear in any
order. Functions and imports may be public. The compiler accepts unaliased
imports of the supported primitives from `std_core::primitive::i32`,
`std_core::primitive::u8`, `std_core::primitive::static_bytes` and `std_core::primitive::bool`. It also recognizes these builtins by their
bare names. It accepts `#use std_core::option::Option;` and re-exports
of local helpers such as `#pub #use ascii_is_digit;`. Whitespace and comments are allowed between tokens.

The directive must name the unit-returning function. The pure form permits
parentheses around its unit tail. The effectful form requires the
unaliased IO import, an IO effect, a final effect binding or output call, and a unit tail.
Use a wildcard for the result of `IO::sys_exit`.

## Standard output and diagnostics

The [hello example](tests/fixtures/hello.fe) writes a static message to
standard output. Build and run it with the bootstrapped compiler:

```sh
"$work/neco-felis" build neco-felis/tests/fixtures/hello.fe > "$work/hello" &&
chmod +x "$work/hello" && "$work/hello"
```

Bind a standard descriptor using `#let out <- IO::stdout;` or
`#let err <- IO::stderr;`. A descriptor can be used more than once.
`#let n <- IO::sys_write out message count;` requests one Linux write
of `count` bytes from a `StaticBytes` value and binds the system call
result as an `i32`. A short write is possible. Negative counts and counts
above the byte length trap with SIGILL. Use `_` to discard the result.
The entrypoint exits with status zero after its final output binding
unless it ends with an explicit `IO::sys_exit`. An output helper accepts one or more scalar arguments, declares
`() #with IO` as its result and ends in a unit tail. Call it as a statement,
for example `print_error "missing input";`, or bind the unit result to
`_` using `<-`. Pure expressions cannot call output helpers. Only the
entrypoint may issue `IO::sys_exit`.

## Argument count and early exit

In the entrypoint, `#let argc <- IO::argc ();` reads the Linux process
argument count, including the executable name. An entrypoint guard
can print diagnostics and exit. Its body must end in a wildcard binding
of `IO::sys_exit`, with no else branch. For example:

```felis
#if bool_not (i32_eq argc 3i32) {
    print_error "expected two arguments\n";
    #let _ <- IO::sys_exit 2i32;
};
```

Argument strings, arbitrary file descriptors and mutable I/O buffers
remain outside this subset.

## Pure helper functions

Each helper takes one or more named, typed scalar parameters and returns a scalar. It can define
locals and call other helpers, including itself. For example,
[recursive.fe](tests/fixtures/recursive.fe) calls this function:

```felis
#fn sum : (n : i32) -> i32 {
    #if i32_lte n 0i32 { 0i32 } #else { i32_add n (sum (i32_sub n 1i32)) }
}
```

The [GCD example](tests/fixtures/gcd.fe) calls `gcd 210i32 126i32` with two
arguments. Each argument is checked against its corresponding parameter,
and calls must supply all parameters in order.

A helper block can end with `#return value;`. An early return can also
appear inside a conditional expression or a guard statement such as
`#if i32_eq n 0i32 { #return 1i32; };`. The guard body must end in a control transfer. Statements following an unconditional return are rejected.

A [loop expression](tests/fixtures/loop.fe) can carry typed scalar parameters.
Initializers see the outer scope. The body can use local bindings and guards
such as `#if done { #break acc; };` and must end in a control transfer.
A value-producing `#break` exits the innermost loop. All breaks in that
loop must agree on the result type. Supply the next values together using
`#continue`, grouping compound arguments with parentheses. The compiler
evaluates every argument before replacing any parameter.

All helper bodies are checked, including unused functions. Recursion uses
the process stack. There is no tail-call optimization or stack overflow
check. Other declarations and statements are rejected.

The CLI exits with 0 after writing the ELF, 1 on source errors or I/O failures
reported by the OS, and 2 on malformed arguments. Diagnostics go to standard error. Source diagnostics
include a zero-based UTF-8 byte offset into the original file. If the names
differ, the diagnostic points to the function name. Validation completes before
ELF emission begins. The CLI reads up to 1 MiB and uses the lexer’s piece limit
and the file parser’s shared node and depth limits.
Before recursive lowering, Stage 1 checks the maximum number of applications,
arrows, groups, conditionals, matches, loops and blocks on a single AST path.
The limit is 128. This includes each parameter arrow and therefore bounds
the argument area encoded by `ret imm16`. Consecutive statements are peers
and do not increase one another’s depth.

## Verify

From the public repository root, with the fixed bootstrap executable above:

```sh
python3 -B neco-felis/tests/verify.py "$work/neco-rs-stage0"
```

To check reproducibility in the same environment, run:

```sh
python3 -B neco-felis/tests/verify.py --repeat-bootstrap "$work/neco-rs-stage0"
```

The option runs the fixed Rust compiler twice with separate output
directories. It compares the complete stage-1 executables, prints the
SHA-256 on success and fails before executing the suite on any difference.
This tests stage 0 → stage 1. Building stage 2 still requires additional
language and package support.

The CPU-only suite bootstraps the workspace, runs the stage-1 CLI from
temporary directories with an empty `PATH`, inspects ELF metadata and signed
immediates, and compares stdout, stderr, exit statuses and signals with Rust-built
programs. It also compiles selected definitions directly from the lexer,
standard library, compiler and CLI sources. The [comparison ledger](COMPATIBILITY.md)
records the pinned baseline, tested contracts and remaining work.
