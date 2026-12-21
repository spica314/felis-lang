# neco-felis comparison ledger

Current bootstrap instructions use the toolchain selected in the
[public root](../rust-toolchain.toml), currently Rust 1.100.1. The versions,
binary hashes and timings below describe historical fixed comparisons; use
their recorded source revision and Rust 1.99.1 when reproducing those results.

## Baseline

The earlier owned-declaration comparison used [`neco-rs`](../neco-rs/README.md) built
from Felis repository Version
`blake3-256:4c67d54200b3f9b80f8aa416243f383a44579ce60eb1962636ce7ad279598017`.
The comparison uses the standard library at that pin. The stage-1 build also
includes the changes to this workspace. From the public repository root, use
a fixed copy of the bootstrap executable for the Linux x86-64 comparison:

```sh
cargo +1.99.1 build --release --locked --offline -j 4 -p neco-rs
work=$(mktemp -d)
cp target/release/neco-rs "$work/neco-rs-stage0"
cmp target/release/neco-rs "$work/neco-rs-stage0"
chmod a-w "$work/neco-rs-stage0"
sha256sum target/release/neco-rs "$work/neco-rs-stage0"
python3 -B neco-felis/tests/verify.py "$work/neco-rs-stage0"
```

The Rust 1.99.1 release binary used here has SHA-256
`61513c255107bc591ced7a7337f0fb8c1331c0effd6d4bc5951f21e2329c6701`.
Build environment and source paths may affect executable bytes. The original
bootstrap comparison used Version
`blake3-256:350a1e557615d11cbaba0c137a9c3fd6d4ac0d8f73365affe3181bb786b5f36f`
and dev binary SHA-256
`66bc02682d671b7c4335454ee1fd2d9943102d55048d352f52705a40b09f98d6`.

## Bootstrap timing

Before the migration to the file AST, one paired comparison on Linux x86-64 used the same pinned Rust 1.99.1
release stage 0 and CPU affinity for both source versions. The total of the main
compiler phases increased from 40.25 seconds to 418.79 seconds with the owned
declaration AST connected. Source validation, runtime acceptance and SSA lowering
account for most of the difference.
A second paired run measured 35.02 and 404.84 seconds using the same phase sum.

Set `NECO_RS_TEST_TIMINGS=1` when running the stage-0 bootstrap command from the
README to print the phase times. The total sums `parse-root`,
`workspace-dependencies`, `collect-packages`, `collect-declarations`,
`validate-source`, `runtime-acceptance`, `lower-ssa` and `emit-elf`. The
package and SSA subtimings are nested in those phases. The verification runner
sets a 600-second timeout for the stage-1 bootstrap. Stages 2 and 3 remain open.

After adding scalar loops and function calls, two builds on the same Linux
x86-64 core compared optimized test-profile bootstrap compilers before and
after reusing owner equations for shared callees. All four stage-1 binaries
were byte-identical (SHA-256
`821f67e51210e191a4266b8727a536e8963e7cd637accdb624b18bc8ae840f49`).
Other tests were running concurrently. These are observations on this
workspace, not timing thresholds.

| Bootstrap compiler | Owner equations (s) | Main phase sum (s) |
| --- | --- | --- |
| Before reuse | 88.284, 97.699 | 117.10, 134.87 |
| With reuse | 0.036, 0.091 | 21.94, 25.58 |

## Local bindings and arithmetic

The file AST checker resolves each local to a stack slot and emits a linear
sequence of constants, loads and binary operations. The ELF writer tracks
stack depth as it emits x86-64 instructions so temporary operands can coexist
with earlier bindings. A single constant keeps the original immediate exit
sequence.

The runner compares the two compilers on `locals-42.fe`, shadowing, nested
calls, signed division and remainder, wrapping addition, large stack offsets
and SIGFPE cases. It checks stage-1 rejection of forward references, invalid
types and wrong argument counts separately.

## Conditional expressions

The checker emits a conditional jump, an alternative arm and a join.
The writer patches forward jumps as it encounters the matching markers.
Tests exercise signed ordering at both i32 extremes, equality, nested
branches and division traps in unselected arms. Comparisons produce boolean
values that can be bound to locals. Both arms must produce the same scalar
type. The runner checks annotations, inferred types and scalar type errors.
On block exit the writer keeps this value and drops the block’s local slots.
Scope tests cover shadowing, nested operands with live temporaries and
rejection of references to locals outside their branch.

Short-circuit AND and OR use the same branch instructions. The tests
place division by zero on the right to distinguish evaluated and skipped
operands. Bit operation tests include negative shift counts and high bits
that distinguish logical from arithmetic right shifts.

## Byte operations and library code

The runner takes the scalar definitions from `std_core/src/ascii.fe` and
`std_felis_parser/src/lib.fe` verbatim and combines them with a test
entrypoint. It checks the lexer’s word predicate against the ASCII helpers
for all 256 byte values, plus selected hexadecimal digits, Unicode space
and case conversions. A separate test appends a driver to the entire unmodified
`ascii.fe`, including its imports, local re-exports and `Option i32` result.
The Rust reference uses the repository sysroot for those cases. Stage 1
uses a single slot for an option with a presence tag above the payload.
Nested options, general algebraic data types and linking separate modules
remain open. The full parser still requires stage 0.

The compiler tests also extract `digit_value` from `builtins.fe` and
`escape` from `strings.fe` without changing either definition. For each
function a small driver maps the process argument count minus one to
a byte value. Both compiler outputs run on all 256 values. The test
compares them with independent expected results, including the invalid
digit or absent escape result represented by exit status 255.

## File declarations

The runner checks the directive before and after functions, public and
private declarations, interleaved imports, repeated primitive imports,
wrong module paths and names that collide with builtins. A duplicate
directive is diagnosed at the second directive.

## Pure helper calls

Function signatures are read from the file AST. The emitter computes label
addresses during layout and emits direct relative calls. The caller pushes
arguments from left to right. The callee returns the scalar in RAX and
removes its arguments.
This internal calling convention is private to the generated image.
The runner covers both declaration orders between helpers, recursive and
mutually recursive calls, live caller temporaries, duplicate declarations,
incorrect argument counts, mixed scalar parameters, incorrect result types
and an invalid unused body.

Early returns discard locals and intermediate operands above the return
address. The runner tests a return inside a right operand, nested guards,
unreachable tails, return type errors and a live caller operand.

## Scalar loops

Loop labels resolve forward breaks and backward continues. The emitter
updates parameter slots in place and removes body locals before restarting.
Tests cover swapping parameters, nested loops, a long-running counter,
initialization scope, boolean results and inconsistent argument or break types.

## Terminating branches

A loop body can end with `#match` or `#if` instead of a literal transfer.
The checker accepts it only when every arm returns, breaks or continues, so
the statements before the branch run and no path falls through the body.
Nested branches, early returns, prefix bindings and mixed break/continue
arms are compared with the native compiler. The checker is syntactic:
it still rejects a value arm that no run reaches, which the native compiler
accepts.

## Unsigned 64-bit words

Stage 1 accepts `u64` literals in decimal or `0x` notation and the
arithmetic, bitwise, shift and comparison operations from
`std_core::primitive::u64`. A literal is stored as eight little-endian
bytes in the read-only segment and loaded with one instruction. Values
wrap to 64 bits, shift counts use the low six bits, and comparisons use
the unsigned condition codes. `u64_from_i32` sign-extends,
`i32_from_u64` keeps the low 32 bits, and the byte conversions truncate
or extend. Division or remainder by zero writes nothing and exits with
status 101, which is the native compiler's panic path.

The runner compares literals at both ends of the range, wrapping
arithmetic, masked shifts, unsigned ordering, conversions and the
division traps with the native compiler. Negative or out-of-range
literals, mixed operand types and annotated mismatches are rejected.
`Option u64`, `i64`, `u32` and the remaining conversions stay outside
this subset; a space between the digits and a suffix is also rejected.

## Enums

Each `#type` declaration receives a file-order id and each member a tag.
A nullary constructor compiles to a tag constant, and a payload
constructor shifts its scalar argument into the high 32 bits and adds the
tag. `#match` duplicates the scrutinee, truncates it to the low 32 bits
for the tag test and extracts a bound payload with a 63-bit shift, so arm
locals keep their stack slots. `Option` of an enum keeps its presence bit
at bit 63, which preserves payload bits below it.

The runner compares parameters and results, loop parameters, shadowing,
annotations, `bool`, `StaticBytes` and `Option` arm values, nested
matches, out-of-order arms, payload constructors of `i32`, `u8` and `bool`
values (including negative and zero payloads), payload wildcards and
`Option` of a payload-bearing enum with the native compiler. Missing,
duplicate, unknown, wrong-type and arity-mismatched arms are rejected, as
is matching a value that is not an enum.

A deterministic generator builds 40 enum programs with random member
kinds, arm order, wildcards, payload values and optional wrappers, and
compares the generated binaries with the native compiler. The runner also
compiles the compiler's own `limits.cost`,
`state.scalar_id`, `state.scalar_at`, `state.optional`, `state.payload`
and `ir.decode` against the real `TermKind`, `Scalar` and `Instruction`
declarations.
Payload arguments are limited to one scalar that fits in 32 bits; 64-bit
payloads, struct payloads and optionals with more than one payload remain
outside the subset. Option of an enum assumes its id fits below bit 63.

## Structs

Stage 1 accepts `#struct` items with at most 16 fields, builds literals
with `alloc` and `store_field`, and reads fields with `load_field`. A
value is one slot holding a pointer into a 64 MiB arena created with
`mmap` at program start; a program using neither structs nor pairs keeps the
previous code layout and immediate-exit form. Field order in a literal
is free, every field must appear exactly once, and nested structs,
enum-typed fields and `Option` of a struct use the same one-slot
representation.

The runner compares literals, field access, shadowing, parameters,
returns, nested structs and `Option` of a struct with the native
compiler, and rejects unknown, missing, duplicate or mismatched fields,
field access on non-structs, and declarations above 16 fields. It also
compiles the compiler's own `state.error_at` with the real `Diagnostic`
and `ErrorKind` declarations. The parser's `span_through` decomposes two
real `Span` values and constructs a third. The driver passes that span
to `patterns.wildcard` inside the parser's `TermNode` and checks the end
offset with a nested pattern. Drops and arena reuse remain open.

## Pair values and patterns

The two fields of a pair occupy an arena block. Helpers pass and return
one pointer. A pair type records two ordered 12-bit component tags.
Enum IDs 0–1007 and struct IDs 0–1023 fit their respective tag ranges.
A pair or an optional pair needs a larger tag, so each local keeps its
AST index and type in separate entries. Direct nesting of pairs and
tuples with other arities remain unsupported.

The runner compiles `elf.binary` and `elf.width` with the real `Instruction`
declaration. It checks the 64-bit remainder encoding and the sizes of
three instructions, covering a pair return, a wildcard arm and a payload
constructor. Additional cases cover annotated bindings, shadowing,
wildcards, nested patterns, loop and branch scope, and both variants
of `Option (A, B)`. The checker rejects duplicate names within a pattern,
wrong arity, mismatched components and enum payloads that would truncate
an arena pointer. Field initializers may create locals while the address
of the enclosing value is still on the stack.

The runner also checks 14 nested pair calls, 10 nested round trips
through `u8`, and five nested loops. During development, the first
implementation exhausted an 8 MiB stack on an existing nested loop.
Keeping expression dispatch in a tail match lets stage 0 emit calls
instead of expanding each expression kind in recursive callers. Loop
bodies always transfer control, so they use the terminating statement
path directly. On Linux x86-64, a stage-0 build with a source map
took about 208 seconds including 138 seconds for `ssa-emission`.
This measurement depends on the host and compiler version. The tests
cover the specified depths and do not establish a stack bound for all
inputs allowed by the parser.

## Covered behavior

The runner copies the same source bytes into an isolated package for
`neco-rs build`. It passes the standalone source file to `neco-felis build`.
Accepted cases compare the native process exit status and exact stdout/stderr.
Rejected cases check both compilers’ rejection and lack of an output image.
The stage-1 diagnostic text and byte offset have independent expectations.

| Case | neco-felis | Pinned neco-rs |
| --- | --- | --- |
| Pure unit entrypoint (`unit.fe`) | Exit 0 | Exit 0 |
| Named public pure function with a grouped unit tail (`named-unit.fe`) | Exit 0 | Exit 0 |
| Unit tail inside 63 parenthesis groups | Exit 0 | Exit 0 |
| Unit tail inside 64 parenthesis groups | Reject at the term depth limit | Exit 0 |
| Explicit exit (`exit-37.fe`) | Exit 37 | Exit 37 |
| Explicit exit with a matching non-`main` name | Exit 37 | Exit 37 |
| Negative literal and comment trivia (`exit-negative.fe`) | Exit 254 | Exit 254 |
| Literal `0i32`, `-2147483648i32`, `2147483647i32` | Exit 0, 0, 255 | Exit 0, 0, 255 |
| Unclosed function body (`missing-brace.fe`) | Reject at EOF | Reject |
| Different names in the directive and function, in both forms | Reject at the function name | Reject |
| Invalid pure unit result type, effect, or tail | Reject at the offending syntax | Reject |
| Missing directive semicolon or function close, and duplicate directive | Reject at the unexpected token or EOF | Reject |
| `u8` argument to `IO::sys_exit` (`wrong-exit-type.fe`) | Reject at suffix | Reject |
| Extra unit function after the entrypoint function (pure and explicit) | Reject at the extra function | Exit 0 or 37 |
| Pure function with a let statement before the unit tail | Reject at `#let` | Exit 0 |

The file AST tests also cover comments inside paths, import aliases, extra
statements, bracket applications, and trivia between the number and suffix.
The runner also checks stage-1 malformed UTF-8, unknown keyword, unterminated
comment, invalid exit literals, byte offsets after Unicode text, input size,
missing source, output write failure, and malformed CLI arguments.
Repeated stage-1 builds of accepted cases produce identical bytes. ELF
assertions cover executable type, entrypoint, load permissions, stack
permissions and the four-byte immediate of the x86-64 exit sequence.

## Remaining work

| Surface | Current boundary |
| --- | --- |
| CLI and packages | Stage 1 exposes `build SOURCE` with binary stdout. Package discovery, dependency resolution, binary selection, `-o`, executable permission setting, `run`, `test`, source maps, formatting and proof checking remain separate work. |
| Source syntax and checking | Stage 1 checks both forms on one owned file AST, including the IO import, signature, statement and tail. It matches the function name and checks local references, operation arity and literal spelling and range. General syntax, name resolution, declaration collection, type/effect/ownership checking and diagnostic parity remain open. |
| IR and targets | Stage 1 lowers scalar stack operations, immutable bytes, structured branches, direct calls and a small set of Linux system calls. General source IR, CFG and verification, indirect calls, mutable buffers, linking, libc-start, and PTX/CUDA remain open. |
| Bootstrap | The pinned Rust compiler builds stage 1. Stage 1 compiles fixtures, the ASCII module with a driver and selected compiler routines. Building the compiler with Felis and comparing stages 2 and 3 remain open. |

The ELF comparison contract covers executable structure, permissions and
observable native behavior.

## Static bytes

The comparison covers UTF-8, escapes, empty strings, bounds traps and
literals returned from functions. Stage 1 uses RIP-relative addresses
for length-prefixed literals. The low 32 bits of an option hold the
payload, including literal addresses in the fixed low-address ELF image.
Changing the image base or supporting PIE would require revisiting this layout.

## Standard output

The comparison includes the hello program, repeated writes, separate
output and error streams, embedded NULs, a write count used as the next
length, and zero or out-of-range counts. Only standard descriptors and
static bytes are supported. The compiler itself still writes ELF to
stdout and diagnostics to stderr.

The output helper test extracts the actual `print_error` definition from
`cli/src/neco-felis.fe`. It compares direct and nested calls, a forward
reference, and the exit status after returning to the caller.

## CLI argument guard

The comparison also uses the beginning of the CLI’s actual `main` through
its argument count check. Too few or too many arguments must produce the
same usage line on stderr and status 2. A synthetic continuation returns
the count for a valid invocation. This exercises the guard and output
helper without requiring Stage 1 to compile argument strings or file I/O.
