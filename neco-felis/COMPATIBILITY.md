# neco-felis comparison ledger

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
