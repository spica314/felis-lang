# neco-felis comparison ledger

## Baseline

The owned-declaration comparison uses [`neco-rs`](../neco-rs/README.md) built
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

On Linux x86-64, one paired comparison used the same pinned Rust 1.99.1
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
| Extra function after the entrypoint function (pure and explicit) | Reject at the extra function | Exit 0 or 37 |
| Pure function with a let statement before the unit tail | Reject at `#let` | Exit 0 |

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
| Source syntax and checking | Stage 1 checks the entrypoint directive and pure unit function on the owned declaration AST. It matches the function name and checks the explicit exit argument’s decimal spelling and `i32` range. General syntax, name resolution, declaration collection, type/effect/ownership checking and diagnostic parity remain open. |
| IR and targets | Stage 1 emits one static kernel-start exit sequence. General source IR, CFG and verification, calls, data, linking, libc-start, and PTX/CUDA remain open. |
| Bootstrap | The pinned Rust compiler builds stage 1. Stage 1 compiles the fixture sources. Building the compiler with Felis and comparing stages 2 and 3 remain open. |

The ELF comparison contract covers executable structure, permissions and
observable native behavior.
