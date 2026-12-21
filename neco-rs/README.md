# neco-rs

This directory contains the Rust crates for the bootstrap implementation of the
neco compiler. The Cargo workspace lives at the repository root.

## Current Status

The Rust bootstrap implementation is active but intentionally narrow. It can
parse Felis packages and workspaces, lower a supported subset of Felis into a
verified common IR model, and emit Linux x86-64 ELF executables for the
runtime fixtures covered by the test suite.

The implementation is not a complete Felis compiler yet. Many language
features are still handled by targeted lowering rules for entrypoint-oriented
programs, built-in primitives, and the current standard-library surface.

## Standard library lookup

For `build`, `run` and `test`, neco-rs looks up standard library sources
in this order, using one directory for the entire compilation of each package.

1. `--sysroot ROOT` selects `ROOT/std/`. The option can precede the command
   or follow it.
2. `FELIS_SYSROOT=ROOT` selects `ROOT/std/`.
3. The nearest `std/` directory in the package directory or its ancestors.
4. `../lib/felis/std/` relative to the directory containing the executable.

Relative overrides are resolved from the working directory. An explicit root
must contain `std/std_core/neco-package.json`. An invalid override fails without
trying lower-priority locations. To use a checkout from an unrelated project,
point the root at the directory containing `std/` and `Cargo.toml`.

```sh
neco-rs build ./app --sysroot /path/to/felis-lang
FELIS_SYSROOT=/path/to/felis-lang neco-rs run ./app
```

For a relocatable installation, build with `cargo build --offline --release -p
neco-rs` from the repository root. Place `target/release/neco-rs` at
`PREFIX/bin/neco-rs` and copy the matching `std/` tree to
`PREFIX/lib/felis/std/`. Use `--sysroot PREFIX/lib/felis` to prefer this copy
even when the project has its own `std/`. The compiler reads these sources at
compile time. The generated executable does not need the source tree.
`fmt` and `check-proofs` do not perform this automatic lookup.

## Compiler crates

`neco-rs-frontend` resolves source declarations and checks types, effects, and
ownership. It depends on the parser and the shared IR crate. The driver
(`neco-rs`) loads packages, checks and erases proofs, and sends the frontend's
checked functions to its SSA lowering. The driver exposes frontend diagnostics
through its existing `neco_rs::diagnostic` module.

The independent `core_ir` model, verifier, builder, dump, and a CPU backend
for scalar/aggregate SSA and direct CFGs are implemented. The verifier facade in `neco-rs-ir/src/core_ir/verify.rs` keeps the public
diagnostic and immutable verification token, and preserves the order of checks.
Its `verify/` modules separate types/target compatibility, intrinsic contracts,
function definitions/CFG/dominance, operation/callback contracts, and regions.
Ownership verification remains a separate boundary. The public
`compile_core_ir_to_elf` API accepts verified common IR. Its CPU storage and
emitter are independent of the source operation/expression model, including
exact i32/f32 bit reinterpretation, immutable typed LeakBox handles, and
scalar/LeakBox owned arrays, concrete nominal ADT variants, and explicit Rc
handles. Recursive Rc payload clone/drop functions use typed FunctionId calls,
checked variant decomposition, child retains, independent array clones and
final shell cleanup. The earlier intrinsic factory remains Copy-payload-only. Checked array range copies return both original owners without
allocation. CPU emission also verifies linear ownership.
Normal CPU/PTX compilation collects declarations and checks names, types, effects and
ownership before generating checked-source SSA/CFG and explicit static/PTX
artifacts. `compile_path_to_elf` and CLI build/run/test use this single pipeline,
run both IR verifiers, and emit through the direct kernel/libc-start writers.
There is no fallback, new/old selector or adapter from legacy operations.
PTX bodies share checked-source SSA/CFG lowering and use the verified
`codegen/ptx.rs` facade. Its private `ptx/expand.rs` module checks helper calls,
expands CFGs and remaps IDs; `ptx/emit.rs` allocates registers and emits PTX with
parallel edge copies. The facade keeps target checks, expansion, both IR
verifiers, collective checks and emission in their existing order. Expansion
returns an owned module which must be reverified. `.neco/<function>.ptx`
publication omits the physical trailing NUL used for CUDA embedding.

Ordered imports, scalar evaluation phases, frontend Type values, metadata
struct/tuple/known-ADT handles and mixed owning payload graphs use the pipeline.
Copy metadata provenance supplies local Type and struct-field type arguments;
same-shape runtime joins preserve metadata separately from actual runtime fields.
Recursive scalar calls can read erased Copy metadata struct fields. Finite
same-parameter Copy metadata returns restore the caller's static shape. Proved
constructor matches omit unselected specialization edges. Unary Rc kind arguments
resolve finite applications while preserving ordinary Linear ownership. Bare/grouped
function calls share the checked declaration and execute their effects once.
Nested Copy constructor patterns select their matching arm; recursive global
array/Rc captures use explicit capture ABIs. Type/effect/ownership checking,
both IR verifiers and actual owner-return/cleanup remain enforced. Recursive
metadata supports finite multiple-origin returns, regular reconstruction,
variant-specific joins, earlier Copy parameter Type fields and initialized local
field annotations. Exact nominal constructor kinds include multiple Type[0]
domains and higher-order domains; this is not arbitrary higher-order computation.
Checked writer equations preserve no-write loops/calls and contextual uniform
recursive array results. Pure parameter/field Type-result projection annotations
and exact nonzero universe levels also have focused tests. General writer/callback
cycles and dependent equality remain limited. Mixed fresh/process recursive Rc
roots can carry explicit runtime case/release descriptors, with exact clone ABI
checks and observed normal cleanup. Fresh shared-array roots can be distinguished
when invalidating metadata; unproved aliases remain conservative. Checked input
snapshots also cover metadata-bearing Rc. Additional CUDA lifetimes remain
limited. See the
[compiler IR documentation](../docs/compiler-ir.md) for the current boundaries.
New public core variants affect exhaustive Rust matches.

Legacy CPU IR, effect values, typed expression trees, lowering slots and the
old emitter have been physically removed. Source and artifact tests use checked
lowering and verified common IR. PTX retains declaration/syntax validation independent of CPU frames; its old
AST body compiler and layout helper are removed. Target-specific device
intrinsics and kernel ABI checks remain explicit.

CLI argument parsing, usage and executable permissions live in
`neco-rs/src/cli.rs`. Its private `cli/selection.rs` module selects package and
binary entrypoints and output paths; `cli/selection/reachability.rs` computes
reachable parsed sources without reading files or changing the manifest.
Selection preserves input source order and applies the result to the package
at one boundary. Existing internal callers continue through `cli` reexports.

The normal CLI and `compile_path_to_elf` use the internal
`native_linker::emit_linux_x86_64_libc_start_executable` API, which
passes a `ProgramImage` generated with `EntryAbi::LibcMain` to
`neco-rs-linker`, which emits the dynamic ELF without running an assembler, C compiler, CRT object linker or other
build tool. It takes explicit dependency SONAMEs, always includes `libc.so.6`,
and returns finalized ELF bytes through the compiler's `Result` boundary. It
uses `/lib64/ld-linux-x86-64.so.2` on Linux x86-64/glibc. Manifest library names
resolve to SONAMEs as described in the
[manifest guide](../docs/the-felis-programming-language/src/reference/package-manifest.md). `cuda` maps to `libcuda.so.1`,
`m` to `libm.so.6`; other names require `native-library-sonames`. `CC` and
C linker search settings no longer affect emission. Dependencies are located
by the runtime loader, and missing DSOs/symbols fail when the binary runs.
CUDA builds need no SDK or development `libcuda.so` link; execution requires
the Driver and a working GPU. Other interpreters, musl and cross targets are
unsupported. Rust compiler builds still use Rust's host toolchain.

Generated main stays at its existing address. Startup and one RIP-relative GOT
tail-jump per unique import are appended to code. Symbolic static-data/argv
references and validated five-byte external call placeholders are patched after
sizing. Startup passes
argc/argv, the loader finalizer and an aligned stack to `__libc_start_main`,
which initializes libc, calls main and exits with its return value. Existing
Felis `IO::sys_exit` lowering in `LibcMain` returns from main. Runtime syscall
exits and traps retain their existing behavior and bypass libc finalizers.
DSO constructors and destructors remain the loader's responsibility.

The image linker checks call ranges, overlap, opcode and zero displacement,
import names, arithmetic and signed 32-bit branch reach. The ELF writer also
checks actual segment page ranges and permissions. Invalid images return the
compiler `Result/Error` boundary, including `Error::DynamicElf` for writer
diagnostics. Both startup modes use the same size-based virtual layout: code
starts at `0x401000`; read-only static data begins at the page boundary after
all code (including libc startup/trampolines); the optional writable 16-byte
argv/argc storage begins at the page boundary after static data. Dynamic
metadata follows the last occupied page; the dynamic writer computes and checks
its read-only tables, writable GOT and RELRO sizes before final branch patches.
The backend supplies explicit u64 address relocations for literals, embedded PTX
and argv accesses, instead of assuming fixed data/argv addresses. File offsets
are independently aligned by each ELF writer. No argv segment is emitted when
unused. Generated code remains limited to `i32::MAX` bytes for internal rel32
branches/code identities, and each GOT/trampoline displacement must fit signed
32 bits. Each StaticBytes artifact has an i32 logical length; aggregate data size
is no longer capped by a fixed address gap. Checked address/page/file arithmetic,
Linux low canonical user addresses and available allocation impose further limits.
ELF bytes and internal data/argv addresses change; source/entrypoint/SONAME and
PTX ABI contracts are unchanged. Emission remains deterministic.

`cargo test --offline -p neco-rs-linker` covers image layout, symbolic
relocations and import patching. `cargo test --offline -p neco-rs --lib native_linker`
exercises compiler integration, source fixtures and a test DSO without a GPU. Development `cc` is required
only to build the test DSO; `readelf` independently checks imports and
relocations. The generated native
executable itself is emitted directly by Rust.

## Source formatting foundations

`neco-rs-parser::lossless` provides syntax-checked token/comment byte ranges and
conservative in-memory whitespace normalization. See the
[source formatting API](../docs/the-felis-programming-language/src/reference/source-formatting.md) for its preservation
contract and limitations. The `neco fmt` CLI and complete style formatter are
not yet implemented.

## Rust checks

Run the checks from the public Cargo workspace root (the parent of this
`neco-rs/` directory):

```sh
cargo fmt --all -- --check
cargo clippy --offline --workspace --all-targets -- -D warnings
cargo check --offline --workspace --all-targets
cargo test --offline --workspace
```

The public root's `rust-toolchain.toml` pins Rust 1.100.1 with rustfmt and
Clippy here and in every member directory. The workspace minimum is also
1.100.1. Explicit `cargo +1.100.1 test --offline --workspace` reproduces the
pinned runtime checks; compilation checks alone do not establish runtime results.
Toolchains and dependencies must be installed before offline checks; explicit
versions, environment variables and rustup directory overrides can override the pin.
Clippy keeps the structured public `Diagnostic` error API through documented,
local `result_large_err` allowances; there is no workspace-wide lint override.
Runtime tests require the native/ptrace prerequisites described in the
[test guide](../tests/README.md); CUDA additions are run separately there.

## Crates

- `neco-rs` is the compiler driver, lowering pipeline, Linux x86-64 code
  generator, CLI entrypoint, and runtime fixture tests.
- `neco-rs-parser` parses package manifests and Felis source syntax.
- `neco-rs-source` provides source spans and immutable text snapshots shared
  by the parser and Core IR.
- `neco-rs-json` is the small JSON parser used for Felis package manifests.
- `neco-rs-linker` resolves Linux x86-64 program images into kernel-start and
  libc-start executables using `neco-rs-elf`.
- `neco-rs-elf` builds the ELF executable container used by the bootstrap
  backend.

Removing the unused public `Error::Link` variant and adding
`PackageManifest::native_library_sonames` changes Rust consumers that construct
manifests or match compiler errors. Emission failures use ELF/image diagnostics;
manifest SONAME failures use parser diagnostics.

Unit artifact entries have an explicit process boundary, separate from ordinary
calls to the same declaration. Fallthrough exits with 0 in either startup mode
and preserves unused global allocations until process exit. Array snapshots,
repeated same-body frees, capture/shadow/rebind, metadata array fields,
alias/fresh-owner joins, resize loops and byte IO retain their explicit process
contracts. Clone and resize produce fresh Linear owners. ProcessBind transfers
only where a process descriptor is required. These existing process-lifetime
behaviors are not general cleanup or leak-repair guarantees.

The shared source/common-IR pipeline supports distinct u32/u64 types, complete
unsigned arithmetic/comparisons, normalized shifts, and explicit integer bit
conversions in CPU/PTX. CPU ownership and typed CUDA transfer/launch paths
retain exact scalar identity and all bits. See
[numeric contracts](../docs/the-felis-programming-language/src/reference/numeric-contracts.md) for zero-divisor failures and
existing signed/float target differences.
