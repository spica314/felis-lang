# Tests

This directory contains compiler-facing Felis programs and package fixtures.
Source-level fixtures live under [`testcases/`](./testcases/); production Felis
code such as the standard library lives under [`std/`](../std/).

The [neco-felis stage-1 comparison](../neco-felis/README.md#verify) is a separate
CPU-only runner. It bootstraps the Felis compiler workspace and compares its
fixture results with a fixed neco-rs executable. Its fixtures live under
`neco-felis/tests/`, outside the stock audit inventory.

## Owned descriptors

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test owned_descriptors -- --nocapture
cargo test --offline -p neco-rs --lib owned_io -- --nocapture
```

Linux x86-64 requires socket and child-ptrace permission. The public API and CLI
produce identical ELF bytes under both startups. Tests cover failed open without
an owner, descriptor-code owner-return, normal socket acquisition/close and its
one allocated/freed Result shell, normal live0, and ENOMEM at its sole site
(exit 101 with no fatal cleanup promise). An independent tracer observes one
real socket and one close; the error variant actually closes it, then reports
-EIO to verify errno propagation without retry or owner resurrection.
Unused-function negatives reject copy/drop, numeric forgery, stale use, hidden
Rc/LeakBox owners, standard-stream close/socket operations, and PTX targets.
The 18 unused-function rejection cases are separate libtest jobs, each retaining
both startups and separate API/CLI compilations with no rejected output. Libtest's
normal concurrency (or `RUST_TEST_THREADS` / `--test-threads`) schedules them;
there is no nested worker pool or result cache. Each invocation has an atomic
unique temporary directory. To check serial execution as well, append
`--test-threads=1` to the descriptor command above.
Existing file/TCP/HTTP/model fixtures retain short-read/write, EOF, errno and
resource checks. Their helpers explicitly thread descriptors through loop state.
The bounded-file mutation is now rejected statically; a separate post-publication
syscall mutation still proves the independent observer detects a missing close.
The reader ENOMEM scenario skips the new 16-byte open Result shell and targets
the first array allocation, preserving its SIGILL expectation. Run the standard
suite, both stock audits and full CUDA scope for integration regressions.

## CPU early return

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test early_return -- --nocapture
```

The Linux x86-64 tests compare public API/CLI ELF bytes and execute both artifacts
under kernel-start and libc-start. They cover scalar/Unit and aggregate results,
branches, recursion, nested loops, operand control, Type-result metadata, and
Array/String/Rc owner transfer. Negative cases retain unused-function and
unselected-arm checks, unreachable syntax, remaining owners, wrong result types,
IO positions, guards and PTX rejection. The resource fixture needs child ptrace
permission and Python 3 standard library: it requires five allocations/frees,
normal live0, actual Rc initialize/retain/release counts 1/1/2, and injects ENOMEM
at all five sites. Array OOM is SIGILL; owning-shell OOM exits 101, with fatal
residual owners explicitly observed. This adds no fatal-cleanup or Lean proof
guarantee. Run the standard suite and the stock audits below for regressions.

The [conformance index](../docs/language-conformance.md) maps these contracts to
implementation and named tests. Additional early-return cases check that an
earlier call/tuple operand stops later evaluation, selected/skipped boolean RHS
returns, and exact IO prefixes through a tuple with a typed returning field.
Two-owner return/fallthrough branches and zero/two loop continue edges use the
same independent memory tracer: respectively two and one allocations/frees,
with no live mappings after normal exit. Unused-function and literal-false-arm
negatives still reject missing consumption and reuse; no implicit cleanup is
introduced. Unconditional tuple-field returns cover first/middle/last and nested
positions, metadata prefixes, both branch edges, and break/continue in a return
operand. Exact IO prefixes and skipped division traps observe evaluation order.
Two additional owner cases require two allocations/frees and live0, while skipped
suffix/fallthrough allocations remain absent. Negative cases reject remaining
named and temporary prefix owners, reuse, wrong return types and unsequenced IO
in later fields. See the conformance index for the named regression tests.

Source-level CPU numeric boundary checks complement the direct-IR tests:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures signed_numeric:: -- --nocapture
```

These Linux x86-64 checks compile through API and CLI and execute both startups.
They compare 22 full-width value examples (shift-count boundaries, signed
division/remainder, i64 wrap and narrowing-before-u8-division), then require SIGFPE
for eight selected i32/i64 division/remainder cases (zero and MIN/-1), rather
than treating any nonzero exit as a trap. Output markers distinguish entry into
the selected operation from startup failure. This adds no PTX/CUDA guarantee.

## Static trait contracts

From `felis-lang/`, run:

```sh
CARGO_BUILD_JOBS=2 cargo test --offline -p neco-rs --test trait_contracts -- --test-threads=2
cargo test --offline -p neco-rs --test trait_contracts -- --list
```

Six non-ignored Linux x86-64 tests compile through the Rust API and a CLI
subprocess and execute both ELF artifacts under both startup modes. They cover
same-named trait/method/nominal identities through aliases, nested generic
premises, exact implementation signatures and effects, order-independent
coherence with repeated binders, decreasing premises, and package orphan rules.
Negative cases require their specific cause and valid executable repairs.
Fresh failures publish no ELF/PTX; selected rebuild failures preserve prior
successful bytes while returning errors. A valid sibling kernel observes
publication only, without CUDA execution. No ptrace or model data is needed.
See [trait evidence](../docs/the-felis-programming-language/src/reference/trait-contracts.md) for the finite scope and limits.
Cargo and the standard audit runner discover this normal integration target
dynamically; there is no new stock fixture or CUDA selection entry.

## Module, imported type, and effect contracts

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test module_contracts -- --test-threads=2
```

These dedicated Linux x86-64 tests build an origin/facade/consumer dependency
chain through the Rust API and CLI entry, compare ELF bytes, and run both
artifacts under `kernel-start` and `libc-start`. Positive controls and repaired
negative sources require exact exit status and stdout. The group covers nominal
identity, generic and branch types, public/private paths and constructors,
private scope access, public signatures, and aliased IO sequencing. Same-named
pure/IO declarations in distinct modules retain their effects; selected and
unselected calls have different exact output. Unused definitions/imports and
inactive branches still receive checks. Rejections require a specific cause
and no fresh ELF artifact; CPU/PTX cross-target rejection also prevents a valid
sibling kernel from being published. Repaired targets generate PTX without
running CUDA. No model data, GPU, ptrace, or new test runner is required.
See [type/effect contracts](../docs/the-felis-programming-language/src/reference/type-effect-contracts.md) and the
[conformance index](../docs/language-conformance.md) for the finite scope.

## Type and function/constructor argument diagnostics

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test diagnostics
cargo test --offline -p neco-rs-frontend --lib source_context::tests
cargo test --offline -p neco-rs --lib source_kind_arguments_are_checked_in_every_declaration
cargo test --offline -p neco-rs --lib source_unary_rc_kind_arguments_preserve_application_and_ownership
```

The standard CPU diagnostics target includes count, universe/constructor kind,
shadowing and static field evidence rejection/repair cases. It checks original
parameter identity through three packages, retained snapshots, Unicode/tab/CRLF
coordinates, unavailable spans, exact renderer output, CLI stderr/status and
fresh/previous ELF and source-map preservation. Existing kind acceptance and
rejection tests keep ownership and frontend evidence rules covered. The listed
commands require no GPU, model data or ptrace. Declaration kind/constructor
result and closed-alias nominal/handle argument regressions run in this same
ordinary CPU `diagnostics` target (no new ignored selector). They cover explicit
repairs, nested resolution order, original nominal declarations through renamed
three-package facades, nested alias use coordinates, retained source/dependency
snapshots, Unicode/tab/CRLF, bounded display, and CLI artifact preservation.
Function signature nominal/bound constructor applications are included in this
same target, including missing/excess arguments, universe and higher kind
refusals, result annotations, explicit repairs, dependency snapshots and CLI
artifact preservation. For an immutable external compiler copy, set
`NECO_DIAGNOSTICS_COMPILER=/absolute/path/to/neco-rs` when running the built
`diagnostics` test executable; build and list tests before copying, and retain
its source revision and executable hash. The default is Cargo's built compiler.
Constructor call counts, frontend kinds and payload types run in the same CPU
target. Cases cover explicit repairs, count-before-evaluation, unavailable unit
spans, original constructor parameters through three renamed packages,
Unicode/tab/CRLF and retained dependency snapshots, plus CLI status and artifact
preservation. No new ignored tests or stock entries are added.
Builtin signature kind/count, array element and CPU/PTX annotation restrictions,
plus Type/Array application shape/level/length failures, also run in this same
CPU diagnostics target. Cases pair rejections with compiling repairs, preserve
first-cause ordering, check normalized numeric operand sites and unavailable
unit ranges, retain Unicode/tab/CRLF snapshots and original declarations across
three renamed packages, and compare API/CLI errors with fresh/existing ELF and
source-map preservation. PTX signature cases compile unused helpers only and
never execute CUDA. The standalone builtin type parser and snapshot-free alias
reporter are additionally covered by:

```sh
cargo test --offline -p neco-rs-frontend --lib builtin_type_parse_reporting_preserves_results_without_source_snapshots
```

The CPU diagnostics target also covers malformed kind arrows in function
signatures, local bindings, loop state and nominal kinds. The cases check
the first rejected part of nested arrows, universe level bounds, unavailable
spans, exact stderr, the original declaration across re-exports, and
acceptance after repair. The snapshot-free checker case runs under
`source_context::tests`.

The `nominal_members` cases in the same diagnostics target cover struct field
and constructor parameter parsing through construction, projection, and
patterns. They check that unused declarations still compile, existing arity
failures take precedence, and renamed imports point into the original source.
A CLI rejection checks exit status and ELF/source-map publication. The
`an_unused_non_runtime_declaration_does_not_narrow_source_collection` unit test
also inspects the layout diagnostic with no source snapshot.
`nominal_layout_reports_the_constructor_that_owns_the_rejected_payload`
checks that lazy layout and metadata queries identify the correct variant.

No new integration target or ignored selector is introduced; full-suite CPU
selection includes the new non-ignored tests automatically.
The three migrated stock rejection entries are checked against the existing
stock expectation table. Also run:

```sh
cargo test --offline -p neco-rs-frontend --lib constructor_diagnostics_without_snapshot
cargo test --offline -p neco-rs-frontend --lib declaration_kind_and_alias_arguments_without_snapshots
cargo test --offline -p neco-rs --test source_maps
cargo test --offline -p neco-rs --test runtime_fixtures type_aliases
cargo test --offline -p neco-rs --test runtime_fixtures rejects_invalid_
cargo test --offline -p neco-rs-parser --test source_map --test syntax_diagnostics --test type_aliases
```

The separate existing metadata provenance allocation observer test uses ptrace
and needs the documented execution permissions when run. See
[CLI diagnostics](../docs/the-felis-programming-language/src/reference/cli-diagnostics.md).

## Lexical call names

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures lexical_call_names
cargo test --offline -p neco-rs --test runtime_fixtures resolved_builtin_identities
```

These CPU and driver-free PTX checks reject noncallable local call heads in
parameters, lets, tuple/struct/match patterns, guards and loop state, including
unused generic functions and unselected arms. API/CLI diagnostics agree and no
rejected ELF is published under either startup. Positive programs execute
initializer-before-binding, scope restoration and explicit qualified calls;
existing import, trait and builtin identity regressions remain in the standard
suite. No model, GPU or Lean is required.

## Offline model restoration

Run the [PLaMo offline source contract](#plamo-3-translate-08b-offline-source-contract) for synthetic coverage of cache publication, restoration, link reuse and occupied destinations.

## Read-only weight and JSON buffers

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures weight_lookup -- --nocapture
```

The lookup test compares API/CLI ELF bytes under both startup modes. It runs a
valid selection and requires SIGILL when a declared name extends past a Vec’s
logical length despite spare array capacity. Read-only name searches unpack
byte vectors once and reconstruct them on return, checking the original logical
bound at each access.

The validation-buffer regression also runs decoded-key equality (escaped UTF-8,
embedded zero, exact byte comparison), long common prefixes across growth,
duplicate/dtype error priority, empty-range boundaries, overlap and gaps under
both startups and API/CLI binaries. It supplies the public index API's explicit
nonnegative payload length. Private range validation and streaming tables retain
their original logical lengths while their immutable arrays move through loops;
normal success and errors restore the same vector owners. The standard F32/BF16
short-read/EIO/EOF/trailing-byte resource tests remain required.

The header decoder buffer observer (the same `weight_lookup` selection) requires
Linux x86-64, Python 3 standard library and child ptrace permission. Kernel-start
API/CLI ELF bytes agree. Five cases check independent UTF-8 bytes, an unpaired
surrogate and total-string budgets 0/3/5. Each calls both header APIs, requires
both 512-byte buffers freed on normal success or error, and injects ENOMEM at
each buffer allocation. Array OOM must trap with SIGILL; fatal cleanup remains
unpromised. Missing prerequisites or observer output fail the test. Each trace has a
30-second observer deadline. The existing
JSON fixtures still cover depth/count/size limits, malformed input and full
decoded bytes; the public cursor's 512-byte output contract is unchanged.

The JSON source test exercises all three public tree parsers with spare capacity,
valid JSON, malformed UTF-8, truncated JSON and empty input. It checks every
logical byte, original length/capacity and a marker beyond that length after each
successful or failed parse, under both startups and API/CLI binaries. Internally,
tree parsing holds a private flat array owner and its logical length. Public
String input/results, UTF-8 and resource checks, tree construction and error
classification remain unchanged. Existing process-lifetime JSON allocations are
still retained; avoiding temporary String shells does not free those nodes.

## Owner-flow compilation profiling

From `felis-lang/`, build the same optimized test-profile compiler used by the
suite, then run the optional phase diagnostic separately from duration runs:

```sh
cargo build --offline --profile test -p neco-rs
NECO_RS_TEST_TIMINGS=1 target/debug/neco-rs build projects/plamo-3-translate-0.8b/plamo-load-check --output /tmp/plamo-load-profile
cargo test --offline -p neco-rs --lib recursive_mask_equivalence_checks_fields_after_cycle_edges
```

This CPU build needs no model or GPU. The diagnostic's owner-equation interval
is separate from preparation, metadata equations, IR emission and both verifiers;
see [compiler IR](../docs/compiler-ir.md#opt-in-compiler-build-timings).
The recursive-mask regression keeps cyclic equivalent graphs separate from a
later conflicting process-alias field, compares the reflexive fast path with
the coinductive check, and requires the least equivalent candidate even when
the queried numeric ID is another exact entry. Standard tests and the explicit stock
acceptance/execution audits retain API/CLI, both startup modes, recursive owner
and allocation-fault checks. See the [PLaMo setup guide](../projects/plamo-3-translate-0.8b/README.md#prepare-the-model) for checkpoint validation.
Keep phase diagnostics disabled during full-suite duration measurements.

## Source ownership paths

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test ownership_paths
cargo test --offline -p neco-rs-frontend --lib ownership::witness
cargo test --offline -p neco-rs --lib ownership_witness_without_source_snapshot
```

The first test target retains the fourteen original acceptance/rejection cases,
checks the first diagnostic and exact API/CLI equality under kernel-start and
libc-start, and executes the accepted programs. Additional cases assert the
actual branch live/moved states, UTF-8/CRLF/tab byte ranges, closing-brace end,
binding generations, tuple decomposition, parameter and loop-state origins,
constructor arms, Never joins and deterministic truncation. Unit tests compare
structured subject/span/event/frame data and shared histories, including 10000
events and 1000 frames without an analysis cap. Missing source snapshots are
reported explicitly. No GPU, checkpoint, Python package or Lean build is needed.
See [owned values](../docs/the-felis-programming-language/src/reference/owned-values.md#reading-source-ownership-paths) for
how to read the explanation. Standard workspace tests retain existing owner,
type, effect, IR-verifier and runtime-resource checks. Explicit stock audits
compare the complete diagnostic: backslashes, newlines, CR and tabs are escaped
as `\\`, `\n`, `\r` and `\t` in `stock_expectations.tsv`. Run
`cargo test --offline -p neco-rs --lib stock_diagnostic_encoding` to check that
a displayed newline and a literal backslash-n remain distinct. Accepted execution
expectations stay unchanged.

## Source provenance and CPU range sidecars

From `felis-lang/`, run `cargo test --offline -p neco-rs-parser --test source_map`,
`cargo test --offline -p neco-rs --test source_maps` and
`cargo test --offline -p neco-rs --lib source_metadata` (the last selection also
includes existing allocation/fault observers and requires ptrace). They cover
UTF-8/CRLF/tab/EOF, real parser ranges, snapshots after source replacement,
source-free IR and invalid metadata, checked/inline body identity, bounded
supplementary positions, public API/CLI, both startup modes, ELF byte identity,
root-independent labels, independently checked ELF/source SHA-256, JSON reread,
code segment bounds, hash mismatch and publication failure. Unit tests also
check standard SHA-256 vectors and JSON control-character escaping.
The [source provenance guide](../docs/source-provenance.md) documents dump and
sidecar use, schema v1, token granularity and the missing/generated distinction.
These checks do not extend the Lean model or prove native code correctness.

## Standard equality and Nat proofs

From `felis-lang/`, run `cargo test --offline -p neco-rs --test
standard_equality_proofs --test proof_checking`. The standard equality target
checks the separate `std/std_math/examples/equality` consumer package through
API/CLI, symbolic universe parameters, all four public Eq helpers and composed
Nat addition laws. It rejects endpoint/middle/function/family/universe/nominal
identity mismatches and mutated helper/Nat proof bodies. On Linux x86-64 it
also runs a valid CPU build using the actual standard declarations, then
checks that invalid proofs cannot create or overwrite ELF/source-map outputs.
No GPU, model or ptrace is used. The ordinary full-suite runner discovers this
non-ignored Cargo integration target automatically; no CUDA selector applies.
The [standard-library guide](../docs/the-felis-programming-language/src/reference/standard-library.md#equality) documents
imports; direct public Nat runtime imports are covered by the List target below.

## Shared standard List proof and CPU operations

From `felis-lang/`, run `cargo test --offline -p neco-rs --test
verified_standard_list -- --nocapture`. This covers the shared owner-return
length body, generic append/reverse length and owner preservation laws, tuple
projection checks and both CPU startups. Linux x86-64 requires child ptrace for
the independent allocation/Rc observers. The non-ignored target is discovered
by the normal full-suite runner; no CUDA selector or model is needed. Its eleven
tests cover public imports, the general structural involution theorem, two CPU
startups, i32/u8 order checks, explicit/implicit uniform pattern ELF identity,
private modules and conflicting package identities, owner/drop/arity/foreign
constructor negatives, same-spelled foreign functions, body/termination/unused
proof mutations and publication preservation. A public Nat/addition consumer
regresses duplicate standard-package registration.

The owning Rc fixture repeats construction, append, two reversals, owner-return length and
ordered consumption three times. Each round allocates 31 List shells, 4 Nat
nodes and 3 Rc objects; observers require exactly 114 allocations/frees, normal live0, 9 Rc initializes,
zero retains and 9 releases across the run on each startup. Fatal cleanup and
allocator/backend correctness are not proved. Generic executable length remains
rejected when it drops an arbitrary element. See the
[public List contract](../docs/the-felis-programming-language/src/reference/standard-library.md#owning-list-and-checked-reverse).

## Verified mathematical lists

From `felis-lang/`, `cargo run --offline -p neco-rs -- check-proofs
tests/testcases/verified-list` checks five theorems without an entrypoint.
The `proof_checking` integration target checks API/CLI acceptance, general append
and reverse length proofs, and rejection after body/helper/module mutations.
See the [proof guide](../docs/the-felis-programming-language/src/reference/proof-checking.md#verified-list-functions) for the
logical definitions and the runtime/erasure boundary. No GPU, model or Lean is
required.

## Proof and declaration contract boundaries

The [proof/declaration evidence guide](../docs/proof-declaration-contracts.md)
connects the separate `proof_declaration_contracts` integration target to
logical audits, runtime witness erasure, unused theorem/alias declarations and
static Type fields. Run from `felis-lang/`:

```sh
CARGO_BUILD_JOBS=2 cargo test --offline -p neco-rs --test proof_declaration_contracts -- --test-threads=2
cargo test --offline -p neco-rs --test proof_declaration_contracts -- --list
```

All cases are ordinary, non-ignored integration tests selected by the standard
`cargo test --workspace` run. They add no stock sample or stock inventory entry.
The CPU cases use both startup modes and real CLI/API artifacts, with no
ptrace, GPU or model prerequisite. Driver-free PTX publication is checked
separately from execution. See the guide for the finite coverage and limits.

## Explicit Felis proof checking

From `felis-lang/`, run `cargo test --offline -p neco-rs --test proof_checking`
for the public API/CLI checks, including invalid and unsupported proofs,
empty audits, module/package identity, private imports, cycles and unused
invalid theorems. `cargo run --offline -p neco-rs -- check-proofs
tests/testcases/proof-checking` checks the public example without an entrypoint.
The [proof checking guide](../docs/the-felis-programming-language/src/reference/proof-checking.md) specifies the dependent
Pi/forall, beta/let/delta/iota, explicit symbolic universes, single inductive
families and structural recursion subset. Run the actual standard addition proof
audit with `cargo run --offline -p neco-rs -- check-proofs std/std_math`.
The API/CLI target checks both theorems, parameterized List recursion, let aliases,
explicit indexed motives, equality transport into Type and the general Prop
elimination boundary. Mutations of the actual standard definitions/proofs must
fail. Negative cases cover positivity (including transparent helpers), universe
bounds, cyclic kinds, nonuniform parameters, foreign constructors, missing or
invalid branches, nondecreasing/argument-swapping/mutual recursion and effects.
Failures print no checked result and create no persistent proof artifact.

Kernel unit tests cover substitution/alpha equivalence and binder capture,
opaque theorems, noncumulative universes and incomplete-check handling. Run them
with `cargo test --offline -p neco-rs --lib lowering::proofs`.
The existing `book_proof_compilation_requires_semantic_proof_checking` runtime
test rejects an invalid unused theorem through ordinary compilation and the
explicit audit before publishing an ELF. Normal compilation checks theorem
bodies within the supported logical subset; this does not prove native code.
`book_cpu_practices_execute_their_assertions` separately runs the local Nat copy.
No Lean, GPU, allocation observer or model data is required for logical checking;
the normal full workspace suite retains its native/ptrace/socket prerequisites.

## Independent formal verification

The [Lean ownership project](../verification/lean/README.md) has its own explicit
proof build and Rust/Lean fixture comparison. Normal Cargo tests do not invoke
Lean, Lake, or elan. Correspondence tests exercise the real `verify_owned` and
report structural/type rejection separately from ownership rejection; they do
not prove the Rust implementation or CPU/PTX/GPU behavior correct. The separate
`ownership-calls 1` corpus adds direct/mutual recursion, saved caller owners,
call signatures, result transfer and owner-reuse rejection. From `felis-lang/`,
run these after the independent Lean build:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- check-calls \
  verification/lean/fixtures/calls.txt verification/lean/.lake/build/bin/ownership-check
cargo run --offline -p neco-rs --example lean_ownership -- self-test-calls \
  verification/lean/fixtures/calls.txt verification/lean/.lake/build/bin/ownership-check
```

The second command checks mismatch, malformed input, missing output and
failed-process detection. The linked Lean README documents the full format, v1
regression commands and proof boundaries; the finite corpus does not bound
recursive execution.

## Full-suite duration

Run the complete standard suite and CUDA additions from `felis-lang/` with Python 3.11 or newer:

```sh
python3 -B tests/full_test_duration.py --repeat 2 --output-dir /tmp/felis-full-test-results
```

The CUDA scope needs Linux x86-64 and a working CUDA driver and device.
The standard scope also needs the usual native and ptrace test prerequisites.
Use `--scope standard` for GPU-independent tests or `--scope cuda` for just the
GPU additions. Timing measurements are limited to at most two repetitions per condition.
The output directory must be empty; logs and `report.json`
remain outside the source tree.

CUDA audit selection recognizes whole words `requires` or `required` together
with `CUDA` or `GPU` in ignored-test reasons. This includes
`ptx_shared::shared_cuda_multiwarp_blocks_partial_tiles`; ordinary CPU and
compile-only tests stay outside that selection. Source names must match the
compiled ignored inventory, retaining package, target, kind and function identity.

The runner matches source ignore reasons requiring CUDA/GPU against Cargo's
compiled ignored-test inventory. Cargo's `--no-run --message-format=json` supplies
the actual package, target and executable; the runner lists those binaries and
runs selected targets sequentially with complete function names and `--exact`.
The report's `cuda_tests` now contains package/target/kind/executable/names records
with full names grouped by target. The selector excludes the separately invoked audit and compile-only checks. It checks the exact result multiset for every package/target (duplicates, missing
results and unexpected ignored results fail), preserves failures, records each
scope wall time and the median/minimum/maximum, and compares source/test-input
content at the start and after each round. Rust/Cargo versions and selected
environment overrides are recorded. Keep the source, toolchain and normal
machine load fixed while comparing results.

CUDA additions use **four test threads on device 0** by default. They keep
separate processes, contexts, temporary outputs and allocation observers;
this uses additional concurrent host/device memory. Use `--cuda-threads 1`
for serial execution, or explicitly select any positive integer with e.g.
`--cuda-threads 4`. Invalid/nonpositive limits fail before measurement. There is
one binary worker, so the requested thread limit is also the global concurrent
test limit; no automatic retry at a lower limit occurs. Each target records its
command, start/end, wall time, exit status and individual test results, with
separate stdout/stderr logs. A target failure does not suppress later targets.
On interruption the runner kills and reaps its active process group, including
fixture children, on SIGINT or SIGTERM. CUDA completion-output timestamps and
`last_test_tail_seconds` measure the gap between the last two reported results
(the tail with one test left), rather than individual GPU kernel durations.
Increasing concurrency increases memory demand and requires
checking the full inventory in the intended environment. Package parser fixture tests independently parse every
fixture with up to eight workers, bounded by available CPU parallelism.
Fixture output directories are created atomically with unique names.
The harness adds no artifact or successful-result cache.

The Cargo test profile uses optimization level 2 with debug assertions and
Rust overflow checks enabled. This speeds up the compiler and parser executed
inside tests, including CLI fixture builds. It can increase initial Rust build
time; compare warm-cache runs with each other and report fresh builds separately.
The dev/release profiles and the generated Felis programs' contracts are unchanged.
Input fingerprinting reads batches of at most eight files concurrently, hashes
results in canonical path order, and retains the original path/symlink/content
length-prefix format. It reads every input again after each round; it does not
reuse digests or rely on file size or modification times. Lean `.lean` sources,
`lean-toolchain`, Lake manifests and dependency package inputs are included.
Only Lake's generated `.lake/build` trees (including those within dependency
packages) are excluded; `.lake/packages` sources remain inputs. This input
selection is recorded as `boundary_version: 4` and differs from earlier reports.

`input_checks` records the source round checks with `before`, `after`, `status` (`unchanged`, `changed`,
`unavailable`) and an error when a read fails. A failed scope stops later scopes
and rounds, but still runs applicable terminal checks; an inventory failure or
interruption also triggers cleanup. Initial fingerprint/preparation failures save
`measurement_error` and unavailable checks without claiming successful comparison.
`scopes_started` distinguishes attempted scopes from returned result rows.
`inputs_unchanged` is true only when all required comparisons completed unchanged,
false when any comparison observed a change, and null when evidence is incomplete
without a known change. It describes input identity independently of test success:
failed rows retain their exit status and the runner still exits nonzero. Failed
or unavailable checks also prevent successful timing statistics. Input read errors
do not hide the original scope exception or suppress other input checks. Sampler
shutdown and active-child cleanup remain required on failure and interruption.

Measurement has no implicit wall-time budget. Without `--budget-snapshot`,
`budgets` is empty and `within_budget` is null (unevaluated). Optional snapshots
record the policy, epoch, conditions and applied values; condition mismatches fail.
Time findings never change functional-test exit status or act as timeouts.
The evaluator rechecks CUDA results against the independent compiled inventory,
and uses decimal-second sums and medians before applying ceiling rules.
The standard scope now lists all targets and ignored tests after Cargo execution,
then compares every result name, count and ignored identity with that inventory,
including doc tests and empty targets. Listing is outside Cargo execution time and remains inside `runner_wall_seconds`.
It follows execution so it cannot move a standard cold build out of the standard interval.
Compilation during the measured Cargo command stays inside standard time.
Source hashes, complete inventories, prepared input identities, toolchain and load
remain evidence; new source or test additions do not reset the fixed baseline.

The independent [budget evaluator](full_test_budget.py) uses only Python's standard
library on Linux (file locking), and works without private maintenance files:

```sh
# Prefer two separate one-round full reports, at most two runs per condition.
python3 -B tests/full_test_duration.py --scope all --output-dir /tmp/full-first
python3 -B tests/full_test_duration.py --scope all --output-dir /tmp/full-second
python3 -B tests/full_test_budget.py --state /tmp/my-budget.json review \
  --report /tmp/full-first/report.json --report /tmp/full-second/report.json
python3 -B tests/full_test_budget.py --state /tmp/my-budget.json check-due
python3 -B tests/full_test_budget.py --state /tmp/my-budget.json record-task --id unique-task-id
# Use the epoch returned by review:
python3 -B tests/full_test_budget.py --state /tmp/my-budget.json snapshot --epoch EPOCH > /tmp/budget-snapshot.json
# A later scheduled measurement can use --budget-snapshot /tmp/budget-snapshot.json.
```

The policy file fixes the review interval at ten completed tasks or 24 hours.
Each series (standard, CUDA, paired total, complete one-round runner) has its own
review clock/count. A standard-only report updates standard only; unavailable
CUDA/total/whole-run series remain due. Two-round historical reports can supply
scope/paired-total samples, but cannot supply two complete runner wall samples;
the evaluator never divides away preparation overhead. Older reports remain
unchanged: missing exact standard inventory prevents adopting standard/total,
while independently verified CUDA results can still be evaluated. Missing inputs,
failed tests and incomplete reports are errors, separate from timing findings.

For each series, A is the initial median of at most two successful fixed-input
runs (one is provisional; import only its remaining same-input sample to finish
that baseline). A successful report with different fixed inputs while that
baseline is provisional is stored as `incomparable`: it does not complete or
replace the baseline, change A/R/B or its review clock, or count as a timing
pass/overrun. The unfinished baseline remains due; a later same-input sample can
still complete it. This evidence-only outcome does not block implementation.
R is the median of the last five accepted review
representatives. B is `ceil(min(1.20*R+10, 1.30*A+10))`. Compare new values with
the **old** R: strictly exceeding either `min(B, ceil(1.10*R+5))` or
`ceil(1.15*A+10)` is a candidate. Two measurements above the same boundary confirm
an overrun; one high and one low is variation. Candidates/confirmed overruns and
variation do not raise A/R/B or enter the window. Three successive variation
reviews require investigation of the measurement environment. Improvements lower
R/B; small increases cannot move the fixed cumulative boundary. One pending
candidate report may be reused with one new report to finish the latest pending
review. Every series returns to its pre-review state before the two-sample
representative is applied, so an already accepted series is not counted twice.
The preliminary decision remains in history with a superseding reference.
Importing an already evaluated report alone is a no-op. No third retry is authorized.

The JSON output distinguishes provisional/initialized, accepted, candidate,
confirmed, variation, incomparable and unchanged. `draft_required` means an investigation or
improvement proposal is needed; it does not mean that implementation succeeded.
All reports and decisions are embedded in the locked, atomic state transaction,
not just referenced by transient paths. Keep this state in durable storage.
Duplicate IDs with changed contents, corrupt state, future timestamps and concurrent
writers are checked. `--now` injects UTC time for tests. Hardware/toolchain/profile/
boundary/cache changes require `review --migration-reason ...`; old epochs and
unresolved findings remain stored. Source/test changes alone never create epochs.
A new fixed baseline for expanded coverage in the same environment requires a
separate policy change; the daily reviewer cannot reset A. The snapshot's total
budget is independent of the sum of component budgets.

`resource-samples.jsonl` samples
system host memory/load and GPU UUID/driver/utilization/memory every five seconds;
these include unrelated load and do not guarantee instantaneous peaks or GPU
kernel concurrency. Missing telemetry is reported, not fabricated. A failed or incomplete scope is
not a successful timing result. Failure reports retain elapsed runner time and
leave input stability unverified unless the full end checks complete.

For separate detail profiling, enable the optional fixture timers:

```sh
NECO_RS_TEST_CUDA=1 NECO_RS_TEST_TIMINGS=1 cargo test --offline -p neco-rs --test runtime_fixtures compiles_and_runs_cuda -- --ignored --test-threads=2 --nocapture
```

Fixture timers report compilation time. Host `compiler-time` lines separate
parsing, dependency and standard-package collection, declaration processing,
validation, runtime admission, SSA lowering and ELF emission.
Detail instrumentation is disabled by the budget runner. Test the measurement
and timing helpers with:

```sh
python3 -B -m unittest discover -s tests -p 'test_full_test*.py'
```

## Runtime fixtures

`cargo test -p neco-rs --test runtime_fixtures` compiles and runs Linux x86-64
ELF fixtures for values, control flow, arrays, standard-library code, IO, SAT,
and the host ray-tracing path. On other hosts, set `NECO_RS_TEST_QEMU` to a
compatible runner such as `qemu-x86_64`.

The `std-json` runtime fixture covers the legacy parser alongside the strict
Safetensors-header subset, i64 boundaries, UTF-8 and Unicode escapes, malformed
input, duplicate decoded keys, and parser resource limits. The 34 original conditions run in seven smaller ELF binaries so compilation
completes. Four more fixtures check valid limit values and the corresponding
resource errors. Run them with `cargo test -p neco-rs --test runtime_fixtures
compiles_and_runs_std_json -- --test-threads=1`.

CUDA Driver API fixtures are ignored by default because they require a CUDA
device and the runtime Driver `libcuda.so.1`. Building these fixtures needs
no C/CUDA development toolchain. On a CUDA-capable host, run an
ignored fixture with `NECO_RS_TEST_CUDA=1`:

```sh
NECO_RS_TEST_CUDA=1 cargo test -p neco-rs compiles_and_runs_cuda_cu_init_fixture -- --ignored --exact
```

## Dynamic ELF writer

`cargo test --offline -p neco-rs-elf` covers the independent dynamic executable
writer. Its [crate guide](../neco-rs/neco-rs-elf/README.md) describes inputs and
layout. Linux x86-64 fixtures require glibc at `/lib64/ld-linux-x86-64.so.2` and
GNU `readelf`, and call libc directly from generated machine code without a GPU
or external build toolchain. They cover eager import resolution, missing
libraries/symbols, initialized data/BSS and actual GOT RELRO protection. The compiler's normal libc-start path now uses this writer.

`cargo test --offline -p neco-rs-linker` verifies image layout, relocations,
import patching and rejection of invalid inputs.
`cargo test --offline -p neco-rs --lib native_linker` verifies compiler integration: libc initialization and buffered output,
main return and explicit exit, argc/argv (including empty and long arguments),
integer/floating-point register and stack arguments, repeated imports,
callee-saved registers, DSO initialization/finalization and mock CUDA allocation
cleanup. The linker crate tests cover malformed calls, overlapping
code/data/argv, overflow, unreachable GOT branches, empty data and unused argv.
Native execution tests lower a
small source program, pad code beyond the old code/data boundary, and prepend
more than 16 MiB of artifacts. Both startups check ELF page congruence,
nonoverlap and permissions, relocated sentinel output, argc and empty/long
argv, embedded PTX bytes (physical NUL versus logical output), and deterministic
repeated emission. A development C compiler builds only
the test DSO; the image linker and CLI use no external build tools.
`cargo test -p neco-rs --test native_direct` isolates CLI processes with an
unusable PATH and CC, builds hello and every CUDA fixture, exercises both
startup modes through build/run/test, checks explicit SONAMEs and retained
dependencies, and verifies execution-time missing DSO/symbol diagnostics.

## Ownership, IO, and PTX

The `owned_memory` tests cover linear arrays, strings, paths, explicit Rc,
JSON, allocation failures, and normal-path release. The `legacy_json_` tests
exercise consecutive parses with success/error combinations, source release
before and after the next parse, and results retained through Vec growth,
copy, array clone, and container release. Run them with
`cargo test -p neco-rs --lib legacy_json -- --test-threads=1`.
Several tracing checks use
Python 3 and `ptrace` to count actual mmap/munmap calls and inject allocation
failure. `owned_io` tests cover owner returns on syscall success and failure,
EOF, short reads and writes, argv copies, panic, and DeviceView PTX generation.

CUDA tests for owned buffers, all supported element types, transfers, repeated
launches, and driver failures are ignored unless a CUDA driver is available:

```sh
cargo test -p neco-rs owned_io_cuda_ -- --ignored --test-threads=1
NECO_RS_TEST_CUDA=1 cargo test --workspace cuda -- --ignored --test-threads=1
```

The host ray-tracing test lowers the complete project and generates PTX without
requiring a GPU. GPU image checks keep the four-pixel, four-sample golden image;
the sample covers selected pixels. Synthetic Safetensors tests exercise short reads and truncated headers.

The compiler now checks ownership in the normal path. The former unit suites
that asserted reference operations or their intermediate lowering IR were
removed; the migrated source fixtures and owned memory/IO tests exercise the
current contracts.

The `owned_safetensors_index_cases_*` Rust bootstrap fixtures validate the pure
F32 tensor index against in-memory headers and declared payload lengths.

`std-f32-le` checks CPU little-endian F32 decoding against explicit bit patterns,
including signed zero, subnormal, infinity and NaN, and checks invalid offsets
and input owner retention.

## Common IR CPU backend

`cargo test -p neco-rs --test common_ir_cpu -- --test-threads=1` constructs
verified common IR and runs the generated Linux x86-64 ELF directly. It checks
parallel swaps, edge-specific copies, zero/multiple loop iterations, CFG cycles
with two entries, unit calls and empty regions, recursion
and consecutive calls with nested aggregates and empty values, local memory
snapshots, unselected division, numeric width/conversion boundaries and the
existing CPU NaN/zero comparison profile, exact i32/f32 bitcasts through
aggregate calls and local memory (including signaling NaN payloads), subnormal
arithmetic, and selected integer division/remainder traps. Output determinism
and explicit unsupported errors are also covered. Owned memory tests cover
scalar widths and exact f32 array bits, clone independence, resize prefix
preservation, empty/fixed array lengths, handle calls and local storage,
parallel owner transfers, and LeakBox payload lifetime after array release.
Empty slots, invalid prefixes and full-width indices must trap; owner duplication
must be rejected before emission. Explicit Rc tests cover nominal/empty payloads,
owner calls, share/read/release, bit preservation and LeakBox payload lifetime.
On Linux x86-64 the Rc tests use child ptrace to count allocations/frees and
inject mmap failure; run them in an environment permitting ptrace. Set
`NECO_RS_TEST_QEMU` for the other execution tests on other hosts.
Range-copy tests cover complete and shifted ranges, end-position empty ranges,
fixed/variable arrays, i32/i64 bounds, all element widths, exact f32 bits,
LeakBox lifetime, invalid declarations and duplicated owners. Linux ptrace checks
that two input bodies are allocated and freed exactly once, with no allocation
for copying, and injects failure of either input allocation.
Nominal variant tests cover Copy/linear classification, concrete type arguments,
empty and selected variants, owner calls, complete decomposition and wrong-tag
traps. Recursive Rc tests verify independent array reads, child retains and
final ADT/array/Rc cleanup. Linux ptrace measures all nine allocation/free sites
and injects each allocation failure; a fixture-specific single-step harness
counts actual Rc initialization, retain and release writes. Nested Copy ADTs,
NaN bits, empty offsets and LeakBox lifetime are also checked. Negative tests
reject invalid callbacks, escaping/stored payload views and duplicate owners.
These tests exercise the independent backend, not migrated source lowering.

## Checked source and concrete type preparation

`cargo test --offline -p neco-rs-frontend --lib source_types -- --nocapture` checks
source declaration collection without runtime state, qualified nominal and
builtin identity, generic signatures, checked node types and call arguments,
all-arm and loop tree structure, numeric constant bits, constructor patterns,
struct field order, recursive nominal types and transactional rejection.
`cargo test --offline -p neco-rs --lib frontend_integration_tests -- --nocapture`
also prepares trees for the actual standard-library and Safetensors functions
and interns their nominal data/callbacks. A source-resolved payload with manually
built common IR runs in the CPU backend; Linux x86-64 child ptrace measures five
allocations/frees and injects failure at every allocation. Permit ptrace for
this test. These tests do not establish source SSA generation or CPU cutover.

## Match arm loop control

`cargo test -p neco-rs --lib match_loop_control -- --test-threads=1` covers
runtime Copy and owned ADT variants, full and partial escape, statement/value
positions, nested control flow, parallel loop-state swaps, owner moves, and
rejections for invalid control, types, exhaustiveness and ownership. It also
checks selected IO, stateless continue, argument evaluation order, and the PTX
unsupported boundary. The Linux allocation-count check uses `ptrace` to verify
one scrutinee evaluation and release of owned ADT shells and payload storage.

`cargo test -p neco-rs --test runtime_fixtures match_arm_loop_control` runs the
public `match-arm-loop-control` fixture and checks both stdout and exit status.

`std-ascii` checks all 256 byte values against a literal expected table for all
seven public ASCII helpers, including decimal Option results and case-conversion
idempotence. Its check functions compile without an IO effect. Run it with
`cargo test -p neco-rs --test runtime_fixtures compiles_and_runs_std_ascii_fixture`.

`std-json-whitespace` accepts SPACE, HT, LF, and CR and rejects VT and FF
around a JSON value. `neco_sat_dimacs_boundaries` preserves the current DIMACS
SAT/UNSAT contract, contradictory unit clauses in both orders, empty clauses,
zero clauses, and exact/exceeded variable, clause and literal limits, including
permissively skipping VT/FF in clause input.
`neco_sat_small_cnfs_match_independent_enumeration` compares all 512 subsets of
the nine non-tautological clauses over two variables against independent Rust
assignment enumeration, through both the generated DIMACS executable (regular
file input) and generated direct-array solver calls. Every direct call explicitly
frees its five arrays.
`neco_sat_masks::neco_sat_masks_preserve_first_model_all_arrays_and_owners`
compares `solve_reference`, `solve` and opt-in `solve_propagating` with independent signed-CNF
truth enumeration. It checks every returned array slot, inactive assignment
slots, repeated calls on returned owners, exhaustive subsets of the eight
nonempty two-variable clauses, signed/reversed implication chains, root
conflicts, and the fixed input limits. Linux x86-64 ptrace checks allocation and
release balance. This existing non-ignored test stays in the standard runtime
fixture inventory and in the `neco_sat` filter.
`neco_sat_bounded_input_reads_and_faults` checks EOF at 0, short, 9999, 10000
and 10001 bytes, a chunked pipe ending in a contradictory clause, and EIO after
a positive read or during the one-byte limit probe. The Linux x86-64
`projects/neco-sat/trace-input.py` harness forces and observes positive short
reads and checks all mmap/munmap pairs on normal success and error paths;
it requires ptrace permission. Read errors and excess input produce ERROR/exit2
without solving the prefix.

`owned_io_cuda_multi_*` checks typed tuple packs, mixed parameter order,
argument-count/type errors, owner aliasing, and F32/i32 repeated addition with
input retention. `owned_io_cuda_transfer_boundaries` checks negative lengths,
capacity overflow, zero-byte allocation and zero-length transfers on CUDA.
The `std_safetensors_batch` fixtures cover request order, decoded names and shapes,
independent extraction, empty tensors, selection limits, truncation and trailing
bytes. On Linux x86-64 the ptrace fixture also checks split F32 words, injected
read faults, descriptor closure and allocation cleanup.

## Checked source SSA and typed artifacts

`cargo test --offline -p neco-rs --lib source_ssa -- --nocapture` executes the
internal checked-source-to-core pipeline. It covers recursive specialization,
CFG/parallel state/snapshots, nominal and nested patterns, memory/IO, actual
String/JSON source, StaticBytes/PTX artifacts, argv/panic and both startup modes.
Ptrace measures allocations/frees and injects all four allocation failures.
The mock CUDA Driver DSO needs a development C compiler only for that test;
Felis ELF emission itself uses no external build tools. Its ABI checks cover
private output cells, stack alignment, launch arguments and all four element
widths, including host buffers cleared before readback.

The real GPU test is separate:

```sh
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --lib source_ssa_cuda_typed_launch_runs_on_gpu -- --ignored --nocapture
```

Normal CLI/runtime fixture compilation now uses this checked-source common IR
pipeline. `native_direct` additionally checks public compile/CLI run/test nested
patterns and recursive global Array/Rc capture results in both startup modes,
and API/build/run/test PTX publication without a physical NUL. The stock audit
uses the normal driver boundary, including artifact publication.

The internal package tests also cover ordered unused import effects, dynamic
Copy capture/shadowing, scalar and pure/IO call evaluation phases, frontend
Type results/imports, metadata struct fields/arguments/results/nesting/patterns,
lazy struct scalar projection, bare kind structs, manifest SONAMEs and
entry/control/IO-recursion/value-loop rejections. IO statement calls also test
ignored exit/recursive/loop tails with explicit expected results. Ptrace checks two initializer allocations/frees and both failures.
The type tests distinguish deep finite tuples/nominal arguments and constant
resets from growing recursive substitutions.

Stock audits use the normal driver and explicit checked-in expectations:

```sh
cargo test --offline -p neco-rs --lib source_package_acceptance_audit -- --ignored --nocapture
NECO_RS_AUDIT_TIMEOUT_SECONDS=120 cargo test --offline -p neco-rs --lib source_package_execution_audit -- --ignored --nocapture
```

`stock_expectations.tsv` identifies every selected entry: 215 accepted and 87
rejected (302 result rows). A source selected as both a binary and a test
contributes a row for each selection; preserve this multiset rather than
deduplicating by path. Accepted entries have an exit/signal and exact stdout/stderr bytes
encoded in hex; rejected entries have the diagnostic text. The exhaustive
`std-unicode` entry uses the explicit `ucd:16.0.0-LN,14.0.0-L,15.0.0-N`
stdout marker only after independently parsing the official UnicodeData records
and comparing all 4,456,448 output bytes. Its stdout bound is exactly that length;
all other entries and every stderr retain the two-MB bound. The execution audit
uses no arguments, stdin EOF and temporary cwd directories. It also executes
the checked-in CUDA examples, so it requires a working CUDA driver/device and
permission to access that device; a sandbox without CUDA access is insufficient.
The acceptance-only audit does not need device access. Compilation or
execution drift fails an entry's expectation; timeouts and output bounds fail
rather than passing as unverified. The parser-rejected removed-reference fixture
is checked separately. New entries or intentional behavior changes require
reviewing individual expectations. When adding an entry, check the selected
entry multiset against `stock_expectations.tsv`, review the inventory-count
assertion in `stock_tests.rs`, and update the accepted/rejected and total counts
here together. These defaults do not replace file/FIFO/argv
or fault tests. The audit does not regenerate its own expectations.

The four-second default per-process deadline and the output bounds above are
test controls. `NECO_RS_AUDIT_TIMEOUT_SECONDS=120` accommodates the large JSON cases
without changing compiler or source limits.

Audit failures identify timeout, stdout bound, stderr bound, spawn, configuration,
or IO errors and report elapsed time, observed byte counts, configured limits,
and child status when available. `elapsed` includes artifact preparation and
cleanup; `child_elapsed` measures only the interval after a successful spawn up
to the stop decision. On timeout or an output-bound decision, a best-effort,
128-byte-limited `/proc/<pid>/schedstat` snapshot is taken before kill/reap. The
`scheduler_cpu_time`, `scheduler_runqueue_wait`, and `scheduler_timeslices`
fields describe that direct child at the snapshot, not a cause classification.
Missing or inaccessible scheduler data remains absent without changing the
original failure. Zero runqueue wait can also mean scheduler statistics are
disabled. Spawn/configuration failures have no child timer or scheduler sample.
Nonzero exits and signals remain ordinary
results checked against each fixture's explicit expectation. Output bounds are
polled during execution and checked again after process-group termination;
the helper reaps the direct child and removes its isolated capture directory.
The limits are detection thresholds, so files can briefly exceed them between
polls. PID plus a fresh nonce and atomic directory creation isolate concurrent
invocations even across PID namespaces sharing a temporary directory.

The focused helper controls use short explicit deadlines without changing the
default oracle deadline. They include a deliberately stopped, silent child to
check timeout diagnostics and finite kill/reap without creating CPU load. That
control does not explain a timeout in another execution. The exhaustive Unicode
sample computes all scalars before its single write, so zero output alone does
not imply that a child did no computation. Run the helper controls and the
complete Unicode negative controls
from this directory's parent:

```sh
cargo test --offline -p neco-rs --lib source_audit_outcomes -- --nocapture
cargo test --offline -p neco-rs --lib stock_unicode_oracle_detects_corrupt_and_incomplete_output -- --nocapture
```

The Unicode test still requires every official-source output byte and rejects
corruption, truncation and trailing output. A timeout at the default deadline
remains a failure; reruns with an explicitly larger deadline provide separate
evidence and do not erase the original result.

The source generator's scoped host worker reserves 64 MiB of stack for body
expansion; this reservation is unrelated to generated-process stack or runtime
allocation tracing.

The explicit Safetensors matrix uses the normal driver and the existing syscall
tracer for normal/truncated/trailing payloads, short reads and payload/EOF EIO:

```sh
cargo test --offline -p neco-rs --lib source_safetensors_batch_input_and_fault_contracts -- --ignored --nocapture
```

It checks the expected exits, closed descriptors and retained small JSON LeakBox
allocation histograms across faults, rather than inferring cleanup from an exit
code. General file/FIFO/argument and lifetime coverage remains limited; these are
follow-up checks on the normal checked-source pipeline.

The global descriptor test compares capture, repeated same-body alias/free, dynamic
shadowing, unused process-lifetime globals and owner-return rebinds:

```sh
cargo test --offline -p neco-rs --lib source_global_owner_alias_snapshots_and_repeated_unmaps_are_measured -- --nocapture
```

Its child-only `NECO_RS_OBSERVE_GLOBAL_ALIASES=1` tracer setting counts a repeated
unmap only for an already tracked address and size; ordinary ownership tests
still reject repeated frees. Seven array cases check explicit exits,
allocations, frees, live bodies and repeated unmaps. Unit process-boundary tests
also cover both startup modes and keep ordinary declaration bodies returning.

`cargo test --offline -p neco-rs --lib source_global_array -- --nocapture` checks
ordinary and recursive descriptor argument ABIs, selected/unselected captures,
metadata fields/captures, ignored IO tails, alias/fresh-owner joins and resize
loops. Ptrace compares clone independence, resize prefix and every allocation
failure in these small programs. The independently allocated clone stays Linear.
`source_global_byte_io` compares errors, EOF, zero writes and actual output in
both startup modes; the array tracing matrix also measures byte IO cleanup.

`source_recursive_global_array_captures_have_correct_abi` asserts exit 1 for
recursive descriptor arguments and captures. The legacy capture crash is not an
expected result. `source_process_graph_results_are_explicit` checks six mixed
payload and recursive-return cases without an old backend oracle.


`cargo test --offline -p neco-rs --lib source_process_ -- --nocapture` checks
Rc/ADT captures in both startup modes, mixed tuple/struct fields and joins,
ordinary-owner loops receiving descriptors, recursive owner return ABIs and
independent clone results. Ptrace measures actual Rc counts and shell cleanup:
the nested callback case has six allocations/frees, three initializations,
five retains and eight releases. Every allocation site is tested with ENOMEM;
heap shells exit 101 while arrays retain SIGILL. Fatal-exit retained mappings
are recorded separately from successful cleanup.

Ignored IO tails are checked with ordinary array and metadata-struct arguments.
The expected caller allocation remains live until exit. Newly owning Rc parents
with descriptor children and recursive Array/Rc captures use explicit runtime
expectations. These process-lifetime cases are not general leak repairs.


`cargo test --offline -p neco-rs --lib source_owned_parent -- --nocapture`
checks newly owning Rc/ADT payloads, mixed descriptor/fresh Rc fields, global
parents, joins, loops and recursive owner arguments in both startup modes. The
ptrace cases compare actual allocations, frees and Rc writes, including every
ENOMEM site: the ADT reads have five allocations/frees, three initializations,
two retains and five releases. Ordinary mutable-array Rc payloads remain subject
to the existing source checker restrictions.

`source_recursive_parent_graphs_keep_finite_signatures_and_cleanup` and
`source_recursive_parent_mask_unions_are_finite_and_exact` compare finite cyclic
result graphs and different descriptor positions in both startup modes.
`recursive_owning_payload_callbacks_preserve_nested_descriptor_masks` executes
an independent cyclic callback graph: six allocations/frees, three
initializations, two retains, five releases and six ENOMEM sites. These small
fixtures identify callback Rc bodies by their 32-byte size and initialized
descriptor tails, excluding same-sized ADT shells. The PathBuf open test also
checks a fresh Linear shell with a
global byte-descriptor child and verifies the returned owner graph.

The explicitly ignored `source_recursive_parent_payload_graph_probe` isolates
compilation in a child with a 20-second investigation deadline; set
`NECO_RS_RECURSIVE_PARENT_GRAPH_CASE=union` for the distinct-mask example. That
deadline is unrelated to compiler source/type limits. The ordinary recursive
tests assert actual execution results without using it as a success criterion.

`source_numeric_comparisons_accept_checked_pure_operands` and
`source_numeric_arguments_accept_pure_calls_in_all_widths` check descriptor-code,
source function arguments and all four widths. The normal
`source_numeric_operands_keep_results_across_evaluation_positions` asserts exit
37 across 36 binding/condition/argument/struct/tuple/bool-wrapper cases.
`source_stored_nested_owner_patterns_return_and_release_fields` checks fresh and
global Linear ADT nested patterns with real field ownership and retains a
checker-rejected unresolved-generic control. `native_direct` checks accepted
numeric/Linear pattern forms through public compile and CLI entries in both
startup modes. Nested stdio arguments and executable IO recursion keep their
separate restrictions. Bare/grouped checked function results and statements now
execute through the same declaration path; scalar-builtin/local `<-` roots
retain their existing restrictions.

`source_metadata_binding_matches_keep_frontend_values_and_effects` checks Type
and struct binding matches, grouped metadata and unused trapping scalar
scrutinees. Type results have only an effect-completion Unit ABI; metadata is
never a runtime operand. `source_metadata_match_demand_omits_unselected_specializations`
checks that later arms remain source checked without demanding their growing
specializations. The normal `source_metadata_value_graph_acceptance_is_explicit`
test asserts sixteen accepted executions, including the finite recursive-result
and unary Rc higher-kind cases. `source_frontend_metadata_tuples_and_control_preserve_positions`
covers erased tuple positions, parameters/results, same-Type control and statically
unselected calls. `source_metadata_adt_values_keep_checked_identity_and_field_handles`
covers construction, nested patterns, same-variant runtime joins and non-recursive
calls. The public API and CLI build/run/test cases run in both startup modes.

`source_known_constructor_demand_preserves_selected_pattern_identity` checks
seven selections in both startup modes, including non-first/nested arms, snapshots
and same-tag joins. All-arm type/effect/ownership failures and unknown runtime
dispatch remain negative. `source_recursive_copy_metadata_results_use_finite_return_provenance`
checks six finite self/mutual/generic/snapshot returns; differing origins and
unsafe deferred fields remain explicit negatives. The recursive metadata effect
fixture measures one allocation/free and first-site ENOMEM.
`source_unary_rc_kind_arguments_preserve_application_and_ownership` checks six
Rc constructor/alias/forwarding/application/recursion cases in both startup modes.
Kind/domain/arity/shadow and generic owner loss/duplication are checked even in
uncalled declarations. The recursive Rc ABI fixture measures one allocation/free,
one initialization/release, zero retains and first-site Exit(101)/live0.

`source_copy_metadata_provenance_supplies_concrete_type_arguments` checks Copy
field projections, Type shadow/destructuring, non-recursive struct results,
function and Rc/Array type arguments, including an unused scalar trap.
The negative provenance/demand cases keep all-arm type/effect/ownership checks,
reject unknown or runtime-varying kinds, Linear projections, inline receivers,
different dynamic ADT variants and invalid field kinds. Bool-named imports are
classified conservatively. These cases do not prove general dependent or
higher-kind specialization.

`source_metadata_aggregates_return_owners_and_preserve_effect_faults` runs five
owner cases in both startup modes. Kernel-start ptrace checks normal release and
every allocation failure: tuple/struct/known ADT use two allocations, while an
ADT runtime join adds a third heap shell. Its third-site failure exits 101 and
retains the ordinary child until process termination; array failures trap.
The Type-argument provenance effect test measures one allocation/free, no live
owner and no repeated metadata effect, plus first-site ENOMEM. Dynamic-loader
mappings are outside this kernel-start tracing harness.
Grouped global argument/capture tests and ptrace observations check one
initialization and the existing repeated-unmap semantics.
`source_bool_binding_shadows_keep_lexical_values` checks local, parameter,
pattern and grouped bool shadows. Bool-named imports have root, callee, ordered,
pre-initializer, local-shadow and recursive capture expected results.

`source_global_host_descriptor_cuda_contract_observation` asserts checked
source accepts the transfer; this individual probe is compile-only. The mock
Driver test additionally executes global host aliases at all four element widths
and checks identical host pointers, Linear device cleanup, short/zero transfers,
Driver failures and bounds traps. The global i32 input/failure matrix executes
the normal driver using the manifest's libc-start mode and an overridden SONAME.
Normal cases report allocation/free/finalizer output; fatal bounds traps bypass
cleanup and retain mappings until process termination. The real GPU typed-launch
test executes both ordinary and global hosts with `NECO_RS_TEST_CUDA=1`.
CUDA and ptrace operations require their corresponding execution permission.

`cargo test --offline -p neco-rs --test native_direct cuda_owner_graphs -- --nocapture`
runs the CUDA owner-graph correspondence tests from `felis-lang/`. They need Linux
x86-64, glibc and `cc` to build a test-only mock Driver DSO, but no CUDA device.
Generated Felis ELF compilation still runs with unusable PATH/CC in the CLI.
Ten graph cases cover tuples, structs, ADT decomposition, direct recursion,
captured global hosts, local shadowing, both runtime join arms, loop state and
a CPU Rc sibling.
Public API and CLI builds each execute normal, allocation-failure and
transfer-failure cases. Exact output `CAFX` observes context creation, allocation,
device free and context destruction; `CX` proves an empty failed-allocation
owner makes no Driver free call. The mock checks identical host/device pointers
and forbids destroying a context with a live device. This observes explicit
source cleanup, not automatic lifetime enforcement. Rejection tests cover
transitive device-in-Rc payloads (including unused signatures), double/missing
device consumption, pure global IO initialization, and kernel-start native imports.

The existing `source_ssa_cuda_typed_launch_runs_on_gpu` test also runs a
recursive struct carrying both host and device fields, for ordinary and global
hosts, in addition to its original direct cases. Run it explicitly with
`NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --lib source_ssa_cuda_typed_launch_runs_on_gpu -- --ignored --nocapture`.
The source passes both IR verifiers and executes a real typed launch with exit37.
An ignored result without that explicit execution is not a GPU verification.

`source_runtime_file_stdin_and_argv_inputs_have_explicit_outputs -- --ignored --nocapture`
checks stdin echo, file open/read/close, file creation/write and owned argv
with explicit expected bytes in both startup modes. Missing file/arguments,
empty files, short data and capacity/over-capacity inputs are distinct cases;
stdout, stderr, exit status and created-file bytes are compared. This explicit
matrix supplements the stock EOF/no-argument audit; it does not cover all
file/FIFO/syscall inputs.

`source_safetensors_fifo_inputs_have_explicit_outputs -- --ignored --nocapture`
adds actual one-byte FIFO delivery for the existing short-read fixture, with
explicit exit/output expectations in both startup modes. Its ten-second child IO deadline
is a test control and does not restrict compiler source or type graphs.

`source_copy_nested_patterns_select_matching_arm` is a normal semantic test:
stored/inline nested-only patterns and shallow two-stage patterns exit 37;
a matching nested constructor selects its arm and exits 1 before the fallback.
`native_direct` checks the same results through public API and CLI entries. The
old fallback result is an intentional correction, not a parity requirement.

`common_ir_artifacts` replaces the direct legacy WriteStatic and dynamic-array
allocation tests. It executes only the logical static bytes, rejects missing
artifact data, traces one allocation/free on success, and injects ENOMEM to
verify the typed array's SIGILL contract with no live mappings. The owning-shell
failure policy remains distinct. Their source-unreachable legacy Operation rows
are removed along with unused legacy IO/CUDA rows and PathBuf slot helpers.

All source semantic tests now use checked lowering and verified common IR;
legacy CPU representations and the comparison backend are removed.
`owned_rc_corrupt_refcounts_trap_before_share` changes the fixture's actual
initialized count through ptrace and checks SIGILL for MAX, zero and negative
counts, without changing the IR. LeakBox copy tests count actual mappings.
The obsolete raw-slot and byte-offset assertions have been replaced by typed
call/recursive ABI execution, array bounds/failure and owner cleanup tests.
Unreachable checked values after an exiting match or within a terminating arm
are omitted at runtime; type errors in those values remain rejected.

CUDA shim tests verify failed DeviceGet returns -1 and failed context/module/
function outputs return zero even when a mock Driver writes those cells.
Failed allocation produces an empty device owner; freeing it makes no Driver
call. Successful and failing real Driver cases retain their explicit tests.

The metadata graph tests cover finite recursive whole Copy tuple/struct/ADT and
Rc returns, multiple origins, callee-result constructor demand, variant-specific
runtime joins, finite Copy/Linear/Rc loop metadata invariants, Rc storage/share/read/capture
and exact constructor kinds. The [contextual metadata fixtures](testcases/contextual-metadata/README.md)
and [recursive evidence fixtures](testcases/recursive-evidence/README.md) map
these sources to public API/CLI checks with both startup modes, normal resource
counts and allocation-failure checks, and explicit negative cases. All source arms retain type/effect/ownership
checks.
The Rc count tracer accepts optional comma-separated mapping sizes (32 bytes
by default; 40 for the tagged Copy payload, or `32,40` for mixed layouts) and checks both descriptor code pointers
against the executable's load ranges. This excludes same-sized array/ADT
mappings. It remains fixture-specific instrumentation for callback Rc bodies;
Copy-only intrinsic bodies have zero descriptors. Heap-shell ENOMEM and
process-lifetime globals retain their
existing fatal-exit contracts. Proved Copy loop results and regular recursive
Rc/ADT reconstruction preserve Type evidence; signatures may use an earlier
Copy parameter's Type field, and local field annotations use initialized Copy
binding evidence. The [writer/universe fixtures](testcases/canonical-evidence/README.md)
add no-write shared-storage loops, uniform recursive array writers, pure
Type-result projection annotations and exact nonzero universe declarations/calls.
Conflicting or unknown writers remain absorbing. Proved fresh storage roots can
be distinguished when invalidating metadata. Mixed fresh/process recursive Rc
roots carry exact runtime case/release descriptors; direct/mutual calls, loop
backedges, nested breaks, read/clone and both base/fresh results have resource
checks. Pure Type-result projections retain their parameter index across multiple
arguments. General writer/callback cycles and arbitrary dependent equality
remain unsupported.
The Type/Kind control fixtures additionally cover erased-result arguments with
break/continue/exit, blocks, Unit statement blocks, two breaking branches,
conditions, fields and normally completing helper effects. The resource matrix
has 39 cases, including all nine new owner cases with both startups, actual RC
counts, live0 and every ENOMEM site. The standalone exiting-argument case has no
allocation. The mixed partial-normal metadata/owner case remains an explicit
unsupported probe in the linked fixture README.
Checker evidence and runtime owner/callback graphs remain separate analyses;
this is not a completed single canonical graph or a broader cleanup guarantee.
See the [compiler guide](../docs/compiler-ir.md) for the detailed boundaries.

`string-search` verifies the public IO-free String comparison/search APIs with
44 cases: empty and differing strings, prefix/suffix boundaries, first and
overlapping matches, invalid and extreme starts, NUL/non-UTF-8 bytes, and unused
capacity. It matches public Option constructors, compares legacy mark results,
checks returned contents, and frees all owners. `string-search-reuse` rejects
passing one linear String as both inputs. Runtime registration is in
`runtime_fixtures.rs`.

The `integer-text` CPU fixture imports both public decimal APIs and checks 117
cases, including signed i32 limits, error precedence, binary bytes, selected
ranges, round trips, exact/insufficient capacity and unchanged sentinels.
`integer-text-parse-reuse` and `integer-text-write-reuse` reject reuse of consumed
input owners. The regular Rust runtime fixture tests compile and execute these
through the bootstrap compiler.

The `binary-integers` runtime fixture checks 164 cases through public imports:
explicit LE/BE byte sequences, u32 limits, round trips, unaligned offsets,
logical length versus capacity, offset/capacity/value error precedence, and
whole-buffer preservation. Its helpers are pure; only the entrypoint exits
through IO. Two negative fixtures check reuse of consumed read/write owners.

The CPU Rc array fixtures cover sparse fixed/runtime arrays, independent slot
cloning with shared payloads, replacement, shrink/growth/re-expansion, zero
length, Vec growth and shared copy, tuple/struct/ADT and call/branch/loop moves,
and explicit sharing from global Rc/array descriptors. Seventeen rejection
packages include legacy get/clone/copy, scalar sharing, generic duplication and
discard (including unused declarations), type mismatch, mutable Rc payloads,
move reuse, raw global alias storage, and host Rc GPU transfer.
The historically named `rc-array-reject-parent-alias-layout` is now a positive
fixture: an owning parent with an aliased child retains its concrete callbacks.
Twelve trap packages
cover empty/re-expanded slots, negative/wide indexes and lengths, fake Vec
prefixes, logical bounds, insufficient capacity, and capacity doubling overflow.
The overflow fixture maps 1 GiB of zero scalar u8 virtual capacity without
accessing it, then verifies that doubling traps before a wrapped allocation.

`rc_array_counts_and_cleanup_are_measured` observes three Rc initializations,
five retains and eight releases, with seven mappings allocated/freed. Resizes
and moves add no retain. The larger integration fixture frees all 67 mappings,
including recursive Rc children and transient ADT shells. Single-step count
classification uses 32-byte bodies with initialized callback descriptor tails.
`rc_array_corrupt_counts_trap_before_sharing` uses the existing ptrace corruption
harness in `with-array` mode, checking shared get/clone at MAX, zero and negative
counts. The count fixture also injects ENOMEM at all seven mapping sites:
Rc shell failures exit 101 and array failures signal SIGILL. Fatal cleanup is
not promised; normal termination leaves no live owners.
All generated ELF/PTX artifacts use the normal build path and remain untracked.

`rc_array_owner_graphs::rc_array_actual_graphs_survive_api_cli_startups_and_all_heap_faults`
builds three public owner-graph fixtures through both API and CLI in kernel-start
and libc-start modes, checks identical artifacts, and executes both outputs.
The count fixture observes three Rc initializations, five retains, eight releases
and five allocations/frees. The nominal/recursive/capture/control-flow fixture
observes 52 allocations/frees across mixed tuple/struct/ADT payloads; the metadata
storage fixture observes six. All
normal exits leave zero source mappings. Every allocation site is injected with
ENOMEM in both modes, using the live count measured immediately before that
site; Rc/shell failures exit 101 and array failures signal SIGILL. The optional
`trace.py --program-only` mode accounts for syscalls in the generated executable
and leaves loader mappings and their allocation sites untouched. Its
`--allocation-sites` output records each source allocation's pre-call live count.
The Linux GETREGS structure in the Rc count tracer includes all 27 qwords.

`source_rc_array_parent_alias_probe_runs_in_both_startups` checks the original
minimal parent probe with both local and global arrays. Metadata Type fields
remain frontend-only: `source_rc_array_storage_does_not_invent_frontend_type_evidence`
executes storage/share/release and retains the explicit unsupported-read diagnostic
when the array no longer provides the payload's static evidence. Generic read
still follows the existing Copy-payload restriction; immutable linear payloads
use their type-specific read API.

`rc_descriptors_reject_transitive_external_callback_effects` rejects otherwise
type-correct clone/drop and array element callbacks that reach external IO
through a helper, in both verifier entry points. Heap effects remain permitted.

### Trait declarations and implementations

`trait-declarations` covers public/private contracts, re-exports, declaration-site
signature types, methods sharing ordinary function names, and lexical shadowing.
Eight `trait-reject-*` fixtures check duplicate declarations/methods, unknown or
invalid types/kinds, contracts used as types, missing implementations at method
calls, and private imports. Parser tests accept implementations and suffix
constraints and reject bodies inside contracts and misplaced constraints.

`cargo test --offline -p neco-rs-frontend --lib traits::tests` checks scoped identities,
module visibility, custom entrypoint module paths, external package exports,
and unused declarations and bodies. The compiler’s `frontend_integration_tests`
also checks linear ownership after declaring `Copy`. `cargo test --offline -p neco-rs --test runtime_fixtures traits::` uses
public API/CLI compilation and both native startups: exit 37, empty stdout/stderr,
identical API/CLI ELF bytes, and identical ELF/PTX bytes after removing only the
contracts and their imports. The standard trait tests need no CUDA device; the
separate ignored CUDA test below requires one.

Trait implementations are covered by `trait-implementations` (concrete nominal
and scalar selection, same-named methods/functions, re-export, constraint
propagation, recursion, method-local type binders, IO and metadata results),
eight `trait-impl-reject-*` packages, and `trait-ptx-launch`. The focused
`lowering::traits` tests also check package locality, cross-package coherence,
private contracts and unused implementations. `runtime_fixtures::traits` runs
both startup modes through public API/CLI and compares ELF/PTX artifacts. The
CUDA method test is part of the complete CUDA inventory selected by
`full_test_duration.py`; enable `NECO_RS_TEST_CUDA=1` when running it directly.

```sh
cargo test --offline -p neco-rs --lib lowering::traits
cargo test --offline -p neco-rs --test runtime_fixtures traits::
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --test runtime_fixtures \
    traits::static_trait_methods_launch_on_cuda -- --ignored --exact
```


The `i64_bits::` runtime tests exercise the public i64 XOR and shift imports.
They use 91 independently calculated 64-bit reference vectors: seven values
(including MIN/MAX and differing upper/lower words), with counts 0, 1, 31, 32,
33, 63, 64, 65, 127, 128, -1, MIN and MAX. CPU tests run both startup modes
through the API and CLI, checking literal calls and stdin-fed runtime operands.
The standard PTX test checks b64/u64 instructions and masked u32 counts. The
ignored `i64_bit_vectors_cpu_cuda_agree` test runs those same inputs on CUDA and
compares every 64-bit result with the reference and CPU operations, using both
runtime-input and literal-input kernels; invoke it
with `NECO_RS_TEST_CUDA=1`. Stock execution uses EOF and does not replace these
input-driven tests.

## Xorshift state transitions

`runtime_fixtures/xorshift.rs` generates independent unsigned reference vectors
for Marsaglia's fixed 32/64/96/128-bit transitions. Twelve seeds per generator
and four consecutive transitions cover zero, one, sign bits, all ones, mixed
words and individual nonzero words. The CPU fixture compares all state words,
repeated inputs and field-based save/restore under both native startup modes.
The CUDA fixture writes all next-state words and compares them with both the
reference and CPU functions. Ordinary tests check PTX generation; actual GPU
execution requires `NECO_RS_TEST_CUDA=1` and the ignored CUDA test.

The ray-tracer migration test rebuilds both actual project sources with the
former local PTX function and compares every generated kernel byte for byte.
The stock EOF entries only check compilation and clean empty-input exit;
the numerical comparison is performed by the runtime vector tests.

### Base64 conversion fixtures

`base64` uses public imports and pure helpers to test 768 table cases and 24
independent i32 length boundaries. `vectors.tsv` stores explicit expected bytes:
RFC 4648 section 10, both alphabets and padding modes, all 256 u8 values,
noncanonical trailing bits, malformed bytes/padding, offset and capacity
priority, exact and short capacity, empty output at the end, input logical
length versus capacity, and exterior/failure sentinels. Expected vectors were
computed independently with Python's standard `base64` module and the RFC
fixed values; correctness does not depend on encode/decode round trips.
Run `python3 -B tests/testcases/base64/generate-fixture.py` to regenerate its
embedded decimal-header/hex table from the reviewed TSV. Shared runtime loops
keep the generated executable within the CPU backend's address limit.

Five `base64-*-reuse` fixtures reject reusing the consumed String/destination.
`base64-cleanup` measures real mmap/munmap balance and live0 on success,
malformed input, insufficient capacity and invalid offset. On Linux x86-64,
the existing `owned-memory/trace.py` also injects ENOMEM into observed aggregate
shell allocations: both observed Vec/String shell failures terminate with
exit101, without claiming fatal cleanup. Tracing requires permission for child ptrace.

```sh
cargo test --offline -p neco-rs --test runtime_fixtures base64_ -- --nocapture
```

Clone/Copy fixtures cover structural generic constraints, owner-pair Clone,
all four scalar Vec/array instances, explicit Rc retaining, immutable LeakBox
handle copies, independent byte storage, unused declarations/branches and PTX
admission. `cargo test --offline -p neco-rs --test runtime_fixtures traits::`
checks both native startups and API/CLI output equality. The allocation observer
checks 38 allocations/frees and injects ENOMEM into Vec, String and array clones;
fatal failures retain the existing trap contract without cleanup guarantees.

## Book practices

The [book](../docs/the-felis-programming-language/src/SUMMARY.md) uses the
`book-*` fixtures as canonical complete sources. `runtime_fixtures::book`
checks CPU results, file EOF/errors/short/zero IO and cleanup, public-path
rejections, and PTX generation. Its ignored CUDA test additionally launches the
three-buffer integer kernel and checks readback. The parser test
`book_mathematical_sources_parse_without_claiming_proof_checking` reads the
actual Eq/Nat/theorem files; runtime proof-boundary checks explicitly do not
claim semantic theorem validation.

```sh
python3 -B tests/check_book.py
cargo test --offline -p neco-rs --test runtime_fixtures book::
cargo test --offline -p neco-rs-parser --test parse_root book_mathematical_sources_parse_without_claiming_proof_checking
cargo test --offline -p neco-rs --test runtime_fixtures book::book_cuda_addition_matches_cpu_values -- --ignored --exact
```

The link/excerpt check needs only Python. `mdbook build docs/the-felis-programming-language`
is optional when mdBook is installed and is not a bootstrap dependency.


## Common IR PTX lowering

`common_ptx_cfg_matches_cpu_execution_before_and_after_helper_expansion`
executes the verified scalar CFG through the independent x86 backend before and
after PTX helper expansion. It checks simultaneous loop exchanges, nested loops,
short circuiting and tuple/struct results. Additional tests reject call cycles
and forged PTX intrinsic effects/signatures, all-i64 count conversion without
a logical i32 type, separation of host global initialization/captures, and
declaration-wide rejection of unsupported PTX match/generic helpers, metadata
aggregate/results, host array/StaticBytes types, unsupported numeric operations
and calls into CPU helpers. The
ignored `clone_copy_ptx_value_wrapper_executes_on_cuda` executes the canonical
standard Clone kernel and checks its value-copy result. The normal PTX generation tests
include both ray-tracing projects, all supported device element types, helpers,
and declaration-wide rejection. The backend accepts only verified common IR.

With CUDA execution permission, run the dedicated readback and existing fixtures:

```sh
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --lib common_ptx -- --include-ignored
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --lib owned_io_cuda_ -- --ignored --test-threads=1
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --lib next_week_ -- --ignored --test-threads=1
```

The dedicated kernel checks four per-thread results after selected branches,
short circuiting, state exchange, nested loops, multiple scalar helper calls,
aggregates and device loads/stores. Existing Next Week probes retain fixed
seeds and limited images, including intersection/material behavior. PTX text
checks alone do not establish execution semantics. No CUDA SDK, external IR
parser, PTX assembler or new Rust dependency is introduced.

Unsigned integer regressions live in
[`runtime_fixtures/unsigned.rs`](../neco-rs/neco-rs/tests/runtime_fixtures/unsigned.rs):
CPU both-startup and PTX-generation tests run normally; four ignored CUDA tests
cover runtime/literal arithmetic, fourteen integer conversion pairs, typed
u32/u64 scalar slots, and GPU zero-divisor failures. Runtime operands come from
stdin/device memory and expected bits come from an independent host model.
The full CUDA duration runner discovers these tests by their CUDA ignore reasons.

## BF16 safetensors CPU fixtures

`std_safetensors_bf16` covers the explicit typed index and mixed BF16/F32 batch
reader. Four runtime tests check all 65,536 BF16 patterns via exact F32 bit
observation (including signed zero, subnormals, finite extremes and Inf/NaN),
a preceding F32 word with nonzero low bits, width metadata, checked shape/byte
limits, alignment/overlap/coverage errors, unknown dtypes, preserved F32-only
rejection, out-of-order selection, independent extraction, empty tensors and
selection budgets. A larger unselected region crosses the 4096-byte scratch
boundary. No checkpoint, Python model framework or CUDA is required.

On Linux x86-64 the fault test uses the existing Python standard-library ptrace
tracer with one- and three-byte read limits. It checks BF16 word splits, payload
and final EOF EIO, truncation and trailing data, one open/close per call and the
same residual JSON LeakBox allocation histogram on success and payload errors.
Tracing permission is required; process/tracer failures fail the test.

```sh
cargo test --offline -p neco-rs --test runtime_fixtures std_safetensors_bf16 -- --nocapture --test-threads=1
```


## Hello HTTP sample

`cargo test --offline -p neco-rs --test runtime_fixtures hello_http -- --nocapture`
compiles `examples/hello-http` and uses Rust standard net to check exact HTTP
wire bytes and EOF, repeated accepts, fragmented lines/terminators, a terminator
at byte 4096, oversized input, premature EOF, rejected requests, disconnects,
argument validation and port conflicts. Readiness uses a pipe marker without
consuming an accept. Port reservation races have eight attempts; IO and child
waits have deadlines, and a guard kills/reaps children on failure. Linux x86-64
and loopback networking permission are required; a denied socket is a failure,
not a successful communication check.

The existing `owned_io_net_helpers_faults` and socket-send tests cover short/zero
sends deterministically. The separate explicit observer also checks the actual
HTTP sample's cleanup and retry paths (requires Python and ptrace permission):

```sh
cargo run --offline -p neco-rs -- build examples/hello-http
for mode in short zero send-error read-error eof accept-error; do
  python3 tests/testcases/hello-http/trace-http.py examples/hello-http/.neco/main "$mode"
done
```

The observer injects accept/read EINTR, split reads and short/EINTR/zero/EPIPE
sends, read EIO/EOF and accept EBADF, compares each unsent response prefix,
counts mmap/munmap and requires live0 and exactly one close per descriptor. It
uses a ten-second deadline and always reaps the traced child. This synthetic
syscall check is separate from the real network test and is not a production
dependency or a claim about cleanup after fatal allocation failure.


## Owned String append

`string-append` checks both public IO-free append APIs with empty, within-capacity,
exact-capacity, growth, differing lengths, NUL, Japanese/emoji, and all 256 byte
values. The source is reread and its length/capacity retained. The runtime driver
compiles via API/CLI for kernel-start/libc-start, compares ELF bytes, executes both,
and observes normal source allocation/free balance with ptrace (live 0).
`string-append-reuse`, `string-append-alias`, and `string-append-source-reuse`
reject consumed/duplicated owners. Additional generated packages check malformed
lengths even for empty appends. The exact private production capacity helper is
compiled separately and checked against an independent Rust i64 oracle over
216 boundary combinations, without giant allocations; a wrong expectation fails.
The production storage helper also rejects negative/overflowing additions using
a one-byte actual destination, trapping before any copy.
The implementation uses one capacity decision/at most one backing resize and
array-level copying, rather than per-byte String/Vec construction. Aggregate
allocation elimination and fatal cleanup are not claimed.

From `felis-lang/`, with Linux x86-64 and permission for child ptrace:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures string_append -- --nocapture
```

## Vec reserve

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures vec_reserve -- --nocapture
```

The public-import [sources](vec-reserve/) compile through API and CLI with both
startup modes. Linux x86-64 ptrace permission and Python 3 are needed for the
existing allocation and actual Rc count observers. They check growth/no-growth,
normal live0, every observed allocation ENOMEM site and a reserve-free Rc control.
Nested/recursive mixed owning and process-alias payloads retain their actual
callbacks. Arithmetic boundaries use an independent i64 oracle over the exact
production helper without giant allocations; real arrays check fatal invalid
lengths, uninitialized prefixes and additional overflow. Scalar widths, LeakBox
and owner reuse rejection are separate from normal resource cleanup (LeakBox
intentionally lives until process exit). Ordinary Cargo builds never run Python.

## Bounded finite-file reader

From `felis-lang/`, with Linux x86-64 and child ptrace permission:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures bounded_file_read -- --nocapture
```

The public-import fixture compiles through API/CLI with both native startups and
checks identical ELF bytes. Independent byte patterns cover empty/zero/one,
4095/4096/4097, multiple scratch chunks, exact/short/exceeded limits and i32::MAX
without preallocating that limit. Successful array length equals observed data;
returned paths are reopened and freed, and successful arrays are freed.
The exact production capacity helper is compiled separately and compared with
a Rust i64 oracle near doubling and i32 limits, without giant allocations.
A deliberately wrong expected capacity must fail.

`testcases/bounded-file-read/trace-file.py` adapts the existing IO observer and
uses only Python's standard library. It reduces actual read requests for short
reads and injects early EOF, open EACCES, and first/intermediate/probe read
EIO/EINTR/EAGAIN. It checks errno, every output byte, request sizes, successful
mmap/munmap pairs with address reuse, and one close per successful open. Loader
syscalls are excluded using executable ELF code ranges. Ordinary outcomes must
leave no live mapping/fd. A fixture-only close-omission mutation must fail the
observer; an array allocation ENOMEM after open is checked separately as fatal SIGILL with no
ordinary cleanup guarantee. The observer has a deadline and kills/reaps its
child on failure. It is not a production runtime or build dependency.
The stock inventory now has 285 entries (198 accepted/87 rejected); this entry
exits101 without argv, independently of its prepared-file runtime checks.

## Owned stack and queue example

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures owned_data_structures -- --nocapture
```

The [example guide](../examples/owned-data-structures/README.md) documents the
public library and independent consumer, owner contracts, wrap and complexity.
Tests compare capacities 0/1/3/7 against Rust Vec/VecDeque with fixed-seed
operations, check API/CLI ELF equality under both native startups, reject owner
misuse and corrupt metadata, and verify normal mapping balance/live0. Linux
x86-64, Python 3 and child ptrace permission are required for the explicit
resource tests. Fatal array/shell cleanup is outside this guarantee.

## Explicit Vec/String allocation observations

The [allocation tracing guide](allocation-tracing/README.md)
compares all bytes, full-width length/capacity checks and whole/phase mmap data
for 92 distinct push/reserve conditions. Each has one untraced run and two
child-only ptrace runs. From `felis-lang/`, on Linux x86-64 with child ptrace
permission:

```sh
python3 -B tests/allocation-tracing/verify.py --neco target/debug/neco-rs --output /tmp/felis-allocations.json
python3 -B -m unittest discover -s tests/allocation-tracing -v
```

This is an explicit observer, not part of Cargo builds/tests or production
runtime. See the guide for phase markers, timeout/reaping and negative controls,
normal resource balance, ELF-scoped PCs and limits of shell/copy attribution.

## Explicit compiler build measurements

The [Rust-only benchmark driver](compiler-benchmarks/README.md) snapshots inputs,
measures three fixed build cases and flat-chain sensitivity cases, and compares
ELF/PTX with phase instrumentation on/off. It is an explicit Linux x86-64 command,
independent of Cargo tests, CUDA, checkpoints and Python. Its report retains
success/failure, wall and wait4 resource usage, content hashes and phase schema.

## Resolved function and builtin identities

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures resolved_builtin_identities -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_ptx_resolved_scalar_identity -- --nocapture
```

The CPU tests compare full i32 values above one million inside generated ELF,
with independent literal expectations. They cover scalar/array functions sharing
builtin names, explicit builtin aliases, qualified calls, same-named module
functions, constructor names, parameters/local shadows, reversed declarations
and module order. API and CLI ELF bytes and execution agree for kernel-start and
libc-start. Separate cases check module imports, exact zero-argument initializer
identity, `#package` paths, wrong types, missing IO, unconsumed/doubly moved
owners, duplicate declarations and ambiguous imports. Rejected API/CLI builds
must not publish an ELF. The existing separate value/call namespaces are checked with local/parameter
bindings sharing a primitive name. PTX tests check generation with a scalar-named
ordinary helper and module-local directives targeting same-named kernels with
different constants; these new tests do not execute a GPU kernel.

Existing stock expectations remain explicit. Ordinary private-function imports
are still accepted by the current compiler; this visibility limitation is
tracked separately and is not an intended export permission. `#use` aliases
are not source syntax; alias coverage uses `#bind_builtin ... #as ...`.

## Explicit Finish

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures traits::explicit_finish -- --nocapture
```

`explicit-finish` exercises every standard Finish instance, a user ADT mixing
String/Rc/Copy fields and two generic constraint layers. API and CLI outputs
are compared and run under both kernel-start and libc-start. Linux x86-64
ptrace and Python 3 are needed for the existing allocation observer; generated
programs need neither Python nor CUDA. The trace requires all 30 allocations
to be freed with live0. Actual Rc writes must show 8 initializations, 1 retain
and 9 releases under kernel-start. Negative cases check missing constraints/instances,
Linear reuse, unconsumed owners, an unselected invalid branch and IO in a pure
implementation. Stock inventory includes the new exit0 entry (286 total);
existing outcomes and diagnostics are preserved except the internal impl ordinal
in `trait-impl-reject-linear` (14 to 34 after adding 20 standard impls). Finish
uses existing IR operations, so no
checked-in artifact regeneration or Lean model extension is required.

## CPU Copy-only match guards

From `felis-lang/`:

```sh
cargo test --offline -p neco-rs-parser --test match_guards
cargo test --offline -p neco-rs --lib source_match_guards -- --nocapture
cargo test --offline -p neco-rs --lib variant_peek_checks_complete_copy_payload_and_owner_return
cargo test --offline -p neco-rs --test runtime_fixtures match_guards -- --nocapture
```

The public `tests/testcases/match-guards` program checks ordered candidates,
false fallthrough and unexecuted trapping guards, including a non-Copy ADT with
Copy and Rc variants and a separate live Rc. API/CLI ELF bytes and exit 37 agree
under kernel-start and libc-start. The Linux x86-64 resource test needs Python 3
standard library and ptrace permission. It checks five allocations/frees, live0,
two actual Rc initializations/releases with no retain, and ENOMEM at all five
allocation sites. Fatal failures retain previously live allocations under the
existing exit101 contract. These prerequisites are required, never skipped.
Source tests also cover binder/wildcard and nested Copy patterns, owner-result
joins, loop escapes, helper calls, metadata payloads, and invalid unused source.
Core tests reject Linear peeks, malformed result contracts and PTX use.
The stock inventory adds the reviewed exit37 entry (287 total: 200 accepted,
87 rejected); existing expectations are unchanged.

The Rc single-step tracer accepts `BINARY 32 --program-only` for libc-start:
it breaks at the executable's ELF entry after the dynamic loader, and observes
resource syscalls only from executable code ranges. The existing 100000-step
limit and all refcount/free assertions remain; default tracer behavior is
unchanged. This separates generated-program resources from loader resources.

## CPU nested constructor and product patterns

From `felis-lang/`:

```sh
cargo test --offline -p neco-rs-parser --test product_patterns
cargo test --offline -p neco-rs --lib source_product_patterns -- --nocapture
cargo test --offline -p neco-rs --lib nested_tag_checks_product_paths_and_owner_return
cargo test --offline -p neco-rs --test runtime_fixtures nested_match_patterns -- --nocapture
```

The public `tests/testcases/nested-match-patterns` fixture combines ADTs,
parenthesized constructor arguments, tuples, and reordered named struct fields.
The first nested candidate fails before String/Vec/array and Rc owners move.
The selected arm consumes every owner once. API/CLI bytes and exit37 agree under
both startups. Ptrace (required, with Python 3 standard library) checks five
allocations/frees, live0, one Rc initialization/release, no retain, and all five
ENOMEM sites. The array allocation traps with SIGILL; later heap allocations
terminate with exit101 and leave earlier live allocations, as before.

Source tests cover recursive trees, loop breaks and Never branches, missing
nested alternatives, union-covered redundant arms, duplicate bindings, type and
arity mismatches, complete struct fields and Linear wildcard rejection. All
source arms remain checked. Old unguarded redundant arms are now rejected:
regression sources retain their original output assertions while replacing
redundant alternatives with meaningful constructor cases. The metadata demand
test also retains the former redundant sources as explicit rejection cases.
The IR tests reject malformed product paths, root result types and PTX use.
The stock inventory adds this explicit exit37 entry (288 total: 201 accepted,
87 rejected). No model data, CUDA runtime or Lean build is needed for this CPU
feature; the independent Lean proof subset is unchanged.

## Explicit import aliases

From `felis-lang/`:

```sh
cargo test --offline -p neco-rs-parser --test import_aliases
cargo test --offline -p neco-rs --test runtime_fixtures import_aliases -- --nocapture
cargo run --offline -p neco-rs -- run tests/testcases/import-aliases
```

The public fixture exits 42. API/CLI tests cover both startups, reversed import
order, same-named functions/types/traits/builtins, constructor patterns, generic
specialization/constraints, PTX compilation and cross-package alias re-exports.
They reject duplicate/colliding aliases, private or missing sources, module
aliases and access to the old name through an alias-only facade. GPU execution
is unnecessary; PTX artifact compilation is checked separately from execution.
The parser checks malformed clauses and retains both source and alias positions.

## Generic immutable Rc helpers

From `felis-lang/`, on Linux x86-64 with Python 3 and child ptrace permission:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures generic_rc -- --nocapture
```

The public `generic-rc` fixture checks constrained share/release, Copy read,
explicit shared read, recursive payloads and compatibility with type-specific
read. API/CLI ELF bytes and runtime results agree under both startup modes.
Child ptrace checks actual refcount writes, normal live0 and ENOMEM at every
allocation. Adapted existing owner-graph fixtures exercise generic operations
with ordinary/process-alias child callbacks, recursive layouts and metadata.
Rejection tests retain checks on unused generic bodies, missing/forged
constraints, mutable payloads, missing Copy and moved/unconsumed owners.
No GPU, model, Python framework or Lean is required; fatal cleanup is not promised.

## Blocking HTTP client

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures http_client -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_tcp -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_connect -- --nocapture
```

Linux x86-64 and loopback permission are required. The fault test additionally
requires Python 3 standard library and child ptrace. Missing prerequisites fail.
The [HTTP client guide](../docs/the-felis-programming-language/src/reference/http-client.md) documents exact API/error/framing
contracts, public build/run commands, two-startup API/CLI comparison, controlled
peer coverage, deadlines, resource observations and the server integration.
The Felis fixture checks status/header/body bytes for the actual hello-http
server; Rust does not replace the client request/parser. Stock adds one explicit
no-argument exit0 entry (291 total: 210 accepted, 87 rejected), with existing
outcomes retained. HTTP and connect have no runtime timeout and extend no Lean
guarantee.

## Transparent closed type aliases

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs-parser --test type_aliases
cargo test --offline -p neco-rs --test runtime_fixtures type_aliases -- --nocapture
```

The public `type-aliases` package returns exit42 after transferring/freeing a
String and a fixed array through aliases. Focused cases cover tuple/array
owner results, closed Option applications, a unit-alias entrypoint, frontend
universe aliases, parameter shadowing, scalar and
DeviceView signatures, PTX stores, API/CLI ELF equality and execution in both
startup modes. PTX generation is checked without requiring a GPU. Module and
cross-package facades check identity and renamed/re-exported aliases; negative
cases check cycles, unused unknown/non-type/Type-call targets, incomplete
nominal applications, private exposure (including unused imports through a
renamed private facade), duplicate unused imports/names/impls and linear owner
reuse/omission. Diagnostics include alias name/position and expanded target.
The stock inventory adds the explicit exit42 row (292 entries); all existing
expectations are retained. No external crate, model file or Lean build is used.

## Bounded HTTP request server

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures http_server -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures http_client -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures hello_http -- --nocapture
```

See the [server guide](../docs/the-felis-programming-language/src/reference/http-server.md) for framing/API limits and exact
coverage. Three ordinary tests cover pure parser/invalid send inputs, both-startup
API/CLI builds and real TcpStream boundaries, and Rust-only Linux ptrace faults.
Socket/child-ptrace permission is required and absence fails. Peer and observer
deadlines prevent a hung test; runtime IO itself has no timeout. No Python, curl,
model or GPU runs in these new tests. Stock adds `http-server::src/main.fe` with
explicit no-argument exit0 and empty stdout/stderr (293 total inventory); existing
expectations are unchanged. Request `free` and `into_parts`, send owner preservation,
normal live0 and one close per descriptor are separate observations from fatal
cleanup or formal guarantees.

## Declaration and member visibility

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs-parser --test member_visibility
cargo test --offline -p neco-rs --test runtime_fixtures visibility -- --nocapture
cargo test --offline -p neco-rs --test proof_checking
```

The visibility tests check abstract factories under both startups and API/CLI
ELF equality, descendant access, unused ordinary/alias imports, private qualified
paths, constructor calls/patterns, struct construction/projection/decomposition,
public-signature exposure and cross-package access. The proof audit separately
checks private proposition witnesses. Container tests retain invalid-length
traps through checked factories, while private raw constructors are compile-time
rejections. Run the complete standard suite and explicit stock audits after
migrating a public surface. No new IR operation or generated backend artifact is
introduced, and the Lean model's guarantees are unchanged.


## Explicit Lean aggregate correspondence

After the independent [Lean build](../verification/lean/README.md#setup-and-explicit-verification),
run from this public root:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-resources \
  verification/lean/fixtures/resources.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-resources
cargo run --offline -p neco-rs --example lean_ownership -- check-resources \
  verification/lean/fixtures/resources-depth.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-resources-depth
```

Output directories must not exist. Linux x86-64, Python standard library and
child ptrace permission are required. Accepted tuple/struct/sum programs pass
both real IR verifiers, compile through the public core-IR API and run under the
existing allocation observer. Normal runs require exact allocations/frees,
live0 and exit37; wrong-tag cases require SIGILL without a fatal cleanup claim.
Negative controls reject malformed formats, changed expectations, missing or
extra results and missing processes. Depth fixtures cover 1 through 64 selected
levels without making that depth a proof bound. Original v1/generated/structure
and direct-call corpus commands remain required for changes to this independent
model. Normal Cargo builds/tests do not invoke Lean. These new stack-model
results do not establish Rc refcount/callback safety or a Rust correspondence
proof for the separate typed stack CFG;
see the [precise model boundary](../verification/lean/README.md#finite-aggregate-resource-extension).


## OwnedSlots CPU storage

From `felis-lang/`, with Linux x86-64, Python 3 and ptrace permission:

```sh
cargo test --offline -p neco-rs --lib owned_slots -- --nocapture
cargo test --offline -p neco-rs --test owned_slots -- --nocapture
```

The public fixtures in `tests/owned-slots` use real std imports. API/CLI artifacts
agree and execute under kernel-start and libc-start. Scalar sparse replacement
and repeated empty take, mixed String/struct/Rc transfer, and recursive Rc
payloads leave zero source mappings. The existing allocation observer checks
all mapping/free pairs and injects ENOMEM at every source allocation in both
startups. The recursive fixture independently observes two Rc initializations,
one retain and three releases; a second fixture mixes actual borrowed-child and
ordinary-child callbacks and observes four initializations, two retains and six
releases. Slot transfer adds no retain. Observer schema
absence and process failures fail validation. Zero capacity and Unit elements,
negative/out-of-range indexes and nonempty free have explicit outcomes.
The unit selection rejects wrong element types, double moves, unconsumed owners,
frontend evidence, direct infinite product layout and embedded IO/device values.
These are runtime correspondence checks; the Lean model's guarantee is unchanged.

## OwnedVec CPU container

From `felis-lang/`, on Linux x86-64 with Python 3 and ptrace permission:

```sh
cargo test --offline -p neco-rs --test owned_vec -- --nocapture
```

Public std imports are tested through API and CLI with matching artifacts and
kernel/libc startup. Fixtures cover capacity zero/one, growth, reserve, replacement,
empty pop, String/Token/aggregate and recursive Rc values. A deterministic operation
sequence checks every returned value and length against an independent Rust Vec.
The allocation observer checks normal live0 and every allocation site's ENOMEM;
the recursive Rc observer checks that growth adds no retain. Boundary controls
check invalid indexes, negative/overflowing reserve, nonempty free, Unit elements,
private constructor access, wrong element types, double use and unconsumed owners.
These tests preserve the fatal cleanup and formal-model boundaries.

## Runtime keys

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures std_key -- --nocapture
```

Linux x86-64, Python 3 standard library and child ptrace permission are required.
The tests compare full-width little-endian FNV-1a with an independent Rust byte
reference for integer zero/extrema/negative/high bits and both booleans, using
public API/CLI binaries under both startups. String tests cover empty, embedded
NUL, invalid UTF-8, differing capacities, owner/content preservation and normal
allocation live0. A custom key has equal hashes and unequal values. Unused
generic declarations lacking either constraint, float hashing, and String owner
reuse must fail. No model, network, CUDA or new compiler primitive is required.

## Owning hash map

From `felis-lang/` on Linux x86-64:

```sh
cargo test --offline -p neco-rs --test hash_map -- --nocapture
# Filter one complete fixture/startup job:
cargo test --offline -p neco-rs --test hash_map hash_map_main_kernel -- --exact --nocapture
# Run both collision fault shards for one startup:
cargo test --offline -p neco-rs --test hash_map hash_map_collision_kernel -- --nocapture
# Check the same complete matrix without libtest concurrency:
cargo test --offline -p neco-rs --test hash_map -- --nocapture --test-threads=1
# Optional stage diagnostics, separate from full-suite duration runs:
NECO_RS_HASH_MAP_TIMINGS=1 cargo test --offline -p neco-rs --test hash_map -- --nocapture
```

Requires Python 3 and child ptrace permission for allocation/actual-Rc observers,
and the existing native startup prerequisites. Fixtures use public std imports,
API/CLI byte equality and both kernel-start/libc-start. A Rust association-list
model supplies operation expectations independently of the hash table; constant
hash keys cover collisions and wraparound. Churn covers same-capacity tombstone
cleanup. String and non-Clone owning ADT/nested Rc fixtures require normal live0,
exact retain/release counts, and ENOMEM at every observed allocation site.
Negative/overflow capacity, nonempty free, owner reuse/drop, missing key traits
in unused declarations and private representation access must be rejected or
trap as documented. No GPU, checkpoint, network or new external crate is needed.
Fatal failure retains the existing SIGILL/exit101 and cleanup boundaries.

The target has 24 normal/fault jobs plus seven rejection/positive groups
(31 tests for 22 fixture/startup combinations). The normal jobs are
`hash_map_{fixture}_{startup}` with fixture names
`main`, `strings`, `recursive`, `callbacks`, `collision`, `churn`, `model`,
`access_strings`, `access_rc`, `access_finish`, `access_count`, and startup `kernel`
or `libc`. Collision jobs append `_enomem_0` or `_enomem_1`: each compiles and
runs the complete operation history and normal trace, then injects faults at
alternating observed sites (zero-based trace index modulo two). The two shards'
disjoint union covers every observed site. Other jobs inject at every site.
Splitting jobs does not split a model history into independent empty maps.
The groups are `hash_map_capacity_traps`, `hash_map_ownership_rejections`,
`hash_map_private_rejection`, `hash_map_key_trait_rejections`,
`hash_map_value_trait_rejections`, `hash_map_orphan_rejection` and
`hash_map_move_only_positive`. Capacity traps retain both startups; the other
groups retain their original libc-start compilation. Libtest supplies the only
worker pool. Every job exclusively creates its own temporary directory, package,
ELF files and observer processes, and removes that directory on normal completion.

Optional `HASH_PHASE` rows identify fixture, startup, stage and elapsed seconds
for API/CLI compilation, ordinary execution, actual-Rc observation, normal
allocation observation and the assigned ENOMEM sweep. `MAP SWEEP` rows list the
actually tested site IDs and shard identity; the normal trace must enumerate
exactly `1..=N`, and the full shard set must cover that domain exactly once.
Parallel phase totals
are work sums, not target wall time. Leave `NECO_RS_HASH_MAP_TIMINGS` unset for
full-suite timing comparisons; use libtest individual test timing separately
when comparing the longest job with the complete target.


### Hash map lookup and explicit termination

The same `hash_map` target includes the eight `hash_map_access_*` fixture/startup jobs.
Its public [word count](hash-map/access-count.fe), [String](hash-map/access-strings.fe),
[Rc](hash-map/access-rc.fe) and [custom owned entries](hash-map/access-finish.fe)
fixtures cover hit/miss, independent String mutation, clone survival after map
free, scalar Copy lookup, replacement/removal, clear capacity/reuse, tombstones
and growth. Both startups require allocation/free/live0 and ENOMEM at every
observed allocation site. The Rc observer requires exactly one initialization,
one retain and two releases for one hit plus a miss; normal execution alone
is not evidence of reference-count correctness. Unused declarations missing
Clone or either Finish constraint are rejected. Explicit scalar Finish instances
are tested and foreign primitive impls remain rejected by the orphan rule.
Clear/free need neither key traits nor Clone; existing move-only tests remain.

## Shared generation control

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures inference_control
```

`std_inference_control_cpu_both_startups` imports the public std API and checks
budget boundaries, i32 extremes, invalid arguments and stop precedence with
independent expected results. `generation_control_legacy_decimal_grammar_both_startups`
checks the three wrappers' signed/unsigned and digit-count differences, exact
panic bytes and range handling. Both run kernel-start and libc-start. Existing
model generation/control and HTTP tests remain in their original suites.
GPU numerical/checkpoint tests keep their explicit preparation and opt-in rules;
CPU control tests do not establish numerical model correctness.

## Stable CPU arenas

From `felis-lang/`, Linux x86-64, Python 3 standard library and child ptrace permission:

```sh
cargo test --offline -p neco-rs --test arena -- --nocapture
cargo test --offline -p neco-rs --lib arena_identity
```

Public API/CLI binaries must match under kernel-start and libc-start. Fixtures
exercise zero/one capacity, repeated growth, move-stable IDs, take/put/empty take,
len including holes, drain cursors, String-owning AST rewrite and symbol lookup,
cyclic ID edges, and recursive Rc payloads. The observer checks normal live0 and
ENOMEM at every allocation site. Rc counts require no extra retain during growth.
Controls require traps for foreign/stale IDs, full put, invalid cursor, negative
capacity and nonempty free; source checks reject wrong types, double use, leaked
owners and private representation/identity access. An ELF test seeds the dedicated
counter at MAX-1, permits one fresh identity and requires the next to trap under
both startups. IR contract mutations must fail both verifiers. No model data,
GPU, network or Lean is required; fatal cleanup is not promised.

## Copy fields in owning match guards

From `felis-lang/`:

```sh
cargo test --offline -p neco-rs --lib source_match_guards
cargo test --offline -p neco-rs --lib copy_projection_checks
cargo test --offline -p neco-rs --test runtime_fixtures match_guards_copy_fields
cargo test --offline -p neco-rs --test runtime_fixtures nested_match_patterns -- --nocapture
```

The nested fixture checks Copy fields inside constructor/tuple/struct patterns
with String/Array/Rc siblings. A false guard precedes a successful guard; API
and CLI produce identical ELF bytes and exit 37 under both startups. The same
resource audit also forces both guards false to reach the final fallback. Existing
ptrace observers require the same allocation/free counts, normal live0, actual
Rc counts and all allocation-site ENOMEM results. Run with child ptrace
permission. Focused source tests cover pure Copy aggregate inspection, Linear
binding guards without inspection, rejection of Linear access/aggregate passing,
owner wildcard discard and missing body consumption. Existing guard coverage,
effects, capture, control-flow and PTX rejection checks remain required.

## Normal-build proof gate

From `felis-lang/`, run `cargo test --offline -p neco-rs --test proof_checking`.
The normal compilation regressions cover API and CLI build/run/test under both
startup modes, source mutation, rejection before publication and stale-output
execution prevention. The explicit audits retain their zero-theorem policy,
standard Eq/Nat and verified List checks. Logical success does not certify runtime
proof erasure or backend correctness. No GPU, model or Lean is needed.

## Shared UTF-8 and JSON string codecs

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures text_codecs -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures openai -- --nocapture
```

The codec fixture checks scalar/replacement boundaries, malformed UTF-8,
surrogates/escapes, per-string and aggregate budgets, old 512/513 and new
4096/4097 boundaries, checked overflow without huge allocation, source-owner
return, and transactional escape failure. Both native startups run under the
existing Linux child-ptrace observer to require normal live owner count zero.
The owned JSON cursor also has a standalone boundary test under both startups.

### Shared F32 PTX checks

`cargo test --offline -p neco-rs --test runtime_fixtures std_tensor_shape` checks CPU dimension, product and buffer boundaries in both startup modes.

## Shared inference HTTP API

Run `cargo test --offline -p neco-rs --test runtime_fixtures std_inference_http_openai_public_boundaries_and_cleanup` for response serialization and cleanup. For the bounded request server, use the `http_server` filter. See the [PLaMo HTTP guide](../projects/plamo-3-translate-0.8b/OPENAI.md) for model execution.

## Checked Safetensors model loading

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures std_safetensors -- --nocapture --test-threads=1
```

The typed-index fixture accepts a mixed BF16/F32 header whose second tensor
starts above 2GiB, and rejects a short declared payload and a gap at that offset.
These checks allocate only the header; they do not read a multi-gigabyte payload.

The checked reader tests compare all 65,280 finite BF16 patterns and F32 signed
zero/subnormal/normal/extreme/low-bit examples against independent bit values.
The existing 65,536-pattern test retains arbitrary Inf/NaN preservation coverage.
Additional checked cases reject both signs of Inf, quiet/signaling NaN, check
physical-order nonfinite priority over later EOF/trailing data, and consume
unselected nonfinite values without validation. Legacy empty selections,
request ordering, independent extraction and selected-total limits remain covered.
Linux x86-64 ptrace tests require child tracing permission and exercise one/three
byte reads, split words, payload/EOF EIO, truncation and trailing bytes, matching
closed descriptors and the normal retained small JSON histogram.

Safetensors and model loader tracers also report `peak_bytes`, the peak sum of
live generated-program mmap request sizes, together with read byte/count evidence.
This excludes compiler/driver memory, page rounding and stack; it is not RSS.
The [PLaMo checkpoint validator](../projects/plamo-3-translate-0.8b/fixtures/validate_checkpoint.py) checks the model-specific weight schema.

## Shared byte-level BPE

From `felis-lang/`, run:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures byte_bpe -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures openai -- --nocapture
```

The public `tests/byte-bpe` fixtures use a hand-written 261-entry vocabulary,
arbitrary record order, rank zero/MAX, a full collision table and independent
expected IDs. They cover leftmost overlaps, repeated pairs, all 256 bytes/NUL,
piece boundaries, sparse opt-in, invalid IDs/lengths/budgets and constructor
corruption. The four fixture/startup jobs share libtest concurrency; a fifth group rejects
private representation access and unused functions that leak or duplicate tables.
API/CLI binaries agree under both native startups. Linux x86-64,
Python 3 and child ptrace permission are required for normal allocation/free/live0
and ENOMEM at every observed allocation site on success and ordinary errors.
Fatal failures retain the existing signal/exit101 cleanup boundary.

## CUDA capability and artifact targets

From `felis-lang/`:

```sh
cargo test --offline -p neco-rs-parser --test ptx_targets
cargo test --offline -p neco-rs --test cuda_capability
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --test cuda_capability cuda_capability_real_context_selection_and_launch -- --ignored --exact --nocapture
```

The normal test needs Linux x86-64 and cc, without a GPU. API/CLI binaries agree.
A mock Driver checks the current context's device (ordinal 3), major/minor
queries, unsupported/malformed/failed capability, all three selection modes,
PTX incompatibility (209/218/222), other load failures, scalar failures, selected
module lookup/typed launch, launch error without retry, unload before context
destruction, repeated processes and exact call traces. It also checks malformed
selected artifact headers, erroneous Driver output-cell writes, wrong pack
types, target names and IO/PTX separation. A separate normal test compiles a
Linear device-owner pack and rejects reuse, unconsumed owners, wrong handle
and dimension types. The parser test covers default and
explicit per-artifact targets. The explicit GPU test needs sm_80 or newer and
checks actual current-context queries, auto/forced/scalar modules and synchronous
launch under repeated API/CLI executions. Old-device and error branches remain
mock evidence. These tests establish module selection/launch, not BF16 MMA
numerics, Tensor Core instruction execution or model throughput.

### Constrained generic impls

From `felis-lang/`, run `cargo test --offline -p neco-rs-parser --test trait_declarations`,
`cargo test --offline -p neco-rs --lib lowering::traits` and
`cargo test --offline -p neco-rs --test runtime_fixtures traits::`.
The constrained-generic-impls fixture exercises recursive generic dispatch,
concrete scalar selection, erased generic Type-result methods, nested OwnedVec String termination and the empty
helper. API/CLI ELF bytes, exit 37, both native startups and normal live0 are
checked. Declaration tests reject overlap, nondecreasing premises, missing leaf
constraints and invalid unused bodies. Existing CPU/PTX trait tests remain the
regression baseline. Type parameters are erased before the unchanged IR verifier
boundaries; this adds no operation or independent Lean proof.

The generic fixture also publishes a scalar DeviceView PTX kernel with two
constrained dispatch layers. Generic impl type arguments are erased before kernel
emission; ordinary generic PTX function declarations keep their existing rejection.
The ignored `traits::constrained_generic_impl_dispatch_executes_on_cuda` test
compares device output 36→37 through `ptx_driver_check.py` and requires
`NECO_RS_TEST_CUDA=1`. Unused generic impls still reject CPU helpers, forbidden
PTX values and marker overrides. Runtime nominal generic PTX values remain
outside the accepted symbolic subset; concrete selected values undergo the usual
target/type/ownership verification.

## Explicit Lean CFG and Copy-Rc correspondence

After the independent Lean build, run from `felis-lang/` with Linux x86-64,
Python 3 and child ptrace permission. Output directories must not exist:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-resources-cfg \
  verification/lean/fixtures/resources-cfg.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-cfg
cargo run --offline -p neco-rs --example lean_ownership -- self-test-rc-copy \
  verification/lean/fixtures/rc-copy.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-rc-copy
```

Both jobs compare independent fixture expectations with Lean and real Rust
verifiers, emit CPU ELF, require exact normal allocation/free/live0 and inject
ENOMEM at every allocation site. CFG cases include a real backedge, exclusive
edges, malformed unused blocks, illegal Linear duplication and owning
product/struct/sum returns consumed by separate typed observation wrappers.
Both jobs check actual initialize/release writes; CFG cases require zero retains.
Copy-Rc cases additionally check retain writes and independently
assert distinguishable Bool payload reads through the real owner-return tuple.
The dedicated observer's `--copy-only` mode requires every allocation to be a
selected shell and fails on missing count observations. Default callback mode
still requires code-pointer descriptors. Self-tests retain failures for wrong
expectations, missing/extra/divergent rows, missing/failed processes and malformed
formats. Run the original v1/generated/structure/calls and aggregate/depth jobs
as documented in the [Lean guide](../verification/lean/README.md).

Ordinary Cargo tests never start Lean or consume `.lake/`. For adapter/observer
changes also run `cargo test --offline --workspace`, Clippy for the example and
`cargo fmt --all -- --check`. Kernel-checked Copy-Rc accounting, finite native
observations and the untyped heap ledger have distinct guarantees: the latter
has no typed recursive payload/callback checker, and none proves Rust/backend
soundness, physical memory safety or fatal cleanup. The
[model boundary](../verification/lean/README.md#heap-handle-accounting-boundary)
lists the remaining obligations. No generated runtime artifact or model cache
layout is changed by these explicit jobs.


## Explicit typed heap snapshot correspondence

After `lake build` in `verification/lean/`, run from `felis-lang/`:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-typed-heap \
  verification/lean/fixtures/typed-heap.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-typed-heap
```

Use an absent output directory, Linux x86-64, Python 3 and child ptrace permission.
The [typed heap guide](../verification/lean/README.md#explicit-snapshotnative-correspondence)
documents the separate `ownership-typed-heap 1` snapshot format, proof boundaries
and native mapping. Native positives require exact normal allocation/free/live0,
actual Rc initialize/retain/release writes and independently declared ENOMEM
outcomes at every reached allocation site. Default core-IR modules trap with
SIGILL at all these sites; source Exit(101) policy remains separate. The descriptor
observer selects known ABI sizes, including 24-byte Unit Rc bodies; it requires
both code pointers and never treats zero observed initializations as success.
Negative controls include wrong nominal callback identity, absent observations,
wrong fatal outcomes, malformed data and missing/failed checker processes.
Snapshot rejection is not reported as a Rust IR rejection. These checks do not
prove a native callback-body or typed-CFG translation. Keep the original
v1/generated/structure/calls/resources/depth/CFG/Copy-Rc jobs, axiom audit,
`cargo test --offline --workspace`, example Clippy and formatting checks. The
explicit Lean build also checks the composable allocation/read CFG, typed drop
work frames and scoped read-frame microsteps, progress/termination, exact clone
and count results, safe owner-return and negative examples. Read examples retain
distinct same-typed fields, recursive variants, saved callers and old temporaries.
Their precise subsets and unmapped general call/native-callback boundaries are
documented in the Lean guide; the snapshot/native corpus is not a translation test for these new steps.


## BF16 warp MMA

From `felis-lang/`, run the driver-free signature/target/control, API/CLI
publication and dynamic typed-launch mock checks:

```sh
cargo test --offline -p neco-rs --test ptx_mma -- --nocapture
```

The mock needs Linux x86-64, cc, libc-start (required for native libraries), and
child process execution. It compares API/CLI outputs for default 32-thread and
explicit 128-thread artifacts with both typed launch forms. Invalid dynamic
dimensions trap before any Driver call. The public `ptx-bf16-mma` fixture is also
in both stock inventories, with CPU exit 0 independent of GPU availability. Its kernel emits
two ordered MMA operations; tuple operands are Copy, and DeviceView remains Linear.
The driver-free cases reject wrong fragment widths/types, owner operands, CPU
calls, unused invalid bodies, sm_52 and divergent control.

Run the explicit GPU case sequentially with other GPU tests:

```sh
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --test ptx_mma ptx_mma_cuda_reference_and_jit -- --ignored --exact --nocapture
```

This requires sm_80+, libcuda.so.1, Python 3 standard library, and `cuobjdump` on
PATH. It links the actual emitted PTX through the CUDA Driver JIT, disassembles
that resulting cubin, and requires BF16 HMMA. It executes the same PTX with the
shared Driver observer. An independent matrix-indexed CPU reference compares all
128 outputs/all 32 lanes after two distinct K tiles, with
nonzero C, asymmetric signed inputs, zero-padded tails, BF16 tie rounding, infinity
and NaN. Finite inputs deliberately have exactly representable sums, so equality
is exact, with classification for NaN. The explicit 128-thread case checks 512
outputs across four warps with distinct inputs. Inputs outside the four output
words per lane must remain bit-identical. Blocks of 1/16/31/33/64 threads must
fail at launch or synchronization before a collective can execute. Equal-total
blocks `(16,2,1)` and `(16,1,2)` must also fail the explicit dimension checks.
The explicit 128-thread artifact checks smaller and larger x dimensions and the
equal-total shapes `(64,2,1)` and `(64,1,2)`.
`.maxntid` alone only bounds total threads. Driver contexts,
modules, link state and device buffers are explicitly released on normal success.
Invalid launches run in separate processes; a fatal device trap can also make
cleanup Driver calls fail, so those checks rely on process teardown and add no
fatal-cleanup promise. No model, download, Python packages or new compiler
dependency is involved.
These cases do not establish model quality/performance or general float error bounds.
Run the standard suite, both stock audits with their documented 120s timeout,
and the CUDA inventory for compiler regressions.


### Uniform MMA loops and guarded tails

The [runtime-shape fixture](ptx-mma-uniform.fe) uses one warp for each 16x8
output tile, scalar M/N/K arguments and a runtime K loop. Per-element guarded
read/write helpers rejoin before the collective. Inputs store one BF16 bit
pattern per U32 word; fragments are packed in registers. The buffer contains a
leading guard, row-major A[M,K], B[K,N], F32 output bits[M,N] and trailing guards.
Callers provide nonnegative small dimensions and sufficient storage with no
index overflow; this fixture is not a checked public matrix API.

From `felis-lang/`, the normal `ptx_mma` target also checks loop/phi uniformity,
block-ID arithmetic, helper argument/result contexts, varying phi and loaded
loop bounds, divergent collective placement and Linear owner misuse. The lib
selection below independently rejects forged well-typed CFG participation,
non-rejoining cycles/traps and malformed IDs:

```sh
cargo test --offline -p neco-rs --lib ptx_mma
cargo test --offline -p neco-rs --test ptx_mma
NECO_RS_TEST_CUDA=1 cargo test --offline -p neco-rs --test ptx_mma ptx_mma_uniform_cuda_runtime_shapes_and_jit -- --ignored --exact --nocapture
```

Run GPU checks sequentially. This new explicit CUDA case requires the same
sm_80+/Python/cuobjdump prerequisites as the straight-line case above. Its
independent matrix-indexed reference covers (M,N,K) = (1,1,1), (13,5,27),
(17,9,33), (16,8,32), (3,2,0), (0,5,17), (7,0,17), comparing every output bit,
all input words and trailing guards. Signed binary-fraction operands make the
finite sums exactly representable; this is not a general floating error bound.
JIT cubin disassembly must contain BF16 HMMA. The original rounding/nonfinite,
all-lane and invalid-block test remains required.

For an additional invalid-access check, with CUDA Compute Sanitizer on PATH,
prepare a standalone temporary package and run from `felis-lang/`:

```sh
cargo build --offline --profile test -p neco-rs
mma_case=$(mktemp -d /tmp/felis-mma-uniform.XXXXXX)
cp tests/ptx-mma-uniform.fe "$mma_case/main.fe"
ln -s "$PWD/std" "$mma_case/std"
python3 -c 'import json,sys; open(sys.argv[1], "w").write(json.dumps({"name":"mma", "felis-bin-entrypoints":["main.fe"]}))' "$mma_case/neco-package.json"
target/debug/neco-rs build "$mma_case" --output "$mma_case/main"
compute-sanitizer --tool memcheck --error-exitcode 99 --target-processes all python3 -B tests/ptx_mma_uniform_check.py "$mma_case/.neco/kernel.ptx"
```

Require zero memcheck errors as well as all reference comparisons. No shared
memory/barrier, multiwarp participation, model integration/performance or Lean
warp proof is established by these tests.


## Erased proof witnesses

From `felis-lang/`, with Linux x86-64 child-ptrace permission and Python 3:

```sh
cargo test --offline -p neco-rs --test proof_erasure -- --nocapture
cargo test --offline -p neco-rs --test proof_checking
cargo run --offline -p neco-rs -- check-proofs tests/testcases/verified-runtime
```

The public finite example's theorem and CPU execution use the same `flip`
declaration, including a parameter-dependent erased witness. API and CLI produce
identical ELF under both startups and execute exit37. Removing witnesses produces
identical ELF bytes. Named proof-only references, finite symbolic bindings,
shadowing, unused/module witnesses, invalid/effectful proofs, runtime relevance
and unchanged owner rejection are covered. Loop/block operands retain runtime
control. The scalar Rc resource control compares erased/stripped artifacts,
requires exactly one allocation/free and live0, actual initialize/retain/release
1/1/2 and ENOMEM at its only allocation site (exit101, zero successful allocation).
This control establishes witness erasure's resource invariance; it does not
certify an owning-list length view or reverse. No fatal-cleanup contract changes.
The [recursive payload source](proof-data/recursive.fe) is packaged by the same
test target. Its variable theorem refers to the exact executed `identity` body;
parameter/local/constructor-pattern symbols retain their nominal types. Under
both startups, its input/output ADT shells allocate/free 6/6 with live0, actual Rc
initialize/retain/release is 0/0/0, and all six ENOMEM sites exit101 with the
source-derived freed/live counts. The tests retain byte equality after stripping
witnesses, normal-return owner rejection, effectful initializers, loop arguments,
nominal mismatches and nonconstant symbolic values. The ordinary alias-result
regression contains a closed witness so unrelated data is not forced into logic.
The stock inventory includes the finite exit37 fixture with empty stdout/stderr.
Run the standard suite and both documented stock audits for integration; the
compiler walk also reaches PTX inputs, so retain the full CUDA regression scope.
See the [public contract](../docs/the-felis-programming-language/src/reference/proof-checking.md#erased-runtime-witnesses).

## Targeted development checks and independent verification

A development task may run the focused tests that directly cover its changed
contract and affected regressions, while an independent verification environment
runs the broad suites against an immutable source revision. Record the exact
revision, commands, results and unexecuted scopes for both. A focused pass is not
a full-suite pass. The independent environment must preserve input fingerprints
and compiled test inventories, and report unavailable prerequisites as deferred.
Stock ignored audits and Lean verification remain separate from standard/CUDA
runner coverage. Do not weaken assertions, accuracy limits or resource checks to
hide a failure. Adopt this separation only after the independent verification
and reporting path has been demonstrated for the development environment.

### Load conditions and timing comparisons (workload v1)

Functional scope success is independent of timing comparability. New duration
reports default to `workload: {version: 1, classification: "unknown", reason: ...}`.
The main evaluator defers unknown-load budget imports, preserving the raw report.
Existing historical reports keep their original condition/epoch keys; absence of
workload evidence never establishes isolated execution. Do not relabel old reports.

A completed observation has version 1, classification `isolated` or
`concurrent-main-local`, manager-approved `profile`, `manager_control`, exact fixed
`target` matching report `verification_target`, matching `source_sha256`, UTC `observed_start/observed_end` covering the runner start/end,
`sample_path/sample_sha256`, `resource_waits` (resource/owner/start/end), and
`intervals`. Each main CPU interval records role=main, task, owner, command, target,
start/end, uses_gpu=false and cargo_jobs (positive integer or `unknown`). Concurrent
classification requires overlapping main work; isolated forbids it. System samples
include host CPU, disk IO, memory and GPU observations; they are observations,
not guaranteed peaks or proof that all unrelated host load was absent. Record
observer gaps as unknown. The manager documents the profile's sampling coverage,
load limits and comparison tolerance; do not assert causal speedups from a label.

The lane supplies `--verification-target EXACT_PATCH_SET` from its confirmed acquisition receipt.
The runner accepts `--workload-evidence FILE` if a completed observation is available
at finalization. More commonly finish the external observation after runner exit,
then attach it before budget import, preserving the original report:

```sh
python3 -B tests/workload_conditions.py --report /absolute/raw/report.json \
  --evidence /absolute/load-observation.json --output /absolute/new-load-report.json
```

This validates finalized functional evidence, observation bounds and sample bytes,
creates an exclusive new report linked to the original ID/hash, and clears inherited
budget annotations. Never import both versions as independent measurements. The
main evaluator compares classification plus exact manager profile as part of the
condition. A new load condition requires an explicit migration reason; old epochs,
A/R/B, pending regressions and accepted reports remain. Unknown load is deferred;
isolated and concurrent values cannot be mixed. A workload-only snapshot mismatch
clears timing annotations while retaining functional success. Other snapshot
condition mismatches remain errors. No extra full run is scheduled by this policy.

### PLaMo 3 Translate 0.8B offline source contract

The model-free `plamo_contract` integration test invokes the project's synthetic
source/manifest/safetensors/PFML3/unigram checks, without checkpoint, ML packages,
network or GPU:

```sh
cargo test -p neco-rs --test plamo_contract
python3 -B projects/plamo-3-translate-0.8b/fixtures/test_contract.py
```

For real model files, follow the [PLaMo setup guide](../projects/plamo-3-translate-0.8b/README.md#prepare-the-model).
The optional [CPU reference checks](../projects/plamo-3-translate-0.8b/fixtures/verify_reference.py)
execute verified upstream code in the [pinned environment](../projects/plamo-3-translate-0.8b/reference-environment.json).

The explicit [session verifier](../projects/plamo-3-translate-0.8b/fixtures/verify_session.py)
additionally supports `--layers` for every post-block residual and
`--checkpoint --prefix-length 32` for deterministic longer-prefix A/B/A.
These are manually selected project verification paths, not stock runtime
fixtures or ordinary `plamo_contract` selections. CPU preparation and CUDA
execution are separate; the latter requires an allocated GPU and permission.
All-layer snapshots retain the existing synthetic/checkpoint tolerances.


## Static shared memory and block barriers

See [the public shared-memory guide](../docs/the-felis-programming-language/src/reference/ptx-shared-memory.md) for the
capability API, declaration restrictions, collective participation and caller
responsibilities. CPU compiler tests: `cargo test -p neco-rs --test ptx_shared`.
The ignored `shared_cuda_multiwarp_blocks_partial_tiles` test runs the three
public examples against independent CPU references, with explicit CUDA opt-in.
GPU/sanitizer execution requires the documented GPU allocation and permissions;
use an external timeout. The guide documents matched global/shared measurements.

## Data declaration and CPU pattern contracts

```sh
cargo test --offline -p neco-rs --test data_pattern_contracts -- --nocapture
```

Eighteen Linux x86-64 integration tests connect the
[public data/pattern evidence](../docs/the-felis-programming-language/src/reference/data-pattern-contracts.md) to real API/CLI
builds and execution under both startups. They distinguish all finite nested
choices, exact scrutinee/caller output, recursive Tree and generic ADT cases;
unused declaration, coverage, binder, field, guard, nominal payload and PTX
match rejections have executable repairs. A pair of guard tests distinguishes
the first of overlapping eligible arms and observes IO, continue and break in
selected bodies. The paired sources reject IO, return, break, continue and a
`never` call in guards of unused functions. Fresh rejected artifacts stay absent;
selected rebuild rejections preserve prior ELF/source-map/PTX bytes. Sibling
PTX generation is driver-free. Four tests cover inferred bare structs with
unused kind parameters: construction/projection/local forwarding, nested
binding/match, ordinary field aliases, nominal/field/coverage rejection and
paired repairs. The bare-owner test checks discard/unconsumed/reuse/projection
rejection and invokes the existing independent ptrace observer for API/CLI
executables, both startups, with one allocation/free and zero live allocations.
The nested Copy guard test uses inputs that select both guarded and fallback
arms, checks the same resource counts, and rejects an unused helper that passes
the sibling Rc to a consuming guard call.
Five `generic_adts_` tests add distinct ordered type arguments, nested ADT/tuple
applications, closed aliases, generic argument swapping and forwarding, and
reconstruction using pattern-bound type arguments. Eight type/coverage
rejections preserve old artifacts as well as rejecting fresh builds; repaired
helpers are called. Stored Rc pairs and phantom mutable arguments have separate
API/CLI ptrace checks: respectively three and one allocation/free, zero live,
exit 37 under each startup. Four owner rejections have executed repairs.
Constructor-result permutations remain an unresolved implementation bug and are
not fixed as positive or negative language contracts by these tests.
Run this target with Linux ptrace permissions (Codex must escalate the command).
There are no ignored or CUDA tests; standard workspace Cargo selection includes
all sixteen without changing the stock inventory or CUDA selector. Existing
nested-pattern/guard resource fixtures remain separate. Each fixture copies and
byte-checks its CLI into a
read-only private path; controlled runs may set `FELIS_CONFORMANCE_COMPILER`
to a fixed compiler from the same sources. Finish build/list steps before
execution; do not relink that source during copying.


## Explicit builtin never

The new tests use the ordinary non-ignored CPU unit/integration selectors;
there are no added stock entries or expectation-table changes. From `felis-lang/`:

```sh
cargo test --offline -p neco-rs --lib builtin_never
cargo test --offline -p neco-rs --test module_contracts builtin_never
cargo test --offline -p neco-rs --test early_return builtin_never -- --nocapture
```

The last command invokes the existing child-ptrace allocation observer and needs
ptrace permission. It checks explicit cleanup of a transferred owner for both
kernel-start and libc-start through the API and CLI entry paths. Other never tests
need no GPU/driver; the PTX case verifies a source rejection only. See the
[never contract](../docs/the-felis-programming-language/src/reference/declaration-forms.md#explicit-never-type).
