# Independent Lean ownership verification

This project proves properties of a small **abstract common IR ownership model**
with Lean 4.22.0. It also compares an executable reference checker with the real
Rust `core_ir::verify_owned`. It does not prove the Rust compiler correct.
Cargo builds, compiler commands, standard-library builds, and normal Cargo tests
never run Lean, Lake, or elan. They do not consume this project's generated files.

## Maintenance priority

Keep the existing proofs, pinned toolchain, executable comparisons and negative
controls as the independent ownership specification. Fix proof or comparison
regressions when the supported compiler path changes.

Further abstract-only extensions are on hold. In particular, the scoped
[`ReadFrame`](Ownership/ReadFrame.lean) machine below remains a specification
experiment: it is not connected to native callback SSA or the heap CFG. Prioritize
connecting the existing model to the implementation before adding more modeled
operations, machines or proof layers.

Resume an extension when it has a concrete implementation question and includes:

- an explicit mapping to actual compiler IR, callback bodies or generated operations;
- a comparison of the supported path with independently stated expectations;
- negative controls that detect a deliberately broken mapping or implementation;
- updated premises and trust boundaries that separate finite observations from proofs.

A matching abstract example alone does not meet this boundary. Existing proof
builds and correspondence checks below remain the regression commands; this
policy does not require Lean in ordinary Cargo builds or expand any guarantee.

## Setup and explicit verification

Install Lean **4.22.0**, with its matching Lake, using your organization's Lean
installation procedure or [elan](https://github.com/leanprover/elan#installation).
With an existing elan installation the one-time networked toolchain download is:

```sh
elan toolchain install leanprover/lean4:v4.22.0
```

`lean-toolchain` pins the version; it is not a floating release channel. This
project has no external Lean packages, Mathlib, or external Rust crates. The only
Lean imports are this project's files and Lean's bundled `Std`/`Init` libraries.
The checked-in `lake-manifest.json` contains an empty package list. Once the
specified toolchain is installed, the commands below need no package download.

From this directory:

```sh
lake build
lake env lean Ownership.lean
```

The first command checks the proofs and builds `.lake/build/bin/ownership-check`.
The second prints the logical axioms of the public theorems, including on a warm
build. `.lake/` is ignored. Neither its executable nor compiled proofs are neco
distribution artifacts. Keep sources, the pin, package manifest, and fixtures.
Recheck proofs, axioms, fixture regeneration, and comparisons when updating Lean.

From the public repository root (`felis-lang/`), explicitly run the Rust adapter:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- check \
  verification/lean/fixtures/corpus.txt \
  verification/lean/.lake/build/bin/ownership-check
cargo run --offline -p neco-rs --example lean_ownership -- check \
  verification/lean/fixtures/generated.txt \
  verification/lean/.lake/build/bin/ownership-check
cargo run --offline -p neco-rs --example lean_ownership -- check \
  verification/lean/fixtures/structure.txt \
  verification/lean/.lake/build/bin/ownership-check
cargo run --offline -p neco-rs --example lean_ownership -- self-test \
  verification/lean/fixtures/corpus.txt \
  verification/lean/.lake/build/bin/ownership-check
```

`self-test` first compares the real corpus, then requires detection of a deliberately
wrong expectation, a divergent Lean result row, missing output rows, a missing
Lean process, and unknown operations rejected by
both parsers. `check` returns failure for any mismatch, parser error, missing or
failed process, malformed output, missing/extra cases, or expectation failure.
Two failures are never counted as a matching acceptance. It compares the
`accept`, `structure`, and `ownership` categories, not diagnostic wording.

Regenerate the deterministic 256-case corpus (seed `0x4e45434f`) to a temporary
file, or check the checked-in bytes directly without another tool:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- generate /tmp/ownership-generated.txt
cargo run --offline -p neco-rs --example lean_ownership -- check-generated verification/lean/fixtures/generated.txt
```

Generation uses a fixed wrapping 64-bit LCG. It varies owner counts, drop order,
branch permutations, and valid/invalid ownership paths. It also generates
backedges, owner swaps at loop headers, and fresh owners on each loop visit.
The generator's finite case count is a test bound; the formal semantics has no
execution or loop-unrolling bound. The fixed 26-case corpus additionally covers
normal owner returns, move then consume, double consumption, use after move,
return/edge leftovers, exclusive edges, duplicate arguments on one edge, Copy
duplication, trap/non-returning leftovers, malformed types, IDs, and scopes.

The separate 22-case `structure.txt` corpus uses the same v1 format and leaves
both original corpora unchanged. It covers duplicate parameters/instructions and
cross-block definitions, use before/self definition, unknown operands/targets,
label/type/arity errors, malformed unreachable blocks, mixed Copy/owner edges,
Copy duplication, owner swaps, and backedges. Rust rejects unreachable blocks
outright (and branches to the entry); the Lean model checks every block regardless
of reachability and permits entry edges. Consequently, these checkers are not
claimed equivalent on every representable input. In particular, the negative
unreachable fixtures compare failure categories, not the underlying rejection
reason. The adapter also enforces the model's stricter local-scope restriction
before invoking Rust's general SSA verifier.

There is currently no repository CI configuration to extend. Run these as a
separate verification job if CI is added; a Lean build/comparison failure must
fail that job. Do not add Lean setup to ordinary Rust jobs or build scripts.

## Model, operational meaning, and theorems

[`Ownership/Model.lean`](Ownership/Model.lean) separates:

- `Take`, `Rule`, and `Transfer`: declarative linear-context judgments;
- `take?`, `checkOp`, and `checkTransfer`: executable reference algorithms;
- `Pick`, `Exec`, and `Route`: operational resource semantics.

[`Ownership/Checker.lean`](Ownership/Checker.lean) adds typed blocks, Copy values,
SSA definitions, the separate structural/type scope check, block checking, and
`ProgramRule`. [`Ownership/Structure.lean`](Ownership/Structure.lean) defines
independent declarative instruction, sequential code, edge, and terminator typing
and proves structural checker soundness. [`Ownership/Machine.lean`](Ownership/Machine.lean)
connects these results to CFG program execution and progress. [`Ownership/Format.lean`](Ownership/Format.lean) parses the
shared test format; it is not part of the proof of parser correctness.

A runtime state contains **separate lists of static live ValueIds and dynamic
owner identities**, paired by position, plus retired identities and a monotonic
fresh counter. Initial owners receive distinct identities `0..n-1`. Successful
abstract allocation uses the counter and increments it. A move preserves identity;
consumption retires it. A later execution of the same `new` ValueId in a loop
therefore produces a new identity. ValueIds are never treated as allocation IDs.

`Route` first selects the source arguments and then installs the target's new
parameter names. Destination names cannot affect source selection. This models
simultaneous transfer, including swaps. A conditional can select either edge;
only that edge executes. Static `TermRule.cond` checks both independently. Copy
values do not own tokens; conditions are abstract nondeterministic choices rather
than a scalar interpreter. Trap and non-returning `exit` halt without requiring
an empty live set. No theorem requires eventual free on infinite executions.

The key results are:

| Theorem | Statement / required premises |
| --- | --- |
| `structure_sound` | `structureOK` acceptance entails independent `StructureRule`: a nonempty program, unique definitions, label/index correspondence, sequential local typing, and target/argument/return typing in every block. |
| `block_prefix_lookup_global`, `structure_global_instructions` | Earlier local operand types agree with the final global environment; instruction typing lifts to that environment. |
| `structure_wellFormed`, `structure_entry` | Structural acceptance entails valid targets, matching owner arity, unique owner parameters, and existence of a safe regular entry. |
| `checked_execution_safe` | Structural and ownership acceptance, entry block zero, and any execution from `initialMachine` entail the finite-prefix invariant, readiness, and progress without separate `WellFormed` or initial uniqueness premises. |
| `checked_normal_return` | Under the same acceptance and entry premises, reaching a normal return transfers all live identities to at most one result; no separate halt assumption is needed. |
| `checker_sound` | Acceptance by all block ownership checks entails the independent declarative `ProgramRule`. |
| `accepted_instruction`, `accepted_edge` | Accepted instructions/transfers can execute with matched live contexts and preserve token safety; edges also need the target's linear arity. |
| `exec_preserves`, `edge_preserves` | Operational steps preserve distinct live identities, their bounds and separation from distinct retired identities; all allocated identities remain accounted for. |
| `identity_correspondence` | The paired environment has exactly the live register and identity projections, both without duplicates. |
| `finite_prefix_safety` | Every finite resource execution prefix preserves the invariant. |
| `verified_execution_safe` | From a checked block with distinct parameters, initial tokens, a `ProgramRule`, and explicit CFG structural premises, every finite program prefix preserves the invariant, checking context, and progress. |
| `no_consumed_reuse` | No live identity is retired at any finite prefix. Retired identities also never duplicate. |
| `normal_return_no_leak` | A successful normal return transfers all live identities, by permutation, to its at-most-one owner result. |

The whole-program theorem obtains `ProgramRule` from the executable checker; it
does not assume ownership safety as a premise. `Ready` records the remaining
**declarative typing derivation**, not safety. Progress rules out treating an
attempted use of an already consumed owner as a harmless stuck execution.
`Ready` preservation holds for either conditional successor. The finite-prefix
invariant additionally includes unique static live names. It is about actual
identity correspondence and allocation history, not just equal owner counts.

Structural/type/SSA validation remains separate from ownership acceptance. The
executable `structureOK` rejects duplicate global definitions, noncontiguous block
labels, unknown/nonlocal operands, use before definition, wrong types, invalid
targets, and mismatching edge argument types/arity. This subset requires every
operand to be a block parameter or an earlier definition in its own block; it
does not include general cross-block dominated references. `StructureRule` uses
membership-based operand judgments and inductive sequential/argument typing,
independently of Boolean checker results. Global definition uniqueness ensures
that local lookup agrees with `Program.env` at every instruction prefix and at
the terminator. Matching full argument types then gives matching owner arity even
when Copy arguments are interleaved or duplicated.

The original `verified_execution_safe` API retains its explicit `WellFormed` and
initial-name uniqueness premises. The new `checked_execution_safe` discharges
those premises from `structureOK`, independently of `blockCheck`. `structure_entry`
provides block zero and its initial invariant; `initialMachine` initializes only
its owner parameters with distinct identities `0..n-1`. These results concern
executions following `Execution` from that regular entry, not arbitrary externally
supplied machine states, a scalar interpreter, parser correctness, or Rust's
verifier. Both executable checkers still validate structure before ownership.

## Trust boundary and proof audit

[`Ownership.lean`](Ownership.lean) prints axiom dependencies for the major results.
The inspected union for Lean 4.22.0 is `propext`, `Quot.sound`, and, for results
using standard existence/classical reasoning, `Classical.choice`.
`return_complete` has no axiom dependencies. These are Lean's standard logical
axioms: propositional extensionality, quotient soundness, and classical choice.
There are no custom axioms, `sorry`/`admit` holes, `sorryAx`, or axioms trusting
native computation. `omega` generates proof terms checked by the kernel; example
execution or `#eval` is not used to close theorems.

We trust Lean's kernel, the bundled logical foundations, and the software/hardware
environment that executes it. Parser/elaborator/tactic bugs do not replace kernel
checking, but neither this project nor Lean's proofs verify the installation,
OS, hardware, or the correctness of native executable generation. The compiled
reference checker, fixture parsers, generator, and Rust adapter are tested code,
not formally proved translations of the model. Matching finite fixtures is
**correspondence testing**, not a proof of Rust `verify_owned` soundness.

The v1 model excludes calls/recursion; the direct-call extension below includes
them. Both CFG models exclude allocation failure, OS allocation/free, Rc reference
counts, process aliases, aggregate decomposition, FFI, CUDA lifetimes,
and CPU/PTX/ELF lowering. An owner is an indivisible atom. The theorem assumes
successful abstract creation and retirement operations and proves their linear
use; it does not guarantee physical memory safety, backend correctness, or actual
leak freedom. No existing frontend/evidence/SCC or CUDA limitation is closed.

## Shared fixture format, version 1

The file is UTF-8, with space-separated tokens and LF lines. Empty lines and
lines whose trimmed text starts with `#` are ignored. Inline comments, unknown
commands/types/expectations, unsupported versions, missing delimiters, empty
corpora, and duplicate case names are errors. Numeric fields are nonnegative
decimal IDs (Rust must also be able to represent them as `usize`). The Lean
mathematical model uses unbounded naturals.

```text
ownership-fixtures 1
case example accept o
block 0 0:o 1:b
cond 1 1 0 | 2 0
endblock
block 1 2:o
ret 2
endblock
block 2 3:o
ret 3
endblock
endcase
```

`case NAME EXPECTED RESULT_TYPE` starts a single function. `EXPECTED` is
`accept`, `structure`, or `ownership`; `RESULT_TYPE` is `u` (Unit), `b` (Bool),
or `o` (owner). `block LABEL [VALUE:TYPE ...]` declares typed parameters. Labels
are contiguous from zero; ValueIds are globally unique across the function.
After instructions, supply exactly one terminator, `endblock`, and eventually
`endcase`. Multiple cases may share a file. An invalid but parseable program
still receives a structure/ownership result; invalid format fails the process.

| Fixture operation | Type / actual Rust construction |
| --- | --- |
| `unit DST` | Copy Unit, `Operation::Constant(Unit)` |
| `bool DST` | Copy Bool, `Operation::Constant(Bool(true))` |
| `new DST` | Opaque Linear atom, registered `owned_rc_intrinsic(RcIntrinsic::New, Rc<Bool>)` with a fresh auxiliary Copy payload |
| `move DST SRC` | Same atom type and identity, `Operation::WidenPayload` of the identical concrete Rc type |
| `drop DST SRC` | Unit result, registered `RcIntrinsic::Release`; consumes the owner |
| `br TARGET [ARGS ...]` | `Terminator::Br` with typed block arguments |
| `cond COND YES [ARGS ...] \| NO [ARGS ...]` | `Terminator::CondBr` (both edges checked, abstract execution selects one) |
| `ret VALUE` | `Terminator::Return` with the declared result type |
| `trap` | `Terminator::Trap`, residual owners allowed |
| `exit` | `Terminator::NonReturning` with registered `IoIntrinsic::Exit` and auxiliary Copy I32 zero; residual owners allowed |

The adapter's concrete Rc type supplies a real recognized linear contract; it
uses no share/read or process operations. Rc's payload is a Copy Boolean and is
not erased from a model input: it is a fixed adapter-generated helper operand.
Reference counting and actual allocation/release behavior are outside the model.
`exit` has a fixed Copy zero argument, with no ignored linear operands. No
arbitrary intrinsic/effect is accepted, omitted, or counted as a skipped success.

The Rust helper is [`lean_ownership.rs`](../../neco-rs/neco-rs/examples/lean_ownership.rs).
It checks the subset's local scope/label restrictions, constructs actual typed
core IR, calls `verify` to distinguish structural/type errors, and then calls
`verify_owned`. It contains no replacement owner-consumption algorithm. Fixed
and generated expected outcomes are checked against both sides independently.

## Direct calls and recursive ownership

[`Ownership/Calls.lean`](Ownership/Calls.lean) extends the indivisible-owner
subset with a finite function table, typed Copy/owner parameters, a single typed
result, static function IDs, calls within blocks, and a stack of continuations.
Its CFG uses the same branches, backedges, return, trap and exit as v1.
Direct and mutual recursion are allowed without an unfolding or stack-depth bound.
Copy Unit/Bool values are abstract; branch execution remains nondeterministic.
No scalar interpreter is used to infer a recursive call's behavior.

Call arguments are selected simultaneously from the current frame. Linear
arguments retain their dynamic identities in the callee; other owners stay in
the suspended caller. A call neither retires those arguments nor invents result
identities. Normal return transfers every callee owner to its at-most-one result,
then binds that result to the caller's destination and restores its saved owners.
Static ValueIds are scoped by each activation, so recursive frames may reuse the
same names. A shared monotonic counter and retired set cover the entire stack.
Fresh operations in recursive frames therefore create distinct dynamic identities.

The invariant pairs each frame's unique live register names with its identities,
and requires all active and saved identities together to be unique, below the
counter, disjoint from unique retired identities, and jointly complete with them.
`SplitRule`, `CallSignature`, and `Rules` are declarative judgments; executable
argument selection, signature checks, and local code checking are separate.
A declaration-only view reuses the v1 structural proof with the same definitions,
edge signatures and returns. Calls receive their own exact signature checks;
ordinary source instructions are also checked in their sequential local scope.
Every function and block is checked, including continuations after a call to a
nonreturning function. There are no assumed safe external summaries.

| Theorem in `Ownership.Calls` | Guarantee |
| --- | --- |
| `signature_sound`, `checker_sound` | Accepted signatures and the entire finite table entail declarative call/local ownership rules and valid CFG targets. |
| `step_preserves` | Local operations, edges, calls and returns preserve the stack-wide identity partition and each frame's correspondence. |
| `ready_preserved`, `machine_progress` | Checked code keeps a valid continuation; it can take a step or halt. Either conditional edge is covered by preservation. |
| `checked_execution_safe` | Acceptance, a regular function entry, and any finite execution imply the invariant, continuation readiness and progress, with no separate structural safety assumptions. |
| `no_consumed_reuse`, `no_double_consumption` | No active or saved identity is retired, and retired identities never duplicate. |
| `checked_normal_return` | Reaching an entry return with an empty continuation stack transfers all remaining owners to at most one result. |
| `embed_environment`, `embed_code`, `embed_block`, `embed_step` | Embedding v1 preserves its environment, local ownership checking and resource steps. Existing v1 theorems and fixtures remain intact. |

These theorems are kernel-checked and audited by `Ownership.lean`, using the same
standard logical axioms listed above. They concern finite execution prefixes,
including arbitrarily deep recursive ones, and do not require eventual return,
termination or eventual free. Trap/exit halt the whole abstract machine and may
leave suspended owners. Actual stack allocation/overflow, calling convention,
physical memory allocation/free, FFI, indirect calls, captures/closures, exceptions,
aggregate/Rc internals, source frontend specialization/evidence SCCs and CPU/PTX
lowering are outside this extension's proof.

### Call fixtures and explicit comparison

The separate `ownership-calls 1` format uses `case NAME EXPECTED`, then one or
more `fn ID RESULT_TYPE` declarations, each with v1 block syntax and `endfn`.
Function IDs are contiguous from zero and refer to this table, including forward
and recursive references. Finish with `endcase`. The added instruction is
`call DST:TYPE FUNCTION [ARGS ...]`; other instructions and terminators are v1.
For example:

```text
ownership-calls 1
case forward_identity accept
fn 0 o
block 0 0:o
call 1:o 1 0
ret 1
endblock
endfn
fn 1 o
block 0 0:o
ret 0
endblock
endfn
endcase
```

Version/header, syntax, supported operations and types are checked strictly.
Comments and blank lines follow v1 conventions. Wrong signatures, undefined
functions/arguments and invalid local scopes report `structure`; validly typed
owner reuse/leaks report `ownership`. Unknown versions/opcodes, malformed syntax,
empty corpora or failed processes fail the comparison rather than matching two
rejections. The Rust adapter builds the full actual core IR module, declares all
function signatures before bodies, emits `Operation::Call` with the actual static
FunctionId and argument ValueIds, and invokes both production verifiers. It adds
no replacement ownership algorithm. Its block-local scope restriction and the
existing Rust/Lean unreachable-block/entry-edge differences still apply.

After `lake build`, run from the public repository root:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- check-calls \
  verification/lean/fixtures/calls.txt \
  verification/lean/.lake/build/bin/ownership-check
cargo run --offline -p neco-rs --example lean_ownership -- self-test-calls \
  verification/lean/fixtures/calls.txt \
  verification/lean/.lake/build/bin/ownership-check
```

The 30-case corpus covers saved caller owners, retransferred results, multiple
owner arguments and swaps, mixed/duplicated Copy arguments, Unit/Bool results,
fresh owners, use after call, duplicate consumption, malformed signatures and
scopes, direct/mutual/infinite recursion, fresh generation inside recursion,
reused static names across frames, CFG transfer after calls, and trapping/exiting
callees. `self-test-calls` also requires detection of wrong expectations,
divergent/missing result rows, a missing process, unsupported versions/opcodes,
truncation and empty corpora. These finite comparisons test correspondence with
Rust; their case count does not bound the formal semantics or prove Rust soundness.
Keep running the three v1 corpora, v1 self-test and fixed-seed generation check.

## Beyond bootstrap

Keep the Lean specification and proofs after self-hosting, as an independent
specification and comparison target for a self-hosted verifier. Moving proofs to
Felis requires separate decisions about its logic, termination, universe rules,
and trusted checker. This project neither implements Felis theorem checking nor
translates Lean proof terms. New operations must meet the maintenance boundary
above and update the model, premises, adapter, corpus and public guarantees together.


## Finite aggregate resource extension

[`Ownership/Resources.lean`](Ownership/Resources.lean) is a separate, finite-value
stack model. Its types are Copy, an atomic Linear owner, binary products and
binary tagged sums. Values contain dynamic owner identities; product construction
and decomposition move those identities without renaming or duplicating them.
The model permits arbitrarily large finite trees and finite execution prefixes;
the depth-64 fixture is a test parameter, not a proof or checker depth limit.
The v1 owner embeds as one atomic leaf (`embed_owner`).

`Typed` and `typeOf` separate declarative and executable value typing. `Rule`
and `check` separate declarative and executable stack typing; `CodeRule` and
`checkCode_sound` cover complete instruction sequences. `Step` and `run` separate
resource execution from its executable reference interpreter. The independent
static checker examines the full sequence even if an earlier selected sum tag
would trap. Copy projection retains the parent only when the selected field's
entire type is Copy, including every alternative of a sum.

| Theorem in `Ownership.Resources` | Guarantee |
| --- | --- |
| `typeOf_sound`, `typeOf_complete` | The executable value type and independent typing derivation agree. |
| `check_sound`, `check_complete`, `checkCode_sound` | Successful stack checking entails the independent instruction/code rules. |
| `checked_progress` | A statically accepted instruction can execute or encounters an explicit wrong-sum-tag trap. |
| `step_typing`, `runCode_typing` | Resource execution preserves the statically checked stack types. |
| `step_preserves`, `finite_prefix_safety`, `checked_run_safe` | Live leaf identities remain distinct, separated from distinct retired identities, bounded by the fresh counter and jointly complete with retired identities. |
| `checked_normal_return` | A successful regular single-result return transfers all remaining leaf rights to that result; allocated identities are either returned or retired. |
| `checked_copy_return` | A successful program checked to leave only Copy values retires every created leaf right. |
| `no_consumed_reuse`, `no_double_consumption` | No retired leaf identity becomes live again or is retired twice. |

These theorems concern the new stack semantics. They do **not** extend the
existing CFG/call acceptance theorems to aggregates, prove parser/adapter/backend
correctness, or model Rc object counts, payload callbacks, recursive nominal
schemas, process aliases, allocator failures or physical heap shells. The Copy
alternative of a Linear sum may carry no leaf right but still requires its
explicit unpack operation. Its physical shell is checked by runtime traces,
not counted as a new abstract leaf. Trap and infinite execution have no cleanup
postcondition. An atomic Rc<Bool> in the Rust adapter supplies a concrete Linear
leaf; its use does not establish a theorem about reference counting.

[`Ownership/ResourcesCfg.lean`](Ownership/ResourcesCfg.lean) additionally connects
these operations to a restricted typed stack CFG. Blocks declare the entire
input value stack; an edge transfers that complete stack without changing its
values, identities or order. Explicit stack operations perform decomposition,
Copy discard/projection and swaps before transfer. Every block is checked,
including unreachable blocks. Both targets of an abstract nondeterministic
conditional must have the exact resulting stack type. This model has no scalar
condition interpreter, calls, named SSA definitions or general edge argument
selection; it is not a translation proof from the existing v1 model or Rust IR.

`Cfg.checker_sound` derives independent `CodeRule`/`TermRule` from the executable
block/target checker. `Cfg.ready_preserved` and `Cfg.progress` preserve a typed
continuation and permit either branch, regular return, explicit trap or a
wrong-tag trap. `Cfg.checked_execution_safe` obtains entry readiness and the
resource invariant from acceptance and `start`, for any finite execution,
including unbounded backedge repetition. `Cfg.checked_normal_return` derives a
single correctly typed return value, unique returned/retired leaf rights,
separation and complete accounting. The checked `loopExample` retires an owner,
creates a fresh one and carries a reconstructed product over its backedge;
negative examples reject an invalid unused block and an edge type mismatch.
These are new stack-CFG theorems. The existing v1/call theorems remain unchanged,
and the original native correspondence adapter below covers straight-line programs.
The separate CFG adapter described below tests whole-stack block parameters and
returns, without proving a Rust translation or aggregate-call ownership model.

From published `felis-lang/`, after the explicit Lean build above:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-resources \
  verification/lean/fixtures/resources.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-resources
cargo run --offline -p neco-rs --example lean_ownership -- check-resources \
  verification/lean/fixtures/resources-depth.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-resources-depth
```

Use a new output directory each time; exclusive creation preserves previous
binaries and traces. These explicit commands need Linux x86-64, Python's standard
library and child ptrace permission. They never run as part of normal Cargo
builds/tests. The adapter builds real typed core IR, calls `verify` and
`verify_owned`, emits accepted programs through `compile_core_ir_to_elf` and
executes them with the existing `owned-memory/trace.py` observer. Every normal
case requires exit 37, exact allocation/free counts, zero live mappings and no
repeated unmap. The expected count includes both atomic Rc allocations and
Linear sum shells. Wrong-tag cases require SIGILL; their fatal leftovers are
not required to be zero. This is CPU/kernel-start API correspondence, not a
new source-language feature or libc-start/CLI guarantee.

The new space-separated format keeps both original v1 corpora unchanged:

```text
ownership-resources 1
case pair accept normal
fresh
copy
pack
unpack
discard
drop
endcase
```

`case NAME STATIC RUNTIME` expects static `accept`, `structure` or `ownership`;
accepted cases expect runtime `normal` or `trap`, rejected cases use `-`.
Names contain only ASCII letters/digits, `_` and `-`. Blank/comment lines are
ignored. Unknown headers, versions, operations, expectations, duplicate names,
empty corpora and missing `endcase` fail. Static stack shape restrictions are
checked before construction where the IR cannot represent that operation.
They are adapter scope restrictions, not proof that the general Rust verifier
would reject every out-of-subset representation.

`fresh`, `copy`, `drop`, `discard`, `swap`, `pack`, `record`, `unpack`,
`project-left`, `project-right`, `left c`, `left o`, `right c`, `right o`,
`unleft` and `unright` are the complete opcode set. The stack top is the first
operand: `pack`/`record` pop two entries into a tuple/nominal struct and `unpack`
consumes one such value into both fields. `record` has the same abstract product
rule as `pack`; the adapter preserves its distinct concrete nominal type.
The sum operand letter supplies the other variant's Copy/owner type.
Copy projection in real IR performs an ordered complete `Project` decomposition,
rebuilds the parent with `Aggregate`, then reuses the Copy field. Trying that
with a Linear field is emitted unchanged for `verify_owned` to reject.
`discard` emits no free and is accepted only for Copy values. The adapter does
not contain a replacement owner-consumption algorithm.

`self-test-resources` also detects changed expectations, divergent/missing/extra
Lean rows, missing/failed processes through the actual comparison path, and malformed
formats on both parsers. It also checks repeated space separators and rejects
unsafe names and embedded tab separators. The depth
corpus covers products, records and sums at depths 1, 2, 4, 8, 16, 32 and 64.
Its deterministic construction starts with `fresh`, repeats `copy; pack` or
`copy; record` (or `left o`) at each depth, reverses with `unpack; discard`
(or `unleft`), then `drop`. Finite correspondence and allocation observations
remain separate from kernel-checked abstract ownership safety.


## Native whole-stack CFG correspondence

[`Ownership/ResourcesCfgFormat.lean`](Ownership/ResourcesCfgFormat.lean) and the
Rust `resources_cfg.rs` adapter add a separate `ownership-resources-cfg 1`
format. The existing aggregate CFG theorems remain about binary products/sums,
atomic owners, complete stacks and abstract nondeterministic branch choices.
The new adapter builds real block parameters and passes the entire stack to each
edge in order. Both conditional edges and all blocks are checked before execution.
A native branch reads its top Bool without consuming it; `true`/`false` add a Bool,
while `copy` adds Unit. Both scalar values erase to the model's Copy leaf.
Concrete nominal record identity and Bool/Unit distinctions are enforced by the
real Rust verifier, not additional theorems of the erased model. Representable
invalid targets/edge types are emitted for that verifier to reject. Rust additionally
rejects unreachable blocks and edges to entry; this is finite correspondence,
not equivalence on all inputs.

```text
ownership-resources-cfg 1
case transfer accept o 1 1 normal
block
fresh
br 1
endblock
block o
ret
endblock
endcase
```

The case header is `case NAME CATEGORY RESULT_TYPE ALLOCATIONS RC_OBJECTS RUNTIME`.
Categories are `accept`, `structure`, `ownership`; runtime is `normal` or `trap`
for acceptance, `-` for rejection. Types use prefix syntax: `c` Unit, `b` Bool,
`o` atomic Rc<Bool>, `pAB` tuple, `rAB` nominal record, `sAB` binary sum. Thus
`pco` means `(Unit, owner)`. Prefix parsing is bounded by input length, not a
fixed value-tree depth. A `block` line lists its whole input stack (top first).
It ends with `ret`, `trap`, `br INDEX`, or `cond YES NO`, then `endblock`.
Block indexes are their zero-based list positions. Ordinary aggregate opcodes
are unchanged; the only added scalar commands are `true` and `false`.

The explicit corpus includes exclusive branches, a native backedge traversed
once before exit, mixed fields, duplicate Copy projections, illegal Linear
projections/discards, wrong tags, invalid targets/returns and an invalid unused
block. Owning scalar/product/record/sum results cross a real call boundary into
a separate type-directed observation wrapper. That wrapper consumes the result
and exits 37; it is outside the modeled function and does not extend the
aggregate model with a formal call theorem. Sum cleanup selects the actual tag,
consumes its shell once, and recursively consumes the selected finite fields.
Normal executions require the fixture's independent exact allocation/free count
and live0, plus `RC_OBJECTS` initializations/releases and zero retains. The count
observer explicitly selects the corpus's 32-byte plain Rc bodies, while its
`--allow-other-allocations` option permits the known 16-byte sum shells; this
fixture-specific size classification is not a general allocation classifier.
Wrong-tag/explicit traps and every injected allocation-site failure
must signal SIGILL, with no fatal cleanup promise.

From `felis-lang/`, after the explicit Lean build:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-resources-cfg \
  verification/lean/fixtures/resources-cfg.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-cfg
```

Use an absent output directory and Linux x86-64/Python 3/child ptrace permission.
`check-resources-cfg` runs the same correspondence and native resource checks
without the negative controls. The self-test detects wrong expectations,
divergent/missing/extra rows, missing/failed processes, malformed versions,
opcodes, names, separators, duplicates and truncation. The original four
corpora, their controls, fixed-seed generation and aggregate/depth commands
remain part of explicit verification.

## Copy-payload Rc rights and counts

[`Ownership/RcCopy.lean`](Ownership/RcCopy.lean) separates each dynamic handle
right from its object identity. Fresh creation adds one object and one right;
share transfers the original right and adds a fresh right to the same object.
Read retains the original right. Release consumes one right and decrements the
stored count; only the final release retires the object. Mathematical counts
are unbounded naturals. `Invariant` equates stored counts to **all modeled
handles** and partitions fresh rights into distinct live/retired identities.
This model has Copy-only payloads, so there are no hidden payload handles.
Copy payload data are erased; no theorem proves their numerical contents.

`Rule`/`CodeRule` are independent declarative handle-stack rules; `check`/
`checkCode` are executable static checkers. `Step` is independent operational
semantics. `checkCode_sound`, `progress`, `step_preserves`,
`checked_execution_safe` and `checked_normal_return` establish accepted-rule
soundness, instruction progress, finite-prefix count/right preservation and
complete retirement at zero-root normal completion. `no_retired_read` excludes
reading/releasing a retired object from a live handle. The checked execution
result retains the remaining independent code rule; safety is not a checker
premise. This is a separate straight-line model, not an extension of the
aggregate CFG/call acceptance theorem.

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-rc-copy \
  verification/lean/fixtures/rc-copy.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-rc-copy
```

The strict `ownership-rc-copy 1` format has `case NAME CATEGORY`, commands
`fresh`, `fresh-false`, `share`, `read`, `read-true`, `read-false`, `release`,
`swap`, and `endcase`. `fresh` stores Bool(true), `fresh-false` stores false;
explicit read assertions are independently checked by native branches (a bad
read exits 99). `read` is the true assertion for the original fixtures. Native
Share/Read return their actual `(original, new handle)`/`(original, payload)`
IR tuples, decomposed completely in field order. Only the Copy payload result
is erased in the model view; the original owner is never omitted.

The adapter calls real `verify`/`verify_owned`, then emits and runs CPU ELF.
It tests multiple shares, releases in different orders, distinguishable object
payloads, owner-return reads, fresh allocation epochs and invalid stack shapes
or remaining owners. Each accepted fixture observes exact allocation/free/live0,
all ENOMEM sites and actual count writes. The existing count observer has an
explicit `--copy-only` mode for these dedicated 32-byte Copy-Rc-only fixtures;
every allocation must be a selected shell and every free must have a complete
initialize-to-zero count trace. The ordinary callback-descriptor classifier is
unchanged by default. A callback observer reporting zero initializations is not
a successful Copy-Rc count test. `check-rc-copy` omits only the adapter's negative
controls, not native observations. Direct source APIs, arbitrary Copy payload
contents and callbacks are not proved by these finite Bool comparisons.

## Heap handle accounting boundary

[`Ownership/RcHeapAccounting.lean`](Ownership/RcHeapAccounting.lean) is an
additional **accounting model**, not a typed recursive-payload checker. Its
ledger includes both external/callback roots and handles stored in live objects;
a host map places each right in at most one object. Stored handles point to
strictly older object IDs. Fresh construction transfers selected root rights
into a new host without changing their objects' counts. Retention creates a new
root right; final release exposes stored children as callback roots without
retiring or copying their rights. `parentChild`/`exposedChild` witness the child
count remaining one before and after the parent is retired.

The preservation/finite-prefix theorems maintain exact all-handle counts and the
acyclic host relation. `live_reachable` proves every positive-count object is
reachable from an external/callback root; `zero_root_completion` permits no
unreturned roots or pending callback work. `release_decreases` uses the number
of all remaining rights, including payload rights, not a fixed recursion cap.
`root_exists`, `drop_progress` and `disposal_terminates` show that an explicit
accounting disposal of all roots can always select another root and terminates
with all objects retired. Registry permutations preserve counts and locations;
they do not change payload field order or authorize a callback to consume an
unrelated caller root.
These accounting results do not establish a mapping from typed finite payload
trees to the ledger, clone/drop callback permissions/ABI, a static payload
checker or a compiler translation. In particular, retaining a stored right in
this abstract model is not permission to read arbitrary live memory in Felis.
General recursive Rc read/destruction, opaque owner payloads, returned-value
reachability, machine overflow, allocation failure, physical frees, mutation,
cycles, Weak, process aliases, RcAlternative, arrays and CUDA remain outside
this extension's accepted-program guarantees. Public runtime recursive Rc tests
remain observations, not proofs of these missing correspondences.

## Typed heap snapshots and scoped payload operations

`PayloadTree.lean`, `TypedHeap.lean`, `HeapSnapshot.lean`,
`PayloadCallbacks.lean`, `HeapAllocation.lean`, `ScopedDisposal.lean` and
`DropEntry.lean` add a
separate finite heap boundary. A schema table contains Copy, opaque owner,
nominal Rc-schema references, binary products and binary sums. Recursive schema
references do not expand the finite value tree. Object slots contain a schema
and its ordered payload; absent slots are retired. Handles name both a right and
an object. All active/saved frames, callback temporaries and live payloads
participate in the right partition. Opaque rights use a separate identity space.

`Typed` is independent of `checkValue`; `value_sound`/`value_complete` connect
them. `TypedHeap.checker_sound`/`checker_complete` connect concrete state checking
with independent value typing, schema/field/variant correspondence, older-object
rank and unique rights. `HeapSnapshot.accepted` additionally derives the complete
all-heap accounting invariant and exact root/host correspondence from a finite
count/host vector. Live object slots must have positive counts; retired slots
must have zero. Declaring an unreferenced live slot retired only in the ledger
is rejected. No safe-state or safe-callback hypothesis replaces these checks.

A read operand must occur as a whole value in the active frame or callback
temporaries. Saved caller frames and stored children provide no implicit read
permission. `checked_read_state` derives a typed owner-return clone, the exact
all-heap retain sequence/count increments, fresh disjoint rights, unchanged old
hosts and a valid state with the clone installed as a temporary. The original
operand remains in its frame. `HeapAllocation.checked_allocate` transfers a whole
active payload into a new object, preserves typed state/count accounting and
moves existing child rights into the payload without retaining them. `allocate_matches` now establishes complete post-allocation `Matches`, including
new root, moved child hosts, unchanged old locations and live/retired slot counts.
The semantic `allocate_matches` and `read_state` preservation lemmas compose
from the source invariant without re-running the snapshot checker.

`CloneCode`/`DropCode` are a **closed abstract recipe language**. Their type checks
cover both sum alternatives. Opaque owner cloning has no recipe. The explicit
opaque drop primitive lists exactly its operand rights; no native destructor
correctness is proved. Registry checks bind distinct callback IDs, nominal schema
and both checked recipe bodies. `read_checked` connects a validated descriptor to
the owner-return operation. `dispose_exact` consumes precisely the selected
operand's leaves in field order. These recipes are not summaries accepting
arbitrary Rust/FFI functions, and no theorem translates actual Rust callback CFGs
into these recipes.

`ScopedDisposal` separately partitions accounting roots into callback pending
rights and protected caller/result rights. Acceptance of `checkScope` derives
this partition. Each release consumes a pending root and can expose only the
just-retired object's children; it preserves every protected root. The model
proves progress, finite-execution scope/count safety and termination by the
number of all remaining handles, including stored children. At completion all
roots are protected caller/result rights. Child registry order is an accounting
choice, not a proof of native payload field order. Typed payload/recipe
correspondence is not maintained through these disposal microsteps yet.
`DropEntry.start` closes the entry permission boundary: it derives pending rights
from the active frame's first whole operand and a checked drop recipe, and derives
protected roots from the actual remaining stack, saved frames and temporaries.
It rejects opaque leaves without a mapped destructor. `entry_terminates` protects
these exact roots. For the concrete drop-then-return shape, `entry_return_heap`
proves every remaining live object is reachable from the returned value's handles;
`completed_empty_retires` retires all objects when there are no protected roots.
Neither theorem covers an arbitrary typed CFG normal return.

These original results concern snapshots, individual operations and scoped
accounting. The composable subsets below extend that boundary as specified;
a combined typed clone/drop/call machine and general returned-heap theorem
remain unproved. None proves Rust/backend correctness, physical frees, callback
ABI, machine overflow or allocation failure. Existing CFG/call, Copy-Rc and
untyped accounting theorems retain their original scope.
Mutation, cycles, Weak, process/global aliases, RcAlternative, partially
initialized arrays and CUDA remain outside this extension.

### Composable operations, restricted CFG and typed drop frames

`HeapOperations.lean` adds independent `OpRule`/`CodeRule`, executable static
checks and operational `Step` for active-root allocation and owner-preserving
read. Read installs its fresh clone in the temporary list; it does not duplicate
the original owner there. An entry snapshot establishes `Valid`, exact accounting
and `Matches`; all later steps preserve these semantically. Static-rule soundness,
completeness, progress, value-type correspondence and finite-prefix safety are
kernel checked. Saved frames remain roots but are not active read operands.

`HeapCfg.lean` connects **only these two operations** to whole-context block
parameters, nondeterministic branches/backedges, trap and normal return. The
static checker validates every input context, block and both conditional targets,
including unused blocks. Read temporaries must be accounted for: normal return
requires exactly one result in one frame and no temporary. Accepted entry and
any finite execution prefix entail safety, readiness and progress. Normal return
then leaves every live object reachable from that result's actual handles.
This is not a general typed source CFG/call translation. The model has no
callback-entry/return or ordinary call instruction, scalar interpreter, native
adapter or release instruction inside this CFG subset.

`HeapRelease.lean` proves nonfinal and final leaf release with complete typed
state and `Matches` preservation. Final release removes the stored payload from
its stable object slot and transfers it once into the callback root domain.
Exact zero count excludes all remaining references to the retired slot before
type derivations are transported. Child rights keep their identities/counts;
only their hosts change. Whole-root relocation preserves the partition.

`HeapDrop.lean` runs the closed drop recipes in a typed active work frame, with
caller frames suspended separately. Copy removal, ordered pair decomposition,
selected sum decomposition, nonfinal release and final payload entry each preserve
full typed state/accounting/location and recipe alignment. Registered descriptor
schema/body identity is checked; final payload entry uses that descriptor's drop
body. Every step preserves the actual saved frames and pre-existing temporaries.
The total number of nodes in all root and stored finite payload trees strictly
decreases, proving termination without a depth or iteration cap. Executable
entry checks derive the premises and reject opaque ownership until a primitive
destructor is mapped. Completion has an empty work frame and unchanged callers.
This is an abstract recipe machine, not translation of actual Rust callback
instructions, `FunctionId`s, ABI or callback calls/returns into the model.

These extensions are built and axiom-audited by the same explicit commands above.
Their Lean examples cover mismatched schemas, opaque reads, malformed unused
blocks/edges/returns and recursive drop entry. Existing finite native fixtures
remain regressions of their original snapshot mapping; they are not native
correspondence tests for these new CFG/drop-machine steps. Ordinary Cargo paths
still require no Lean. Opaque native destructors, general call continuations and actual callback body translation remain outside the guarantees.
The separate scoped read machine below now supplies the abstract ReadFrame boundary.

### Scoped read frames and borrowed cursors

`ReadCursor.lean` gives an ordered product/variant path, independent projection
judgments and executable projection. A cursor selects a subtree of one exact
live parent object/schema. It contributes **no owning root**: a selected stored
child remains hosted in that parent. The cursor typing and host lemmas do not
make arbitrary saved values or stored children standalone read operands.

`ReadFrame.lean` moves the whole active Rc operand once into its own read frame
and suspends the caller's remaining stack. The closed `CloneCode` recipe checks
both sum alternatives before execution, even though only the selected variant
executes. Independent `TaskRule`/`CodeRule` and executable `checkTask`/`checkCode`
account for the clone work stack and assembly continuations. `Step` separately
performs field/variant cursor selection, one Copy/retain leaf at a time, and
ordered product/sum reconstruction. Only retain creates fresh rights. No step
checks its destination snapshot or treats an arbitrary native callback as safe.

`step_safe`, `ready_preserved`, `execution_ready` and `terminates` prove full
type/count/host/right-partition preservation, readiness/progress and termination
from one accepted entry snapshot and the recipe check. The strictly decreasing
measure is the finite recipe/work-continuation size; no heap-schema unfolding,
value-depth or iteration cap is used. The whole parent frame, saved callers,
object slots/payloads and schema table are frozen throughout the read. Existing
right hosts stay unchanged. New cloned rights become temporary roots.

An independent big-step `Meaning` relates the work continuation to `CloneRule`.
`clone_result` proves that **every** completed execution returns the exact selected
clone tree with its ordered fields, selected variant and fresh-right sequence.
`normal_counts` gives each object's initial count plus exactly its occurrences
in the selected payload, including stored and saved rights in the initial count.
`checked_returns` combines executable entry acceptance, terminating microsteps
and safe owner-return: the original owner and clone enter the caller's pair,
with original temporaries/callers and object payloads preserved.

Kernel-checked examples cover recursive selected Rc fields, mismatched nominal
schemas, invalid selected paths, invalid inactive variants, malformed assembly,
wrong descriptor IDs and a forbidden stored-child entry. A two-field product
uses equal field types but distinct objects, with a saved caller sharing one
object and a pre-existing temporary. Its execution verifies field order, fresh
rights 4/5, counts 3/2/1 and unchanged old hosts. These numeric identities belong
to this abstract example, not native callback IDs.

This is a **scoped abstract read machine**. It is not connected to `HeapCfg`,
`HeapDrop`, ordinary calls or actual Rust callback SSA. `checked_returns` returns
a safe caller pair; it is not the general source-CFG returned-heap theorem.
The descriptor check binds an abstract clone recipe/schema/ID pair, not actual
`FunctionId` bodies or ABI. Opaque payload cloning has no recipe and is rejected;
Copy data contents are erased. There is no new native format or adapter for
these steps. Existing snapshot/native fixtures retain their original mapping
and are regressions, not native translation evidence for `ReadFrame`.
The same explicit `lake build` and axiom audit check all these results. Normal
Rust/Cargo paths still require no Lean and the public runtime/ABI is unchanged.

### Explicit snapshot/native correspondence

After `lake build`, from published `felis-lang/`:

```sh
cargo run --offline -p neco-rs --example lean_ownership -- self-test-typed-heap \
  verification/lean/fixtures/typed-heap.txt \
  verification/lean/.lake/build/bin/ownership-check /tmp/ownership-typed-heap
```

The output directory must be absent. Linux x86-64, Python 3 standard library and
child ptrace permission are required. `check-typed-heap` omits the negative
controls. Normal Cargo tests/builds never start Lean. Keep all original explicit
corpus commands above as regressions.

The strict `ownership-typed-heap 1` format validates concrete snapshots. The
small complete [probe](fixtures/typed-heap-probe.txt) shows the sections; the
[corpus](fixtures/typed-heap.txt) supplies independent acceptance and native count
expectations. Type tokens are prefix `c`, `o`, `r SCHEMA`, `p A B`, `s A B`.
Values are `c`, `o RIGHT`, `r SCHEMA RIGHT OBJECT`, `p A B`, `l OTHER_TYPE VALUE`,
`q OTHER_TYPE VALUE`. Object and frame indexes follow file order. `retired` is an
absent object slot; host `-` denotes a root. Complete right retirement/fresh
counter and count vectors are explicit. Unknown versions/sections/tokens,
trailing tree tokens, missing terminators, unsafe/duplicate names, empty corpora
and malformed numbers fail. Repeated spaces are allowed; embedded tabs are not.
`native ALLOCATIONS INITIALIZES RETAINS RELEASES` and one `oom` token per allocation
site are explicit expectations, not inferred test results.

Accepted native cases cover nominal schemas with identical layouts, multiple
rights to one object, mixed Copy/Rc fields, finite recursive/mutually recursive
payloads, depth-32 products, selected sums, protected saved roots and callback
temporaries. The builder uses actual `RcNew/Share/Read/Release`, generated
`owned_payload_functions`, complete projections/variant unpacking and both real
Rust verifiers. Each nominal schema maps to a distinct native one-field Struct
whose field zero holds the modeled payload; products/sums preserve field/variant
order. Copy is native Unit, so data contents are erased. Heap construction uses
older objects, creates all claimed rights via real shares, then reads each
external Rc leaf once, disposes the cloned payload and releases its returned
owner. Saved frames are constructed/observed as separate roots, not a formal
native call-stack translation.

Normal native runs require exit37, exact allocations/frees/live0 and all expected
Rc initialization/retain/release writes. Descriptor observer candidate sizes are
computed only for this Unit/product/sum/Rc ABI (`8*(payload_words+3)`); both code
pointers and count writes remain required. Copy Unit Rc bodies are 24 bytes;
this job does not use the Copy-only observer mode. Every allocation-site ENOMEM
must reach the declared `sigill` or `exit101`, with attempts==site and
allocations==site-1. These modules use the default `HeapSyscallFailure::Trap`, so
this corpus declares SIGILL for all sites, including ADT shells. Source programs
that select Exit(101) retain their separate contract. Fatal cleanup is not
required. Address reuse is handled by the observer's allocation epochs.

Rejected snapshots exercise the Lean checker only and make no Rust-rejection
claim. Self-tests additionally require rejection of a wrong nominal clone
callback by the real Rust verifier, wrong snapshot expectations/counts/ENOMEM
results, missing/failed processes, missing/extra/divergent rows and malformed
formats in both parsers. These finite observations do not establish native
callback-body/typed-CFG translation or per-object schema-to-address correspondence.
