# Compiler IR

The Rust bootstrap has an independent `neco_rs::core_ir` model, builder,
verifier, deterministic text dump, and a CPU backend for scalar and aggregate
common IR. `neco_rs::compile_core_ir_to_elf(&verified, entry)` emits a Linux
x86-64 ELF from `VerifiedModule`; the entry must be a CPU function with no
parameters and an i32 result. This API is separate from source compilation.

Normal source compilation uses checked source to generate common IR and explicit
static/PTX artifacts. `compile_path_to_elf` and CLI build/run/test share this
pipeline, including entry selection, ordered imports, type/effect/ownership
checking, `verify` and `verify_owned`, manifest startup/SONAME selection, and
direct native ELF emission. There is no legacy fallback or per-source dispatch.
PTX bodies use the same checked-source SSA/CFG generator as CPU functions and
are emitted by `codegen/ptx.rs` after common verification; `.neco/<function>.ptx` contains
the compiled bytes without the physical trailing NUL used for CUDA embedding.
ELF generation and verification complete before output files are published.
Filesystem writes retain their ordinary IO error boundary and are not a
transaction across the ELF and PTX files.

CPU `#return` is a checked statement with an operand and no normal continuation.
Function-result edges join separately from nested loop break/backedge edges,
including inline calls. The normal-result shape equations and owner-result ABI
analysis join explicit returns with fallthrough before emission. SSA uses the
existing typed branch/result join and final `Return` terminator; both verifiers
still run. Type/Kind result edges carry frontend evidence and effect completion,
without a runtime Type value. Deferred scalar evaluation is disabled for syntax
containing return so it cannot move a control transfer past its source position.
The existing Lean single-function core subset is unchanged: these source frontend
and inline translation steps have no new formal correctness claim.

Metadata-bearing struct fields stay in frontend handles while the runtime
nominal layout contains only runtime fields. Global Array/Rc/ADT aliases,
ordered initialization, dynamic captures, mixed payload graphs, finite recursive
callbacks and owner-return masks use the same checked pipeline. Owning function
results are analyzed before body emission even with ordinary owning parameters;
a reconstructed payload graph in a loop can change the return ABI.

The cutover adopts correctly matching nested Copy constructors and the normal
Array/Rc recursive capture ABI. Complete legacy diagnostic/input parity is not
a prerequisite. General metadata/value classification, higher-kind support and
additional CUDA lifetimes remain limited and are developed on this pipeline.
The legacy CPU IR, effect values, typed expression trees, source slot lowering
and emitter have been physically removed, including their test-only variants.
Source tests use checked lowering and verified common IR. PTX declaration and syntax validation remain independent of CPU storage;
value and control-flow lowering are shared.
The CPU backend still assigns SSA values to per-function machine stack frames.

A local value with the same name as a compiled PTX binding shadows that binding.
Artifact publication still emits the compiled kernel. Checked unreachable values
after an exiting match or inside a terminating arm are omitted at runtime;
source type and ownership checking still covers them. Existing direct-exit,
loop-tail and statement/control syntax restrictions remain separate.

### Common IR CPU backend

The backend supports the common IR CPU scalar constants, numeric operations,
comparisons, conversions and sqrt, unit, nested tuples, nominal structs,
direct calls (including recursion), `Br`, `CondBr`, `Return`, and internal
CPU-local allocation/load/store. Instructions execute in their listed order;
loads save their results in SSA storage at that point.

SSA scalar leaves have separate qword stack slots in a CPU-only frame descriptor;
loads and stores retain their scalar widths. Aggregate values are flattened
only at this backend boundary, retaining their common IR types. Unit and empty
aggregates consume no ABI words. Every call allocates a separate stack frame
and uses the existing hidden return-buffer ABI. Each function now has its own
frame layout and size, so recursion does not reserve the sum of every function's
slots. Slot reuse and register allocation remain future optimizations.

Blocks are placed directly and their jumps patched, without reconstructing
structured if/loop trees. Edge arguments first copy into independent temporary
slots, then into destination parameters. Conditional edges perform only the
selected copies, including when both edges have the same destination. Internal
local regions use contiguous qword storage per scalar leaf, with a distinct
address even for an empty value. This internal layout is not an external ABI.
The verifier's existing provenance limitations described below still apply.

Integer add/subtract/multiply/xor at 32 and 64 bits can use a frame-memory
operand directly. Adjacent arithmetic results with exactly one use can remain
in EAX/RAX; subtraction preserves operand order. Other widths and operations
retain the ordinary materialized path. These emission choices do not change
IR, stack layouts, ownership operations or trap ordering. See the
[CPU benchmark notes](../tests/cpu-runtime-benchmarks/README.md#frame-source-integer-arithmetic)
for their measured tradeoff and native regressions.

The backend emits scalar machine instructions directly from typed SSA operands.
It has no dependency on `ir::LoweredProgram`, the old operation or expression
trees, AST values, or `effect::Value`. The frame prologue, jump patching, ELF
container, and hidden return-buffer ABI are reused. Calls identify functions
by `FunctionId`; aggregates are flattened only into backend storage and ABI
words. Array/ArrayVL owners, immutable LeakBox handles and explicit Rc handles with
Copy payloads and nominal recursive Rc callbacks are also supported. Typed
kernel IO and its non-returning exits are supported; static data needs the
internal artifact-table API. Arbitrary heap/global references, external/legacy
intrinsic contracts and modules containing PTX functions remain unsupported.
This API neither invokes source lowering nor falls back to the old CPU path.
This public API emits kernel-start ELF. The internal image/artifact boundary
also supports libc-start, selected libraries, static data, owned argv copies and
embedded PTX; normal source compilation uses that artifact boundary.

## Model and consumer boundary

`Module` contains ordered type, constant, intrinsic, and function tables.
`FunctionId`, `TypeId`, `ConstantId`, and `IntrinsicId` are distinct index types.
`BlockId`, `ValueId`, and `RegionId` additionally carry their owning `FunctionId`.
They identify objects inside one module; IDs must not be transferred between
modules. Table order, rather than hashes or addresses, determines dump order.

A function has a signature, target, entry block, local regions, and blocks.
Its entry parameters are exactly its function parameters. An ordinary branch
cannot target entry. Loops use separate headers. Every reachable block ends in
one `Br`, `CondBr`, `Return`, or `NonReturning` terminator. Completed modules
cannot contain unreachable blocks. Source validation of unselected branches
must happen before a future lowering pass removes those blocks.

Block parameters and instruction results are SSA values. Each is defined once
and dominates every use; instruction operands must already be defined at their
position. Edges pass typed arguments simultaneously, so `br header(next, b, a)`
implements a swap without sequential overwrite. The IR has no separate phi,
implicit mutable value slots, `undef`, indirect call, or function-value type.
Instructions execute in listed order, including loads and initialization.

`FunctionBuilder` can create unfinished blocks, allocate value IDs, add local
regions, append instructions, and terminate blocks. Builder errors reject
foreign block IDs, appending after termination, and duplicate termination.
The public model remains editable for future lowering and transformations;
construction alone is not proof of validity.

`verify(&module)` returns either a structured internal `Diagnostic` or an
immutable `VerifiedModule<'_>`. New backend entrances must accept that wrapper.
It cannot be constructed by consumers, and its borrow prevents mutation while
it is used. Any later edit requires verification again. Compile-fail doctests
exercise both restrictions. The checked source SSA generator and normal common IR CPU
and PTX backends use this boundary. A diagnostic carries its category, function, block, instruction
index where applicable, and an `Origin`. Origins contain either an optional
source file/line/column or a generated operation label; function identity is
retained separately. These are invalid-IR diagnostics, not user type errors.
Verification reports the first error and does not repair invalid input.

## Source provenance

The optional [source provenance interface](source-provenance.md) retains source
snapshots, UTF-8 byte ranges, checked context/node identities and IR origins.
`VerifiedModule::dump_with_origins()` validates and displays this separate
metadata without changing the ordinary dump. CPU builds can request a v1 JSON
range sidecar bound to the finalized ELF SHA-256. The linked guide documents
coordinates, Rust AST changes, token granularity, generated/missing positions,
startup modes, sidecar schema and publication failures. Source metadata is not
a new proof or a change to either IR verifier's executable acceptance rules.

## Types, instructions, and resources

Use `Module::intern_type` for canonical types. Duplicate structural entries,
conflicting nominal struct names, missing type IDs, malformed resource argument
counts, and inline aggregate cycles are rejected. References and resource
handles can break recursive type cycles. Struct names are qualified declaration
identities; distinct names remain distinct even with identical fields.
`Tuple([])`, unit, single-element tuples, nested tuples, and empty nominal
structs remain different types. A later physical layout may omit zero-sized
components without deleting them from IR types.

Scalar types are unit, bool, i32, i64, u8, and f32. Constants retain exact f32
bits, including signed zero and NaN payloads. Aggregate construction and
projection preserve their declared tuple/struct types. Instructions also
include numeric operations, numeric conversion, CPU and PTX i32/f32 bit reinterpretation,
direct calls, initialized local allocation, loads, stores, and registered
intrinsic calls. Even stores produce
a typed unit value; non-returning operations instead occupy a terminator and
produce no value.

The internal IR can represent references with pointee type, read-only/read-write
permission, and an explicit `CpuLocal`, `CpuHeap`, or `PtxGlobal` address space.
Loads return the pointee; stores require write permission and an exactly matching
value. These are compiler-level pointers, not Felis source types. Device pointers
held by the typed source CUDA shims use linear `ArrayVlPtx` resources with a
concrete element type on the host. Device bodies use distinct linear
`DeviceView` resources, each with one scalar element type. Neither capability
implicitly converts into a host load/store pointer. Legacy `CudaDevicePtr`
remains a distinct IR kind.

Resource types distinguish fixed arrays (including length), ArrayVL,
ArrayVLPTX, DeviceView, PathBuf, nominal ADT and explicit RC handles with resolved type arguments,
and CUDA device/context/module/function/device-pointer handles. Array types
require one element type; PathBuf and CUDA handles take no type arguments.
These types provide transport for existing values. They do not broaden the
source language's accepted tuples, loop states, ownership rules, or local
storage. In particular, the current CPU alloca support for ADT/RC and ordinary
struct storage can be represented without erasing their types to i64.

Intrinsic declarations have a namespace (`LinuxIo`, `PathBuf`, `Array`, `LeakBox`, `Rc`,
`Cuda`, or `Ptx`), name, concrete signature, allowed targets, effect flags, and
declaration constraints for array elements and reference permissions/address
spaces. A call refers to an `IntrinsicId`, never an unchecked string. Duplicate
namespace/name declarations, unknown IDs, bad signatures, incompatible targets,
and malformed constraints are rejected. Each concrete typed specialization
needs its own declaration/name; this is not a new generic mechanism. The table
is populated by clients; this stage does not port the old runtime operations
or add a complete builtin catalog.

Memory read/write, allocation, external action, and non-returning flags are
separate from source `#with IO` / `#with PTX`. Direct calls currently have
conservative memory/allocation/external effects. Intrinsic authors must use
conservative flags when effects cannot be precisely identified. Even a pure
call is not assumed to terminate. `non_returning = false` means the operation
can return, not that it must return. No elimination or motion may be inferred
from the absence of memory effects: arithmetic can trap and calls can diverge.
A non-returning intrinsic is legal only as a terminator; ordinary unit returns
remain ordinary returns.

## Process descriptor aliases

`ProcessAlias { payload }` is a CPU-only Copy descriptor snapshot of a supported
array, Rc or nominal ADT resource graph. Ordinary resource types remain Linear.
`ProcessBind` consumes a unique owner once and transfers its descriptor into this
explicit lifetime. An alias does not promise that its body remains live after an
explicit free. The verifier rejects unsupported payloads, aliases passed as
ordinary owners, and projections that recreate a unique owner.

`ProcessArray` retains the concrete registered array contract. Len/get/set and
prefix checks preserve the original alias; clone produces an independent Linear
owner, and resize returns a fresh Linear owner after freeing the old body.
`ProcessIo` returns the same byte-array alias and signed count on success, error,
short transfer or EOF. PathBuf open likewise returns the same path descriptor
with its typed file descriptor after the existing length/capacity/NUL check. These operations are CPU-only and contain no source
reference or metadata representation.

`ProcessRcShare` returns the original alias and one newly retained Linear share.
`ProcessRcRead` returns the alias and the actual clone callback's ordinary payload.
`ProcessRcRelease` decrements the same body and invokes the checked drop callback
only on its final release. Callback FunctionIds and complete signatures are
verified. `ProcessVariantTagAt` checks nested tags while preserving the root
snapshot; `ProcessVariantUnpack` frees the selected shell and returns descriptor
snapshots for its owning fields. `ProcessVariant` reconstructs a process shell
from descriptor fields, explicitly transferring any fresh sibling fields into
that lifetime. It does not clone a global's array body.

`ProcessShape { payload, fields }` records an original tuple/nominal struct type
and the exact runtime type of each field. `ProcessAggregate` consumes fresh
fields; `ProcessProject` preserves their individual ownership. A tuple containing
an alias and a fresh array therefore remains Linear until completely decomposed.
The owned verifier requires consecutive, ordered projections and rejects double
consumption of its fresh sibling. Array, Rc and byte-IO result tuples use the
same field graph without erasing the original source identity.

The checked frontend solves descriptor masks over its already prepared concrete
function/loop graph before registering recursive signatures and loop headers.
Specializations retain declaring identity, concrete type arguments, call purpose
and actual parameter masks. Parameters shadow captures; local dynamic bindings
retain the existing capture demand. Mixed branch/loop edges explicitly transfer
only fields that must become aliases. Ordinary fields stay Linear. Analysis is
local to one compilation, with deterministic traversal and no source depth cap,
library-name shortcut or legacy-operation admission adapter.

Owning Rc resources retain their qualified kind and actual payload TypeId.
`OwnedAdt { payload, variants }` retains the original nominal ADT identity and
all variants' actual field types. Newly allocated shells stay Linear even when
all their fields are descriptor aliases. Construction, tag inspection, complete
unpack, calls and read/share/release retain this graph. PathBuf open returns its
same newly owning shell when that shell contains a global byte descriptor.

Clone callbacks receive scoped views of the actual graph. They retain alias Rc
children into ordinary owning handles, clone arrays into independent bodies,
and reconstruct ADTs in newly owned shells. Retaining a nested Rc preserves its
internal mask. Drop callbacks take the actual field types and use ordinary or
process release/free as required. The verifier checks the clone result graph
coinductively, callback signatures and targets, and all owner returns. Source
identity comparison classifies types; it emits no cast from aliases to owners.
`WidenPayload` preserves an owning shell or process descriptor while widening
child masks at a join. It neither narrows descriptors into unique children nor
changes physical payloads or cleanup obligations.

Recursive result analysis reserves nominal shell graphs before body traversal.
Constructor masks update those finite graphs; convergence includes type-table
updates as well as result IDs. Cyclic unions reserve their result before visiting
children and reuse an existing exact least mask union on subsequent passes.
Owner argument recursion, distinct recursive masks, loops and global parents
have old/new execution tests. Callback generation likewise registers signatures
before bodies and preserves finite cyclic type identities.

`ProcessCuda` connects registered ToDevice/FromDevice shims to a process host
array descriptor and an ordinary Linear device owner. The returned tuple keeps
that exact host alias, device owner and Driver status. Its CPU target, effects,
canonical declaration and result fields are checked; other CUDA operations and
device aliases require their own contracts. No new device ownership classification
is implied. The backend uses the existing physical transfer shim and private
output cells. Mock tests check host pointer identity, all four element widths,
short/zero transfers, Driver failure, bounds traps and device cleanup. A typed
GPU launch also executes with a global host descriptor.

Checked numeric comparisons accept pure source calls and descriptor-code
operands, and i32/i64/u8/f32 arithmetic uses the same checked pure argument
rules. The old expression-only width restrictions are removed. Concrete Linear
ADT nested patterns decompose returned owners and release their fields using
verified nominal tag paths, including process-alias children. Unresolved generic
pattern identity still has checker limits. Bare zero-argument function names
produce their checked results without requiring an import. Bare/grouped function
statements and grouped/bare function bindings with `<-` use the same declaration
and effect phase as their direct calls. Pure non-unit function statements and
literal/local/scalar-builtin `<-` roots retain their recorded restrictions. IO in pure call arguments remains rejected;
these acceptance extensions do not bypass type/effect/ownership checking.
Grouped global paths use the same checked identity and descriptor snapshot.
Checked bool constants respect local/parameter/pattern bindings. Bool-named
imports also retain their ordered initialization and capture phase: before the
binding exists the path has its builtin literal value, and afterward a callee
receives the caller's Copy snapshot. Only the registered Bool literal captures
have that builtin meaning before initialization; other missing captures remain
errors. This does not classify every metadata or nominal binding graph.

Metadata Type results stay in frontend handles. A binding/wildcard match over
frontend data selects its first arm without runtime metadata storage; unused
scalar scrutinees stay deferred, while body effects execute normally. All arms
remain source checked. Runtime demand excludes later arms of these unconditional
frontend matches when preparing specializations and resource result graphs.
Nominal ADTs retain their runtime dispatch/storage rules; unresolved generic
scrutinees are not assumed to have a frontend representation. Recursive metadata
aggregate/value classification remains incomplete. Nested Copy ADT constructors
select the matching arm, including stored and inline values. A previously
accepted legacy case selected its fallback because a stored child wrapper did
not match the nested constructor; the normal pipeline now selects the nested
arm. Nested-only and shallow two-stage matches return the bound field normally.
The backend receives only verified typed core IR and explicit artifacts. Descriptor
snapshots copy existing words; source local ownership checks remain independent.

Heap-shell syscall failure is an explicit module contract, `HeapSyscallFailure`.
Its default is `Trap`, preserving the independent common-IR API. Checked source
modules select `Exit(101)` for Rc/ADT shells and immortal LeakBox payloads, matching
the existing source allocator and shell-unmap error boundary. Array contracts
retain their separate SIGILL failure behavior. Ptrace tests compare allocation
failure at every site, including the mappings retained at fatal exit; those
retained mappings are not a normal-cleanup guarantee.

## Local regions and ownership limits

A region declaration records its type and lexical `Origin`. One static
`LocalAllocInit` site initializes it exactly once each time that instruction
executes and produces an internal CPU-local reference. Allocation has allocation
and write effects. Source Felis has no `#alloca` form.

Branches, returns, and non-returning exits explicitly list regions whose
lifetimes end. Verification tracks live region sets through the reachable CFG:
all incoming sets at a join must agree, an end must name a live region only
once, and function exits must end all live regions. A backedge must end the
previous instance before reexecuting its allocation site. This does not assign
physical slots or conflate distinct dynamic allocations. Non-returning
arguments are evaluated before their exit lifetime boundaries.

The verifier rejects direct uses of an allocation result after its explicit
end and passing that result across the edge ending its region. This is not a
general borrow checker: provenance through block parameters, aggregate fields,
loads, calls, or arbitrary aliases remains an IR verifier limitation. Source
ownership is checked separately before lowering. IR transformations must
preserve provenance and explicit lifetime boundaries. Passing an SSA resource
handle does not duplicate the resource body; retain, release, and allocation
operations remain explicit.

## Numerical contract and existing target differences

`Target::Cpu` implies `NumericProfile::X86Sse`; `Target::Ptx` implies
`NumericProfile::PtxRn`. Every numeric operation inherits its function's
profile, and calls cannot cross targets. The following allowed combinations
are implemented by `BinaryOp::allows`, `comparison_allowed`, and
`conversion_allowed`, rather than inferred from a generic numeric type.

| Operation | CPU | PTX |
| --- | --- | --- |
| Add, subtract, multiply, divide | i32, i64, u32, u64, u8, f32 | i32, i64, u32, u64, f32 |
| Remainder | i32, i64, u32, u64, u8 | i32, u32, u64 |
| XOR, left shift, logical right shift | i32, i64, u32, u64 | i32, i64, u32, u64 |
| Eq, Lt, Le, Gt, Ge | i32, i64, u32, u64, u8, f32 | i32, u32, u64, f32 |
| Square root | f32 | f32 |
| Conversion | existing i32/i64/u8/f32 pairs; u32/u64 ↔ other integer types | i32 ↔ f32; u32/u64 ↔ other integer types |

`Type::U32/U64` and `Constant::U32(u32)/U64(u64)` preserve unsigned type
identity and all value bits. The parser preserves digit spelling; checked source
parses u64 directly without an i64 or f32 intermediate. The shared verifier,
container element contracts, layout and typed CUDA pack checks retain this
identity. u32/u64 allow all eight integer binary operations and all comparisons
on both targets, plus the fourteen distinct integer conversion pairs involving
these types. Unsigned/f32 and identity conversions are rejected before emission.

Unsigned arithmetic wraps at 32/64 bits, comparisons and division are unsigned,
and shift counts are masked to 31/63 on CPU/PTX. CPU emits zero-checked `div`
with fatal exit 101, while PTX emits a zero predicate and `trap` before unsigned
`div/rem`. Their IR effects include `may_trap`. Both backends preserve low bits
when narrowing, bit patterns when changing same-width signedness, zero extension
for unsigned widening and sign extension for signed widening. PTX uses unsigned
arithmetic/comparisons and explicit count normalization. Its signed-i32 to u64
conversion sign extends to a signed 64-bit pattern before interpretation.
No constant folder is introduced, so neither overflow nor division faults are
replaced by host-language values. This extends the existing numeric profiles
without changing the signed/u8/f32 exceptional contracts below.

The i64 bit operations act on all 64 bits. Left shift discards high bits and
right shift fills with zeros, including for negative values. Both targets use
`count & 63`: counts 0, 64 and 128 leave the input unchanged, and -1 shifts by
63. Literal operands and runtime operands use the same operations; the current
compiler does not fold scalar arithmetic. No signed-overflow assumptions or
arithmetic right shifts are introduced. Existing i32 target-specific shift
behavior is unchanged.

This table reflects the implemented emitter capabilities. The verifier rejects,
for example, f32 bit operations and PTX
u8 arithmetic. Boolean branch conditions use bool without numeric coercion.

| Area | X86Sse emitted behavior | PtxRn emitted behavior and migration constraint |
| --- | --- | --- |
| Integer width and overflow | 32/64-bit add/sub/multiply retain the low width; u8 operations truncate to 8 bits | `add/sub.s32/s64`, `mul.lo.s32/s64`; retain widths, do not attach no-overflow assumptions |
| Division/remainder | signed `idiv` for i32/i64; unsigned division for u8 | `div.s32/s64`, `rem.s32`; zero divisors and signed MIN / -1 must retain profile-specific behavior; no shared folding rule is established |
| Shifts | i32 `shl/shr` by CL, logical right shift; hardware masks the count | `shl.b32`, `shr.u32`; out-of-range counts must not inherit the x86 masking rule without PTX-specific validation |
| i64 bit operations | 64-bit XOR and `shl/shr` by CL; count masked to its low 6 bits | `xor.b64`, `shl.b64`, `shr.u64`; `and.b64` with 63 then `cvt.u32.u64` supplies the count |
| Integer comparison | signed i32/i64, unsigned u8 | signed i32 comparisons; i64/u8 comparison is not currently emitted |
| Integer conversion | i32→i64 sign extends, u8 widens unsigned, narrowing retains low bits | i32↔f32 and integer conversion pairs involving u32/u64 |
| f32 arithmetic/sqrt | scalar SSE add/sub/mul/div/sqrt, current MXCSR behavior | explicit `.rn.f32` instructions; preserve rounding and operation order, no fusion or fast-math |
| Float/integer conversion | `cvtsi2ss`; `cvttss2si` truncation, followed by low-byte extraction for u8 | `cvt.rn.f32.s32`, `cvt.rzi.s32.f32`; out-of-range and NaN results are profile-dependent and not established as a common contract |
| f32 comparison | `ucomiss` plus unsigned condition codes, with no separate parity check | `setp.eq/le/lt/ge/gt.f32`; do not replace either profile with a shared host-language comparison |
| f32 bits | literal bits moved unchanged; SSE operations can change NaN payloads | literal bits emitted unchanged; no guarantee of CPU/PTX NaN payload or signed-zero result agreement |

The independent CPU implementation is in
[`codegen/common_ir.rs`](../neco-rs/neco-rs-codegen/src/common_ir.rs).
The source CPU profile it preserves is documented by
[the backend crate](../neco-rs/neco-rs-codegen/src/lib.rs)
(`emit_i32_expr_to_eax`, `emit_i64_expr_to_rax`, `emit_u8_expr_to_eax`,
`emit_f32_expr_to_xmm0`, and `f32_true_jump_opcode`) and
[`codegen/ptx.rs`](../neco-rs/neco-rs-codegen/src/ptx.rs)
(`binary`, conversion and comparison emission).
In particular, inspecting the CPU comparison sequence indicates unordered NaN
comparisons can select Eq/Lt/Le differently from PTX ordered comparisons.
The `common_ir_cpu` execution tests now confirm unordered Eq/Lt/Le as true
and Gt/Ge as false for this CPU profile. This is not permission to change
existing behavior or a CPU/PTX equivalence guarantee.

Existing `i32-ops`, `i64-ops`, `u8-ops`, `f32-ops`, and `primitive-conversions`
fixtures cover ordinary values. PTX generation and the existing optional CUDA
if/loop fixtures cover further numeric behavior, but they do not establish a
complete boundary contract for all operations. Common IR CPU tests additionally
cover selected division traps and subnormal arithmetic. Conversion range
boundaries, floating-point environment changes, and CPU/PTX agreement still
require further targeted verification.

CPU `Bitcast` accepts exactly i32→f32 and f32→i32, with no rounding or
floating-point arithmetic. It preserves every bit, including signed zero,
subnormals, infinities, and signaling/quiet NaN payloads. It is separate from
`Convert` and currently rejected for PTX. CPU tests compare the reinterpreted
i32 bits after aggregate calls and local storage, so they do not rely on NaN
float equality. Selected zero division and MIN/−1 signed division/remainder
produce SIGFPE; unselected division remains unexecuted. Subnormal arithmetic
is tested under the generated process's initial floating-point environment;
changes to MXCSR and GPU equivalence are not covered. This stage has no common
constant folder and treats these unresolved cases as profile-specific. It
introduces no undefined-behavior assumption or CPU/GPU bit-equality promise.

## Inspection and verification

`VerifiedModule::dump()` prints ordered type/constant/declaration tables,
function signatures and profiles, region origins, typed values, instructions,
and branch arguments/end lists. Strings are escaped and f32 constants print
hex bits. This is an internal debugging format, not a parser input, persistent
cache, stable serialization, or versioned public ABI.

The `core_ir` tests build branches, swapping loops, direct calls, nested and
single-element tuples, nominal/empty structs, local memory, device references,
and typed intrinsics. Negative tests cover ID ownership, definition order,
dominance, signatures, reachability, lifetimes, permissions, targets, and
non-returning boundaries. No AST or `effect::Value` is needed. The workspace
suite compiles and executes fixtures through the normal checked source path.

From the public repository root:

```sh
cargo test --workspace --offline --target-dir /tmp/felis-common-ir-target -- --test-threads=1
cargo fmt --all -- --check
```

The workspace tests check existing generated sources and independent references.
CPU and PTX source compilation use this boundary. The PTX-only tests below
distinguish verified generation from CUDA execution.

## Owned verification and memory contracts

`verify_owned(&module)` first performs the normal SSA/type/region verification,
then returns a distinct immutable `OwnedVerifiedModule`. `verify` alone does not
promise linear ownership. The CPU backend additionally runs `verify_owned` before
emission, including when its caller supplies only a `VerifiedModule`. Resource
values are linear; tuples and structs are
linear when any component is linear. Legacy `ResourceKind::Adt` handles remain
conservatively linear. The concrete `Type::Adt` model derives Copy/linear
classification from all declared variant fields. Reference types cannot contain an owned resource.

Every linear operand transfers ownership. A normal return consumes the returned
owner and must leave none behind. Owners crossing blocks must be explicit edge
arguments; each outgoing edge is checked independently, including loop backedges.
This permits exclusive branch transfers and simultaneous state swaps, while
rejecting repeated arguments, missing transfers, and double consumption.

The independent [Lean ownership model](../verification/lean/README.md) proves
checker soundness and identity safety/progress for finite execution prefixes of
a small Copy/indivisible-owner CFG subset, including branches and backedges.
For its block-local SSA subset, structural checker acceptance now entails
independent declarative typing, target owner arity, and unique definitions. Together
with ownership acceptance this establishes safety/progress from the regular entry
without separate structural premises; execution must follow the model's semantics.
General cross-block dominance, scalar semantics, and parser correctness remain
outside the proof. Shared fixtures compare its executable checker with this Rust
verifier; they do not prove Rust soundness or equivalence on every input (Rust
also rejects unreachable blocks and branches to entry).
The separate direct-call extension adds a finite typed function table and
frame-scoped call/return semantics, including direct and mutual recursion.
Its kernel-checked acceptance theorem establishes stack-wide identity separation,
continued progress and complete owner transfer at normal entry return for any
finite execution prefix. Saved caller owners remain distinct from callee owners;
recursive frames may reuse static ValueIds while sharing the dynamic identity
counter. Trap/exit may leave saved owners, and infinite execution need not free.
The CFG and call models exclude aggregate decomposition, Rc refcounts/process aliases,
allocation failure, FFI/indirect calls/captures, actual stack overflow/ABI, and
CPU/PTX lowering, and do not establish physical memory safety or actual leak
freedom. Dedicated multi-function fixtures exercise actual `Operation::Call`
through both Rust verifiers; this remains finite correspondence testing, not a
proof of Rust soundness. Normal Cargo builds/tests never require Lean.

The separate Lean finite aggregate model adds binary products/sums, Copy-only
projection and atomic owner leaves. Its static instruction checker and executable
resource semantics have independent declarative rules. Kernel-checked finite
prefix preservation accounts for every fresh leaf identity as live or retired;
regular Copy-result completion leaves no live leaf right. A wrong selected sum
tag remains a runtime trap after static acceptance. These stack-model results do
not extend the existing CFG/call theorems, prove physical shell cleanup or model
Rc counts/callbacks. A separate checked stack CFG also preserves readiness/progress and leaf rights
over arbitrary finite backedge executions and normal return. It passes the whole
typed value stack on edges and uses abstract nondeterministic branches; it does
not prove translation from named SSA or extend the existing call model.
Dedicated fixtures build real tuples, nominal structs and
variants through both Rust verifiers and observe normal allocation/free balance
in generated CPU binaries. Copy projection is represented by complete decomposition
and rebuilding the parent; Linear duplication is rejected. See the
[aggregate model and explicit commands](../verification/lean/README.md#finite-aggregate-resource-extension).

The explicit aggregate correspondence job also has a whole-stack CFG format
with native branches/backedges and owning aggregate returns; observation wrappers
consume returned values separately. The independent Copy-Rc model distinguishes
handle rights from object identity and proves stored-count equality, independent
static-rule soundness, finite-prefix preservation and zero-root normal retirement.
Its dedicated native Bool fixtures exercise actual owner-return tuples and observe
count writes, normal live0 and allocation failures. A separate heap accounting
model includes stored payload handles and proves rank/count preservation and
root reachability. A separate [typed heap snapshot extension](../verification/lean/README.md#typed-heap-snapshots-and-scoped-payload-operations)
checks nominal payload schemas, all frame/payload/temporary locations and stored
counts, proves an owner-threaded read/retain step and a typed allocation step,
and protects caller roots during terminating accounting disposal. A composable
allocation/read CFG subset now derives finite-prefix safety/progress and
result-rooted normal-return reachability from static acceptance and one entry
snapshot. Separate typed drop work frames preserve locations/counts through
structural decomposition and final release and terminate by finite tree size.
A separate scoped read frame now preserves the whole parent while non-owning
field/variant cursors drive leaf-by-leaf clone/retain and ordered assembly.
Static recipe/work-stack acceptance entails finite-prefix safety/progress,
termination, exact clone/count results and safe owner-return to the caller.
These subsets have no ordinary/callback call/return connection. Abstract
clone/drop recipes check both sum branches and exact operand rights. It does not
translate actual callback bodies or provide a combined typed-payload
CFG/call/callback acceptance theorem. Native snapshot fixtures separately exercise
generated callbacks, exact resource/count observations and all ENOMEM sites.
None of these extensions proves Rust/SSA/backend soundness, callback
ABI, physical memory safety or fatal cleanup. See the
[explicit formats and exact proof boundaries](../verification/lean/README.md#copy-payload-rc-rights-and-counts).

A consecutive, complete `Project` sequence, in field order, decomposes a linear
aggregate atomically. All fields must be extracted exactly once; interleaving,
partial projection, and reuse of the original aggregate are rejected. The group
is the IR representation of a full source pattern, not a partial-move facility.

`Module::owned_array_intrinsic` declares the typed CPU new/get/set/len/clone/free/
resize/prefix-check/range-copy contracts. `intrinsic_ownership` exposes the ownership of each parameter
and result from its type. The owned verifier rejects legacy resource intrinsics.
Both `verify` and
`verify_owned` validate the owned array, LeakBox and owned Rc intrinsic declarations
against their canonical concrete IDs, signatures, targets, effects and constraints.
`Effects` includes `frees` and `may_trap` as well as memory reads/writes and
allocation. Owned memory is not external IO, but this does not authorize call
elimination, common-subexpression elimination, or reordering. Unknown calls
conservatively include free and trap effects.

## Immutable Copy handles and CPU owned arrays

`Type::LeakBox { payload: TypeId }` is a Copy handle whose payload retains its
concrete nominal/aggregate type. It is distinct from a linear `Resource` and
cannot be converted to an integer or a writable reference. Payloads may contain
scalars, unit, tuples, nominal structs and other LeakBox handles, including
recursive handle types. References and linear resources are rejected even when
nested behind handles. Concrete Copy `Type::Adt` variants are supported as LeakBox payloads. The
legacy `ResourceKind::Adt` remains distinct and cannot serve as a Copy payload.
The checked source pipeline lowers the actual legacy JSON parser to these
nominal variants in normal compilation and focused tests.

`Module::leak_box_intrinsic` declares concrete CPU `New` and `Read` contracts.
New allocates initialized immutable storage; read snapshots the payload into a
new SSA value. Both may trap, and their memory/allocation effects are explicit.
Handles can be copied through aggregates, calls, block arguments and internal
local storage. The payload lives until process exit, independently of array
owner release. PTX rejects host LeakBox types and intrinsics.

The CPU backend implements owned array new/get/set/len/clone/free/resize for
i32, i64, u32, u64, f32, u8 and LeakBox elements. PrefixCheck checks bounds for all of
these arrays and additionally checks initialized handles for LeakBox elements. Get and len return the original owner alongside the result; set and
prefix check return the original owner. Clone returns that owner and a new body;
resize (ArrayVL only) returns a new body with the common prefix copied and the
old body unmapped. LeakBox elements copy handles, without copying or releasing
payloads. These contracts support i32 and full-width i64 indices. Negative
lengths, invalid indices, fixed-array length mismatches, failed mapping/unmapping,
empty LeakBox slots and invalid or uninitialized prefixes trap with `UD2`.
Scalar slots and newly grown slots start at zero; zero LeakBox slots are not
valid handles. An empty prefix is valid.

The internal CPU array ABI is a two-word pointer/length descriptor; elements
occupy 1, 4 or 8 bytes. Empty arrays still allocate one byte for paired unmapping.
LeakBox payload storage uses qwords per scalar leaf and reserves storage even
for empty payloads. These layouts are internal and do not erase the IR types.
The existing aggregate call and parallel edge-copy machinery transports these
values without duplicating linear owners. No source lowering or old CPU
operation/expression tree is used by these implementations.

The internal source frontend connects these operations to source array builtins
and lowers the existing String range-copy/mark/scan loops directly to CFGs.
It adds no source CopyRange builtin or optimization based on a library name.
Normal source compilation uses these checked operations and explicit artifacts.

## Explicit Rc contracts

`Module::owned_rc_intrinsic` declares concrete CPU `New`, `Share`, `Read` and
`Release` operations for a linear `ResourceKind::Rc` with exactly one concrete
payload type argument. The name and payload type remain part of the handle's
identity. The supported payload is reference-free Copy data: scalars, unit,
nested tuples, nominal structs, concrete Copy ADTs and LeakBox handles.
This existing factory continues to reject linear payloads.
The callback-based `RcNew`, `RcShare`, `RcRead` and `RcRelease` operations below
provide a separate, verified path for concrete linear payloads.

New takes the payload value and returns one owner. Share consumes an owner,
checks and increments its reference count, and returns two owners of the same
body. Read consumes an owner and returns that owner with a payload snapshot.
Release consumes an owner, decrements its count and unmaps the body at zero.
Ordinary moves and calls do not retain. Both verifiers check the canonical ID,
signature, CPU target, effects and constraints; the owned verifier additionally
rejects duplicated or discarded handles. Legacy Rc declarations cannot consume
or produce owners. Host Rc types and contracts are rejected in PTX.

The CPU ABI stores a qword count followed by qwords for the payload leaves and
two immutable code pointers: the concrete clone callback and a drop-view thunk.
Copy-only intrinsic New stores zero pointers for its trivial snapshot/drop.
Both intrinsic and callback Read/Release use this object descriptor. The count
is limited to signed i32 maximum to preserve the source Rc share limit. Empty
payloads allocate three qwords; count and payload offsets remain unchanged.
Failed mmap/munmap,
nonpositive counts and overflowing share trap. Release does not free LeakBox
payloads. This internal layout is not a source or external ABI.

The execution tests check nominal and empty payloads through owner calls,
shared release followed by read, final unmapping, f32 NaN payload bits, wide
integers, u8, bool and LeakBox lifetime. Linux ptrace tests count one allocation
and one final free, with no implicit retain/allocation, and inject mmap failure.
A separate fixture uses ptrace to inject MAX, zero and negative actual Rc
counts before Share and checks SIGILL. Munmap failure is guarded but is not
injected by these tests.

CPU source name normalization uses the declaring module's function shadows,
so a caller's `array_get` function does not redirect dependency builtin calls.
Qualified owned builtins and builtin aliases keep separate internal identities;
parameters and local bindings shadow unqualified names in their scopes.
The source tests check alias/declaration order, qualified calls, local names,
wrong indices and owner reuse/discard. This is not a replacement for the pending
source SSA lowering or a general module/import resolver redesign.

## Checked array range copies

`ArrayIntrinsic::CopyRange` declares a concrete CPU operation with parameters
`(source, source_start, destination, destination_start, count)` and result
`(source, destination)`. Both arrays have the same concrete Array or ArrayVL
type and element type; all three range arguments have the declared i32 or i64
index type. It supports the existing scalar and LeakBox element types. The
operation reads and writes memory and may trap, without allocating or freeing.
Both verifiers check the canonical declaration; owned verification consumes both
input owners and requires both returned owners to be transferred or freed.
Passing one owner as both arrays is rejected before emission.

The CPU backend checks both starts and counts before copying any bytes, using
`count <= length - start` to avoid full-width integer overflow. Negative
arguments, starts past the end, or counts beyond either remaining capacity trap.
Zero count permits a start exactly at the end, including for empty arrays.
The operation preserves both original bodies, copies exact element bits, and
transports LeakBox handles without releasing their payloads. As with clone and
resize, copying an empty LeakBox slot does not initialize it: subsequent get or
prefix validation still traps. Source-level String range checks and logical
length updates remain responsibilities of source lowering. This independent
operation has no source builtin. The internal source generator implements
String byte mark/scan and copies through their existing source control flow.

## Concrete nominal variants and recursive Rc payloads

`Type::Adt { name, arguments, variants }` retains qualified nominal identity,
concrete type arguments, named variants and each field's TypeId. Two instances
with the same name and arguments cannot declare different variant layouts.
Unknown fields, duplicate/empty variant names, empty variant sets, and inline
layout cycles are rejected. Rc and LeakBox handles break value-layout recursion.
Linear ADT shells also break recursion; inline tuple/struct cycles remain
invalid. ADT types and payload views are CPU-only in this stage.

`Variant` constructs one selected variant. `VariantTag` returns `(original ADT,
i32)` so inspecting a linear value preserves its owner. `VariantUnpack` checks
the selected tag, consumes the whole ADT, and returns a tuple of all that
variant's fields. A linear tuple then requires complete consecutive projection.
Wrong tags trap before any field is transferred. Copy variants use inline tag
and variant storage, with inactive storage initialized. Linear variants own a
heap shell containing the tag and selected fields only; unpack snapshots the
fields and unmaps that shell exactly once. An empty variant of a linear ADT
still owns and frees its tag word. This is an internal representation.

`Module::owned_payload_functions(type)` generates type-specific clone and drop
functions with direct FunctionId calls and CFG variant dispatch. It registers
both signatures before descending into children, supporting recursive Rc/ADT
types. Unsupported payloads leave the module unchanged. Each invocation uses
its own type cache; callers can retain the returned `PayloadFunctions` for
reuse. The generated functions require normal SSA and owned verification.

`RcNew` consumes a payload and binds a CPU clone callback
`(PayloadView T) -> cloned(T)` and a drop callback `(T) -> unit` to the object.
Both callbacks are checked against the actual payload graph at construction.
Transitive callback calls may allocate/free heap storage but cannot hide external
IO in Rc or array operations. `RcShare` increments the parent's signed-i32-limited count and returns
two owners of that same body. `RcRead` returns the original owner and a cloned
payload through the object's synchronous clone callback. `RcRelease`
decrements the count, invokes the object's drop callback only at zero, then
frees the parent body. Read/Release callback operands still specify the verified
logical contract; native dispatch preserves the concrete construction callbacks.
The private drop-view thunk loads the actual payload leaves for the typed SSA
callback, rather than loading them using a homogeneous caller's ownership mask.
Callback IDs, target, parameter and result types are verified. Every
callback body is also subject to owned verification. Ordinary moves/calls do
not retain; shared release does not traverse children.

`PayloadView` is an immutable borrowed IR value, not a Felis source type or
integer/reference conversion. Views originate as read callback parameters and
can project tuple/struct fields and checked selected ADT fields. They cannot
be returned, stored in aggregates or references, passed to legacy intrinsics,
or embedded in owning types. `CloneView` snapshots reference-free Copy data,
clones supported scalar/LeakBox arrays into independent bodies, or explicitly
retains a child Rc. It cannot turn other borrowed linear values into owners.
A read keeps its parent owner alive until the synchronous callback returns.
Generated callbacks rebuild ordinary ADT shells, share child Rc handles, free
owned arrays, recursively release owning children, and preserve process-lifetime
LeakBox payloads. A process alias embedded in a payload has no drop right;
cloning it obtains an owner, while dropping it leaves the process owner intact.
Explicit source process release remains separate from payload destruction.

`RcAlternative` is a Linear CPU descriptor for a finite set of exact Rc handle
graphs with the same nominal source identity. Its two words hold the pointer
and `2 * case + release_right`; ordinary Rc remains one word. Packing records
the input's actual rights without retaining. `RcAlternativeRemap` verifies a bidirectional ownership-graph
bisimulation for each case mapping and preserves the release bit. Conditional release selects
the actual case's object size and construction drop callback, and skips a
borrowed case. Share retains once, preserving the original rights and returning
an owning share. CloneView retains the selected handle. When every case has the
canonical owning Rc storage ABI, its clone returns that owning handle; otherwise
it retains the exact alternative descriptor. Reads dispatch to each case's
actual construction callback and require one proved clone-result type across
all cases. Case identity and metadata equality do not themselves grant rights.
The new public Type/Operation variants affect exhaustive Rust matches. The
object's existing clone/drop descriptor tail and ordinary Rc ABI are unchanged.
Reference payloads, CUDA resources, and Rc-element arrays used as immutable
Rc payloads remain unsupported by these clone callbacks. Standalone CPU
Rc-element arrays use the dedicated sharing and element-release contracts. These limits do not restrict
normal source compilation.

Linux ptrace tests measure nine allocations and nine frees for a recursive
ADT/array/Rc fixture, with zero live mappings at normal exit; every one of its
nine mmap sites is also tested with injected failure. A fixture-specific
single-step trace observes two initialized Rc counts, three retains (one parent
share and two child retains from reads), and five releases. Copy ADT NaN bits,
empty offsets, array clone independence, LeakBox lifetime, callback mismatches,
view escapes and duplicate owners have independent execution/rejection tests.
Failure/trap exit is not a normal cleanup guarantee.

## Source validation and concrete type preparation

`SourceDeclarations` collects and normalizes functions, constructors, structs,
builtin aliases, static bindings and compiled kernel targets directly from the
package symbol table. Normal source validation runs before constructing the
common IR module. The checker takes a borrowed `SourceContext` containing
frontend declarations. Runtime values, CPU expressions and allocation descriptors
do not enter that context.

`ValidatedSource` borrows immutable declarations after the existing name, type,
effect and ownership checks. It can produce a checked function tree with local
node IDs, source types, ordered children, numeric/unit/bool constant data,
compile-time type arguments, resolved calls and constructor patterns. It keeps
unselected arms and non-returning nodes. Function and constructor identities
come from their declaring package/module entries; builtin aliases retain their
canonical IDs separately. This is an internal frontend boundary, not a CPU
expression tree, serialization format or proof of common IR verification.
The normal CPU pipeline uses these checked trees to prepare and emit SSA.

Source types distinguish compile-time Type and parameters from runtime data.
Checked nominal types hold declaration IDs; concrete specialization retains
those identities and concrete arguments. Registry IDs cannot be reused with a
different declaration collection. Duplicate simple declaration names retain
the current rejection boundary. No general module/import resolver replacement
or new source acceptance is introduced.

`ConcreteTypes` owns its prepared common IR module together with concrete type
and clone/drop callback caches. Nominal structs remain structs; ADTs retain
ordered variants and concrete field types. Recursive instances are reserved
before fields are resolved and verified before publication. Failed type/layout
or callback generation restores the module and cache. A successful callback
request is reused for that same concrete source type. The legacy rc modifier
has a distinct Rc handle and nominal payload representation in this preparation
layer; this does not enable its currently rejected source construction.
Consuming the interner hands the prepared module to subsequent SSA generation.

Tests prepare checked trees for the actual Vec/String/PathBuf/JSON/Safetensors
source declarations and concrete types/callbacks for their runtime data.
A source-resolved payload is exercised with manually built common IR; ptrace
measures five allocations and five frees with no remaining mappings, and each
allocation failure is injected. These are frontend preparation and independent
backend tests, not execution of source-generated SSA.

## Checked source SSA and artifact emission

The crate-private `ValidatedSource::lower_to_ssa` generates a reachable function
specialization graph keyed by declaring identity and concrete type arguments.
It prepares types and payload callbacks first, consumes their module/caches,
and registers runtime signatures before generating bodies, including accepted
pure recursion. Statement-only IO bodies and metadata aggregate declarations
expand in the frontend without invented runtime signatures.
Runtime parameters, Copy captures and supported process descriptor captures become
block parameters. Descriptor parameter variants, including mixed Linear results, register their
typed signatures before recursive bodies. Type metadata
and compiled kernel identities are retained separately. Debug names render stable source
types, not nondeterministic declaration-registry brands.

Expressions produce typed SSA values. If/short-circuit/match/loop produce CFG
edges; never-returning paths produce no fake runtime value. Every live linear
temporary crosses an edge as a block argument, including a previously evaluated
argument or tuple element. State inputs evaluate left to right and transfer in
parallel. Already computed values retain their SSA snapshot. Scalar expression
bindings can retain a checked node, its specialization and lexical snapshot in
the frontend until read, matching the existing source evaluation phase. Complete
aggregate projections retain declaration order. Checked product patterns retain
canonical field order and original field names for metadata provenance. A finite
source pattern matrix checks usefulness and exhaustiveness across product and
ADT columns; guarded rows do not add coverage. `VariantTagAt` checks ancestors
and inspects a nested tag while returning the root owner, so a failed nested
pattern passes the original value to the next arm without unpacking/rebuilding
shells. `VariantProjection::variant` is `Some(tag)` for an ADT field and `None`
for a tuple/struct field. The verifier checks each path type, tag and field
bound, the CPU target, and the exact `(root, i32)` result contract. Product
steps use actual product fields, including `ProcessShape` descriptor layouts
and two-word Rc alternatives, instead of substituting canonical source layouts.
They have no tag or allocation and retain the original root. Only a successful
arm performs complete recursive unpacking. These paths extend the existing
operation, rather than adding a second owner-flow analysis. The Lean abstract
ownership subset is unchanged; it does not prove this native tag inspection.

The generator connects numeric/Bitcast, arrays, LeakBox, and explicit/type-specific
Rc operations to their concrete core contracts. String and JSON are compiled
from their actual source bodies. Unit source entries get a typed artifact wrapper
returning the existing fallthrough exit 0. Both IR verifiers run before the
completed module is returned; errors never dispatch to the existing lowering.
The backend still receives only verified core IR and separate artifact data.

`Type::StaticBytes` is a Copy data reference; `Operation::StaticData(DataId)` refers
to a separate `StaticData` table. Length/get are typed operations with i32 indices
and checked bounds. Data IDs are validated against the supplied artifact table
before emission. The CPU artifact includes a physical trailing NUL after each
entry, excluded from its logical length; embedded NULs are preserved. Bytes are
mapped read-only. `compile_core_ir_to_elf` supplies an empty table and rejects
modules needing missing artifacts. The internal image/executable APIs take an
explicit table; they do not fabricate pointers for absent data.

`Type::FileDescriptor` is Linear and distinct from i32.
`Type::StandardDescriptor` is Copy and CPU-only, with constants restricted to
0/1/2 and separate read/write/code contracts. There is no integer-to-owner cast
or FileDescriptor constant. `IoIntrinsic` factories
register canonical CPU signatures/effects for descriptor-code, read/write/close,
nominal PathBuf open, argc/owned argv copies, exit and panic. Read/write return
the same descriptor and byte-array owners and actual signed result on success, failure, short
transfer or EOF. Request length is checked against physical capacity. Open
checks the concrete PathBuf shell and `0 <= logical_length < capacity`, writes
the NUL terminator, and returns the same path owner with `Result FileDescriptor i32`. A successful
acquisition has one descriptor field; an error arm has only errno. Its linear
Result shell allocates 16 bytes, and allocation failure keeps the owning-shell
exit-101 contract (without fatal descriptor cleanup). Close consumes its input
and returns inline Copy `Result () i32`, including negative errno, with no owner
or retry. Descriptor-code returns `(fd, i32)` without IO. Argv
copies into a fresh array and nominal Vec/String; invalid indices retain exit
101. Panic writes only the message's logical bytes to stderr and exits 101.
These factories' signatures, effects, targets and concrete shapes are rebuilt
and checked by both verifiers.

Device owners have concrete `ArrayVlPtx` resource types. CUDA factories cover
initialization, device/context/module/function outputs, allocation/free,
transfers, synchronization, positional launch and typed tuple packs. Output
cells are private backend slots, never source IR pointers. Failed DeviceGet
returns device -1; failed context/module/function outputs return zero. Failed
device allocation returns a zero pointer and capacity, and freeing that empty
owner makes no Driver call. Failure status is preserved even when a Driver
writes an output cell before returning an error. Transfers/launch
preserve owners and status across checked synchronization. Kernel argument
vectors hold addresses of physical scalar/device-pointer cells inside the shim.
`ProcessCuda` changes only the host field of canonical transfer contracts.
`ProcessShape`/`OwnedAdt` preserve actual field graphs through construction,
decomposition, calls and control-flow edges: a host process alias can be Copy
while its device sibling remains Linear. Neither parent reconstruction nor a
recursive return turns the device into a process alias. Device-containing Rc
payloads remain rejected; no IO cleanup callback or context ownership type is
introduced. Copy i64 Driver handles still have caller-managed lifetimes.
Compiled kernel identity comes directly from the checked frontend. Typed launch
loads its separate PTX artifact, resolves the NUL-terminated name, launches,
synchronizes and unloads. Host core modules contain no PTX functions or direct
host calls to PTX. Device bodies form a separate verified common IR module
with PTX function profiles, using the shared checked-source lowering.

The internal CPU image connects directly to the existing native ELF writer with
explicit EntryAbi and SONAMEs. Kernel-start is static; libc-start preserves the
callee-saved registers and returns from main, including an explicit source exit
in a nested call. CUDA imports require libc-start. No assembler/C linker or
compiler is used for these images; the mock Driver test alone builds a test DSO.
Both startups use a shared final image plan: code stays at `0x401000`, read-only
static data starts at the next page after code, and the optional writable
24-byte runtime storage (argv, argc and the arena identity counter) starts at the
next page after data. Libc code sizing
includes startup and all import trampolines. Dynamic metadata/GOT follows the
last occupied page; the writer sizes its own tables and validates their final
ranges before patching GOT displacements. The backend emits symbolic u64
relocations for StaticBytes (including embedded PTX), argv initialization and
argv loads; image emission resolves them after sizing. File offsets are computed
separately by the ELF writers, maintaining page congruence and RX/R/RW permissions.
Empty data and unused argv/arena runtime state omit their segments. There is no
fixed data/argv gap.
Overlap, missing artifacts, malformed/overlapping address patches, and checked
size/address/page/file-offset overflow are errors. Generated CPU code is capped
at `i32::MAX` bytes because internal branches and code identities use rel32;
external trampoline and GOT displacements are independently checked for signed
32-bit reach. Each StaticBytes logical length remains i32; total static data has
no fixed-gap bound, but allocation, low canonical Linux addresses and ELF/rel32
limits still apply. Internal ELF addresses/bytes change, with deterministic
emission and unchanged source, startup, SONAME and PTX kernel contracts.
The normal driver selects the manifest ABI and publishes the generated ELF and PTX artifacts.

Focused tests execute source-generated scalar/aggregate/recursive CFGs, nested
patterns, parallel state/snapshots, array/Rc cleanup, actual String/JSON,
StaticBytes, IO/open/panic/argv, both startup modes and CUDA shims. Ptrace counts
four allocations/frees with zero live mappings and injects every allocation
failure. Trap exits are not normal cleanup guarantees. A mock Driver checks
stack alignment, launch arguments, all four transfer element widths and cleanup.
An ignored GPU test exercises source SSA, PTX artifacts and a typed launch;
it requires `NECO_RS_TEST_CUDA=1` and a working Driver/GPU.

The internal package frontend uses the same entry count/body/signature checks
as normal compilation and records ordered zero-argument imports independently
of the entry's local declarations. The entry emitter evaluates their checked
bodies in root file/item order before its own body. Their statements execute even for unused imports; scalar tails
can remain deferred. Later imports are unavailable to earlier initializers.
Copy bindings and supported global array descriptors propagate through direct-call
capture requirements and retain caller shadowing. A shadowing import name establishes
a new dynamic process instance before CFG splitting when a callee in its runtime
call graph captures that name; it does not change the source
local ownership checker. A source body can expand in the frontend at non-recursive pure/IO
calls; its effects execute then, while scalar tails and unused scalar arguments
are generated only when needed. Already materialized if/loop/match/unit results and immediately consumed
non-struct runtime results remain typed calls when incoming snapshots/constants/non-trapping integer
arithmetic can be passed without forcing a deferred trap or capture. Recursive calls use the registered typed
FunctionId signatures. Expansion receives checked nodes, and the backend still
receives ordinary verified SSA rather than source or expression trees.
Body expansion runs in a scoped host worker with a 64-MiB stack reservation,
borrowing immutable declarations until join. This handles deep checked-source
expansion beyond a Rust test thread's stack; it does not alter the generated
ELF's stack or impose a language depth limit. Host allocation, time and stack
resources remain practical compiler limits. The stock expectations include all 11 JSON entries; their large boundary
cases use an explicit audit deadline. This does not guarantee arbitrary finite
source expansion or all runtime inputs.

`SourceSignature::result = None` denotes a compile-time result, distinct from
`Some(Unit)`. Type/kind parameters, local metadata bindings, metadata-returning
calls and imports remain frontend handles with no runtime TypeId. Associated
runtime effects are emitted; a Type-returning declaration's core unit result
acknowledges effect completion and does not encode the returned Type. Metadata
fields in nominal structs and tuples stay in source field order and frontend
aggregate handles, including nested values, destructuring, arguments and results.
The concrete source `Type` marker has no core TypeId: interning it alone fails;
tuple and nominal layouts erase Type positions rather than inserting Unit or
pointer fields. Runtime branches can carry metadata aggregates when every exit
has the same metadata shape and Type values. A Type-only branch carries Unit
completion separately and restores its frontend handle at the join.

The owner descriptor traversal distinguishes no normal edge, normal metadata
without an operand, and a normal runtime type. Type/Kind results therefore do
not suppress their checked children: arguments, branch conditions, blocks and
aggregate fields retain break/continue/nonreturn edges. Never-typed nodes visit
those child edges before suppressing their own normal result. The metadata
loop analysis likewise visits the arguments of a fixed Type-result call before
using its static result. These are projections over the existing checked node
identities; checker evidence, source ReturnGraph, metadata shapes, storage
writers and runtime owner graphs still have separate equations. This does not
establish a single canonical arena or general interprocedural completion proof.

Known metadata ADT constructors retain nominal identity, variant and field
handles through construction, nested matching and non-recursive calls. A runtime
join preserves a finite metadata field shape for each runtime variant. Actual
runtime tags select the field proof during matching; different Types within the
same tag remain rejected. Nested aggregates can carry these variant maps. Owner
and alias masks merge on the real runtime edges, independently of erased Type
fields. Payload unpacking uses the actual mask and descriptor layout. General
metadata ADT global/capture and recursive reconstruction graphs remain
incomplete.

Literal bool branches omit the unselected specialization and resource-flow edges
after checking source types, effects and ownership. Lexical bool shadows and
bool-named imports prevent that literal classification. Effect/position rules
still check all arms in visited source bodies; unselected traps and IO are not
executed. A recursive IO edge that occurs only in a statically unselected branch
is omitted; executable IO recursion remains unsupported.

Constructor provenance also selects a proved match arm before specialization
preparation. Inline constructors, initialized local snapshots, tuple/struct
projections, nested constructor patterns and same-constructor branch results
retain checked declaration identity. The demand record carries the original arm
index through resource-flow analysis and emission. Unknown tags keep runtime
dispatch and all possible specialization edges. Callee results retain a tag
proof when every proved whole-parameter return supplies the same constructor
shape. The immutable declaration return graph maps source parameter positions to
checked runtime children after frontend parameters are erased. Loop-carried
constructor demand is still conservative. Scrutinee effects and selected owner
returns execute normally, and every source arm remains checked.

Checked Copy bindings retain static Type/tuple/struct provenance. Local Type
bindings and declared Type fields of initialized Copy structs can supply
concrete function, constructor and builtin type arguments, including nested
projection, shadowing, finite field-preserving recursive reconstruction and
proved Copy loop results. Copy
payloads read from metadata-bearing Rc handles also retain their static Type
provenance. The analysis follows only metadata shapes: it neither executes
source statements nor caches scalar results. Source nodes keep their resolved
declaration and concrete type arguments; associated allocation/IO effects
execute normally and only once. Before calls, frontend Type handles from the
actual binding/capture snapshot must agree with the checked concrete type
arguments. Captured metadata snapshots and lexical binding definitions join
declaration identity, frontend type arguments and call purpose in the preparation
key. A changed snapshot rechecks the body and prepares its concrete calls, types
and payload callbacks again, including Type arguments absent from the runtime
signature. The runtime capture ABI still passes each actual binding; no scalar
result is cached. Inferred builtin element/payload types are not mistaken for
explicit frontend operands. Projections from Linear bindings, inline
receiver expressions, runtime-varying kinds or unknown parameter metadata are
rejected with explicit provenance diagnostics. PTX bodies use the same checked
concrete type preparation, subject to device target restrictions.

Copy metadata struct parameters can use a modular recursive scalar/unit ABI when
no Type value is demanded and all callees support that erased ABI. Runtime field
projection uses the source-to-runtime field mapping. An erased Type field has
no runtime operand; a generic body can carry its symbolic field evidence, while
using it as a concrete Type argument requires a closed constraint. A finite
normal-return provenance fixed point permits complete Copy struct/tuple/ADT and
Rc parameter returns, including mutual recursion and multiple origins. The
finite origin-set lattice distinguishes unresolved recursion from unsupported
normal edges. Callers join the proved argument metadata shapes; distinct
variants keep separate field proofs and conflicting Types for a shared field or
tag are rejected. Signatures carry erased runtime fields and actual owner/alias
masks. Unsafe deferred scalar snapshots are rejected rather than forced by this
ABI. Finite tuple/struct field nodes also track projection and reconstruction,
including a projected result whose type differs from its enclosing parameter.
The declared finite schema bounds the graph; recursive nominal boundaries remain
whole values. Unsupported normal field edges stay opaque. Symbolic Type field
and whole-value parameter evidence stays in frontend handles and is instantiated
from the actual call inputs. It cannot supply a concrete Type argument without
closed proof, and it never changes the runtime owner/alias layout.

A signature may refer to a declared Type field of an earlier Copy struct
parameter: `(info : Info) -> (x : info.kind) -> info.kind`. Declaration checking
uses an abstract field type and conservatively treats `x` as an unknown owner.
Calls require static field evidence; that inferred field type joins the explicit
type arguments in the specialization key. Checked identities, purpose and phase
are preserved. The actual input field is checked before a call, including when
unused scalar fields remain deferred. Incorrect literals for an unconstrained
field type, forward references and field projections from Linear parameters are
rejected even in unused declarations. Local field annotations resolve Type
evidence from the current initialized Copy binding, including lexical shadows;
they do not reuse a signature field name after shadowing. Arbitrary dependent
equality and Type-result annotations remain outside this finite field surface.

Finite Copy metadata loop state, proved Rc state and finite Linear ADT state carry erased runtime
components and restore static fields at header and break edges. A metadata-only
entry/backedge fixed point unions runtime tags and joins each tag's field proof
before SSA emission. An initial empty variant can therefore widen to a payload
variant. Conflicting Type evidence for the same field/tag remains rejected.
Runtime scalar conditions are unknown; if/match control edges and nested loop
targets are inspected without execution. Existing normal edges without evidence
remain Unknown, while absent normal edges are distinct. The separate resource
flow fixed point supplies actual owner/alias masks; metadata never creates an
owner right. Recursive nominal/Rc state with uniform metadata uses finite typed
nodes and cyclic edges. Header joins union tags and check each field proof;
one-edge unfolding preserves a graph handle at a recursive tail. Graph equality
uses a visited node-pair relation, so reconstructing the same regular state
closes without a source depth or iteration-count limit. Direct Type loop state
and nonuniform recursive metadata remain unsupported. Checker, source return
provenance, and SSA still have separate views; this is not a single canonical
evidence/owner graph for every analysis.

Metadata-bearing Rc stores a proved finite payload shape beside its actual
runtime handle. Creation, share and read preserve that proof; read restores
frontend fields from the real clone result. Retain/release, typed payload
callbacks, global capture snapshots and owner-return operations retain their
runtime contracts. Complete Rc parameter recursion uses the same normal-return
ABI. Mutable array payloads remain rejected, and unsafe deferred payload scalars
receive an explicit phase diagnostic. Whole Rc metadata returns and finite Copy
capture field returns can also recurse. Named capture evidence is mapped to the
ordered capture ABI, retaining each binding's actual metadata and runtime masks.
Finite Rc payload projection and reconstruction participate in normal-return
provenance. Recursive functions can return freshly allocated Rc parents with
ordinary or alias children; actual clone/drop callbacks and owner-return masks
come from their runtime payload graph. Local owning Rc arrays retain uniform
metadata evidence through storage and sharing reads. Empty storage and unknown
storage are distinct: conflicting or unproved stored values poison the proof,
and a later write does not silently restore it. Joining an array with an
unproved runtime array preserves runtime storage/free behavior and loses the
metadata proof. Array element metadata participates in argument/result detection,
so whole owning-array returns can preserve their proof through normal recursion.
Known process-array aliases within an expanded body reference a shared storage
proof. All writes through those known aliases join monotonically; conflicting
writes poison every alias and later matching writes cannot recover the proof.
A finite checked-node writer graph includes contextual calls and recursive call
edges. A loop or call proved not to write shared storage preserves its proof;
an unidentified writer still invalidates it. Contextual metadata-bearing array/Rc
inputs retain their checked evidence in specialization keys and are validated against the actual
handle before the call. Uniform writes in recursive whole-array returns join the
input and writer evidence. The emitted normal return must also agree with that
proof. Unknown is absorbing; a matching later write cannot recover it. Shared
roots whose disjointness is unproved are conservatively poisoned together.
Fresh owning allocations establish distinct roots. Known aliases share their
root sets, and whole-parameter normal returns can forward those sets. Writes
invalidate overlapping cells; an unknown root set overlaps every visible root.
A conflict in one proved fresh allocation preserves a disjoint fresh array's
metadata. Writer loops still invalidate conservatively; this is not a complete
root/call/writer SCC solver.
General writer/callback/result cycles still require a fuller graph and receive
provenance diagnostics. This does not extend process-lifetime or fatal-exit cleanup.

Regular recursive Rc/ADT reconstruction also has a normal-result fixed point.
It shares the finite typed node/edge representation with recursive CFG metadata,
with symbolic input-field evidence substituted at call sites. A normal result
without proof poisons the summary; an unresolved or absent normal edge alone is
Bottom. The supported reconstruction equations cover blocks, bindings, branches,
constructor fields, tuples, struct projection and Rc creation. Ordered captures
use their real capture-ABI positions as symbolic inputs. A known contextual
snapshot can also drive Type-dependent work inside each recursive invocation.
Each ordered `#use` supplies a binding-instance snapshot to later initialization
and call contexts; later, uninitialized bindings are explicit Unknown. Missing
proof is no longer reconstructed by an unconditional source-initializer fallback.
Input definition sites and full metadata contexts participate in specialization
and structural-growth checks. A constant rebinding may enlarge once and close;
finite permutations are not treated as source growth.
General pattern-driven reconstruction and opaque recursive captured payloads
are not proved by this analysis. Fresh recursive Rc parents with a process Rc base use finite runtime
alternatives to distinguish a transferred owner from the borrowed base. The
captured Chain tail/read/base probes verify normal live0 and actual RC counts;
read restores metadata from the real normalized clone result. This does not
establish arbitrary owner/callback/result SCCs or general layout conversions.
Runtime callback identities and actual owner masks continue to come from the
separate resource graph. Source checks still cover all declarations and arms.

A recursive Type-result function may use a proved immutable capture snapshot.
The original ordered initializer and later lexical shadows retain separate
specializations, and an explicit unknown shadow cannot fall back to the
initializer proof. The result Type has no core operand. The generated Unit ABI
runs the function's actual statements and recursive calls once at each source
invocation; it records effect completion while the result Type stays frontend-only.

A pure Type-result annotation such as `select info` or `select left right` can
read a proved normal-result parameter/field projection from the declaration
return graph. Arguments must name earlier bindings with the exact declared Copy
types; the selected parameter index and field path retain binding identity.
Earlier-parameter order, distinct
bindings, local shadows and unconstrained literals retain their checks. Annotations
do not execute the source function; arbitrary Type-result computation and dependent
equality remain unsupported. Checker value equations, source-return views, SSA
shapes and runtime owner/callback graphs are still separate analyses, not one
canonical graph. The [writer/universe fixtures](../tests/testcases/canonical-evidence/README.md)
record the verified cases and the remaining graph boundaries.

Scalar struct fields can remain deferred until projected, while
tuple/storage/control results materialize actual runtime components. Bare
structs whose kind parameters are unused by their concrete fields preserve the
existing nominal identity; argument-bearing structs retain their separate
limitations.

Unary `Type[0] -> Type[0]` function parameters accept builtin `Rc` and
`LeakBox`, and nominal type constructors with that exact declared kind.
Builtin aliases, constructor-returning functions, initialized local aliases,
Copy tuple/struct fields and forwarding through another kind parameter preserve
the resolved constructor identity. Nominal constructors retain their declaration
identity; lookup/application rejects foreign identities and mismatched kinds.
Kinds retain their exact domain/result tree and universe levels across every
declaration. Nominal constructors can also have multiple Type[0] domains and
higher-order arrow domains, with exact checked application kinds and arity.
For example, a nominal `Higher : (F : Type[0] -> Type[0]) -> Type[0]` can accept
`Rc`, appear as `Higher Rc` in annotations, and be forwarded through a parameter
of kind `(Type[0] -> Type[0]) -> Type[0]`. Bound constructor names shadow nominal
declarations before substitution. Erased constructor pattern binders retain
checked frontend evidence for local aliases and generic reconstruction, even
when the runtime tag or payload fields have no frontend proof.
Constructor-valued nominal arguments retain
their qualified identity in the nominal instance and are erased from core
operand/argument TypeId lists; different erased constructor identities remain
distinct nominal instances. Concrete `F T` applications of
builtin constructors resolve to typed `Rc T` or `LeakBox T` signatures. Resolved
constructor identities remain frontend data with no core operand, Unit
substitute or function pointer. Local values and nominal/function declarations
shadow the builtin identity. Array/copy/ownership rules still apply: generic `F
T` values cannot be discarded or duplicated without a suitable source contract.
Constructor kind markers in aggregate annotations are erased alongside Type
fields and cannot be interned as standalone core operands. Recursive constructor
results are supported when all proved normal-return edges converge to the same
declaration identity. Unused higher-order and other-universe arrow-kind annotations
are represented exactly; they are not interchangeable with a unary builtin kind.
Standalone universes preserve their exact level: `Type[n] : Type[n+1]`.
Nonzero-universe identity declarations and calls, Copy metadata fields, and
nominal parameters with an exact universe domain are checked without a runtime
operand. Erased universe arguments retain their identity in nominal instances.
Level, arrow domain and result mismatches are rejected even in uncalled declarations;
levels are represented by checked `u64` values, with successor overflow rejected.
This is a frontend kind model, not a general dependent proof checker. Partial
constructor application, arbitrary higher-order computation, and nominal result
kinds beyond Type[0] remain unsupported.
PTX bodies share checked-source SSA generation.

Concrete type preparation uses postorder work items for structural types and
nominal arguments, preserving finite deep inputs without the old depth-128 cap.
Nominal expansion and function specialization track symbolic parameter
provenance. Actual type growth alone does not prove an infinite graph: a
constant type reset can enlarge once and then close. Tests cover 256 nested
tuples, 160 nominal argument levels, regular recursion, increasing/permuted
substitutions, constant resets and transactional failure. These checks do not
claim general higher-kind or metadata classification support.

`SourceModule::package_elf` consumes native mode and SONAMEs from the manifest
and uses the direct kernel/libc writers. The normal CLI and compile API use this
boundary and publish artifacts. The explicitly ignored stock audits check 296
selected entries (209 accepted and 87 rejected), with individual diagnostic and
exact execution expectations in
[`stock_expectations.tsv`](../neco-rs/neco-rs/src/lowering/source_ssa/stock_expectations.tsv).
The inventory assertion in
[`stock_tests.rs`](../neco-rs/neco-rs/src/lowering/source_ssa/stock_tests.rs)
requires review when entries change. These audits are separate from normal
workspace tests; see the [audit commands](../tests/README.md#checked-source-ssa-and-typed-artifacts).
The execution audit uses no arguments, stdin EOF and an isolated temporary cwd.
The exhaustive Unicode entry compares every output byte against independently
parsed official UCD records before recording its explicit oracle marker; other
entries keep their exact hexadecimal stdout/stderr expectations.
Timeouts and excessive output fail verification; these defaults are separate
from the runtime fixtures' file/FIFO/argument coverage.

This is the normal CPU compilation infrastructure. Array globals now preserve
repeated descriptor snapshots, non-recursive captures, dynamic shadow/rebind and
metadata struct array fields. Array argument recursion uses a typed descriptor ABI.
Basic Rc/ADT captures and recursive owner results now use explicit descriptors
and field graphs. Newly owning Rc parents carry actual descriptor payloads and
scoped callbacks. General recursive metadata/value graphs and additional CUDA
resource lifetimes still have acceptance limits. A recursive global-array capture probe
executes with exit 1 in the new path while the old executable traps with SIGILL;
the old internal function has no descriptor capture parameter and reads the
global slot from its own uninitialized frame. The measured array failure is
`munmap` returning EINVAL for a stack address, followed by UD2. Rc capture recursion
also has an old SIGSEGV/new exit-37 probe. These are intentional corrections in normal compilation, verified through the
public compile API and CLI run/test in both startup modes; the old compiler
and its comparison path have been physically removed. An artifact unit entry uses a distinct entry purpose:
its fallthrough terminates with exit 0, retaining unused global allocations for
the process lifetime. Ordinary value and statement uses of that declaration
retain their respective return/evaluation behavior. This process boundary works
in both startup modes and does not waive normal source local ownership checks. A metadata-bearing
struct probe from the earlier boundary audit is now accepted. The internal
package frontend checks reachable IO recursion and a breakless loop's unit
result in value position without emitting old operations. IO calls in statement
position preserve the old ignored-tail rule: body statements run, and only an
if tail is evaluated. A recursive call in an ignored tail is distinct from
recursive body statements. Specialization keys retain declaring identity,
concrete type arguments and value/IO-statement/entry purpose. Runtime preparation
excludes ignored statement tails; a growing specialization in such a tail does
not cause an artificial rejection. Pure expression-statement calls require a
concrete Unit result. This covers the recorded probes, not the full set
of source runtime restrictions. Known limitations are tracked after the
normal CPU cutover. Legacy CPU representation removal is complete. No partial
CLI mode, fallback or old-operation adapter is provided.

The explicit Safetensors input/fault matrix runs normal driver-generated ELF
with normal payload, truncation, trailing byte, three-byte read limits and EIO
after six/twelve payload bytes. Ptrace checks expected exits, closure of the
opened descriptor and the retained allocation histogram across the
cases. The retained JSON LeakBox nodes have their existing process lifetime;
they are not reported as a leak repaired by common IR migration.

## CPU Rc array slot lifetimes

CPU Array/ArrayVL contracts preserve the concrete Rc element type. ShareGet
and ShareClone are distinct from Copy Get/Clone/CopyRange; both verifiers reject
using the wrong operation for an element type. New and extended slots use
internal null markers. Shared reads reject empty slots, clone preserves them,
and prefix validation checks only the requested initialized range.

The module registers type-specialized element release callbacks. Verification
requires a CPU `(Rc T) -> ()` callback for Set/Resize/Free. Callbacks are ordinary
verified SSA/CFG functions reusing recursive Rc/ADT payload destruction. Native
slot walks are iterative, with loop state and slot handles in frame storage
across callback calls. Set drops the old slot, Resize drops only the removed
suffix, and Free drops every initialized slot. Moving kept slots to a resized
mapping never retains or releases them. Sharing checks positive counts and the
signed i32 count limit before incrementing.

`RcStorage` consumes an owning Rc root into its canonical source handle type.
Both verifiers require the same source identity and physical payload leaf ABI;
a raw process alias or another nominal type cannot be packaged this way. Native
storage is a pointer move: the object descriptor retains the actual child rights,
including across widening, CFG joins, recursive returns and capture. Shared get
retains the same object once; it does not clone the payload. Consequently, a
homogeneous array may mix owning parents containing owning or alias children.
Callback generation still registers cyclic signatures before bodies, and native
thunks use the already verified concrete callback identities. Descriptors carry
runtime resource information, not source Type/kind evidence. General metadata
reads after array storage remain subject to frontend proof diagnostics.

The source checker propagates operation and Copy-use requirements through
checked declaration calls to a finite fixed point over type parameters. Unused
functions and unselected branches participate. Storage permission alone does
not make an element Copy or permit old get/clone/copy operations on Rc handles.

## Trait contracts and static implementations

The parser exposes `TraitDeclaration` and `TraitMethodDeclaration`. Source
collection resolves a separate compile-time contract registry with declaration
identities, the single `Type[0]` parameter, and resolved method signature types.
Contract imports are recorded separately and never initialize identically named
zero-argument functions in other modules. The registry checks unused
declarations, imports/re-exports, visibility, and
nominal/builtin type constructor arity before ordinary source validation.
Module lookup follows declared module edges from the selected entrypoint, while
nominal references retain the existing declaration identities.

Contracts are never ordinary values or types and introduce no common IR variants.
Source collection builds explicit signature-only dispatch entries for methods,
using reserved internal names and resolved contract identities. These entries
have no executable body and are excluded from body checking and emission;
implementation methods are distinct ordinary checked functions. All original
implementation bodies, even unused ones, receive normal ownership/effect checks.
Resolved contract/target identities enforce coherence and package locality.

Function constraints remain compile-time signature data. Source calls require
concrete implementations or matching caller constraints, including in unselected
branches. Concrete specialization rechecks satisfaction. Checked call type
arguments select an implementation before CPU admission, metadata-result
resolution and SSA call-graph preparation. The target type argument is removed
from the implementation's call key; inferred impl type arguments precede retained
method-local type arguments. Generic target patterns use resolved nominal identity
and first-order unification for overlap rejection, ignoring premises. Premise
targets must strictly decrease structurally. Symbolic calls use caller assumptions
at the leaves, and concrete calls recheck the same premises before dispatch.
PTX preparation resolves concrete implementation identities before shared
checked-source SSA generation and verified PTX emission. Both targets retain existing ABI/layout restrictions,
recursion rules and structural Copy classification. No runtime dictionary or
implicit ownership operation is generated. Abstract signature storage carries
no fabricated runtime result or metadata provenance.

### CPU/PTX functions with the same public name

Source declaration identity includes the package, declaring module and name.
When function names collide across modules, declaration maps use qualified
internal keys. Module-local imports and declarations resolve calls before
ownership checking; checked calls retain the original declaration identity
through CPU admission, specialization and SSA generation. PTX helpers use the
same normalized keys during artifact compilation. For example,
`std_core::random::xorshift64` and `std_core::random::ptx::xorshift64` share the
state type but retain separate pure/PTX signatures. Ordinary effect and nominal
state-type checks still apply. Same-module duplicate function declarations
remain rejected.

## Common IR PTX backend

The compiler driver prepares the CPU SSA plan, validates and lowers the declared
PTX kernels, then hands the compiled kernel artifacts back to the CPU plan.
Each artifact carries the resolved kernel identity, its static binding, PTX
bytes and any required MMA block width used by typed launches. Source lowering
consumes this artifact table without invoking the PTX backend.

Normal `#compile_ptx` preserves declaration-wide syntax/effect/ownership
checking, kernel names and parameter ABI. CPU and PTX share concrete type
preparation and the checked-source SSA emitter for evaluation order, tuple/struct
construction and projection, value-producing if/loop, block arguments, break,
continue and short circuiting. Each device module contains PTX-profile functions;
ordinary CPU calls and host resource types remain rejected. Host global
initialization/captures do not enter device modules. The compiler-owned
structural Copy Clone wrapper is instantiated with the device profile and
expanded from an ordinary IR call; arbitrary CPU helpers are not specialized. Kernel results remain
unit or the returned DeviceViews. User aggregates cannot store DeviceViews,
arrays or Rc handles; internal intrinsic result tuples transfer the live views.
Source `#match` and ordinary helper frontend type parameters remain unsupported
in PTX. Declaration-wide validation rejects them in unused helpers and
unselected branches; sharing CPU lowering does not enable them. Type-bearing
aggregates and frontend metadata returns also remain unsupported. Before runtime
metadata erasure, declaration signatures and all checked body nodes use the
common target type/numeric tables. This checks unused values and unselected
branches as well as actual calls, including CPU helpers and bitcasts.

| Source operation | Common IR | PTX expansion |
| --- | --- | --- |
| scalar literals and arithmetic | Constant, Binary, Compare, Convert, Sqrt | typed registers and existing numeric opcodes |
| i32/f32 bit reinterpretation | Bitcast | `mov.b32` between typed registers |
| unit, tuple, resource-free struct | Aggregate, Project | ordered scalar register leaves; nominal types remain in IR |
| if, short circuit, loop, break/continue | Br, CondBr, block parameters | labels, selected edges, parallel register copies |
| PTX helper | Call with FunctionId and typed actuals | clone helper CFG with fresh ValueId/BlockId; join returns |
| tid/ntid/ctaid x/y/z | registered Ptx intrinsic returning i32 | read the corresponding special register |
| device_get | linear (DeviceView, i32) -> (DeviceView, element) intrinsic | signed index address calculation and typed global load |
| device_set | linear (DeviceView, i32, element) -> DeviceView intrinsic | typed global store and returned capability |

PTX intrinsic signatures, profiles and effect flags are reconstructed and
verified, rather than trusted from their names. Device access records memory
effects and possible device faults. The Ptx namespace now requires these
registered contracts; arbitrary old test declarations must use the canonical
contract rather than an unchecked special-register name. Device reads consume and return
the same view with a loaded scalar; writes consume and return the view. A view
does not prove bounds, synchronization or disjoint access between threads.

Before expansion, the reachable call graph is checked for cycles. Recursion
reports the originating declaration identity; CPU recursion remains supported.
Calls evaluate actuals once. Expansion creates a continuation parameter for the
return, and transfers every other live caller owner through the cloned CFG.
Blocks are placed in reverse postorder with remapped edge BlockIds. The
transformed module is checked by both common verifiers before emission.
The backend never receives source ASTs or evaluator values and has no fallback
to direct AST generation. Language-side declaration validation remains in
`lowering/ptx.rs`; the old body compiler and its layout helper are removed.

Each SSA leaf gets its own typed register. An edge snapshots all source leaves
into fresh temporaries before writing destination parameters, so swaps and
longer cycles remain simultaneous. Conditional edge copies execute only on the
selected edge. Helpers retain source declaration labels in IR origins. Advanced
register allocation/spilling and persistent IR are outside this implementation.
Instruction order and f32 rn/rzi precision modes are preserved; i64 shift counts
remain masked to six bits. CPU/PTX floating-point bit equality is not promised.

GPU-independent `common_ptx` tests verify helper calls and transformed dominance,
execute the same scalar CFG through the independent CPU backend before/after
expansion, and reject recursive calls and forged intrinsic contracts. The
ignored `common_ptx_cfg_and_helpers_execute_on_cuda` test launches four threads
and checks exact readback for branches, short circuiting, swaps, nested loops,
struct/tuple values, multiple helper calls and device reads/writes. Existing
owned IO, numerical and fixed-seed ray-tracing fixtures exercise the normal
artifact/launch path. CUDA execution requires a working driver/device and
separate execution permission; PTX generation does not require a GPU or SDK.

Linux IO intrinsic `owned.io.send` shares the typed byte-buffer contract of
write: external action, reads memory, may trap on invalid length, no buffer
writes or allocation, CPU target only. Its owner-return mapping also preserves
process buffer aliases. The CPU shim uses sendto with MSG_NOSIGNAL, with no
address or caller-selected flags. This OS operation is outside the independent
Lean ownership subset; compilation and runtime tests do not prove kernel or
network behavior. The Lean adapter's explicit opcode subset remains unchanged.


Linux IO registers canonical `socket_tcp4`, `bind_tcp4`, `connect_tcp4`,
`listen`, and `accept` intrinsics under `owned.io`. They are CPU-only external
operations with linear descriptor owners and Copy scalar arguments/statuses.
Descriptor owners are returned explicitly; there is no byte buffer argument. Bind/connect/listen carry `may_trap` for source integer
validation. The private sockaddr temporary does not read or write source
memory; its 16 bytes, including padding, are initialized in network byte order
before bind/connect. All five operations perform a single syscall. Socket and
accept return a typed Result; accept also returns the listener.
Bind/connect/listen return `(fd, 0/negative_errno)`. They do not retry or close descriptors.

`owned.io.connect_tcp4.none` has
`(FileDescriptor, i32, i32, i32, i32, i32) -> (FileDescriptor, i32)`. Invalid octets/port trap
before syscall 42. Canonical contract reconstruction checks signatures, effects
and CPU targets; source IO checking and both IR verifiers precede emission.
No arbitrary syscall or source pointer interface is introduced. HTTP framing is
implemented in Felis `std_http`, using existing control, aggregate and IO
operations. These external actions remain outside the independent Lean opcode
subset; network behavior and machine-code shims are not covered by that proof.

## Opt-in compiler build timings

For CLI `build`, `NECO_RS_BENCH_PHASES=1` emits versioned stderr records using
`checked-source-ssa-v2`: `parse_root`, `selection`, `checked_source_ssa` and
`verified_artifact_publication`. The SSA interval includes frontend checks,
specialization, initial ordinary/owned verification and PTX body construction;
publication includes further verification, native ELF generation and ELF/PTX
file writes. Dependency parsing also occurs during SSA. No verifier is removed
for measurement; these coarse boundaries are not isolated pass profiles.
Normal builds emit no benchmark records. See the [independent driver guide](../tests/compiler-benchmarks/README.md)
for the exact protocol, isolation policy, repeated artifact equality checks and
wall/RSS limits. Timing metadata changes neither source acceptance nor the IR
or native artifact contract.

The separate unversioned `NECO_RS_TEST_TIMINGS=1` diagnostic splits source SSA
into consecutive `ssa-prepare`, `ssa-metadata-equations`, `ssa-module-setup`,
`ssa-owner-equations`, `ssa-emission`, `ssa-verify-types` and
`ssa-verify-ownership` intervals. Preparation includes specialization and checked
bodies; metadata equations include storage writers; module setup includes nested
PTX compilation. These intervals exclude later source-metadata completion and
publication and can nest when another target is compiled. Keep this diagnostic
disabled for full-suite budget comparisons.

Owner-flow results are indexed first by the complete contextual declaration key,
then by ordered runtime input type IDs. Within that context, selection still
checks exact graph and descriptor-mask equivalence and chooses the
lexicographically least equivalent input vector. It does not equate different
source identities or masks. Identical IDs in the same module use reflexivity;
no equivalence result for different IDs is retained across type-graph mutation.
Fixed-point passes revisit all known instances in
the original function/input order and compare both results and the mutable type
graph; this index does not cache successful validation or skip a verifier.

## Explicit Finish lowering

The standard `Finish` contract uses ordinary trait specialization and direct
CPU calls to existing free/release functions. It introduces no intrinsic,
implicit cleanup edge, ABI, layout or IR operation. Existing type and ownership
verifiers apply to the lowered bodies. Finish provides no new PTX resource
cleanup or extension of the Lean model's guarantees.

## Copy-only match guard inspection

Checked match nodes retain optional guard node IDs alongside their ordered arm
results. Demand preparation visits guards and their calls without treating a
guarded constructor as statically selected. Normal result/owner equations still
join arm bodies; guards are checked pure, Copy-only boolean computations without
normal-control escapes. Runtime selection tests a pattern, evaluates its guard,
then decomposes the successful arm. A false guard shares the same failure join
as an unsuccessful pattern, preserving the original root and other live owners.

Checked guard nodes retain the permitted Copy binding names from source
ownership checking. SSA traverses the same resolved pattern (including canonical
field slots and erased metadata) and emits `CopyAt { value, path }` for these
binders. Each result is `(exact original root, Copy field)`. Both IR verifiers
check the CPU target, every product/variant path component, Copy result and
exact root type, including process ownership identity. Ancestor tags are checked
at runtime; wrong tags trap. The emitter reads inline or boxed fields using
the actual runtime layout, without allocating, retaining, releasing or freeing.
Linear binders are never exposed to the guard. After success, the body performs
normal complete decomposition once. `VariantPeek` retains its separate all-Copy
complete-payload contract for explicit IR callers.

No source-level borrow/view capability, Linear projection, new Type equality or
Lean guarantee is introduced. PTX still rejects source match expressions.

## Import alias normalization

The public Rust parser AST adds `UseDeclaration.alias: Option<TokenIdentifier>`;
manual AST constructors must supply `None` for an ordinary import. `local_name()`
returns its effective binding name. The original import path and the separate
alias identifier retain their own positions. Lexical alias resolution validates the source visibility path
and resolves re-exports to the original declaration before checked-source
normalization. Runtime function/builtin keys and nominal IDs come from that
identity; source spelling and import order do not select a different callee,
primitive contract, trait implementation or layout. Colliding nominal names use
qualified internal collection keys, including constructor expression/pattern
keys. These keys are compilation details, not ABI guarantees.

Workspace library collection follows transitive dependencies for facade
re-exports. Zero-argument pure imports retain ordered initialization under their
original identity even when their local binding is renamed. Both IR verifiers
and existing CPU/PTX lowering remain in use. No new IR operation or Lean model
rule is introduced; alias validation does not prove general module privacy or
constructor/field abstraction.

## Generic Rc source operations

Generic CPU source helpers use the compiler-owned `RcPayload` obligation.
Definition checking retains abstract payload types; concrete specialization
prepares the same verified payload clone/drop callbacks as concrete calls.
`rc_read_shared T` has a separate source builtin identity and follows the same
checked metadata, return provenance, owner/shape and SSA paths as type-specific
`rc_read:T`. It lowers to existing `RcRead`/`ProcessRcRead` operations, with
actual callback and owner-alternative ABI checking intact. It does not add IR
operations, runtime type dictionaries or a Type/Kind evidence recovery rule.
Both structural and owned IR verifiers remain required. The independent Lean
models' aggregate/Rc exclusions are unchanged.


## Transparent type alias preparation

The package frontend resolves closed `#type_alias` declarations before shared
source declaration collection. Expansion uses the existing module/package
namespace, checks every target/import, detects active alias cycles, and keeps
qualified declaration identities in the expanded syntax. Type/kind/arity
validation uses the ordinary source type registry, with an explicit completeness
check for closed nominal applications. A consumer's lexical bindings cannot
rebind a name inside the target. Source binders continue to shadow aliases.

CPU and PTX declaration checking, trait target selection, ownership analysis,
SSA and both IR verifiers consume the same expanded types. Aliases create no
extra nominal identity, operation, runtime Type operand or ABI. Source errors
retain declaration name/position and expansion context. The parser's public
`Item` enum adds `TypeAlias(TypeAliasDeclaration)`; exhaustive consumers must
handle it. The declaration retains the name token and target syntax.

No Lean model or theorem is extended by this syntax preparation. Generic type
aliases, dependent aliases and recursive alias expansion remain rejected;
existing nominal recursion is still checked by the normal compiler. See the
[declaration contract](the-felis-programming-language/src/reference/declaration-forms.md#transparent-closed-type-aliases).

## Source access before lowering

The package frontend checks module/package access before alias expansion and
owned-name normalization. It validates unused imports and declarations as well
as selected runtime paths. Constructors and struct fields default to private;
source type/declaration identities govern calls, patterns, construction,
projection, decomposition and metadata field access. Public signatures and
public representation members require publicly reachable named types.
See [module visibility](the-felis-programming-language/src/reference/module-visibility.md#constructors-and-struct-fields).

These checks introduce no common IR operation, runtime dictionary or ABI field.
Existing typed and owned IR verification still follows source checking. The
new parser visibility tokens do not extend the independent Lean model or prove
Rust, callback, allocator or backend correctness.

Source ownership errors also have bounded
[source-checker path witnesses](the-felis-programming-language/src/reference/owned-values.md#reading-source-ownership-paths).
Their subjects are resolved declarations and per-function binding generations,
with parser spans mapped through the source snapshot. They exist before SSA and
are not reconstructed from CFG or runtime owner/allocation graphs. This does
not change `verify`/`verify_owned` or the independent Lean model's guarantee.

## Explicit inductive proof audit

The [logical proof checker](the-felis-programming-language/src/reference/proof-checking.md) has its own finite terms for
single-family elimination and structurally decreasing fixpoints. Motives and
constructor-specialized branches are checked before iota reduction; opaque
proofs and neutral recursive calls do not unfold indefinitely. Constructor
schemas, uniform parameters, universe bounds and positivity are validated by
the source adapter. Declaration and binder identities remain distinct from
runtime TypeId/layout/owner evidence. The trusted implementation includes this
adapter and Rust kernel; no formal soundness proof is claimed.

`check-proofs std/std_math` checks the actual standard Nat addition theorems.
It emits no common IR, ELF, PTX or reusable proof token. Runtime source checking,
both common IR verifiers, owner equations, ABI, allocator/RC and the independent
Lean model are unchanged; none of their guarantees follows from a logical audit.


## Typed owning slot transfers

`ResourceKind::OwnedSlots` has one element TypeId and is linear and CPU-only.
Its ABI is three qwords: occupancy-pointer array, i32 capacity, and element
payload byte width. Nonzero occupancy pointers own separate mappings whose
words follow the specialized element ABI; zero denotes an empty slot. No
uninitialized element is materialized. Descriptor allocation uses the existing
array bound/allocation checks. The byte width is calculated with checked host
arithmetic from a finite layout; directly recursive product layouts are rejected.
Linear ADT shells and Rc handles break value-layout cycles.

The `OwnedSlots` intrinsic namespace has version-local typed new/len/occupied/
take-full/put-empty/free-empty contracts. Both IR verifiers check its signature,
targets, effects and linear transfers. Wrong occupancy state, bounds and nonempty
free trap. The standard library assembles Option and replacement from these
operations. Full take copies all ABI words, clears occupancy and unmaps only the
slot payload; it does not free or clone nested owners. Put allocates the payload
and moves the input. The descriptor and every nested owner transfer exactly once.

Owning Rc roots can use the existing verified `RcStorage` conversion only with
matching source identity and payload leaf ABI. Actual clone/drop callbacks stay
in the Rc object; storage never synthesizes callbacks from a canonical type.
Unknown process/alternative or frontend metadata evidence is rejected rather
than recovered. This extends the checked compiler implementation, with no new
claim about the Lean abstract ownership model or backend formal correctness.

OwnedVec is a CPU standard-library type built from OwnedSlots with a private
constructor and explicit move/free operations. It adds no IR operation or
implicit ownership rule; see [the container API](the-felis-programming-language/src/reference/standard-library.md#ownedvec-cpu-container).

## Arena identity boundary

The CPU standard arena is `OwnedVec (Option T)` plus a private u64 identity;
node storage uses existing owning-slot operations. Its internal
`arena_fresh_identity ()` lowers to `OwnedSlots` namespace `arena.identity`,
Unit -> U64, CPU only, with reads_memory/writes_memory/may_trap and no allocation
or external effect. Both IR verifiers check the exact contract. It is not a
referentially transparent numeric function and must not be folded or merged.
It loads a dedicated zero-initialized word at runtime-globals offset 16, rejects
u64::MAX before writing, increments and returns it. Thus IDs 1..MAX are issued
at most once in the supported single-threaded executable. Separate process/image
instances do not share IDs. No public standard re-export exposes this primitive.

The runtime RW LOAD now holds 24 initialized bytes: argv at offset 0, argc at 8,
and the counter at 16. Both kernel-start and libc-start use the same layout planner,
relocation target and size; dynamic metadata remains on a disjoint later page.
The region is present when argv or arena identity is used. This preserves the
argument ABI and avoids reusing allocator addresses as identities. The existing
Lean model does not cover this counter or the general graph container; no formal
heap, threading or generated-machine-code correctness theorem is added.

### CUDA capability and selected modules

CPU CUDA intrinsics `owned.cuda.device_get_attribute.none.none` and
`owned.cuda.ctx_get_device.none.none` return `(i32 status, i32 value)` and use
private initialized output cells; failure forces the second field to -1.
They are external effects and cannot be used on PTX. Common IR type/ownership
verification validates their exact signatures as for existing Driver shims.
`cu_launch_loaded` lowers to the existing verified LaunchPack intrinsic and
preserves returned pack owners and synchronization. The source declaration
checks the pack; raw Driver function/context identity remains a caller contract.
No new resource kind, GPU proof, or Lean guarantee is introduced. Artifact
architecture is selected by `CompilePtxDeclaration.target` during verified PTX
emission and recorded in the artifact header, outside the function target
classification (`Cpu`/`Ptx`). Default PTX remains 7.0/sm_52.

### Generic impl PTX validation

Compiler-generated generic impl helpers retain declaration/body/effect checks
before specialization. Their erased type binders do not become kernel parameters.
Symbolic runtime types are limited to parameters, scalar values, tuples and
DeviceViews; closed values use the existing PTX target verifier. Generic nominal
runtime values are rejected before publication. Known CPU-only types, CPU helper
calls, unsupported numeric operations and metadata results remain errors in unused
helpers too. Concrete selected layouts still pass both IR verifier boundaries.
Ordinary generic PTX declarations and kernel signatures keep their existing rules.


### PTX BF16 collective intrinsic

The canonical Ptx `mma_bf16` signature is four U32 A lanes, two U32 B lanes,
and four F32 C lanes as three tuple operands, returning a four-F32 tuple.
The verifier validates the complete signature and canonical external effect,
target admission and uniform control in each reachable helper call context.
Scalar parameter/constant/block-register evidence, operand and phi equations
form a finite decreasing uniformity analysis. Varying branches require finite,
collective-free reconvergence; different phi inputs at a varying join remain
varying. All CFGs are structurally verified before interprocedural traversal.
Explicit and implicit conditional traps remain rejected in collective closures. Inlining is
followed by a second participation check in the PTX emitter. Packed operands
use `.b32` registers in MMA kernels; scalar-only kernels retain `.u32` registers.
No new resource or memory operation is introduced. The resulting artifact carries
a full-warp launch requirement into checked host launch lowering; the kernel also
checks uniform block dimensions before source instructions. See the
[full control, lane mapping and numerical contract](the-felis-programming-language/src/reference/owned-io-ptx.md#bf16-warp-mma).
These runtime checks are outside the Lean ownership model's proof boundary.


## Never function results

The source builtin `"never"` resolves to the existing non-returning source type.
`ConcreteType::Never` and core `Type::Never` retain that contract through generic
specialization. This core type is a function-result marker: it cannot label an
SSA value or a stored field. A non-returning direct call is `CallNever`, a
terminator with explicit arguments and no result or successor. SSA verification
requires a CPU callee with a never result; owned verification consumes the
arguments and rejects any other live Linear owner. Region verification still
requires all local regions to end.

The CPU ABI passes only the argument leaves to a never callee, with no result
pointer, result buffer or return-register value. Returning callees keep their
existing ABI. Source bodies are checked before specialization, and never
callees cannot contain a normal Return. See [the source contract](the-felis-programming-language/src/reference/declaration-forms.md#explicit-never-type)
for effect, composite-layout and PTX limits.
