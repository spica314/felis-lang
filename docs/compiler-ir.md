# Compiler IR

The Rust bootstrap has an independent `neco_rs::core_ir` model, builder,
verifier, and deterministic text dump. This is the first stage of the IR
migration. Normal compilation still uses `ir::LoweredProgram` and the existing
x86-64 emitter; PTX is still emitted by `lowering/ptx.rs`. The independent IR is not yet a backend or optimizer. The staged
[owned CPU source path](owned-values.md) also uses the existing lowering IR.
Its StaticBytes descriptors, explicit RC operations, inline copyable ADTs, and
owned JSON lowering, and the owned IO/CUDA shims and DeviceView checking do not yet have matching intrinsic contracts in the
independent common IR. The common IR's existing Rc namespace describes the
legacy contract; it is not the validator for the owned source path.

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
exercise both restrictions. The existing backends are not connected to this
boundary yet. A diagnostic carries its category, function, block, instruction
index where applicable, and an `Origin`. Origins contain either an optional
source file/line/column or a generated operation label; function identity is
retained separately. These are invalid-IR diagnostics, not user type errors.
Verification reports the first error and does not repair invalid input.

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
include numeric operations, conversion, direct calls, initialized local
allocation, loads, stores, and registered intrinsic calls. Even stores produce
a typed unit value; non-returning operations instead occupy a terminator and
produce no value.

The internal IR can represent references with pointee type, read-only/read-write
permission, and an explicit `CpuLocal`, `CpuHeap`, or `PtxGlobal` address space.
Loads return the pointee; stores require write permission and an exactly matching
value. These are compiler-level pointers, not Felis source types. Device pointers
held by CUDA host code use `CudaDevicePtr` handles.

Resource types distinguish fixed arrays (including length), ArrayVL,
ArrayVLPTX, PathBuf, nominal ADT and explicit RC handles with resolved type arguments,
and CUDA device/context/module/function/device-pointer handles. Array types
require one element type; PathBuf and CUDA handles take no type arguments.
These types provide transport for existing values. They do not broaden the
source language's accepted tuples, loop states, ownership rules, or local
storage. In particular, the current CPU alloca support for ADT/RC and ordinary
struct storage can be represented without erasing their types to i64.

Intrinsic declarations have a namespace (`LinuxIo`, `PathBuf`, `Array`, `Rc`,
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
| Add, subtract, multiply, divide | i32, i64, u8, f32 | i32, i64, f32 |
| Remainder | i32, i64, u8 | i32 |
| XOR, left shift, logical right shift | i32 | i32 |
| Eq, Lt, Le, Gt, Ge | i32, i64, u8, f32 | i32, f32 |
| Square root | f32 | f32 |
| Conversion | distinct pairs of i32, i64, u8, f32 | i32 ↔ f32 |

This table reflects the existing emitter implementations, not new target
capabilities. The verifier rejects, for example, f32 bit operations and PTX
u8 arithmetic. Boolean branch conditions use bool without numeric coercion.

| Area | X86Sse emitted behavior | PtxRn emitted behavior and migration constraint |
| --- | --- | --- |
| Integer width and overflow | 32/64-bit add/sub/multiply retain the low width; u8 operations truncate to 8 bits | `add/sub.s32/s64`, `mul.lo.s32/s64`; retain widths, do not attach no-overflow assumptions |
| Division/remainder | signed `idiv` for i32/i64; unsigned division for u8 | `div.s32/s64`, `rem.s32`; zero divisors and signed MIN / -1 must retain profile-specific behavior; no shared folding rule is established |
| Shifts | i32 `shl/shr` by CL, logical right shift; hardware masks the count | `shl.b32`, `shr.u32`; out-of-range counts must not inherit the x86 masking rule without PTX-specific validation |
| Integer comparison | signed i32/i64, unsigned u8 | signed i32 comparisons; i64/u8 comparison is not currently emitted |
| Integer conversion | i32→i64 sign extends, u8 widens unsigned, narrowing retains low bits | only i32↔f32 conversions currently emitted |
| f32 arithmetic/sqrt | scalar SSE add/sub/mul/div/sqrt, current MXCSR behavior | explicit `.rn.f32` instructions; preserve rounding and operation order, no fusion or fast-math |
| Float/integer conversion | `cvtsi2ss`; `cvttss2si` truncation, followed by low-byte extraction for u8 | `cvt.rn.f32.s32`, `cvt.rzi.s32.f32`; out-of-range and NaN results are profile-dependent and not established as a common contract |
| f32 comparison | `ucomiss` plus unsigned condition codes, with no separate parity check | `setp.eq/le/lt/ge/gt.f32`; do not replace either profile with a shared host-language comparison |
| f32 bits | literal bits moved unchanged; SSE operations can change NaN payloads | literal bits emitted unchanged; no guarantee of CPU/PTX NaN payload or signed-zero result agreement |

Evidence is in
[`codegen.rs`](../neco-rs/neco-rs/src/codegen.rs)
(`emit_i32_expr_to_eax`, `emit_i64_expr_to_rax`, `emit_u8_expr_to_eax`,
`emit_f32_expr_to_xmm0`, and `f32_true_jump_opcode`) and
[`lowering/ptx.rs`](../neco-rs/neco-rs/src/lowering/ptx.rs)
(`ptx_binary_instruction`, `ptx_conversion_primitive`, and comparison emission).
In particular, inspecting the CPU comparison sequence indicates unordered NaN
comparisons can select Eq/Lt/Le differently from PTX ordered comparisons.
That observation is an emitter-level inference, not a new runtime test result
or permission to change existing behavior.

Existing `i32-ops`, `i64-ops`, `u8-ops`, `f32-ops`, and `primitive-conversions`
fixtures cover ordinary values. PTX generation and the existing optional CUDA
if/loop fixtures cover further numeric behavior, but they do not establish a
complete boundary contract for all operations. Zero division, signed overflow
in division, large/negative shift counts, conversion range boundaries, NaN,
signed zero, subnormal handling, and floating-point environment differences
require targeted tests during the CPU/PTX migrations. This stage has no common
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
suite continues to compile and execute fixtures through the existing paths.

From the public repository root:

```sh
cargo test --workspace --offline --target-dir /tmp/felis-common-ir-target -- --test-threads=1
cargo fmt --all -- --check
```

No checked-in generated artifacts require regeneration for this stage. Future
CPU and PTX migrations will connect source validation/lowering and backend
entrances to this boundary separately.

## Owned verification and memory contracts

`verify_owned(&module)` first performs the normal SSA/type/region verification,
then returns a distinct immutable `OwnedVerifiedModule`. `verify` alone does not
promise linear ownership. Resource values are linear; tuples and structs are
linear when any component is linear. Resource-backed ADTs are conservatively
linear in this model. Reference types cannot contain an owned resource.

Every linear operand transfers ownership. A normal return consumes the returned
owner and must leave none behind. Owners crossing blocks must be explicit edge
arguments; each outgoing edge is checked independently, including loop backedges.
This permits exclusive branch transfers and simultaneous state swaps, while
rejecting repeated arguments, missing transfers, and double consumption.

A consecutive, complete `Project` sequence, in field order, decomposes a linear
aggregate atomically. All fields must be extracted exactly once; interleaving,
partial projection, and reuse of the original aggregate are rejected. The group
is the IR representation of a full source pattern, not a partial-move facility.

`Module::owned_array_intrinsic` declares the typed CPU new/get/set/len/clone/free/
resize contracts. `intrinsic_ownership` exposes the ownership of each parameter
and result from its type. The owned verifier rejects legacy resource intrinsics
and verifies owned intrinsic signatures, targets, and effects against their IDs.
`Effects` includes `frees` and `may_trap` as well as memory reads/writes and
allocation. Owned memory is not external IO, but this does not authorize call
elimination, common-subexpression elimination, or reordering. Unknown calls
conservatively include free and trap effects.
