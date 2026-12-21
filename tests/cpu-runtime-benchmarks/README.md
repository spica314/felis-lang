# CPU generated-program benchmarks

These original, deliberately small integer programs compare generated executable
runtime with GCC `-O2`, separately from compiler build measurements. Run explicitly
on Linux x86-64; normal Cargo tests do not run performance comparisons. Python 3,
GCC with UBSan, and the offline Rust toolchain are required. No GPU/model input is
used. Public sources under this directory plus `std/std_core` suffice.

From `felis-lang/`:

```sh
cargo build --offline --release -p neco-rs -j 2
python3 tests/cpu-runtime-benchmarks/run.py \
  --neco target/release/neco-rs --output /tmp/cpu-correctness-01 \
  --revision '<exact source Version or PatchSet ID>' \
  --compiler-build 'cargo build --offline --release -p neco-rs -j 2' \
  --load-note 'describe actual concurrent work'
```

Choose a new output directory outside the source tree. This builds C with
`gcc -std=c11 -O2 -Wall -Wextra -Werror`, a separate UBSan executable with
`-fsanitize=undefined -fno-sanitize-recover=all`, and both Felis executables.
Compiler invocations and their wall times are separate from runtime samples.
The supplied compiler's hash is recorded; the caller's revision/build label does
not independently prove compiler provenance. Build it from the specified source.
The release flag optimizes the Rust compiler, not a separate Felis optimization
level. There is no `-march=native`, LTO, PGO, or fast-math in the C comparison.

Add `--measure` for one warmup and seven samples per implementation and case.
Default representative inputs are scalar `200000 37 40` and matrix `48 37 10000`;
`--scalar N SEED REPS` and `--matrix N SEED REPS` override these. First do a short
trial and fix inputs before a comparison. Both implementations must use identical
inputs; if inputs change, repeat the baseline. Prefer at least 0.2 seconds per
process on both sides. Short samples are flagged, never silently discarded.
`--samples` accepts at least seven and `--timeout` bounds each child (default 120s).
Correctness failure, missing GCC, compilation failure, sanitizer diagnostics,
invalid output, input/compiler/artifact mutation, or timeout fails the command
and leaves a failed `report.json`. It never reports a skip as success.

`--cpu N` pins measured children (including warmups) to an allowed logical CPU.
`--prepare-cpu M` separately pins runner, compilation, and correctness checks;
choose a different physical core when reserving a benchmark core. Coordinate
quiet access to the benchmark core and its SMT sibling. Affinity does not make
the host globally idle; report other work and load in `--load-note`. Inputs,
order, affinity, flags, and host conditions must match before/after runs.

For sample round 0 the order is GCC then Felis, round 1 Felis then GCC, alternating
thereafter. Whole-process `perf_counter` wall time includes spawn/exec, input,
allocation, initialization, computation, checksum output, and process exit.
Compilation, the independent Python reference, hashes, and sanitizer runs are
outside these samples. Startup costs remain; no internal kernel-only time is
claimed. `R_felis_over_gcc_O2 = median(T_Felis) / median(T_GCC_O2)`; R=2 means twice
the elapsed time. For an optimization also compute
`S = median(T_Felis_before) / median(T_Felis_after)` on matching conditions.
`report.json` retains raw seconds, order, warmups, median/min/max, exact inputs and
hashes, executable hashes/sizes, source hashes, GCC version/target/driver configuration/hash and explicit flags (link options use
the recorded GCC driver defaults), platform/CPU,
affinity, load observations, and the supplied source/build labels. No speed ratio
is a CI assertion. Preserve reports used for published comparisons.

## Workloads and correctness

- `scalar`: count primes on `[seed, seed+n)` by trial division d=2 through
  d*d<=candidate, including handling 0 and 1. At each repetition add the count to
  total modulo 1000003, then update seed=(seed+total)%1001.
- `matrix`: allocate two row-major n*n i32 arrays, fill A[x]=(x+seed)%17 and
  B[x]=(3*x+seed)%17, compute each product entry with i/j/k loops, add entries to
  total modulo 1000003. Update seed identically after each repetition. No result
  matrix is retained. Every repetition initializes the arrays again.

Both start total=0. Runtime-dependent seed feedback prevents a repeated pure
calculation from becoming the whole workload's constant answer. The final total
is written externally. C and Felis share integer widths, loop endpoints, layout,
initialization, algorithm and checksum. Felis retains its normal array ownership
and bounds checks; C uses ordinary indexed arrays. Their costs are part of the
comparison. This pair does not represent all CPU programs.

Inputs are exactly nine stdin bytes: three unsigned 24-bit big-endian words
(n,seed,reps), followed by EOF. Each word is limited before computation:
scalar 0<=n<=1000000, matrix 0<=n<=64, 0<=seed<=1000, 0<=reps<=100000. A zero size or
zero repetitions yields checksum 0. Out-of-range, truncated or trailing input exits 2
without output; negative values are unrepresentable (all-ones encoding is rejected).
Success writes exactly three big-endian checksum bytes and exits 0; output failure
exits 3. The fixed small binary protocol avoids asymmetric decimal parsing costs.
Felis reads one byte at a time, handling arbitrary short reads. Python example:

```python
import subprocess
payload = b''.join(v.to_bytes(3, 'big') for v in (8, 37, 3))
result = subprocess.run(['/tmp/cpu-correctness-01/scalar'], input=payload,
                        capture_output=True, check=True)
print(int.from_bytes(result.stdout, 'big'))
```

All arithmetic intermediates fit signed 32 bits in the accepted domain. Scalar
candidates are below 1001000 and d*d stays near that value. Matrix values are at
most 16, cell sums at most 64*256=16384, and total is reduced after every cell.
The total checksum is below 1000003. Input decoding is at most 16777215. There
are no invalid shifts, divisions by zero, out-of-range indices or C signed
overflows in accepted inputs. C reserves one extra unused word per array, including the zero-size case,
to avoid interpreting a permitted zero-size allocator result as failure. The
logical row-major arrays on both sides contain exactly n*n initialized values.

Every run checks 111 valid inputs per case (small sizes 0..8, seeds 0/1/37/1000,
repetitions 0/1/3, upper size, and upper repetition with zero size) and seven
malformed/range inputs against Felis, GCC and UBSan. Expected values come from
independent algorithms: a sieve/prefix-count reference for scalar, and
sum_k(sum_i A_ik)*(sum_j B_kj) for matrix. Measured representative inputs are also
checked against the references on every execution. Sanitizer runtime is never
included in performance samples.

The runner also builds/runs `preservation`, checking full-width signed/unsigned
wraparound, order-sensitive subtraction, comparisons, byte-width fallbacks,
shifts/division, identical operands, loop values, and array read snapshots.
Focused runner failure/reference checks (no performance measurements):

```sh
python3 -B -m unittest discover -s tests/cpu-runtime-benchmarks -p test_runner.py
```

For code-size comparisons, `executable_load_bytes` sums file bytes in executable
ELF PT_LOAD segments. Felis currently emits no section table; this includes
segment padding/static data where present and is not a `.text` section size.
The total ELF file size is recorded separately.

## CPU structural storage optimization

The CPU emitter can represent an aggregate, projection, or process bind as a
view of prior instruction-result stack storage in the same block. It omits a
copy only when source and destination name the identical slot. Block parameters
and cross-block sources retain separate snapshots. All original frame allocation
and parallel-edge scratch allocation remain; this does not reuse unrelated live slots.
Loads, stores, calls, checked operations, ownership cleanup, evaluation order,
and traps remain in their original positions. The verified IR is unchanged;
this is a CPU storage/emission choice, not a new formal optimization proof.
The extra layout work is one finite pass with a local set and structural Place
clones, proportional to the represented structural leaves. No fixed-point
analysis, register allocator, or benchmark-name special case is added.

The conservative boundaries matter: a projection from a loop parameter still
copies, a load retains its snapshot even after a store, and parallel edges must
preserve all source values when overwriting parameters. Focused emitter layout and
existing CPU execution regressions can be run from `felis-lang/`:

```sh
cargo test --offline -p neco-rs --lib local_storage_tests -j 2 -- --test-threads=2
cargo test --offline -p neco-rs --test common_ir_cpu -j 2 -- --test-threads=2 \
  --skip explicit_rc_counts_allocations_and_traps_allocation_failure \
  --skip array_range_copy_returns_original_bodies_without_allocating \
  --skip recursive_rc_measures_shell_array_cleanup_and_allocation_failures
```

The three excluded resource-observer tests use ptrace and require an appropriately
authorized environment. The remaining CPU target includes scalar boundaries,
signed division traps, unselected trapping branches, NaN comparisons, array
ownership/resize, aggregate calls, loop swaps, memory snapshots and RC lifetimes.
Performance comparisons still require explicit measurements; code-size reduction
alone is insufficient evidence of a runtime improvement.

## CPU edge copies

At each CPU CFG edge the emitter flattens parameter copies into stack leaves,
removes identities, and tests whether any remaining destination overlaps any
remaining source slot. If the sets are disjoint it copies directly to parameters.
Otherwise it first captures **all** remaining sources in the existing private
scratch slots, then writes destinations. Even an acyclic dependency retains this
conservative fallback; there is no parallel-copy scheduler or register allocator.
Distinct slots reserve disjoint eight-byte words, including narrow scalars.
Repeated sources (fanout) are safe on the direct path. Parameter layouts, frame
size, source IR, ownership operations, heap accesses and traps are unchanged.
Copying owner bits neither retains nor frees the owner; the verifier's existing
ownership and edge contracts still apply. Empty edges emit only their branch.
The finite per-edge work is proportional to the flattened leaves, with a source
offset hash set and copy vector; no fixed-point analysis is added.

The CPU regression target includes every mapping of three loop-carried integer
parameters to old values or a fresh instruction result (64 mappings, three
iterations). It exercises mixed identities, fanout, chains and cycles against
independently computed parallel assignments. Existing array-owner, snapshot,
trap and ptrace cleanup/failure tests remain necessary; reducing copies alone is
not evidence that these contracts hold. GCC/runtime comparisons measure only
these representative programs and inputs, not overall compiler performance.

## Block-confined array owner forwarding

For CPU `Get`, `Len`, and `Set`, the returned array owner can use its input's
pointer/length stack slots. This applies only to inputs defined in the same block
(instruction results or block parameters), and only when **every instruction
result in that block** has no direct use from another block. The emitter scans
instruction and terminator operands once to enforce this conservative boundary.
A cross-block use of an unrelated scalar also disables forwarding for the block;
checking only the returned owner tuple would miss escaping structural views.

The element returned by `Get` and the length returned by `Len` keep fresh snapshot
storage. Ordinary parameter projections retain their existing copies. Edges use
the existing parallel-copy rules, including full scratch capture for dependencies;
returns and other terminators consume values in their original order. Allocation,
resize, clone, shared-owner operations, bounds checks, heap accesses, traps,
reference counting, cleanup, frame sizes, verified IR and PTX are unchanged.
The existing `local_storage_tests` command above includes positive return/edge
cases and negative tuple/view/scalar escape and foreign-parameter cases. Keep the
CPU execution and authorized ptrace ownership regressions with this layout check.

One measured comparison on a Ryzen 9 7950X used the default inputs, CPU4 with its
SMT sibling CPU20 reserved within the workflow, preparation CPU8, one warmup and
seven samples, and the GCC flags above. Matrix whole-process medians were
7.316613 to 6.051263 seconds (17.29% reduction), with GCC medians 0.406432 to
0.437760 seconds (`R` 18.0021 to 13.8233). Before/after ranges overlapped and the
host was not isolated. A separately declared supplemental comparison alternated
both fixed executables within each round: matrix paired median speedup was
1.25695, and the candidate was faster in six of seven pairs. The supplemental
scalar median increased 3.46%, within its declared 5% guard; this does not establish
a scalar improvement. These results describe these inputs and host conditions,
not general CPU performance.

Compile wall medians increased 0.32% for scalar and 1.08% for matrix; peak RSS was
approximately unchanged. Executable PT_LOAD bytes changed 5284 to 5180 and 12487
to 12175 respectively. They include padding/data, not just text. Small compile
cost differences remain subject to host variation.

## CPU forwarding blocks

The CPU emitter can send an edge's arguments directly through one intermediate
block. The intermediate block has a single unconditional branch and contains
at most Unit constants, which have no stack storage. Every outgoing argument
must be a parameter or a Unit constant from that block. A parameter used
directly from another block requires its original stack snapshot. Both edges
must have empty region-end lists. The final transfer uses the usual parallel
copies, including scratch capture when source and destination slots overlap.

The `common_ir_cpu` target checks argument reordering, insertion of a Unit
argument, and retention of a snapshot used directly from a successor block.
The same target covers alias rejection, parallel copies, traps, and ownership.

With the default inputs on a Ryzen 9 7950X, CPU6 pinned and SMT sibling CPU22
reserved within the workflow, one warmup and seven alternating rounds compared
the fixed baseline and candidate with GCC `-O2`. Matrix whole-process medians
fell from 5.554079 to 4.699079 seconds (15.39%), with a GCC median of 0.373852
seconds (`R` 14.8563 to 12.5693). Matrix improved in all seven pairs, with a
paired median speedup of 1.18043. Scalar medians fell from 0.643941 to 0.538481
seconds (16.38%). Host scheduling and frequency could vary during the run.

On CPU8 in a separate interval, compile wall medians increased by 1.41%
for scalar and 0.65% for matrix. Median peak RSS differed by less than
0.1 MiB in both cases. Executable PT_LOAD sizes were 5180 bytes for scalar
and 12175 bytes for matrix in both versions.

## Adjacent integer arithmetic

The CPU emitter keeps a 32- or 64-bit integer result in EAX or RAX when its
only use is as one operand of the immediately following arithmetic instruction
in the same block. Both instructions must be add, subtract, multiply, or xor.
The original operand order governs instruction selection, including subtraction.
The emitter scans function operands for extra uses. Values with multiple uses
or uses outside the pair use their stack slots. Division, remainder, shifts,
narrow and floating-point arithmetic use the ordinary path.

The `common_ir_cpu` test
`adjacent_integer_results_preserve_order_width_and_additional_users` checks
i32/i64 wraparound, both subtraction operand orders, duplicated operands, and
a result read again from another block. For the default matrix input, source
mapping identified three multiply–add pairs in the inner loop. Forwarding the
register result removed eight instructions from those pairs per iteration.

On a Ryzen 9 7950X, with CPU6 pinned and its SMT sibling CPU22 reserved within
the workflow, one warmup and seven alternating rounds compared fixed before
and after builds with GCC `-O2`. Matrix medians fell from 4.664274 to
4.126961 seconds (11.52% reduction), with a GCC median of 0.371674 seconds
(`R` 12.5494 to 11.1037). Matrix improved in all seven pairs, with a paired
median speedup of 1.13059. Scalar medians were 0.530890 and 0.531588 seconds.
Scheduling and frequency could vary during the run.

In a separate CPU8 interval, median compiler wall time was 1.554 to 1.533
seconds for scalar and 1.561 to 1.537 seconds for matrix. Peak RSS differed
by less than 0.1 MiB in both cases. Executable PT_LOAD sizes were 5180 bytes
for scalar in both builds and 12175 to 12061 bytes for matrix.

## Frame-source integer arithmetic

For i32/u32/i64/u64 add, subtract, multiply and xor, the CPU emitter reads the
right operand directly from its frame slot. It removes the separate load and
register transfer. An adjacent single-use result can remain in EAX/RAX; when
that result is the right operand of subtraction, the emitter retains the
order-preserving register path. Narrow arithmetic, floating point, shifts,
division and remainder retain their previous paths. Stack layout, trap points,
edge copies and ownership operations are unchanged.

`frame_memory_arithmetic_preserves_width_order_chains_and_shared_values` runs
320 native cases against Rust wrapping-arithmetic references, covering four
integer widths/signedness combinations, operand orders, chains and extra uses.
The benchmark inventory hashes the split compiler's Rust source tree, including
the driver and codegen submodules, instead of a removed monolithic source file.

On a virtualized Intel Xeon Icelake environment, with runtime children pinned to
CPU2 and preparation to CPU0, seven alternating before/after rounds at the
unchanged default inputs reduced the matrix median by 4.10%, while increasing
the scalar median by 3.39%. Executable PT_LOAD bytes changed from 5180 to 5110
for scalar and 12061 to 11864 for matrix. These are whole-process timings on one
environment; unrelated host load was uncontrolled. This change trades a small
scalar regression for lower matrix cost and smaller executables, and does not
establish a general CPU speedup.
