# neco-sat

`neco-sat` is a small Felis workspace for experimenting with SAT solving while
recording language gaps found during the implementation.

## Workspace

- `neco-package.json` defines a workspace.
- `neco-sat-bin` is the executable package.
- `neco-sat-bin/src/main.fe` handles bounded input and CLI output.
- `neco-sat-bin/src/solver.fe` contains the DIMACS parser and SAT solver in Felis.

## Algorithm

The current solver reads a DIMACS CNF problem from standard input and uses
exhaustive search:

1. Collect `stdin` through EOF, with a maximum of 10000 bytes.
2. Skip DIMACS comment lines and the `p cnf ...` problem line.
3. Parse signed integer literals until each clause terminator `0`.
4. Encode each literal as `(variable_index, negated_flag)` in parallel arrays.
5. Store each clause as a start/end range into the literal arrays.
6. Search assignment masks in ascending order, starting with `0`.
7. Test candidate zero directly, without allocating mask scratch for early SAT.
8. Otherwise, compile each clause once into positive and negative 12-bit masks.
   Tautologies are omitted. For each remaining clause, store the union of its
   variable bits and the negative bits (its falsifying pattern).
9. Collect mandatory true/false bits from unit clauses, including clauses that
   repeat a single literal. Opposite unit constraints immediately imply UNSAT.
10. Omit unit clauses from the candidate scan, since enumeration enforces them.
    Enumerate compatible assignments in ascending order. A remaining clause is
    false exactly when `(assignment & variables) == negative`. Empty clauses
    keep the pair `(0, 0)` and therefore reject every candidate. Without unit
    constraints, retain the simple incrementing mask loop.
11. Decode the first satisfying mask into the assignment array; UNSAT returns
    `2^n - 1`, including when constraints skip candidates. Only the active
    variable slots are overwritten.

The search is intentionally simpler than DPLL. Clause masks remove repeated
literal traversal and assignment decoding from the remaining candidate loop.
Felis exposes XOR and shifts but no integer AND/OR: intersection uses
`(a + b - xor(a, b)) >> 1`, safe for nonnegative 12-bit values. Duplicate literals
merge into the same bit; both signs of one variable make a clause tautological.
Removing tautologies first makes positive/negative masks disjoint, so their sum
is their union. Each remaining candidate/clause check needs one intersection
and equality rather than two intersections and a conjunction. Two internal 256-element arrays are explicitly freed before
return; the caller's literal and clause arrays are returned without modification.
Static unit constraints skip impossible candidates without changing the first
satisfying assignment. If `fixed` contains all mandatory bit positions and `free`
is its active-width complement, free subsets advance with
`((subset + fixed + 1) & free)`, using the same arithmetic intersection helper.
Adding `fixed` fills the excluded bit positions so carry advances to the next
free bit; the next subset is strictly larger until it wraps to zero. Adding the
mandatory true bits therefore preserves ascending order of compatible masks.
The temporary sum is at most 4096; intersection arithmetic remains well within
i32. Tautological clauses impose no unit constraint. This is static unit
collection. The opt-in solvers below also propagate implied assignments.

The implementation currently supports variables that appear in clauses up to
index `12`, up to `256` parsed clauses, and up to `2048` parsed literals. These
limits keep exhaustive search practical and fit the current fixed-array style.

Scan counters, digit-presence flags, assignment-mask decoding, and digit
accumulation use scalar loop state. Parser positions, counts, and solver results
move through function arguments and results. The search still visits masks in
ascending order.

## Opt-in solver APIs

`solver::solve_propagating` is an opt-in API with the same array signature and
return contract as `solver::solve`. The CLI uses `solve`. Both return the first satisfying
mask in ascending order, or all active bits set for UNSAT, preserve inactive
assignment slots, and return all four input arrays unchanged.

`solver::solve_reference` exposes the literal-by-literal exhaustive path for
validation. It decodes every mask, checks original literal arrays, and uses no
mask compilation, unit collection, or scratch arrays. It has the same return
contract. Independent host-side truth enumeration checks all four solver APIs.

After candidate zero fails, the additional solver compiles the same clause
masks and collects static units. Contradictory static units return UNSAT directly.
It first tests the smallest nonzero mask compatible with static units: if that
already satisfies the formula, no propagation is needed and it is the first
model. Otherwise, it repeatedly simplifies nonunit clauses under
those mandatory bits: remove satisfied clauses, remove assigned false literals,
collect new units, and detect an empty residual clause as a root conflict.
Every derived unit is implied by the original CNF, so filtering compatible masks
cannot skip its first model. Each changing pass fixes at least one of twelve
bits; a final unchanged pass completes simplification. Compaction writes at or
before the read cursor and reuses the same two owned scratch arrays. Both arrays
are freed on SAT and every conflict/UNSAT path. With no root units, it skips the
extra scan and retains ordinary enumeration, including empty-clause handling.

`solve_propagating` enumerates the remaining compatible assignments in ascending order.

`solver::solve_dpll` is an opt-in solver with the same array signature and
first-model contract. After static unit collection it scans immutable clause
masks to propagate to a fixed point at each search node. A unit clause is the
reason for its implication. Reason history is unnecessary for chronological
backtracking, which restores the two assignment masks saved by the parent
call. The search branches on the highest unassigned bit in unresolved clauses
and visits false before true. Implications are mandatory within a branch, and
bits irrelevant to the remaining clauses can be set to false in the final
model. Together these rules preserve ascending model order.

The recursion has at most twelve decisions and uses the same two owned clause
arrays, freed before returning to the caller. `solver::solve_dpll_measured`
additionally returns node entries, dynamic unit implications, conflicts and
compiled-clause visits, in that order. These counts include root search and
repeated visits. Static unit collection and the candidate-zero probe are
outside the counts. An immediate static-unit contradiction or a zero-variable
empty-clause rejection records one conflict and zero nodes.

Chains after a decision can prune large subtrees. A dense formula with little
propagation can spend more time scanning clauses at internal nodes than an
exhaustive solver does checking complete assignments.

## Expected behavior

Building and running `neco-sat-bin` with DIMACS input prints `SAT` and exits
with status `10`, prints `UNSAT` and exits with status `20`, or prints `ERROR`
and exits with status `2` for empty input, exceeded input/solver limits,
or a failed read.

Example:

```text
p cnf 1 2
1 0
-1 0
```

This input prints `UNSAT` and exits with status `20`, in either clause order.
An empty clause is UNSAT; a formula with no clauses is SAT. Negative literals
retain their sign in the parser and are satisfied when their variable is false.

The header line is skipped rather than validated against the parsed counts.
Existing permissive handling of bare signs and unterminated literals remains.
Positive short reads continue until EOF. After 10000 bytes, a one-byte read
checks EOF: exactly 10000 bytes is accepted, while an additional byte or a
negative read result prints ERROR and exits with status 2 without parsing the
collected prefix. Read failures are not retried. A pipe held open waits for EOF.
A fixed 4096-byte scratch buffer accumulates input into the owned input array;
both are explicitly freed on every normal success/error path.
Runtime tests compare regular files and chunked pipes, force positive short
reads and EIO using the Linux x86-64 syscall tracer, and compare small CNFs
with independent exhaustive assignment enumeration and direct solver calls.

## Reproducible performance checks

`benchmark.py` separates compiled solver batches (including per-call mask setup
and cleanup) from whole CLI runs (including process startup, input reading and
parsing). It checks results against independent signed-CNF enumeration and checks
all assignment slots, including untouched slots. Use one frozen compiler binary
for both source versions: Cargo builds with another profile can overwrite a
binary under `target/debug`. Compiler and solver hashes are recorded in JSON.

```sh
taskset -c 14 python3 projects/neco-sat/benchmark.py --compiler /path/to/frozen-neco-rs \
  --baseline-project /path/to/fixed-baseline/projects/neco-sat \
  --output /path/to/new-results
```

Select `--candidate-entry solve_dpll --baseline-entry solve_propagating` to
compare decision-level propagation against root-only propagation. Both entry
selectors default to `solve`, and whole CLI measurements always use `solve`.
The JSON records the selected entries and DPLL counts from a separate, untimed
solve of each input. The timed DPLL API calls the same search and discards the
counters. Fixed cases include propagation chains at root, chains forced by a
decision in forward and reverse clause order, and an UNSAT formula with
conflicts after two decisions.

Run from the Felis root after building the compiler. `--trial` compiles the same
workloads but runs one solve/launch to estimate cost; those results are not the
formal comparison. The default uses a READY/GO/DONE pipe handshake: input arrays are initialized
before READY, the timer starts before GO and stops at DONE after the solve loop.
Process startup and final result checks are outside solver timing; fixed pipe
and scheduling overhead remains. `--solver-timing process` also includes startup,
array preparation and final checks, reproducing the older batch wall metric.
The default runs a warmup and seven samples per workload,
reporting median, min/max and median absolute deviation. `--project` selects the
candidate source project. The output directory must be new. `--baseline-project`
builds both versions and
alternates their order for each sample, keeping solver pairs adjacent and timing
CLI launches separately. Without it, the script measures one source version.
CPU affinity is recorded; choose an available CPU for your machine. Affinity and
avoiding work on its SMT sibling do not isolate the host from other processes.
Each child has a 120-second deadline; apply a separate whole-run limit, such as
`timeout 1200`, when running a bounded comparison.
The workloads cover empty formulas/clauses, early SAT and sparse variables,
late SAT, exhaustive UNSAT, and the 256-clause/2048-literal duplicate boundary.
Additional cases cover early nonzero SAT, interleaved positive/negative units and
free bits, late SAT without unit clauses, many clauses visited before rejection,
long clauses, and a dense 256-clause/2048-literal UNSAT formula without units.
Fixed extra distributions use two deterministic 12-variable random 3-CNFs, a
large tautology prefix before nonunit constraints, and mixed-sign long clauses.
Input hashes, all samples, source/compiler hashes and affinity are retained.
The primary comparison is the `late-sat12` solver batch; CLI results are reported
separately. Small-case batches remain sensitive to scheduling and process cost;
record competing CPU load and investigate regressions instead of claiming an
isolated or universal speedup.
