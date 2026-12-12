# Compiler build measurements

Run explicitly from `felis-lang/` on Linux x86-64. Only Rust std and Linux
process APIs are used. Normal Cargo builds/tests do not run this driver or
require Python, a GPU, checkpoints, network access or other build tools.

```sh
cargo build --offline --workspace --release
rustc --edition 2024 -O tests/compiler-benchmarks/main.rs -o /tmp/neco-compiler-benchmark
/tmp/neco-compiler-benchmark --neco target/release/neco-rs --output-dir /tmp/neco-compile-results
```

The output directory must be new and outside the source root; it is retained
with `report.json`, input inventories, a source snapshot and per-run logs.
Use a different directory for each experiment. The default profile label is
`release`; `--profile LABEL` records a caller-provided label and does not rebuild
or attest to the compiler's build flags. Keep the actual Cargo command and
Rust version with results. The source inventory includes Rust sources, but the
supplied executable hash does not prove that it was built from those sources.

The default is one warmup followed by five measured runs **per mode and case**.
Each case runs uninstrumented and then instrumented, serially. Select cases with
repeated `--case NAME`, change `--repetitions N`/`--warmups N`, or use
`--whole-only` with a compiler that has no phase instrumentation. `--root PATH`
selects the input root (default current directory). A local exported tree can
avoid repeated remote-filesystem reads; record and verify its inventory against
the intended workspace before exporting measurements. Snapshot/fingerprint work
is outside measured compiler wall time. Do not edit inputs or the compiler
while running.

| Case | Package input | Output basename | Timeout | Startup |
| --- | --- | --- | --- | --- |
| hello-world | tests/testcases/hello-world | hello-world | 30s | kernel-start |
| std-json-1 | tests/testcases/std-json | std-json-1 | 120s | kernel-start |
| next-week | projects/ray-tracing-the-next-week-using-ptx | next-week | 120s | libc-start |
| scale-0/64/256/1024 | generated flat i32 add chains | scale | 30s | kernel-start |

Output basenames are part of case selection. In particular, std-json-1 parses
the whole multi-entry std-json package before selecting its binary. The ray
tracer includes dependency processing and PTX publication, without executing a
GPU. Scale executables compare the result at full i32 width against the chain
length before returning exit 0/1; they never compare a large value with an
8-bit OS exit status. Each scale executable has a separate five-second timeout.

## Input and artifact isolation

The snapshot is a superset of `.fe`, `neco-package.json`, `.rs`, Cargo manifests/
lockfile and Rust toolchain files under the root. It is not a reachable dependency
graph or an inventory of runtime inputs/models. `target`, `.local`, `.neco`,
`.git`, `node_modules` and `.venv` directories are excluded. Relevant source or
directory symlinks are rejected instead of silently following external inputs.
The benchmark never migrates model data or modifies existing workspace links.

SHA-256 fingerprints use sorted relative UTF-8 paths. The inventory digest
concatenates each path's little-endian u64 byte length, path bytes and its
64-byte lowercase hexadecimal content hash. The before-copy original inventory,
a fresh after-copy inventory and the destination must agree. Per-file hashes
are retained in `inventory.json`; `snapshot-inventory.json` additionally records
generated scale sources. Inputs and the supplied compiler are reread before
and after every run and at completion. A mismatch fails the experiment.
These are sampled content checks, not filesystem locking against adversarial
transient edits that are reverted between checks.

Before **every** compiler process the driver removes the prior ELF output and
all `.neco` directories inside its own snapshot. ELF and every published PTX
file are recorded with SHA-256 and byte length and must match across repetitions
and measurement modes. All nine expected next-week PTX files are required even
on its first run. Original `.neco` directories are never copied, removed,
or used as caches. The retained final artifacts belong to the last run;
per-run hashes and logs remain in the report/output directory.

## Times, records and failure handling

The first launch is explicitly flagged and warmups are excluded from summaries.
A new process is not a cold filesystem cache measurement: OS caches and machine
load are uncontrolled. Wall time uses `Instant` immediately before spawn through
compiler/group wait completion (1ms polling for the leader). Linux `wait4`
supplies per-child user/system
seconds and `ru_maxrss` in KiB. It is not a simultaneous process-tree peak or a
phase peak. The driver makes no estimates for unmeasured properties.

For a successful instrumented CLI `build`, setting `NECO_RS_BENCH_PHASES=1`
prints four stderr lines:

```text
neco-bench-v1 schema=checked-source-ssa-v2 phase=parse_root seconds=0.001234567
```

The four phases are:

- `parse_root`: initial package/workspace parse.
- `selection`: output-name/default binary selection, including filtering.
- `checked_source_ssa`: dependency parsing, frontend type/effect/ownership checks,
  specialization, SSA, first ordinary/owned verifier calls and PTX bodies.
- `verified_artifact_publication`: additional verification, native image/ELF
  construction, PTX and ELF file writes and executable permissions.

The versioned phase schema describes boundaries, not implementation pass names.
Update it when those meanings change. Existing `NECO_RS_TEST_TIMINGS` records
are separate; the driver disables them. Normal builds emit no benchmark record.
All verifiers and execution order remain present. API/run/test calls may emit
partial phase sets with this environment variable; only CLI `build` is the
complete benchmark protocol.

Each record must appear exactly once with a known schema/phase and finite,
nonnegative seconds. The sum must not exceed process wall time. Startup, CLI
handling, record output, drops and waiting are outside phases, so equality is
not required. The report records wall summaries and paired on/off results;
`instrumentation_wall_delta_seconds` is the on median minus the off median;
the difference includes instrumentation overhead and uncontrolled load/cache
variation, and is not an optimization claim or a CI performance threshold.

Compiler failure, signal, timeout, missing/invalid ELF, differing artifacts,
source/compiler changes and missing/unknown phase records fail with exit 1.
Successful measured sample count and median/min/max are reported separately;
failed runs never enter successful timing statistics. A validation failure keeps
the observed compiler measurement (if it ran) alongside the failed run status;
a compiler exit 0 is insufficient when artifacts/records/inputs fail. A failed
case stops the experiment, retaining logs/report; early snapshot/configuration failures report
the error on stderr and leave the partial directory. Timeout sends SIGKILL to
the dedicated process group. The explicit driver enables Linux subreaping,
waits for the compiler leader and reaps orphaned descendants in that group;
the same cleanup also runs on normal completion/error. This covers descendants
that
remain in the group, not programs intentionally escaping it via a new session.

## Explicit driver checks

```sh
rustc --edition 2024 --test tests/compiler-benchmarks/main.rs -o /tmp/neco-compiler-benchmark-tests
/tmp/neco-compiler-benchmark-tests --test-threads=1
rustfmt --edition 2024 --check tests/compiler-benchmarks/main.rs tests/compiler-benchmarks/sha256.rs tests/compiler-benchmarks/tests.rs
```

These tests use Linux `/bin/sh` only as a fake compiler/process tree, never as
part of the real compiler or the driver. They cover SHA-256 standard vectors,
phase validation, successful isolation, old uninstrumented compilers,
source/binary changes, artifact failure/mismatch, process failure, JSON escaping,
statistics and timeout/normal-completion descendant termination and reaping.
Ordinary Cargo regressions
remain independent of benchmark timings.
