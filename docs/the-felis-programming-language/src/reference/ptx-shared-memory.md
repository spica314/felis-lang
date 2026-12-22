# Static shared memory and block synchronization

`std_core::ptx` provides `SharedView i32` and `SharedView f32`, a per-thread
linear capability for static storage shared by all threads in one CUDA block.
These capabilities are distinct from global `DeviceView` and host `ArrayVLPTX`
owners. Each block has independent storage; its contents are initially undefined
and its lifetime ends with the kernel. No host allocation/free is involved.

```felis
#let scratch <- shared_i32 64i32;
#let scratch <- shared_set scratch tid_x tid_x;
#let _ <- block_barrier ();
#let (scratch, other) <- shared_get scratch (i32_sub 63i32 tid_x);
#let output <- device_set output tid_x other;
#let _ <- block_barrier ();
#let _ <- shared_end scratch;
```

This fragment requires exactly 64 threads in a one-dimensional block, and enough
global output space. See the complete
[exchange example](https://github.com/spica314/felis-lang/blob/main/tests/testcases/ptx-shared-exchange/main.fe) for linearizing
3D thread coordinates, multiple blocks and partial input tiles. The launch must
satisfy each example's stated geometry; these examples do not add a runtime check
for their 64-thread precondition.

## API and storage identity

Import each operation and `SharedView` from `std_core::ptx`:

| Operation | Contract |
| --- | --- |
| `shared_i32 length` | Creates `SharedView i32` for a static array |
| `shared_f32 length` | Creates `SharedView f32` for a static array |
| `shared_set view index value` | Consumes/returns the capability and stores one element |
| `shared_get view index` | Returns `(view, element)` |
| `copy_to_shared_v4 source source_index destination destination_index` | Copies four 32-bit words from a `DeviceView` to a `SharedView` and returns both views |
| `copy_to_shared_v4_async source source_index destination destination_index` | Issues the same copy asynchronously on sm_80 and returns both views |
| `copy_to_shared_v4_async_ca source source_index destination destination_index` | Issues an asynchronous copy on sm_80 with a cache hint for all levels and returns both views |
| `block_barrier_wait_async ()` | Waits for each thread's outstanding async copies, then synchronizes all CTA threads |
| `shared_ldmatrix_x2 view row_index` | Warp-cooperatively reads two 8×8 matrices of 16-bit values and returns the view and two packed `u32` words per lane |
| `shared_ldmatrix_x4 view row_index` | Warp-cooperatively reads four 8×8 matrices of 16-bit values and returns the view and four packed `u32` words per lane |
| `shared_end view` | Consumes the capability, returns `()`; emits no free |
| `block_barrier ()` | Returns `()` after a full-block barrier |

The length must lower directly to a positive compile-time `i32` constant.
Runtime lengths and computed expressions are conservatively rejected. Every
element occupies four bytes, aligned to four bytes. The compiler checks
multiplication and the sum of static allocation sizes against the 32-bit shared
address range. Actual per-block hardware capacity can be smaller: a driver module
load or launch error remains an error through the existing CUDA status APIs.

A declaration is allowed only in the root kernel's entry block, before any control
flow split or loop. Each declaration instruction names a distinct PTX `.shared`
symbol. All threads in a block refer to that same symbol. Two declarations create
distinct regions, even when their type and size match. Declarations inside helpers,
loops and conditional arms are rejected. Helpers may receive, use and return an
existing capability. Reusing a region across iterations means carrying that same
capability through the loop, with the required synchronization around each phase.
Recursion is outside the supported collective subset.

A `SharedView` cannot become a host value, kernel launch argument/result, global
view, user struct/ADT field, owned heap array element or CUDA owner. It cannot be
copied or used after `shared_end`. Ending one thread's capability does not prove
that other threads have finished accessing the region and does not synchronize.
The linear check tracks each thread's use of its capability; it does not establish
exclusive access across threads.

Static shared arrays have 16-byte alignment. `copy_to_shared_v4` accepts
32-bit `i32`, `u32` or `f32` elements and preserves their bits. Both indices
count elements and must be multiples of four. The device view base must also
be 16-byte aligned. Each view must have four accessible elements at its index.
The copy does not synchronize threads. Use a barrier before another thread
reads the copied words.

On sm_80, `copy_to_shared_v4_async` uses `cp.async.cg.shared.global` for
global-level caching. `copy_to_shared_v4_async_ca` uses `cp.async.ca.shared.global`
to allow caching at all levels, including L1. Both hints have the same alignment,
bounds and synchronization contract. Threads must leave the destination untouched and
keep the source valid and unmodified until `block_barrier_wait_async ()` completes.
That barrier first waits for the issuing thread's copies with `cp.async.wait_all`
and then synchronizes the CTA. Ordinary `block_barrier` does not wait for the copies.
These primitives do not check outstanding copies or overlapping accesses. The
kernel author must place the wait before reading or reusing the copied region
or exiting the kernel.

The matrix loads accept `SharedView i32` or `SharedView f32`. The index is
in 32-bit elements and each supplied row start must be 16-byte aligned and
in bounds for four words. Lanes 0–7 supply the eight row addresses of the first
matrix, lanes 8–15 the second, lanes 16–23 the third, and lanes 24–31 the fourth.
For `x2`, the first two groups supply the rows. The full warp participates in
each operation. Use `#with sm_80` and a block with a multiple of 32 threads.

## Phases and participation

The compiler emits typed `ld.shared` / `st.shared` instructions and reserves
barrier ID 0 for `bar.sync 0`. Barrier has external, read and write effects;
shared loads/stores have memory effects. Optimizers must preserve their ordering.
No participant-count or subgroup-barrier API is exposed.

Every block thread must reach barriers in the same order and the same number of
times. Kernel scalar parameters, block IDs and block dimensions are block-uniform.
Thread IDs, lane IDs and memory loads are varying, even if an application expects
identical values. Arithmetic propagates uniformity; a varying choice between
different uniform values becomes varying. A warp-uniform condition such as
`warp_index == 0` is insufficient for a block barrier.

Uniform branches and loops are supported. A varying branch can perform finite
collective-free work, then all paths must reconverge before the barrier. A varying
loop count, early exit, unproved reconvergence or helper call that can skip a
barrier is rejected. These checks run on core IR with call-context information
and again after helper inlining. Explicit `#return` in PTX remains unsupported.
Other traps and unproved recursive/nonterminating paths are conservatively
restricted. Failed global access/other execution faults do not promise barrier
completion or a recoverable partial result.

A safe reusable-scratch phase is:

1. Each thread writes its assigned elements, including padding for invalid inputs.
2. Every thread calls `block_barrier ()` before reading another thread's writes.
3. Threads read the completed tile and compute their outputs.
4. Every thread calls `block_barrier ()` before any thread overwrites scratch.

For a partial tile, guard global accesses while keeping all block threads in both
barriers. Initialize every shared element that will be read, including padding.

## Caller responsibilities

The compiler checks type/target separation, linear capability use, static sizes,
declaration identity restrictions and conservative collective participation.
It does **not** prove bounds, initialization or general race freedom. Shared
accesses do not insert bounds checks. The caller must keep indices in range,
initialize before reading, avoid overlapping writes in one phase, and ensure the
launch geometry and all global memory accesses satisfy their preconditions.
A barrier makes preceding shared writes visible within the block; it does not
resolve concurrent writes to the same element. It does not synchronize blocks.
This API adds no atomics or general race-freedom proof.

Static shared bytes are encoded in the kernel. Existing typed/loaded launch ABI,
synchronous stream-0 behavior and dynamic shared bytes = 0 are unchanged. Global
DeviceView operations, MMA instructions/warp constraints, PTX 7.0 and existing
sm_52/sm_80 targets keep their contracts.

## Examples and verification

The [three-phase tile sum](https://github.com/spica314/felis-lang/blob/main/tests/testcases/ptx-shared-reduction/main.fe) reuses
one f32 array. All 64 threads cooperatively load one element (or zero padding),
then each computes the same tile sum in increasing element order. The second
barrier protects scratch reuse. Results go to a separate output region in the
same global allocation. The [global-only version](https://github.com/spica314/felis-lang/blob/main/tests/testcases/ptx-global-reduction/main.fe)
uses the same arithmetic order and output layout for comparison. These are small
correctness/reuse examples, with redundant reductions per output lane; they do
not claim an optimized parallel reduction.

From the published `felis-lang/` root, CPU-only compiler checks:

```sh
 taskset -c 6-7 cargo test -p neco-rs --test ptx_shared -j 2 -- --test-threads=2
```

Explicit GPU checks require GPU allocation and CUDA execution permission:

```sh
 CUDA_VISIBLE_DEVICES=0 NECO_RS_TEST_CUDA=1 timeout 60s taskset -c 6-7 \
   cargo test -p neco-rs --test ptx_shared -j 2 \
   shared_cuda_multiwarp_blocks_partial_tiles -- --ignored --exact --nocapture
```

The checker uses multiple warps, multiple blocks, 2D/3D block geometry, partial
tiles, three phases and independent CPU references. Integer exchange is exact;
f32 input values are bounded multiples of 1/8, with sequential tile/phase sums
and output absolute tolerance 1e-5, relative tolerance 0. Inputs must remain
byte-identical. An external timeout detects hangs; it does not prove safety.
Compute Sanitizer memcheck, racecheck and synccheck can run the same Python checker
against the three generated PTX files. CPU PTX-string tests alone are not GPU
validation.

`tests/ptx_shared_check.py exchange.ptx shared.ptx global.ptx --benchmark` adds
matched comparisons: n=8192 and 65537, block=(64,1,1), ceil(n/64) blocks, three
input planes and a separate output plane. Five warmups precede 21 samples per
kernel/size. The primary metric is median synchronized launch wall microseconds
including matching Python/ctypes overhead; module JIT, allocation and transfers
are excluded. Each sample launches once then synchronizes. Order is global/shared
for the first size and reversed for the second. Small-kernel results include
launch overhead and are not a device-instruction-only timing or a universal
speedup claim. The checker prints device, driver, exact geometry and all samples.

### Measured example results

On 2026-11-10, the three examples passed all 12 cases on NVIDIA RTX A4000,
CUDA driver 13040. Compute Sanitizer memcheck and synccheck reported zero errors;
racecheck reported zero hazards, errors and warnings for those cases. These
observations cover the stated examples, not arbitrary client programs.

The matched comparison above produced these median synchronized launch times:

| n | grid x | Global-only (µs) | Shared (µs) |
| --- | --- | --- | --- |
| 8192 | 128 | 23.355 | 9.719 |
| 65537 | 1025 | 40.759 | 12.664 |

Both versions passed the same CPU numerical comparison before timing. The fixed
examples and overhead-inclusive metric explain the scope of this result; larger
applications and different GPUs may behave differently.
