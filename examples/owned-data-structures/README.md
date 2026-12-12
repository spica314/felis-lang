# Owned stack and queue

A Linux x86-64 CPU example of passing work lists between compiler phases without
source references or implicit drops. `owned-structures` is a library package;
`owned-structures-example` independently imports its public re-exports and moves
i32 node IDs 17 and 29 through a LIFO stack and FIFO queue. This is a fixed-capacity
example, not a generic standard collection or a solution for owning an AST.

From `felis-lang/`:

```sh
cargo run --offline -p neco-rs -- build examples/owned-data-structures
cargo run --offline -p neco-rs -- run examples/owned-data-structures
```

Success exits 0 without output. The workspace selects the example by default.
Consumers declare `"owned-structures": {"workspace": true}` in `dependencies`
and import, for example, `#use owned_structures::stack_push;`. See the
[consumer source](owned-structures-example/src/main.fe) and both manifests for a
complete example. All container operations are IO-free; the example uses IO only
to report a fatal constructor error or its result.

| Public operation | Consumes | Returns |
| --- | --- | --- |
| `stack_new capacity` / `queue_new capacity` | i32 capacity (Copy) | `Result StackI32 CapacityError` / `Result QueueI32 CapacityError` |
| `stack_push owner id` / `queue_push owner id` | owner and Copy i32 | `(owner, Result () CapacityError)` |
| `stack_pop owner` / `queue_pop owner` | owner | `(owner, Option i32)` |
| `stack_len owner` / `queue_len owner` | owner | `(owner, i32)` |
| `stack_free owner` / `queue_free owner` | owner | `()` |

Match `Result::ok` / `Result::err` and `Option::some` / `Option::none` explicitly.
A negative capacity returns `CapacityError::invalid_capacity` before allocating
backing storage. A full push returns `CapacityError::full`, preserving contents
and length. Capacity zero always returns full on push and none on pop; empty pop
preserves the owner. Allocation failure retains the existing fatal array/shell
contract; it is not a recoverable CapacityError. Free every normally returned
owner once, including after a failed push or empty pop.

The private `storage` module holds fully initialized `ArrayVL i32` backing,
capacity and length. Queue also holds head (next pop) and tail (next push).
For example, capacity 4 with head 3 and length 2 has this live order:

```text
slots:      0    1    2    3
           [B]  [ ]  [ ]  [A]
pop order: 3 -> 0       tail = 1
advance:   0 -> 1 -> 2 -> 3 -> 0
```

Indices advance by comparing with capacity-1, never by modulo. No array access
or index arithmetic runs on a capacity-zero empty/full branch. Unused slots
are not read. Each public entry checks physical capacity, `0 <= len <= capacity`
and queue indices/relationship. The relationship check avoids overflowing
head+len even for large metadata. Corrupt metadata traps through the existing
IO-free array prefix check before a read/write. The current compiler can expose
constructors through a private module: this example does not claim an abstract
type boundary against forged values, nor track scalar initialization in forged
arrays. Public construction initializes every slot to zero.

Construction takes O(capacity) initialization; push/pop/len perform O(1) work.
Free releases the existing scalar-array backing and wrapper. These describe
algorithmic work, not constant real time or zero wrapper allocations. Shells
may allocate while the owner is unpacked/rebuilt. No dynamic growth, generic
owning elements, implicit Clone/Drop, iterator references, thread support or
PTX support is supplied.

## Verification

From `felis-lang/`, with child ptrace permission and Python 3 for the explicit
resource observer:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures owned_data_structures -- --nocapture
```

The Rust driver compares runtime operations against independent Vec/VecDeque
models at capacities 0/1/3/7: empty/full, state after failure, drain/refill,
repeated wrap, and fixed-seed operation sequences including full-width i32 IDs.
The same input runs through API/CLI-built ELF under kernel-start/libc-start,
with byte-identical artifacts. Wrong tags and full-width expected values must
fail. Six negative sources reject duplicate use, use after free and an owner
that is never returned/freed. Invalid capacities and forged metadata have
separate tests. The existing ptrace observer checks actual mmap/munmap pairs
and live0 for the example and repeated boundary cycles. Normal release is
verified separately from fatal traps; fatal cleanup is not promised.
Python is never required by the compiler, the library or the generated example.
