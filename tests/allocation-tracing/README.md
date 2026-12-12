# Observe owned Vec and String allocations

This Linux x86-64 fixture separates backing-array growth from the heap shells
created while reconstructing linear Vec/String values. It uses public
`std_core` APIs, including `vec_reserve`. It does not optimize the allocator or
change container ownership. Python 3 and permission to ptrace a child are needed
only for the explicit observer, never for compiler builds or generated programs.

From `felis-lang/`:

```sh
cargo build --offline --workspace
python3 -B tests/allocation-tracing/verify.py --neco target/debug/neco-rs --output /tmp/felis-allocations.json
python3 -B -m unittest discover -s tests/allocation-tracing -v
```

The driver builds one ELF into a temporary directory and runs serially. It
checks Vec u8 and String at lengths 0, 1, 7, 8, 9, 31, 32, 33, 127, 128, 129,
and 1024, initial capacities 0 and N (deduplicated when N=0), both with and
without reserving N additional elements before pushing. These are **92 distinct
conditions**, each with an untraced execution and two traced executions of the
same ELF. String reserves through `string_as_vec`, `vec_reserve`, and
`string_from_vec`; there is no new String reserve API.

The independent expected bytes are `index % 256` for all N bytes. The program
compares its observed length, capacity and write count at full i32 width against
the driver's independent doubling model. JSON `final_len`/`final_capacity` are
those expected values confirmed by successful comparison, rather than values
inferred from the process's eight-bit exit code. An incorrect expected capacity
must fail. Repeated runs must have identical whole/phase PC counts, request-size
histograms and requested bytes. Addresses may differ.

To run the fixture and its negative controls directly:

```sh
target/debug/neco-rs build tests/allocation-tracing/fixture -o /tmp/felis-allocation-example
chmod +x /tmp/felis-allocation-example
touch /tmp/felis-allocation-markers
/tmp/felis-allocation-example 9 0 0 16 0 /tmp/felis-allocation-markers > /tmp/felis-allocation-bytes
python3 -B tests/allocation-tracing/check_runtime.py /tmp/felis-allocation-example
```

Arguments are count, initial capacity, kind (0=Vec, 1=String), expected final
capacity, reserve (0/1), and an existing writable marker file. The marker file
is opened on a dedicated descriptor. Exit 1 means a result/write mismatch,
2 an invalid parsed argument, and 3 a marker open failure. Missing argv uses
the existing IO argument bounds failure. The matrix is bounded; this example
does not promise successful allocation for arbitrary i32-sized input.

## Measurement boundary and units

After argv parsing and marker-file setup, a single static-byte write of
`FELIS:BEGIN\n` starts the phase. A static-byte `FELIS:END\n` write ends it after
construction, optional reserve, all pushes, len/capacity queries and extraction
of the backing array. The marker writes allocate nothing inside the phase.
The final stdout write and backing free occur **after** the phase. Marker bytes
never enter stdout, which contains only the complete binary payload.

The observer adapts the existing child-only ptrace technique and filters
syscalls to executable ELF code segments. Loader/library syscalls are excluded.
It records mmap/munmap calls, requested mmap bytes, successful mappings,
per-PC size histograms and allocation generations, including the live set at
the end marker. The report retains events so address reuse can be reconstructed.
A new mapping at a reused address gets a new generation. Normal process exit
requires zero program-owned mappings and descriptors. The one backing owner at
the phase end is expected; its existence is not a leak.

Unknown/double/partial/failed unmaps, overlapping mappings, invalid/missing
markers, incomplete marker writes, resource residue and unexpected tracee
failure are errors. A deadline kills and reaps the child. The unit tests cover
mapping and marker corruption plus mocked EPERM handling; `check_runtime.py`
checks six actual rejection cases and an actual timeout/reaping path. A ptrace
permission failure is an error, never a successful zero-allocation observation.

`requested_bytes` is the sum of requested mmap lengths, including failed
attempts. It is neither RSS nor resident peak nor simultaneous live-byte peak.
`copied_bytes` is null: syscall tracing cannot measure memcpy traffic. There is
no timing or speedup claim. PC keys are virtual syscall instruction addresses
valid only together with the report's ELF SHA-256. Compiler and input hashes
are also recorded and rechecked. Unclassified purposes remain null; the driver
does not transfer classifications between binaries or invent a source map.

## Interpreting the observations

For the initial verified binary, phase mmap counts were:

| Container / N | capacity 0, push | capacity N, push | capacity 0, reserve | capacity N, reserve |
| --- | ---: | ---: | ---: | ---: |
| Vec / 9 | 18 | 13 | 15 | 14 |
| Vec / 33 | 44 | 37 | 39 | 38 |
| Vec / 1024 | 1039 | 1028 | 1030 | 1029 |
| String / 9 | 30 | 25 | 28 | 27 |
| String / 33 | 80 | 73 | 76 | 75 |
| String / 1024 | 2066 | 2055 | 2058 | 2057 |

These counts include querying length/capacity and extracting the array, not
just pushes. Reserve reduces repeated backing allocation but reconstructs
wrappers itself, even when existing capacity suffices. Therefore it need not
reduce the total number of mappings in every condition.

The returned backing owner identifies an actual allocation generation/site.
For initial capacity 0 without reserve, its growth site requests
1, 2, 4, ..., final capacity bytes (11 requests for N=1024). Initial capacity N
eliminates that growth site; reserve replaces it with a single backing resize.
The initial zero-length backing still requests one physical byte.

The report's `site_correlations` separately identifies sites observed exactly
N times across all lengths, initial capacities and reserve settings: one
32-byte site for Vec and 32-byte plus 16-byte sites for String. This is evidence
of push-correlated allocation, not automatic source attribution. Reading
[`vec_push`](../../std/std_core/src/primitive/vec.fe) and
[`string_push_u8`](../../std/std_core/src/string.fe) explains the distinction:
each push constructs a new Vec shell; String additionally constructs a String
shell. The native emitter's `shell_bytes`/`Operation::Variant` in
[`common_ir.rs`](../../neco-rs/neco-rs-codegen/src/common_ir.rs) allocates
8 bytes for the tag plus 8 per physical field word: Vec has three words
(array pointer/length and logical length), String one Vec pointer. Thus the
observed 32/16-byte per-push sites agree with these specific shell constructions,
while backing growth is independently evidenced by the surviving owner and
capacity-dependent requests. Other sites remain unclassified; pre-phase argv,
parsing and path setup allocations are included only in whole-process totals.
A future compiler that removes shells can change this pattern without violating
public Vec/String semantics.

This example concerns normal release of ordinary Vec/String owners. It does
not model process-lifetime LeakBox allocations, Rc graphs, CUDA ownership,
allocation-failure cleanup, or cleanup after fatal termination. The observer's
accounting is a development check, not a proof of general memory safety.
