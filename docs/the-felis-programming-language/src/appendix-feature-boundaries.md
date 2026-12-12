# Appendix: Feature Boundaries

Use this table with the public Rust bootstrap (`neco-rs build` / `run` / `test`).
**CPU executed** means Linux x86-64 result assertions; **PTX generated** means
embedded kernel generation; **CUDA executed** additionally means a real Driver
and device. Every CPU/PTX build performs executable source validation, but is
not a general proof checker. **Syntax parsed** alone carries no runtime claim.

The fixtures linked here are the reproducible sources; run commands appear in
the practice chapters and their READMEs. CUDA requires `libcuda.so.1` and a
working device. No unpublished change records are needed to interpret this table.

| Source family | Validation and CPU evidence | PTX / CUDA evidence | Boundary |
| --- | --- | --- | --- |
| i32/i64/f32/u8/bool/unit | [primitive fixtures](https://github.com/spica314/felis-lang/tree/main/tests/testcases/i32-ops), CPU executed; [numeric contracts](reference/numeric-contracts.md) | [i64 GPU fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/i64-bit-operations-cuda), generated and CUDA tests available | Preserve target-specific numeric contracts; no inferred universal overflow/NaN policy |
| Tuples and nominal structs | [owned state](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-owned-state), CPU executed with owner-return and named-field binding | [host/device](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-host-device), generated view tuple and CUDA executed | Numeric tuple projections rejected; CPU tuple/struct match supported; owned products are linear |
| ADT / recursive data | [sharing practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-data-sharing) and [Nat](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-nat), CPU executed | Runtime ADT match rejected in PTX | CPU nested constructor/product patterns; no or/literal/range patterns |
| Named functions / recursion | [List fold](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-data-sharing/src/main.fe), CPU executed | Named kernel/helper lowering, generated | Named calls do not imply closures, arbitrary function values, or higher-order calls |
| Closed type aliases | [String/array fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/type-aliases), CPU executed; module/package identity, private exposure and cycle rejection | Scalar/DeviceView aliases generate PTX stores in [focused tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/type_aliases.rs) | Transparent type/layout/ownership; no generic or recursive alias declarations; ordinary public signatures and constructor/field access also checked |
| Explicit type arguments / Option / Result | [library practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-library-errors), CPU executed | Concrete supported scalar specializations only; [trait PTX fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/trait-ptx-launch) | Unknown values require declared Copy for duplication/discard; [local type-result annotation](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-reject-type-metadata) rejected; earlier Copy parameter Type fields supported on CPU; general dependent equality and broader universes unsupported |
| Binding / if / loop | [owned state](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-owned-state), CPU executed; [moved](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-reject-moved) and [branch](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-reject-branch) rejected | Guarded kernel and view returns generated / CUDA executed | All normal paths consume owners; no live-owner shadowing or owner wildcard discard |
| ADT match / loop escape | [loop-control tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/control_flow.rs), CPU test coverage | Match not lowered to PTX | Exhaustive alternatives, compatible normal values; guards inspect Copy binders in mixed owning patterns; escape targets innermost lexical loop |
| Array / ArrayVL | [owned state](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-owned-state), CPU executed | Host owners transfer to numeric device storage | Numeric, initialized LeakBox, and concrete explicit Rc APIs; not arbitrary `T` storage |
| Vec / String / StaticBytes | [Clone fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/clone-owned-cleanup), CPU executed | StaticBytes carries generated PTX; host containers are not device payloads | Vec length differs from capacity; String is bytes, no Unicode validation; StaticBytes is Copy and not freeable |
| PathBuf / argv / file IO | [file practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-byte-file-io), CPU executed on empty/short/multi-buffer/error inputs | Host IO only | Check argc, negative syscall status, partial IO and zero write; descriptor lifetime is manual |
| Rc / LeakBox | [sharing practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-data-sharing), CPU executed | CPU handles rejected as device elements | Concrete immutable payload rules, type-specific read retains children; LeakBox intentionally never releases allocation |
| Standard Clone / Copy / user traits | [Clone/Copy fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/clone-copy-traits) and [trait tests](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/traits.rs) | Supported value-copy Clone and static dispatch have PTX tests | Copy is structural; Clone semantics depend on payload; no runtime dictionaries, no blanket Rc-array Clone |
| DeviceView / typed launch / IO + PTX | [GPU practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-host-device), CPU reference executed | Three-buffer PTX generated and CUDA executed | Bounds/races are author's responsibility; synchronous launch; fatal driver errors can trap |
| BF16 warp MMA | CPU calls rejected | Packed tuple intrinsic, sm_80+, uniform loops and finite collective-free reconvergence in each helper context. Fixed one-dimensional block shape with 32 threads by default, or an explicit `#block_x`. [Contract](reference/owned-io-ptx.md#bf16-warp-mma) | Real CUDA fixtures check lane mapping, runtime-shape guarded tails and Driver JIT HMMA. Lean numerical proof is outside this verification. |
| Module / package / workspace | [library practice](https://github.com/spica314/felis-lang/tree/main/tests/testcases/book-library-errors), CPU executed | Same import surfaces for reachable PTX | Explicit public API, private names rejected, nominal declaration identity; workspace membership does not export everything |
| Prop / theorem / forall / Type[u] | [Eq and Nat](ch-13-propositions-and-proofs.md), normal-build proof gate and explicit logical audit; ordinary Nat CPU executed separately; [checked local witnesses and direct inductive data symbols](reference/proof-checking.md#erased-runtime-witnesses) erase before runtime lowering | General proof arguments, transport and owned-list views unsupported | Explicit [logical audit](reference/proof-checking.md) checks standard Eq/Nat addition and [general List length proofs](reference/proof-checking.md#verified-list-functions) with structural decrease; general termination and Rust-kernel soundness remain unproved |

Finite frontend metadata is also exercised by the
[contextual metadata](https://github.com/spica314/felis-lang/blob/main/tests/testcases/contextual-metadata/README.md) and
[recursive evidence](https://github.com/spica314/felis-lang/blob/main/tests/testcases/recursive-evidence/README.md) public
API/CLI fixtures with both CPU startup modes. This includes initialized Copy
Type fields, finite Copy/Linear/Rc loop evidence, regular recursive reconstruction
and exact nominal constructor kinds. The
[writer/universe fixtures](https://github.com/spica314/felis-lang/blob/main/tests/testcases/canonical-evidence/README.md)
also cover no-write storage loops, uniform recursive array writes, pure Type-result
projection annotations and exact nonzero universe levels. General writer/callback
cycles and arbitrary dependent equality remain unsupported. Mixed fresh/process
recursive Rc roots can carry explicit runtime ownership alternatives, including
loop and nested-break cases, with verified clone-result ABI and normal cleanup.
Proved fresh storage roots can be distinguished; unproved aliases remain
conservative. Multi-argument Type-result projections preserve binding identity.
Type/kind evidence has no runtime operand; associated effects still execute
once per source invocation. Runtime ownership, alias masks and callbacks are
separate proofs. Process-lifetime allocations, LeakBox and fatal-exit residue
retain their existing contracts. See [compiler boundaries](https://github.com/spica314/felis-lang/blob/main/docs/compiler-ir.md)
for the detailed supported forms; no CUDA lifetime extension follows from
these metadata checks.

For exact APIs use [standard library](reference/standard-library.md),
[owned values](reference/owned-values.md), and [owned IO/PTX](reference/owned-io-ptx.md).
Internal compiler IR acceptance is not a replacement for a public-path check.
Unverified forms are not labelled rejected without an observed boundary.

Next projects: [JSON](https://github.com/spica314/felis-lang/blob/main/std/std_json/src/lib.fe) uses process-lifetime
LeakBox nodes and supports a restricted syntax; [Safetensors](reference/standard-library.md)
and [PLaMo](https://github.com/spica314/felis-lang/blob/main/projects/plamo-3-translate-0.8b/README.md) have their own validation and
resource contracts; [ray tracing](https://github.com/spica314/felis-lang/tree/main/projects/ray-tracing-in-one-weekend-using-ptx) demonstrates
a larger rendering workload. These are further reading, not claims of arbitrary
JSON, parser cleanup, or portability to every GPU.
