# Numeric contracts

This page separates confirmed numeric behavior from properties that have not
been established across CPU and PTX. Import the exact primitive operation from
`std_core::primitive::{i32,i64,u32,u64,f32,u8}`; see [standard library](standard-library.md#primitive-module) and the
[existing numerical contract](https://github.com/spica314/felis-lang/blob/main/docs/compiler-ir.md#numerical-contract-and-existing-target-differences).

| Operation | Confirmed contract / evidence |
| --- | --- |
| Typed literals | Suffixes choose the type; signed i32/i64 literals include their minima; byte characters are ASCII with documented escapes |
| i64 xor/shl/shr | All 64 bits; zero-fill right shift; low six shift-count bits on CPU/PTX, including 64 and -1; [CPU fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/i64-bit-operations) and [CUDA fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/i64-bit-operations-cuda) |
| Explicit conversions | Named conversion functions, no implicit tuple-element conversions; not a blanket out-of-range float conversion guarantee |
| f32 arithmetic/comparison | Concrete [f32 fixture](https://github.com/spica314/felis-lang/tree/main/tests/testcases/f32-ops) and [CUDA arithmetic](https://github.com/spica314/felis-lang/tree/main/tests/testcases/cuda-compile-ptx-f32-launch) results; no comprehensive NaN/subnormal/rounding guarantee established here |
| Integer add/subtract/multiply | i32/i64 retain the low 32/64 bits on CPU/PTX; CPU u8 truncates to 8 bits. PTX u8 arithmetic is rejected. This width behavior does not define division faults |
| Checked i32 add/multiply | Pure `std_core::primitive::i32::{i32_checked_add,i32_checked_mul}` return `Option i32`: some for an in-range mathematical result, none only for overflow. CPU guarantee; operands widen to i64 before arithmetic and narrow only after range checks. Existing wrapping operations are unchanged; this is not a checked i64 or PTX guarantee |
| i32 shifts | CPU masks counts through x86 hardware; PTX out-of-range counts must not inherit that mask without target-specific validation |
| Division/remainder | CPU signed i32/i64 and unsigned u8; selected zero and MIN/-1 signed division cases trap with SIGFPE. PTX supported operations retain their own behavior, not a shared exceptional-value rule |
| Unsigned u32/u64 | Full 32/64-bit wrap arithmetic, unsigned comparison/division/remainder, zero-fill shifts with masked counts, and all integer conversion pairs; [CPU/PTX/CUDA vectors](https://github.com/spica314/felis-lang/blob/main/neco-rs/neco-rs/tests/runtime_fixtures/unsigned.rs). Evaluated zero divisors exit 101 on CPU and trap on PTX |
| Integer conversions | CPU i32→i64 sign extends, u8 widens unsigned, narrowing takes low bits; PTX emits i32↔f32 and integer conversions involving u32/u64 |
| f32 exceptional values | CPU unordered NaN Eq/Lt/Le are true and Gt/Ge false in the tested profile; PTX ordered comparisons differ. No CPU/PTX NaN payload or signed-zero-result equality guarantee |
| Exceptional float conversions | Out-of-range/NaN results, changed floating-point environment, and comprehensive cross-target agreement remain unverified |

Keep tutorial inputs within verified ranges. The book's integer GPU example
uses only 0 through 13; its file-byte counter explicitly checks i32 overflow.
This page does not change numerical implementation or add a universal arithmetic
policy. [The book](../ch-04-values-and-primitive-types.md)
introduces values; mathematical Eq propositions are separate from primitive bool
equality.
