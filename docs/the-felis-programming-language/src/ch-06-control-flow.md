# Control Flow

Felis control flow returns values. `#if` expressions require an `#else`, and
normally completing branches must return compatible types. Each condition is
evaluated once; both branches are checked, while only the selected branch runs.

```felis
#fn choose : (condition : bool) -> i32 {
    #if condition { 10i32 } #else { 0i32 }
}
```

Use `#match` to select an ADT or tuple branch. The scrutinee is evaluated once;
its payload moves into the selected branch. Linear payloads cannot be discarded
with `_`.

## Loop State

A `#loop` with state parameters receives initial values and returns values from
`#continue` or `#break`. State owners move between iterations:

```felis
#fn sum_to : (n : i32) -> i32 {
    #loop (index : i32 = 0i32) (sum : i32 = 0i32) {
        #if i32_eq index n { #break sum; };
        #continue (i32_add index 1i32) (i32_add sum index);
    }
}
```

Initial values are evaluated once from left to right. Every `#continue` must
provide one next value for each parameter. The arguments are all evaluated from
the current iteration before the next state is installed, so state swaps are
well-defined. Each normal loop path must continue, break, or diverge explicitly.

Arrays, strings, and other linear values can be loop state. Each branch and
iteration must return or consume every live owner exactly once. Local allocation,
array access, and freeing do not require IO. Effects in a branch or loop still
propagate to the enclosing function and require `#with IO` when they perform
external operations.

The Rust bootstrap supports scalar and aggregate control-flow values on the CPU
backend. PTX supports the documented scalar, tuple, struct, and DeviceView cases;
see [PTX and CUDA](ch-12-ptx-and-cuda.md).
