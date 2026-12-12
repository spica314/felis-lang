# Control Flow

Felis control flow returns values. `#if` expressions require an `#else`, and
normally completing branches must return compatible types. Each condition is
evaluated once; both branches are checked, while only the selected branch runs.

```felis
#fn choose : (condition : bool) -> i32 {
    #if condition { 10i32 } #else { 0i32 }
}
```

Use `#match` to select an ADT branch. Decompose products with `#let` patterns. The scrutinee is evaluated once;
its payload moves into the selected branch. Linear payloads cannot be discarded
with `_`.

## Match guards

Use `Token::int n #if i32_eq n 0i32 => ...` to select an arm using a pure
boolean condition. A guard runs once after its pattern matches; false tries the
next arm. A later unguarded arm is still needed for exhaustiveness. Guards can
use Copy pattern binders and Copy outer bindings, and cannot use Linear owners,
IO or control escapes. A pattern may also bind String, Array or Rc fields for
the body: `Token::text n text #if i32_eq n 0i32 => ...` inspects only `n`.
False guards preserve the whole owner; the selected body must explicitly
consume every Linear binder. All arms
are statically checked. See [declaration forms](reference/declaration-forms.md#cpu-match-guards)
for the complete CPU subset.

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

## Loop Control in Match Arms

On the Rust bootstrap CPU backend, match arms can `#break` or `#continue`
the lexically innermost enclosing loop. Arms do not introduce a loop boundary;
an inner loop has its own boundary, and a called function cannot control the
caller's loop. The same rules apply to statement matches and value matches,
including runtime ADTs and tuple/struct scrutinees. Nested constructor, tuple
and complete named-field patterns share these rules. Use parentheses to delimit
a constructor used inside another pattern. Candidates keep owners intact until
selection; an unmatched candidate never consumes its payload.

```felis
#type Step : Type[0] {
    next : i32 -> Step,
    stop : i32 -> Step,
}

#fn run_step : (step : Step) -> i32 {
    #loop (step : Step = step) {
        #match step {
            Step::next n => {
                #if i32_eq n 3i32 { #break n; };
                #continue (Step::next (i32_add n 1i32));
            },
            Step::stop n => { #break n; },
        }
    }
}
```

Only normally completing arms contribute to the match result type and save a
result. An escaping arm needs no dummy final value. If every arm escapes, the
match has no normal successor, including when used as a `#let` right-hand side.
Such a match can be the loop body's final expression. Statements or final
expressions after a definite escape are rejected. Exhaustiveness, ordinary arm
type agreement, effects, and linear ownership checks still apply to all arms.

`#continue` arguments are evaluated once from left to right before any next state
is installed. Owners must move into the next state or break result, or be
explicitly consumed on each escape path. Match effects propagate to the enclosing
function; bind an IO-producing match or loop with `<-`.

PTX does not currently lower `#match`, including match arms with loop control.
This feature's execution support is Linux x86-64 CPU only.

## Ownership at branch joins

Both branches are checked even when a condition is constant. Each normally
completing branch must consume or return the same live owners. Returning an
array from both branches permits another update after the join; freeing it on
only one branch does not. [The branch rejection fixture](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-reject-branch/src/main.fe)
illustrates the error. Fix it by freeing on both branches or returning an owner
from both branches. Non-returning process exit does not promise cleanup.

Loop state changes as a group: for scalar state `left` and `right`,
`#continue right left;` exchanges the old values. A called helper cannot break
its caller's loop. Match-arm escapes use the same current-state consumption
rules; [the owned-state practice](practice-01-owned-state.md) shows an owner and
an accumulated scalar travelling together into a break result.
