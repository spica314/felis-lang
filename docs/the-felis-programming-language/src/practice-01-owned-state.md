# Practice: Owned State

Goal: update an owned array, accumulate a result, and keep the owner available
for another operation. Features: tuple/struct bindings, if, loop, owner-return,
and independent Clone. Evidence: **CPU executed** on Linux x86-64.

Complete [source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-owned-state/src/main.fe),
[manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-owned-state/neco-package.json), and
[README](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-owned-state/README.md) are the source of truth.
From `felis-lang/`:

```sh
./target/debug/neco-rs build tests/testcases/book-owned-state -o /tmp/book-owned-state
/tmp/book-owned-state
```

Expected: exit 0, empty stdout/stderr. The program asserts both length 0 and 4.

## Carry both owner and scalar state

`update` receives `values` and `n`. Its loop state contains the array, an index,
and the total. Each read returns the same storage owner with a Copy element:

```felis
#let (values, old) = array_get values index;
#let next = i32_add old 1i32;
#let values = array_set values index next;
#continue values (i32_add index 1i32) (i32_add total next);
```

This is the loop body in `update`, not a standalone program. Reading consumes
the prior binding; rebinding installs the returned owner. Continue passes the
updated owner and both scalar next-state values together. Break returns the
owner and total, which `update` places in `State { values, total }` using the
source's explicit field assignments. The caller completely destructures State.
For an empty array the guard breaks before any read. Starting with four zeroes,
one update produces four ones and total 4.

## Observe independent storage

`check` clones the updated array via `Clone::clone (ArrayVL i32) values` and
binds both returned owners. Updating the clone produces four twos and total 8.
`read_sum` separately reads the original, confirming total 4. Both arrays are
freed before the scalar success code is selected. The empty case has totals 0.
A fatal allocation failure is not a cleanup-tested normal return.

## Learn from rejected ownership paths

[Moved reuse](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-reject-moved/src/main.fe) frees the
same old binding twice. Fix it by consuming that owner once; if two independent
arrays are needed, first bind both results of Clone. [Branch mismatch](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-reject-branch/src/main.fe)
frees only on one branch. Fix it by returning an owner on both branches, or by
freeing it on both. Neither `_` nor shadowing supplies an implicit destructor.
See [syntax](ch-03-syntax-basics.md), [control flow](ch-06-control-flow.md), and
[ownership](ch-08-owned-values-and-memory.md).
