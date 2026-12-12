# Practice: Data and Sharing

Goal: compare a consuming recursive fold with an explicitly shared immutable
payload. Features: recursive ADT, match, named recursion, Rc share/read/release,
and a separate LeakBox example. Evidence: **CPU executed**, Linux x86-64.
Complete [source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-data-sharing/src/main.fe),
[manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-data-sharing/neco-package.json), and
[README](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-data-sharing/README.md).

```sh
./target/debug/neco-rs build tests/testcases/book-data-sharing -o /tmp/book-data-sharing
/tmp/book-data-sharing
```

Run from `felis-lang/`. Expected: exit 0 and no output; the value checked is 42.

## Fold ordinary data

`sum (List::cons 20i32 (List::cons 22i32 List::nil))` consumes a list.
The nil branch returns zero; the cons branch calls `sum` on the tail and adds
the Copy head. Every recursive payload is consumed by a successive match.
No shared owner is silently created by calling the recursive helper.

## Give each shared owner a name

`child` owns a scalar Rc holding 42. `rc_share i32 child` returns `child` and
`shared`, two owners of the same allocation. `shared` moves into the immutable
`Parent { child = shared }` payload; `rc_new Parent` owns that parent allocation.
The concrete binding `rc_read:Parent` supplies `parent_read`:

```felis
#let (parent, payload) = parent_read parent;
#let Parent { child = retained } = payload;
rc_release Parent parent;
#let (retained, value) = rc_read i32 retained;
rc_release i32 retained;
rc_release i32 child;
```

This exact sequence is in `main`. Reading Parent retains its child. Releasing
the last parent releases the child owned by the parent allocation; `retained`
survives as another owner. Scalar read returns `retained` with the Copy value.
Both remaining child owners are released. This source review accounts for the
normal path; exit 0 alone is not a memory-allocation counter measurement.

`rc_read` rejects this non-Copy Parent payload. `rc_read_shared Parent owner`
provides the same explicit sharing behavior as this type-specific read binding.
Generic helpers require `RcPayload t`; this is not an arbitrary `T` deep clone.
Share is not independent storage. Mutable arrays/String are not Rc payloads;
this example does not use an array of Rc or `Vec (Rc T)`.

## Deliberately retain a process-lifetime value

The final short example moves `value` into `leak_box_new i32`, copies the
handle, and reads 42 with `leak_box_read`. It does not free that allocation.
Container cleanup would free slots holding handles, not LeakBox payloads.
Use Rc when explicit reclamation is required; repeated LeakBox allocation grows
retained memory. Read [ADTs](ch-07-structs-and-types.md),
[owned memory](ch-08-owned-values-and-memory.md), and the
[JSON API restrictions](reference/standard-library.md) before extending the example.
