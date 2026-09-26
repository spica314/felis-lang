# Owned Values and Memory

Felis has no source reference types or mutable reference bindings. `& T`,
`&^ T`, `#letref`, `#excl`, `#borrow`, and `#alloca` are rejected. Use values,
function results, tuples, and control-flow state to pass data.

Numbers, booleans, unit, and aggregates made only from copyable fields can be
reused. Arrays, Vec, String, PathBuf, Rc handles, and aggregates containing
these resources are linear. Passing or returning one moves ownership. Every
normal path must return, store, or explicitly free each owner once; Felis has no
implicit destructor.

## Reads and updates

Array reads return the owner and copied element. Updates consume the old owner
and return the replacement:

```felis
#let values = array_new i32 4i32;
#let values = array_set values 0i32 7i32;
#let (values, first) = array_get values 0i32;
array_free values;
```

Both fixed and dynamic arrays are linear. `Vec`, `String`, and `PathBuf` use the
same owner-return pattern. Use an explicit copy operation when independent
storage is needed. Details are in [Owned CPU values](../../owned-values.md).

## State in control flow

Use `#if`, `#match`, function results, and `#loop` parameters to carry changing
state. Each branch consumes compatible ownership state. Loop state is consumed
by each iteration and returned by `#continue` or `#break`:

```felis
#let (values, total) = #loop
    (values : ArrayVL i32 = values)
    (index : i32 = 0i32)
    (total : i32 = 0i32) {
    #if i32_gte index 4i32 { #break (values, total); };
    #let (values, item) = array_get values index;
    #continue values (i32_add index 1i32) (i32_add total item);
};
array_free values;
```

Memory allocation and updates do not require IO. An internal compiler may use
pointers, loads, stores, or stack slots; these implementation details do not
create source references.

See the [migration guide](../../migrate-to-owned-values.md) for IO, explicit
sharing, and PTX device access.
