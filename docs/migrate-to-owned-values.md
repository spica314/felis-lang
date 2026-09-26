# Migrating to owned values

Felis source no longer supports reference types. This is a breaking source and
standard-library change: `& T`, `&^ T`, `#letref`, `#excl`, `#borrow`,
`#alloca`, `ref_get`, `ref_set`, `ref_get_ptx`, and `ref_set_ptx` are rejected.
There is no compatibility mode.

## Pass and return state

Use function results, tuples, `#if`/`#match` results, and `#loop` parameters to
carry changing state. Functions receive values and return values. Scalar and
copyable data can be reused; arrays and other owners move to the next binding.

```felis
#fn add_and_count : (total : i32) -> (i32, i32) {
    (i32_add total 1i32, 1i32)
}
```

An update returns the new owner. Reusing the old binding is rejected.

```felis
#let values = array_new i32 2i32;
#let values = array_set values 0i32 17i32;
#let (values, first) = array_get values 0i32;
array_free values;
```

`Array T N` and `ArrayVL T` are both linear. `array_get` returns `(owner,
element)`, and `array_set` consumes and returns the owner. `array_clone` makes an
explicit independent copy. Allocate, read, update, clone, resize, and free are
ordinary IO-free memory operations; a pure function can use them without
`#with IO`.

For a changing owner in a loop, thread it through loop state:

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

Every normal path must return, place, or explicitly free each live owner once.
Values containing an owner are themselves linear. The compiler rejects reuse,
omitted owners, duplicate consumption, and branches that leave different
ownership states. There is no implicit destructor or general exception cleanup.

## Containers and explicit sharing

Use the owned `Vec`, `String`, and `PathBuf` operations from `std_core`. Reads
return the owner with the requested result; updates return the replacement
owner. `StaticBytes` is immutable copyable data for literals and compiled PTX.
Call `string_from_static` when a mutable owned String is needed.

Automatic `#type(rc)` and `#struct(rc)` modifiers have been removed. For
immutable shared payloads, use the explicit `Rc T` API: `rc_new` creates a
handle, `rc_share` returns two handles, `rc_read` returns a handle and a
copyable payload, and `rc_release` consumes a handle. Sharing and release are
visible operations; arrays and other uniquely mutable owners cannot be stored
inside an `Rc` payload.

## IO and CUDA

IO still uses `#with IO` and `<-`. IO on an owner returns the owner along with
the syscall result, including on failure:

```felis
#let fd <- IO::stdin;
#let bytes = arrayvl_new u8 4096i32;
#let (bytes, count) <- IO::sys_read fd bytes 4096i32;
array_free bytes;
```

CUDA host calls return status and output values as tuples. Host device buffers
are linear `ArrayVLPTX T` owners. PTX functions receive a `DeviceView T` and use
`device_get` / `device_set`, each returning the view for the next operation.
Move the view through helpers, branches, and loop state. It is a per-thread
device access capability, not a race or bounds checker. Internal pointers and
ABI output slots remain compiler implementation details.

See [Owned CPU values](owned-values.md) and
[Owned IO and CUDA/PTX](owned-io-ptx.md) for full signatures and failure
behavior. The Rust bootstrap checks every function in the compiled unit,
including unused functions and unselected branches.
