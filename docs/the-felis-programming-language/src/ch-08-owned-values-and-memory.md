# Owned Values and Memory

Felis has no source reference types or mutable reference bindings. `& T`,
`&^ T`, `#letref`, `#excl`, `#borrow`, and `#alloca` are rejected. Use values,
function results, tuples, and control-flow state to pass data.

Numbers, booleans, unit, and aggregates made only from copyable fields can be
reused. Arrays, Vec, String, PathBuf, Rc handles, and aggregates containing
these resources are linear. Passing or returning one moves ownership. Every
normal path must return, store, or explicitly free each owner once; Felis has no
implicit destructor.

`LeakBox T` is an explicit Copy handle to an immutable CPU allocation. Import
it with `leak_box_new` and `leak_box_read` from
`std_core::primitive::leak_box`. `leak_box_new T value` consumes the value;
`leak_box_read T handle` copies its payload. Neither needs IO. The allocation
is deliberately retained through normal process exit. Its payload may contain
scalars, copyable aggregates, and other `LeakBox` handles, but no `Rc`, array,
Vec, String, PathBuf, or external resource. Use `Rc` for data that must be
explicitly released. CPU arrays and Vec can store `LeakBox T` handles by value;
new handle slots must be set before reading them. `std_json` returns
`LeakBox Json`; its nodes remain allocated until process exit, including after
failed parses.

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
storage is needed. Details are in [Owned CPU values](reference/owned-values.md).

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

See the [migration guide](reference/migrate-to-owned-values.md) for IO, explicit
sharing, and PTX device access.

## Choose a duplication policy

| Operation | What survives | Caller obligation |
| --- | --- | --- |
| Copy value reuse | Same scalar bits or Copy handle | No owned storage cleanup |
| `Clone::clone (ArrayVL i32)` | Original and independent array | Free both returned owners |
| `Clone::clone String` / supported scalar `Vec` | Independent bytes, same logical length (Vec capacity preserved) | Free both |
| `rc_share T` | Two owners of one immutable allocation | Release each owner |
| Type-specific Rc read | Parent owner plus copied payload with retained child Rc owners | Release parent and returned children |
| `leak_box_read T` | Copy payload | Allocation persists until process exit |

Import the standard `Clone` contract from `std_core::Clone`. A clone returns
`(original, clone)`; the old binding has moved. Changing the clone does not
change the original byte storage. Array/Vec copies of LeakBox elements copy
handles, not their immortal payload allocations. Scalar Rc Clone is one retain,
not independent storage. Clone allocation failure follows the runtime trap
contract; it does not provide transactional cleanup on fatal paths.

## Explicit Rc read and release

[The sharing practice](practice-02-data-and-sharing.md) uses this scalar sequence:

```felis
#let child = rc_new i32 42i32;
#let (child, shared) = rc_share i32 child;
#let (shared, value) = rc_read i32 shared;
rc_release i32 shared;
rc_release i32 child;
```

For a payload containing child Rc owners, use `rc_read_shared Parent owner`
or a concrete binding such as
`#bind_builtin "rc_read:Parent" #as parent_read;`. Reading returns the parent
and payload; its child Rc handles have been retained so they can outlive release
of the parent. Releasing the last parent recursively releases the children held
in its allocation. A returned child is another owner and still needs release.
This is neither general borrowing nor an arbitrary `T` clone. Mutable arrays,
Vec, and String are not valid Rc payloads. There are no source Weak handles,
implicit retain/release, or cycle collector; cyclic ownership has no automatic
reclamation. The [Rc contract](reference/owned-values.md) lists admissible layouts.

LeakBox needs no release and cannot be used to promise bounded memory use.
Freeing an array of LeakBox handles frees the array slots, not the payloads.

## Explicit Finish calls

`#use std_core::Finish;` makes `Finish::finish String text` available for an
owned String. This is an explicit ordinary pure trait call, consuming `text`
once. Generic helpers declare `#requires Finish t`; user ADTs can implement
the trait by decomposing and finishing each owned field. Implementing Finish
does not insert cleanup at scope exit and does not imply Copy or Clone.
Resources whose cleanup needs IO retain their explicit IO operations. See
[the standard instance list](reference/standard-library.md#explicit-finish).

## Generic Rc helpers

Import `RcPayload` from `std_core::primitive::rc` and declare
`#requires RcPayload t` to share or release an abstract `Rc t` payload.
`rc_read t` additionally requires `Copy t`. `rc_read_shared t` explicitly returns
the parent owner and a reconstructed immutable payload with retained child Rc
handles. Mutable storage remains ineligible, and user implementations cannot
extend this marker. See the [ownership guide](reference/owned-values.md#explicit-immutable-rc)
for examples and metadata evidence limits.


## 所有値を格納するslot

`std_core::owned_slots` の `OwnedSlots T` は、String・struct・ADT・Rc等を
所有するCPU用の空slot集合です。`owned_slots_new T capacity` で作り、
`owned_slots_put T slots index value` と `owned_slots_take T slots index` は
`(slots, Option T)` を返します。putのOptionは旧値、takeのOptionは取り出した値です。
Copy値でもtake後は空になります。返された所有値は明示的に消費し、全slotを
空にしてから `owned_slots_free_empty slots` を呼びます。範囲外と非空freeはtrapです。
詳しい型・配置・失敗契約は[所有値ガイド](reference/owned-values.md#typed-owning-slots)を参照してください。

## 安定したノードID

所有ASTや型グラフには、`std_core::arena` の線形なノードストアとCopyな型付きIDを使えます。
ノードをtakeし、再構築してputへ戻します。arenaを解放する前に、drainした全ノードを明示的に終了させます。
ID自身はノードを所有しないため、IDの循環を表せます。arenaのmoveや成長でもIDは安定し、
別arenaや解放済みarenaのIDを使うとtrapします。
[arena API](reference/standard-library.md#stable-cpu-arena-ids)と、そこにあるStringを所有するAST・記号表の公開例を参照してください。
初期対象はCPUです。
