# Functions and IO

Functions receive and return values. Arrays, Vec, String, PathBuf, Rc handles,
and aggregates containing these resources move between calls. Read operations
return the owner with the result; update operations return the updated owner.

A function needs `#with IO` when it performs an external operation such as a
syscall, CUDA driver call, or process exit. Local allocation, array reads and
writes, and explicit freeing do not require IO. See [Owned values](reference/owned-values.md)
for ownership rules and [Owned IO and CUDA/PTX](reference/owned-io-ptx.md) for the
external operation contracts.

## Returning before the tail

CPU functions can write `#return expression;`, or `#return ();` for Unit.
The operand is evaluated once and becomes the function result. Every result
path must match the declared type. Explicitly free/release other live owners
before returning, or return them together in a tuple. There is no automatic
cleanup. Return may leave nested loops, whose state follows the same ownership
rule. Unreachable following statements or tails are errors, and unselected
branches are still checked. Bind IO results using `<-` before returning them.
Return is not supported in PTX bodies or match guards.

## Reading and writing bytes

```felis
#use std_core::io::IO;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_free;

#fn main : () #with IO {
    #let stdin <- IO::stdin;
    #let stdout <- IO::stdout;
    #let bytes = arrayvl_new u8 4096i32;
    #let (bytes, count) <- IO::sys_read stdin bytes 4096i32;
    #let bytes <- #if std_core::primitive::i32::i32_lt count 0i32 {
        bytes
    } #else {
        #let (bytes, written) <- IO::sys_write stdout bytes count;
        bytes
    };
    array_free bytes;
    ()
}
```

The buffer is returned on both read and write. The caller consumes the final
owner by using it again or freeing it. Lengths are checked against capacity
before the syscall. Writing a `StaticBytes` literal does not consume an owner.

## Paths and files

`std_core::path` provides the owned PathBuf API. `IO::sys_open` consumes a path
and returns `(path, Result FileDescriptor i32)`, so the caller can free the path
on either outcome. Only success contains a linear descriptor owner. Read/write
return `(fd, buffer, count)` on every outcome; close consumes fd and returns
`Result () i32` without a descriptor, even after an error. Do not retry close.
Standard streams use Copy `StandardDescriptor`, which supports read/write but
cannot be closed or converted into an owned descriptor. Their buffer-return ABI
remains `(buffer, count)`. See the [complete IO table](reference/owned-io-ptx.md#host-io).

`IO::argc ()` returns the process argument count including argv[0]. Check it
before calling `IO::arg index`: an out-of-range index exits with a runtime
error. `IO::arg` returns a copied owned String. `IO::panic` accepts StaticBytes or an
owned String and does not return. Non-returning traps and process exit do not
promise cleanup of every live owner.

For CUDA buffers, transfers, and launches, see
[Owned IO and CUDA/PTX](reference/owned-io-ptx.md).

## Named calls, multiple results, and recursion

Functions name an operation and pass arguments explicitly. `id i32 42i32`
passes a type argument before a value; [Generics](ch-10-generics.md) explains
why an unknown type does not imply Copy. An owner-return helper can have type
`(values : ArrayVL i32) -> (ArrayVL i32, i32)`: bind both results, then use the
returned array. Pure helpers may allocate, update, fold, and free local values;
IO helpers sequence syscalls with `<-` and declare `#with IO`.

A recursive helper can consume a list by matching a constructor and calling
itself on the tail, as in [the data practice](practice-02-data-and-sharing.md).
Do not infer first-class function values, general partial application,
higher-order functions, or captured closures from named-call syntax. The
[boundary table](appendix-feature-boundaries.md) distinguishes the generic
specializations actually executed from broader type-level forms.

## A single syscall is not a complete copy

The byte example above is a one-read/one-write fragment. A read may return EOF,
a short count, or negative `-errno`; a write may be short or return zero. Never
pass a negative read result as a write length. Check each result, retry the
remaining bytes, and close a successfully opened file after its last use.
The [complete file practice](practice-03-byte-file-io.md) handles these cases
with a bounded reusable buffer, separate pure compaction, and an IO write loop.
