# Functions and IO

Functions receive and return values. Arrays, Vec, String, PathBuf, Rc handles,
and aggregates containing these resources move between calls. Read operations
return the owner with the result; update operations return the updated owner.

A function needs `#with IO` when it performs an external operation such as a
syscall, CUDA driver call, or process exit. Local allocation, array reads and
writes, and explicit freeing do not require IO. See [Owned values](../../owned-values.md)
for ownership rules and [Owned IO and CUDA/PTX](../../owned-io-ptx.md) for the
external operation contracts.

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
    #let (bytes, written) <- IO::sys_write stdout bytes count;
    array_free bytes;
    ()
}
```

The buffer is returned on both read and write. The caller consumes the final
owner by using it again or freeing it. Lengths are checked against capacity
before the syscall. Writing a `StaticBytes` literal does not consume an owner.

## Paths and files

`std_core::path` provides the owned PathBuf API. `IO::sys_open` consumes a path
and returns it together with the descriptor, so the caller can free the path on
either outcome. `IO::sys_read` and `IO::sys_write` return the buffer owner with
the byte count. File descriptors retain their existing copy and close rules;
this ownership change does not make descriptors linear.

`IO::arg` returns a copied owned String. `IO::panic` accepts StaticBytes or an
owned String and does not return. Non-returning traps and process exit do not
promise cleanup of every live owner.

For CUDA buffers, transfers, and launches, see
[Owned IO and CUDA/PTX](../../owned-io-ptx.md).
