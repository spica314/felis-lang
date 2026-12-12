# CPU Rc array storage

Build through the public CLI from the repository root:

```sh
neco-rs build tests/testcases/rc-arrays -o /tmp/rc-arrays
/tmp/rc-arrays
```

Expected exit: 0. The standard library imports are the public source bindings.
The fixture covers sparse arrays, explicit sharing, slot clone/replacement,
recursive Rc payload cleanup, resizing and zero length, Vec growth and shared
copy, tuple/struct/ADT and function/branch/loop moves. See
[owned values](../../../docs/the-felis-programming-language/src/reference/owned-values.md) for the contracts.

The runtime test harness also exercises the neighboring `rc-array-*` packages:
normal global sharing, exact count tracing, compile rejection, and SIGILL traps.
Ptrace count tracing requires Linux x86-64 and permission to trace the fixture
child. Generated binaries and trace records belong outside the source tree.
