# Owned memory fixture

Compile this package through `neco_rs::compile_path_to_elf`; it exits 42.
The normal compiler path applies whole-unit ownership checking.

`trace.py` is the Linux x86-64 syscall accounting/fault-injection harness used by
`tests::owned_memory`. It requires Python 3 and permission to ptrace its own child.
See `docs/the-felis-programming-language/src/reference/owned-values.md` for contracts and verification commands.
