# Package Manifest

This document explains the package and workspace manifest format used by Felis
tools.

## Overview

Packages and workspaces are described by a manifest file named
`neco-package.json`.

The manifest is the entry point for metadata that tools can read without
inspecting Felis source files directly.

A manifest is either:

- a package manifest, or
- a workspace manifest.

The two forms are distinct. A workspace root does not also act as a package in
the same `neco-package.json`.

## Package Fields

The current manifest design covers these manifest fields:

- `name`: identifies the package.
- `felis-lib-entrypoint`: identifies the Felis library entrypoint file for the
  package.
- `dependencies`: identifies other packages required by the package.
- `felis-bin-entrypoints`: identifies one or more Felis binary entrypoint files
  for the package.
- `felis-test-entrypoints`: identifies one or more Felis test entrypoint files
  for the package. `neco test` builds and runs each of these entrypoints.
- `native-link-mode`: selects native startup. The default `kernel-start` emits
  a standalone static ELF. `libc-start` directly emits a dynamic ELF with
  generated startup calling glibc's `__libc_start_main`. Neither invokes a C
  compiler, assembler, linker or CRT objects. PTX does not select a mode.
- `native-libraries`: lists shared library names, permitted only with
  `libc-start`. Built-in mappings are `cuda` → `libcuda.so.1` and `m` →
  `libm.so.6`. Every declared dependency is retained even without symbol use.
- `native-library-sonames`: optional object mapping listed native library names
  to explicit SONAMEs, overriding built-in mappings. Unknown library names
  require an entry here. Unlisted keys, duplicate keys, non-string/empty values,
  NUL and either path separator are rejected. For example,
  `"native-libraries": ["custom"], "native-library-sonames": {"custom": "libcustom.so.2"}`.

Dependencies appear in stable order: automatic `libc.so.6` first, followed by
resolved SONAMEs in `native-libraries` order, with duplicate SONAMEs removed.
The build does not search for DSOs, linker scripts, CUDA SDKs or development
`libcuda.so` links. `CC` and former `-l` search settings no longer affect Felis
builds. Existing unknown `-l` names must migrate to explicit SONAMEs.

Dynamic executables currently target Linux x86-64/glibc with interpreter
`/lib64/ld-linux-x86-64.so.2`. Other interpreters, musl and cross targets are
unsupported. The runtime loader searches for SONAMEs and resolves imports
immediately; missing DSOs or symbols fail at execution, after a successful
build. CUDA execution requires the installed Driver (`libcuda.so.1`) and a
working device; a successful build does not establish CUDA availability.
Building the Rust compiler itself still requires Rust's normal host toolchain.

Both startup modes place static data at the next page after actual code and
runtime argument storage at the next page after data. Libc sizing includes
startup and import trampolines; dynamic metadata/GOT follows occupied pages.
The 24-byte runtime region stores argv, argc and the arena identity counter; it
is omitted when none of them is used. Large embedded PTX and
runtime arguments can coexist without a fixed data/argv gap. The code base
remains `0x401000`; data and argv addresses are internal and may change.
Page overlap, arithmetic overflow, Linux address limits and relative-branch
encoding limits remain generation errors; see the [compiler guide](https://github.com/spica314/felis-lang/blob/main/docs/compiler-ir.md).

Binary entrypoint source files can then mark the selected function with an
`#entrypoint` declaration ending with `;`, for example
`#entrypoint main;`.

Test entrypoint source files use the same `#entrypoint` form. A test passes when
its executable exits with status code 0.

For example:

```json
{
  "name": "std_core",
  "felis-lib-entrypoint": "src/lib.fe"
}
```

Or, for a package that exposes binaries and depends on another workspace
package:

```json
{
  "name": "workspace-app",
  "dependencies": {
    "workspace-lib": {
      "workspace": true
    }
  },
  "felis-bin-entrypoints": ["src/main.fe"],
  "felis-test-entrypoints": ["src/main-test.fe"],
  "native-link-mode": "libc-start",
  "native-libraries": ["m"]
}
```

## Workspace Fields

A workspace manifest declares a workspace root and its member packages through:

- `workspace.members`: identifies one or more package directories relative to
  the workspace root.
- `workspace.default-member` (optional): chooses one listed member for default
  `build` and `run` from the workspace root. It must be a member path and have
  a selectable binary. Explicit output/binary selection still selects its own
  package. Without this field, multiple binary packages remain ambiguous.

For example:

```json
{
  "workspace": {
    "members": ["workspace-app", "workspace-lib"],
    "default-member": "workspace-app"
  }
}
```

## Constraints

The current workspace design intentionally stays narrow:

- A manifest cannot combine package fields such as `name` with a `workspace`
  field.
- `workspace.members` entries are relative paths from the workspace root.
- Each workspace member directory must contain its own `neco-package.json`.
- Workspace member package names must be unique within the workspace.
- A package can declare a dependency on another workspace member through:

```json
{
  "dependencies": {
    "workspace-lib": {
      "workspace": true
    }
  }
}
```

The fixture at `tests/testcases/workspace-basic/` captures this shape.

## Design Direction

The manifest should capture package-level and workspace-level information that
must be understood by tools before loading Felis modules.

Additional manifest fields may be defined later, but the current scope
constrains only:

- package name and Felis entrypoint fields,
- test entrypoint fields,
- workspace member enumeration and optional default binary member,
- package dependencies on workspace members,
- native link mode and native shared library names.
