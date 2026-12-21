# Packages and Entry Points

A Felis package is described by a `neco-package.json` file. Executable packages list their source entry files in `felis-bin-entrypoints`.

```json
{
    "name": "hello-world",
    "felis-bin-entrypoints": ["src/hello-world.fe"]
}
```

Test entrypoint files are listed in `felis-test-entrypoints`. `neco-rs test` builds
and runs each listed entrypoint, and succeeds when all of them exit with status
code 0.

```json
{
    "name": "hello-world",
    "felis-test-entrypoints": ["src/hello-world-test.fe"]
}
```

Inside the source file, use `#entrypoint` to choose the function that should run.

```felis
#entrypoint main;

#fn main : () {
    ()
}
```

`main` is an ordinary function. If it performs IO, add `#with IO`.

```felis
#use std_core::io::IO;

#entrypoint main;

#fn main : () #with IO {
    ()
}
```

A workspace is declared in the root `neco-package.json` with `workspace.members`.

```json
{
    "workspace": {
        "members": [
            "workspace-app",
            "workspace-lib"
        ]
    }
}
```

A package can depend on another workspace package by adding it to `dependencies` with `workspace: true`.

```json
{
    "name": "workspace-app",
    "dependencies": {
        "workspace-lib": {
            "workspace": true
        }
    },
    "felis-bin-entrypoints": ["src/main.fe"]
}
```

## Build a complete package

From the public `felis-lang/` directory, with Rust 1.100.1 or later:

```sh
cargo build --offline -p neco-rs
./target/debug/neco-rs build tests/testcases/book-owned-state -o /tmp/book-owned-state
/tmp/book-owned-state
```

The public root's `rust-toolchain.toml` selects Rust 1.100.1 here and inside
`neco-rs/` and its members. Use `cargo +1.100.1 build --offline -p neco-rs`
to select that version explicitly. See the
[root build guide](https://github.com/spica314/felis-lang/blob/main/README.md#build-and-test) for toolchain selection
and offline prerequisites.

The final command exits 0 without output. `neco-rs run <package> [--bin <name>]`
builds and runs a selected binary; `neco-rs test <package>` selects test
entrypoints. These are the Rust executable's actual commands. For program
arguments, build an ELF and invoke it directly, as in the
[file practice](practice-03-byte-file-io.md).

Keep packages in the public tree so the bootstrap can locate the standard
workspace at `std/neco-package.json`. It resolves public `std_core` imports
there; the small standalone fixtures do not add a fake path dependency.
For library dependencies, declare real workspace members and `workspace: true`
as in the [library practice](practice-04-library-and-errors.md). The
[manifest reference](reference/package-manifest.md) explains selection, default
members, native libraries, and the Linux/glibc requirement of `libc-start`.
No C compiler or CUDA SDK is required to emit an ELF; CUDA execution requires
the driver and a device.
