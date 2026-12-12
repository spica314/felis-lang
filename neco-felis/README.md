# neco-felis

This Felis workspace contains the first Felis implementation of neco. The
`cli` package handles arguments and file I/O. The `compiler` package
recognizes two entrypoint forms and writes a static Linux x86-64 ELF directly
from the checked program. It checks the entrypoint directive and the pure
function using the owned declaration AST from
[`std_felis_parser`](../docs/the-felis-programming-language/src/reference/felis-parser.md).

## Bootstrap and run

On Linux x86-64, run these commands from the public repository root (the
directory containing `Cargo.toml`, `std/` and `neco-felis/`):

```sh
cargo +1.99.1 build --release --offline --locked -p neco-rs
work=$(mktemp -d)
cp target/release/neco-rs "$work/neco-rs-stage0"
chmod a-w "$work/neco-rs-stage0"
"$work/neco-rs-stage0" build neco-felis -o "$work/neco-felis"
"$work/neco-felis" build neco-felis/tests/fixtures/exit-37.fe > "$work/program" &&
  chmod u+x "$work/program"
"$work/program"
# Expected process exit status: 37.
```

The stage-1 build can take several minutes. With the same Rust 1.99.1 release
stage 0, the main compiler phases took about 40 seconds before connecting the
owned AST and 419 seconds after. The [bootstrap timing](COMPATIBILITY.md#bootstrap-timing)
records the measured phases. The verification runner allows 600 seconds for
this build.

The bootstrap compiler reads the workspace manifests and builds `neco-felis`.
The resulting CLI reads a single source file and emits the ELF on standard
output. Run the generated file directly on Linux x86-64 after marking it
executable. The CLI and its output run without a Rust compiler, assembler,
linker or package manifest at runtime.

## Source forms

A pure unit entrypoint exits with status 0:

```felis
#entrypoint start_here;
#pub #fn start_here : () {
    (())
}
```

The explicit exit form accepts a signed decimal literal with an adjacent
`i32` suffix:

```felis
#use std_core::io::IO;
#entrypoint main;
#fn main : () #with IO {
    #let _ <- IO::sys_exit -2i32;
    ()
}
```

The literal permits an optional leading minus and must fit in `i32`. Linux
reports its low eight bits as the process exit status. Both forms accept
whitespace and comments between tokens. The directive names the sole function
and their identifiers must match. The pure function allows optional `#pub` and
parentheses around its unit tail. Its declared result type is written `()`.
The explicit exit form uses the token cursor for its fixed import and function
with a `#let` statement. A source consists of one of these forms followed by
end of file.

The CLI exits with 0 after writing the ELF, 1 on source errors or I/O failures
reported by the OS, and 2 on malformed arguments. Diagnostics go to standard error. Source diagnostics
include a zero-based UTF-8 byte offset into the original file. If the names
differ, the diagnostic points to the function name. Validation completes before
ELF emission begins. The CLI reads up to 1 MiB and uses the lexer’s piece limit
and the declaration parser’s term limits.

## Verify

From the public repository root, with the fixed bootstrap executable above:

```sh
python3 -B neco-felis/tests/verify.py "$work/neco-rs-stage0"
```

This CPU-only check bootstraps the workspace, runs the stage-1 CLI from
temporary directories with an empty `PATH`, inspects ELF metadata and signed
immediates, and executes the images. The [comparison ledger](COMPATIBILITY.md)
records the pinned baseline, tested contracts and remaining work.
