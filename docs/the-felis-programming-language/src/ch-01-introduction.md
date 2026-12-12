# Introduction

Felis is a programming language with prefix-style function calls, value-based ownership and typed effects such as IO.

This book explains the basic language elements from a user's point of view. It focuses on the constructs needed to read and write small Felis programs: packages, entry points, values, functions, control flow, data types, owned collections, generics, and modules.

Follow the chapters in order for a first program, then work through the
[practice chapters](practice-01-owned-state.md). While working on your own
program, look up [language rules](reference/declaration-forms.md),
[library APIs](reference/standard-library.md), and
[CLI diagnostics](reference/cli-diagnostics.md) in the reference chapters.

A minimal program looks like this:

```felis
#entrypoint main;

#fn main : () {
    ()
}
```

`#entrypoint main;` selects the function that should run. `#fn main : ()` defines a function named `main` with no arguments and the unit return type `()`.

To write a string to standard output, import and use IO from the standard library:

```felis
#use std_core::io::IO;
#use std_core::io::FileDescriptor;
#use std_core::io::StandardDescriptor;

#entrypoint main;

#fn main : () #with IO {
    #let stdout : StandardDescriptor <- IO::stdout;
    #let message = "Hello, world!\n";
    #let _ <- IO::sys_write stdout message 14i32;
    ()
}
```

Functions that use IO are annotated with `#with IO`. Bindings that receive values from IO use `<-`.

## What this book establishes

The executable path in this book is the Rust bootstrap, `neco-rs`, targeting
Linux x86-64. The [practice chapters](practice-01-owned-state.md) combine the
features into complete packages with assertions and explicit cleanup. Snippets
in the basic chapters are conceptual fragments unless a complete package is
linked; add the listed imports and an entrypoint before compiling them.

Five evidence labels keep different claims separate: **syntax parsed**, **type
checked**, **CPU executed**, **PTX generated**, and **CUDA executed**. Parsing
only establishes grammar. Type checking does not establish code generation.
PTX generation does not establish driver availability or correct GPU execution.
The [feature boundaries](appendix-feature-boundaries.md) state the target,
payload restrictions, and public source evidence for each family. A feature
that is unverified is not thereby rejected.

You can represent product and sum data, pass ownership through helpers and
loops, share immutable CPU payloads explicitly, specialize named generic
functions, and call typed external operations. Source references, implicit
destructors, and general closures are outside the executable teaching surface.
Proof declarations have a separate, narrower verification boundary described in
[Propositions and Proofs](ch-13-propositions-and-proofs.md).
