# Practice: Libraries and Errors

Goal: publish a byte classifier and consume its domain errors from another
package. Features: workspace, public ADT/function, private helper, explicit
Option/Result arguments, successive matches. Evidence: **CPU executed**.
Complete [workspace manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/neco-package.json),
[library manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/lib/neco-package.json),
[app manifest](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/app/neco-package.json),
[library source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/lib/src/lib.fe),
[app source](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/app/src/main.fe), and
[README](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/README.md).

```sh
./target/debug/neco-rs build tests/testcases/book-library-errors -o /tmp/book-library-errors
/tmp/book-library-errors
```

Run from `felis-lang/`; expected exit 0 and no output. The workspace default
member selects the app. The root lists `lib` and `app`; the app declares
`book-bytes` with `workspace: true`. The library name comes from its manifest,
not its directory name.

## Keep a small public surface

Private `digit` validates ASCII '0' through '9' and returns `Option i32`.
Public `classify` matches it, producing `Result::ok i32 Error n` or
`Result::err i32 Error (Error::invalid byte)`. Error is the library's public
ordinary ADT. Its `#pub invalid` constructor carries a Copy byte; exporting the type alone
does not expose a constructor.

The app imports only `book-bytes::classify` and `book-bytes::Error`; it does not
reach into private `digit`. The `code` helper first matches Result, then matches
Error on the err branch. Constructor patterns explicitly include the two Result
type binders. `'7'` yields 7 and `'x'` yields -1; main asserts both.
This is a domain error invented by this example. Negative OS syscall results
are not automatically converted to Result by the language.

No owner is hidden inside this scalar Result. Replacing a payload with an owned
collection would require each match path to consume it. Public ADT identity is
the defining declaration, not another locally copied type of the same shape.
See [Generics](ch-10-generics.md), [Modules](ch-11-modules-and-workspaces.md), and
[Propositions](ch-13-propositions-and-proofs.md) for the next reading steps.
