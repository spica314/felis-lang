# Modules and Workspaces

## Public API

Add `#pub` to functions and types that should be usable from another package.

```felis
#pub #fn f : () {
    ()
}
```

Types and functions can both be public.

```felis
#pub #type Choice : Type[0] {
    #pub small : i32 -> Choice,
    #pub pair : i32 -> i32 -> Choice,
}

#pub #fn choice_code : (choice : Choice) -> i32 {
    #match choice {
        Choice::small value => value,
        Choice::pair left right => i32_add left right,
    }
}
```

## Importing from Dependency Packages

Import public names from a dependency package by using the package name as the first path segment.

```felis
#use workspace-lib::Choice;
#use workspace-lib::choice_code;
```

The imported names are used like ordinary local types and functions.

```felis
#let explicit_choice : Choice = Choice::pair 20i32 22i32;
#let explicit_code : i32 = choice_code explicit_choice;
```

## Runtime and Type Dependencies

Workspace dependencies can provide runtime values, types, constructors, and functions. Add the workspace dependency in `neco-package.json`, then import the names needed by the source file.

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

```felis
#use workspace-lib::default_choice;
#use workspace-lib::default_list;
#use workspace-lib::list_sum;
```

## Modules are source surfaces; packages are dependency units

A manifest defines the package name and library entrypoint. `#mod child;`
loads a source module; `#pub #mod child;` exposes that module's surface.
`#package::` explicitly starts at the current package root. `#pub #use`
re-exports a visible name. Crossing a private module or importing a private
function is rejected, even when its source file is present in a workspace.
A workspace groups packages and declares member dependencies; it does not make
all names public.

A public ordinary ADT exposes only constructors marked `#pub`, as `Error::invalid`
in [the library app](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/app/src/main.fe).
Struct fields also default to private and each needs `#pub` for external
construction, projection or decomposition. A public type may therefore keep
its representation private and expose factories and consuming operations. Do not present the
private path of an exported type as its stable API. Nominal identities resolve
through the defining declaration, not a copied field layout. The library keeps
its `digit` helper private and exposes `classify` and `Error` only. Consult
[module visibility](reference/module-visibility.md) for import and re-export rules
and [the complete workspace](https://github.com/spica314/felis-lang/blob/main/tests/testcases/book-library-errors/neco-package.json)
for root/member/manifest relationships.
