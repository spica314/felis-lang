# Strict JSON runtime fixture

`std-json-1` through `std-json-7` cover the original 34 checks, grouped
as 9, 4, 5, 3, 4, 5, and 4 checks respectively. Each binary
exits with status 251 only when every check in that binary succeeds. The split
keeps compilation of the fixture within practical time; the original single
binary took more than 180 seconds to compile.

`std-json-8` reads valid arrays, objects, and strings at their depth, entry,
and single-string limits. `std-json-9` checks the 1 MiB input limit;
`std-json-10` checks the 4096-value limit; `std-json-11` checks the 32 KiB
decoded-string budget. These also exit with status 251 on success. Every parse
returns its source owner, which the fixture frees. JSON nodes remain allocated
until process exit.

Run the tests from the `felis-lang` workspace root:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures compiles_and_runs_std_json -- --test-threads=1
```
