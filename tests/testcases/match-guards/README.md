# CPU match guards

Run from `felis-lang/` with `cargo run --offline -p neco-rs -- run tests/testcases/match-guards`.
The expected exit is 37, with empty stdout/stderr. The ordered guards use Copy
payloads; unselected trapping guards must not execute. The Rc variant is handled
by an ordinary arm with explicit release. The dedicated runtime test covers both
startups, public API/CLI identity and actual allocation/refcount traces.
