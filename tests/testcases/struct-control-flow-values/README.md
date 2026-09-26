# Struct control-flow checks

CPU execution, PTX generation, rejection cases, and CUDA checks live in
`neco-rs/neco-rs/src/tests/struct_control_flow_values.rs`.

GPU ray helpers are checked against host sampling calculations and geometric
expected values. The small render uses a recorded pre-removal output. The former
local-reference PTX baseline was removed when PTX `#letref` became forbidden.
See `tests/README.md` for commands, provenance, and verification scope.
