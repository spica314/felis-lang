# type-rc-match

Small package fixture for owned algebraic values with payload-bearing
constructors, including a recursive `List` example lowered through `#match`.
The `type-rc` directory name is historical; automatic RC modifiers are
unsupported. Shared immutable payloads use explicit `Rc T` values.
