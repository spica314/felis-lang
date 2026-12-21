# Bounded retransmission protocol

This CPU example uses the existing `finite_model::Model` API. It needs no model
files, network access or Python for normal builds and tests. From `felis-lang/`:

```sh
cargo build --offline --locked -p neco-rs
target/debug/neco-rs run projects/finite-model-checking/protocol-example
target/debug/neco-rs test projects/finite-model-checking
```

The receiver delivers message IDs 0 then 1. The sender may send either unacknowledged
ID into either empty channel slot, including retransmitting an ID. Delivery can
choose either slot, so packets can arrive in reverse order. The channel may
copy a packet into the other empty slot or drop either packet. The receiver
ACKs newly delivered messages and old duplicates, without delivering a duplicate
again. It discards a future ID without an ACK; the sender can retry it later.
Each pending ACK can be delivered or lost. Equal pending ACKs are coalesced.

The seven fields in [protocol.fe](src/protocol.fe) are the sender's acknowledged
ID mask, delivery count, first and second delivered IDs, two packet slots and
the pending ACK mask. Empty slots use -1. State equality compares every field.
There are two IDs, two data slots and no identifier wraparound. The model omits
payload corruption, multiple peers, socket behavior, clocks and crashes.
Retransmission is an enabled action, without a modeled timeout duration.

All 187 reachable states of the correct receiver satisfy `at_most_once`,
`in_order` and `model_bounds`. Search uses a limit of 1024 states and must report
`complete`, rather than treating an exhausted limit as success. Two deliberately
incorrect modes expose shortest counterexamples:

```text
report 0 187 complete - 0
report 1 38 invariant at_most_once 4
state 0 0 -1 -1 -1 -1 0
step send 0 0 0 -1 -1 0 -1 0
step send 1 0 0 -1 -1 0 0 0
step receive 0 0 1 0 -1 -1 0 1
step receive 1 0 2 0 0 -1 -1 1
report 2 21 invariant in_order 2
state 0 0 -1 -1 -1 -1 0
step send 2 0 0 -1 -1 1 -1 0
step receive 0 0 1 1 -1 -1 -1 2
```

Mode 1 accepts old IDs as new deliveries; mode 2 accepts future IDs. Each step
prints its action, action argument and all seven successor fields in the order
above. A `send` argument encodes `id * 2 + slot`; `receive`, `duplicate` and
`drop` use the slot (the source slot for duplication); `ack` and `drop_ack` use
the ID. Visited counts include states admitted before the first failing state
is dequeued; they are not the counterexample length.

The native [tests](src/protocol-test.fe) replay every counterexample step through
`Model::next_at` using its local ordinal and compare the action, argument and
entire successor state. Replaying either bad receiver's trace against the
correct receiver must fail. Tests also exercise ACK loss followed by retry,
duplicate suppression, reverse delivery followed by retry, terminal completion,
equality of all seven fields and incomplete/error reports.

Safety does not imply eventual delivery. A sender can send message 0 and the
channel can drop it, returning to the initial state forever. The native test
checks this cycle. With arbitrary losses and scheduling, this example claims no
liveness guarantee. A liveness check would need explicit fairness assumptions
and a model that enforces them.

For optional development validation, [tests/oracle.py](tests/oracle.py) explores
an independent Python representation using delivery tuples and ACK sets. It
checks the complete native CLI output, including shortest paths and all states
on those paths. After building the example to a chosen output path:

```sh
target/debug/neco-rs build projects/finite-model-checking/protocol-example \
  -o /tmp/protocol-example
python3 projects/finite-model-checking/protocol-example/tests/oracle.py \
  /tmp/protocol-example
```

The oracle is optional and is not part of the Felis runtime or test command.
