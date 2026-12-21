# Finite-state model checking in Felis

Write a finite model in Felis to check its reachable states for invariant
violations and deadlocks. The `finite_model` workspace package runs on the CPU
and returns a shortest safety counterexample, measured in model transitions.
It can also check whether every request eventually reaches a goal. The workspace
includes a two-process mutex, a bounded queue, a counter declared with `#model`,
and a bounded retransmission protocol.

## Run the examples

Run these commands from the public `felis-lang/` directory.

```sh
cargo build --offline -p neco-rs
target/debug/neco-rs run projects/finite-model-checking
target/debug/neco-rs test projects/finite-model-checking
```

The default executable checks both mutex variants and repeats the atomic check
with a smaller state limit.

```text
atomic max_states=32 visited=3 complete
split max_states=32 visited=9 invariant=mutual_exclusion steps=4
  initial held=0 p0=idle p1=idle
  check(0) -> held=0 p0=checked p1=idle
  check(1) -> held=0 p0=checked p1=checked
  acquire(0) -> held=1 p0=critical p1=checked
  acquire(1) -> held=1 p0=critical p1=critical
atomic max_states=2 visited=2 incomplete state_limit
```

The [mutex model](mutex-example/src/model.fe) uses a single
`check_and_acquire(process)` transition in the atomic variant. The split variant
allows a process that has observed an unlocked mutex to acquire it later.
Scheduling both checks before either acquisition allows both processes to enter
the critical section. Each process can release the lock and try again.

In the [queue model](queue-example/src/queue.fe), a producer enqueues the tokens
0, 1 and 2 in order. A consumer removes one token at a time. Each transition
changes either the producer or consumer. Full queues disable enqueue, and empty
queues disable dequeue. The model tests require every reachable state to obey the
capacity and FIFO invariants and every state with no enabled operation to have
delivered all three tokens. FIFO completes with 7 states at capacity 1 and 9
states at capacity 2. Taking the newest token also passes at capacity 1. At
capacity 2 its shortest counterexample enqueues 0, enqueues 1, then dequeues 1.
The expected first token is 0.

## Retransmission, duplicates and reordering

The [protocol example](protocol-example/README.md) models two message IDs, two
unordered data slots, retransmission, duplication, packet loss and ACK loss.
The correct receiver completes safety exploration with 187 states. Removing
duplicate suppression produces a four-step `at_most_once` counterexample;
accepting future IDs produces a two-step `in_order` counterexample. Native
tests replay both traces and reject them under the correct receiver.

```sh
target/debug/neco-rs run projects/finite-model-checking/protocol-example
```

This is bounded safety exploration. Arbitrary repeated drops can prevent delivery
forever, so the example makes no unconditional eventual-delivery claim.

## Use a model declaration

The [counter example](counter-example/src/counter-test.fe) declares the initial
state, guarded increment, bound and terminal state together. It uses the
[module-local model calls](../../docs/the-felis-programming-language/src/reference/declaration-forms.md#model-declarations)
in its `Model` implementation. The adapter supplies state equality, assigns
the action its trace name and exposes only enabled transitions through
`next_at`. At the checker boundary it wraps each successor in `Option::some`
and ends enumeration with `Option::none`.

Run the counter on its own from `felis-lang/`.

```sh
target/debug/neco-rs test projects/finite-model-checking/counter-example
```

The regression checks four visited states in each case. With the declared
bound and terminal predicate the search completes. With the stricter bound it
reports a three-transition invariant counterexample ending at 3. With terminal
acceptance omitted it reports a deadlock at 3. The increment body would divide
by zero at 3, so successful completion also checks that the false guard skips
the body.

## Define a model

Use a package in the same workspace as `finite-model/` and declare
`"finite_model": { "workspace": true }` under its dependencies. See the
[workspace manifest](neco-package.json) and
[package format](../../docs/the-felis-programming-language/src/reference/package-manifest.md#workspace-fields).

Implement `finite_model::Model` on a local, structurally `Copy` state type.
The type also carries the settings supplied to `check`. A record can use an
initial-state template, as the mutex does. An ADT can put settings and reachable
states in distinct constructors, as the queue does. Callbacks receive the same
settings throughout a search.

| Method | Contract |
| --- | --- |
| `initial_at settings ordinal` | Enumerate initial states in order, starting at ordinal 0. |
| `next_at settings state ordinal` | Enumerate enabled transitions in order, starting at ordinal 0. Each entry contains an `Action` and its full successor state. |
| `same_state a b` | Compare all fields of reachable states. Include any phase, buffer content, or other data that can affect future transitions or checks. |
| `invariant_failure settings state` | Return the first failed invariant's name, or `Option::none` when every invariant holds. |
| `terminal settings state` | Return true when a state with no enabled transitions is an allowed ending. |

The two enumerators return a contiguous finite sequence of `Option::some`
entries, followed by `Option::none`. An empty list starts with `Option::none`.
Use pure, deterministic callbacks. A recoverable evaluation failure is a
`Result::err` with a message. Callback nontermination, runtime traps and
allocation failures follow the host executable's behavior.

Use one transition for each atomic operation. Multiple possible operations at
a state become distinct entries in `next_at`. For example, when both mutex processes
are enabled, provide an entry for each choice. `Action` carries a static name
and an optional integer argument such as the process ID or token. Include all
possible transitions in the model, including deliberate self-loops.

## Read the result

Call `check State settings max_states` with your state type, model settings and
a distinct-state limit in the range 0 through 1,073,741,824. Each `Report::report`
contains the original settings, the limit, the number of unique states admitted
(including pending states), and an outcome.

| Outcome | Meaning |
| --- | --- |
| `Outcome::complete` | Every reachable state in this finite configuration passed the checks. An empty initial list completes with zero states. |
| `Outcome::counterexample` | An invariant failed or the search found a deadlock. The result contains the failure, the initial state and an owned trace of the intermediate and final states. An initial-state failure has zero steps. |
| `Outcome::incomplete` | The checker stopped on an invalid limit, an additional distinct state beyond the limit, an exhausted enumeration index, or an evaluation error. |

The checker admits roots in enumeration order and visits states breadth-first.
It retains the first incoming edge to each state and breaks ties using the
enumeration order. It checks invariants before examining outgoing edges. A state
with no enabled edges is a deadlock unless `terminal` accepts it. A duplicate
successor, including a self-loop, is still an enabled edge. Exhausting the
distinct-state budget immediately stops the search when it would admit the next
new state, so pending states may remain unchecked. A search can complete at the
exact state limit if every further successor is a duplicate.

Visited-state membership uses a linear equality scan. This keeps storage
proportional to the number of admitted states, with up to that many comparisons
per candidate. Results apply to the chosen finite configuration. See
[explicit proof checking](../../docs/the-felis-programming-language/src/reference/proof-checking.md)
for proofs about arbitrary settings.

## Replay a counterexample

Start with the reported settings and initial state. Read each step in order
using `trace_next State trace`, which returns the remaining trace and an
optional `TraceStep::step` containing the action, local transition ordinal and
successor. Call `Model::next_at State settings previous ordinal` and compare the
returned name, argument and successor against the recorded values. Use that
successor as the next previous state. At the end, recheck the named invariant,
or confirm that `next_at` starts with `Option::none` and `terminal` returns false.

`trace_len` gives the number of remaining steps and returns the same trace owner.
Release that owner with `trace_free State trace` once finished, including when
stopping early. The [mutex regression](mutex-example/src/check-test/mutex.fe)
replays the four-step example and verifies each intermediate and final state.

## Check that a request eventually reaches a goal

Implement `finite_model::response::Response` on your `Model` state type and call
`check_response State settings max_states` from the same module. Its pure, deterministic
`classify settings state` callback returns `Result::ok` with one of these roles.

| Role | Meaning |
| --- | --- |
| `ResponseState::goal` | Satisfies requests, including a request at the current state. Use this role when both predicates hold. |
| `ResponseState::request` | Starts an obligation to visit a goal on every continuation. |
| `ResponseState::other` | Leaves any existing obligation in effect. |

Use fields covered by `Model::same_state` to classify states. The checker
classifies each reachable state once, after safety and deadlock checks complete.
A callback error yields `ResponseOutcome::incomplete`. A state limit or other
safety exploration error also yields `incomplete`, with the same admitted count
as `check`. A safety counterexample is returned as `safety_violation` with the
same shortest trace as `check`. `ResponseOutcome::holds` means every request in
every reachable state is followed by a goal on every continuation, including
the vacuous case where there are no reachable requests.

All model transitions are possible scheduling choices. Every accepted terminal
state with no enabled operation stays in that state forever for this check.
At any other state, an execution can stay only via an explicit self-loop.
The checker applies no scheduling fairness. For example, the
[atomic mutex model](mutex-example/src/model.fe) classifies every state where
process 0 is outside the critical section as a request and uses process 0's
critical section as the goal. Process 1 can repeatedly acquire and release the
mutex while process 0 remains idle. The
[mutex regression](mutex-example/src/check-test/mutex.fe) checks that exact
two-transition cycle.

After breadth-first safety exploration, the checker searches from reachable
request states in discovery order, skipping goal states, and looks for a
terminal state or a cycle. It uses an explicit depth-first stack and takes
transitions in local ordinal order. The first response witness is deterministic
for a deterministic model. Its path to the request is shortest to that request.
The depth-first portion and the cycle can be longer than other witnesses.

### Replay and release a response counterexample

`ResponseOutcome::counterexample` carries a `Lasso::lasso` with the following
fields after the type argument.

1. The initial state.
2. A trace from the initial state to the pending request. Earlier states on
   this trace can satisfy the goal.
3. A trace from that request to the loop entry. The request and each successor
   on this trace are goal-free.
4. A `Cycle::transitions` containing a nonempty goal-free trace returning to the
   loop entry, or `Cycle::terminal_stutter` indicating that the entry is an
   accepted terminal with no enabled operation.

Use the same `trace_next` and ordinal replay procedure for each trace. Advance
the current state across trace boundaries. For `terminal_stutter`, check that
`next_at` yields no transition at ordinal 0 and that `terminal` accepts the
state. For a transition cycle, check that its final state equals the loop entry
with `same_state`.

Call `lasso_free State lasso` to release an intact lasso. After destructuring a
lasso, release each trace owner with `trace_free`, including traces consumed
only in part. The terminal stutter marker has no trace owner. The trace in a
`ResponseOutcome::safety_violation` is released with `trace_free` as usual.
