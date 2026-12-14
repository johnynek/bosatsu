# Checking Prog concurrency with TLA+

These finite models exercise the [concurrency proposal](../../src/main/paradox/design-docs/prog_concurrency_design.md).
A transition represents one logical decision, such as registering a wait
or accepting a completion. Each backend must implement that decision
atomically with respect to other transitions. For C, make the libuv loop
the sole writer of fiber state.

## Reproduce the checks

Use Python 3 and a JDK (tested with Java 21). From the repository root,
download the jar from the [TLA+ tools v1.7.4 release](https://github.com/tlaplus/tlaplus/releases/tag/v1.7.4)
or supply a local copy. The runner checks the pinned SHA-256 before
starting TLC. It uses temporary directories and performs no downloads.

```sh
tools_dir=$(mktemp -d)
curl -fsSL https://github.com/tlaplus/tlaplus/releases/download/v1.7.4/tla2tools.jar \
  -o "$tools_dir/tla2tools.jar"
python3 docs/design/prog-concurrency/check.py "$tools_dir/tla2tools.jar" --mutations
```

Omit `--mutations` for the five ordinary checks. Use `--traces` to also
print the counterexamples. The runner uses one worker, fingerprint index
zero, breadth-first exploration and TLC's default deadlock check. The
`.cfg` beside each module selects its invariants and temporal properties.

| Module | Distinct states | Bounds and environment |
| --- | ---: | --- |
| [ProgPair](ProgPair.tla) | 15,555 | One parent, two starts, three pair policies, one resource per child, optional parent cancellation and possible failure of the second start. |
| [ProgJoins](ProgJoins.tla) | 28,142 | Five fibers in a fixed tree. Each may try one join or cancel on any fiber, including itself. |
| [ProgCleanup](ProgCleanup.tla) | 4,808 | Nested directory and staged file, up to two cancellation requests, all 128 failure assignments for seven operations. |
| [ProgHandle](ProgHandle.tla) | 120 | One reader, two close callers, one delayed readiness event and one reuse of the descriptor number. |
| [ProgLoop](ProgLoop.tla) | 450 | One job on each of two workers, one continually yielding fiber, a FIFO ready queue, coalesced or failed notifications and a drain budget of one. |

The counts are for separate graphs. TLC found no invariant violation,
deadlock or fair nonterminating behavior at these bounds. There is no
state constraint, depth cutoff or simulation. The models abstract from
payloads, physical time and memory layout. They do not verify the runtime
code, all interactions between these protocols or arbitrary user programs.

## Reading the properties

`TypeOK` checks the domain of the modeled state. Invariants must hold
after every step, including when no further progress is made. Properties
such as `RejectIsAtomic` constrain a transition. `P ~> Q` means that every
time `P` holds, `Q` holds then or eventually. `Completes` requires eventual
arrival at a terminal state.

Only a terminal state gets an explicit self-loop in `Next`. This lets
TLC distinguish completion from a state with no enabled action.
`ProgressPossible` also asks whether ordinary progress is enabled without
a rescue such as an optional cancellation from outside. This catches
stalls that a deadlock check alone can miss.

The four finite-work models use weak fairness of `Advance`. Once
continuously enabled, that action must eventually take a step. Each
non-stuttering step consumes bounded work or moves a phase forward.
For example, each turn through the cleanup stack consumes a release or
settles the single rename attempt. No fairness assumption forces a
caller to request cancellation or an operation to succeed.

The loop model admits infinitely many turns by a busy fiber. It requires
weak fairness separately for running the FIFO head, draining completions
and each worker's post and notification. Otherwise a scheduler could
take steps forever and still leave a finalizer parked.

### Waiting and ownership

`ProgJoins` includes both mandatory parent-to-child edges and public
waits. Arbitrary targets cover aliases that escape through `Var`. The
graph even allows targets a particular application cannot construct.
`Acyclic` independently checks that every nonempty subset of live
vertices has a vertex with no outgoing edge within that subset.
`RejectIsAtomic` requires a rejected attempt to leave both the wait
registrations and cancellation signals unchanged.

For example, let 2 own 4 and 3 own 5. If 4 joins 3, admitting
`cancel(2)` from 5 would create the cycle `2 -> 4 -> 3 -> 5 -> 2`.
Reject the request with `CyclicJoin` before signaling 2. Checking only
the immediate parent or searching to a fixed depth is insufficient.

The cycle argument extends to a finite graph of any size. A fresh child
has no outgoing edges. Removing an edge cannot create a cycle. Adding
`u -> v` creates one exactly when a path from `v` back to `u` already
exists, including a path of length zero. Check that condition and commit
the edge as a single operation. If validation spans turns, revalidate
before committing. Thus a finite set of fibers cannot be blocked solely
on one another's joins. A sink can still be blocked on external work.

`ProgPair` checks the common `run_pair` implementation. `first` records
publication history independently of the stamp comparison used by the
waiter. Delayed notifications can arrive in either order. `ValidWait`
checks selection, signaling and the outer release boundary. `NoRestart`
keeps published outcomes immutable and prevents a signaled child from
entering a new body. `ReleaseSafety` and `CleanupEntered` together check
exactly one release for each acquired child resource.

`CorrectResult` tracks the identities of failed children. Normally the
first error comes first. When the parent is canceled, failures are
reported in argument order. `both_outcomes` hands back the two cached
outcomes on normal delivery. Failures within one child are collapsed to
one error here. The cleanup model checks ordering within a resource
scope separately. The second-start fault represents supervised unwind
of a partially acquired pair. Other runtime failures require separate tests.

A blocked input may stay unready forever in `race` when its peer can
finish, and in `both` when its peer must fail. For `both_outcomes`,
both bodies must be able to finish. The model allows cancellation in
all these cases. It does not assume a timeout or fabricate EOF to make
an otherwise stuck program terminate.

### Resource obligations

In `ProgCleanup`, successful callbacks create obligations even before
the corresponding `arm` step. Cancellation can arrive in that gap.
`CleanupOrder` reconstructs the required release sequence from callback
history independently of the actual stack. `ReleasesEntered` checks that
each obligation is eventually entered or discharged by successful rename.
`NoReplay` and `FailureOrder` forbid replay and loss of failures.
`NoNewWorkAfterCancel` still permits completion of an in-flight rename.

The general rule is to register once under the mask, pop exactly one
obligation when entering its release and settle it before popping the
next. Only confirmed publication can disarm unlink. An error from one
release must leave the remaining obligations intact. Successful cleanup
cannot be guaranteed when the host refuses an operation. Entry, a single
attempt and reporting the result are the obligations under our control.

`ProgHandle` covers a readiness wait with no native operation in flight.
Close may withdraw it, even if the peer never produces input. An event
already queued can still arrive after descriptor reuse. `NoResurrection`
checks that it cannot change the retired read or the replacement read.
`SafeClose` checks at most one native submission and agreement of close
callers. Submitted OS operations instead retain their request and buffers
until they settle. Descriptor reuse never authorizes freeing a live request.

### Progress on libuv and other hosts

`ProgLoop` separates queue publication from notification. `Conservation`
counts each posted result once across the mailbox, ready queue and
delivery history. `Deliveries` checks eventual service. A failed signal
sets a fault flag observed by the fallback timer. Delivery here means
returning control to the supervisor or waiter. An adapter must still
report the notification failure through the typed runner boundary.

| Logical requirement | C implementation obligation and test |
| --- | --- |
| Fair dispatch | Use a bounded FIFO turn on the [libuv loop](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/design.rst). Keep idle processing active while ready work remains. Saturate the ready queue and check a timer and worker completion still run. |
| Reliable completion | Publish under synchronization before notifying. Retain a referenced wakeup or fallback timer through delivery, including after the last worker stops. Force coalescing, notification loss and a partial drain. |
| Safe cancellation | Invalidate the wait token before reusing it. A [canceled libuv request](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/request.rst#L64-L76) can still require a callback. Inject cancellation before submission, on callback and during release. |
| Independent progress | Keep CPU work off the loop and the IO pool. Use detachable readiness waits for pipes. Exercise a saturated compute worker, a full pipe and a child that never reads. |

JVM and Python need the same separation of blocking work and scheduler
progress. Node must yield to the host event loop. A long local pure call
can delay all callbacks. No backend can guarantee these premises for a
nonreturning thunk, an indefinitely blocked masked acquisition or a
finalizer waiting for a peer that needs that very finalizer to run.
A program that polls shared state forever can also evade the join graph.

## Counterexamples

The [runner](check.py) makes eight one-site changes to temporary copies.
It requires a trace and the expected failed check for each change.

| Deliberate fault | What TLC detects |
| --- | --- |
| Choose by notification delivery order | A later publication can win `join_either`. |
| Ignore a right-hand failure | A blocked left input needs an outside cancellation to rescue `both`. |
| Reject only self-joins | A child can wait for an ancestor that must join it. |
| Stop cycle detection after two hops | A longer cycle can span both branches of the ownership tree. |
| Signal before rejecting cancel | The target has already received a stop request despite `CyclicJoin`. |
| Skip registration on cancellation | A successfully acquired staging file misses its release. |
| Wait for a silent peer during close | Both close callers are parked and the reader cannot make progress without outside help. |
| Lose the last worker notification without a timer | The busy fiber keeps yielding while posted results never reach the waiters. |
