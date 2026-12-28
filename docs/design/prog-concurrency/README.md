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
sbt cli/assembly
python3 docs/design/prog-concurrency/check.py "$tools_dir/tla2tools.jar" \
  --bosatsu ./bosatsuj --mutations
```

For TLC alone, omit the assembly step and `--bosatsu ./bosatsuj`.
Omit `--mutations` for the ordinary checks. Use `--traces` to print the
TLC counterexamples too. The runner uses one worker, fingerprint index
zero, breadth-first exploration and TLC's default deadlock check. The
`.cfg` beside each module selects its invariants and temporal properties.

| Module | Distinct states | Bounds and environment |
| --- | ---: | --- |
| [ProgPair](ProgPair.tla) | 24,846 | One parent, two reservations, three pair policies, one resource per child, optional parent cancellation and failure before activation. |
| [ProgScope](ProgScope.tla) | 155 | One bracket or single child, inherited mask on or off, one cancellation request and distinct body and cleanup errors. |
| [ProgJoins](ProgJoins.tla) | 28,142 | Five fibers in a fixed tree. Each may try one join or cancel on any fiber, including itself. |
| [ProgCleanup](ProgCleanup.tla) | 4,808 | Nested directory and staged file, up to two cancellation requests, all 128 failure assignments for seven operations. |
| [ProgHandle](ProgHandle.tla) | 120 | One reader, two close callers, one delayed readiness event and one reuse of the descriptor number. |
| [ProgLoop](ProgLoop.tla) | 923 | One job on each of two workers, an optional continually yielding fiber, a FIFO ready queue, coalesced or failed notifications and a drain budget of one. |
| [ProgRoot](ProgRoot.tla) | 206 | One root with an inline effect, two sequential worker requests and a timer. Each submission may fail, and notifications can be delayed or lost. |
| [ProgNativeWait](ProgNativeWait.tla) | 448 | Three write chunks and two process waiters. Withdrawals, watcher close callbacks, deadlines, and child exit can interleave. |
| [ProgOwned](ProgOwned.tla) | 3,072 | One run with two handles and one child that may borrow the second handle. An open can fail, or succeed after its fiber was canceled. Every subset of the handles can fail to close. |
| [ProgPool](ProgPool.tla) | 40,295 | Three jobs and at most two workers, for an IO pool and a compute pool. Any worker can fail to start or be lost while idle or holding a job, any accepted job can be canceled, and a sleeping worker can wake with no signal. The run ends with the pool's shutdown. |

The counts are for separate graphs. TLC found no invariant violation,
deadlock or fair nonterminating behavior at these bounds. There is no
state constraint, depth cutoff or simulation. The models abstract from
payloads, physical time and memory layout. They do not verify the runtime
code, all interactions between these protocols or arbitrary user programs.

## Comparing the proposal with TLC

With `--bosatsu`, [replay.py](replay.py) extracts the seven library blocks
from the proposal and checks them together against the real
`Bosatsu/Prog`. A separate package must fail to import `Owned`, `start`,
`join_either`, `request_cancel`, `wait_fiber` and `scoped`. Otherwise an
application could bypass the ownership and cycle checks.
The shipped `test_workspace/Bosatsu/Prog/Concurrent.bosatsu` must hold the
same declarations and exports, in the same order. It may add comments.
The definitions that ship are then the ones the models and this replay check.
The runner then puts the same Bosatsu definitions, including the
nested functions in `run_pair`, into [a test interpreter](Replay.bosatsu.in).
The interpreter supplies scripted leaves, binds, recovery and the external
scope and fiber operations. The definitions decide whom to wait for, when
to stop, how to clean up and what to return.

The `Replay` predicates write terminal observations to TLC's user file.
After removing duplicates we expect 147 pair and 40 single-scope cases.
Each supplies a policy, cancellation boundary, publication order and
component outcomes. The assertions compare the full sequence of completed
calls and the final outcome. Distinct values identify each child. Combining
errors 1 and 2 yields 12 or 21, so order and duplication are observable.

| Event | Operation |
| --- | --- |
| 1, 2 | Reserve left or right. A bracket uses 1 for acquisition. |
| 3 | Complete the wait for either child. |
| 4, 5 | Join left or right by passing the same child twice. |
| 6, 7 | Signal left or right. |
| 8, 9 | Run the single-scope body or bracket release. |

For example, after a successful right publication, `both` must still
join the left. Its normal trace is `1 2 3 4 6 7 4 5`. A right failure
instead leads to `1 2 3 6 7 4 5`. Both signal each child before either
protected join. Canceling a parked wait omits that unfinished call.
The fixture also checks the public `join` and `cancel` wait modes, the
result of `uncancelable` and the cleanup order when the trigger wins
in `cancel_when`.

Replay checks the observable policy for these inputs. It abstracts away
the time spent parked, invalidated notifications and repeated schedules
with identical observations. TLC checks those transitions separately.
Startup faults produce no library result and are checked only in TLC.
The fixture cannot validate a backend's implementation of `scoped`,
masking through arbitrary `recover` frames or asynchronous interruption.

## Reading the properties

`TypeOK`, where a model has one, checks the domain of the modeled state.
Invariants must hold
after every step, including when no further progress is made. Properties
such as `RejectIsAtomic` constrain a transition. `P ~> Q` means that every
time `P` holds, `Q` holds then or eventually. `Completes` requires eventual
arrival at a terminal state.

Only a terminal state gets an explicit self-loop in `Next`. This lets
TLC distinguish completion from a state with no enabled action.
`ProgressPossible` also asks whether ordinary progress is enabled without
a rescue such as an optional cancellation from outside. This catches
stalls that a deadlock check alone can miss.

The pair, scope, join, cleanup and handle models use weak fairness of
`Advance`. Once continuously enabled, that action must eventually take a
step. Each
non-stuttering step consumes bounded work or moves a phase forward.
For example, each turn through the cleanup stack consumes a release or
settles the single rename attempt. No fairness assumption forces a
caller to request cancellation or an operation to succeed.

`ProgLoop` admits infinitely many turns by a busy fiber. It requires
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
registrations and cancellation signals unchanged. `CheckWait` separately
expands the target's dependencies to check every rejection. It also
checks registration and the signal for an accepted request. The model
uses interruptible public waits. Masked owner joins are in `ProgPair`.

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

`ProgPair` models the waits in `run_pair`. The initial wait, optional
second wait and two protected settlement joins each have their own
registration token. Both cached and delayed completions can resume a
wait. A stale notification can outlive its registration. `first` records
publication history independently of the stamp comparison used by the
waiter. Delayed notifications can arrive in either order. `ValidWait`
checks selection, signaling and the outer release boundary. `NoRestart`
keeps published outcomes immutable and prevents a signaled child from
entering a new body. `ReleaseSafety` and `CleanupEntered` together check
exactly one release for each acquired child resource.

`CorrectResult` tracks the identities of failed children. Normally the
first error comes first. When the parent is canceled, failures are
reported in argument order. `both_outcomes` hands back the two cached
outcomes on normal delivery and reports no error in any case: it has no
error type of its own, so a canceled `both_outcomes` ends as canceled
even when a child failed. Failures within one child are collapsed to
one error here. The cleanup model checks ordering within a resource
scope separately. Before activation either reservation or installation
of the pair frame can fail. No child can run in this interval. Otherwise
the scope would need to call `settle` without its required pair. Runtime
faults after activation require separate tests.

A blocked input may stay unready forever in `race` when its peer can
finish, and in `both` when its peer must fail. For `both_outcomes`,
both bodies must be able to finish. The model allows cancellation in
all these cases. It does not assume a timeout or fabricate EOF to make
an otherwise stuck program terminate.

### Resource obligations

`ProgScope` checks the contract shared by `bracket` and `with_fiber`.
`Handoff` checks the complete call order and the priority of errors over
cancellation. A pending request inside an enclosing release leaves the
inner body protected. A cleanly stopped child preserves the body result.
`Settles` requires every successful acquisition to reach settlement.

`ProgCleanup` models `with_dir` and `replace_file_at` written on
`bracket`, which is how `Bosatsu/IO/File` ships them. The staged file is
one `bracket` whose release reads how far the writer got. Closing the
staging handle and renaming the entry are each protected, so a request
that arrives during the close prevents the rename and one that arrives
during the rename lets it settle. The tests in `Bosatsu/IO/File` cancel
at each of these points and compare the calls and the error order.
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
`RejectLateRead` also covers the interval between marking the handle
closing and withdrawing the waiter.
`SafeClose` checks at most one native submission and agreement of close
callers. The C runtime agrees only for callers that wait on the same
close. A close that arrives after a failed close has finished reports
success there, where the model repeats the first result. Submitted OS operations instead retain their request and buffers
until they settle. Descriptor reuse never authorizes freeing a live request.

`ProgOwned` covers what `bracket` cannot: a handle or child the program
acquired outside a scope. `Registry` ties membership to the accepted
result and not to a receiving fiber, so the handle of a canceled open is
still owned. `ClosedOnce` gives each handle one close attempt, from the
program or from teardown. `ChildrenFirst` keeps a handle open while a
child borrows it and makes teardown collect every child before it closes
anything. `KillsRunning` allows a signal only from teardown and only to a
child that is still running. `NewestFirst` fixes the close order.
`NothingLeft` requires an empty registry at the end and a failed run
exactly when a teardown close failed. `Finish` waits for the opens in
flight. Without that guard a result accepted after teardown has no owner.
The model has no physical descriptors, so it cannot show reuse of a
closed number. `ProgHandle` covers that.

### Progress on libuv and other hosts

`ProgLoop` separates queue publication from notification. `Conservation`
counts each posted result once across the mailbox, ready queue and
delivery history. `Deliveries` checks eventual service, including restart
from an empty ready queue. `Reported` requires the supervisor to observe
each failed notification, even if the mailbox drained before the worker
tried to signal. The adapter must pass these faults to the typed runner
boundary. The C worker does not report a failed notification itself: its
watchdog timer finds the published result instead.


`ProgRoot` follows the single-root C runner. It checks that the starter
returns before a continuation runs and that success or error resumes the
matching frame exactly once. The loop gives the worker a request as one
command, which the worker takes under its lock. An IO worker can publish
a result before notifying the loop. The watchdog can deliver that result
and the root can
submit its next request before the previous notification arrives. The
notification only prompts a check of the current request's published
result. The model also checks that a failed submission does not enqueue
work and that shutdown waits for the worker's last send. Liveness assumes
a returning native operation and eventual scheduler and watchdog turns.
For a spawn request, the native operation ends when launch succeeds or fails.
The child's lifetime and the reaper's effect on runner shutdown are outside
this model.

`Ownership` tracks the root's live request explicitly until publication,
including the queued or executing worker's use of that request. A worker
that has published the result needs only the channel to send its last
notification. The channel stands for what the worker uses besides the
request: its lock and condition, and the socket it reports on. Shutdown
joins the worker before closing the channel, and the terminal state owns
neither a request root nor a channel.
These checks cover protocol ownership. The C runtime tests force Boehm
collection while a worker is parked, and the sanitizer and Memcheck jobs
exercise actual memory and descriptor lifetimes.

`ProgPool` follows the C runtime's two pools. Each worker follows the
protocol in `ProgRoot`. The model adds what several workers need: a slot
per worker, a FIFO of accepted jobs that only the loop reads and writes,
the wait on a condition variable, and one socket that every worker of the
pool reports on.

The loop posts a job by raising the worker's command count and signaling
its condition, both under the worker's lock. The model takes four facts
from the POSIX contract. A wait gives up the lock and blocks in one step
with respect to a thread that takes the lock and then signals. A signal
has no effect, and is not remembered, unless a thread is blocked. A wait
can return with no signal. A wait returns holding the lock. So a worker
looks at its count and its stop flag under the lock each time it wakes,
and sleeps only when both say there is nothing to do. `NoLostWakeup`
checks the result: no worker sleeps while it has a command or has been
told to exit. Darwin can return an error from a wait after taking the
lock again. The C worker treats that as a return with no signal, and as
a lost worker only if it persists. Both are transitions of the model.

A worker's byte on the shared socket holds its slot number and names no
job. It only prompts the loop to check that slot, as the slot's watchdog
also does, so `Deliver` stands for either. The model therefore does not
depend on the byte arriving. The C runtime does for speed: with a 10 ms
watchdog a lost byte costs up to 10 ms. Darwin refuses a non-blocking
send while another thread is sending on the same socket. With six
workers sending at once on one socket pair, about a third of the sends
failed that way on macOS. So the workers of a pool send under one mutex,
held for that one call. No worker holds it together with another lock
and the loop never takes it, so `Notify` stays one step.

The run ends with the pool's shutdown, which `ProgRoot` covers for one
worker only. Shutdown starts once no slot holds a job and no fiber has
one left to submit. `Conservation` then leaves no job waiting either,
which `Ownership` checks. The loop takes the workers in order: it sets
the stop flag under the lock, signals, and joins the thread. It closes
the socket after the last join. A worker whose job the watchdog
delivered may still owe its send when shutdown starts. `Ownership` also
checks that the socket and its send lock exist for every such send, that
a joined worker has returned before its lock and condition are
destroyed, and that every thread has returned before the socket closes
and the slots can be freed. `WorkerSafe` adds that a worker has at most
one command and that a worker told to exit has none left, so looking at
the stop flag first loses no job.

The C runtime checks each lock, signal and join. If one fails at shutdown
the run fails, and the runtime keeps the socket and the slots, since a
thread it could not join may still use them. The model has no such
failure. Nor does it cover a halted run, which a protocol violation
causes: that run admits no more waiting jobs, so its shutdown can begin
with jobs still in the queue. Only the loop holds those.

The loop posts a job to the first free worker and otherwise
parks it behind a busy one. Claiming a published slot admits the waiting
jobs in order before the claimed job completes. `Conservation` keeps each
accepted job in exactly one place. It also requires a waiting job to have
a busy slot whose delivery will admit it, and no free worker beside it,
so the loop cannot sleep on a backlog. `WorkerSafe` checks that a worker
never loads an empty slot and that the loop never replaces a job under
evaluation. `Once` and `RunsAccepted` check that a job runs and resumes
its fiber at most once, that a job withdrawn from the queue never runs
and that a job canceled after it was posted resumes as canceled.
`RejectIsFinal` allows a synchronous rejection only when no worker can
ever run the job. The C runtime is weaker here: a job whose post to a
worker fails, because that worker's lock or condition reported an error,
is rejected even if another worker is alive. That worker is then treated
as lost. A lost worker fails its job. With no worker left, the
waiting jobs fail too. In a compute pool a job that gets no worker fails
the run, which `Faulted` records. The pool stays in service after that:
waiting jobs are still admitted and new ones accepted, because a release
of the unwinding run may need them. `StrandedOnlyWithoutWorkers` allows a
waiting job to fail only when every worker is lost. `Settles` requires every accepted job
to resume its fiber, and cancellation still reaches posted jobs. The
model withdraws a canceled waiting job from either pool. The C runtime
does so only for compute. A canceled IO job keeps its place, runs, and
its fiber then stops, which every property here still allows.

The scheduler's part of a failed run is outside these models. The C
runtime records the first fault, asks the root to stop and keeps stepping
fibers. Each scope then stops and joins its children as on any other
exit, and both pools stay in service for their releases. A fiber whose
own wait was lost unwinds through its protected regions too. So does a
scope inside a release whose child was lost. A fiber never finishes
before the fibers it owns: one that still owns children when its stack
is empty stops them and waits. `test_runner_fault_unwinds` and
`test_runner_fault_in_release` in `c_runtime/test.c` cover these cases.
Only a protocol violation halts the run without unwinding, since the
scheduler's state is then in doubt.

`ProgNativeWait` checks withdrawal between accepting a write prefix and
closing its readiness watcher. The accepted bytes stay accounted for and
the unsent suffix stays unsent. A timeout or cancellation of one process
wait changes only that registration. Child exit returns the borrowed
descriptor before publishing the status.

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

Three rules in the models are steps that no property depends on, so
removing them passes TLC: in `ProgNativeWait`, waiting for the watcher's
close callback before publishing a withdrawal, and in `ProgRoot`, the
`insideStart` guards of `Check` and `Direct`. They record what the C
code does. A property for each remains to be written.

## Counterexamples

The [runner](check.py) checks 46 mutations in temporary copies. It
requires a trace and the expected failed check for each change.
With `--bosatsu` it also changes just the Bosatsu settlement code to
signal the left child twice and requires a failing replay assertion.

| Deliberate fault | What TLC detects |
| --- | --- |
| Choose by notification delivery order | A later publication can win `join_either`. |
| Ignore a right-hand failure | A blocked left input needs an outside cancellation to rescue `both`. |
| Resume a new wait with a stale token | Settlement can proceed before the required child publishes. |
| Run the left child during acquisition | No complete pair exists to settle if the second reservation fails. |
| Ignore the inherited mask | Cancellation can skip a protected nested body. |
| Deliver a value despite a request at the handoff | A scope canceled during its release still returns its body's value. |
| Let cancellation hide a failure | A scope with a failed release ends canceled and the failure is lost. |
| Acquire despite a pending request | A scope entered after a request acquires a resource instead of stopping. |
| Reject every wait | A valid join is reported as cyclic. |
| Drop an accepted cancellation | The caller parks without signaling the target. |
| Reject only self-joins | A child can wait for an ancestor that must join it. |
| Stop cycle detection after two hops | A longer cycle can span both branches of the ownership tree. |
| Signal before rejecting cancel | The target has already received a stop request despite `CyclicJoin`. |
| Skip registration on cancellation | A successfully acquired staging file misses its release. |
| Wait for a silent peer during close | Both close callers are parked and the reader cannot make progress without outside help. |
| Accept readiness after close wins | A queued event can return success instead of `BadFileDescriptor`. |
| Leave idle processing stopped | An empty ready queue receives work that cannot run. |
| Check signal failures only with queued results | A late failure goes unreported at shutdown. |
| Lose the last worker notification without a timer | Posted results can remain stuck while the loop sleeps. |
| Run the root before the starter returns | A continuation re-enters its own suspension call. |
| Accept a stale callback for the root | A callback resumes the wrong frame. |
| Use a wakeup as proof the next request completed | A delayed send resumes a request with no published result. |
| Drop the root IO watchdog | A lost notification leaves the root waiting even though the worker has finished. |
| Retain a request after delivering its result | A completed wait leaves a live request root. |
| Close the channel before the worker's final send | Shutdown frees the channel while the worker still owns it. |
| Forget withdrawal after partial write progress | The next chunk is accepted after cancellation. |
| Withdraw the other process waiter | A waiter loses its registration without a request or deadline of its own. |
| Publish exit while a descriptor is borrowed | A waiter observes completion before it can safely use the handle. |
| Report a child failure from a canceled `both_outcomes` | The scope raises an error its type cannot carry. |
| Skip admission when a slot frees | A job waits beside a free worker with nothing left to admit it. |
| Post to a busy worker | The job that worker held is recorded as posted but occupies no slot. |
| Claim a slot before its job publishes | The slot empties while its command is not yet taken, so the worker would load an empty slot. |
| Deliver a value to a job canceled after posting | A canceled fiber resumes with a result. |
| Leave a withdrawn job in the queue | A job whose fiber already resumed can still be admitted and run. |
| Ignore the queue when the last worker is lost | Waiting jobs remain with no slot whose delivery could admit them. |
| Stop admitting jobs once a compute job is lost | A waiting job is failed although a worker is free to run it, and the release that needed it is cut short. |
| Report a lost compute job without failing the run | The run succeeds although a fiber lost its wait. |
| Admit the newest waiting job first | A job overtakes one that was accepted before it. |
| Post a job without signaling its worker | The worker sleeps with a command it never takes. |
| Sleep without looking at the command count | A worker that was posted a job before it reached its wait sleeps through it. |
| Tell a worker to stop without signaling it | The worker sleeps on and shutdown never joins it. |
| Close the shared socket once one worker is joined | Another worker is still running, and may still owe its send. |
| Own a handle only if a fiber receives it | The handle of a canceled open is open and in no registry. |
| Tear down while an open is in flight | The open succeeds after teardown and its handle stays open at the end of the run. |
| Close handles before the children are collected | Teardown closes a handle that a running child still borrows. |
| Kill a child that has already exited | Teardown signals a child that only needs to be collected. |
| Close the oldest handle first | Teardown closes handles in the order they were opened. |
| Stop teardown at the first failed close | The remaining handle stays open. |
| Let teardown close a handle the program closed | A closed handle is still in the registry and would be closed again. |
| Succeed although a teardown close failed | The run reports no fault after losing a close error. |
