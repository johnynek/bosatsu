# Prog Concurrency API Design

**Status** Proposed. Updated 2026-12-13.

A Bosatsu program should be able to hash two inputs in parallel, wait for a
child process while draining its pipes, and stop work without leaking an open
file. The caller should usually be able to express this without managing a
thread, a pool, or the lifetime of a fiber.

The safety requirement is the same for every backend. **Out of memory is the
only permitted runtime crash.** Every other failure must have a typed
representation and a handler. The rollout below treats this as a release
criterion. Today's runtimes still have paths that violate it.

## Decisions

- Keep `Prog[e, a]` as the effect boundary. Constructing a program, including
  a concurrent one, performs no work.
- Put the new operations in `Bosatsu/Prog/Concurrent`. Prefer operations that
  own their children. Keep unrestricted `start` private.
- Use one libuv loop per C program run and a separate, bounded pool for pure
  computation. The loop schedules fibers and owns IO state.
- Make acquisition, finalization and child ownership safe under cancellation
  **before** publishing any operation that can cancel work, including `race`
  and fail-fast parallel composition.
- Keep the same outcome and resource semantics on JVM, Python and Node.
  Available parallelism can differ. Correctness must never require two CPUs.

## What exists today

`Bosatsu/Prog` already provides a stack-based interpreter, typed errors,
`recover`, `recursive` and atomic `Var` operations. The C runtime already runs
`Main` and `ProgTest` on libuv. Timers and process waits can suspend. There
is still one current program, continuation stack and resume slot per run.
A completion callback can re-enter the interpreter directly.

The current C stream helpers call `uv_fs_read` and `uv_fs_write` with null
callbacks, which [run synchronously](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/fs.rst).
A process has one pending wait slot. The Scala and Python interpreters
execute a single program synchronously. Adding a second continuation to any
of these runners alone would leave programs vulnerable to starvation.

For example, start a child that echoes stdin to stdout. One fiber reads its
output. Another writes its input. If the first read blocks the only loop
thread, the second fiber never runs. This must work even with a single CPU
worker.

## Programming model

A **fiber** is one execution of a `Prog`. It owns a continuation and may be
parked without occupying a thread. A **compute job** evaluates a pure
function. It can use a different CPU while the loop handles IO. A fiber can
submit many jobs over its lifetime.

### Running two programs

The following signatures describe the proposed API. The implementation
stages below specify when each operation becomes available. Here `external`
stands in for a proposed implementation. Prefer writing library operations
in Bosatsu over adding a runtime entry point for each one.

```bosatsu
package Bosatsu/Prog/Concurrent

from Bosatsu/Prog import Prog, await

enum Outcome[e: +*, a: +*]:
  Canceled
  Errored(error: e)
  Succeeded(value: a)

external def compute[a](thunk: Unit -> a) -> forall e. Prog[e, a]
external cede: forall e. Prog[e, Unit]

external def both_outcomes[e, a, b](
  left: Prog[e, a], right: Prog[e, b], combine_errors: (e, e) -> e
) -> Prog[e, (Outcome[e, a], Outcome[e, b])]
```

`compute(_ -> hash(bytes))` defers the hash until execution. The calling
fiber waits for the value. `pure(hash(bytes))` evaluates the hash before
`pure` is called. Wrapping that expression in `start` is too late to move
the work. If a thunk returns a `Prog`, the worker has produced a description
of effects. Only the interpreter can execute them.

`cede` puts the caller at the back of the ready queue and gives the scheduler
a chance to run other fibers and service IO. It makes no promise about which
fiber runs next.

`both_outcomes` starts both programs and waits for both, even when one
fails. Results are in argument order. A failure on the left cannot hide a
failure on the right.

On normal return the caller sees both outcomes separately. If the parent is
canceled, there is no caller to receive that pair. The shared error type
and combiner let the scope report failures encountered while stopping
children. Use `map_err` to bring different child error types into one
application error type. If cancellation interrupts the scope, propagate
one outstanding failure directly or combine two in argument order.

For the common case where both results are required, offer `both`. For the
first result, offer `race`. Both own their children. These signatures show
the error policy explicitly. An IO wrapper can supply the same combining
function at every call site.

```bosatsu
external def both[e, a, b](
  left: Prog[e, a], right: Prog[e, b], combine_errors: (e, e) -> e
) -> Prog[e, (a, b)]

external def race[e, a](
  left: Prog[e, a], right: Prog[e, a], combine_errors: (e, e) -> e
) -> Prog[e, a]
```

- `both` returns a pair on success. The scope asks the other child
  to stop as soon as it observes a failure, even on the right.
  Joining the left child first would hang if it never completed.
- `race` selects the first completed result, including an error. It requests
  cancellation of the loser. Ties follow scheduler order.
- Both wait for all cleanup. A failure while stopping a sibling must be
  reported even if the winner succeeded. Combine two failures with the
  primary failure first, then the other failure. A sibling that finishes
  successfully during shutdown needs no error handling.
- Parent cancellation propagates to both children. A combinator cannot turn
  cancellation of its own caller into a successful pair of canceled outcomes.

For example, each branch can read an input and then move its expensive
transformation to a compute worker. A slow read on one branch does not
prevent the other branch from computing.

```bosatsu
def transform_pair[e, a, b](
  left: Prog[e, a], right: Prog[e, a],
  transform: a -> b, combine_errors: (e, e) -> e
) -> Prog[e, (b, b)]:
  def run(input: Prog[e, a]) -> Prog[e, b]:
    value <- input.await()
    compute(_ -> transform(value))

  both(run(left), run(right), combine_errors)
```

### Low-level operations and ownership

```bosatsu
external type Fiber[e: +*, a: +*]

# Private. Only the implementation of an owning scope may start a child.
external def start[e, a](p: Prog[e, a]) -> forall f. Prog[f, Fiber[e, a]]

enum JoinError:
  CyclicJoin

external def join[e, a](fiber: Fiber[e, a]) -> Prog[JoinError, Outcome[e, a]]
external def request_cancel[e, a](fiber: Fiber[e, a]) -> forall f. Prog[f, Unit]

def cancel[e, a](fiber: Fiber[e, a]) -> Prog[JoinError, Outcome[e, a]]:
  (
    _ <- request_cancel(fiber).await()
    join(fiber)
  )
```

Executing `start(p)` registers a fresh child with its owner before the child
can run or cancellation can intervene. Reusing `p` creates a new execution.
The child may finish before the caller next runs.

A valid join parks the waiter and returns the child's immutable outcome.
Multiple simultaneous or subsequent joins see the same outcome. Child
errors are values, independent of the waiter's error channel. Canceling a
waiter removes only its own registration.

Why give public `join` a small error type? A `Var` can carry a fiber back to
itself, or two fibers can try to join each other. Check for cycles before
parking. Include mandatory scope-exit waits in the graph from the moment
a child is registered. Reject an edge that would close a cycle. The
attempted join fails without changing the target's outcome. Internal
joins on an owner's own children can be infallible because the ownership
edges are already present.

A live fiber belongs to one run. Host adapters must reject a live handle
from another run with a typed boundary error before exposing it to Bosatsu.

`request_cancel` is idempotent and returns without waiting. `cancel` also
waits and reports the actual outcome. Completion may have won the race.
When stopping a group, request cancellation of **every** child before
waiting for any one of them.

### Bound the lifetime of a child

Consider this unsafe use of the private primitive with the
[scoped file API in core_alpha 10](../files_and_directories.html).

```bosatsu
with_file(path, Read, h -> (
  child <- start(read_all_bytes(h, 4096)).await()
  pure(child)
))
```

The file could close before the first read. Attaching the child to the
parent fiber's lifetime is insufficient. The parent can continue long after
it has left `with_file`.

In the safe version, `both_io` owns both executions. Even if the other
branch fails first, the file stays open until its reader has stopped.
The IO helper chooses how to combine errors once, using the existing
`MultipleErrors` constructor. Application code only supplies the work.

```bosatsu
def both_io[a, b](
  left: Prog[IOError, a], right: Prog[IOError, b]
) -> Prog[IOError, (a, b)]:
  both(left, right, (first, second) ->
    MultipleErrors("concurrent IO", first, second)
  )

def read_while[b](
  path: Path, other: Prog[IOError, b]
) -> Prog[IOError, (Bytes, b)]:
  with_file(path, Read, h ->
    both_io(read_all_bytes(h, 4096), other)
  )
```

Offer a scoped operation for callers who need to control a child directly.

```bosatsu
external def with_fiber[e, a, b](
  child: Prog[e, a],
  use: Fiber[e, a] -> Prog[e, b],
  combine_errors: (e, e) -> e
) -> Prog[e, b]
```

The callback borrows the fiber. On every exit, the scope requests
cancellation of unfinished work and joins the child before returning.
Even if the handle escapes through the callback result or a `Var`, the
execution has ended. Nest the child scope **inside** the scope of any
resource it borrows. Handles still need runtime checks because aliases can
escape.

The scope accounts for child errors when the callback exits. An earlier
child failure does not interrupt the callback. Use `both` for fail-fast
behavior. A failed child fails the scope even if the callback never called
`join`. Joining observes the result and never consumes it. To handle a
child failure locally, apply `recover` to the child before starting it.
If both body and child fail, combine body error first, then child error.
A child canceled cleanly on scope exit leaves the callback result intact.

## Cancellation and resources

Cancellation is a request to stop at a safe point. A request may arrive
before a child starts, while a callback is running, or during cleanup.
Check at scheduling boundaries, before starting an effect, on resumption
and at `cede`. A pure function can run to completion without checking.
There is no promise of bounded cancellation latency.

### The prerequisite for public cancellation

Ordinary `recover` handles a typed error. It cannot protect the gap between
a successful acquisition and installing cleanup. The interpreter must own
a stack of finalizers and know when delivery of cancellation is masked.
Masking records the request and defers delivery until the protected work
has finished. Keep that mechanism internal and expose a resource combinator.

```bosatsu
external def bracket[e, r, a](
  acquire: Prog[e, r],
  use: r -> Prog[e, a],
  release: r -> Prog[e, Unit],
  combine_errors: (e, e) -> e
) -> Prog[e, a]
```

1. If cancellation has already won, skip acquisition. Otherwise protect
   acquisition through registration of the finalizer. A failed acquisition
   owns its partial cleanup. A successful one must install exactly one
   release before unmasking, even if a cancellation request is pending.
2. Run the body with cancellation restored. If cancellation was pending,
   skip the body and proceed directly to release.
3. Stop and join children that borrow the resource. Run registered releases
   in reverse acquisition order, protected against repeated cancellation.
   One failing release cannot skip the remaining releases.
4. Publish one outcome only after outstanding requests have settled and
   cleanup has finished. A request arriving during release cannot replace
   an already selected failure or cause another release.

| Body exit | Release succeeds | Release fails with `close_err` |
| --- | --- | --- |
| Success | Return the value | Raise `close_err` |
| Failure `err` | Raise `err` | Raise `combine_errors(err, close_err)` |
| Cancellation | Continue canceling | Raise `close_err` at this bracket |

The table describes the exit from one bracket. If a request arrives
during a successful release, honor it before the next unprotected step.
A pending request wins over an unpublished success. Failure takes
precedence over cancellation. Once the loop publishes the outcome,
further requests leave it unchanged.

The last row matters for type safety. Consider a file bracket returning
`Prog[IOError, a]` inside `map_err` to an application error. A close failure
must pass through that conversion, even during cancellation. Publishing the
raw `IOError` directly as the outer fiber's error would violate its type.

Cancellation alone skips ordinary `recover`. A real failure during unwind
can run the enclosing typed error handlers with cancellation masked.
If handled successfully, resume cancellation and skip the normal success
continuations outside the handler. If unhandled, the fiber finishes
`Errored`. A clean cancellation finishes `Canceled`. A caller can explicitly
handle errors, but the runtime may never silently drop them.

### Ownership across a callback

A cancellation race is also a resource ownership race. For example, an
open request can finish successfully after cancellation was requested.
The request owns the descriptor until it transfers ownership to a registered
scope or to the caller. An abandoned result must be closed exactly once.
The same rule applies to partially constructed pipes and spawned processes.
Using a raw acquisition with a later manual close leaves the interval in
between unprotected. Teach and use scoped operations by default.

`replace_file` illustrates a harder case. It stages a file,
writes it, flushes, closes and finally renames the staging entry. Protect
the transition from owning the staging file to publishing it.

- Cancellation before publication closes the handle and removes the owned
  staging entry. Preserve any errors from the writer, close and removal.
- Once rename is in flight, settle it and record whether publication
  succeeded before delivering cancellation. After publication, disarm
  staging cleanup. Never remove the destination or repeat the write.
- Cancellation cannot undo effects already visible to other processes.

This requires a protected transition for committing or disarming a
finalizer in addition to ordinary `bracket`. Keep this facility inside
the resource implementation. A public general-purpose masking API can wait.

## Failure boundaries

`Prog[e, a]` cannot manufacture an arbitrary `e`. In particular, `Main` and
`ProgTest` quantify over the error type. Assign every failure a type at the
boundary that can handle it.

| Event | Representation and required action |
| --- | --- |
| File, timer or process request fails, including synchronous submission failure | Resume once with the operation's declared error, such as `IOError` or `RunError`. |
| A host lacks a requested IO guarantee | Return the documented `Unsupported` value before doing that operation. Never replay a callback to try a weaker implementation. |
| Child raises `e` | Store `Errored(e)`. The owning scope must observe it. |
| Join would create a wait cycle | Return `CyclicJoin` to that waiter. Keep the other fibers runnable. |
| Compute queue is full | Suspend the submitter. Free capacity admits a waiting job. Saturation needs no error value. |
| The runtime cannot initialize, maintain or shut down its scheduler | Return a typed runner failure to the host boundary. A failed run cannot be reported as success. |

For the last row, the runner needs a result separate from the Bosatsu
program's `e`. Model it as a sum of a completed program outcome and a
`RuntimeFailure`. Use a discriminated union for the failure cause,
including `InitializationFailed`, `WorkerFailed`, `NoProgress`,
`ProtocolViolation` and `ShutdownFailed`. Carry the operation and host
error information as fields. Preserve any prior outcome and subsequent
cleanup failures. Render diagnostics from these values.

A failed startup must release partially initialized resources before any
user code runs. If a scheduler fails during execution, stop admitting work,
settle outstanding operations and unwind owned resources.

The embedding API returns this typed result. The CLI handles a runner
failure with a diagnostic and a nonzero exit status. The test runner turns
it into a failed test. Never reinterpret a `Prog` node as an error payload,
invent a successful value, or leak a host exception, rejected promise,
signal or panic. Ordinary application and IO errors stay recoverable
inside the program.

For example, if a suspended run has no runnable fibers, no external source
of progress and no pending completion, return a typed scheduler failure.
A legitimate wait for input can take arbitrarily long. A timeout by itself
is no proof of deadlock. Replace the current runner's fatal paths for
unfinished work and duplicate resumes before admitting concurrent programs.
A late callback for a retired request must safely release its resources
without resuming anyone. An unexpected duplicate completion is a protocol
failure to report through the runner.

## C and libuv

### One loop, many continuations

Split `BSTS_Prog_Runtime` in `c_runtime/bosatsu_ext_Bosatsu_l_Prog.c`
into run-wide state and per-fiber state. The run owns the libuv loop,
ready queue, root scope, pending requests and worker completions. Each
fiber owns its current program, continuation and finalizer stacks, child
scope, cancellation flag, wait registration and joiners.

```text
                         libuv loop
               ┌────────────────────────────┐
               │  ready fibers, IO, timers  │
               │  scope exit, join waiters  │
               └──────┬─────────────┬───────┘
                      │             │
              filesystem work    pure thunks
                      │             │
                libuv pool      bounded CPU pool
                      │             │
                 callbacks      completion queue
                      └──────► loop ◄──────┘
```

Only the loop changes fiber state. A fiber is ready, running, waiting,
finalizing or finished. Waiting must retain whether the continuation is
running a finalizer. Cancellation is an independent flag. A blocked fiber
with cancellation requested still owns its outstanding request.

- Drain a FIFO ready queue with `uv_idle_t`. Start it on the transition
  from empty to nonempty and stop it when empty so the loop can sleep.
- Keep stepping and unwinding stack-safe. Limit interpreter steps per
  turn **and** total work per loop iteration.
  Count continuation unwinding as work. Start with 1,024 steps per fiber
  and tune with timer latency and throughput measurements. A budget cannot
  interrupt a single pure call. Use `compute` for expensive work.
- A completion records its result, makes the waiter ready at most once and
  returns to libuv. Never recursively run the interpreter or `uv_run` from
  a callback. Handle an immediate submission failure even when there will
  be no callback.
- Register a joiner or read the cached outcome in one loop transition.
  Publish the terminal outcome once, detach all joiners and enqueue each
  live waiter once. Perform the same bookkeeping when a waiter cancels.
- At shutdown, stop admission, settle children and worker jobs, drain
  callbacks and close handles before releasing the loop or its roots.
  A wakeup handle must keep the loop live while workers are outstanding
  without preventing an idle, completed program from exiting.

Use one private wait primitive for `race` and `both`. Check both terminal
states and register for either child's completion in one scheduler step.
This avoids losing a wakeup between checking a result and parking. Remove
both registrations when the wait ends.

Keep `Var.update` atomic on every backend. Its pure callback can be
retried. A successful update commits once and returns the projection of
that same update.

### Keep computation separate from filesystem work

[Libuv's thread pool](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/threadpool.rst)
is shared across loops and services filesystem and name resolution
requests. Filling it with CPU jobs can delay even the file close needed
to finish another scope. Reserve it for IO. Do not implement `compute`
with `uv_queue_work`.

Use a bounded Bosatsu pool shared by fibers, with long-lived workers
created using `uv_thread_create`. Size it for the available CPU budget.
Use a mutex and condition variable to wake idle workers. Never create a
thread per fiber. A full submission queue parks the fiber without blocking
the loop or requiring an available CPU worker to process its completion.

A worker evaluates only `thunk(())`. It never runs a `Prog` continuation,
mutates a handle or submits more work and waits on the same pool. Capturing
a `Var` or returning a `Prog` does not execute effects. Audit shared lazy
values, generated static initialization, pure externals and interpreter
state before allowing parallel calls. A pure type alone cannot establish
that a host implementation is thread-safe.

Publish the result to a synchronized completion queue, then signal the loop
with `uv_async_send`. [Wakeups can coalesce](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/async.rst).
Drain queued results and arrange another wakeup if a fairness budget leaves
work queued. Use explicit synchronization for publication. Check wakeup
errors and retain a way to notify the supervisor if the normal path fails.

`compute` promises a deferred pure result. Allow a smaller worker count if
some threads cannot start. On C, establish a functioning pool before
accepting a run that requires offloading. If no worker can safely run,
return a typed initialization failure. Silently evaluating a heavy thunk
on the libuv loop could prevent all IO and cancellation from progressing.
A backend that only offers cooperative execution must document that
capability up front.

### Memory and worker lifetime

Follow the [libuv integration contract](https://github.com/johnynek/bosatsu/blob/main/docs/design/2342-document-the-libuv-c-runtime-integration-contract.md)
and the [Boehm thread registration API](https://github.com/ivmai/bdwgc/blob/v8.2.8/include/gc.h).

1. Use a thread-safe collector and `GC_THREADS` in runtime and generated
   C builds. Initialize the collector on the main thread and enable
   explicit registration before starting workers.
2. Register each worker with Boehm before touching any `BValue`. Confirm
   registration before accepting jobs. Unregister only registrations
   owned by that worker, after its last access to managed data.
3. Keep queued closures, continuations, native requests and results
   reachable from GC-scanned roots through completion. A pointer in
   libuv-owned memory alone is insufficient. Ordinary libuv file workers
   should use stable native buffers without traversing the Bosatsu heap.
4. Canceling queued work can remove it before execution. A running pure
   thunk finishes safely. Discard its value if cancellation won, then
   acknowledge completion. Never kill a thread or reclaim its captured
   values early. Shutdown joins the workers.

### IO scheduling and cancellation

[Libuv cancellation](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/request.rst)
can fail once a request starts. Even a successful cancellation can still
deliver a callback. Keep the request alive until its last callback. Resolve
the race on the loop using a unique registration for each wait.

| Operation | Action on cancellation |
| --- | --- |
| Sleep | Stop and close the timer. Account for its close callback. |
| Join or process wait | Detach just this waiter and its deadline. Leave the target running. |
| File request | Attempt cancellation where supported. Settle the actual result, including any returned resource. |
| Stream read | Remove the read waiter. Stop reading when there is no demand. Preserve buffered bytes for the next reader. |
| Write or rename | Settle the in-flight operation and account for partial or committed effects. Never replay it automatically. |
| Finalizer or close | Finish once. Keep its error even if cancellation is requested again. |

Use asynchronous `uv_fs_*` calls for regular files. For descriptor-relative
operations with no libuv equivalent, dispatch the native operation on the
IO side while retaining the directory handle. A blocked pipe must never
occupy the loop or monopolize a bounded worker pool needed to unblock it.
Use stream readiness and asynchronous writes for pipes and terminals.
Bound buffered input and pending writes to apply backpressure.

Serialize operations that share a file position or decoder. Byte and UTF-8
reads share one cursor, including any incomplete scalar. Preserve write
order across text and bytes. Allow independent read and write progress on
full-duplex streams. Cancellation of one waiter must never close a handle
borrowed by another.

Move each shared handle from open to closing **before** submitting close.
Reject new operations with `BadFileDescriptor`, settle in-flight operations
and issue at most one native close. Coalesce concurrent close callers.
Do not retry a failed close against a potentially reused descriptor. A
callback must refer to the original handle and request, even if the OS has
already reused its descriptor number. Convert broken pipes and file-size
limit failures to typed errors without changing an executed child's signal
behavior.

### Processes

Preserve the [existing process contract](minimal_prog_io_tools_design.html#spawned-process-lifecycle)
as the runner becomes concurrent.

- Keep literal argv, per-command environment and working directory, and
  the distinction between launch failure and a nonzero exit. Use the
  existing normalized status, including `128 + signal` on POSIX.
- Replace the single pending wait slot with one shared completion and
  multiple waiters. `wait`, `poll` and `wait_timeout` agree on the cached
  result. A timeout removes only that waiter. A backend that copies data
  on behalf of `UseHandle` must settle those copies before it reports
  completion.
- Canceling `wait` never invokes `terminate` or `kill`. Those explicit
  operations target the direct child. A managed `with_process` or
  `with_command` scope still performs its own shutdown and reaping on exit.
- `Pipe` allocates handles for the caller. `UseHandle` borrows a handle
  with a checked direction. Keep that borrow valid through completion.
  Managed capture owns its internal pipes and must drain stdout and stderr
  concurrently, even while supplying input.

## Secondary backends

Use one semantic test suite across backends. Vary worker counts and
scheduling order. None of the tests should depend on true parallel speedup.

### JVM and Scala.js

Keep expression evaluation in `MatchlessToValue` pure. Move execution of
program values out of the synchronous `PredefImpl.run_prog` loop into a
runner parameterized by a Cats Effect `F[_]`. Give each run its own IO
environment, input cursors, output collection and child registry. Isolate
mutable evaluation state before running the same closure on two workers.

Use [Cats Effect fibers](https://typelevel.org/cats-effect/docs/typeclasses/spawn)
and [cancellation masking](https://typelevel.org/cats-effect/docs/typeclasses/monadcancel)
to implement the contract. Retain the Bosatsu terminal outcome for repeated
joins. Cats Effect's [cancel](https://typelevel.org/cats-effect/api/3.x/cats/effect/kernel/Fiber.html)
waits for finalization. Calling it sequentially for each sibling would break
the request-all-before-waiting rule. Translate host failures at the adapter
that knows the operation's error type.

Propagate the effectful boundary through `LibraryEvaluation`, `EvalCommand`
and `TestCommand`. Construct `Output` only after `Main` or `ProgTest`
completes. On JVM, move blocking host IO off compute threads. On Scala.js,
return control to the JavaScript event loop, including for timers. Keep
`Future` or Promise conversion at the outer host boundary.

### Node

Replace synchronous reads and spin waits on the execution path with
asynchronous Node operations and timers. The first Scala.js implementation
of `compute` can yield and then evaluate locally. Long pure calls still
block that event loop. [Node workers](https://nodejs.org/api/worker_threads.html)
cannot directly receive an arbitrary evaluator closure through
[structured cloning](https://developer.mozilla.org/en-US/docs/Web/API/Web_Workers_API/Structured_clone_algorithm).
Do not promise a CPU thread for that backend. Keep unavailable host
operations typed as `Unsupported`, including process operations where
the backend lacks them.

### Python

Turn the loop in `ProgExt.py` into a cooperative runner that can park and
resume a continuation. Use asynchronous waits and isolate blocking host
calls from the scheduler. A bounded executor can run pure work, with
[limited CPU parallelism on GIL-enabled builds](https://docs.python.org/3/library/threading.html#gil-and-performance-considerations).
Marshal completions back to the runner. Convert host exceptions, including
worker submission errors, into the declared operation or runner failure.

## Rollout and acceptance tests

Each step must keep existing programs working. Run the C tests on Linux
and macOS with the pinned dependencies. Exercise both vendored and system
builds with thread support. Reuse the JVM, Node and Python program tests
for semantic parity. A platform can report a missing capability only where
the API provides a typed way to do so.

1. **Internal scheduler.** Split run and fiber state. Keep the public API
   unchanged. With a deterministic ready queue and a controllable clock,
   prove a busy program cannot starve a timer, a synchronous completion
   cannot recurse into the runner, and multiple joiners see one result.
   Inject submission failures, late callbacks and duplicate notifications.
2. **IO progress.** Make the echo example work whichever fiber runs first.
   Test simultaneous process waits with independent deadlines, blocked
   reads, mixed text and byte access, and a close racing descriptor reuse.
   Check that callbacks cannot act on the replacement descriptor.
3. **Compute and yielding.** Add `compute` and `cede` after the runners
   can suspend. Saturate a one-worker CPU pool while filesystem and timer
   requests complete. Force GC during submission, execution, cancellation
   and delivery. Exercise coalesced wakeups, startup failures and shutdown
   with jobs pending.
4. **Structured execution.** Implement private `start`, joining and
   `Outcome`. Publish `both_outcomes` once both children always settle.
   Test two different failures, a child finishing before registration of
   a waiter, repeated joins, a wait cycle through a `Var` and an escaped
   reference to a completed child.
5. **Resource safety.** Implement `bracket`, protected ownership transfer
   and cancellation internally. Migrate `with_handle`, `with_file`,
   `with_new_file`, `with_dir`, `with_temp_file`, `replace_file`,
   `replace_file_at`, `with_command` and `with_process`. Inject cancellation
   at every transition, especially after acquire, during close and on both
   sides of rename. Verify cleanup counts, error order, `map_err` during
   unwind, child reaping and absence of leaked work.
6. **Public cancellation.** Only after step 5, expose `with_fiber`,
   `join`, `request_cancel`, `cancel`, `both` and `race`. Test cancellation
   before start, during a join, during running compute, during cleanup
   and after completion. Verify that the loser has finished cleanup
   before `race` returns. Never use elapsed time alone to establish order.

Every step has the same failure test. Inject each non-OOM failure at the
host boundary and assert the precise typed result, the resources still
owned, and the absence of uncaught host exceptions or process termination.
Run signal and crash regressions in subprocesses. A test that merely
checks for a nonzero exit cannot distinguish a handled error from a crash.

## Design influences

- [Haskell async](https://hackage.haskell.org/package/async/docs/Control-Concurrent-Async.html)
  supplies the model for `with_fiber` and for making scoped composition
  the easy path.
- [Cats Effect](https://typelevel.org/cats-effect/docs/typeclasses/monadcancel)
  separates cancellation from ordinary errors. Bosatsu stores a successful
  value directly in `Succeeded`.
- [Tokio tasks](https://docs.rs/tokio/latest/tokio/task/) distinguish a
  cancellation request from waiting for termination. Its
  [blocking work](https://docs.rs/tokio/latest/tokio/task/fn.spawn_blocking.html)
  illustrates why a running pure computation needs a different policy
  from a pending timer.
- [Python task groups](https://docs.python.org/3/library/asyncio-task.html#task-groups)
  demonstrate the value of stopping siblings, waiting for cleanup and
  preserving multiple failures.
