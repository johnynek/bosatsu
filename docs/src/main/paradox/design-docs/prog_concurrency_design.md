# Prog Concurrency API Design

**Status** Partly implemented. Updated 2026-12-15. The package, a fiber
scheduler on each backend and the C worker pools exist. `core_alpha`
exports the package, and the `Bosatsu/IO` resource helpers are written on
`bracket`. See [the rollout](#rollout-and-acceptance-tests).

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
- Implement `both_outcomes`, `both`, `race`, `with_fiber`, `bracket` and
  `uncancelable` in Bosatsu. Share one private `join_either` for waiting on owned children.
  Each backend supplies the same seven operations marked `external` below.
- Use one libuv loop per C program run and a separate, bounded pool for pure
  computation. The loop schedules fibers and owns IO state.

- Make acquisition, finalization and child ownership safe under cancellation
  **before** exposing concurrent children. Even a runner failure can force
  a scope to stop work.
- Keep the same outcome and resource semantics on JVM, Python and Node.
  Available parallelism can differ. Correctness must never require two CPUs.

## What exists today

`Bosatsu/Prog` already provides a stack-based interpreter, typed errors,
`recover`, `recursive` and atomic `Var` operations. The C runtime runs
`Main` and `ProgTest` on libuv. Each fiber keeps its continuation
stack across suspension. Completions schedule a bounded turn, and
blocking IO runs on a worker. Process launch also runs there because
[libuv's Unix launch can wait for exec](https://github.com/libuv/libuv/blob/v1.52.1/src/unix/process.c#L839-L892).
The `spawn` effect resumes after launch succeeds or fails. The IO pool
has one worker. A request that arrives while it is busy waits in a queue
owned by the loop, so its fiber parks without blocking the loop. The next
launch can start while children from earlier launches are still running.
The loop observes exit with
`waitpid(WNOHANG)` and caches the status for `wait`, `wait_timeout`, and
`poll`. A referenced watcher keeps the C runner alive until each child is
reaped. Once the root produces its result, the run kills the children the
program has not collected and closes the handles it left open, as
[What a run owns](#what-a-run-owns) specifies. `with_command` owns
shutdown and cleans up the child when its scope exits.

The C runtime schedules fibers from a FIFO ready queue on that loop.
Stream IO parks on libuv readiness and issues bounded nonblocking
transfers. A private withdrawal hook can remove a stalled stream or
process wait while preserving the handle and child. Fiber cancellation
uses the same hook. It also withdraws a sleep and a compute job that no
worker has started. Process waits have independent registrations and
deadlines. A child borrows its `UseHandle` resources until exit.
Opening a named FIFO and flushing a host C standard stream still use
the IO worker. Bosatsu writes use unbuffered descriptor IO.

`Bosatsu/Prog/Concurrent` holds the definitions below. The C, JVM,
Scala.js and Python runners each supply its seven externals, and the
scenarios in `Bosatsu/Prog/ConcurrentTest` run unchanged on all of them.
`core_alpha` exports the package. The resource helpers in `Bosatsu/IO`
(`with_handle`, `with_file`, `with_file_follow`, `with_new_file`,
`with_dir`, `with_temp_file`, `replace_file`, `replace_file_at`,
`with_command` and `with_process`) are written on `bracket`, so canceling
a fiber inside one runs its release.

The Scala and Python interpreters offer cooperative execution only. They
run every fiber on one thread. `compute` yields and then evaluates on
that thread. A sleep is a parked timer that cancellation can withdraw.
Every other host effect still blocks the scheduler until it returns.
A scheduler fault is not yet a typed `RunResult` on any backend. The C
runner reports it as a failed run and the interpreters raise.

An echo child can wait for input before it produces output. When fibers
share this loop, a suspended reader must leave the loop free to schedule
the writer regardless of which effect starts first.

## Programming model

A **fiber** is one execution of a `Prog`. It owns a continuation and may be
parked without occupying a thread. A **compute job** evaluates a pure
function. It can use a different CPU while the loop handles IO. A fiber can
submit many jobs over its lifetime.

### Running two programs

The examples below use this package. Only the names in `export`
are public. The implementation sections show how the library can share
scheduling primitives across all backends.

```bosatsu
package Bosatsu/Prog/Concurrent

from Bosatsu/Prog import Prog, await, map, pure, recover

export (
  Outcome(), compute, cede, both_outcomes, both, race, cancel_when,
  Fiber, JoinError(), join, cancel, with_fiber, bracket, uncancelable
)
exposes Bosatsu/Prog

enum Outcome[e: +*, a: +*]:
  Canceled
  Errored(error: e)
  Succeeded(value: a)

external def compute[a](thunk: Unit -> a) -> forall e. Prog[e, a]
external cede: forall e. Prog[e, Unit]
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

On normal return the caller sees both outcomes separately. Each program
keeps its own error type, and a failure is data in its outcome. Starting
and joining a child cannot fail, so `both_outcomes` has no error of its
own: its result is `forall f. Prog[f, ...]` and it takes no combiner. A
program that cannot fail is not forced into its peer's error type.

If the parent is canceled, there is no caller to receive that pair and no
error type to report through. The scope stops and joins both children and
ends as `Canceled`. A failure met while stopping a child, such as a failed
release, is then dropped. Use `both` where it must reach the caller.
Decide between delivering the pair and unwinding in one scheduler
transition.

Use `both` when both values are required and `race` when the first
result is enough. These two report child failures as their own, so their
programs share an error type and both accept
`combine_errors: (e, e) -> e`. An IO wrapper can supply the same
combining function at every call site.

- `both` returns a pair in argument order. If either child fails first,
  ask the other to stop. Joining the left child first would hang if the
  left never completed and the right had already failed.
- `race` selects the first **published** outcome, including an error.
  The parent requests cancellation of the loser when it resumes. The loser
  can still run and even finish in between. For example, if the right child
  succeeds and then the left succeeds before the parent runs, return the
  right value.
- Wait for both children to finish cleanup. A loser error overrides a
  winning success. Combine two failures in publication order, including
  a failure during cleanup. A cleanly canceled loser adds no error.
- On parent cancellation before handoff, stop both children. Return no
  success. Propagate one failure or combine two in argument order, even
  if the right child published first. With no errors, continue canceling.

See [Implementing the pair operations](#implementing-the-pair-operations)
for the Bosatsu definitions.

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

There are two kinds of waits. Inside a scope the parent must eventually
join its own children. Outside that implementation, an arbitrary `Fiber`
might refer to the waiter itself. Keep those cases distinct in the types.

```bosatsu
external type Fiber[e: +*, a: +*]

enum JoinError:
  CyclicJoin

# Private. Only the owning scope keeps this wrapper.
struct Owned[e: +*, a: +*](fiber: Fiber[e, a])

enum First[e1: +*, e2: +*, a: +*, b: +*]:
  LeftFirst(result: Outcome[e1, a])
  RightFirst(result: Outcome[e2, b])

external def start[e, a](p: Prog[e, a]) -> forall f. Prog[f, Owned[e, a]]

external def join_either[e1, e2, a, b](
  left: Owned[e1, a], right: Owned[e2, b]
) -> forall f. Prog[f, First[e1, e2, a, b]]

def join_owned[e, a](child: Owned[e, a]) -> forall f. Prog[f, Outcome[e, a]]:
  join_either(child, child).map(first -> match first:
    case LeftFirst(out) | RightFirst(out): out
  )
```

Executing `start(p)` reserves a fresh child in the current masked
acquisition. It returns an `Owned` handle but leaves the child parked.
Only `scoped` can make the child runnable, after installing the settlement
frame and all mandatory ownership edges. A nested scope commits only its
own reservations. Either child can finish before the parent first waits.

Keep `Owned` and its constructor private to this package. Only the parent
uses this wrapper, and only in the registering scope. During acquisition
the library may reserve children and assemble the result. Waiting on a
reservation would deadlock. Pass just the `Fiber` to user callbacks after
activation. Each `start` reserves a distinct execution, even for the same
`Prog`.

`join_either` waits for the first published outcome of its two children.
It leaves both outcomes available for subsequent joins and never stops
either child. Passing the same child twice is a single wait that returns
`LeftFirst`. This also implements `join_owned`. The owned waits cannot
create cycles because registration already installed the mandatory parent
edges. Hence the error channel `forall f`. No conversion from `JoinError`
to an arbitrary application error is necessary.

### Waiting on a borrowed fiber

```bosatsu
enum WaitMode:
  Observe
  CancelAndWait

external def wait_fiber[e, a](
  fiber: Fiber[e, a], mode: WaitMode
) -> Prog[JoinError, Outcome[e, a]]

# Private. Only the scope can signal without waiting.
external def request_cancel[e, a](child: Owned[e, a]) -> forall f. Prog[f, Unit]

def join[e, a](fiber: Fiber[e, a]) -> Prog[JoinError, Outcome[e, a]]:
  wait_fiber(fiber, Observe)

def cancel[e, a](fiber: Fiber[e, a]) -> Prog[JoinError, Outcome[e, a]]:
  wait_fiber(fiber, CancelAndWait)
```

`wait_fiber` and `WaitMode` stay private. Public `join` and `cancel` share
the checked wait operation. Keep `request_cancel` private and require
`Owned`. A caller holding an arbitrary `Fiber` cannot bypass cycle
validation by sending a signal and then trying to join.

A valid join parks the waiter and returns the child's immutable outcome.
Multiple simultaneous or subsequent joins see the same outcome. Child
errors are values, independent of the waiter's error channel. Canceling a
waiter removes only its own registration.

Why give public `join` a small error type? Pure values cannot form a
cycle, and without `Var` neither could waits. A handle exists only after
its fiber's program was built, so it could flow only to code started
later: the owner's callback and the children that callback starts. Every
wait would point at an earlier fiber or at the waiter's own child. `Var`
breaks that argument, because a mutable cell lets a value reach code
built before it existed. A `Var` can carry a fiber back to itself, or two
fibers can exchange handles and try to join each other. `CyclicJoin` is
the price of having both `Var` and first-class handles.

Check for cycles before parking. Include mandatory scope-exit waits in
the graph from the moment a child is registered. Reject an edge that
would close a cycle. The attempted join fails without changing the
target's outcome. Internal joins on an owner's own children can be
infallible because the ownership edges are already present.

The check walks from the target over its unfinished children and the
fibers they have joined, looking for the caller. A finished target needs
no walk, and a target that owns no fiber and waits for none costs one
step. Joining a fiber
with a large live subtree costs time in proportion to that subtree.

Joins are the only way one fiber waits for another, so an acyclic wait
graph means no group of fibers is stuck waiting only on each other. The
check says nothing about a program that never finishes for another
reason, such as a loop that polls a `Var` or a read from a silent peer.
It also cannot see what a joined fiber is itself waiting for. A fiber
parked on a long sleep, with a `Var` beside it, already works as a
one-shot promise: `cancel` completes it and `join` waits for it. A
program can deadlock on such a promise with no cycle of joins. A lock,
semaphore or channel built on a promise has the same property, so each
needs its own model and its own answer for deadlock.

A live fiber belongs to one run. Host adapters must reject a live handle
from another run with a typed boundary error before exposing it to Bosatsu.

The internal `request_cancel` is idempotent and returns without waiting.
Public `cancel` waits and reports the actual outcome. Completion may have won the race.
For a live target, validate the wait edge, register the waiter and request
cancellation in one scheduler transition. A rejected `cancel` has no side
effects. Requesting first and joining afterwards could cancel the caller
itself before it can receive `CyclicJoin`. Once accepted, canceling the
waiter detaches it and leaves the request in effect.

When stopping a group, request cancellation of **every** child before
waiting for any one of them.

### Bound the lifetime of a child

Consider this unsafe use of the private primitive with the
[scoped file API in core_alpha 10](../files_and_directories.html).

```bosatsu
with_file(path, Read, h -> (
  Owned(child) <- start(read_all_bytes(h, 4096)).await()
  pure(child)
))
```

If a public `start` made a child runnable without a matching settlement
frame, the file could close before the first read. Attaching the child
to the parent fiber's lifetime is insufficient. The parent can continue
long after it has left `with_file`.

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

Use `with_fiber` when the caller needs to join or cancel a child directly.
Its implementation follows the same resource rules as `with_file`.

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

Use a single private primitive, `scoped`. It protects acquisition and
settlement, then applies a pure function to decide what the enclosing
program observes. Since `settle` must work for every error type, it
cannot raise an application error of its own. Carry cleanup failures
in its result `y` so the library can combine them. For example, `bracket`
turns a failed release into `Errored` and `with_fiber` uses the child's
own outcome. An error from `use` reaches the caller only through `finish`,
so `use` has an error type `e` of its own and only `acquire` and `finish`
share the scope's type `f`. `bracket` and `with_fiber` use one type for
both. `run_pair` needs the split: its acquisition and its wait cannot
fail, and the children keep their types `e1` and `e2`.

```bosatsu
external def scoped[e, f, r, x, y, a](
  acquire: Prog[f, r],
  use: r -> Prog[e, x],
  settle: r -> forall g. Prog[g, y],
  finish: (Outcome[e, x], y) -> Outcome[f, a]
) -> Prog[f, a]

def include_error[e, a, b](
  body: Outcome[e, a], other: Outcome[e, b], combine: (e, e) -> e
) -> Outcome[e, a]:
  match other:
    case Errored(second):
      match body:
        case Errored(first): Errored(combine(first, second))
        else: Errored(second)
    else: body

def include_errors[e, a, b, c](
  body: Outcome[e, c],
  first: Outcome[e, a], second: Outcome[e, b], combine: (e, e) -> e
) -> Outcome[e, c]:
  include_error(include_error(body, first, combine), second, combine)

def stopped[e, a, b, c](
  first: Outcome[e, a], second: Outcome[e, b], combine: (e, e) -> e
) -> Outcome[e, c]:
  include_errors(Canceled, first, second, combine)

def bracket[e, r, a](
  acquire: Prog[e, r],
  use: r -> Prog[e, a],
  release: r -> Prog[e, Unit],
  combine_errors: (e, e) -> e
) -> Prog[e, a]:
  def settle(resource: r) -> forall f. Prog[f, Outcome[e, Unit]]:
    recover(release(resource).map(Succeeded), err -> pure(Errored(err)))

  scoped(acquire, use, settle, (body, cleanup) ->
    include_error(body, cleanup, combine_errors)
  )

def uncancelable[e, a](prog: Prog[e, a]) -> Prog[e, a]:
  scoped(prog, pure, _ -> pure(()), (body, _) -> body)
```

`uncancelable` is an acquisition that owes no release. Its program either
does not start, because a request was already deliverable, or runs to its
end. A request that arrives meanwhile is delivered when it has finished,
and the value is then dropped. It adds no capability to the public API,
since `bracket(prog, pure, _ -> pure(()), ...)` behaves the same. No
operation restores cancellation inside a protected region.

`include_error` preserves the body result unless the other operation
failed. `stopped` uses the same rule to report child errors when no
successful result can be delivered. Only the library can call `scoped`.
Each use must preserve outstanding errors and propagate cancellation.

1. If cancellation is already deliverable, skip acquisition. Otherwise protect
   acquisition through registration of the finalizer. A failed acquisition
   owns its partial cleanup. A successful one must install exactly one
   release before unmasking, even if a cancellation request is pending.
   Commit any reserved children with this frame in one scheduler step.
   Discard uncommitted reservations on acquisition failure or a runner
   fault. No child code has run and no child outcome is owed.
2. Restore the caller's previous mask for the body. If a request is now
   deliverable, skip the body and proceed directly to release. An inner
   bracket inside an outer acquisition or release must preserve that
   protection, including across suspension.
3. Unwind scopes in nesting order. Each child scope stops and joins its
   children before the enclosing resource is released. Protect each
   release against repeated cancellation. One failing release cannot skip
   the remaining releases.
4. Run `settle` exactly once under the mask. After it returns, decide
   between delivery and cancellation and apply `finish` as one protected
   handoff. If cancellation is now deliverable, replace a successful
   body outcome with `Canceled` before calling `finish`. Preserve a body
   error. Interpret the result as success, typed failure or cancellation
   at this scope. Only the outermost fiber exit publishes to joiners.

| Body exit | Release succeeds | Release fails with `close_err` |
| --- | --- | --- |
| Success | Return the value | Raise `close_err` |
| Failure `err` | Raise `err` | Raise `combine_errors(err, close_err)` |
| Cancellation | Continue canceling | Raise `close_err` at this bracket |

The table describes the exit from one bracket. If a request arrives
during a successful release, honor it before the next unprotected step.
A pending request wins over an unpublished success. Failure takes
precedence over cancellation. Once the loop publishes the outcome,
further requests leave it unchanged. While masked, defer propagation to
owned children as well. Children start with their own unmasked state so
a `race` inside a release can still stop its loser.

The last row matters for type safety. Consider a file bracket returning
`Prog[IOError, a]` inside `map_err` to an application error. A close failure
must pass through that conversion, even during cancellation. Publishing the
raw `IOError` directly as the outer fiber's error would violate its type.

Distinguish a pending request from cancellation already being delivered.
Inside a protected acquisition or release, `recover` works as usual.
For example, a recovered acquisition must still deliver its resource
to the frame that registers the release.

Once cancellation starts unwinding, it skips ordinary `recover` frames
unless a real failure crosses one. In that case run the handler with
cancellation masked, including its internal binds and finalizers. On a
successful return, resume cancellation and skip the success continuations
outside the handler. An unhandled failure finishes the fiber as `Errored`.
Clean cancellation finishes it as `Canceled`.

### Implementing a child scope

```bosatsu
def with_fiber[e, a, b](
  child: Prog[e, a],
  use: Fiber[e, a] -> Prog[e, b],
  combine_errors: (e, e) -> e
) -> Prog[e, b]:
  def stop(owned: Owned[e, a]) -> forall f. Prog[f, Outcome[e, a]]:
    (
      _ <- request_cancel(owned).await()
      join_owned(owned)
    )

  scoped(start(child), Owned(fiber) -> use(fiber), stop, (body, out) ->
    include_error(body, out, combine_errors)
  )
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

### Implementing the pair operations

Two nested calls to `with_fiber` would stop and join one child before
signaling the other. They would also raise failures that `both_outcomes`
needs to return as data. Instead, acquire both children in a single
`scoped` region. Its `settle` function needs the complete pair. A failure
during the second reservation leaves no pair to pass to it. Discard any
reservations before unwinding outer scopes. After activation, use the
normal signal-and-join sequence even if the parent never enters `wait_for`.

In `run_pair`, `stop` decides whether the first completion ends the wait.
Returning from `wait_for` starts protected settlement. On normal handoff,
`decide` receives the first publication and both final outcomes. On
cancellation, `finish` combines the child errors in argument order.

```bosatsu
def run_pair[e1, e2, f, a, b, c](
  left: Prog[e1, a], right: Prog[e2, b],
  stop: First[e1, e2, a, b] -> Bool,
  decide: (First[e1, e2, a, b], Outcome[e1, a], Outcome[e2, b]) -> Outcome[f, c],
  interrupted: (Outcome[f, c], Outcome[e1, a], Outcome[e2, b]) -> Outcome[f, c]
) -> Prog[f, c]:
  acquire: forall err. Prog[err, (Owned[e1, a], Owned[e2, b])] = (
    l <- start(left).await()
    r <- start(right).await()
    pure((l, r))
  )

  def wait_for(
    pair: (Owned[e1, a], Owned[e2, b])
  ) -> forall err. Prog[err, First[e1, e2, a, b]]:
    (l, r) = pair
    (
      first <- join_either(l, r).await()
      if stop(first): pure(first)
      else:
        match first:
          case LeftFirst(_): join_owned(r).map(_ -> first)
          case RightFirst(_): join_owned(l).map(_ -> first)
    )

  def settle(
    pair: (Owned[e1, a], Owned[e2, b])
  ) -> forall err. Prog[err, (Outcome[e1, a], Outcome[e2, b])]:
    (l, r) = pair
    (
      _ <- request_cancel(l).await()
      _ <- request_cancel(r).await()
      lo <- join_owned(l).await()
      ro <- join_owned(r).await()
      pure((lo, ro))
    )

  def finish(
    body: Outcome[f, First[e1, e2, a, b]],
    outs: (Outcome[e1, a], Outcome[e2, b])
  ) -> Outcome[f, c]:
    (lo, ro) = outs
    match body:
      case Succeeded(first): decide(first, lo, ro)
      case Canceled: interrupted(Canceled, lo, ro)
      case Errored(err): interrupted(Errored(err), lo, ro)

  scoped(acquire, wait_for, settle, finish)
```

Signaling a finished child is harmless. The final joins read cached
outcomes for completed children. This makes the same cleanup path work
when the parent is interrupted before either child finishes, while
waiting for the second, or after both results are available.

```bosatsu
def both_outcomes[e1, e2, a, b](
  left: Prog[e1, a], right: Prog[e2, b]
) -> forall f. Prog[f, (Outcome[e1, a], Outcome[e2, b])]:
  run_pair(left, right, _ -> False,
    (_, l, r) -> Succeeded((l, r)), (body, _, _) -> body)

def both[e, a, b](
  left: Prog[e, a], right: Prog[e, b], combine_errors: (e, e) -> e
) -> Prog[e, (a, b)]:
  def stop(first):
    match first:
      case LeftFirst(Succeeded(_)) | RightFirst(Succeeded(_)): False
      else: True

  def decide(first, l, r):
    match (l, r):
      case (Succeeded(x), Succeeded(y)): Succeeded((x, y))
      else:
        match first:
          case LeftFirst(_): stopped(l, r, combine_errors)
          case RightFirst(_): stopped(r, l, combine_errors)

  run_pair(left, right, stop, decide, (body, l, r) ->
    include_errors(body, l, r, combine_errors)
  )

def race[e, a](
  left: Prog[e, a], right: Prog[e, a], combine_errors: (e, e) -> e
) -> Prog[e, a]:
  def decide(first, l, r):
    match first:
      case LeftFirst(winner): include_error(winner, r, combine_errors)
      case RightFirst(winner): include_error(winner, l, combine_errors)

  run_pair(left, right, _ -> True, decide, (body, l, r) ->
    include_errors(body, l, r, combine_errors)
  )

def cancel_when[e, a](
  prog: Prog[e, a], trigger: forall f. Prog[f, Unit]
) -> Prog[e, Option[a]]:
  def decide(first, left, _):
    match left:
      case Succeeded(value): Succeeded(Some(value))
      case Errored(err): Errored(err)
      case Canceled:
        match first:
          case RightFirst(_): Succeeded(None)
          case LeftFirst(_): Canceled

  run_pair(prog, trigger, _ -> True, decide, (body, left, _) ->
    match left:
      case Errored(err): Errored(err)
      else: body
  )
```

These policies share their scheduling and cleanup code. For
`both`, a successful first completion means keep waiting. For `race`, any
first completion ends the wait. For `both_outcomes`, wait for both on
every normal path. Only `finish` chooses between returning the results
and what an interrupted scope reports. `both` and `race` pass
`interrupted` a function that adds the children's errors. `both_outcomes`
passes one that adds nothing, which is why its error type is free.

`cancel_when` also stops at the first completion. A successful program
gives `Some(value)`. If the trigger wins and the program is canceled,
the caller gets `None`. A program error, including a failure during
cleanup, takes precedence. See the [timeout examples](cli_host_io_additions_design.html).

### Ownership across a callback

A cancellation race is also a resource ownership race. An open request
can succeed after cancellation. Keep the descriptor with the request
until ownership transfers to a scope or caller. If delivery loses, close
it exactly once. Apply the same rule to partly constructed pipes and
spawned processes. A cleanup failure follows the operation's typed error
path through the enclosing handlers.

Racing two raw opens is unsafe even if both succeed. The losing value
can be discarded after the request has delivered it to the child. The
scheduler cannot inspect an arbitrary `a` for handles or know which were
shared through a `Var`. Race two scoped uses instead. For raw operations,
track owned handles and processes from acquisition until explicit release
or reaping. At run exit, stop and reap remaining owned children and close
remaining owned handles, reporting teardown errors to the runner. Exclude
borrowed resources. This bounds leaks to the run. Only a scope gives
prompt cleanup.

#### What a run owns

Every backend keeps one registry per run and follows the same rules.

1. The run owns each handle that `open_file`, `open_file_follow`,
   `open_file_at`, `open_dir`, `open_dir_at` or `create_temp_file` returns,
   each `Pipe` end in a `SpawnResult`, and each child that `spawn` or
   `spawn_command` starts. The helpers built on these acquire through
   them, so their resources are owned too.
2. Ownership starts when the scheduler accepts the successful result of
   the host operation. It does not depend on the requesting fiber. If
   that fiber was canceled while the operation ran, nobody receives the
   value and the run still owns the resource.
3. The run does not own `stdin`, `stdout` or `stderr`. It does not own
   the child and pipes inside `run_capture`, which settles them itself.
   It tracks handles and processes only, never files or directories on
   disk.
4. A handle leaves the registry when a close is attempted on it, whether
   or not the close succeeds. A close is attempted once. A child leaves
   when the runtime has collected its exit status, through `wait`,
   `wait_timeout`, `poll` or the runtime's own reaper.
5. Teardown runs after the root fiber has its outcome and before the run
   returns. Each scope has joined its children by then, so no fiber is
   left to use a resource. The run first lets the host operations that
   are still in flight settle, because rule 2 can add a resource until
   they have. It also runs when the run ends in a runner fault.
6. Teardown first stops the children. It kills each remaining child
   without a grace period, in spawn order, then waits for its exit and
   collects it. A program that wants an orderly stop uses `with_command`.
   A child that has exited is only collected.
7. Teardown then closes each remaining handle once, newest first. A
   handle that a child borrowed through `UseHandle` is closed here like
   any other, after that child is gone.
8. A failed kill, wait or close is a runner fault. One failure does not
   skip the rest of the teardown. The backend reports the first one the
   way it reports a scheduler fault, so the run fails even if the root
   succeeded. This includes a close that cannot flush. A backend that
   buffers writes can hold bytes for the stdin of a child that teardown
   has just killed. The program wrote them and nothing received them, so
   the run fails, as the same close fails a `with_command` scope.

A raw `spawn` no longer keeps the run alive until the child exits. A
program that needs the child to finish must `wait` for it. The registry
holds each handle until its close, so a handle the program drops is no
longer closed early by a collector. A loop that opens without closing
runs out of descriptors on every backend.

`ProgOwned` models these rules for two handles and a child that can
borrow one of them.

Each backend reaches the registry differently. The C runner lists a
resource when the loop accepts the worker's result, before it offers the
result to the fiber. It stops the children from the ready callback once
the root has its outcome and closes the handles after the loop has
delivered its last native request. The interpreters run each host effect
to completion on the scheduling thread, so acceptance and the effect are
the same moment. They find the run through a thread-local, and an effect
evaluated outside any run owns nothing. On the JVM a child that borrowed
a handle is collected only when its copy tasks reach end of file, as
`wait` requires. A descendant that keeps the borrowed stream open delays
the end of the run there.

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
finalizer in addition to ordinary `bracket`. `uncancelable` is that
transition: `replace_file` runs the close and the note that it was
attempted in one block, and the rename and the note that it succeeded in
another. The release reads the note to decide what is still owed.

## Failure boundaries

`Prog[e, a]` cannot manufacture an arbitrary `e`. In particular, `Main` and
`ProgTest` quantify over the error type. Assign every failure a type at the
boundary that can handle it.

| Event | Representation and required action |
| --- | --- |
| File, timer or process request fails, including synchronous submission failure | Resume once with the operation's declared error, such as `IOError` or `RunError`. |
| A host lacks a requested IO guarantee | Reject the unsupported operation with its declared error. Earlier steps, including a callback, may already have run. Never replay a callback to try a weaker implementation. |
| Child raises `e` | Store `Errored(e)`. The owning scope must observe it. |
| Join would create a wait cycle | Return `CyclicJoin` to that waiter. Keep the other fibers runnable. |
| Compute queue is full | Suspend the submitter. Free capacity admits a waiting job. Saturation needs no error value. |
| The runtime cannot initialize, maintain or shut down its scheduler | Return a typed runner failure to the host boundary. A failed run cannot be reported as success. |

For the last row, the host runner returns `RunResult[e, a]`. A completed
run carries `Outcome[e, a]`. A failed run carries a first `RuntimeFailure`,
a list of subsequent runtime failures and `Option[Outcome[e, a]]` for
any root result already available. For example, a shutdown failure after
success retains the result and still fails the run.

Use a discriminated union for the failure cause,
including `InitializationFailed`, `WorkerFailed`, `NoProgress`,
`ProtocolViolation` and `ShutdownFailed`. Carry the operation and host
error information as fields. Render diagnostics from these values.

A failed startup must release partially initialized resources before any
user code runs. On a fatal runtime fault, record the cause once and stop
admitting ordinary work. Wake parked scopes for supervised unwind. Keep
the loop, workers and a path for cleanup submissions available until
outstanding requests and finalizers settle. If a service is unavailable,
fail its cleanup requests explicitly and continue with independent releases.

A broken worker cannot supply an `a` or an `e`. Stop dependent work and
unwind the affected fiber as on cancellation. A fault notification alone
cannot complete a join. First establish that the worker has stopped using
its inputs, then settle the fiber's finalizers. Publish the actual unwind
outcome (`Canceled` or `Errored`) and retain the runner fault separately.
For example, if one branch of `both_outcomes` failed and the other lost
its worker, the parent must unwind too. Its protected joins collect both
outcomes and `finish` propagates the known branch error through the typed
handlers. Even successful recovery cannot clear the runner fault.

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
                 IO pool        bounded CPU pool
                      │             │
                 callbacks      worker channels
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
  Every runner counts the same steps. `flat_map` and `recover` keep the
  program as written and the loop pushes one frame per bind, so a turn
  ends at the same point on each backend. A chain nested on the left
  then costs heap, not host stack.
- Fibers leave the ready queue in the order they entered it, and the
  waiters of one fiber resume in the order they parked. The scenarios
  rely on both. A timer gives no such order: where a fiber that slept,
  even for zero time, lands among the ready fibers is unspecified.
- A completion records its result, makes the waiter ready at most once and
  returns to libuv. Never recursively run the interpreter or `uv_run` from
  a callback. Handle an immediate submission failure even when there will
  be no callback.
- Register a joiner or read the cached outcome in one loop transition.
  Publish the terminal outcome once and detach the waiter list. Enqueue
  live waiters in bounded batches. A canceled registration must be
  skipped even after detachment. Use stack-safe traversal for wait-cycle
  checks and include this work in the scheduling budget. If validation
  spans turns, revalidate any changed dependencies before committing the
  edge. Two concurrent checks must never admit a cycle.
- At shutdown, stop ordinary admission, settle children and worker jobs, drain
  callbacks and close handles before releasing the loop or its roots.
  A wakeup handle must keep the loop live while workers are outstanding
  without preventing an idle, completed program from exiting.

Keep `Var.update` atomic on every backend. Its pure callback can be
retried. A successful update commits once and returns the projection of
that same update.

### Implementing `join_either`

The scheduler records completion order. Bosatsu decides whether to stop
the sibling. Use the same protocol on every backend, including hosts that
can finish two fibers on different threads.

1. Give each published terminal outcome a unique, increasing sequence
   number within the run. Assign it after finalization, in the transition
   that makes the outcome visible. Use a counter that cannot wrap.
2. Inspect both outcomes and register the wait in one scheduler transition.
   If one is ready, return it. If both are ready, return the earlier
   publication. For identical targets use the single-join path and tag
   the result `LeftFirst`.
3. Otherwise link one wait record to both targets. Publishing either
   makes the waiter eligible once. Claim the record once and unlink both
   registrations. When wakeups are processed in batches, compare cached
   publication numbers again. A later publication's shorter waiter list
   must never let it win.
4. If the waiter is canceled, retire its registration on both targets
   and invalidate any queued wakeup. A late callback must not resume
   a subsequent wait. The owning scope handles child cancellation.

The scheduler needs no polling or helper fibers. Publication wakes the
parent, which can then stop the sibling or keep waiting for both results.

### Keep computation separate from filesystem work

[Libuv's thread pool](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/threadpool.rst)
is shared across loops and services filesystem and name resolution
requests. Filling it with CPU jobs can delay even the file close needed
to finish another scope. Do not implement `compute` with `uv_queue_work`.

There is a second constraint. In the pinned libuv 1.52.1,
[pool startup](https://github.com/libuv/libuv/blob/v1.52.1/src/threadpool.c#L209-L226)
can abort on thread creation failure, including a thread quota. The
[Unix wakeup path](https://github.com/libuv/libuv/blob/v1.52.1/src/unix/async.c#L200-L240)
also has fatal branches. Checking a public return code cannot catch an
abort inside the call. Audit reachable failure paths in both vendored and
system builds before using them. A non-OOM abort blocks release.

For the pinned build, use a separate bounded IO pool with fallible
startup. Run synchronous `uv_fs_*` calls or native equivalents there.
This keeps the libuv loop responsive and avoids implicit pool startup.
Use libuv's async filesystem path only when the dependency can report
these failures safely. Audit indirect pool users too.

Use a bounded compute pool shared by fibers, with long-lived workers.
For both pools use checked thread creation and synchronization. On POSIX,
check the native thread attributes and creation calls directly because
[libuv's thread wrapper](https://github.com/libuv/libuv/blob/v1.52.1/src/unix/thread.c#L157-L172)
can abort on attribute errors. Size the compute pool for the CPU budget.
Never create a thread per fiber. A full pool parks the fiber without
blocking the loop or requiring an available CPU worker to process its
completion.

The runtime builds both pools from the protocol it already checks for
the root's IO worker. Each worker has one slot for the job it was
posted, a watchdog timer, and a mutex and condition variable that guard
a count of the commands it has not taken. The loop posts a job by
raising that count and signaling the condition, both under the mutex. An
idle worker sleeps in `pthread_cond_wait`. The count decides what a
worker does, never the return from the wait: POSIX lets a wait return
without a signal and does not remember a signal sent while no thread
waits. Darwin can also return `EINVAL` from a wait under load after
taking the mutex again ([libuv issue
4165](https://github.com/libuv/libuv/issues/4165)), so the worker treats
an error as a return without a signal, pauses briefly without the mutex,
and gives up only if the error persists. Use the native calls and check
them: libuv's mutex and condition wrappers abort on failure.

The loop sleeps in the kernel's poll, which a condition variable cannot
interrupt. So each pool owns one socket pair. A worker that has
published a result sends one byte on it, holding its slot number, and
the loop's poll callback then checks the slots that were named. The
workers of a pool send under one mutex: Darwin refuses a non-blocking
send while another thread is sending on the same socket, and a byte lost
that way would leave its result to the watchdog. A worker holds no
descriptor of its own, so a pool costs two descriptors however many
workers it starts. Jobs beyond the pool wait in a FIFO that only the
loop reads and writes. The loop posts a job to the first free worker,
starts the next worker when every started one is busy, and admits
waiting jobs in order whenever it claims a published slot. At the end of
a run the loop sets each worker's stop flag under its mutex, signals it
and joins it. It destroys a worker's mutex and condition once that
worker has returned, and closes the socket pair and destroys its send
mutex only after every worker has. `ProgPool` checks this arrangement,
including a worker that fails to start or is lost.

The IO pool has one worker. The compute pool may start one worker for
each CPU available to the process, as libuv reports it. The environment
variable `BOSATSU_WORKER_THREADS` replaces the default when it is a
positive decimal integer and is ignored otherwise. Either count is
limited to 256, which bounds the threads and the stack address space a
run can reserve and lets one byte name any slot. The run reads the
variable once, when it starts. A pool allocates its slots and opens its
socket pair when it is first asked for a worker. It closes the pair when
the run ends and frees the slots after the loop has closed. The
collector scans the slots, since a slot's request keeps a running job
reachable. The other runners have no compute
workers and ignore the variable.

A compute worker evaluates only `thunk(())`. It never runs a `Prog` continuation,
mutates a handle or submits more work and waits on the same pool. Capturing
a `Var` or returning a `Prog` does not execute effects. Audit shared lazy
values, generated static initialization, pure externals and interpreter
state before allowing parallel calls. A pure type alone cannot establish
that a host implementation is thread-safe.

A pool with a shared completion queue must publish to it under
synchronization. Here each worker publishes an atomic flag on its own job
instead. Either way a wakeup only
means work is available. [Wakeups can coalesce](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/async.rst).
Use a checked notification path, such as a nonblocking pipe watched by
the loop on POSIX. A full pipe already has a notification pending. Keep
an independent timer until all producers stop and the supervisor has
drained both results and notification failures. A worker can fail to
signal **after** a previous wakeup drained its result. Check for faults
even when the queue is empty. If a budget leaves results queued, schedule
another turn. Close the channel once producers have stopped and deliveries
have settled. Use `uv_async_send` only where its failure paths meet the same
rule.

`compute` promises a deferred pure result. Allow a smaller worker count if
some threads cannot start. On C, establish a functioning pool before
accepting a run that requires offloading. If no worker can safely run,
return a typed initialization failure. The current runner starts workers
on first use. A `compute` that finds no usable worker fails the run
without evaluating the thunk. Silently evaluating a heavy thunk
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
   libuv-owned memory alone is insufficient. Ordinary IO workers
   should use stable native buffers without traversing the Bosatsu heap.
4. Canceling queued work can remove it before execution. A running pure
   thunk finishes safely. Discard its value if cancellation won, then
   acknowledge completion. Never kill a thread or reclaim its captured
   values early. Shutdown joins the workers.
5. A finite worker stack must be safe for every admitted thunk. Deep
   recursion needs stack-safe lowering or a checked limit that reports a
   typed runner failure before exhausting the stack. Increasing the stack
   size alone cannot establish this invariant.

### IO scheduling and cancellation

[Libuv cancellation](https://github.com/libuv/libuv/blob/v1.52.1/docs/src/request.rst#L64-L76)
can fail once a request starts. A successfully canceled request still
receives a callback. Keep the request alive until its last callback. Resolve
the race on the loop using a unique registration for each wait. Treat
confirmation of the requested cancellation as cancellation. Preserve an
actual operation failure even if a stop was requested.

| Operation | Action on cancellation |
| --- | --- |
| Sleep | Stop and close the timer. Account for its close callback. |
| Join or process wait | Detach just this waiter and its deadline. Leave the target running. |
| File request | Attempt cancellation where supported. Settle the actual result, including any returned resource. |
| Stream read | Remove the read waiter. Stop reading when there is no demand. Preserve buffered bytes for the next reader. |
| Stream write | Withdraw pending demand. Account for bytes already accepted. Never replay the write. |
| Rename | Settle the in-flight operation and record whether it committed. Never replay it. |
| Finalizer or close | Finish once. Keep its error even if cancellation is requested again. |

Dispatch regular files and descriptor-relative operations to the IO pool.
Retain every referenced handle until the operation settles. Use readiness
and bounded buffers for pipes and terminals. A blocked pipe must never
occupy the loop or monopolize a worker pool needed to unblock it.

Consider a managed process that never reads stdin. A sibling fails while
the writer is blocked on a full pipe. If the scope must join the writer
before it can stop the process, waiting for the write to drain deadlocks.
Libuv 1.52.1 cannot cancel a queued `uv_write_t`. Use nonblocking writes
and cancellable readiness waits on POSIX. Leave the unsent suffix with
the request until accepted or canceled. On every backend the writer must
be able to stop without waiting for the peer to read. Stop the direct
child before closing pipes that might flush during managed cleanup.

Serialize operations that share a file position or decoder. Byte and UTF-8
reads share one cursor, including any incomplete scalar. Preserve write
order across text and bytes. Allow independent read and write progress on
full-duplex streams. Cancellation of one waiter must never close a handle
borrowed by another.

Move each shared handle from open to closing **before** submitting close.
Reject new operations with `BadFileDescriptor`. Withdraw outstanding
readiness waits that have no native IO in flight. Marking the handle
closing wins against any still-pending readiness wait. From that point
even a queued notification or cancellation must leave the waiter for
withdrawal with `BadFileDescriptor`. Waiting for bytes from a silent
peer here can prevent close forever. Retire the wait registration before
descriptor reuse. A delayed readiness event must match both the original
handle and its current wait token to deliver a result.

Settle operations already submitted to the OS before releasing their
buffers. Issue at most one native close. Coalesce concurrent close callers.
Do not retry a failed close against a potentially reused descriptor. A
callback must refer to the original handle and request, even if the OS has
already reused its descriptor number. Convert broken pipes and file-size
limit failures to typed errors without changing an executed child's signal
behavior.

### Processes

Preserve the [existing process lifecycle](minimal_prog_io_tools_design.html#spawned-process-lifecycle)
for direct children, status and borrowed handles.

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
  with a checked direction. Reserve it before launch and release it after
  completion or failed launch. Reject conflicting operations through an
  alias, including close, with `WouldBlock`. Waiting for the child here
  could prevent the caller from stopping that same child.
  Managed capture owns its internal pipes and must drain stdout and stderr
  concurrently, even while supplying input. Canceling `run_capture` also
  stops and reaps its owned child and closes its internal pipes.

#### Preserve failures in process scopes

Through core_alpha 9, `with_command` and `with_process` discarded cleanup
errors if `use` failed. Their `on_error` callback could return a
successful value and had no way to combine an arbitrary body error `e`
with the cleanup `IOError`. A failed writer and a failed close must both
reach the caller.

core_alpha 10 replaces `on_error` with a pure error mapping and
`combine_errors: (e, e) -> e`. The mapping is `CommandScopeError -> e`
for `with_command` and `IOError -> e` for `with_process`. `use` stays
`SpawnResult -> Prog[e, a]` and the result `Prog[e, a]`, so both helpers
are a `bracket`. Callers that want to recover a value use `recover`
outside the scope.

The mapping is pure for a reason beyond its type. Both failures are
raised inside the bracket's protected acquire and release, so a cleanup
failure becomes the scope's error even when `use` was canceled. A handler
that returns a `Prog[e, a]` fits neither slot, whose results are a
`SpawnResult` and `Unit`. It could only run after the bracket:

- Unprotected there, a request that arrives before the handler raises
  ends the program as `Canceled`, and the cleanup failure is never
  reported.
- Protected there, the caller's handler cannot be canceled, and its value
  is still dropped whenever `use` failed or was canceled.

The helpers map launch and cleanup failures at their respective
boundaries. They aggregate multiple cleanup failures in execution order
with `MultipleErrors` before mapping, and combine a body error first,
then the mapped cleanup error. A clean cancellation followed by a cleanup
failure raises the mapped failure. `CleanupFailed` means cleanup failed
after launch, even if `use` never ran to completion. Never retry the
command on that basis.

Capture has a separate error channel. Extend `RunError` with
`CaptureCleanupFailed(prior: Option[FailureReason], captured: Partial, error: IOError)`
so the original timeout, output limit or communication failure and partial
output survive a cleanup failure. Use `None` when only cleanup failed.
Combine failures during partial launch in the existing `StartFailed` payload.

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

## What the TLA+ models check

The [executable models and reproduction instructions](https://github.com/johnynek/bosatsu/tree/main/docs/design/prog-concurrency)
check ten bounded protocols. TLC explored all reachable
states at the stated bounds with deadlock detection enabled. A terminal
state may stutter. A nonterminal state must have a way forward, and a
fair execution must eventually discharge its obligations.

| Model | Distinct states | Checked obligations |
| --- | ---: | --- |
| `ProgPair` | 24,846 | No child runs before the pair is armed. The earliest publication wins. Old wakeups cannot resume later joins. Both children settle before outer release. |
| `ProgScope` | 155 | A failed acquisition owes no release. A successful scope settles once, respects the inherited mask and preserves body and cleanup failures in order. |
| `ProgJoins` | 28,142 | Five fibers can attempt arbitrary waits. Ownership and join edges stay acyclic. Rejection leaves signals and wait registrations unchanged. |
| `ProgCleanup` | 4,808 | Two cancellation requests can interrupt nested acquisition and cleanup. Enter each owed release once, in order, even on failure. Successful rename disarms unlink. |
| `ProgHandle` | 120 | Two aliases can close a stream with a pending read. Close happens once. Old notifications cannot satisfy a new read after descriptor reuse. |
| `ProgLoop` | 923 | Two worker completions reach their waiters on an idle or busy loop. The supervisor observes failed notifications even after draining the queue. |
| `ProgRoot` | 206 | A single root resumes its own continuation once, after the starter returns. Delayed or lost notifications cannot strand a wait. Shutdown releases request roots and keeps the channel alive until the worker settles. |
| `ProgNativeWait` | 448 | Withdrawal after partial write progress prevents another transfer. Process waiters settle independently and see child exit after borrows return. |
| `ProgOwned` | 3,072 | A run owns two handles and a child from the moment their results are accepted, even when no fiber receives them. Each handle gets one close attempt. Teardown waits for operations in flight, collects every child before it closes a handle, closes newest first, continues past a failed close and then fails the run. |
| `ProgPool` | 40,295 | Three jobs share at most two workers. An accepted job runs at most once and resumes its fiber exactly once. Waiting jobs are admitted in order. A withdrawn job never runs. A lost IO worker cannot strand the queue. A compute job that gets no worker fails the run. The pool keeps serving the releases of that run, and a waiting job fails only when every worker is lost. No worker sleeps through a command or the order to exit, and shutdown joins every worker before it closes the socket they report on. |

With `--bosatsu`, the checker type-checks the library blocks above against
`Bosatsu/Prog` and requires the shipped package to hold the same
declarations. It then runs their definitions with scripted primitives
against 147 distinct pair observations and 40 single-scope observations
from TLC. It compares the ordered calls that completed and the returned
outcome, including error order. For instance, changing only `settle` to
signal the left child twice fails replay even if TLC still passes.

This checks the library's policy given those primitive results. It leaves
implementation tests for the interpreter's masks, recovery across error
types, fatal faults after activation, native callbacks and the scheduler.
The separate graphs do not exercise every interaction between protocols.

**Safety** applies even if the scheduler stops making progress. For
example, an acquired resource cannot be released twice. **Liveness**
requires progress. A successful acquisition must eventually enter its
release, which can itself return a typed error. The models check both
entry and settlement. They do not assume that cleanup succeeds.

For the libuv implementation, keep the loop live while requests are
outstanding, bound work per turn and service each ready fiber, completion
queue and fallback timer fairly. Every accepted job, protected acquisition
and finalizer must eventually return or report a failure. A cancellable
readiness wait must be detachable without peer cooperation. Test these
assumptions on each backend. The loop model specifically checks that a
busy fiber cannot starve an already posted completion under weak fairness.

These are bounded checks of protocols. Arbitrary programs can still wait
forever. For example, `both_outcomes` on a read from a silent peer needs
data, EOF, failure or cancellation. A loop polling a `Var` can also depend
on another loop without either calling `join`. No join graph can detect
all such dependencies. The scheduler must preserve other fibers' progress
and must never mistake a long wait for proof of deadlock.

### Preventing mistakes at the API boundary

- Prefer `both`, `race` or `both_outcomes`. Their callers get no child
  handles to leak, forget to join or cancel in the wrong order.
- Use `with_fiber` for individual control. A `Var` can carry a borrowed
  fiber to another caller, so even a well-typed `join` or `cancel` must
  check for cycles. A completed child still has one immutable outcome.
- Keep resource ownership outside the scopes that borrow it. Prefer IO
  helpers that supply `MultipleErrors`. A user-supplied combiner can
  intentionally discard a failure. The library must pass it both errors
  exactly once in the documented order.

## Rollout and acceptance tests

Land these PRs in order. Keep existing APIs until the process migration
in PR 6. Update its callers, tests and process guide together. Give
incompatible C entry points new names so stale runtimes fail at link time.
Run the C tests on Linux and macOS with the pinned dependencies. Exercise
both vendored and system builds with thread support. Reuse the JVM, Node
and Python program tests for semantic parity. A platform can report a
missing capability only where the API provides a typed way to do so.

PRs 1 and 2 have landed. The schedulers, `compute`, `cede`, the fiber
operations and `scoped` of PRs 3 to 6 are implemented on every backend,
with the library defined once in Bosatsu. The tests that exist are the
scenarios of `Bosatsu/Prog/ConcurrentTest`, run on every backend, the C
runner tests of worker startup, runner faults, withdrawn waits and
withdrawn compute jobs, two JVM tests of discarded reservations, the
models and the replay. The resource helpers have cancellation tests in
`Bosatsu/IO/File` and `ProcessCaptureTest`, run on every backend. Each
runner has tests of what a run owns: `test_run_teardown` in the C runtime
tests, `ProgFibersTest`, `ProgOwnedResourcesTest` and
`ProgOwnedResourcesNodeTest` for the interpreters, and `RunOwnershipTest`
in `test_python.sh`. The other
acceptance tests listed under each PR below are still to be written.
These parts remain:

- From PR 3: tests that saturate a one-worker pool while filesystem and
  timer requests complete, force collection during each compute phase,
  fail thread creation partway through a pool, lose or coalesce wakeups,
  lose a worker after it has accepted a job, run deep thunks on small
  stacks and shut down with jobs pending. No
  test has two fibers contend for the single IO worker.
- From PR 4: tests that fail a reservation or the commit step. The
  library's own acquisitions cannot fail after a `start`, so no scenario
  reaches the path that discards reserved children.
- From PR 5: asynchronous host IO on the JVM, Node and Python runners,
  and the typed `RunResult` boundary on every backend.
- From PR 6: `run_capture` keeps its native implementation. It has no
  `CaptureCleanupFailed` yet and a capture in flight is not canceled.
  The helper tests cancel inside `with_file`, `with_temp_file`,
  `replace_file` and `with_command`. They do not yet inject a worker
  fault while a release needs IO or cancel a full pipe writer.
- From run ownership: a failed kill at teardown has no test on the C
  runner. A C IO worker lost after its open or spawn succeeded delivers
  no result, so the run never owns that resource. A halted C run with a
  queued `run_capture` launch may not return, as a queued `spawn` did not
  before its watcher was unreferenced.
- The policy test over all 108 combinations and the failure injection
  at the host boundary described after the list.
- A supervised unwind after a host fault on the JVM, Node and Python
  runners. Only the C runner has one. The others leave `run` with the
  exception, and the `bracket` releases still owed do not run. The run
  still kills the children and closes the handles it owns.
- A cancel hook for `run_capture` on the C runner.
- Costs that count as one step but grow with the program: the wait-cycle
  check walks the wait graph, retiring a wait walks the target's
  waiters, and the JVM and Python runners remove a finished child from
  its owner's list by search. Give the cycle check a fast path for
  targets that are not ancestors, and charge the rest to the budget.
- A compute job posted to a worker whose channel has just broken fails
  instead of moving to another worker.

1. **Resumable C runner and off-loop IO.** Give the root fiber its own
   current program, continuation stack and suspension. Resume it on a
   bounded libuv scheduler turn after a completion, including an inline
   completion. Move blocking file, directory, handle and process launch
   operations to a checked IO worker. With only the root fiber, one worker and one
   outstanding request suffice. Existing native IO functions may marshal
   their arguments and results on that GC-registered worker while the root
   is suspended. Keep sleep, process waits and capture readiness on
   libuv. Launch on the worker with an exec error pipe on Linux and POSIX spawn
   on macOS. The loop observes exit with nonblocking
   `waitpid`, so even the exec handshake happens off the scheduler.
   Check deep unwinding, timer progress during pure turns and blocked IO,
   worker startup failure, and exactly one continuation per request.
2. **Stream readiness and process waits.** Move pipe and terminal IO to
   cancellable readiness waits before admitting multiple fibers. Keep
   potentially blocking file operations on the IO worker. Split IO
   marshalling from native jobs where shared ownership requires it. Add
   run-owned handle state, alias serialization and multiple process
   waiters. Test an echo child with either fiber scheduled first,
   independent deadlines, mixed byte and text access, cancellation of
   blocked IO, descriptor reuse after close, and process handle borrowing.
3. **Internal compute and yielding.** Implement `compute` and `cede`.
   Saturate a one-worker CPU pool while filesystem and timer requests
   complete. Force GC during submission, execution, cancellation and
   delivery. Fail thread creation partway through each pool. Test lost
   and coalesced wakeups, deep thunks on small stacks and shutdown with
   jobs pending.
4. **Internal fibers.** Expand the ready slot into the bounded FIFO
   queue. Implement `start`, `wait_fiber`, `join_either` and
   `request_cancel`, including the reservation and activation protocol of
   `scoped`. Fail each reservation and the commit step. Assert zero child
   executions, no live registrations and normal outer cleanup. Test
   simultaneous and repeated joins, a wait cycle through a `Var` and an
   escaped reference to a completed child. Test both publication orders,
   identical targets, completion before registration and delayed waiter
   processing in reverse order. Cancel a wait and then test a fresh
   registration with late notifications from the old wait.
5. **Secondary backend prerequisites.** Bring the JVM, Node and Python
   runners up to the same private effect, cancellation and ownership
   contract. Keep the browser unsupported cases typed. Exercise the same
   join and publication scenarios on each scheduler.
6. **Resource safety.** Implement `scoped`, protected ownership transfer
   and cancellation internally. Define `bracket`, `with_fiber` and the
   pair operations once in Bosatsu. Migrate `with_handle`, `with_file`,
   `with_new_file`, `with_dir`, `with_temp_file`, `replace_file`,
   `replace_file_at`, `with_command`, `with_process` and `run_capture`.
   Inject cancellation after acquire, inside nested releases and on both
   sides of rename. Check cleanup counts, `map_err` during unwind and
   error order for simultaneous body and cleanup failures. Force a worker
   fault while a release needs IO. Cancel a full pipe writer with a
   nonreading child. Check capture timeout plus failed cleanup. Assert
   child reaping and zero leaked handles at run exit, including when a
   raw open loses a race.
7. **Public concurrency.** Only after PR 6, expose `bracket`, `compute`,
   `cede`, `both_outcomes`, `with_fiber`, `join`, `cancel`, `both` and `race`.
   Reject `cancel` on the caller's own fiber with `CyclicJoin` and verify
   no request took effect. Reject imports of `start`, `Owned`, `join_either`,
   `request_cancel`, `wait_fiber` and `scoped` from an application package.
   Cancel before start, during a join, during running compute, during
   cleanup and after completion. Publish the right outcome first and the
   left second before the parent resumes. Check the winner, loser cleanup
   and error order. Also fail the right child while the left is parked
   indefinitely. `both` must signal the left, while `both_outcomes` must
   wait until the test releases it. Cancel the parent between publication
   and handoff and verify that both failures survive exactly once in
   `both` and `race`, and that `both_outcomes` ends as `Canceled`.
   Never use elapsed time alone to establish order.

Compile the library definitions against each backend. Verify that generated
code needs no host entry point for `join`, `cancel`, `with_fiber`, `bracket`,
`run_pair`, `both_outcomes`, `both` or `race`. Exercise the pure policies
with all 108 combinations of three operations, two publication orders,
three outcomes per child and two parent states (normal or canceled).
Check both the stop decision and the final result. These synthetic inputs
include combinations unreachable in the bounded pair model. Also run
the TLC replay against this guide and repeat the scenarios with each
backend's real scheduler.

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
