---
github.base_url=
---

# `Bosatsu/Prog/Concurrent`

source code:
- [`test_workspace/Bosatsu/Prog/Concurrent.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Prog/Concurrent.bosatsu)

public dependencies: [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Fiber`](#type-fiber), [`JoinError`](#type-joinerror), [`Outcome`](#type-outcome)
- Values: [`both`](#value-both), [`both_outcomes`](#value-both-outcomes),
[`bracket`](#value-bracket), [`cancel`](#value-cancel), [`cancel_when`](#value-cancel-when),
[`cede`](#value-cede), [`compute`](#value-compute), [`join`](#value-join), [`race`](#value-race),
[`uncancelable`](#value-uncancelable), [`with_fiber`](#value-with-fiber)

## Types

<a id="type-fiber"></a>

### `Fiber[e, a]`

One running or finished execution of a program that can fail with `e` or
succeed with `a`. `with_fiber` starts one. Pass it to `join` to wait for
it or to `cancel` to stop it. A handle can outlive the execution it names.

```bosatsu
type Fiber[e: +*, a: +*]
```

<a id="type-joinerror"></a>

### `JoinError`

Why `join` or `cancel` refused to wait.

- `CyclicJoin`: the wait would leave a fiber waiting, directly or through
  other waits, for itself, so it could never end.

A refused wait changes nothing, and a refused `cancel` sends no request.

Pure values cannot form a cycle, and without `Var` neither could waits. A
fiber's handle exists only after that fiber's program was built, so it
could reach only code started later, never the fiber itself or the scopes
around it. `Var` breaks that. A parent can store a child's handle in a
`Var` the child reads, and the child can then wait for itself. Two fibers
can exchange handles the same way and wait for each other. So the runtime
checks each wait before parking the caller.

With the check, no group of fibers can be stuck waiting only on each
other, because joins are the only way one fiber waits for another. A
program can still fail to finish for other reasons: a loop that polls a
`Var` forever, a read from a peer that never writes, or a fiber parked
until another fiber cancels it, when that fiber never does.

A wait is cyclic when the target already waits for the caller:

- the target is the caller, as when a fiber cancels itself,
- the target is a scope the caller runs inside, since a scope waits for
  its children before it finishes,
- or the target waits for the caller through a chain of joins and scopes.

```bosatsu
type JoinError
```

#### Constructors

- `CyclicJoin`

<a id="type-outcome"></a>

### `Outcome[e, a]`

How one execution of a Prog ended.

- `Canceled`: it was asked to stop and did, so it has no value.
- `Errored(error)`: it failed with this typed error.
- `Succeeded(value)`: it finished with this value.

Cancellation is a third way for a program to end, beside a value and a
typed error. It is a request to stop at the next safe point. `cancel`
sends one, `race` and `both` send one to the program they no longer need,
and every scope sends one to its unfinished children as it exits.

Since `recover` cannot see cancellation, an acquire, `recover`, release
sequence written by hand leaks its resource when a request arrives between
the acquire and the release. Use `bracket` for anything that must be
released.

These rules hold on every backend:

- A canceled program takes no further steps of its own. Cancellation is
  not an error of type `e`, so no `recover` handler sees it. A handler
  still runs for an error that a release raises on the way out.
- The releases registered with `bracket`, and the scopes of `with_fiber`,
  `both` and `race`, do run, innermost first. Then the program ends as
  `Canceled`.
- A request is acted on between steps: before an effect starts, when a
  waiting program resumes and at `cede`. A pure function is never
  interrupted, so a long one should be split with `cede`. There is no
  bound on how long a request takes.
- Failure takes precedence. A program that fails while it is stopping ends
  as `Errored`, and a finished program keeps the outcome it has.

```bosatsu
type Outcome[e: +*, a: +*]
```

#### Constructors <!-- type-outcome -->

- `Canceled`
- `Errored(error: e)`
- `Succeeded(value: a)`

## Values

<a id="value-both"></a>

### `both`

Runs two programs at the same time and succeeds with both values.

- `left`, `right`: the programs to run. The result is the pair of their
  values, in this order.
- `combine_errors`: makes one error of two when both programs fail.

The first failure cancels the other program, and `both` returns after that
program has stopped and released.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Tuple2`](../Predef.html#type-tuple2)

```bosatsu
def both[a,
    b,
    c
](left: Bosatsu/Prog::Prog[a, b], right: Bosatsu/Prog::Prog[a, c], combine_errors: (a, a) -> a) -> Bosatsu/Prog::Prog[a, (b, c)]
```

<a id="value-both-outcomes"></a>

### `both_outcomes`

Runs `left` and `right` at the same time and waits for both, even when one
fails. Succeeds with the pair of the outcome of `left` and the outcome of
`right`. Each program keeps its own error type, and a failure of either
one is data in its outcome. `both_outcomes` itself cannot fail, so it
needs no way to combine errors.

If `both_outcomes` is canceled it stops both programs, waits for them and
ends as `Canceled`. Nobody receives the pair then, so a failure of either
program, including a failed release, is not reported. Use `both` where
such a failure must reach the caller.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Outcome`](#type-outcome), [`Tuple2`](../Predef.html#type-tuple2)

```bosatsu
def both_outcomes[a,
    b,
    c,
    d
](left: Bosatsu/Prog::Prog[a, b], right: Bosatsu/Prog::Prog[c, d]) -> forall e: *. Bosatsu/Prog::Prog[e, (Outcome[a, b], Outcome[c, d])]
```

<a id="value-bracket"></a>

### `bracket`

Runs a program with an acquired resource and releases it exactly once,
whether the program succeeds, fails or is canceled. Once programs can be
canceled this is the only way to guarantee a release.

- `acquire`: makes the resource. If it fails, nothing else runs and its
  error is the result.
- `use`: takes the resource and returns the program that needs it. Its
  value is the result.
- `release`: takes the resource and returns the program that frees it.
- `combine_errors`: if `use` fails with `first` and `release` with
  `second`, the error is `combine_errors(first, second)`.

Keep `acquire` short, since a protected acquire that waits cannot be
canceled. Keep the resource inside `use`: a copy that escapes through the
result or a `Var` is released by the time anyone reads it.

```bosatsu
def with_reader[a](
  path: Path, use: Handle -> Prog[IOError, a]
) -> Prog[IOError, a]:
  bracket(open_file(path, Read), use, close, (first, second) ->
    MultipleErrors("closing handle", first, second)
  )
```

The sequence below is not a substitute. A request that arrives during
`use` ends the program without running the handler or the last close:

```bosatsu
h <- open_file(path, Read).await()
result <- recover(use(h), err -> close(h).await(_ -> raise_error(err))).await()
_ <- close(h).await()
```

What `bracket` guarantees:

- `acquire` and `release` are protected. A request that arrives during
  either one waits until it has finished, so a resource is never held
  without its release registered and a release is never cut short.
- A request already pending skips `acquire`, and nothing is owed. One that
  arrives during `acquire` skips `use` and goes straight to `release`.
- `use` is not protected, so it can be canceled at its safe points.
- Nested brackets release innermost first. A failing release does not skip
  the ones outside it.
- A failure of `release` alone is raised as it is, also when `use` was
  canceled.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def bracket[a, b, c](
    acquire: Bosatsu/Prog::Prog[a, b],
    use: b -> Bosatsu/Prog::Prog[a, c],
    release: b -> Bosatsu/Prog::Prog[a, ()],
    combine_errors: (a, a) -> a
) -> Bosatsu/Prog::Prog[a, c]
```

<a id="value-cancel"></a>

### `cancel`

Returns a program that asks `fiber` to stop, waits for it to end and
succeeds with its actual outcome. The outcome is published only after the
brackets and scopes of the fiber have released. Completion may have won
the race, so the outcome need not be `Canceled`.

A cancel that fails with `CyclicJoin`, such as one aimed at the caller's
own fiber, sends no request.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Fiber`](#type-fiber), [`JoinError`](#type-joinerror), [`Outcome`](#type-outcome)

```bosatsu
def cancel[a, b](fiber: Fiber[a, b]) -> Bosatsu/Prog::Prog[JoinError, Outcome[a, b]]
```

<a id="value-cancel-when"></a>

### `cancel_when`

Runs `prog` until it finishes or `trigger` does. Succeeds with
`Some(value)` if `prog` finishes, even if it finishes while being stopped.
Succeeds with `None` if `trigger` finishes first and `prog` is canceled.
When `prog` finishes first, `trigger` is stopped.

Both programs have stopped and released before `cancel_when` returns. An
error from `prog`, including a release failure during cancellation, takes
precedence. The trigger cannot fail.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`Unit`](../Predef.html#type-unit)

```bosatsu
def cancel_when[a,
    b
](prog: Bosatsu/Prog::Prog[a, b], trigger: forall a: *. Bosatsu/Prog::Prog[a, ()]) -> Bosatsu/Prog::Prog[a, Option[b]]
```

<a id="value-cede"></a>

### `cede`

A program that goes to the back of the ready queue so other fibers and IO
can run, and then succeeds with `()`. A pending cancellation request is
acted on here.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
cede: forall e: *. Bosatsu/Prog::Prog[e, ()]
```

<a id="value-compute"></a>

### `compute`

Returns a program that calls `thunk` when it runs and succeeds with the
result. Use it for a long pure computation. The calling fiber waits for
the value while other fibers can run.

Where the backend has compute workers the thunk runs on one of them. The C
runner starts up to one worker for each available CPU, or the number in
the environment variable `BOSATSU_WORKER_THREADS` when that is a positive
integer. The other runners evaluate the thunk on the fiber's own thread.

A running thunk is never interrupted. A caller canceled meanwhile waits
for the thunk to return, discards the value and then stops. A thunk still
waiting for a worker when the request arrives never runs.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def compute[a](thunk: () -> a) -> forall e: *. Bosatsu/Prog::Prog[e, a]
```

<a id="value-join"></a>

### `join`

Returns a program that waits for `fiber` to end and succeeds with its
outcome. An error in the fiber is data in the outcome and does not fail
the caller. The outcome never changes, so joining a finished fiber again
gives the same one at once.

A wait that would close a cycle fails with `CyclicJoin` and changes
nothing.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Fiber`](#type-fiber), [`JoinError`](#type-joinerror), [`Outcome`](#type-outcome)

```bosatsu
def join[a, b](fiber: Fiber[a, b]) -> Bosatsu/Prog::Prog[JoinError, Outcome[a, b]]
```

<a id="value-race"></a>

### `race`

Runs two programs at the same time and keeps the result of the one that
finishes first.

- `left`, `right`: the programs to run.
- `combine_errors`: makes one error of two when both programs fail.

Returns the first published outcome, including an error, and cancels the
loser. `race` returns after the loser has stopped and released, and an
error from the loser, such as a failed release, overrides a winning
success.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def race[a,
    b
](left: Bosatsu/Prog::Prog[a, b], right: Bosatsu/Prog::Prog[a, b], combine_errors: (a, a) -> a) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-uncancelable"></a>

### `uncancelable`

Runs `prog` without acting on cancellation inside it, so `prog` either
does not start or runs to its end. Its value or error is the result.

- A request already pending skips `prog`, as it skips any next step.
- A request that arrives while `prog` runs waits until `prog` has
  finished. The value is then discarded and the caller ends as `Canceled`.
- An error from `prog` is raised either way, since failure takes
  precedence.
- The request does not reach fibers started inside `prog` until `prog` has
  finished.

Use it for a step that must not be cut in half, such as a commit and the
note that it happened. Record what a later release needs inside the block,
because a canceled caller never sees the value:

```bosatsu
uncancelable((
  _ <- rename(tmp, target, ReplaceExisting).await()
  set(state, Published)
))
```

Keep `prog` short. Nothing inside it restores cancellation, so a block
that waits forever makes its fiber impossible to stop. It releases
nothing: hold a resource with `bracket`. It is the same protection as a
bracket's acquire, with no release owed.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def uncancelable[a, b](prog: Bosatsu/Prog::Prog[a, b]) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-with-fiber"></a>

### `with_fiber`

Runs one program beside another.

- `child`: the program to start in a new fiber.
- `use`: takes the fiber of `child` and returns the program to run at the
  same time. Its value is the result. It can `join` or `cancel` the fiber,
  or leave it alone.
- `combine_errors`: makes one error of two when both programs fail.

On every exit the scope requests cancellation of unfinished work and joins
the child, so the child and its brackets are finished before `with_fiber`
returns. If `use` returns first, a child that is still running is
canceled. Join it inside `use` to let it finish.

A failed child fails the scope even if `use` never joined it. A handle
that escapes `use` stays valid and names the finished execution.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Fiber`](#type-fiber)

```bosatsu
def with_fiber[a, b, c](
    child: Bosatsu/Prog::Prog[a, b],
    use: Fiber[a, b] -> Bosatsu/Prog::Prog[a, c],
    combine_errors: (a, a) -> a
) -> Bosatsu/Prog::Prog[a, c]
```
