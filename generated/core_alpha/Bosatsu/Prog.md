---
github.base_url=
---

# `Bosatsu/Prog`

source code:
- [`test_workspace/Prog.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Prog.bosatsu)

## Index

- Types: [`Main`](#type-main), [`Prog`](#type-prog), [`ProgTest`](#type-progtest),
[`Var`](#type-var)
- Values: [`await`](#value-await), [`black_box`](#value-black-box), [`get`](#value-get),
[`get_and_update`](#value-get-and-update), [`ignore_error`](#value-ignore-error),
[`map`](#value-map), [`map_error`](#value-map-error), [`modify`](#value-modify),
[`new_var`](#value-new-var), [`pure`](#value-pure), [`raise_error`](#value-raise-error),
[`recover`](#value-recover), [`recursive`](#value-recursive), [`set`](#value-set),
[`swap`](#value-swap), [`unit`](#value-unit), [`update`](#value-update),
[`update_and_get`](#value-update-and-get)

## Types

<a id="type-main"></a>

### `Main`

The entry point of an executable. Define a top-level value `Main(run)` and
select it when you build or run the program.

- `run`: takes the command-line arguments and returns the program to run.
  The program cannot fail, so handle every error inside it, for example
  with `recover` or `show_error`. Its `Int` is the exit code of the
  process, and 0 means success.

Whether the list of arguments starts with the name of the program depends
on the backend. It does in an executable built with C and under
`bosatsu eval --run`. It does not in generated Python.

```bosatsu
type Main
```

#### Constructors

- `Main(run: List[String] -> forall err: *. Prog[err, Int])`

<a id="type-prog"></a>

### `Prog[err, res]`

A program that can read files, use a clock, change a `Var` or have other
effects. When it runs, it either succeeds with a value of type `res` or
fails with an error of type `err`. It can also be canceled (see `Outcome`
in `Bosatsu/Prog/Concurrent`).

A `Prog` is an ordinary value, and building one has no effect. The effects
happen when the runtime runs the `Prog` inside `Main` or `ProgTest`, and
they happen again each time it is run. Put programs in order with `await`:
```bosatsu
def copy_line() -> Prog[IOError, Unit]:
  line <- read_line.await()
  match line:
    case Some(text): println(text)
    case None: unit
```

A program that cannot fail has a type such as `forall e. Prog[e, Int]`,
which fits wherever any error type is needed.

```bosatsu
type Prog[err: +*, res: +*]
```

<a id="type-progtest"></a>

### `ProgTest`

A test that needs effects. `bosatsu test` runs the last top-level
`ProgTest` of a package, and then no plain `Test` may follow it.

- `test_fn`: takes a list of arguments, which is empty under most test
  runners, and returns the program to run. The program cannot fail, so
  turn an unexpected error into a failing `Assertion`. Its `Test` holds
  the results.

```bosatsu
type ProgTest
```

#### Constructors <!-- type-progtest -->

- `ProgTest(test_fn: List[String] -> forall err: *. Prog[err, Test])`

<a id="type-var"></a>

### `Var[a]`

A cell that holds one value of type `a` and that programs can change. Make
one with `new_var`. The functions that use a cell each return a `Prog`, so
nothing is read or written until that program runs.

Each operation is atomic, also when several fibers share the cell. Two
operations in a row are not: another fiber can change the cell between a
`get` and a `set`. Use `update`, `modify` or one of their relatives for a
change that depends on the old value.

```bosatsu
type Var[a: *]
```

## Values

<a id="value-await"></a>

### `await`

Returns a program that runs `p`, passes its value to `fn` and then runs
the program that `fn` returns. If `p` fails, `fn` is not called and the
whole fails with that error.

It is made for `<-`. In `x <- p.await()`, the lines that follow are the
body of `fn`, with `x` as its argument.

references: [`Prog`](#type-prog)

```bosatsu
def await[a, b, c](p: Prog[a, b], fn: b -> Prog[a, c]) -> Prog[a, c]
```

<a id="value-black-box"></a>

### `black_box`

Returns a program that takes `a` and does nothing with it. Use it in a
benchmark, so that the computation of `a` counts as used and is not
removed.

references: [`Prog`](#type-prog), [`Unit`](Predef.html#type-unit)

```bosatsu
def black_box[a](a: a) -> forall err: *. Prog[err, ()]
```

<a id="value-get"></a>

### `get`

Returns a program that reads the current value of the cell `v`.

references: [`Prog`](#type-prog), [`Var`](#type-var)

```bosatsu
def get[a](v: Var[a]) -> forall e: *. Prog[e, a]
```

<a id="value-get-and-update"></a>

### `get_and_update`

Returns a program that replaces the value of the cell `v` with `fn` of it,
in one atomic step, and succeeds with the old value. Some runtimes call
`fn` more than once, as `modify` says.

references: [`Prog`](#type-prog), [`Var`](#type-var)

```bosatsu
def get_and_update[a](v: Var[a], fn: a -> a) -> forall b: *. Prog[b, a]
```

<a id="value-ignore-error"></a>

### `ignore_error`

Returns a program that runs `prog` and succeeds with `default` if it
fails. The error is lost, and the result can never fail.

references: [`Prog`](#type-prog)

```bosatsu
def ignore_error[a, b](prog: Prog[a, b], default: b) -> forall a: *. Prog[a, b]
```

<a id="value-map"></a>

### `map`

Returns a program that runs `prog` and succeeds with `fn` of its value. If
`prog` fails, the program fails with the same error and `fn` is not
called.

references: [`Prog`](#type-prog)

```bosatsu
def map[a, b, c](prog: Prog[a, b], fn: b -> c) -> Prog[a, c]
```

<a id="value-map-error"></a>

### `map_error`

Returns a program that runs `prog` and, if it fails, fails with `fn` of
its error. A success is unchanged. Use it to give programs with different
errors one error type.

references: [`Prog`](#type-prog)

```bosatsu
def map_error[a, b, c](prog: Prog[a, b], fn: a -> c) -> Prog[c, b]
```

<a id="value-modify"></a>

### `modify`

Changes the value of a cell and computes a result, in one atomic step.

- `v`: the cell.
- `fn`: called with the current value. It returns a pair of the new value
  for the cell and the result of the program.

Returns a program that succeeds with the second item of that pair. Some
runtimes call `fn` more than once when fibers compete for the cell, but
only one result is stored.

references: [`Prog`](#type-prog), [`Tuple2`](Predef.html#type-tuple2), [`Var`](#type-var)

```bosatsu
def modify[a, b](v: Var[a], fn: a -> (a, b)) -> forall e: *. Prog[e, b]
```

<a id="value-new-var"></a>

### `new_var`

Returns a program that makes a new `Var` holding `a`. Each run makes a
separate cell.

references: [`Prog`](#type-prog), [`Var`](#type-var)

```bosatsu
def new_var[a](a: a) -> forall e: *. Prog[e, Var[a]]
```

<a id="value-pure"></a>

### `pure`

Returns a program that has no effects and succeeds with `a`.

references: [`Prog`](#type-prog)

```bosatsu
def pure[err, res](a: res) -> Prog[err, res]
```

<a id="value-raise-error"></a>

### `raise_error`

Returns a program that has no effects and fails with `e`. The steps after
it are skipped, up to the nearest `recover`.

references: [`Prog`](#type-prog)

```bosatsu
def raise_error[err, res](e: err) -> Prog[err, res]
```

<a id="value-recover"></a>

### `recover`

Returns a program that runs `prog` and handles a failure.

- `prog`: the program to run. If it succeeds, its value is the result.
- `fn`: called with the error if `prog` fails. The program it returns runs
  next, and its result is the result of the whole.

The effects that `prog` had before it failed are not undone. `fn` is not
called when the program is canceled, so use `bracket` from
`Bosatsu/Prog/Concurrent` to release a resource.

references: [`Prog`](#type-prog)

```bosatsu
def recover[err, res, err1](prog: Prog[err, res], fn: err -> Prog[err1, res]) -> Prog[err1, res]
```

<a id="value-recursive"></a>

### `recursive`

Makes a function that can call itself from inside a program, for loops
whose length is not known in advance, such as reading until the end of a
file.

- `fn`: takes the function being defined and returns its body. The body
  calls that function to go around again.

Calling the returned function always finishes building a `Prog`. Only
the runtime can run it. The runtime can repeat the program indefinitely
without adding a stack frame per step. Here it runs `step` until it
returns `False`.
```bosatsu
def repeat(step: Prog[IOError, Bool]) -> Prog[IOError, Unit]:
  recursive(again -> _ -> (
    more <- step.await()
    if more: again(())
    else: unit
  ))(())
```

references: [`Prog`](#type-prog)

```bosatsu
def recursive[a, b, c](fn: (a -> Prog[b, c]) -> a -> Prog[b, c]) -> a -> Prog[b, c]
```

<a id="value-set"></a>

### `set`

Returns a program that stores `value` in the cell `v`. The old value is
lost. Use `swap` to get it back.

references: [`Prog`](#type-prog), [`Unit`](Predef.html#type-unit), [`Var`](#type-var)

```bosatsu
def set[a](v: Var[a], value: a) -> forall e: *. Prog[e, ()]
```

<a id="value-swap"></a>

### `swap`

Returns a program that stores `new_value` in the cell `v` and succeeds
with the value it replaced, in one atomic step.

references: [`Prog`](#type-prog), [`Var`](#type-var)

```bosatsu
def swap[a](v: Var[a], new_value: a) -> forall e: *. Prog[e, a]
```

<a id="value-unit"></a>

### `unit`

The program that has no effects and succeeds with `()`. Use it where a
program is needed and there is nothing to do.

references: [`Prog`](#type-prog), [`Unit`](Predef.html#type-unit)

```bosatsu
unit: forall a: *. Prog[a, ()]
```

<a id="value-update"></a>

### `update`

Returns a program that replaces the value of the cell `v` with `fn` of it,
in one atomic step. Some runtimes call `fn` more than once, as `modify`
says. Use `modify` when the program also needs a result.

references: [`Prog`](#type-prog), [`Unit`](Predef.html#type-unit), [`Var`](#type-var)

```bosatsu
def update[a](v: Var[a], fn: a -> a) -> forall a: *. Prog[a, ()]
```

<a id="value-update-and-get"></a>

### `update_and_get`

Returns a program that replaces the value of the cell `v` with `fn` of it,
in one atomic step, and succeeds with the new value. Some runtimes call
`fn` more than once, as `modify` says.

references: [`Prog`](#type-prog), [`Var`](#type-var)

```bosatsu
def update_and_get[a](v: Var[a], fn: a -> a) -> forall b: *. Prog[b, a]
```
