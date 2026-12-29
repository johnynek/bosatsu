---
github.base_url=
---

# `Bosatsu/Eval`

source code:
- [`test_workspace/Bosatsu/Eval.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Eval.bosatsu)

public dependencies: [`Bosatsu/Lazy`](Lazy.html)

## Index

- Types: [`Eval`](#type-eval)
- Values: [`always`](#value-always), [`defer`](#value-defer), [`done`](#value-done),
[`eval`](#value-eval), [`flat_map`](#value-flat-map), [`lazy_Eval`](#value-lazy-eval),
[`lazy_to_Eval`](#value-lazy-to-eval), [`map`](#value-map)

## Types

<a id="type-eval"></a>

### `Eval[a]`

A computation that produces an `a` when `eval` runs it. Building one with
`map`, `flat_map` or `defer` does not run it.

`eval` uses constant stack space however many steps there are, so a
recursive function that returns an `Eval` and wraps each recursive call in
`defer` can go as deep as memory allows. `Eval` is pure. For effects, use
`Bosatsu/Prog`.

```bosatsu
type Eval[a: +*]
```

## Values

<a id="value-always"></a>

### `always`

Returns an `Eval` that calls `fn` every time its result is needed and does
not remember it. Use `lazy_Eval` to call `fn` only once.

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def always[a](fn: () -> a) -> Eval[a]
```

<a id="value-defer"></a>

### `defer`

Returns an `Eval` that calls `fn` when it is run and then runs the `Eval`
that `fn` returns. Put a recursive call inside `fn` so that the call
happens in `eval` and does not use the stack.

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def defer[a](fn: () -> Eval[a]) -> Eval[a]
```

<a id="value-done"></a>

### `done`

Returns an `Eval` whose result is `a`, which is already computed.

references: [`Eval`](#type-eval)

```bosatsu
def done[a](a: a) -> Eval[a]
```

<a id="value-eval"></a>

### `eval`

Runs `e` and returns its result. Call `eval` once at the outer boundary,
so that it can process every pending step without growing the call stack.
Calling it inside a function passed to `flat_map` or `defer` gives that
up.

references: [`Eval`](#type-eval)

```bosatsu
def eval[a](e: Eval[a]) -> a
```

<a id="value-flat-map"></a>

### `flat_map`

Returns an `Eval` that runs `e`, passes the result to `fn` and then runs
the `Eval` that `fn` returns. Use it with `<-` to write steps in order:
```bosatsu
def add_eval(left: Eval[Int], right: Eval[Int]) -> Eval[Int]:
  x <- left.flat_map()
  y <- right.flat_map()
  done(add(x, y))
```

references: [`Eval`](#type-eval)

```bosatsu
def flat_map[a, b](e: Eval[a], fn: a -> Eval[b]) -> Eval[b]
```

<a id="value-lazy-eval"></a>

### `lazy_Eval`

Returns an `Eval` that calls `fn` the first time its result is needed and
remembers the result for later runs. Use `always` to call `fn` each time.

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def lazy_Eval[a](fn: () -> a) -> Eval[a]
```

<a id="value-lazy-to-eval"></a>

### `lazy_to_Eval`

Returns an `Eval` whose result is the value of `lzy`. That value is
computed at most once, however often the `Eval` is run.

references: [`Bosatsu/Lazy::Lazy`](Lazy.html#type-lazy), [`Eval`](#type-eval)

```bosatsu
def lazy_to_Eval[a](lzy: Bosatsu/Lazy::Lazy[a]) -> Eval[a]
```

<a id="value-map"></a>

### `map`

Returns an `Eval` that runs `e` and has `fn` of the result as its own
result.

references: [`Eval`](#type-eval)

```bosatsu
def map[a, b](e: Eval[a], fn: a -> b) -> Eval[b]
```
