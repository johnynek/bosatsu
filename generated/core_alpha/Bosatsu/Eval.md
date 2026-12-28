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

```bosatsu
type Eval[a: +*]
```

## Values

<a id="value-always"></a>

### `always`

this calls the thunk every time it is needed

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def always[a](fn: () -> a) -> Eval[a]
```

<a id="value-defer"></a>

### `defer`

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def defer[a](fn: () -> Eval[a]) -> Eval[a]
```

<a id="value-done"></a>

### `done`

references: [`Eval`](#type-eval)

```bosatsu
def done[a](a: a) -> Eval[a]
```

<a id="value-eval"></a>

### `eval`

Run a deferred computation. Call eval once at the outer boundary so the
evaluator can process pending steps without growing the call stack.

references: [`Eval`](#type-eval)

```bosatsu
def eval[a](e: Eval[a]) -> a
```

<a id="value-flat-map"></a>

### `flat_map`

references: [`Eval`](#type-eval)

```bosatsu
def flat_map[a, b](e: Eval[a], fn: a -> Eval[b]) -> Eval[b]
```

<a id="value-lazy-eval"></a>

### `lazy_Eval`

this makes an Eval that evaluates the thunk one time

references: [`Eval`](#type-eval), [`Unit`](Predef.html#type-unit)

```bosatsu
def lazy_Eval[a](fn: () -> a) -> Eval[a]
```

<a id="value-lazy-to-eval"></a>

### `lazy_to_Eval`

this lifts a Lazy into an Eval

references: [`Bosatsu/Lazy::Lazy`](Lazy.html#type-lazy), [`Eval`](#type-eval)

```bosatsu
def lazy_to_Eval[a](lzy: Bosatsu/Lazy::Lazy[a]) -> Eval[a]
```

<a id="value-map"></a>

### `map`

references: [`Eval`](#type-eval)

```bosatsu
def map[a, b](e: Eval[a], fn: a -> b) -> Eval[b]
```