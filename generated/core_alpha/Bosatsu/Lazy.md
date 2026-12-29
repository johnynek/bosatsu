---
github.base_url=
---

# `Bosatsu/Lazy`

source code:
- [`test_workspace/Bosatsu/Lazy.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Lazy.bosatsu)

## Index

- Types: [`Lazy`](#type-lazy)
- Values: [`get_Lazy`](#value-get-lazy), [`lazy`](#value-lazy)

## Types

<a id="type-lazy"></a>

### `Lazy[a]`

A value of type `a` that is computed the first time it is needed and then
remembered. Make one with `lazy` and read it with `get_Lazy`.

```bosatsu
type Lazy[a: +*]
```

## Values

<a id="value-get-lazy"></a>

### `get_Lazy`

Returns the value of `l`. The first call computes it and stores it, and
every later call returns the stored value. If several threads make the
first call at once, the function can run more than once, but every caller
gets the same stored value.

references: [`Lazy`](#type-lazy)

```bosatsu
def get_Lazy[a](l: Lazy[a]) -> a
```

<a id="value-lazy"></a>

### `lazy`

Returns a `Lazy` that computes its value by calling `fn`. This does not
call `fn`. The first `get_Lazy` does.

references: [`Lazy`](#type-lazy), [`Unit`](Predef.html#type-unit)

```bosatsu
def lazy[a](fn: () -> a) -> Lazy[a]
```
