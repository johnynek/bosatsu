---
github.base_url=
---

# `Bosatsu/Option`

source code:
- [`test_workspace/Option.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Option.bosatsu)

## Index

- Values: [`cmp_Option`](#value-cmp-option), [`eq_Option`](#value-eq-option),
[`get_or_Option`](#value-get-or-option), [`get_or_else_Option`](#value-get-or-else-option),
[`if_Some`](#value-if-some), [`map_Option`](#value-map-option),
[`or_else_Option`](#value-or-else-option)

## Values

<a id="value-cmp-option"></a>

### `cmp_Option`

Compares `left` with `right`. `None` comes before any `Some`, two `None`
values are `EQ` and two `Some` values compare as `cmp` compares what they
hold. The first group of arguments makes a comparison for one type of
value, as in `cmp_Option(cmp_Int)(left, right)`. If `cmp` is a total
order, so is the result.

references: [`Comparison`](Predef.html#type-comparison), [`Option`](Predef.html#type-option)

```bosatsu
def cmp_Option[a](cmp: (a, a) -> Comparison) -> (Option[a], Option[a]) -> Comparison
```

<a id="value-eq-option"></a>

### `eq_Option`

Returns `True` if `left` and `right` are both `None`, or are both `Some`
and `eq` returns `True` for their values. The first group of arguments
makes an equality function for one type of value, as in
`eq_Option(eq_Int)(left, right)`.

references: [`Bool`](Predef.html#type-bool), [`Option`](Predef.html#type-option)

```bosatsu
def eq_Option[a](eq: (a, a) -> Bool) -> (Option[a], Option[a]) -> Bool
```

<a id="value-get-or-option"></a>

### `get_or_Option`

Returns `x` if `opt` is `Some(x)`, or `default` if `opt` is `None`.
`default` is a plain value, so it is computed before the call whether or
not it is used. Use `get_or_else_Option` to compute it only for `None`.

references: [`Option`](Predef.html#type-option)

```bosatsu
def get_or_Option[a](opt: Option[a], default: a) -> a
```

<a id="value-get-or-else-option"></a>

### `get_or_else_Option`

Returns `x` if `opt` is `Some(x)`, or `default()` if `opt` is `None`.
`default` is called only in the second case.

references: [`Option`](Predef.html#type-option), [`Unit`](Predef.html#type-unit)

```bosatsu
def get_or_else_Option[a](opt: Option[a], default: () -> a) -> a
```

<a id="value-if-some"></a>

### `if_Some`

Continues with the value of `opt`, if there is one. Returns `fn(x)` if
`opt` is `Some(x)`, or `None` if `opt` is `None`. `fn` is called only when
there is a value.

Use it with `<-` to chain steps that can each fail. The chain stops at the
first `None`:
```bosatsu
def add_strings(a: String, b: String) -> Option[Int]:
  x <- string_to_Int(a).if_Some()
  y <- string_to_Int(b).if_Some()
  Some(add(x, y))
```

references: [`Option`](Predef.html#type-option)

```bosatsu
def if_Some[a, b](opt: Option[a], fn: a -> Option[b]) -> Option[b]
```

<a id="value-map-option"></a>

### `map_Option`

Returns `Some(fn(x))` if `opt` is `Some(x)`, or `None` if `opt` is `None`.
`fn` is called only when there is a value.

references: [`Option`](Predef.html#type-option)

```bosatsu
def map_Option[a, b](opt: Option[a], fn: a -> b) -> Option[b]
```

<a id="value-or-else-option"></a>

### `or_else_Option`

Returns `opt` if it is a `Some`, or `alternative()` if `opt` is `None`.
`alternative` is called only in the second case.

references: [`Option`](Predef.html#type-option), [`Unit`](Predef.html#type-unit)

```bosatsu
def or_else_Option[a](opt: Option[a], alternative: () -> Option[a]) -> Option[a]
```
