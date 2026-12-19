---
github.base_url=
---

# `Bosatsu/Option`

source code:
- [`test_workspace/Option.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Option.bosatsu)

## Index

- Values: [`cmp_Option`](#value-cmp-option), [`eq_Option`](#value-eq-option),
[`get_or_Option`](#value-get-or-option), [`if_Some`](#value-if-some),
[`map_Option`](#value-map-option), [`or_else_Option`](#value-or-else-option)

## Values

<a id="value-cmp-option"></a>

### `cmp_Option`

None sorts before any present value.

references: [`Comparison`](Predef.html#type-comparison), [`Option`](Predef.html#type-option)

```bosatsu
def cmp_Option[a](cmp: (a, a) -> Comparison) -> (Option[a], Option[a]) -> Comparison
```

<a id="value-eq-option"></a>

### `eq_Option`

references: [`Bool`](Predef.html#type-bool), [`Option`](Predef.html#type-option)

```bosatsu
def eq_Option[a](eq: (a, a) -> Bool) -> (Option[a], Option[a]) -> Bool
```

<a id="value-get-or-option"></a>

### `get_or_Option`

Evaluate default only when the value is absent.

references: [`Option`](Predef.html#type-option), [`Unit`](Predef.html#type-unit)

```bosatsu
def get_or_Option[a](opt: Option[a], default: () -> a) -> a
```

<a id="value-if-some"></a>

### `if_Some`

Chain an optional computation with <-, skipping fn for None.

references: [`Option`](Predef.html#type-option)

```bosatsu
def if_Some[a, b](opt: Option[a], fn: a -> Option[b]) -> Option[b]
```

<a id="value-map-option"></a>

### `map_Option`

references: [`Option`](Predef.html#type-option)

```bosatsu
def map_Option[a, b](opt: Option[a], fn: a -> b) -> Option[b]
```

<a id="value-or-else-option"></a>

### `or_else_Option`

Evaluate alternative only when the value is absent.

references: [`Option`](Predef.html#type-option), [`Unit`](Predef.html#type-unit)

```bosatsu
def or_else_Option[a](opt: Option[a], alternative: () -> Option[a]) -> Option[a]
```