---
github.base_url=
---

# `Bosatsu/List`

source code:
- [`test_workspace/List.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/List.bosatsu)

## Index

- Values: [`any_List`](#value-any-list), [`drop_List`](#value-drop-list),
[`eq_List`](#value-eq-list), [`exists_List`](#value-exists-list), [`find_List`](#value-find-list),
[`for_all_List`](#value-for-all-list), [`get_List`](#value-get-list),
[`partition_List`](#value-partition-list), [`set_List`](#value-set-list),
[`sort_List`](#value-sort-list), [`split_at_List`](#value-split-at-list),
[`take_List`](#value-take-list), [`zip_List`](#value-zip-list)

## Values

<a id="value-any-list"></a>

### `any_List`

Returns `True` if at least one item of `flags` is `True`. It stops at the
first one. The result for an empty list is `False`.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def any_List(flags: List[Bool]) -> Bool
```

<a id="value-drop-list"></a>

### `drop_List`

Returns `xs` without its first `n` items. Returns all of `xs` if `n` is
zero or negative and `[]` if it has fewer than `n` items.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def drop_List[a](xs: List[a], n: Int) -> List[a]
```

<a id="value-eq-list"></a>

### `eq_List`

Returns `True` if the lists `a` and `b` have the same length and `fn`
returns `True` for the items at every position. The first group of
arguments makes an equality function for one type of item, as in
`eq_List(eq_Int)([1, 2], [1, 2])`. There is no built-in comparison for
arbitrary items. For records containing an ID and a function, for
example, you can supply a function that compares just the IDs.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def eq_List[a](fn: (a, a) -> Bool) -> (List[a], List[a]) -> Bool
```

<a id="value-exists-list"></a>

### `exists_List`

Returns `True` if `pred` returns `True` for at least one item of `xs`. It
stops at the first such item. The result for an empty list is `False`.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def exists_List[a](xs: List[a], pred: a -> Bool) -> Bool
```

<a id="value-find-list"></a>

### `find_List`

Returns `Some` of the first item of `xs` for which `pred` returns `True`,
or `None` if there is none. It stops at the first match.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def find_List[a](xs: List[a], pred: a -> Bool) -> Option[a]
```

<a id="value-for-all-list"></a>

### `for_all_List`

Returns `True` if `pred` returns `True` for every item of `xs`. It stops
at the first item for which it does not. The result for an empty list is
`True`.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def for_all_List[a](xs: List[a], pred: a -> Bool) -> Bool
```

<a id="value-get-list"></a>

### `get_List`

Returns `Some` of the item of `xs` at index `idx`, where the first item
has index 0. Returns `None` if `idx` is negative or not less than the
length. It takes time proportional to `idx`.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def get_List[a](xs: List[a], idx: Int) -> Option[a]
```

<a id="value-partition-list"></a>

### `partition_List`

Separates the items of `xs` by `pred`. Returns a pair: the items for which
`pred` returns `True`, then the items for which it returns `False`. Both
lists keep the original order, and every item of `xs` is in exactly one of
them. `pred` is called once for each item.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def partition_List[a](xs: List[a], pred: a -> Bool) -> (List[a], List[a])
```

<a id="value-set-list"></a>

### `set_List`

Returns `Some` of `xs` with the item at index `idx` replaced by `value`,
where the first item has index 0. The other items and the length do not
change. Returns `None` if `idx` is negative or not less than the length.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def set_List[a](xs: List[a], idx: Int, value: a) -> Option[List[a]]
```

<a id="value-sort-list"></a>

### `sort_List`

Returns the items of `xs` in increasing order according to `cmp`, which
compares two items as `cmp_Int` does and must be a total order. The sort
is stable: items that compare `EQ` keep their original order. For a list
of length n it makes on the order of n log n comparisons.

references: [`Comparison`](Predef.html#type-comparison), [`List`](Predef.html#type-list)

```bosatsu
def sort_List[a](xs: List[a], cmp: (a, a) -> Comparison) -> List[a]
```

<a id="value-split-at-list"></a>

### `split_at_List`

Splits `xs` after its first `n` items. Returns the pair of those items and
the rest, so `concat` of the two is `xs`. If `n` is zero or negative, the
first list is empty. If `n` is at least the length of `xs`, the second is.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def split_at_List[a](xs: List[a], n: Int) -> (List[a], List[a])
```

<a id="value-take-list"></a>

### `take_List`

Returns the first `n` items of `xs`, in order. Returns `[]` if `n` is zero
or negative and all of `xs` if it has fewer than `n` items.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def take_List[a](xs: List[a], n: Int) -> List[a]
```

<a id="value-zip-list"></a>

### `zip_List`

Pairs the items of two lists. Returns `[(l1, r1), (l2, r2), ...]`, where
`l1` is the first item of `left` and `r1` the first of `right`. It stops
when either list runs out, so the length is that of the shorter one.

references: [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def zip_List[a, b](left: List[a], right: List[b]) -> List[(a, b)]
```
