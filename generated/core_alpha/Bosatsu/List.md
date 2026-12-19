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

Stop at the first True. An empty list returns False.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def any_List(flags: List[Bool]) -> Bool
```

<a id="value-drop-list"></a>

### `drop_List`

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def drop_List[a](xs: List[a], n: Int) -> List[a]
```

<a id="value-eq-list"></a>

### `eq_List`

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def eq_List[a](fn: (a, a) -> Bool) -> (List[a], List[a]) -> Bool
```

<a id="value-exists-list"></a>

### `exists_List`

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def exists_List[a](xs: List[a], pred: a -> Bool) -> Bool
```

<a id="value-find-list"></a>

### `find_List`

Stop at the first match.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def find_List[a](xs: List[a], pred: a -> Bool) -> Option[a]
```

<a id="value-for-all-list"></a>

### `for_all_List`

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list)

```bosatsu
def for_all_List[a](xs: List[a], pred: a -> Bool) -> Bool
```

<a id="value-get-list"></a>

### `get_List`

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def get_List[a](xs: List[a], idx: Int) -> Option[a]
```

<a id="value-partition-list"></a>

### `partition_List`

Keep input order on both sides, with matches first.

references: [`Bool`](Predef.html#type-bool), [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def partition_List[a](xs: List[a], pred: a -> Bool) -> (List[a], List[a])
```

<a id="value-set-list"></a>

### `set_List`

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def set_List[a](xs: List[a], idx: Int, value: a) -> Option[List[a]]
```

<a id="value-sort-list"></a>

### `sort_List`

Stable merge sort. Consume contiguous runs so ties always go to the left.

references: [`Comparison`](Predef.html#type-comparison), [`List`](Predef.html#type-list)

```bosatsu
def sort_List[a](xs: List[a], cmp: (a, a) -> Comparison) -> List[a]
```

<a id="value-split-at-list"></a>

### `split_at_List`

Clamp n to the length of xs and share the unconsumed suffix.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def split_at_List[a](xs: List[a], n: Int) -> (List[a], List[a])
```

<a id="value-take-list"></a>

### `take_List`

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def take_List[a](xs: List[a], n: Int) -> List[a]
```

<a id="value-zip-list"></a>

### `zip_List`

Stop when either list runs out.

references: [`List`](Predef.html#type-list), [`Tuple2`](Predef.html#type-tuple2)

```bosatsu
def zip_List[a, b](left: List[a], right: List[b]) -> List[(a, b)]
```