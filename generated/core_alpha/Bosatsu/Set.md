---
github.base_url=
---

# `Bosatsu/Set`

source code:
- [`test_workspace/Set.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Set.bosatsu)

## Index

- Values: [`difference_Set`](#value-difference-set), [`eq_Set`](#value-eq-set),
[`filter_Set`](#value-filter-set), [`intersection_Set`](#value-intersection-set),
[`is_subset_Set`](#value-is-subset-set),
[`symmetric_difference_Set`](#value-symmetric-difference-set), [`union_Set`](#value-union-set)

## Values

<a id="value-difference-set"></a>

### `difference_Set`

Returns a set of the items of `left` that are not in `right`. The result
has the order of `left` and holds only items of `left`.

Both sets should be built with the same order. If `right` has fewer
items, it removes each of them from `left`. Otherwise it keeps the items
of `left` for which `right.contains_Set` is `False`. Each set is searched
only with its own order, so the result is a well-formed set. If the
orders differ, which items it holds depends on which set is larger.

references: [`Set`](Predef.html#type-set)

```bosatsu
def difference_Set[a](left: Set[a], right: Set[a]) -> Set[a]
```

<a id="value-eq-set"></a>

### `eq_Set`

Returns `True` if `left` and `right` hold the same items: they have the
same length and every item of `left` is in `right`. Items are the same
when the order of the sets says they are `EQ`, so no equality function
for the items is needed.

Both sets should be built with the same order. Sets of different lengths
give `False` at once. Otherwise it is `is_subset_Set(left, right)`, which
compares items only with the order of `right`. If the orders differ, the
result can change when the arguments are swapped.

references: [`Bool`](Predef.html#type-bool), [`Set`](Predef.html#type-set)

```bosatsu
def eq_Set[a](left: Set[a], right: Set[a]) -> Bool
```

<a id="value-filter-set"></a>

### `filter_Set`

Returns the items of `set` for which `pred` returns `True`, in a set with
the same order. `pred` is called once for each item, in the order of the
set, so this visits every item however few it keeps.

references: [`Bool`](Predef.html#type-bool), [`Set`](Predef.html#type-set)

```bosatsu
def filter_Set[a](set: Set[a], pred: a -> Bool) -> Set[a]
```

<a id="value-intersection-set"></a>

### `intersection_Set`

Returns a set of the items that are in both `left` and `right`. The
result has the order of `left`. Where the two sets hold items that
compare `EQ`, it holds the one from the set with fewer items, or from
`left` if they have the same length.

Both sets should be built with the same order. It looks each item of the
smaller set up in the larger one with `contains_Set`, so each set is
searched only with its own order and the result is a well-formed set. If
the orders differ, which items it holds depends on which set is larger.

references: [`Set`](Predef.html#type-set)

```bosatsu
def intersection_Set[a](left: Set[a], right: Set[a]) -> Set[a]
```

<a id="value-is-subset-set"></a>

### `is_subset_Set`

Returns `True` if every item of `left` is in `right`. An empty `left` is
a subset of every set, and a set is a subset of itself.

Both sets should be built with the same order. A `left` with more items
than `right` gives `False` at once. Otherwise it asks
`right.contains_Set` about each item of `left` and stops at the first one
that is missing, so it compares items only with the order of `right`.

If the orders differ, the lengths count items by different rules. A
`left` that holds two items `right` treats as one can then be reported
as not a subset, although `right` contains each of its items.

references: [`Bool`](Predef.html#type-bool), [`Set`](Predef.html#type-set)

```bosatsu
def is_subset_Set[a](left: Set[a], right: Set[a]) -> Bool
```

<a id="value-symmetric-difference-set"></a>

### `symmetric_difference_Set`

Returns a set of the items that are in exactly one of `left` and `right`.
The result has the order of `left`.

Both sets should be built with the same order. It looks each item of
`right` up in `left`, removes the ones it finds and adds the rest, all
with the order of `left`, so the result is a well-formed set. That makes
it fastest with the smaller set on the right.

references: [`Set`](Predef.html#type-set)

```bosatsu
def symmetric_difference_Set[a](left: Set[a], right: Set[a]) -> Set[a]
```

<a id="value-union-set"></a>

### `union_Set`

Returns a set that holds every item of `left` and every item of `right`.
It is the same as `left.add_all_Set(right.set_to_List())`, so the result
has the order of `left`, and where the two sets hold items that compare
`EQ` it holds the one from `right`.

Both sets should be built with the same order. If they are not, the items
of `right` are still added one at a time with the order of `left`, so the
result is a well-formed set.

It adds each item of `right` to `left`, so it is fastest with the smaller
set on the right.

references: [`Set`](Predef.html#type-set)

```bosatsu
def union_Set[a](left: Set[a], right: Set[a]) -> Set[a]
```
