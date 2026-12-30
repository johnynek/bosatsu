---
github.base_url=
---

# `Bosatsu/Dict`

source code:
- [`test_workspace/Dict.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Dict.bosatsu)

## Index

- Values: [`contains_Dict`](#value-contains-dict), [`difference_Dict`](#value-difference-dict),
[`eq_Dict`](#value-eq-dict), [`filter_Dict`](#value-filter-dict),
[`get_or_Dict`](#value-get-or-dict), [`get_or_else_Dict`](#value-get-or-else-dict),
[`intersection_Dict`](#value-intersection-dict), [`is_subset_Dict`](#value-is-subset-dict),
[`keys_Dict`](#value-keys-dict), [`symmetric_difference_Dict`](#value-symmetric-difference-dict),
[`union_Dict`](#value-union-dict), [`values_Dict`](#value-values-dict)

## Values

<a id="value-contains-dict"></a>

### `contains_Dict`

Returns `True` if `dict` has an entry for `key`: a key that compares `EQ`
to `key` in the order of the dictionary. `{"a": 1}.contains_Dict("a")` is
`True` and `{"a": 1}.contains_Dict("b")` is `False`. The values are not
looked at, and an empty dictionary gives `False`. Use `get_Dict` when you
also need the value. Like `get_Dict`, it takes time proportional to the
logarithm of the number of entries.

references: [`Bool`](Predef.html#type-bool), [`Dict`](Predef.html#type-dict)

```bosatsu
def contains_Dict[a, b](dict: Dict[a, b], key: a) -> Bool
```

<a id="value-difference-dict"></a>

### `difference_Dict`

Returns the entries of `left` whose key is not a key of `right`:
`difference_Dict({"a": 1, "b": 2}, {"b": 20, "c": 30})` holds only
`"a": 1`. The values of `right` are not used, so it may hold values of
another type. The result has the order of `left` and holds only entries
of `left`.

Both dictionaries should be built with the same order. If `right` has
fewer entries, it removes each of its keys from `left`. Otherwise it
keeps the entries of `left` for which `right.contains_Dict` is `False`.
Each dictionary is searched only with its own order, so the result is a
well-formed dictionary. If the orders differ, which entries it holds
depends on which dictionary is larger.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def difference_Dict[a, b, c](left: Dict[a, b], right: Dict[a, c]) -> Dict[a, b]
```

<a id="value-eq-dict"></a>

### `eq_Dict`

Returns `True` if `left` and `right` hold the same entries: they have the
same length, and every key of `left` is in `right` with a value that
`eq_value` says is equal. The first group of arguments makes an equality
function for one type of value:
`eq_Dict(eq_Int)({"a": 1, "b": 2}, {"b": 2, "a": 1})` is `True`.

Two keys are the same when the order of the dictionaries says they are
`EQ`, so no equality function for the keys is needed. The order the
entries were added in does not matter, and neither does the order in
which `items_Dict` lists them: a dictionary made from `int_Dict` equals one
with the same entries whose order lists its keys from greatest to least.

Both dictionaries should be built with the same order. Dictionaries of
different lengths give `False` at once. Otherwise it is
`is_subset_Dict(eq_value)(left, right)`, which looks keys up only with
the order of `right`. If the orders disagree about which keys are equal,
the result can change when the arguments are swapped.

references: [`Bool`](Predef.html#type-bool), [`Dict`](Predef.html#type-dict)

```bosatsu
def eq_Dict[a, b](eq_value: (a, a) -> Bool) -> (Dict[b, a], Dict[b, a]) -> Bool
```

<a id="value-filter-dict"></a>

### `filter_Dict`

Returns the entries of `dict` for which `pred(key, value)` returns
`True`, in a dictionary with the same order.
`{"a": 1, "b": 20}.filter_Dict((_, value) -> cmp_Int(value, 10) matches GT)`
holds only `"b": 20`. `pred` is called once for each entry, in key order,
so this visits every entry however few it keeps. If `pred` accepts no
entry, the result is empty and still orders its keys as `dict` does.

references: [`Bool`](Predef.html#type-bool), [`Dict`](Predef.html#type-dict)

```bosatsu
def filter_Dict[a, b](dict: Dict[a, b], pred: (a, b) -> Bool) -> Dict[a, b]
```

<a id="value-get-or-dict"></a>

### `get_or_Dict`

Returns the value stored for `key` in `dict`, or `default` if `key` is not
present. `{"a": 1}.get_or_Dict("a", 0)` is `1` and
`{"a": 1}.get_or_Dict("b", 0)` is `0`. `default` is a plain value, so it is
computed before the call whether or not it is used. Use `get_or_else_Dict`
to compute it only for a missing key, and `get_Dict` to tell a missing key
from a stored value.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def get_or_Dict[a, b](dict: Dict[a, b], key: a, default: b) -> b
```

<a id="value-get-or-else-dict"></a>

### `get_or_else_Dict`

Returns the value stored for `key` in `dict`, or `default(key)` if `key`
is not present. `{"a": 1}.get_or_else_Dict("a", _ -> 0)` is `1` and
`{"a": 1}.get_or_else_Dict("b", _ -> 0)` is `0`. `default` is called only when
the key is missing, with the key that was asked for, and nothing is
added to `dict`. Use `get_Dict` to tell a missing key from a stored value.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def get_or_else_Dict[a, b](dict: Dict[a, b], key: a, default: a -> b) -> b
```

<a id="value-intersection-dict"></a>

### `intersection_Dict`

Returns the entries of `left` whose key is also a key of `right`:
`intersection_Dict({"a": 1, "b": 2}, {"b": 20, "c": 30})` holds only
`"b": 2`. The values always come from `left`, so `right` may hold values
of another type, and the result has the order of `left`. Where the two
dictionaries hold keys that compare `EQ`, the result holds the key from
the dictionary with fewer entries, or from `left` if they have the same
length.

Both dictionaries should be built with the same order. It looks each key
of the smaller dictionary up in the larger one, so each dictionary is
searched only with its own order and the result is a well-formed
dictionary. If the orders differ, which entries it holds depends on which
dictionary is larger.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def intersection_Dict[a, b, c](left: Dict[a, b], right: Dict[a, c]) -> Dict[a, b]
```

<a id="value-is-subset-dict"></a>

### `is_subset_Dict`

Returns `True` if every entry of `left` is in `right`: `right` has the
key, and `eq_value(left_value, right_value)` is `True` for the two
values. The first group of arguments makes a test for one type of value:
`is_subset_Dict(eq_Int)({"a": 1}, {"a": 1, "b": 2})` is `True`, and it is
`False` when `left` is `{"a": 3}` or `{"c": 1}`. An empty `left` is a
subset of every dictionary.

Two keys are the same when the order of `right` says they are `EQ`, so no
equality function for the keys is needed. Both dictionaries should be
built with the same order. A `left` with more entries than `right` gives
`False` at once. Otherwise it looks each key of `left` up in `right` and
stops at the first entry that is missing or has another value.

If the orders differ, the lengths count keys by different rules. A `left`
that holds two keys `right` treats as one can then be reported as not a
subset, although `right` has an equal entry for each of them.

references: [`Bool`](Predef.html#type-bool), [`Dict`](Predef.html#type-dict)

```bosatsu
def is_subset_Dict[a, b](eq_value: (a, a) -> Bool) -> (Dict[b, a], Dict[b, a]) -> Bool
```

<a id="value-keys-dict"></a>

### `keys_Dict`

Returns the keys of `dict` from least to greatest in the order the
dictionary was made with, which is the order `items_Dict` lists the entries
in. `{"b": 2, "a": 1}.keys_Dict()` is `["a", "b"]`. No key appears twice,
and the list has `length_Dict(dict)` keys. It takes time proportional to
that length.

references: [`Dict`](Predef.html#type-dict), [`List`](Predef.html#type-list)

```bosatsu
def keys_Dict[a, b](dict: Dict[a, b]) -> List[a]
```

<a id="value-symmetric-difference-dict"></a>

### `symmetric_difference_Dict`

Returns the entries whose key is in exactly one of `left` and `right`,
each with the value it has there:
`symmetric_difference_Dict({"a": 1, "b": 2}, {"b": 20, "c": 30})` holds
`"a": 1` and `"c": 30`. The result has the order of `left`.

Both dictionaries should be built with the same order. It looks each key
of `right` up in `left`, removes the ones it finds and adds the other
entries of `right`, all with the order of `left`, so the result is a
well-formed dictionary. That makes it fastest with the smaller dictionary
on the right.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def symmetric_difference_Dict[a, b](left: Dict[a, b], right: Dict[a, b]) -> Dict[a, b]
```

<a id="value-union-dict"></a>

### `union_Dict`

Returns a dictionary that holds every entry of `left` and every entry of
`right`. For a key in both, it holds the key and the value from `right`,
as `left | right` does in Python:
`union_Dict({"a": 1, "b": 2}, {"b": 20, "c": 30})` holds `"a": 1`,
`"b": 20` and `"c": 30`. It is the same as
`left.add_all_Dict(right.items_Dict())`, so the result has the order of
`left`.

Both dictionaries should be built with the same order. If they are not,
the entries of `right` are still added one at a time with the order of
`left`, so the result is a well-formed dictionary.

It adds each entry of `right` to `left`, so it is fastest with the
smaller dictionary on the right.

references: [`Dict`](Predef.html#type-dict)

```bosatsu
def union_Dict[a, b](left: Dict[a, b], right: Dict[a, b]) -> Dict[a, b]
```

<a id="value-values-dict"></a>

### `values_Dict`

Returns the values of `dict` in the order of their keys, so each value is
at the position its key has in `keys_Dict(dict)`.
`{"b": 2, "a": 1}.values_Dict()` is `[1, 2]`. Two keys can have the same
value, so a value can appear more than once. It takes time proportional
to `length_Dict(dict)`.

references: [`Dict`](Predef.html#type-dict), [`List`](Predef.html#type-list)

```bosatsu
def values_Dict[a, b](dict: Dict[a, b]) -> List[b]
```
