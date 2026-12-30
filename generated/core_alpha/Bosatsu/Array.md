---
github.base_url=
---

# `Bosatsu/Array`

source code:
- [`test_workspace/Bosatsu/Array.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Array.bosatsu)

public dependencies: [`Bosatsu/Num/Int64`](Num/Int64.html)

## Index

- Types: [`Array`](#type-array)
- Values: [`append_Array`](#value-append-array), [`array_to_List`](#value-array-to-list),
[`char_Array_to_Int_Array`](#value-char-array-to-int-array),
[`char_Array_to_String`](#value-char-array-to-string),
[`code_point_Array_to_String`](#value-code-point-array-to-string),
[`concat_all_Array`](#value-concat-all-array), [`dotf_Array`](#value-dotf-array),
[`empty_Array`](#value-empty-array), [`eq_Array`](#value-eq-array),
[`filter_Array`](#value-filter-array), [`flat_map_Array`](#value-flat-map-array),
[`flatten_Array`](#value-flatten-array), [`foldl_Array`](#value-foldl-array),
[`foldl_with_index_Array`](#value-foldl-with-index-array), [`foldr_Array`](#value-foldr-array),
[`get_Array`](#value-get-array), [`get_map_Array`](#value-get-map-array),
[`get_or_Array`](#value-get-or-array), [`get_or_else_Array`](#value-get-or-else-array),
[`index_in_range_Array`](#value-index-in-range-array), [`insert_Array`](#value-insert-array),
[`insert_or_self_Array`](#value-insert-or-self-array),
[`int_Array_to_Char_Array`](#value-int-array-to-char-array), [`length_Array`](#value-length-array),
[`list_to_Array`](#value-list-to-array), [`map_Array`](#value-map-array),
[`map_with_index_Array`](#value-map-with-index-array), [`range_Array`](#value-range-array),
[`range_from_Array`](#value-range-from-array), [`remove_Array`](#value-remove-array),
[`remove_or_self_Array`](#value-remove-or-self-array), [`reverse_Array`](#value-reverse-array),
[`set_Array`](#value-set-array), [`set_or_self_Array`](#value-set-or-self-array),
[`slice_Array`](#value-slice-array), [`sort_Array`](#value-sort-array),
[`string_to_Char_Array`](#value-string-to-char-array),
[`string_to_code_point_Array`](#value-string-to-code-point-array),
[`sumf_Array`](#value-sumf-array), [`sumsqf_Array`](#value-sumsqf-array),
[`tabulate_Array`](#value-tabulate-array), [`zip_foldl_Array`](#value-zip-foldl-array),
[`zip_map_Array`](#value-zip-map-array), [`zip_sumf_Array`](#value-zip-sumf-array)

## Types

<a id="type-array"></a>

### `Array[a]`

An immutable sequence of items with fast access by index. Indexes are
`Int64` values from 0 through `length_Array(ary)` minus 1.

Reading an item, taking the length and slicing take constant time. A
function that returns a changed array copies the items and leaves its
argument as it was, so building an array one `append_Array` at a time is
slow. Build it with `tabulate_Array` or `list_to_Array` instead.

An index out of range is never an error by itself. Each function says what
it does with one. A result too long for the host to hold fails like
running out of memory.

```bosatsu
type Array[a: +*]
```

## Values

<a id="value-append-array"></a>

### `append_Array`

Returns `ary` with `item` added at the end, which makes it one longer. It
copies the array once.

references: [`Array`](#type-array)

```bosatsu
def append_Array[a](ary: Array[a], item: a) -> Array[a]
```

<a id="value-array-to-list"></a>

### `array_to_List`

Returns a list of the items of `ary`, in the same order.

references: [`Array`](#type-array), [`List`](Predef.html#type-list)

```bosatsu
def array_to_List[a](ary: Array[a]) -> List[a]
```

<a id="value-char-array-to-int-array"></a>

### `char_Array_to_Int_Array`

Returns the Unicode code point of each character in `chars`, in order.

references: [`Array`](#type-array), [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int)

```bosatsu
def char_Array_to_Int_Array(chars: Array[Char]) -> Array[Int]
```

<a id="value-char-array-to-string"></a>

### `char_Array_to_String`

Returns the string made of the characters in `chars`, in order.

references: [`Array`](#type-array), [`Char`](Predef.html#type-char), [`String`](Predef.html#type-string)

```bosatsu
def char_Array_to_String(chars: Array[Char]) -> String
```

<a id="value-code-point-array-to-string"></a>

### `code_point_Array_to_String`

Returns `Some` of the string whose characters have the Unicode code points
in `code_points`, in order. Returns `None` if any item is not a code point
that `int_to_Char` accepts.

references: [`Array`](#type-array), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def code_point_Array_to_String(code_points: Array[Int]) -> Option[String]
```

<a id="value-concat-all-array"></a>

### `concat_all_Array`

Returns the items of every array in `arrays`, in order, as one array. An
empty list gives `empty_Array`.

references: [`Array`](#type-array), [`List`](Predef.html#type-list)

```bosatsu
def concat_all_Array[a](arrays: List[Array[a]]) -> Array[a]
```

<a id="value-dotf-array"></a>

### `dotf_Array`

Returns the dot product of `left` and `right`: the sum of the products of
the items at each index, up to the length of the shorter array. It adds
from the first index to the last. Returns `0.0` if either array is empty.

references: [`Array`](#type-array), [`Float64`](Predef.html#type-float64)

```bosatsu
def dotf_Array(left: Array[Float64], right: Array[Float64]) -> Float64
```

<a id="value-empty-array"></a>

### `empty_Array`

The array with no items.

references: [`Array`](#type-array)

```bosatsu
empty_Array: forall a: *. Array[a]
```

<a id="value-eq-array"></a>

### `eq_Array`

Returns `True` if `left` and `right` have the same length and `eq_a`
returns `True` for the items at every index. The first group of arguments
makes an equality function for one type of item, as in
`eq_Array(eq_Int)(left, right)`.

references: [`Array`](#type-array), [`Bool`](Predef.html#type-bool)

```bosatsu
def eq_Array[a](eq_a: (a, a) -> Bool) -> (Array[a], Array[a]) -> Bool
```

<a id="value-filter-array"></a>

### `filter_Array`

Returns an array of the items of `ary` for which `fn` returns `True`, in
their original order.

references: [`Array`](#type-array), [`Bool`](Predef.html#type-bool)

```bosatsu
def filter_Array[a](ary: Array[a], fn: a -> Bool) -> Array[a]
```

<a id="value-flat-map-array"></a>

### `flat_map_Array`

Calls `fn` on each item of `ary` and returns the arrays it gives joined
into one, in order.

references: [`Array`](#type-array)

```bosatsu
def flat_map_Array[a, b](ary: Array[a], fn: a -> Array[b]) -> Array[b]
```

<a id="value-flatten-array"></a>

### `flatten_Array`

Returns the items of every array in `arrays`, in order, as one array.
`concat_all_Array` does the same for a list of arrays.

references: [`Array`](#type-array)

```bosatsu
def flatten_Array[a](arrays: Array[Array[a]]) -> Array[a]
```

<a id="value-foldl-array"></a>

### `foldl_Array`

Folds an array from the first item to the last.

- `ary`: the items to fold.
- `init`: the starting accumulator.
- `fn`: takes the accumulator so far and the next item, and returns the
  new accumulator.

Returns the last accumulator, or `init` if `ary` is empty.

references: [`Array`](#type-array)

```bosatsu
def foldl_Array[a, b](ary: Array[a], init: b, fn: (b, a) -> b) -> b
```

<a id="value-foldl-with-index-array"></a>

### `foldl_with_index_Array`

Folds an array from the first item to the last, as `foldl_Array` does, and
also gives `fn` the index of each item.

- `ary`: the items to fold.
- `init`: the starting accumulator.
- `fn`: takes the accumulator so far, the next item and its index, and
  returns the new accumulator.

Returns the last accumulator, or `init` if `ary` is empty. The indexes are
those of `ary`, starting at 0, also when `ary` is a slice.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def foldl_with_index_Array[a,
    b](ary: Array[a], init: b, fn: (b, a, Bosatsu/Num/Int64::Int64) -> b) -> b
```

<a id="value-foldr-array"></a>

### `foldr_Array`

Folds an array from the last item to the first.

- `ary`: the items to fold.
- `fn`: takes an item and the result for the items after it, and returns
  the result that includes the item.
- `init`: the result for no items.

Returns the result that includes every item, or `init` if `ary` is empty.
Unlike `foldr_List`, it runs in constant stack space.

references: [`Array`](#type-array)

```bosatsu
def foldr_Array[a, b](ary: Array[a], fn: (a, b) -> b, init: b) -> b
```

<a id="value-get-array"></a>

### `get_Array`

Returns `Some` of the item of `ary` at `idx`, or `None` if `idx` is out of
range.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Option`](Predef.html#type-option)

```bosatsu
def get_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64) -> Option[a]
```

<a id="value-get-map-array"></a>

### `get_map_Array`

Reads one item and transforms it, without building an `Option`.

- `ary`: the array to read.
- `idx`: the index to read.
- `default`: called with `idx` if it is out of range.
- `fn`: called with the item if `idx` is in range.

Returns the result of the one function it calls.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def get_map_Array[a,
    b
](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64 -> b, fn: a -> b) -> b
```

<a id="value-get-or-array"></a>

### `get_or_Array`

Returns the item of `ary` at `idx`, or `default` if `idx` is out of range.
`default` is a plain value, so it is computed before the call whether or
not it is used. Use `get_or_else_Array` to compute it only on a miss.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def get_or_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, default: a) -> a
```

<a id="value-get-or-else-array"></a>

### `get_or_else_Array`

Returns the item of `ary` at `idx`, or `default(idx)` if `idx` is out of
range. `default` is called only in that case. Use `get_or_Array` when the
fallback is a value you already have.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def get_or_else_Array[a
](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64 -> a) -> a
```

<a id="value-index-in-range-array"></a>

### `index_in_range_Array`

Returns `True` if `idx` is the index of an item of `ary`: at least 0 and
less than `length_Array(ary)`.

references: [`Array`](#type-array), [`Bool`](Predef.html#type-bool), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def index_in_range_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64) -> Bool
```

<a id="value-insert-array"></a>

### `insert_Array`

Returns `Some` of `ary` with `item` inserted before the item at `idx`,
which makes it one longer. An `idx` equal to the length appends. Returns
`None` if `idx` is negative or more than the length. It copies the array
once.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Option`](Predef.html#type-option)

```bosatsu
def insert_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, item: a) -> Option[Array[a]]
```

<a id="value-insert-or-self-array"></a>

### `insert_or_self_Array`

Returns `ary` with `item` inserted before the item at `idx`, so that the
result has `item` at `idx` and is one longer. If `idx` equals
`length_Array(ary)`, `item` goes at the end. Any other index out of range
returns `ary` unchanged. It copies the array once.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def insert_or_self_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, item: a) -> Array[a]
```

<a id="value-int-array-to-char-array"></a>

### `int_Array_to_Char_Array`

Converts each Unicode code point in `code_points` to its character.
Returns `Some` of an array of the same length, or `None` if any item is
not a code point that `int_to_Char` accepts.

references: [`Array`](#type-array), [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def int_Array_to_Char_Array(code_points: Array[Int]) -> Option[Array[Char]]
```

<a id="value-length-array"></a>

### `length_Array`

Returns the number of items in `ary`, which is never negative. It takes
constant time.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def length_Array[a](ary: Array[a]) -> Bosatsu/Num/Int64::Int64
```

<a id="value-list-to-array"></a>

### `list_to_Array`

Returns an array of the items of `xs`, in the same order. `array_to_List`
turns it back into the same list.

references: [`Array`](#type-array), [`List`](Predef.html#type-list)

```bosatsu
def list_to_Array[a](xs: List[a]) -> Array[a]
```

<a id="value-map-array"></a>

### `map_Array`

Returns an array of the same length as `ary` whose item at each index is
`fn` of the item of `ary` at that index.

references: [`Array`](#type-array)

```bosatsu
def map_Array[a, b](ary: Array[a], fn: a -> b) -> Array[b]
```

<a id="value-map-with-index-array"></a>

### `map_with_index_Array`

Returns an array of the same length as `ary` whose item at each index `i`
is `fn(item, i)`, where `item` is the item of `ary` at `i`.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def map_with_index_Array[a, b](ary: Array[a], fn: (a, Bosatsu/Num/Int64::Int64) -> b) -> Array[b]
```

<a id="value-range-array"></a>

### `range_Array`

Returns the integers from 0 through `n` minus 1, in increasing order:
`range_Array(3)` holds 0, 1 and 2. Returns `empty_Array` if `n` is zero or
negative.

references: [`Array`](#type-array), [`Int`](Predef.html#type-int)

```bosatsu
def range_Array(n: Int) -> Array[Int]
```

<a id="value-range-from-array"></a>

### `range_from_Array`

Returns the integers from `start` up to but not including `end`, in
increasing order: `range_from_Array(5, 8)` holds 5, 6 and 7, as
`range(5, 8)` does in Python. Returns `empty_Array` if `end` is not
greater than `start`.

references: [`Array`](#type-array), [`Int`](Predef.html#type-int)

```bosatsu
def range_from_Array(start: Int, end: Int) -> Array[Int]
```

<a id="value-remove-array"></a>

### `remove_Array`

Returns `Some` of `ary` without the item at `idx`, which makes it one
shorter, or `None` if `idx` is out of range. The other items keep their
order. It copies the array once.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Option`](Predef.html#type-option)

```bosatsu
def remove_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64) -> Option[Array[a]]
```

<a id="value-remove-or-self-array"></a>

### `remove_or_self_Array`

Returns `ary` without the item at `idx`, which makes it one shorter, or
`ary` unchanged if `idx` is out of range. The other items keep their
order. It copies the array once.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def remove_or_self_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64) -> Array[a]
```

<a id="value-reverse-array"></a>

### `reverse_Array`

Returns the items of `ary` in the opposite order.

references: [`Array`](#type-array)

```bosatsu
def reverse_Array[a](ary: Array[a]) -> Array[a]
```

<a id="value-set-array"></a>

### `set_Array`

Returns `Some` of `ary` with the item at `idx` replaced by `value`, or
`None` if `idx` is out of range. The length does not change. It copies the
array once.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Option`](Predef.html#type-option)

```bosatsu
def set_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, value: a) -> Option[Array[a]]
```

<a id="value-set-or-self-array"></a>

### `set_or_self_Array`

Returns `ary` with the item at `idx` replaced by `value`, or `ary`
unchanged if `idx` is out of range. The length never changes. It copies
the array once. Use `set_Array` to find out whether `idx` was in range.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def set_or_self_Array[a](ary: Array[a], idx: Bosatsu/Num/Int64::Int64, value: a) -> Array[a]
```

<a id="value-slice-array"></a>

### `slice_Array`

Returns the items from index `start` up to but not including `end`, in
constant time. A negative `start` counts as 0 and an `end` past the length
counts as the length. If that leaves nothing, as when `start` is not less
than `end`, the result is `empty_Array`.

The index `start` of `ary` is index 0 of the result. The result shares the
storage of `ary`, so a small slice keeps the whole array in memory.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def slice_Array[a
](ary: Array[a], start: Bosatsu/Num/Int64::Int64, end: Bosatsu/Num/Int64::Int64) -> Array[a]
```

<a id="value-sort-array"></a>

### `sort_Array`

Returns the items of `ary` in increasing order according to `fn`, which
compares two items as `cmp_Int` does and must be a total order. The sort
is stable: items that compare `EQ` keep their original order.

references: [`Array`](#type-array), [`Comparison`](Predef.html#type-comparison)

```bosatsu
def sort_Array[a](ary: Array[a], fn: (a, a) -> Comparison) -> Array[a]
```

<a id="value-string-to-char-array"></a>

### `string_to_Char_Array`

Returns the characters of `s`, in order. The length of the result is
`length_String(s)`, and `char_Array_to_String` turns it back into `s`.

references: [`Array`](#type-array), [`Char`](Predef.html#type-char), [`String`](Predef.html#type-string)

```bosatsu
def string_to_Char_Array(s: String) -> Array[Char]
```

<a id="value-string-to-code-point-array"></a>

### `string_to_code_point_Array`

Returns the Unicode code point of each character of `s`, in order. For the
bytes of its UTF-8 encoding, use `string_to_utf8_Bytes` from
`Bosatsu/Bytes`.

references: [`Array`](#type-array), [`Int`](Predef.html#type-int), [`String`](Predef.html#type-string)

```bosatsu
def string_to_code_point_Array(s: String) -> Array[Int]
```

<a id="value-sumf-array"></a>

### `sumf_Array`

Returns the sum of the items of `ary`, or `0.0` if it is empty. It adds
from the first item to the last, which fixes how the result is rounded.

references: [`Array`](#type-array), [`Float64`](Predef.html#type-float64)

```bosatsu
def sumf_Array(ary: Array[Float64]) -> Float64
```

<a id="value-sumsqf-array"></a>

### `sumsqf_Array`

Returns the sum of the square of each item of `ary`, or `0.0` if it is
empty. It adds from the first item to the last. Every finite result is at
least 0.

references: [`Array`](#type-array), [`Float64`](Predef.html#type-float64)

```bosatsu
def sumsqf_Array(ary: Array[Float64]) -> Float64
```

<a id="value-tabulate-array"></a>

### `tabulate_Array`

Builds an array from a function of the index.

- `n`: the length of the result. Zero or less gives `empty_Array`.
- `fn`: called once for each index from 0 through `n` minus 1, in
  increasing order.

Returns the array whose item at each index `i` is `fn(i)`.

references: [`Array`](#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64)

```bosatsu
def tabulate_Array[a](n: Bosatsu/Num/Int64::Int64, fn: Bosatsu/Num/Int64::Int64 -> a) -> Array[a]
```

<a id="value-zip-foldl-array"></a>

### `zip_foldl_Array`

Folds two arrays together from the first index to the last.

- `left`, `right`: the arrays to read. Extra items in the longer one are
  ignored.
- `init`: the starting accumulator.
- `fn`: takes the accumulator so far and the items of `left` and `right`
  at the next index, and returns the new accumulator.

Returns the last accumulator, or `init` if either array is empty.

references: [`Array`](#type-array)

```bosatsu
def zip_foldl_Array[a, b, c](left: Array[a], right: Array[b], init: c, fn: (c, a, b) -> c) -> c
```

<a id="value-zip-map-array"></a>

### `zip_map_Array`

Combines two arrays index by index. Returns the array whose item at each
index is `fn(l, r)`, where `l` and `r` are the items of `left` and `right`
at that index. Its length is that of the shorter array. Extra items in the
longer one are ignored.

references: [`Array`](#type-array)

```bosatsu
def zip_map_Array[a, b, c](left: Array[a], right: Array[b], fn: (a, b) -> c) -> Array[c]
```

<a id="value-zip-sumf-array"></a>

### `zip_sumf_Array`

Returns the sum of `fn(l, r)` over the items `l` of `left` and `r` of
`right` at each index, up to the length of the shorter array. It adds from
the first index to the last, which fixes how the result is rounded.
Returns `0.0` if either array is empty.

references: [`Array`](#type-array), [`Float64`](Predef.html#type-float64)

```bosatsu
def zip_sumf_Array[a, b](left: Array[a], right: Array[b], fn: (a, b) -> Float64) -> Float64
```
