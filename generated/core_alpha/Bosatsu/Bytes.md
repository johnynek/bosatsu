---
github.base_url=
---

# `Bosatsu/Bytes`

source code:
- [`test_workspace/Bosatsu/Bytes.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Bytes.bosatsu)

public dependencies: [`Bosatsu/Array`](Array.html), [`Bosatsu/Num/Int64`](Num/Int64.html)

## Index

- Types: [`Bytes`](#type-bytes)
- Values: [`bytes_to_Int_Array`](#value-bytes-to-int-array),
[`bytes_to_Int_List`](#value-bytes-to-int-list),
[`bytes_to_hex_String`](#value-bytes-to-hex-string), [`cmp_Bytes`](#value-cmp-bytes),
[`concat_all_Bytes`](#value-concat-all-bytes), [`empty_Bytes`](#value-empty-bytes),
[`ends_with_Bytes`](#value-ends-with-bytes), [`eq_Bytes`](#value-eq-bytes),
[`foldl_Bytes`](#value-foldl-bytes), [`foldr_Bytes`](#value-foldr-bytes),
[`get_Bytes`](#value-get-bytes), [`get_be16_Bytes`](#value-get-be16-bytes),
[`get_be16_or_Bytes`](#value-get-be16-or-bytes), [`get_be32_Bytes`](#value-get-be32-bytes),
[`get_be32_or_Bytes`](#value-get-be32-or-bytes),
[`get_be64_Array_Bytes`](#value-get-be64-array-bytes), [`get_be64_Bytes`](#value-get-be64-bytes),
[`get_be64_map_Bytes`](#value-get-be64-map-bytes), [`get_le16_Bytes`](#value-get-le16-bytes),
[`get_le16_or_Bytes`](#value-get-le16-or-bytes), [`get_le32_Bytes`](#value-get-le32-bytes),
[`get_le32_or_Bytes`](#value-get-le32-or-bytes),
[`get_le64_Array_Bytes`](#value-get-le64-array-bytes), [`get_le64_Bytes`](#value-get-le64-bytes),
[`get_le64_map_Bytes`](#value-get-le64-map-bytes), [`get_map_Bytes`](#value-get-map-bytes),
[`get_or_Bytes`](#value-get-or-bytes), [`get_or_else_Bytes`](#value-get-or-else-bytes),
[`get_utf8_Char_Bytes`](#value-get-utf8-char-bytes),
[`index_in_range_Bytes`](#value-index-in-range-bytes), [`index_of_Bytes`](#value-index-of-bytes),
[`int_Array_to_Bytes`](#value-int-array-to-bytes), [`int_List_to_Bytes`](#value-int-list-to-bytes),
[`length_Bytes`](#value-length-bytes), [`slice_Bytes`](#value-slice-bytes),
[`starts_with_Bytes`](#value-starts-with-bytes),
[`string_to_utf8_Bytes`](#value-string-to-utf8-bytes), [`tabulate_Bytes`](#value-tabulate-bytes),
[`utf8_Bytes_to_String`](#value-utf8-bytes-to-string)

## Types

<a id="type-bytes"></a>

### `Bytes`

An immutable sequence of bytes. Like `Array`, it is indexed by `Int64`,
from 0 through `length_Bytes(bytes)` minus 1. Reading a byte gives an
`Int64` from 0 through 255, so a loop over `Bytes` never has to build an
`Int`. The `Int` conversions below say so in their names.

Reading a byte, taking the length and slicing take constant time. A result
too long for the host to hold fails like running out of memory.

```bosatsu
type Bytes
```

## Values

<a id="value-bytes-to-int-array"></a>

### `bytes_to_Int_Array`

Returns the value of each byte of `bytes`, in order. Every item is from 0
through 255, and `int_Array_to_Bytes` turns the result back into `bytes`.

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def bytes_to_Int_Array(bytes: Bytes) -> Bosatsu/Array::Array[Int]
```

<a id="value-bytes-to-int-list"></a>

### `bytes_to_Int_List`

Returns the value of each byte of `bytes`, in order. Every item is from 0
through 255, and `int_List_to_Bytes` turns the result back into `bytes`.

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def bytes_to_Int_List(bytes: Bytes) -> List[Int]
```

<a id="value-bytes-to-hex-string"></a>

### `bytes_to_hex_String`

Returns `bytes` as text, with two lowercase hex digits for each byte, high
digit first. The bytes 0, 171 and 255 give `"00abff"`. The length of the
result is twice that of `bytes`. A result too long for the host String
fails like running out of memory.

references: [`Bytes`](#type-bytes), [`String`](Predef.html#type-string)

```bosatsu
def bytes_to_hex_String(bytes: Bytes) -> String
```

<a id="value-cmp-bytes"></a>

### `cmp_Bytes`

Compares `left` with `right` one byte at a time, as unsigned numbers. The
first difference decides. If one is a prefix of the other, the shorter one
comes first.

references: [`Bytes`](#type-bytes), [`Comparison`](Predef.html#type-comparison)

```bosatsu
def cmp_Bytes(left: Bytes, right: Bytes) -> Comparison
```

<a id="value-concat-all-bytes"></a>

### `concat_all_Bytes`

Returns the bytes of every item of `chunks`, in order, as one sequence. An
empty list gives `empty_Bytes`. Joining a whole list at once is faster
than joining two chunks at a time.

references: [`Bytes`](#type-bytes), [`List`](Predef.html#type-list)

```bosatsu
def concat_all_Bytes(chunks: List[Bytes]) -> Bytes
```

<a id="value-empty-bytes"></a>

### `empty_Bytes`

The sequence with no bytes.

references: [`Bytes`](#type-bytes)

```bosatsu
empty_Bytes: Bytes
```

<a id="value-ends-with-bytes"></a>

### `ends_with_Bytes`

Returns `True` if the last bytes of `bytes` are those of `suffix`. An
empty `suffix` always matches.

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes)

```bosatsu
def ends_with_Bytes(bytes: Bytes, suffix: Bytes) -> Bool
```

<a id="value-eq-bytes"></a>

### `eq_Bytes`

Returns `True` if `left` and `right` hold the same bytes in the same
order.

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes)

```bosatsu
def eq_Bytes(left: Bytes, right: Bytes) -> Bool
```

<a id="value-foldl-bytes"></a>

### `foldl_Bytes`

Folds bytes from the first to the last.

- `bytes`: the bytes to fold.
- `init`: the starting accumulator.
- `fn`: takes the accumulator so far and the next byte, from 0 through
  255, and returns the new accumulator.

Returns the last accumulator, or `init` if `bytes` is empty.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def foldl_Bytes[a](bytes: Bytes, init: a, fn: (a, Bosatsu/Num/Int64::Int64) -> a) -> a
```

<a id="value-foldr-bytes"></a>

### `foldr_Bytes`

Folds bytes from the last to the first.

- `bytes`: the bytes to fold.
- `fn`: takes a byte, from 0 through 255, and the result for the bytes
  after it, and returns the result that includes the byte.
- `init`: the result for no bytes.

Returns the result that includes every byte, or `init` if `bytes` is
empty.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def foldr_Bytes[a](bytes: Bytes, fn: (Bosatsu/Num/Int64::Int64, a) -> a, init: a) -> a
```

<a id="value-get-bytes"></a>

### `get_Bytes`

Returns `Some` of the byte of `bytes` at `idx`, from 0 through 255, or
`None` if `idx` is out of range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-be16-bytes"></a>

### `get_be16_Bytes`

Reads two bytes starting at `idx` in big-endian order. Returns `Some`
of a number from 0 through 0xffff, or `None` unless both bytes are in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_be16_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-be16-or-bytes"></a>

### `get_be16_or_Bytes`

Reads two bytes starting at `idx` as an unsigned big-endian number.
The bytes 1 and 2 give 0x0102. Returns `default` unless both bytes are
in range. A value outside 0 through 0xffff, such as `-1i64`, marks a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_be16_or_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-be32-bytes"></a>

### `get_be32_Bytes`

Reads the four bytes of `bytes` that start at `idx` as one big-endian
number: the byte at `idx` is the most significant. Returns `Some` of a
number from 0 through 0xffffffff, or `None` if the four bytes are not all
in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_be32_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-be32-or-bytes"></a>

### `get_be32_or_Bytes`

Reads the four bytes of `bytes` that start at `idx` as one big-endian
number: the byte at `idx` is the most significant. The bytes 1, 2, 3 and 4
read at 0 give 0x01020304.

Returns a number from 0 through 0xffffffff, or `default` if the four bytes
are not all in range. A `default` outside that range, such as `-1i64`,
marks a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_be32_or_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-be64-array-bytes"></a>

### `get_be64_Array_Bytes`

Reads up to `max_words` consecutive big-endian `Int64` values starting
at byte `offset`. Each word uses eight bytes, most significant first.
Ignores a final partial word. Returns an empty array if `offset` is out
of range, fewer than eight bytes remain or `max_words` is zero or less.

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_be64_Array_Bytes(bytes: Bytes, offset: Bosatsu/Num/Int64::Int64, max_words: Bosatsu/Num/Int64::Int64) -> Bosatsu/Array::Array[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-be64-bytes"></a>

### `get_be64_Bytes`

Reads the eight bytes of `bytes` that start at `idx` as the bits of one
`Int64`, in big-endian order: the byte at `idx` is the most significant.
Returns `Some` of the number, which is negative when the most significant
byte is 128 or more, or `None` if the eight bytes are not all in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_be64_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-be64-map-bytes"></a>

### `get_be64_map_Bytes`

Reads the eight bytes of `bytes` that start at `idx` as the bits of one
`Int64`, in big-endian order: the byte at `idx` is the most significant.

- `bytes`: the bytes to read.
- `idx`: the index of the first of the eight bytes.
- `default`: called with `idx` if the eight bytes are not all in range.
- `fn`: called with the number otherwise. It is negative when the most
  significant byte is 128 or more.

Returns the result of the one function it calls. Every `Int64` is a
possible read, so no single `Int64` could mark a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_be64_map_Bytes[a](
    bytes: Bytes,
    idx: Bosatsu/Num/Int64::Int64,
    default: Bosatsu/Num/Int64::Int64 -> a,
    fn: Bosatsu/Num/Int64::Int64 -> a
) -> a
```

<a id="value-get-le16-bytes"></a>

### `get_le16_Bytes`

Reads two bytes starting at `idx` in little-endian order. Returns `Some`
of a number from 0 through 0xffff, or `None` unless both bytes are in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_le16_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-le16-or-bytes"></a>

### `get_le16_or_Bytes`

Reads two bytes starting at `idx` as an unsigned little-endian number.
The bytes 1 and 2 give 0x0201. Returns `default` unless both bytes are
in range. A value outside 0 through 0xffff, such as `-1i64`, marks a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_le16_or_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-le32-bytes"></a>

### `get_le32_Bytes`

Reads the four bytes of `bytes` that start at `idx` as one little-endian
number: the byte at `idx` is the least significant. Returns `Some` of a
number from 0 through 0xffffffff, or `None` if the four bytes are not all
in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_le32_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-le32-or-bytes"></a>

### `get_le32_or_Bytes`

Reads the four bytes of `bytes` that start at `idx` as one little-endian
number: the byte at `idx` is the least significant. The bytes 1, 2, 3 and
4 read at 0 give 0x04030201.

Returns a number from 0 through 0xffffffff, or `default` if the four bytes
are not all in range. A `default` outside that range, such as `-1i64`,
marks a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_le32_or_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-le64-array-bytes"></a>

### `get_le64_Array_Bytes`

Reads up to `max_words` consecutive little-endian `Int64` values starting
at byte `offset`. Each word uses eight bytes, least significant first.
Ignores a final partial word. Returns an empty array if `offset` is out
of range, fewer than eight bytes remain or `max_words` is zero or less.

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_le64_Array_Bytes(bytes: Bytes, offset: Bosatsu/Num/Int64::Int64, max_words: Bosatsu/Num/Int64::Int64) -> Bosatsu/Array::Array[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-le64-bytes"></a>

### `get_le64_Bytes`

Reads the eight bytes of `bytes` that start at `idx` as the bits of one
`Int64`, in little-endian order: the byte at `idx` is the least
significant. Returns `Some` of the number, which is negative when the most
significant byte is 128 or more, or `None` if the eight bytes are not all
in range.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def get_le64_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-get-le64-map-bytes"></a>

### `get_le64_map_Bytes`

Reads the eight bytes of `bytes` that start at `idx` as the bits of one
`Int64`, in little-endian order: the byte at `idx` is the least
significant.

- `bytes`: the bytes to read.
- `idx`: the index of the first of the eight bytes.
- `default`: called with `idx` if the eight bytes are not all in range.
- `fn`: called with the number otherwise. It is negative when the most
  significant byte is 128 or more.

Returns the result of the one function it calls. Every `Int64` is a
possible read, so no single `Int64` could mark a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_le64_map_Bytes[a](
    bytes: Bytes,
    idx: Bosatsu/Num/Int64::Int64,
    default: Bosatsu/Num/Int64::Int64 -> a,
    fn: Bosatsu/Num/Int64::Int64 -> a
) -> a
```

<a id="value-get-map-bytes"></a>

### `get_map_Bytes`

Reads one byte and transforms it, without building an `Option`.

- `bytes`: the bytes to read.
- `idx`: the index to read.
- `default`: called with `idx` if it is out of range.
- `fn`: called with the byte, from 0 through 255, if `idx` is in range.

Returns the result of the one function it calls.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_map_Bytes[a](
    bytes: Bytes,
    idx: Bosatsu/Num/Int64::Int64,
    default: Bosatsu/Num/Int64::Int64 -> a,
    fn: Bosatsu/Num/Int64::Int64 -> a
) -> a
```

<a id="value-get-or-bytes"></a>

### `get_or_Bytes`

Returns the byte of `bytes` at `idx`, from 0 through 255, or `default` if
`idx` is out of range. A `default` outside that range, such as `-1i64`,
marks a miss.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_or_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64, default: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-or-else-bytes"></a>

### `get_or_else_Bytes`

Returns the byte of `bytes` at `idx`, from 0 through 255, or
`default(idx)` if `idx` is out of range. `default` is called only in that
case. Use `get_or_Bytes` when the fallback is a value you already have.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def get_or_else_Bytes(
    bytes: Bytes,
    idx: Bosatsu/Num/Int64::Int64,
    default: Bosatsu/Num/Int64::Int64 -> Bosatsu/Num/Int64::Int64
) -> Bosatsu/Num/Int64::Int64
```

<a id="value-get-utf8-char-bytes"></a>

### `get_utf8_Char_Bytes`

Decodes the UTF-8 character whose encoding starts at the byte index `idx`
of `bytes`. Returns `None` if `idx` is out of range, is in the middle of a
character or starts an encoding that is invalid or cut short.
`utf8_length` from `Bosatsu/Char` tells how many bytes to skip to reach
the next character.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Char`](Predef.html#type-char), [`Option`](Predef.html#type-option)

```bosatsu
def get_utf8_Char_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Option[Char]
```

<a id="value-index-in-range-bytes"></a>

### `index_in_range_Bytes`

Returns `True` if `idx` is the index of a byte of `bytes`: at least 0 and
less than `length_Bytes(bytes)`.

references: [`Bool`](Predef.html#type-bool), [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def index_in_range_Bytes(bytes: Bytes, idx: Bosatsu/Num/Int64::Int64) -> Bool
```

<a id="value-index-of-bytes"></a>

### `index_of_Bytes`

Finds `needle` in `bytes`.

- `bytes`: the bytes to search.
- `needle`: the bytes to find.
- `start`: the first index where a match may begin. A negative `start`
  counts as 0 and one past the length counts as the length.

Returns `Some` of the smallest index at or after `start` where `needle`
begins, or `None` if there is none. An empty `needle` matches at `start`.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option)

```bosatsu
def index_of_Bytes(bytes: Bytes, needle: Bytes, start: Bosatsu/Num/Int64::Int64) -> Option[Bosatsu/Num/Int64::Int64]
```

<a id="value-int-array-to-bytes"></a>

### `int_Array_to_Bytes`

Returns one byte for each item of `ints`, in order, keeping the low eight
bits of each, as `int_List_to_Bytes` does.

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def int_Array_to_Bytes(ints: Bosatsu/Array::Array[Int]) -> Bytes
```

<a id="value-int-list-to-bytes"></a>

### `int_List_to_Bytes`

Returns one byte for each item of `ints`, in order, keeping the low eight
bits of each. For example, `[-1, 256]` encodes the two bytes 255 and 0.

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def int_List_to_Bytes(ints: List[Int]) -> Bytes
```

<a id="value-length-bytes"></a>

### `length_Bytes`

Returns the number of bytes in `bytes`, which is never negative. It takes
constant time.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def length_Bytes(bytes: Bytes) -> Bosatsu/Num/Int64::Int64
```

<a id="value-slice-bytes"></a>

### `slice_Bytes`

Returns the bytes from index `start` up to but not including `end`, in
constant time. A negative `start` counts as 0 and an `end` past the length
counts as the length. If that leaves nothing, as when `start` is not less
than `end`, the result is `empty_Bytes`.

The index `start` of `bytes` is index 0 of the result. The result shares
the storage of `bytes`, so a small slice keeps all of it in memory.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def slice_Bytes(bytes: Bytes, start: Bosatsu/Num/Int64::Int64, end: Bosatsu/Num/Int64::Int64) -> Bytes
```

<a id="value-starts-with-bytes"></a>

### `starts_with_Bytes`

Returns `True` if the first bytes of `bytes` are those of `prefix`. An
empty `prefix` always matches.

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes)

```bosatsu
def starts_with_Bytes(bytes: Bytes, prefix: Bytes) -> Bool
```

<a id="value-string-to-utf8-bytes"></a>

### `string_to_utf8_Bytes`

Returns the UTF-8 encoding of `str`, with no byte order mark added.
`utf8_Bytes_to_String` turns it back into `Some(str)`.

references: [`Bytes`](#type-bytes), [`String`](Predef.html#type-string)

```bosatsu
def string_to_utf8_Bytes(str: String) -> Bytes
```

<a id="value-tabulate-bytes"></a>

### `tabulate_Bytes`

Builds bytes from a function of the index.

- `n`: the length of the result. Zero or less gives `empty_Bytes`.
- `fn`: called once for each index from 0 through `n` minus 1, in
  increasing order. Only the low eight bits of its result are kept.

Returns the bytes `fn(0)`, `fn(1)` and so on.

references: [`Bosatsu/Num/Int64::Int64`](Num/Int64.html#type-int64), [`Bytes`](#type-bytes)

```bosatsu
def tabulate_Bytes(n: Bosatsu/Num/Int64::Int64, fn: Bosatsu/Num/Int64::Int64 -> Bosatsu/Num/Int64::Int64) -> Bytes
```

<a id="value-utf8-bytes-to-string"></a>

### `utf8_Bytes_to_String`

Decodes `bytes` as UTF-8. Returns `Some` of the string if all of `bytes`
is valid UTF-8 and `None` otherwise. Invalid bytes are never replaced or
skipped.

references: [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def utf8_Bytes_to_String(bytes: Bytes) -> Option[String]
```
