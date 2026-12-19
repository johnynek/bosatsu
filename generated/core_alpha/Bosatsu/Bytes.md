---
github.base_url=
---

# `Bosatsu/Bytes`

source code:
- [`test_workspace/Bosatsu/Bytes.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Bytes.bosatsu)

public dependencies: [`Bosatsu/Array`](Array.html)

## Index

- Types: [`Bytes`](#type-bytes)
- Values: [`bytes_to_Int_Array`](#value-bytes-to-int-array),
[`bytes_to_Int_List`](#value-bytes-to-int-list),
[`bytes_to_hex_String`](#value-bytes-to-hex-string), [`cmp_Bytes`](#value-cmp-bytes),
[`concat_all_Bytes`](#value-concat-all-bytes), [`empty_Bytes`](#value-empty-bytes),
[`ends_with_Bytes`](#value-ends-with-bytes), [`foldl_Bytes`](#value-foldl-bytes),
[`get_Bytes`](#value-get-bytes), [`get_map_Bytes`](#value-get-map-bytes),
[`get_or_Bytes`](#value-get-or-bytes), [`index_in_range_Bytes`](#value-index-in-range-bytes),
[`index_of_Bytes`](#value-index-of-bytes), [`int_Array_to_Bytes`](#value-int-array-to-bytes),
[`int_List_to_Bytes`](#value-int-list-to-bytes), [`length_Bytes`](#value-length-bytes),
[`slice_Bytes`](#value-slice-bytes), [`starts_with_Bytes`](#value-starts-with-bytes),
[`string_to_utf8_Bytes`](#value-string-to-utf8-bytes),
[`utf8_Bytes_to_String`](#value-utf8-bytes-to-string), [`utf8_Char_at`](#value-utf8-char-at)

## Types

<a id="type-bytes"></a>

### `Bytes`

```bosatsu
type Bytes
```

## Values

<a id="value-bytes-to-int-array"></a>

### `bytes_to_Int_Array`

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def bytes_to_Int_Array(bytes: Bytes) -> Bosatsu/Array::Array[Int]
```

<a id="value-bytes-to-int-list"></a>

### `bytes_to_Int_List`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def bytes_to_Int_List(bytes: Bytes) -> List[Int]
```

<a id="value-bytes-to-hex-string"></a>

### `bytes_to_hex_String`

Two lowercase hex digits per byte, high digit first. For example,
bytes_to_hex_String(int_List_to_Bytes([0, 171, 255])) is "00abff".
A result too long for the host String fails like running out of memory.

references: [`Bytes`](#type-bytes), [`String`](Predef.html#type-string)

```bosatsu
def bytes_to_hex_String(bytes: Bytes) -> String
```

<a id="value-cmp-bytes"></a>

### `cmp_Bytes`

Compare unsigned bytes lexicographically. A proper prefix sorts first.

references: [`Bytes`](#type-bytes), [`Comparison`](Predef.html#type-comparison)

```bosatsu
def cmp_Bytes(left: Bytes, right: Bytes) -> Comparison
```

<a id="value-concat-all-bytes"></a>

### `concat_all_Bytes`

references: [`Bytes`](#type-bytes), [`List`](Predef.html#type-list)

```bosatsu
def concat_all_Bytes(chunks: List[Bytes]) -> Bytes
```

<a id="value-empty-bytes"></a>

### `empty_Bytes`

references: [`Bytes`](#type-bytes)

```bosatsu
empty_Bytes: Bytes
```

<a id="value-ends-with-bytes"></a>

### `ends_with_Bytes`

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes)

```bosatsu
def ends_with_Bytes(bytes: Bytes, suffix: Bytes) -> Bool
```

<a id="value-foldl-bytes"></a>

### `foldl_Bytes`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def foldl_Bytes[a](bytes: Bytes, init: a, fn: (a, Int) -> a) -> a
```

<a id="value-get-bytes"></a>

### `get_Bytes`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def get_Bytes(bytes: Bytes, idx: Int) -> Option[Int]
```

<a id="value-get-map-bytes"></a>

### `get_map_Bytes`

On a miss, call default with the original index, even for a slice.
On a hit, call only fn with the unsigned byte.

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def get_map_Bytes[a](bytes: Bytes, idx: Int, default: Int -> a, fn: Int -> a) -> a
```

<a id="value-get-or-bytes"></a>

### `get_or_Bytes`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def get_or_Bytes(bytes: Bytes, idx: Int, default: Int -> Int) -> Int
```

<a id="value-index-in-range-bytes"></a>

### `index_in_range_Bytes`

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def index_in_range_Bytes(bytes: Bytes, idx: Int) -> Bool
```

<a id="value-index-of-bytes"></a>

### `index_of_Bytes`

Find the first occurrence at or after start. Clamp start to the range
from zero to the length inclusive. An empty needle matches there.

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def index_of_Bytes(bytes: Bytes, needle: Bytes, start: Int) -> Option[Int]
```

<a id="value-int-array-to-bytes"></a>

### `int_Array_to_Bytes`

references: [`Bosatsu/Array::Array`](Array.html#type-array), [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def int_Array_to_Bytes(ints: Bosatsu/Array::Array[Int]) -> Bytes
```

<a id="value-int-list-to-bytes"></a>

### `int_List_to_Bytes`

Keep the low eight bits of each input. For example, [-1, 256] encodes
the two bytes [255, 0]. The inverse conversions return unsigned values.

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def int_List_to_Bytes(ints: List[Int]) -> Bytes
```

<a id="value-length-bytes"></a>

### `length_Bytes`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def length_Bytes(bytes: Bytes) -> Int
```

<a id="value-slice-bytes"></a>

### `slice_Bytes`

references: [`Bytes`](#type-bytes), [`Int`](Predef.html#type-int)

```bosatsu
def slice_Bytes(bytes: Bytes, start: Int, end: Int) -> Bytes
```

<a id="value-starts-with-bytes"></a>

### `starts_with_Bytes`

references: [`Bool`](Predef.html#type-bool), [`Bytes`](#type-bytes)

```bosatsu
def starts_with_Bytes(bytes: Bytes, prefix: Bytes) -> Bool
```

<a id="value-string-to-utf8-bytes"></a>

### `string_to_utf8_Bytes`

references: [`Bytes`](#type-bytes), [`String`](Predef.html#type-string)

```bosatsu
def string_to_utf8_Bytes(str: String) -> Bytes
```

<a id="value-utf8-bytes-to-string"></a>

### `utf8_Bytes_to_String`

references: [`Bytes`](#type-bytes), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def utf8_Bytes_to_String(bytes: Bytes) -> Option[String]
```

<a id="value-utf8-char-at"></a>

### `utf8_Char_at`

references: [`Bytes`](#type-bytes), [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def utf8_Char_at(bytes: Bytes, idx: Int) -> Option[Char]
```