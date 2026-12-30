---
github.base_url=
---

# `Bosatsu/Char`

source code:
- [`test_workspace/Char.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Char.bosatsu)

## Index

- Values: [`char_Dict`](#value-char-dict), [`char_List_to_Int_List`](#value-char-list-to-int-list),
[`char_Set`](#value-char-set), [`char_to_Int`](#value-char-to-int), [`cmp_Char`](#value-cmp-char),
[`code_point_List_to_String`](#value-code-point-list-to-string),
[`eq_ignore_ascii_case`](#value-eq-ignore-ascii-case), [`from_digit`](#value-from-digit),
[`int_List_to_Char_List`](#value-int-list-to-char-list), [`int_to_Char`](#value-int-to-char),
[`is_ascii`](#value-is-ascii), [`is_ascii_alnum`](#value-is-ascii-alnum),
[`is_ascii_alpha`](#value-is-ascii-alpha), [`is_ascii_control`](#value-is-ascii-control),
[`is_ascii_digit`](#value-is-ascii-digit), [`is_ascii_hex`](#value-is-ascii-hex),
[`is_ascii_lower`](#value-is-ascii-lower), [`is_ascii_punctuation`](#value-is-ascii-punctuation),
[`is_ascii_upper`](#value-is-ascii-upper), [`is_ascii_whitespace`](#value-is-ascii-whitespace),
[`is_scalar_value`](#value-is-scalar-value), [`last_String`](#value-last-string),
[`max_value_Char`](#value-max-value-char), [`range_Char`](#value-range-char),
[`string_to_Char`](#value-string-to-char), [`string_to_Char_List`](#value-string-to-char-list),
[`string_to_code_point_List`](#value-string-to-code-point-list),
[`to_ascii_lower`](#value-to-ascii-lower), [`to_ascii_upper`](#value-to-ascii-upper),
[`to_digit`](#value-to-digit), [`utf8_length`](#value-utf8-length)

## Values

<a id="value-char-dict"></a>

### `char_Dict`

An empty dictionary with `Char` keys, ordered by code point.

references: [`Char`](Predef.html#type-char), [`Dict`](Predef.html#type-dict)

```bosatsu
char_Dict: forall a: *. Dict[Char, a]
```

<a id="value-char-list-to-int-list"></a>

### `char_List_to_Int_List`

Returns the Unicode code point of each character in `chars`, in order.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list)

```bosatsu
def char_List_to_Int_List(chars: List[Char]) -> List[Int]
```

<a id="value-char-set"></a>

### `char_Set`

An empty set of `Char` items, ordered by code point.

references: [`Char`](Predef.html#type-char), [`Set`](Predef.html#type-set)

```bosatsu
char_Set: Set[Char]
```

<a id="value-char-to-int"></a>

### `char_to_Int`

Returns the Unicode code point of `c`. This is `char_to_Int` from Predef.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int)

```bosatsu
def char_to_Int(c: Char) -> Int
```

<a id="value-cmp-char"></a>

### `cmp_Char`

Compares `a` with `b` by Unicode code point. This is `cmp_Char` from
Predef.

references: [`Char`](Predef.html#type-char), [`Comparison`](Predef.html#type-comparison)

```bosatsu
def cmp_Char(a: Char, b: Char) -> Comparison
```

<a id="value-code-point-list-to-string"></a>

### `code_point_List_to_String`

Returns `Some` of the string whose characters have the Unicode code points
in `code_points`, in order. Returns `None` if any item is not a code point
that `int_to_Char` accepts.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def code_point_List_to_String(code_points: List[Int]) -> Option[String]
```

<a id="value-eq-ignore-ascii-case"></a>

### `eq_ignore_ascii_case`

Returns `True` if `left` and `right` are the same character, or are the
same ASCII letter in different cases. Case still matters for letters that
are not ASCII.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def eq_ignore_ascii_case(left: Char, right: Char) -> Bool
```

<a id="value-from-digit"></a>

### `from_digit`

Returns `Some` of the character for `digit` in base `radix`, using
lowercase letters for 10 through 35. Returns `None` if `digit` is negative
or not less than `radix`, or if `radix` is not from 2 through 36.
`to_digit` with the same `radix` turns the character back into `digit`.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def from_digit(digit: Int, radix: Int) -> Option[Char]
```

<a id="value-int-list-to-char-list"></a>

### `int_List_to_Char_List`

Converts each Unicode code point in `code_points` to its character.
Returns `Some` of a list of the same length, or `None` if any item is not
a code point that `int_to_Char` accepts.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`Option`](Predef.html#type-option)

```bosatsu
def int_List_to_Char_List(code_points: List[Int]) -> Option[List[Char]]
```

<a id="value-int-to-char"></a>

### `int_to_Char`

Returns `Some` of the character with Unicode code point `code_point`, or
`None` if `is_scalar_value(code_point)` is `False`. This is `int_to_Char`
from Predef.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def int_to_Char(code_point: Int) -> Option[Char]
```

<a id="value-is-ascii"></a>

### `is_ascii`

Returns `True` if `c` is an ASCII character, with a code point from 0
through 127.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii(c: Char) -> Bool
```

<a id="value-is-ascii-alnum"></a>

### `is_ascii_alnum`

Returns `True` if `c` is an ASCII letter or digit.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_alnum(c: Char) -> Bool
```

<a id="value-is-ascii-alpha"></a>

### `is_ascii_alpha`

Returns `True` if `c` is an ASCII letter, in either case.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_alpha(c: Char) -> Bool
```

<a id="value-is-ascii-control"></a>

### `is_ascii_control`

Returns `True` if `c` is an ASCII control character, with a code point
from 0 through 31 or equal to 127. That includes tab and line feed.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_control(c: Char) -> Bool
```

<a id="value-is-ascii-digit"></a>

### `is_ascii_digit`

Returns `True` if `c` is one of the ASCII digits `0` through `9`.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_digit(c: Char) -> Bool
```

<a id="value-is-ascii-hex"></a>

### `is_ascii_hex`

Returns `True` if `c` is an ASCII hexadecimal digit: `0` through `9`, `a`
through `f` or `A` through `F`.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_hex(c: Char) -> Bool
```

<a id="value-is-ascii-lower"></a>

### `is_ascii_lower`

Returns `True` if `c` is one of the lowercase ASCII letters `a` through
`z`.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_lower(c: Char) -> Bool
```

<a id="value-is-ascii-punctuation"></a>

### `is_ascii_punctuation`

Returns `True` if `c` is an ASCII character that prints and is not a
space, a letter or a digit. That includes symbols such as `$` and `+`.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_punctuation(c: Char) -> Bool
```

<a id="value-is-ascii-upper"></a>

### `is_ascii_upper`

Returns `True` if `c` is one of the uppercase ASCII letters `A` through
`Z`.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_upper(c: Char) -> Bool
```

<a id="value-is-ascii-whitespace"></a>

### `is_ascii_whitespace`

Returns `True` if `c` is a space or one of the ASCII characters with code
points 9 through 13: tab, line feed, vertical tab, form feed and carriage
return.

references: [`Bool`](Predef.html#type-bool), [`Char`](Predef.html#type-char)

```bosatsu
def is_ascii_whitespace(c: Char) -> Bool
```

<a id="value-is-scalar-value"></a>

### `is_scalar_value`

Returns `True` if `code_point` is a Unicode scalar value, which is the
code point of some `Char`. Those are the integers from 0 through 0x10FFFF
except the UTF-16 surrogates, 0xD800 through 0xDFFF.

references: [`Bool`](Predef.html#type-bool), [`Int`](Predef.html#type-int)

```bosatsu
def is_scalar_value(code_point: Int) -> Bool
```

<a id="value-last-string"></a>

### `last_String`

Returns `Some` of the last character of `s`, or `None` if `s` is empty.

references: [`Char`](Predef.html#type-char), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def last_String(s: String) -> Option[Char]
```

<a id="value-max-value-char"></a>

### `max_value_Char`

The character with the greatest code point, 0x10FFFF.

references: [`Char`](Predef.html#type-char)

```bosatsu
max_value_Char: Char
```

<a id="value-range-char"></a>

### `range_Char`

Returns the characters from `start` up to but not including `end`, ordered
by code point: `range_Char(.'a', .'d')` is `[.'a', .'b', .'c']`. Returns
`[]` if `start` is not before `end`. The result skips the surrogate code
points, which are not characters.

references: [`Char`](Predef.html#type-char), [`List`](Predef.html#type-list)

```bosatsu
def range_Char(start: Char, end: Char) -> List[Char]
```

<a id="value-string-to-char"></a>

### `string_to_Char`

Returns `Some` of the only character of `s`, or `None` if `s` is empty or
has more than one.

references: [`Char`](Predef.html#type-char), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def string_to_Char(s: String) -> Option[Char]
```

<a id="value-string-to-char-list"></a>

### `string_to_Char_List`

Returns the characters of `s`, in order. The length of the result is
`length_String(s)`, and `char_List_to_String` turns it back into `s`.

references: [`Char`](Predef.html#type-char), [`List`](Predef.html#type-list), [`String`](Predef.html#type-string)

```bosatsu
def string_to_Char_List(s: String) -> List[Char]
```

<a id="value-string-to-code-point-list"></a>

### `string_to_code_point_List`

Returns the Unicode code point of each character of `s`, in order.
`code_point_List_to_String` turns the result back into `Some(s)`.

references: [`Int`](Predef.html#type-int), [`List`](Predef.html#type-list), [`String`](Predef.html#type-string)

```bosatsu
def string_to_code_point_List(s: String) -> List[Int]
```

<a id="value-to-ascii-lower"></a>

### `to_ascii_lower`

Returns the lowercase form of `c` if it is one of `A` through `Z`. Returns
any other character unchanged, including letters that are not ASCII.

references: [`Char`](Predef.html#type-char)

```bosatsu
def to_ascii_lower(c: Char) -> Char
```

<a id="value-to-ascii-upper"></a>

### `to_ascii_upper`

Returns the uppercase form of `c` if it is one of `a` through `z`. Returns
any other character unchanged, including letters that are not ASCII.

references: [`Char`](Predef.html#type-char)

```bosatsu
def to_ascii_upper(c: Char) -> Char
```

<a id="value-to-digit"></a>

### `to_digit`

Reads `c` as one digit in base `radix`. The letters `a` through `z`, in
either case, stand for 10 through 35.

Returns `Some` of the value of the digit, which is at least 0 and less
than `radix`. Returns `None` if `c` is not a digit in that base or if
`radix` is not from 2 through 36.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int), [`Option`](Predef.html#type-option)

```bosatsu
def to_digit(c: Char, radix: Int) -> Option[Int]
```

<a id="value-utf8-length"></a>

### `utf8_length`

Returns the number of bytes in the UTF-8 encoding of `c`, from 1 through
4.

references: [`Char`](Predef.html#type-char), [`Int`](Predef.html#type-int)

```bosatsu
def utf8_length(c: Char) -> Int
```
