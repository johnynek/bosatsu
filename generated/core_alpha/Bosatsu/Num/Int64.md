---
github.base_url=
---

# `Bosatsu/Num/Int64`

source code:
- [`test_workspace/Int64.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Int64.bosatsu)

## Index

- Types: [`Int64`](#type-int64)
- Values: [`add_Int64`](#value-add-int64), [`and_Int64`](#value-and-int64),
[`cmp_Int64`](#value-cmp-int64), [`div_Int64`](#value-div-int64), [`eq_Int64`](#value-eq-int64),
[`float64_bits_to_Int64`](#value-float64-bits-to-int64),
[`float64_to_Int64`](#value-float64-to-int64), [`int64_Dict`](#value-int64-dict),
[`int64_bits_to_Float64`](#value-int64-bits-to-float64),
[`int64_to_Float64`](#value-int64-to-float64), [`int64_to_Int`](#value-int64-to-int),
[`int_low_bits_to_Int64`](#value-int-low-bits-to-int64), [`int_to_Int64`](#value-int-to-int64),
[`max_value_Int64`](#value-max-value-int64), [`min_value_Int64`](#value-min-value-int64),
[`mod_Int64`](#value-mod-int64), [`mul_Int64`](#value-mul-int64), [`not_Int64`](#value-not-int64),
[`operator &`](#value-operator), [`operator *`](#value-operator), [`operator +`](#value-operator),
[`operator -`](#value-operator), [`operator /`](#value-operator), [`operator <<`](#value-operator),
[`operator >>`](#value-operator), [`operator ^`](#value-operator), [`operator |`](#value-operator),
[`or_Int64`](#value-or-int64), [`popcount_Int64`](#value-popcount-int64),
[`shift_left_Int64`](#value-shift-left-int64), [`shift_right_Int64`](#value-shift-right-int64),
[`shift_right_unsigned_Int64`](#value-shift-right-unsigned-int64), [`sub_Int64`](#value-sub-int64),
[`xor_Int64`](#value-xor-int64)

## Types

<a id="type-int64"></a>

### `Int64`

A signed 64-bit integer that wraps on overflow. The C backend stores an
Int64 in one word and does arithmetic and bitwise operations on those
words without allocating. Checked conversions can allocate a Some or a
large Int, and Python boxes Int64 values.
Use Int unless you need 64-bit words, as for hashes, bit masks, float
bits and wire words, and for Array and Bytes indexes, lengths and bytes.
A loop should not convert between Int and Int64 in its body. See "Choosing
Int or Int64" in the naming guide.
There is no Int64 literal. Write int_low_bits_to_Int64(3), usually
imported as i64. The compiler replaces that call, and int_to_Int64 of a
literal, with a constant.

```bosatsu
type Int64
```

## Values

<a id="value-add-int64"></a>

### `add_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def add_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-and-int64"></a>

### `and_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def and_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-cmp-int64"></a>

### `cmp_Int64`

references: [`Comparison`](../Predef.html#type-comparison), [`Int64`](#type-int64)

```bosatsu
def cmp_Int64(a: Int64, b: Int64) -> Comparison
```

<a id="value-div-int64"></a>

### `div_Int64`

Floor division and its remainder, with the laws of div and mod_Int in
the Predef: a = b * div_Int64(a, b) + mod_Int64(a, b), in wrapping
arithmetic. A remainder that is not zero has the sign of b. Dividing by
zero gives zero, and the remainder is then a. The one quotient that does
not fit, min_value_Int64 divided by -1, wraps to min_value_Int64 with a
remainder of zero.

references: [`Int64`](#type-int64)

```bosatsu
def div_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-eq-int64"></a>

### `eq_Int64`

references: [`Bool`](../Predef.html#type-bool), [`Int64`](#type-int64)

```bosatsu
def eq_Int64(a: Int64, b: Int64) -> Bool
```

<a id="value-float64-bits-to-int64"></a>

### `float64_bits_to_Int64`

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def float64_bits_to_Int64(f: Float64) -> Int64
```

<a id="value-float64-to-int64"></a>

### `float64_to_Int64`

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64), [`Option`](../Predef.html#type-option)

```bosatsu
def float64_to_Int64(f: Float64) -> Option[Int64]
```

<a id="value-int64-dict"></a>

### `int64_Dict`

references: [`Dict`](../Predef.html#type-dict), [`Int64`](#type-int64)

```bosatsu
int64_Dict: forall a: *. Dict[Int64, a]
```

<a id="value-int64-bits-to-float64"></a>

### `int64_bits_to_Float64`

The IEEE 754 binary64 bit pattern as a word, and back.
float64_bits_to_Int in Bosatsu/Num/Float64 gives the same bits as an
unsigned Int. A round trip from bits gives the same bits back, except
that a platform may answer with a different NaN than it was given.

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def int64_bits_to_Float64(bits: Int64) -> Float64
```

<a id="value-int64-to-float64"></a>

### `int64_to_Float64`

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def int64_to_Float64(i: Int64) -> Float64
```

<a id="value-int64-to-int"></a>

### `int64_to_Int`

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64)

```bosatsu
def int64_to_Int(i: Int64) -> Int
```

<a id="value-int-low-bits-to-int64"></a>

### `int_low_bits_to_Int64`

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64)

```bosatsu
def int_low_bits_to_Int64(i: Int) -> Int64
```

<a id="value-int-to-int64"></a>

### `int_to_Int64`

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64), [`Option`](../Predef.html#type-option)

```bosatsu
def int_to_Int64(i: Int) -> Option[Int64]
```

<a id="value-max-value-int64"></a>

### `max_value_Int64`

references: [`Int64`](#type-int64)

```bosatsu
max_value_Int64: Int64
```

<a id="value-min-value-int64"></a>

### `min_value_Int64`

references: [`Int64`](#type-int64)

```bosatsu
min_value_Int64: Int64
```

<a id="value-mod-int64"></a>

### `mod_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def mod_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-mul-int64"></a>

### `mul_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def mul_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-not-int64"></a>

### `not_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def not_Int64(a: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator &`

references: [`Int64`](#type-int64)

```bosatsu
def operator &(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator *`

references: [`Int64`](#type-int64)

```bosatsu
def operator *(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator +`

references: [`Int64`](#type-int64)

```bosatsu
def operator +(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator -`

references: [`Int64`](#type-int64)

```bosatsu
def operator -(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator /`

references: [`Int64`](#type-int64)

```bosatsu
def operator /(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator <<`

references: [`Int64`](#type-int64)

```bosatsu
def operator <<(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator >>`

references: [`Int64`](#type-int64)

```bosatsu
def operator >>(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator ^`

references: [`Int64`](#type-int64)

```bosatsu
def operator ^(a: Int64, b: Int64) -> Int64
```

<a id="value-operator"></a>

### `operator |`

references: [`Int64`](#type-int64)

```bosatsu
def operator |(a: Int64, b: Int64) -> Int64
```

<a id="value-or-int64"></a>

### `or_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def or_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-popcount-int64"></a>

### `popcount_Int64`

The number of one bits, from 0 through 64.

references: [`Int64`](#type-int64)

```bosatsu
def popcount_Int64(a: Int64) -> Int64
```

<a id="value-shift-left-int64"></a>

### `shift_left_Int64`

A negative count shifts the other way. A count of 64 or more shifts out
every bit: the result is zero, or -1 when an arithmetic right shift
starts from a negative value.

references: [`Int64`](#type-int64)

```bosatsu
def shift_left_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-shift-right-int64"></a>

### `shift_right_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def shift_right_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-shift-right-unsigned-int64"></a>

### `shift_right_unsigned_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def shift_right_unsigned_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-sub-int64"></a>

### `sub_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def sub_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-xor-int64"></a>

### `xor_Int64`

references: [`Int64`](#type-int64)

```bosatsu
def xor_Int64(a: Int64, b: Int64) -> Int64
```