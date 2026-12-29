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
[`int64_Set`](#value-int64-set), [`int64_bits_to_Float64`](#value-int64-bits-to-float64),
[`int64_to_Float64`](#value-int64-to-float64), [`int64_to_Int`](#value-int64-to-int),
[`int_low_bits_to_Int64`](#value-int-low-bits-to-int64), [`int_to_Int64`](#value-int-to-int64),
[`max_value_Int64`](#value-max-value-int64), [`min_value_Int64`](#value-min-value-int64),
[`mod_Int64`](#value-mod-int64), [`mul_Int64`](#value-mul-int64), [`not_Int64`](#value-not-int64),
[`operator &`](#value-operator-26), [`operator *`](#value-operator-2a),
[`operator +`](#value-operator-2b), [`operator -`](#value-operator-2d),
[`operator /`](#value-operator-2f), [`operator <<`](#value-operator-3c-3c),
[`operator >>`](#value-operator-3e-3e), [`operator ^`](#value-operator-5e),
[`operator |`](#value-operator-7c), [`or_Int64`](#value-or-int64),
[`popcount_Int64`](#value-popcount-int64), [`shift_left_Int64`](#value-shift-left-int64),
[`shift_right_Int64`](#value-shift-right-int64),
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

Returns the sum of `a` and `b`. It wraps on overflow:
`add_Int64(max_value_Int64, i64(1))` is `min_value_Int64`.

references: [`Int64`](#type-int64)

```bosatsu
def add_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-and-int64"></a>

### `and_Int64`

Returns the bitwise AND of `a` and `b`: a bit of the result is 1 if it is
1 in both.

references: [`Int64`](#type-int64)

```bosatsu
def and_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-cmp-int64"></a>

### `cmp_Int64`

Compares `a` with `b` as signed integers. Returns `LT` if `a < b`, `EQ` if
they are equal and `GT` if `a > b`.

references: [`Comparison`](../Predef.html#type-comparison), [`Int64`](#type-int64)

```bosatsu
def cmp_Int64(a: Int64, b: Int64) -> Comparison
```

<a id="value-div-int64"></a>

### `div_Int64`

Returns `a` divided by `b`, rounded toward negative infinity, as `div` in
Predef does for `Int`. It is total: dividing by zero gives zero. The one
quotient that does not fit, `min_value_Int64` divided by -1, wraps to
`min_value_Int64`.

For every `a` and `b`, `a` equals `b * div_Int64(a, b) + mod_Int64(a, b)`
in wrapping arithmetic.

references: [`Int64`](#type-int64)

```bosatsu
def div_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-eq-int64"></a>

### `eq_Int64`

Returns `True` if `a` and `b` are the same integer.

references: [`Bool`](../Predef.html#type-bool), [`Int64`](#type-int64)

```bosatsu
def eq_Int64(a: Int64, b: Int64) -> Bool
```

<a id="value-float64-bits-to-int64"></a>

### `float64_bits_to_Int64`

Returns the 64 bits of the IEEE 754 binary64 form of `f`. The result is
negative if the sign bit is set. `float64_bits_to_Int` in
`Bosatsu/Num/Float64` returns the same bits as an unsigned `Int`.
`int64_bits_to_Float64` converts back.

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def float64_bits_to_Int64(f: Float64) -> Int64
```

<a id="value-float64-to-int64"></a>

### `float64_to_Int64`

Returns `Some` of the integer nearest to `f`. A tie goes to the even
integer: 2.5 gives 2 and 3.5 gives 4. Returns `None` if `f` is NaN or an
infinity, or if the rounded value does not fit in an `Int64`.

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64), [`Option`](../Predef.html#type-option)

```bosatsu
def float64_to_Int64(f: Float64) -> Option[Int64]
```

<a id="value-int64-dict"></a>

### `int64_Dict`

An empty dictionary with `Int64` keys, ordered by `cmp_Int64`.

references: [`Dict`](../Predef.html#type-dict), [`Int64`](#type-int64)

```bosatsu
int64_Dict: forall a: *. Dict[Int64, a]
```

<a id="value-int64-set"></a>

### `int64_Set`

An empty set of `Int64` items, ordered by `cmp_Int64`.

references: [`Int64`](#type-int64), [`Set`](../Predef.html#type-set)

```bosatsu
int64_Set: Set[Int64]
```

<a id="value-int64-bits-to-float64"></a>

### `int64_bits_to_Float64`

Returns the number whose IEEE 754 binary64 form is `bits`. It is the
inverse of `float64_bits_to_Int64`, except that a platform may answer with
a different NaN than the one the bits describe.

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def int64_bits_to_Float64(bits: Int64) -> Float64
```

<a id="value-int64-to-float64"></a>

### `int64_to_Float64`

Returns the `Float64` nearest to `i`, with ties going to the one whose
last bit is 0. It is exact if the absolute value of `i` is at most 2^53.

references: [`Float64`](../Predef.html#type-float64), [`Int64`](#type-int64)

```bosatsu
def int64_to_Float64(i: Int64) -> Float64
```

<a id="value-int64-to-int"></a>

### `int64_to_Int`

Returns `i` as an `Int`. It is always exact.

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64)

```bosatsu
def int64_to_Int(i: Int64) -> Int
```

<a id="value-int-low-bits-to-int64"></a>

### `int_low_bits_to_Int64`

Returns the `Int64` made of the low 64 bits of `i` in two's complement. If
`i` is from -2^63 through 2^63 - 1, that is `i` itself. Any other `i`
wraps around: the result differs from it by a multiple of 2^64. Use
`int_to_Int64` to detect that case.

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64)

```bosatsu
def int_low_bits_to_Int64(i: Int) -> Int64
```

<a id="value-int-to-int64"></a>

### `int_to_Int64`

Returns `Some` of `i` as an `Int64`, or `None` if `i` is less than -2^63
or greater than 2^63 - 1.

references: [`Int`](../Predef.html#type-int), [`Int64`](#type-int64), [`Option`](../Predef.html#type-option)

```bosatsu
def int_to_Int64(i: Int) -> Option[Int64]
```

<a id="value-max-value-int64"></a>

### `max_value_Int64`

The greatest `Int64`, which is 2^63 - 1 or 9223372036854775807.

references: [`Int64`](#type-int64)

```bosatsu
max_value_Int64: Int64
```

<a id="value-min-value-int64"></a>

### `min_value_Int64`

The least `Int64`, which is -2^63 or -9223372036854775808.

references: [`Int64`](#type-int64)

```bosatsu
min_value_Int64: Int64
```

<a id="value-mod-int64"></a>

### `mod_Int64`

Returns the remainder that goes with `div_Int64(a, b)`. If `b` is not
zero, the result is either zero or has the sign of `b`, and it is closer
to zero than `b` is. It is total: if `b` is zero, the result is `a`.

references: [`Int64`](#type-int64)

```bosatsu
def mod_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-mul-int64"></a>

### `mul_Int64`

Returns the product of `a` and `b`. It wraps on overflow, which keeps the
low 64 bits of the exact product.

references: [`Int64`](#type-int64)

```bosatsu
def mul_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-not-int64"></a>

### `not_Int64`

Returns `a` with every bit flipped, which equals -1 - `a`.

references: [`Int64`](#type-int64)

```bosatsu
def not_Int64(a: Int64) -> Int64
```

<a id="value-operator-26"></a>

### `operator &`

Returns `and_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator &(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-2a"></a>

### `operator *` <!-- value-operator-2a -->

Returns `mul_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator *(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-2b"></a>

### `operator +` <!-- value-operator-2b -->

Returns `add_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator +(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-2d"></a>

### `operator -` <!-- value-operator-2d -->

Returns `sub_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator -(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-2f"></a>

### `operator /` <!-- value-operator-2f -->

Returns `div_Int64(a, b)`, which rounds toward negative infinity.

references: [`Int64`](#type-int64)

```bosatsu
def operator /(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-3c-3c"></a>

### `operator <<` <!-- value-operator-3c-3c -->

Returns `shift_left_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator <<(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-3e-3e"></a>

### `operator >>` <!-- value-operator-3e-3e -->

Returns `shift_right_Int64(a, b)`, which copies the sign bit.

references: [`Int64`](#type-int64)

```bosatsu
def operator >>(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-5e"></a>

### `operator ^` <!-- value-operator-5e -->

Returns `xor_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator ^(a: Int64, b: Int64) -> Int64
```

<a id="value-operator-7c"></a>

### `operator |` <!-- value-operator-7c -->

Returns `or_Int64(a, b)`.

references: [`Int64`](#type-int64)

```bosatsu
def operator |(a: Int64, b: Int64) -> Int64
```

<a id="value-or-int64"></a>

### `or_Int64`

Returns the bitwise OR of `a` and `b`: a bit of the result is 1 if it is 1
in at least one of them.

references: [`Int64`](#type-int64)

```bosatsu
def or_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-popcount-int64"></a>

### `popcount_Int64`

Returns the number of one bits in `a`, from 0 through 64.

references: [`Int64`](#type-int64)

```bosatsu
def popcount_Int64(a: Int64) -> Int64
```

<a id="value-shift-left-int64"></a>

### `shift_left_Int64`

Returns `a` shifted left by `n` bits. Bits shifted past bit 63 are lost
and zeros come in on the right. A shift by 64 or more gives zero. A
negative `n` shifts right by `-n`, as `shift_right_Int64` does.

references: [`Int64`](#type-int64)

```bosatsu
def shift_left_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-shift-right-int64"></a>

### `shift_right_Int64`

Returns `a` shifted right by `n` bits, copying the sign bit into the bits
that open up on the left. That is `a` divided by 2 to the power `n`,
rounded toward negative infinity. A shift by 64 or more gives zero, or -1
if `a` is negative. A negative `n` shifts left by `-n`.

references: [`Int64`](#type-int64)

```bosatsu
def shift_right_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-shift-right-unsigned-int64"></a>

### `shift_right_unsigned_Int64`

Returns `a` shifted right by `n` bits, with zeros coming in on the left.
If `n` is positive, the result is never negative. A shift by 64 or more
gives zero. A negative `n` shifts left by `-n`.

references: [`Int64`](#type-int64)

```bosatsu
def shift_right_unsigned_Int64(a: Int64, n: Int64) -> Int64
```

<a id="value-sub-int64"></a>

### `sub_Int64`

Returns `a` minus `b`. It wraps on overflow.

references: [`Int64`](#type-int64)

```bosatsu
def sub_Int64(a: Int64, b: Int64) -> Int64
```

<a id="value-xor-int64"></a>

### `xor_Int64`

Returns the bitwise XOR of `a` and `b`: a bit of the result is 1 if it is
1 in exactly one of them.

references: [`Int64`](#type-int64)

```bosatsu
def xor_Int64(a: Int64, b: Int64) -> Int64
```
