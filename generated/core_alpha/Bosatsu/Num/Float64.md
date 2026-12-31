---
github.base_url=
---

# `Bosatsu/Num/Float64`

source code:
- [`test_workspace/Float64.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Float64.bosatsu)

## Index

- Values: [`abs`](#value-abs), [`acos`](#value-acos), [`addf`](#value-addf), [`asin`](#value-asin),
[`atan`](#value-atan), [`atan2`](#value-atan2), [`ceil`](#value-ceil),
[`cmp_Float64`](#value-cmp-float64), [`copysign`](#value-copysign), [`cos`](#value-cos),
[`cosh`](#value-cosh), [`divf`](#value-divf), [`eq_Float64`](#value-eq-float64),
[`exp`](#value-exp), [`float32_bits_to_Float64`](#value-float32-bits-to-float64),
[`float64_Dict`](#value-float64-dict), [`float64_Set`](#value-float64-set),
[`float64_bits_to_Int`](#value-float64-bits-to-int), [`float64_to_Int`](#value-float64-to-int),
[`float64_to_String`](#value-float64-to-string),
[`float64_to_float32_bits`](#value-float64-to-float32-bits), [`floor`](#value-floor),
[`hypot`](#value-hypot), [`inf`](#value-inf), [`int_bits_to_Float64`](#value-int-bits-to-float64),
[`int_to_Float64`](#value-int-to-float64), [`is_finite`](#value-is-finite),
[`is_infinite`](#value-is-infinite), [`is_nan`](#value-is-nan), [`log`](#value-log),
[`log10`](#value-log10), [`mulf`](#value-mulf), [`neg_inf`](#value-neg-inf),
[`operator *`](#value-operator-2a), [`operator +`](#value-operator-2b),
[`operator -`](#value-operator-2d), [`operator /`](#value-operator-2f), [`pow`](#value-pow),
[`sin`](#value-sin), [`sinh`](#value-sinh), [`sqrt`](#value-sqrt),
[`string_to_Float64`](#value-string-to-float64), [`subf`](#value-subf), [`tan`](#value-tan),
[`tanh`](#value-tanh)

## Values

<a id="value-abs"></a>

### `abs`

Returns the absolute value of `x`: `x` with its sign removed. `abs(-0.0)`
is `0.0`, `abs(-∞)` is `∞` and `abs(.NaN)` is `.NaN`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def abs(x: Float64) -> Float64
```

<a id="value-acos"></a>

### `acos`

Returns the arc cosine of `x`: the angle in radians, from 0 through π,
whose cosine is `x`. Returns `.NaN` if `x` is less than -1 or greater than
1.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def acos(x: Float64) -> Float64
```

<a id="value-addf"></a>

### `addf`

Returns the floating-point sum of `a` and `b`, rounded to the nearest
`Float64`. This is `addf` from Predef.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def addf(a: Float64, b: Float64) -> Float64
```

<a id="value-asin"></a>

### `asin`

Returns the arc sine of `x`: the angle in radians, from -π/2 through π/2,
whose sine is `x`. Returns `.NaN` if `x` is less than -1 or greater than
1.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def asin(x: Float64) -> Float64
```

<a id="value-atan"></a>

### `atan`

Returns the arc tangent of `x`: the angle in radians, from -π/2 through
π/2, whose tangent is `x`. Use `atan2` to get the angle of a point.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def atan(x: Float64) -> Float64
```

<a id="value-atan2"></a>

### `atan2`

Returns the angle in radians, from -π through π, between the positive x
axis and the point `(x, y)`. Note that `y` is the first argument. The
signs of `y` and `x` select the quadrant, so `atan2(1.0, 1.0)` is π/4 and
`atan2(-1.0, -1.0)` is -3π/4.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def atan2(y: Float64, x: Float64) -> Float64
```

<a id="value-ceil"></a>

### `ceil`

Returns the smallest integer that is not less than `x`, as a `Float64`:
`ceil(1.2)` is `2.0` and `ceil(-1.2)` is `-1.0`. NaN and the infinities
are returned unchanged.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def ceil(x: Float64) -> Float64
```

<a id="value-cmp-float64"></a>

### `cmp_Float64`

Compares `a` with `b` in a total order, so it can sort values and order a
`Dict`. All NaN values are equal and come before every other value, and
`-0.0` equals `0.0`. This is `cmp_Float64` from Predef.

references: [`Comparison`](../Predef.html#type-comparison), [`Float64`](../Predef.html#type-float64)

```bosatsu
def cmp_Float64(a: Float64, b: Float64) -> Comparison
```

<a id="value-copysign"></a>

### `copysign`

Returns a number with the magnitude of `x` and the sign of `sign`. The
sign of a zero counts, so `copysign(3.0, -0.0)` is `-3.0`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def copysign(x: Float64, sign: Float64) -> Float64
```

<a id="value-cos"></a>

### `cos`

Returns the cosine of the angle `x`, which is in radians. The result is
from -1 through 1, or `.NaN` if `x` is NaN or an infinity.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def cos(x: Float64) -> Float64
```

<a id="value-cosh"></a>

### `cosh`

Returns the hyperbolic cosine of `x`, which is `(exp(x) + exp(-x)) / 2`.
The result is at least 1, or `.NaN` if `x` is NaN. It is `∞` if the exact
result is too large for a `Float64`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def cosh(x: Float64) -> Float64
```

<a id="value-divf"></a>

### `divf`

Returns `a` divided by `b` in floating point, rounded to the nearest
`Float64`. Dividing by `0.0` gives `∞`, `-∞` or `.NaN`, as IEEE 754
requires. This is `divf` from Predef.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def divf(a: Float64, b: Float64) -> Float64
```

<a id="value-eq-float64"></a>

### `eq_Float64`

Returns `True` if `a` and `b` are equal in the order of `cmp_Float64`. So
`-0.0` equals `0.0`, and unlike in IEEE 754 all NaN values are equal. This
is `eq_Float64` from Predef.

references: [`Bool`](../Predef.html#type-bool), [`Float64`](../Predef.html#type-float64)

```bosatsu
def eq_Float64(a: Float64, b: Float64) -> Bool
```

<a id="value-exp"></a>

### `exp`

Returns e to the power `x`. The result is never negative. It is `∞` if the
exact result is too large for a `Float64` and `0.0` if it is too small.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def exp(x: Float64) -> Float64
```

<a id="value-float32-bits-to-float64"></a>

### `float32_bits_to_Float64`

Returns the number whose IEEE 754 binary32 form is the low 32 bits of `x`.
Higher bits of `x` are ignored. Every binary32 number is also a `Float64`,
so nothing is rounded. The result does not depend on the byte order of the
machine.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int)

```bosatsu
def float32_bits_to_Float64(x: Int) -> Float64
```

<a id="value-float64-dict"></a>

### `float64_Dict`

An empty dictionary with `Float64` keys, ordered by `cmp_Float64`. All NaN
values are one key, and so are `-0.0` and `0.0`.

references: [`Dict`](../Predef.html#type-dict), [`Float64`](../Predef.html#type-float64)

```bosatsu
float64_Dict: forall a: *. Dict[Float64, a]
```

<a id="value-float64-set"></a>

### `float64_Set`

An empty set of `Float64` items, ordered by `cmp_Float64`. All NaN values
are one item, and so are `-0.0` and `0.0`.

references: [`Float64`](../Predef.html#type-float64), [`Set`](../Predef.html#type-set)

```bosatsu
float64_Set: Set[Float64]
```

<a id="value-float64-bits-to-int"></a>

### `float64_bits_to_Int`

Returns the 64 bits of the IEEE 754 binary64 form of `x` as an unsigned
number, from 0 through 2^64 - 1. Bit 63, the highest, is the sign.
`int_bits_to_Float64` converts back.

This is about bits and not about bytes, so the result does not depend on
the byte order of the machine. `float64_bits_to_Int64` in
`Bosatsu/Num/Int64` returns the same bits as an `Int64`.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int)

```bosatsu
def float64_bits_to_Int(x: Float64) -> Int
```

<a id="value-float64-to-int"></a>

### `float64_to_Int`

Returns `Some` of the integer nearest to `f`, or `None` if `f` is NaN or
an infinity. A tie goes to the even integer: 2.5 gives 2 and 3.5 gives 4.
To round down or up, apply `floor` or `ceil` first.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def float64_to_Int(f: Float64) -> Option[Int]
```

<a id="value-float64-to-string"></a>

### `float64_to_String`

Returns `x` as decimal text. `string_to_Float64` turns the text back into
the same number.

A finite number always has a decimal point or an exponent, so `1.0` never
prints as `1`. The number of digits can differ between backends, so do not
compare the text to test for equality. The infinities print as `∞` and
`-∞`. NaN prints as `NaN:0x` and the 16 hex digits of its bits.

references: [`Float64`](../Predef.html#type-float64), [`String`](../Predef.html#type-string)

```bosatsu
def float64_to_String(x: Float64) -> String
```

<a id="value-float64-to-float32-bits"></a>

### `float64_to_float32_bits`

Rounds `x` to the nearest binary32 number and returns the 32 bits of its
IEEE 754 form as an unsigned number, from 0 through 2^32 - 1. A finite `x`
too large for binary32 rounds to the infinity of the same sign. The result
does not depend on the byte order of the machine.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int)

```bosatsu
def float64_to_float32_bits(x: Float64) -> Int
```

<a id="value-floor"></a>

### `floor`

Returns the largest integer that is not greater than `x`, as a `Float64`:
`floor(1.8)` is `1.0` and `floor(-1.2)` is `-2.0`. NaN and the infinities
are returned unchanged.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def floor(x: Float64) -> Float64
```

<a id="value-hypot"></a>

### `hypot`

Returns the square root of `x * x + y * y`, which is the length of the
vector `(x, y)`. It avoids the overflow that computing the squares could
cause. The result is never negative, and it is `∞` if either argument is
an infinity, even if the other is NaN.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def hypot(x: Float64, y: Float64) -> Float64
```

<a id="value-inf"></a>

### `inf`

Positive infinity, which is also written `∞`. It is greater than every
other `Float64`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
inf: Float64
```

<a id="value-int-bits-to-float64"></a>

### `int_bits_to_Float64`

Returns the number whose IEEE 754 binary64 form is the low 64 bits of
`int`. Higher bits are ignored. It is the inverse of
`float64_bits_to_Int`, except that a platform may change the bits of a
NaN.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int)

```bosatsu
def int_bits_to_Float64(int: Int) -> Float64
```

<a id="value-int-to-float64"></a>

### `int_to_Float64`

Returns the `Float64` nearest to `i`, with ties going to the one whose
last bit is 0. It is exact if the absolute value of `i` is at most 2^53.
An `i` too large for a `Float64` gives `∞` or `-∞`.

references: [`Float64`](../Predef.html#type-float64), [`Int`](../Predef.html#type-int)

```bosatsu
def int_to_Float64(i: Int) -> Float64
```

<a id="value-is-finite"></a>

### `is_finite`

Returns `True` if `x` is neither NaN nor an infinity.

references: [`Bool`](../Predef.html#type-bool), [`Float64`](../Predef.html#type-float64)

```bosatsu
def is_finite(x: Float64) -> Bool
```

<a id="value-is-infinite"></a>

### `is_infinite`

Returns `True` if `x` is `∞` or `-∞`.

references: [`Bool`](../Predef.html#type-bool), [`Float64`](../Predef.html#type-float64)

```bosatsu
def is_infinite(x: Float64) -> Bool
```

<a id="value-is-nan"></a>

### `is_nan`

Returns `True` if `x` is not-a-number. All NaN values are equal in
`eq_Float64`, so this is `eq_Float64(x, .NaN)`.

references: [`Bool`](../Predef.html#type-bool), [`Float64`](../Predef.html#type-float64)

```bosatsu
def is_nan(x: Float64) -> Bool
```

<a id="value-log"></a>

### `log`

Returns the natural logarithm of `x`. Returns `-∞` if `x` is zero and
`.NaN` if `x` is negative.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def log(x: Float64) -> Float64
```

<a id="value-log10"></a>

### `log10`

Returns the base-10 logarithm of `x`. Returns `-∞` if `x` is zero and
`.NaN` if `x` is negative.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def log10(x: Float64) -> Float64
```

<a id="value-mulf"></a>

### `mulf`

Returns the floating-point product of `a` and `b`, rounded to the nearest
`Float64`. This is `mulf` from Predef.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def mulf(a: Float64, b: Float64) -> Float64
```

<a id="value-neg-inf"></a>

### `neg_inf`

Negative infinity, which is also written `-∞`. It is less than every other
`Float64` except NaN, which `cmp_Float64` puts first.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
neg_inf: Float64
```

<a id="value-operator-2a"></a>

### `operator *`

Returns `mulf(a, b)`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def operator *(a: Float64, b: Float64) -> Float64
```

<a id="value-operator-2b"></a>

### `operator +` <!-- value-operator-2b -->

Returns `addf(a, b)`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def operator +(a: Float64, b: Float64) -> Float64
```

<a id="value-operator-2d"></a>

### `operator -` <!-- value-operator-2d -->

Returns `subf(a, b)`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def operator -(a: Float64, b: Float64) -> Float64
```

<a id="value-operator-2f"></a>

### `operator /` <!-- value-operator-2f -->

Returns `divf(a, b)`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def operator /(a: Float64, b: Float64) -> Float64
```

<a id="value-pow"></a>

### `pow`

Returns `x` to the power `y`. A negative finite `x` with a finite `y` that
is not an integer gives `.NaN`.

It follows C99 (IEEE 754) on every backend: `pow(1.0, y)` is `1.0` for
every `y`, `.NaN` and `±∞` included, `pow(-1.0, ±∞)` is `1.0`, and
`pow(x, 0.0)` is `1.0` for every `x`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def pow(x: Float64, y: Float64) -> Float64
```

<a id="value-sin"></a>

### `sin`

Returns the sine of the angle `x`, which is in radians. The result is from
-1 through 1, or `.NaN` if `x` is NaN or an infinity.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def sin(x: Float64) -> Float64
```

<a id="value-sinh"></a>

### `sinh`

Returns the hyperbolic sine of `x`, which is `(exp(x) - exp(-x)) / 2`. It
is an infinity if the exact result is too large for a `Float64`.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def sinh(x: Float64) -> Float64
```

<a id="value-sqrt"></a>

### `sqrt`

Returns the square root of `x`, rounded to the nearest `Float64`. Returns
`.NaN` if `x` is less than zero.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def sqrt(x: Float64) -> Float64
```

<a id="value-string-to-float64"></a>

### `string_to_Float64`

Reads all of `s` as a decimal number, such as `"12"`, `"-1.5"` or
`"6.02e23"`. Returns `Some` of the nearest `Float64`, or `None` if `s` is
not a number. A number too large for a `Float64` gives an infinity.

An underscore between digits is ignored, as in a literal. It also reads
everything `float64_to_String` returns, and `NaN`, `.NaN`, `Infinity` and
`∞`. Whether it accepts spaces around the number or other host spellings
depends on the backend.

references: [`Float64`](../Predef.html#type-float64), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def string_to_Float64(s: String) -> Option[Float64]
```

<a id="value-subf"></a>

### `subf`

Returns `a` minus `b` in floating point, rounded to the nearest `Float64`.
This is `subf` from Predef.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def subf(a: Float64, b: Float64) -> Float64
```

<a id="value-tan"></a>

### `tan`

Returns the tangent of the angle `x`, which is in radians. Returns `.NaN`
if `x` is NaN or an infinity.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def tan(x: Float64) -> Float64
```

<a id="value-tanh"></a>

### `tanh`

Returns the hyperbolic tangent of `x`, which is `sinh(x) / cosh(x)`. The
result is from -1 through 1, or `.NaN` if `x` is NaN.

references: [`Float64`](../Predef.html#type-float64)

```bosatsu
def tanh(x: Float64) -> Float64
```
