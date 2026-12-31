---
github.base_url=
---

# `Bosatsu/Predef`

## Index

- Types: [`Bool`](#type-bool), [`Char`](#type-char), [`Comparison`](#type-comparison),
[`Dict`](#type-dict), [`Float64`](#type-float64), [`Fn1`](#type-fn1), [`Fn2`](#type-fn2),
[`Fn3`](#type-fn3), [`Fn4`](#type-fn4), [`Fn5`](#type-fn5), [`Fn6`](#type-fn6), [`Fn7`](#type-fn7),
[`Fn8`](#type-fn8), [`Fn9`](#type-fn9), [`Fn10`](#type-fn10), [`Fn11`](#type-fn11),
[`Fn12`](#type-fn12), [`Fn13`](#type-fn13), [`Fn14`](#type-fn14), [`Fn15`](#type-fn15),
[`Fn16`](#type-fn16), [`Fn17`](#type-fn17), [`Fn18`](#type-fn18), [`Fn19`](#type-fn19),
[`Fn20`](#type-fn20), [`Fn21`](#type-fn21), [`Fn22`](#type-fn22), [`Fn23`](#type-fn23),
[`Fn24`](#type-fn24), [`Fn25`](#type-fn25), [`Fn26`](#type-fn26), [`Fn27`](#type-fn27),
[`Fn28`](#type-fn28), [`Fn29`](#type-fn29), [`Fn30`](#type-fn30), [`Fn31`](#type-fn31),
[`Fn32`](#type-fn32), [`Int`](#type-int), [`List`](#type-list), [`Option`](#type-option),
[`Order`](#type-order), [`Set`](#type-set), [`String`](#type-string), [`Test`](#type-test),
[`Tuple1`](#type-tuple1), [`Tuple2`](#type-tuple2), [`Tuple3`](#type-tuple3),
[`Tuple4`](#type-tuple4), [`Tuple5`](#type-tuple5), [`Tuple6`](#type-tuple6),
[`Tuple7`](#type-tuple7), [`Tuple8`](#type-tuple8), [`Tuple9`](#type-tuple9),
[`Tuple10`](#type-tuple10), [`Tuple11`](#type-tuple11), [`Tuple12`](#type-tuple12),
[`Tuple13`](#type-tuple13), [`Tuple14`](#type-tuple14), [`Tuple15`](#type-tuple15),
[`Tuple16`](#type-tuple16), [`Tuple17`](#type-tuple17), [`Tuple18`](#type-tuple18),
[`Tuple19`](#type-tuple19), [`Tuple20`](#type-tuple20), [`Tuple21`](#type-tuple21),
[`Tuple22`](#type-tuple22), [`Tuple23`](#type-tuple23), [`Tuple24`](#type-tuple24),
[`Tuple25`](#type-tuple25), [`Tuple26`](#type-tuple26), [`Tuple27`](#type-tuple27),
[`Tuple28`](#type-tuple28), [`Tuple29`](#type-tuple29), [`Tuple30`](#type-tuple30),
[`Tuple31`](#type-tuple31), [`Tuple32`](#type-tuple32), [`Unit`](#type-unit)
- Values: [`add`](#value-add), [`add_Dict`](#value-add-dict), [`add_Set`](#value-add-set),
[`add_all_Dict`](#value-add-all-dict), [`add_all_Set`](#value-add-all-set), [`addf`](#value-addf),
[`and`](#value-and), [`and_Int`](#value-and-int), [`build_List`](#value-build-list),
[`char_List_to_String`](#value-char-list-to-string), [`char_to_Int`](#value-char-to-int),
[`char_to_String`](#value-char-to-string), [`clear_Dict`](#value-clear-dict),
[`clear_Set`](#value-clear-set), [`cmp_Bool`](#value-cmp-bool), [`cmp_Char`](#value-cmp-char),
[`cmp_Comparison`](#value-cmp-comparison), [`cmp_Float64`](#value-cmp-float64),
[`cmp_Int`](#value-cmp-int), [`cmp_String`](#value-cmp-string), [`concat_List`](#value-concat-list),
[`concat_all_List`](#value-concat-all-list), [`concat_all_String`](#value-concat-all-string),
[`contains_Set`](#value-contains-set), [`div`](#value-div), [`divf`](#value-divf),
[`divmod`](#value-divmod), [`empty_Dict`](#value-empty-dict), [`empty_Set`](#value-empty-set),
[`eq_Bool`](#value-eq-bool), [`eq_Char`](#value-eq-char), [`eq_Comparison`](#value-eq-comparison),
[`eq_Float64`](#value-eq-float64), [`eq_Int`](#value-eq-int), [`eq_String`](#value-eq-string),
[`flat_map_List`](#value-flat-map-list), [`foldl_List`](#value-foldl-list),
[`foldr_List`](#value-foldr-list), [`gcd_Int`](#value-gcd-int), [`get_Dict`](#value-get-dict),
[`implies`](#value-implies), [`int_Dict`](#value-int-dict), [`int_Set`](#value-int-set),
[`int_to_Char`](#value-int-to-char), [`int_to_String`](#value-int-to-string),
[`items_Dict`](#value-items-dict), [`length_Dict`](#value-length-dict),
[`length_List`](#value-length-list), [`length_Set`](#value-length-set),
[`length_String`](#value-length-string), [`map_List`](#value-map-list), [`mod_Int`](#value-mod-int),
[`mul`](#value-mul), [`mulf`](#value-mulf), [`not`](#value-not), [`not_Int`](#value-not-int),
[`or`](#value-or), [`or_Int`](#value-or-int), [`partition_String`](#value-partition-string),
[`popcount_Int`](#value-popcount-int), [`range`](#value-range), [`remove_Dict`](#value-remove-dict),
[`remove_Set`](#value-remove-set), [`remove_all_Dict`](#value-remove-all-dict),
[`remove_all_Set`](#value-remove-all-set), [`replicate_List`](#value-replicate-list),
[`reverse_List`](#value-reverse-list), [`reverse_concat_List`](#value-reverse-concat-list),
[`rpartition_String`](#value-rpartition-string), [`set_to_List`](#value-set-to-list),
[`shift_left_Int`](#value-shift-left-int), [`shift_right_Int`](#value-shift-right-int),
[`string_Dict`](#value-string-dict), [`string_Order`](#value-string-order),
[`string_Set`](#value-string-set), [`string_to_Int`](#value-string-to-int), [`sub`](#value-sub),
[`subf`](#value-subf), [`tail_or_empty_String`](#value-tail-or-empty-string),
[`trace`](#value-trace), [`uncons_String`](#value-uncons-string), [`xor`](#value-xor),
[`xor_Int`](#value-xor-int)

## Types

<a id="type-bool"></a>

### `Bool`

A truth value, `False` or `True`. It is the type of the condition in `if`
and of a `matches` expression.

```bosatsu
type Bool
```

#### Constructors

- `False`
- `True`

<a id="type-char"></a>

### `Char`

One Unicode scalar value, written `.'x'`. That is any code point from 0
through 0x10FFFF except the UTF-16 surrogates, 0xD800 through 0xDFFF. A
symbol that a reader sees as one character, such as some emoji, can take
several. See `Bosatsu/Char` for more functions.

```bosatsu
type Char
```

<a id="type-comparison"></a>

### `Comparison`

How a left value compares with a right one.

- `LT`: the left value comes first.
- `EQ`: neither comes first.
- `GT`: the right value comes first.

The functions named `cmp_T` return it. Test a result with a pattern, as in
`cmp_Int(a, b) matches LT | EQ`.

```bosatsu
type Comparison
```

#### Constructors <!-- type-comparison -->

- `EQ`
- `GT`
- `LT`

<a id="type-dict"></a>

### `Dict[k, v]`

An immutable dictionary from keys of type `k` to values of type `v`.
`{"a": 1, "b": 2}` makes one with `String` keys. For other keys, start
from `empty_Dict`.

Each key appears once, and the entries are kept in the order of the
`Order` the dictionary was made with. `add_Dict`, `get_Dict` and
`remove_Dict` take time proportional to the logarithm of the number of
entries. An update returns a new dictionary that shares most of the old
one, which does not change.

`Bosatsu/Dict` has more functions, such as `keys_Dict`, `contains_Dict`
and `union_Dict`.

```bosatsu
type Dict[k: *, v: +*]
```

<a id="type-float64"></a>

### `Float64`

An IEEE 754 binary64 floating-point number. Literals have a decimal point
or an exponent, as in `1.5`. Infinity is `∞`, negative infinity is `-∞`
and not-a-number is `.NaN`. `Bosatsu/Num/Float64` has more functions,
including conversions.

```bosatsu
type Float64
```

<a id="type-fn1"></a>

### `Fn1[i0, z]`

The type of a function from one argument of type `i0` to a result of
type `z`, written `i0 -> z`.

```bosatsu
type Fn1[i0: -*, z: +*]
```

<a id="type-fn2"></a>

### `Fn2[i0, i1, z]`

The type of a function of 2 arguments with a result of type `z`,
written `(i0, i1) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn2[i0: -*, i1: -*, z: +*]
```

<a id="type-fn3"></a>

### `Fn3[i0, i1, i2, z]`

The type of a function of 3 arguments with a result of type `z`,
written `(i0, i1, i2) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn3[i0: -*, i1: -*, i2: -*, z: +*]
```

<a id="type-fn4"></a>

### `Fn4[i0, i1, i2, i3, z]`

The type of a function of 4 arguments with a result of type `z`,
written `(i0, i1, ..., i3) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn4[i0: -*, i1: -*, i2: -*, i3: -*, z: +*]
```

<a id="type-fn5"></a>

### `Fn5[i0, i1, i2, i3, i4, z]`

The type of a function of 5 arguments with a result of type `z`,
written `(i0, i1, ..., i4) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn5[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, z: +*]
```

<a id="type-fn6"></a>

### `Fn6[i0, i1, i2, i3, i4, i5, z]`

The type of a function of 6 arguments with a result of type `z`,
written `(i0, i1, ..., i5) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn6[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, i5: -*, z: +*]
```

<a id="type-fn7"></a>

### `Fn7[i0, i1, i2, i3, i4, i5, i6, z]`

The type of a function of 7 arguments with a result of type `z`,
written `(i0, i1, ..., i6) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn7[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, i5: -*, i6: -*, z: +*]
```

<a id="type-fn8"></a>

### `Fn8[i0, i1, i2, i3, i4, i5, i6, i7, z]`

The type of a function of 8 arguments with a result of type `z`,
written `(i0, i1, ..., i7) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn8[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, i5: -*, i6: -*, i7: -*, z: +*]
```

<a id="type-fn9"></a>

### `Fn9[i0, i1, i2, i3, i4, i5, i6, i7, i8, z]`

The type of a function of 9 arguments with a result of type `z`,
written `(i0, i1, ..., i8) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn9[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, i5: -*, i6: -*, i7: -*, i8: -*, z: +*]
```

<a id="type-fn10"></a>

### `Fn10[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, z]`

The type of a function of 10 arguments with a result of type `z`,
written `(i0, i1, ..., i9) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn10[i0: -*, i1: -*, i2: -*, i3: -*, i4: -*, i5: -*, i6: -*, i7: -*, i8: -*, i9: -*, z: +*]
```

<a id="type-fn11"></a>

### `Fn11[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, z]`

The type of a function of 11 arguments with a result of type `z`,
written `(i0, i1, ..., i10) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn11[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    z: +*]
```

<a id="type-fn12"></a>

### `Fn12[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, z]`

The type of a function of 12 arguments with a result of type `z`,
written `(i0, i1, ..., i11) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn12[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    z: +*]
```

<a id="type-fn13"></a>

### `Fn13[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, z]`

The type of a function of 13 arguments with a result of type `z`,
written `(i0, i1, ..., i12) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn13[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    z: +*]
```

<a id="type-fn14"></a>

### `Fn14[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, z]`

The type of a function of 14 arguments with a result of type `z`,
written `(i0, i1, ..., i13) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn14[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    z: +*]
```

<a id="type-fn15"></a>

### `Fn15[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, z]`

The type of a function of 15 arguments with a result of type `z`,
written `(i0, i1, ..., i14) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn15[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    z: +*]
```

<a id="type-fn16"></a>

### `Fn16[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, z]`

The type of a function of 16 arguments with a result of type `z`,
written `(i0, i1, ..., i15) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn16[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    z: +*]
```

<a id="type-fn17"></a>

### `Fn17[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, z]`

The type of a function of 17 arguments with a result of type `z`,
written `(i0, i1, ..., i16) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn17[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    z: +*]
```

<a id="type-fn18"></a>

### `Fn18[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, z]`

The type of a function of 18 arguments with a result of type `z`,
written `(i0, i1, ..., i17) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn18[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    z: +*]
```

<a id="type-fn19"></a>

### `Fn19[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, z]`

The type of a function of 19 arguments with a result of type `z`,
written `(i0, i1, ..., i18) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn19[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    z: +*]
```

<a id="type-fn20"></a>

### `Fn20[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, z]`

The type of a function of 20 arguments with a result of type `z`,
written `(i0, i1, ..., i19) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn20[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    z: +*]
```

<a id="type-fn21"></a>

### `Fn21[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, z]`

The type of a function of 21 arguments with a result of type `z`,
written `(i0, i1, ..., i20) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn21[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    z: +*]
```

<a id="type-fn22"></a>

### `Fn22[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, z]`

The type of a function of 22 arguments with a result of type `z`,
written `(i0, i1, ..., i21) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn22[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    z: +*]
```

<a id="type-fn23"></a>

### `Fn23[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, z]`

The type of a function of 23 arguments with a result of type `z`,
written `(i0, i1, ..., i22) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn23[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    z: +*]
```

<a id="type-fn24"></a>

### `Fn24[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, z]`

The type of a function of 24 arguments with a result of type `z`,
written `(i0, i1, ..., i23) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn24[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    z: +*]
```

<a id="type-fn25"></a>

### `Fn25[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, z]`

The type of a function of 25 arguments with a result of type `z`,
written `(i0, i1, ..., i24) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn25[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    z: +*]
```

<a id="type-fn26"></a>

### `Fn26[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, z]`

The type of a function of 26 arguments with a result of type `z`,
written `(i0, i1, ..., i25) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn26[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    z: +*]
```

<a id="type-fn27"></a>

### `Fn27[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, z]`

The type of a function of 27 arguments with a result of type `z`,
written `(i0, i1, ..., i26) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn27[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    z: +*]
```

<a id="type-fn28"></a>

### `Fn28[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, z]`

The type of a function of 28 arguments with a result of type `z`,
written `(i0, i1, ..., i27) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn28[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    i27: -*,
    z: +*]
```

<a id="type-fn29"></a>

### `Fn29[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, z]`

The type of a function of 29 arguments with a result of type `z`,
written `(i0, i1, ..., i28) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn29[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    i27: -*,
    i28: -*,
    z: +*]
```

<a id="type-fn30"></a>

### `Fn30[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, z]`

The type of a function of 30 arguments with a result of type `z`,
written `(i0, i1, ..., i29) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn30[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    i27: -*,
    i28: -*,
    i29: -*,
    z: +*]
```

<a id="type-fn31"></a>

### `Fn31[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, z]`

The type of a function of 31 arguments with a result of type `z`,
written `(i0, i1, ..., i30) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn31[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    i27: -*,
    i28: -*,
    i29: -*,
    i30: -*,
    z: +*]
```

<a id="type-fn32"></a>

### `Fn32[i0, i1, i2, i3, i4, i5, i6, i7, i8, i9, i10, i11, i12, i13, i14, i15, i16, i17, i18, i19, i20, i21, i22, i23, i24, i25, i26, i27, i28, i29, i30, i31, z]`

The type of a function of 32 arguments with a result of type `z`,
written `(i0, i1, ..., i31) -> z`. Functions have at most 32 arguments.

```bosatsu
type Fn32[i0: -*,
    i1: -*,
    i2: -*,
    i3: -*,
    i4: -*,
    i5: -*,
    i6: -*,
    i7: -*,
    i8: -*,
    i9: -*,
    i10: -*,
    i11: -*,
    i12: -*,
    i13: -*,
    i14: -*,
    i15: -*,
    i16: -*,
    i17: -*,
    i18: -*,
    i19: -*,
    i20: -*,
    i21: -*,
    i22: -*,
    i23: -*,
    i24: -*,
    i25: -*,
    i26: -*,
    i27: -*,
    i28: -*,
    i29: -*,
    i30: -*,
    i31: -*,
    z: +*]
```

<a id="type-int"></a>

### `Int`

An integer of any size. Arithmetic is exact and never overflows. Write
literals in decimal, as in `42` and `-7`, or in base 16, 8 or 2, as in
`0xff`, `0o17` and `0b101`. An underscore between digits is ignored, as in
`1_000_000`. For 64-bit words that wrap, see `Bosatsu/Num/Int64`.

```bosatsu
type Int
```

<a id="type-list"></a>

### `List[a]`

An immutable linked list, written `[]` or `[a, b, c]`.

- `EmptyList`: the list with no items, also written `[]`.
- `NonEmptyList(head, tail)`: the first item and the list of the items
  after it, also written `[head, *tail]`.

Adding an item to the front takes constant time and shares the old list.
Reaching an item or the end takes time proportional to its position. Use
`Bosatsu/Array` for fast access by index and `Bosatsu/List` for more
functions on lists.

```bosatsu
type List[a: +*]
```

#### Constructors <!-- type-list -->

- `EmptyList`
- `NonEmptyList(head: a, tail: List[a])`

<a id="type-option"></a>

### `Option[a]`

A value that may be missing. It is the usual result of a lookup or a
conversion that can fail.

- `None`: there is no value.
- `Some(v)`: the value `v`.

`Bosatsu/Option` has functions to transform and combine options.

```bosatsu
type Option[a: +*]
```

#### Constructors <!-- type-option -->

- `None`
- `Some(v: a)`

<a id="type-order"></a>

### `Order[a]`

A way to order values of type `a`, used to build a `Dict` or a `Set`.
`to_Fn(left, right)` compares two values, as `cmp_Int` does.

The function must be a total order. Swapping its arguments swaps `LT` and
`GT`, a value compares `EQ` with itself, and if `x` is not after `y` and
`y` is not after `z`, then `x` is not after `z`. The compiler cannot check
this, and a `Dict` or `Set` built with any other function can lose its
keys or items.

```bosatsu
type Order[a: -*]
```

#### Constructors <!-- type-order -->

- `Order(to_Fn: (a, a) -> Comparison)`

<a id="type-set"></a>

### `Set[a]`

An immutable set of items of type `a`. `{"a", "b"}` makes one with
`String` items. For other items, end the literal with a set to start
from, as in `{1, 2, ..int_Set}`, or call `empty_Set`.

Each item appears once, and the items are kept in the order of the
`Order` the set was made with. Two items that the order says are `EQ` are
the same item, so the set holds only one of them. `add_Set`, `remove_Set`
and `contains_Set` take time proportional to the logarithm of the number
of items. An update returns a new set that shares most of the old one,
which does not change.

`Bosatsu/Set` has functions that take two sets, such as `union_Set`.

```bosatsu
type Set[a: *]
```

<a id="type-string"></a>

### `String`

An immutable sequence of Unicode characters, written `"hello"`.
`"${name}"` inside a string inserts the `String` called `name`, and
`"$.{c}"` inserts the `Char` called `c`. The same forms work in patterns.

Strings are measured in `Char` values, not in bytes. For UTF-8 bytes, see
`Bosatsu/Bytes`.

```bosatsu
type String
```

<a id="type-test"></a>

### `Test`

A test result, or a named group of them. `bosatsu test` runs the last
top-level `Test` in a package.

- `Assertion(value, message)`: one check. It passes if `value` is `True`.
  `message` says what was checked and is shown if it fails.
- `TestSuite(name, tests)`: a group that passes if everything in `tests`
  passes.

For a test that needs effects, use `ProgTest` from `Bosatsu/Prog`.

```bosatsu
type Test
```

#### Constructors <!-- type-test -->

- `Assertion(value: Bool, message: String)`
- `TestSuite(name: String, tests: List[Test])`

<a id="type-tuple1"></a>

### `Tuple1[a]`

A tuple of one item, written `(item1,)`.

```bosatsu
type Tuple1[a: +*]
```

#### Constructors <!-- type-tuple1 -->

- `Tuple1(item1: a)`

<a id="type-tuple2"></a>

### `Tuple2[a, b]`

A tuple of 2 items, written `(item1, item2)`. Match on it with the same
syntax, as in `(a, b) = pair`. Predef has tuples of up to 32 items.

```bosatsu
type Tuple2[a: +*, b: +*]
```

#### Constructors <!-- type-tuple2 -->

- `Tuple2(item1: a, item2: b)`

<a id="type-tuple3"></a>

### `Tuple3[a, b, c]`

A tuple of 3 items, written `(item1, item2, item3)`.

```bosatsu
type Tuple3[a: +*, b: +*, c: +*]
```

#### Constructors <!-- type-tuple3 -->

- `Tuple3(item1: a, item2: b, item3: c)`

<a id="type-tuple4"></a>

### `Tuple4[a, b, c, d]`

A tuple of 4 items, written `(item1, item2, ..., item4)`.

```bosatsu
type Tuple4[a: +*, b: +*, c: +*, d: +*]
```

#### Constructors <!-- type-tuple4 -->

- `Tuple4(item1: a, item2: b, item3: c, item4: d)`

<a id="type-tuple5"></a>

### `Tuple5[a, b, c, d, e]`

A tuple of 5 items, written `(item1, item2, ..., item5)`.

```bosatsu
type Tuple5[a: +*, b: +*, c: +*, d: +*, e: +*]
```

#### Constructors <!-- type-tuple5 -->

- `Tuple5(item1: a, item2: b, item3: c, item4: d, item5: e)`

<a id="type-tuple6"></a>

### `Tuple6[a, b, c, d, e, f]`

A tuple of 6 items, written `(item1, item2, ..., item6)`.

```bosatsu
type Tuple6[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*]
```

#### Constructors <!-- type-tuple6 -->

- `Tuple6(item1: a, item2: b, item3: c, item4: d, item5: e, item6: f)`

<a id="type-tuple7"></a>

### `Tuple7[a, b, c, d, e, f, g]`

A tuple of 7 items, written `(item1, item2, ..., item7)`.

```bosatsu
type Tuple7[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*]
```

#### Constructors <!-- type-tuple7 -->

- `Tuple7(item1: a, item2: b, item3: c, item4: d, item5: e, item6: f, item7: g)`

<a id="type-tuple8"></a>

### `Tuple8[a, b, c, d, e, f, g, h]`

A tuple of 8 items, written `(item1, item2, ..., item8)`.

```bosatsu
type Tuple8[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*, h: +*]
```

#### Constructors <!-- type-tuple8 -->

- `Tuple8(item1: a, item2: b, item3: c, item4: d, item5: e, item6: f, item7: g, item8: h)`

<a id="type-tuple9"></a>

### `Tuple9[a, b, c, d, e, f, g, h, i]`

A tuple of 9 items, written `(item1, item2, ..., item9)`.

```bosatsu
type Tuple9[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*, h: +*, i: +*]
```

#### Constructors <!-- type-tuple9 -->

- `Tuple9(item1: a, item2: b, item3: c, item4: d, item5: e, item6: f, item7: g, item8: h, item9: i)`

<a id="type-tuple10"></a>

### `Tuple10[a, b, c, d, e, f, g, h, i, j]`

A tuple of 10 items, written `(item1, item2, ..., item10)`.

```bosatsu
type Tuple10[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*, h: +*, i: +*, j: +*]
```

#### Constructors <!-- type-tuple10 -->

- Tuple10(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j
  )

<a id="type-tuple11"></a>

### `Tuple11[a, b, c, d, e, f, g, h, i, j, k]`

A tuple of 11 items, written `(item1, item2, ..., item11)`.

```bosatsu
type Tuple11[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*, h: +*, i: +*, j: +*, k: +*]
```

#### Constructors <!-- type-tuple11 -->

- Tuple11(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k
  )

<a id="type-tuple12"></a>

### `Tuple12[a, b, c, d, e, f, g, h, i, j, k, l]`

A tuple of 12 items, written `(item1, item2, ..., item12)`.

```bosatsu
type Tuple12[a: +*, b: +*, c: +*, d: +*, e: +*, f: +*, g: +*, h: +*, i: +*, j: +*, k: +*, l: +*]
```

#### Constructors <!-- type-tuple12 -->

- Tuple12(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l
  )

<a id="type-tuple13"></a>

### `Tuple13[a, b, c, d, e, f, g, h, i, j, k, l, m]`

A tuple of 13 items, written `(item1, item2, ..., item13)`.

```bosatsu
type Tuple13[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*]
```

#### Constructors <!-- type-tuple13 -->

- Tuple13(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m
  )

<a id="type-tuple14"></a>

### `Tuple14[a, b, c, d, e, f, g, h, i, j, k, l, m, n]`

A tuple of 14 items, written `(item1, item2, ..., item14)`.

```bosatsu
type Tuple14[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*]
```

#### Constructors <!-- type-tuple14 -->

- Tuple14(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n
  )

<a id="type-tuple15"></a>

### `Tuple15[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o]`

A tuple of 15 items, written `(item1, item2, ..., item15)`.

```bosatsu
type Tuple15[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*]
```

#### Constructors <!-- type-tuple15 -->

- Tuple15(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o
  )

<a id="type-tuple16"></a>

### `Tuple16[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p]`

A tuple of 16 items, written `(item1, item2, ..., item16)`.

```bosatsu
type Tuple16[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*]
```

#### Constructors <!-- type-tuple16 -->

- Tuple16(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p
  )

<a id="type-tuple17"></a>

### `Tuple17[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q]`

A tuple of 17 items, written `(item1, item2, ..., item17)`.

```bosatsu
type Tuple17[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*]
```

#### Constructors <!-- type-tuple17 -->

- Tuple17(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q
  )

<a id="type-tuple18"></a>

### `Tuple18[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r]`

A tuple of 18 items, written `(item1, item2, ..., item18)`.

```bosatsu
type Tuple18[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*]
```

#### Constructors <!-- type-tuple18 -->

- Tuple18(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r
  )

<a id="type-tuple19"></a>

### `Tuple19[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s]`

A tuple of 19 items, written `(item1, item2, ..., item19)`.

```bosatsu
type Tuple19[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*]
```

#### Constructors <!-- type-tuple19 -->

- Tuple19(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s
  )

<a id="type-tuple20"></a>

### `Tuple20[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t]`

A tuple of 20 items, written `(item1, item2, ..., item20)`.

```bosatsu
type Tuple20[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*]
```

#### Constructors <!-- type-tuple20 -->

- Tuple20(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t
  )

<a id="type-tuple21"></a>

### `Tuple21[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u]`

A tuple of 21 items, written `(item1, item2, ..., item21)`.

```bosatsu
type Tuple21[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*]
```

#### Constructors <!-- type-tuple21 -->

- Tuple21(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u
  )

<a id="type-tuple22"></a>

### `Tuple22[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v]`

A tuple of 22 items, written `(item1, item2, ..., item22)`.

```bosatsu
type Tuple22[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*]
```

#### Constructors <!-- type-tuple22 -->

- Tuple22(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v
  )

<a id="type-tuple23"></a>

### `Tuple23[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w]`

A tuple of 23 items, written `(item1, item2, ..., item23)`.

```bosatsu
type Tuple23[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*]
```

#### Constructors <!-- type-tuple23 -->

- Tuple23(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w
  )

<a id="type-tuple24"></a>

### `Tuple24[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x]`

A tuple of 24 items, written `(item1, item2, ..., item24)`.

```bosatsu
type Tuple24[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*]
```

#### Constructors <!-- type-tuple24 -->

- Tuple24(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x
  )

<a id="type-tuple25"></a>

### `Tuple25[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y]`

A tuple of 25 items, written `(item1, item2, ..., item25)`.

```bosatsu
type Tuple25[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*]
```

#### Constructors <!-- type-tuple25 -->

- Tuple25(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y
  )

<a id="type-tuple26"></a>

### `Tuple26[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z]`

A tuple of 26 items, written `(item1, item2, ..., item26)`.

```bosatsu
type Tuple26[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*]
```

#### Constructors <!-- type-tuple26 -->

- Tuple26(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z
  )

<a id="type-tuple27"></a>

### `Tuple27[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0]`

A tuple of 27 items, written `(item1, item2, ..., item27)`.

```bosatsu
type Tuple27[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*]
```

#### Constructors <!-- type-tuple27 -->

- Tuple27(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0
  )

<a id="type-tuple28"></a>

### `Tuple28[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0, b0]`

A tuple of 28 items, written `(item1, item2, ..., item28)`.

```bosatsu
type Tuple28[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*,
    b0: +*]
```

#### Constructors <!-- type-tuple28 -->

- Tuple28(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0,
      item28: b0
  )

<a id="type-tuple29"></a>

### `Tuple29[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0, b0, c0]`

A tuple of 29 items, written `(item1, item2, ..., item29)`.

```bosatsu
type Tuple29[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*,
    b0: +*,
    c0: +*]
```

#### Constructors <!-- type-tuple29 -->

- Tuple29(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0,
      item28: b0,
      item29: c0
  )

<a id="type-tuple30"></a>

### `Tuple30[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0, b0, c0, d0]`

A tuple of 30 items, written `(item1, item2, ..., item30)`.

```bosatsu
type Tuple30[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*,
    b0: +*,
    c0: +*,
    d0: +*]
```

#### Constructors <!-- type-tuple30 -->

- Tuple30(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0,
      item28: b0,
      item29: c0,
      item30: d0
  )

<a id="type-tuple31"></a>

### `Tuple31[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0, b0, c0, d0, e0]`

A tuple of 31 items, written `(item1, item2, ..., item31)`.

```bosatsu
type Tuple31[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*,
    b0: +*,
    c0: +*,
    d0: +*,
    e0: +*]
```

#### Constructors <!-- type-tuple31 -->

- Tuple31(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0,
      item28: b0,
      item29: c0,
      item30: d0,
      item31: e0
  )

<a id="type-tuple32"></a>

### `Tuple32[a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, a0, b0, c0, d0, e0, f0]`

A tuple of 32 items, written `(item1, item2, ..., item32)`.

```bosatsu
type Tuple32[a: +*,
    b: +*,
    c: +*,
    d: +*,
    e: +*,
    f: +*,
    g: +*,
    h: +*,
    i: +*,
    j: +*,
    k: +*,
    l: +*,
    m: +*,
    n: +*,
    o: +*,
    p: +*,
    q: +*,
    r: +*,
    s: +*,
    t: +*,
    u: +*,
    v: +*,
    w: +*,
    x: +*,
    y: +*,
    z: +*,
    a0: +*,
    b0: +*,
    c0: +*,
    d0: +*,
    e0: +*,
    f0: +*]
```

#### Constructors <!-- type-tuple32 -->

- Tuple32(
      item1: a,
      item2: b,
      item3: c,
      item4: d,
      item5: e,
      item6: f,
      item7: g,
      item8: h,
      item9: i,
      item10: j,
      item11: k,
      item12: l,
      item13: m,
      item14: n,
      item15: o,
      item16: p,
      item17: q,
      item18: r,
      item19: s,
      item20: t,
      item21: u,
      item22: v,
      item23: w,
      item24: x,
      item25: y,
      item26: z,
      item27: a0,
      item28: b0,
      item29: c0,
      item30: d0,
      item31: e0,
      item32: f0
  )

<a id="type-unit"></a>

### `Unit`

The type with exactly one value, written `()`. It is the result of an
effect run only for what it does, such as `Prog[err, Unit]`, and the
argument of a function that needs no input: `() -> a` is the same type as
`Unit -> a`.

```bosatsu
type Unit
```

#### Constructors <!-- type-unit -->

- `Unit`

## Values

<a id="value-add"></a>

### `add`

Returns the sum of `a` and `b`.

references: [`Int`](#type-int)

```bosatsu
def add(a: Int, b: Int) -> Int
```

<a id="value-add-dict"></a>

### `add_Dict`

Returns `dict` with `key` set to `value`. If `key` was already present,
the new key and value replace the old ones. Every other entry is
unchanged, and `get_Dict` with this `key` on the result gives
`Some(value)`.

references: [`Dict`](#type-dict)

```bosatsu
def add_Dict[a, b](dict: Dict[a, b], key: a, value: b) -> Dict[a, b]
```

<a id="value-add-set"></a>

### `add_Set`

Returns `set` with `item` added. If the set already held an item that
compares `EQ` to `item`, the new item replaces it and the length does not
change. Every other item is unchanged, and `contains_Set` with this
`item` on the result gives `True`.

references: [`Set`](#type-set)

```bosatsu
def add_Set[a](set: Set[a], item: a) -> Set[a]
```

<a id="value-add-all-dict"></a>

### `add_all_Dict`

Returns `dict` with every `(key, value)` pair of `items` added, in list
order. It is the same as calling `add_Dict` once for each pair, so a pair
replaces an earlier entry with the same key, whether that entry came from
`dict` or from earlier in `items`. An empty list gives `dict` back.

`left.add_all_Dict(right.items_Dict())` holds the entries of both
dictionaries, with the value from `right` for a key they share.

Each pair costs one `add_Dict`: time proportional to the logarithm of the
number of entries. Prefer it to a fold with `add_Dict` for a whole list,
since it does the same work on the tree without building a `Dict` for
each step.

references: [`Dict`](#type-dict), [`List`](#type-list), [`Tuple2`](#type-tuple2)

```bosatsu
def add_all_Dict[a, b](dict: Dict[a, b], items: List[(a, b)]) -> Dict[a, b]
```

<a id="value-add-all-set"></a>

### `add_all_Set`

Returns `set` with every item of `items` added, in list order. It is the
same as calling `add_Set` once for each item, so of two items that
compare `EQ` the result holds the later one. An empty list gives `set`
back.

Each item costs one `add_Set`: time proportional to the logarithm of the
number of items. Prefer it to a fold with `add_Set` for a whole list,
since it does the same work on the tree without building a `Set` for
each step.

references: [`List`](#type-list), [`Set`](#type-set)

```bosatsu
def add_all_Set[a](set: Set[a], items: List[a]) -> Set[a]
```

<a id="value-addf"></a>

### `addf`

Returns the floating-point sum of `a` and `b`, rounded to the nearest
`Float64`.

references: [`Float64`](#type-float64)

```bosatsu
def addf(a: Float64, b: Float64) -> Float64
```

<a id="value-and"></a>

### `and`

Boolean conjunction. Returns `True` if both `x` and `y` are `True`.

references: [`Bool`](#type-bool)

```bosatsu
def and(x: Bool, y: Bool) -> Bool
```

<a id="value-and-int"></a>

### `and_Int`

Returns the bitwise AND of `a` and `b`. The bitwise functions treat a
negative `Int` as two's complement with an endless run of one bits on the
left.

references: [`Int`](#type-int)

```bosatsu
def and_Int(a: Int, b: Int) -> Int
```

<a id="value-build-list"></a>

### `build_List`

Builds a list by calling `fn(cons, nil)`, where `cons(item, rest)` puts
one item in front of a list and `nil` is the empty list. The type of `fn`
hides that it is building a list, so it can make its result only from
those two arguments.

Returns the list `fn` describes:
`build_List((cons, nil) -> cons(1, cons(2, nil)))` is `[1, 2]`. For every
such `fn`, `foldr_List(build_List(fn), f, z)` equals `fn(f, z)`.

references: [`List`](#type-list)

```bosatsu
def build_List[a](fn: forall b: *. ((a, b) -> b, b) -> b) -> List[a]
```

<a id="value-char-list-to-string"></a>

### `char_List_to_String`

Returns the string made of the characters in `chars`, in order. An empty
list gives `""`.

references: [`Char`](#type-char), [`List`](#type-list), [`String`](#type-string)

```bosatsu
def char_List_to_String(chars: List[Char]) -> String
```

<a id="value-char-to-int"></a>

### `char_to_Int`

Returns the Unicode code point of `c`, so `char_to_Int(.'A')` is 65. The
result is from 0 through 0x10FFFF and never a surrogate, and `int_to_Char`
turns it back into `c`.

references: [`Char`](#type-char), [`Int`](#type-int)

```bosatsu
def char_to_Int(c: Char) -> Int
```

<a id="value-char-to-string"></a>

### `char_to_String`

Returns the string that holds only the character `c`.

references: [`Char`](#type-char), [`String`](#type-string)

```bosatsu
def char_to_String(c: Char) -> String
```

<a id="value-clear-dict"></a>

### `clear_Dict`

Returns a dictionary with no entries that orders its keys as `dict` does.
Use it to build a new dictionary with the order of one you were given.

references: [`Dict`](#type-dict)

```bosatsu
def clear_Dict[a, b](dict: Dict[a, b]) -> Dict[a, b]
```

<a id="value-clear-set"></a>

### `clear_Set`

Returns a set with no items that orders its items as `set` does. Use it
to build a new set with the order of one you were given.

references: [`Set`](#type-set)

```bosatsu
def clear_Set[a](set: Set[a]) -> Set[a]
```

<a id="value-cmp-bool"></a>

### `cmp_Bool`

Compares `left` with `right`, with `False` before `True`. Returns `LT` if
`left` comes first, `EQ` if they are the same and `GT` if `right` comes
first.

references: [`Bool`](#type-bool), [`Comparison`](#type-comparison)

```bosatsu
def cmp_Bool(left: Bool, right: Bool) -> Comparison
```

<a id="value-cmp-char"></a>

### `cmp_Char`

Compares `c0` with `c1` by Unicode code point.

references: [`Char`](#type-char), [`Comparison`](#type-comparison)

```bosatsu
def cmp_Char(c0: Char, c1: Char) -> Comparison
```

<a id="value-cmp-comparison"></a>

### `cmp_Comparison`

Compares `left` with `right`, in the order `LT`, `EQ`, `GT`.

references: [`Comparison`](#type-comparison)

```bosatsu
def cmp_Comparison(left: Comparison, right: Comparison) -> Comparison
```

<a id="value-cmp-float64"></a>

### `cmp_Float64`

Compares `a` with `b` in a total order, so it can sort values and order a
`Dict`. All `.NaN` values are equal and come before every other value, and
`-0.0` equals `0.0`.

references: [`Comparison`](#type-comparison), [`Float64`](#type-float64)

```bosatsu
def cmp_Float64(a: Float64, b: Float64) -> Comparison
```

<a id="value-cmp-int"></a>

### `cmp_Int`

Compares `a` with `b` as integers. Returns `LT` if `a < b`, `EQ` if they
are equal and `GT` if `a > b`.

references: [`Comparison`](#type-comparison), [`Int`](#type-int)

```bosatsu
def cmp_Int(a: Int, b: Int) -> Comparison
```

<a id="value-cmp-string"></a>

### `cmp_String`

Compares `str0` with `str1` one character at a time, by Unicode code
point. The first difference decides. If one string is a prefix of the
other, the shorter one comes first. This is not the alphabetical order of
any language.

references: [`Comparison`](#type-comparison), [`String`](#type-string)

```bosatsu
def cmp_String(str0: String, str1: String) -> Comparison
```

<a id="value-concat-list"></a>

### `concat_List`

Returns the items of `front` followed by the items of `back`, both in
their original order. `[*front, *back]` means the same. The result shares
`back`, so the cost depends only on the length of `front`.

references: [`List`](#type-list)

```bosatsu
def concat_List[a](front: List[a], back: List[a]) -> List[a]
```

<a id="value-concat-all-list"></a>

### `concat_all_List`

Returns the items of every list in `lists` joined in order into one list:
`concat_all_List([[1, 2], [], [3]])` is `[1, 2, 3]`. Returns `[]` if
`lists` is empty or every list in it is empty. It takes time proportional
to the number of lists plus the number of items. Use `concat_List` to join
two lists.

references: [`List`](#type-list)

```bosatsu
def concat_all_List[a](lists: List[List[a]]) -> List[a]
```

<a id="value-concat-all-string"></a>

### `concat_all_String`

Returns the strings in `items` joined in order with nothing between them.
An empty list gives `""`. Joining a whole list at once is faster than
joining two strings at a time.

references: [`List`](#type-list), [`String`](#type-string)

```bosatsu
def concat_all_String(items: List[String]) -> String
```

<a id="value-contains-set"></a>

### `contains_Set`

Returns `True` if `set` holds an item that compares `EQ` to `item` in the
order of the set. An empty set gives `False`.

references: [`Bool`](#type-bool), [`Set`](#type-set)

```bosatsu
def contains_Set[a](set: Set[a], item: a) -> Bool
```

<a id="value-div"></a>

### `div`

Returns `a` divided by `b`, rounded toward negative infinity, so
`div(-7, 2)` is `-4`. It is total: `div(a, 0) == 0`. For every `a` and
`b`, `a` equals `b * div(a, b) + mod_Int(a, b)`.

references: [`Int`](#type-int)

```bosatsu
def div(a: Int, b: Int) -> Int
```

<a id="value-divf"></a>

### `divf`

Returns `a` divided by `b` in floating point, following IEEE 754. Unlike
`div`, dividing by `0.0` yields `∞`, `-∞`, or `.NaN`.

references: [`Float64`](#type-float64)

```bosatsu
def divf(a: Float64, b: Float64) -> Float64
```

<a id="value-divmod"></a>

### `divmod`

Returns the pair `(div(a, b), mod_Int(a, b))`, computed together. It is
total: `divmod(a, 0) == (0, a)`. If the result is `(q, r)`, then `a`
equals `b * q + r`.

references: [`Int`](#type-int), [`Tuple2`](#type-tuple2)

```bosatsu
def divmod(a: Int, b: Int) -> (Int, Int)
```

<a id="value-empty-dict"></a>

### `empty_Dict`

Returns a dictionary with no entries whose keys are ordered by `comp`. Two
keys that `comp` says are `EQ` are the same key. Every dictionary made
from this one by adding and removing keys uses the same order.

references: [`Dict`](#type-dict), [`Order`](#type-order)

```bosatsu
def empty_Dict[a](comp: Order[a]) -> forall b: *. Dict[a, b]
```

<a id="value-empty-set"></a>

### `empty_Set`

Returns a set with no items whose items are ordered by `comp`. Two items
that `comp` says are `EQ` are the same item. Every set made from this one
by adding and removing items uses the same order.

references: [`Order`](#type-order), [`Set`](#type-set)

```bosatsu
def empty_Set[a](comp: Order[a]) -> Set[a]
```

<a id="value-eq-bool"></a>

### `eq_Bool`

Returns `True` if `left` and `right` are the same `Bool`.

references: [`Bool`](#type-bool)

```bosatsu
def eq_Bool(left: Bool, right: Bool) -> Bool
```

<a id="value-eq-char"></a>

### `eq_Char`

Returns `True` if `c0` and `c1` are the same character.

references: [`Bool`](#type-bool), [`Char`](#type-char)

```bosatsu
def eq_Char(c0: Char, c1: Char) -> Bool
```

<a id="value-eq-comparison"></a>

### `eq_Comparison`

Returns `True` if `left` and `right` are the same `Comparison`.

references: [`Bool`](#type-bool), [`Comparison`](#type-comparison)

```bosatsu
def eq_Comparison(left: Comparison, right: Comparison) -> Bool
```

<a id="value-eq-float64"></a>

### `eq_Float64`

Returns `True` if `a` and `b` are equal in the order of `cmp_Float64`. So
`-0.0 == 0.0`, and unlike in IEEE 754 all `.NaN` values are equal.

references: [`Bool`](#type-bool), [`Float64`](#type-float64)

```bosatsu
def eq_Float64(a: Float64, b: Float64) -> Bool
```

<a id="value-eq-int"></a>

### `eq_Int`

Returns `True` if `a` and `b` are the same integer.

references: [`Bool`](#type-bool), [`Int`](#type-int)

```bosatsu
def eq_Int(a: Int, b: Int) -> Bool
```

<a id="value-eq-string"></a>

### `eq_String`

Returns `True` if `str0` and `str1` hold the same characters in the same
order. Nothing is normalized, so two ways to write the same accented
letter can be unequal.

references: [`Bool`](#type-bool), [`String`](#type-string)

```bosatsu
def eq_String(str0: String, str1: String) -> Bool
```

<a id="value-flat-map-list"></a>

### `flat_map_List`

Calls `fn` on each item of `lst` and joins the lists it returns, in order.
Returns `[]` if `lst` is empty or every call returns `[]`.

references: [`List`](#type-list)

```bosatsu
def flat_map_List[a, b](lst: List[a], fn: a -> List[b]) -> List[b]
```

<a id="value-foldl-list"></a>

### `foldl_List`

Left fold over a list.
Supports the deforestation rewrite:
foldr_List(build_List(g), f, x) => g(f, x)
See "A Shortcut to Deforestation" by Gill et. al.

Folds a list from left to right.

- `lst`: the items to fold.
- `item`: the starting accumulator.
- `fn`: takes the accumulator so far and the next item, and returns the
  new accumulator.

Returns the last accumulator, `fn(... fn(fn(item, x1), x2) ..., xn)` for
the list `[x1, x2, ..., xn]`, or `item` if the list is empty. The helper
finishes `fn(item, head)` before each self-call. The compiler checks
this with `loop`, so the traversal uses constant stack space. The stack
used by `fn` itself depends on its implementation.

references: [`List`](#type-list)

```bosatsu
def foldl_List[a, b](lst: List[a], item: b, fn: (b, a) -> b) -> b
```

<a id="value-foldr-list"></a>

### `foldr_List`

Folds a list from right to left.

- `list`: the items to fold.
- `fn`: takes an item and the result for all the items after it, and
  returns the result that includes the item.
- `acc`: the result for the empty list.

Returns `fn(x1, fn(x2, ... fn(xn, acc)))` for the list
`[x1, x2, ..., xn]`. The helper uses `recur` because each call to `fn`
waits for the fold of the tail. That costs one stack frame per item.
Prefer `foldl_List` for long lists.

references: [`List`](#type-list)

```bosatsu
def foldr_List[a, b](list: List[a], fn: (a, b) -> b, acc: b) -> b
```

<a id="value-gcd-int"></a>

### `gcd_Int`

Returns the greatest common divisor of `a` and `b`, which is the largest
integer that divides both. `gcd_Int(a, 0)` is `a`. If neither argument is
negative, neither is the result. Otherwise the result has the sign of `b`,
or the sign of `a` if `b` is 0, so `gcd_Int(-4, -3)` is `-1`.

This is Euclid's algorithm. It ends because `mod_Int(a, b)` is closer to 0
than `b` is, whatever the sign of `b`.

references: [`Int`](#type-int)

```bosatsu
def gcd_Int(a: Int, b: Int) -> Int
```

<a id="value-get-dict"></a>

### `get_Dict`

Returns `Some` of the value stored for `key` in `dict`, or `None` if `key`
is not present.

references: [`Dict`](#type-dict), [`Option`](#type-option)

```bosatsu
def get_Dict[a, b](dict: Dict[a, b], key: a) -> Option[b]
```

<a id="value-implies"></a>

### `implies`

Boolean implication. Returns `False` only if `x` is `True` and `y` is
`False`.

references: [`Bool`](#type-bool)

```bosatsu
def implies(x: Bool, y: Bool) -> Bool
```

<a id="value-int-dict"></a>

### `int_Dict`

An empty dictionary with `Int` keys, ordered by `cmp_Int`.

references: [`Dict`](#type-dict), [`Int`](#type-int)

```bosatsu
int_Dict: forall a: *. Dict[Int, a]
```

<a id="value-int-set"></a>

### `int_Set`

An empty set of `Int` items, ordered by `cmp_Int`.

references: [`Int`](#type-int), [`Set`](#type-set)

```bosatsu
int_Set: Set[Int]
```

<a id="value-int-to-char"></a>

### `int_to_Char`

Returns `Some` of the character with Unicode code point `code_point`.
Returns `None` if there is no such character, because `code_point` is
negative, is above 0x10FFFF or is a surrogate (0xD800 through 0xDFFF).

references: [`Char`](#type-char), [`Int`](#type-int), [`Option`](#type-option)

```bosatsu
def int_to_Char(code_point: Int) -> Option[Char]
```

<a id="value-int-to-string"></a>

### `int_to_String`

Returns `i` in base 10, with a leading `-` if it is negative and no
leading zeros. `string_to_Int` turns the result back into `Some(i)`.

references: [`Int`](#type-int), [`String`](#type-string)

```bosatsu
def int_to_String(i: Int) -> String
```

<a id="value-items-dict"></a>

### `items_Dict`

Returns the entries of `dict` as `(key, value)` pairs, from the least key
to the greatest in the order the dictionary was made with. No key
appears twice, and the list has `length_Dict(dict)` pairs. It takes time
proportional to that length. `keys_Dict` and `values_Dict` in
`Bosatsu/Dict` give one half of each pair.

references: [`Dict`](#type-dict), [`List`](#type-list), [`Tuple2`](#type-tuple2)

```bosatsu
def items_Dict[a, b](dict: Dict[a, b]) -> List[(a, b)]
```

<a id="value-length-dict"></a>

### `length_Dict`

Returns the number of entries in `dict`, which is the length of
`items_Dict(dict)`: `{"a": 1, "b": 2}.length_Dict()` is `2`. Each key counts
once, and the result is never negative. The dictionary keeps its length,
so this takes constant time however large it is.

references: [`Dict`](#type-dict), [`Int`](#type-int)

```bosatsu
def length_Dict[a, b](dict: Dict[a, b]) -> Int
```

<a id="value-length-list"></a>

### `length_List`

Returns the number of items in `lst`. The result is never negative. It
walks the whole list, so it takes time proportional to that length.

references: [`Int`](#type-int), [`List`](#type-list)

```bosatsu
def length_List[a](lst: List[a]) -> Int
```

<a id="value-length-set"></a>

### `length_Set`

Returns the number of items in `set`. The result is never negative. The
set keeps its length, so this takes constant time however large it is.

references: [`Int`](#type-int), [`Set`](#type-set)

```bosatsu
def length_Set[a](set: Set[a]) -> Int
```

<a id="value-length-string"></a>

### `length_String`

Returns the number of Unicode code points in `s`, which is the number of
`Char` values. The result is never negative. It walks the whole string, so
it takes time proportional to that length.

references: [`Int`](#type-int), [`String`](#type-string)

```bosatsu
def length_String(s: String) -> Int
```

<a id="value-map-list"></a>

### `map_List`

Returns a list of the same length as `lst` that holds `fn(item)` for each
`item`, in the same order.

references: [`List`](#type-list)

```bosatsu
def map_List[a, b](lst: List[a], fn: a -> b) -> List[b]
```

<a id="value-mod-int"></a>

### `mod_Int`

Returns the remainder that goes with `div(a, mod)`. If `mod` is not 0, the
result is either 0 or has the sign of `mod`, and it is closer to 0 than
`mod` is: `mod_Int(-7, 2)` is `1` and `mod_Int(7, -2)` is `-1`. It is
total: `mod_Int(a, 0) == a`.

references: [`Int`](#type-int)

```bosatsu
def mod_Int(a: Int, mod: Int) -> Int
```

<a id="value-mul"></a>

### `mul`

Returns the product of `a` and `b`.

references: [`Int`](#type-int)

```bosatsu
def mul(a: Int, b: Int) -> Int
```

<a id="value-mulf"></a>

### `mulf`

Returns the floating-point product of `a` and `b`, rounded to the nearest
`Float64`.

references: [`Float64`](#type-float64)

```bosatsu
def mulf(a: Float64, b: Float64) -> Float64
```

<a id="value-not"></a>

### `not`

Boolean negation. Returns `False` if `x` is `True` and `True` if `x` is
`False`.

references: [`Bool`](#type-bool)

```bosatsu
def not(x: Bool) -> Bool
```

<a id="value-not-int"></a>

### `not_Int`

Returns `a` with every bit flipped. In two's complement that is `-a - 1`,
so `not_Int(0)` is `-1`.

references: [`Int`](#type-int)

```bosatsu
def not_Int(a: Int) -> Int
```

<a id="value-or"></a>

### `or`

Boolean disjunction. Returns `True` if at least one of `x` and `y` is
`True`.

references: [`Bool`](#type-bool)

```bosatsu
def or(x: Bool, y: Bool) -> Bool
```

<a id="value-or-int"></a>

### `or_Int`

Returns the bitwise OR of `a` and `b`, in two's complement as for
`and_Int`.

references: [`Int`](#type-int)

```bosatsu
def or_Int(a: Int, b: Int) -> Int
```

<a id="value-partition-string"></a>

### `partition_String`

Splits `arg` around the first place where `sep` occurs. If this returns
`Some((a, b))`, then:

- `arg` equals `concat_all_String([a, sep, b])`.
- `a` does not contain `sep`, so `partition_String(a, sep)` is `None`.
- `a` and `b` are both shorter than `arg`. Either can be empty.

Returns `None` if `sep` does not occur in `arg` or if `sep` is `""`.

references: [`Option`](#type-option), [`String`](#type-string), [`Tuple2`](#type-tuple2)

```bosatsu
def partition_String(arg: String, sep: String) -> Option[(String, String)]
```

<a id="value-popcount-int"></a>

### `popcount_Int`

Returns the number of bits of `a` that differ from its sign bit. That is
the number of one bits if `a >= 0` and the number of zero bits if `a < 0`.
The result is never negative, and `popcount_Int(a)` equals
`popcount_Int(not_Int(a))`.

references: [`Int`](#type-int)

```bosatsu
def popcount_Int(a: Int) -> Int
```

<a id="value-range"></a>

### `range`

Returns the integers from 0 up to but not including `exclusive_upper`, in
increasing order: `range(3)` is `[0, 1, 2]`. Returns `[]` if
`exclusive_upper` is zero or negative. Otherwise the length of the result
is `exclusive_upper`.

references: [`Int`](#type-int), [`List`](#type-list)

```bosatsu
def range(exclusive_upper: Int) -> List[Int]
```

<a id="value-remove-dict"></a>

### `remove_Dict`

Returns `dict` without the entry for `key`. Every other entry is
unchanged. If `key` is not present, the result has the same entries as
`dict`.

references: [`Dict`](#type-dict)

```bosatsu
def remove_Dict[a, b](dict: Dict[a, b], key: a) -> Dict[a, b]
```

<a id="value-remove-set"></a>

### `remove_Set`

Returns `set` without the item that compares `EQ` to `item`. Every other
item is unchanged. If there is no such item, the result has the same
items as `set`.

references: [`Set`](#type-set)

```bosatsu
def remove_Set[a](set: Set[a], item: a) -> Set[a]
```

<a id="value-remove-all-dict"></a>

### `remove_all_Dict`

Returns `dict` without the entries for the keys in `keys`. It is the same
as calling `remove_Dict` once for each key. A key with no entry is skipped,
so `keys` may name a key twice or name keys that `dict` never held. Every
other entry is unchanged. Each key costs one `remove_Dict`: time
proportional to the logarithm of the number of entries.

references: [`Dict`](#type-dict), [`List`](#type-list)

```bosatsu
def remove_all_Dict[a, b](dict: Dict[a, b], keys: List[a]) -> Dict[a, b]
```

<a id="value-remove-all-set"></a>

### `remove_all_Set`

Returns `set` without the items that compare `EQ` to an item of `items`.
It is the same as calling `remove_Set` once for each item. An item that
the set does not hold is skipped, so `items` may repeat an item or hold
items that were never in `set`. Every other item is unchanged. Each item
costs one `remove_Set`: time proportional to the logarithm of the number
of items.

references: [`List`](#type-list), [`Set`](#type-set)

```bosatsu
def remove_all_Set[a](set: Set[a], items: List[a]) -> Set[a]
```

<a id="value-replicate-list"></a>

### `replicate_List`

Returns a list of `cnt` copies of `item`, or `[]` if `cnt` is zero or
negative.

references: [`Int`](#type-int), [`List`](#type-list)

```bosatsu
def replicate_List[a](item: a, cnt: Int) -> List[a]
```

<a id="value-reverse-list"></a>

### `reverse_List`

Returns the items of `as` in the opposite order.

references: [`List`](#type-list)

```bosatsu
def reverse_List[a](as: List[a]) -> List[a]
```

<a id="value-reverse-concat-list"></a>

### `reverse_concat_List`

Returns the items of `front` in reverse order followed by the items of
`back`: `reverse_concat_List([1, 2], [3])` is `[2, 1, 3]`. The result shares
`back`, so the cost depends only on the length of `front`.

references: [`List`](#type-list)

```bosatsu
def reverse_concat_List[a](front: List[a], back: List[a]) -> List[a]
```

<a id="value-rpartition-string"></a>

### `rpartition_String`

Splits `arg` around the last place where `sep` occurs. If this returns
`Some((a, b))`, then:

- `arg` equals `concat_all_String([a, sep, b])`.
- `b` does not contain `sep`, so `partition_String(b, sep)` is `None`.
- `a` and `b` are both shorter than `arg`. Either can be empty.

Returns `None` if `sep` does not occur in `arg` or if `sep` is `""`.

references: [`Option`](#type-option), [`String`](#type-string), [`Tuple2`](#type-tuple2)

```bosatsu
def rpartition_String(arg: String, sep: String) -> Option[(String, String)]
```

<a id="value-set-to-list"></a>

### `set_to_List`

Returns the items of `set` from least to greatest in the order the set
was made with, so a set made with a reversed `cmp_Int` lists its largest
integer first. No two items of the list compare `EQ`, and its length is
`length_Set(set)`. It takes time proportional to that length.

references: [`List`](#type-list), [`Set`](#type-set)

```bosatsu
def set_to_List[a](set: Set[a]) -> List[a]
```

<a id="value-shift-left-int"></a>

### `shift_left_Int`

Returns `arg` shifted left by `shift` bits, which is `arg` times 2 to the
power `shift`. A negative `shift` is a right shift by `-shift`. Shifting 0
gives 0 for any `shift`.

A left shift of a nonzero value by n needs about n bits, so a shift too
large to hold in memory fails at runtime, as building any value that is
too large does.

references: [`Int`](#type-int)

```bosatsu
def shift_left_Int(arg: Int, shift: Int) -> Int
```

<a id="value-shift-right-int"></a>

### `shift_right_Int`

Returns `arg` shifted right by `shift` bits, which is `arg` divided by 2
to the power `shift` and rounded toward negative infinity. A shift past
every bit gives 0 for `arg >= 0` and -1 for `arg < 0`. A negative `shift`
is a left shift by `-shift` (see `shift_left_Int`).

references: [`Int`](#type-int)

```bosatsu
def shift_right_Int(arg: Int, shift: Int) -> Int
```

<a id="value-string-dict"></a>

### `string_Dict`

An empty dictionary with `String` keys, ordered by `cmp_String`. It is
equivalent to `{}`.

references: [`Dict`](#type-dict), [`String`](#type-string)

```bosatsu
string_Dict: forall a: *. Dict[String, a]
```

<a id="value-string-order"></a>

### `string_Order`

The `Order` of `cmp_String`. A dictionary or set literal with no `..base`,
such as `{}` or `{"a", "b"}`, uses it.

references: [`Order`](#type-order), [`String`](#type-string)

```bosatsu
string_Order: Order[String]
```

<a id="value-string-set"></a>

### `string_Set`

An empty set of `String` items, ordered by `cmp_String`. A set literal
with no `..base`, such as `{"a", "b"}`, starts from it.

references: [`Set`](#type-set), [`String`](#type-string)

```bosatsu
string_Set: Set[String]
```

<a id="value-string-to-int"></a>

### `string_to_Int`

Parses `s` as a base-10 integer: an optional `-` and then one or more
ASCII digits 0-9. Returns `None` for anything else, including `""`, a `+`,
spaces and the digits of other scripts. Leading zeros are allowed.

references: [`Int`](#type-int), [`Option`](#type-option), [`String`](#type-string)

```bosatsu
def string_to_Int(s: String) -> Option[Int]
```

<a id="value-sub"></a>

### `sub`

Returns `a` minus `b`.

references: [`Int`](#type-int)

```bosatsu
def sub(a: Int, b: Int) -> Int
```

<a id="value-subf"></a>

### `subf`

Returns `a` minus `b` in floating point, rounded to the nearest `Float64`.

references: [`Float64`](#type-float64)

```bosatsu
def subf(a: Float64, b: Float64) -> Float64
```

<a id="value-tail-or-empty-string"></a>

### `tail_or_empty_String`

Returns `arg` without its first character, or `""` if `arg` is empty. This
is the second item of `uncons_String(arg)`, without the cost of building
the `Option` and the tuple.

references: [`String`](#type-string)

```bosatsu
def tail_or_empty_String(arg: String) -> String
```

<a id="value-trace"></a>

### `trace`

Returns `item` unchanged, and prints a line that starts with `prefix` to
standard output when it is evaluated. The evaluator and generated Python
also print `item` on that line. Compiled C prints only `prefix`.

Use it for debugging only. The compiler treats it as a pure function, so
do not count on when or how often the line is printed. For output that a
program relies on, use `Bosatsu/IO/Std`.

references: [`String`](#type-string)

```bosatsu
def trace[a](prefix: String, item: a) -> a
```

<a id="value-uncons-string"></a>

### `uncons_String`

Splits off the first character of `arg`. Returns `None` if `arg` is `""`.
If this returns `Some((h, t))`, then `h` is exactly one code point, `t` is
the rest of the string and `arg` equals
`concat_all_String([char_to_String(h), t])`.

references: [`Char`](#type-char), [`Option`](#type-option), [`String`](#type-string), [`Tuple2`](#type-tuple2)

```bosatsu
def uncons_String(arg: String) -> Option[(Char, String)]
```

<a id="value-xor"></a>

### `xor`

Boolean exclusive or. Returns `True` if exactly one of `x` and `y` is
`True`.

references: [`Bool`](#type-bool)

```bosatsu
def xor(x: Bool, y: Bool) -> Bool
```

<a id="value-xor-int"></a>

### `xor_Int`

Returns the bitwise exclusive OR of `a` and `b`, in two's complement as
for `and_Int`.

references: [`Int`](#type-int)

```bosatsu
def xor_Int(a: Int, b: Int) -> Int
```
