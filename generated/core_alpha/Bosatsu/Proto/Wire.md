---
github.base_url=
---

# `Bosatsu/Proto/Wire`

source code:
- [`test_workspace/Bosatsu/Proto/Wire.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Proto/Wire.bosatsu)

public dependencies: [`Bosatsu/Bytes`](../Bytes.html), [`Bosatsu/Num/Int64`](../Num/Int64.html)

## Index

- Types: [`FieldValue`](#type-fieldvalue)
- Values: [`decode_bool`](#value-decode-bool), [`decode_double`](#value-decode-double),
[`decode_enum`](#value-decode-enum), [`decode_fields`](#value-decode-fields),
[`decode_fixed32`](#value-decode-fixed32), [`decode_fixed64`](#value-decode-fixed64),
[`decode_float`](#value-decode-float), [`decode_int32`](#value-decode-int32),
[`decode_int64`](#value-decode-int64), [`decode_packed_fixed32`](#value-decode-packed-fixed32),
[`decode_packed_fixed64`](#value-decode-packed-fixed64),
[`decode_packed_varints`](#value-decode-packed-varints),
[`decode_sfixed32`](#value-decode-sfixed32), [`decode_sfixed64`](#value-decode-sfixed64),
[`decode_sint32`](#value-decode-sint32), [`decode_sint64`](#value-decode-sint64),
[`decode_uint32`](#value-decode-uint32), [`decode_uint64`](#value-decode-uint64),
[`encode_bool`](#value-encode-bool), [`encode_double_bits`](#value-encode-double-bits),
[`encode_enum`](#value-encode-enum), [`encode_fixed32`](#value-encode-fixed32),
[`encode_fixed32_bits`](#value-encode-fixed32-bits), [`encode_fixed64`](#value-encode-fixed64),
[`encode_fixed64_bits`](#value-encode-fixed64-bits),
[`encode_float_bits`](#value-encode-float-bits), [`encode_int32`](#value-encode-int32),
[`encode_int64`](#value-encode-int64), [`encode_sfixed32_bits`](#value-encode-sfixed32-bits),
[`encode_sfixed64_bits`](#value-encode-sfixed64-bits), [`encode_sint32`](#value-encode-sint32),
[`encode_sint64`](#value-encode-sint64), [`encode_uint32`](#value-encode-uint32),
[`encode_uint64`](#value-encode-uint64), [`encode_varint_u64`](#value-encode-varint-u64),
[`field_fixed32`](#value-field-fixed32), [`field_fixed64`](#value-field-fixed64),
[`field_length_delimited`](#value-field-length-delimited), [`field_varint`](#value-field-varint)

## Types

<a id="type-fieldvalue"></a>

### `FieldValue`

The value of one field of an encoded Protobuf message. The case tells how
the field was written, which is its wire type.

- `Varint(bits)`: a variable-length integer, used for `int32`, `int64`,
  `uint32`, `uint64`, `sint32`, `sint64`, `bool` and enums.
- `Fixed64(bits)`: eight bytes, used for `fixed64`, `sfixed64` and
  `double`.
- `LengthDelimited(payload)`: a count of bytes and then the bytes, used
  for strings, bytes, nested messages and packed repeated fields.
- `Fixed32(bits)`: four bytes, used for `fixed32`, `sfixed32` and `float`.
  The value is from 0 through 0xffffffff.

The wire type does not say which of those types the schema has. Pass
`bits` to the function for that type, such as `decode_sint32`. The bits
are a pattern and not a signed number: `uint64` and `fixed64` use the high
bit of the `Int64` too.

```bosatsu
type FieldValue
```

#### Constructors

- `Fixed32(bits: Bosatsu/Num/Int64::Int64)`
- `Fixed64(bits: Bosatsu/Num/Int64::Int64)`
- `LengthDelimited(payload: Bosatsu/Bytes::Bytes)`
- `Varint(bits: Bosatsu/Num/Int64::Int64)`

## Values

<a id="value-decode-bool"></a>

### `decode_bool`

Returns the `bool` that the `Varint` value `bits` encodes: `False` if
`bits` is 0 and `True` for anything else.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_bool(bits: Bosatsu/Num/Int64::Int64) -> Bool
```

<a id="value-decode-double"></a>

### `decode_double`

Returns the `double` that the `Fixed64` value `bits` encodes, reading
`bits` as an IEEE 754 binary64 number.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Float64`](../Predef.html#type-float64)

```bosatsu
def decode_double(bits: Bosatsu/Num/Int64::Int64) -> Float64
```

<a id="value-decode-enum"></a>

### `decode_enum`

Returns the number of the enum case that the `Varint` value `bits`
encodes, as `decode_int32` does. The number need not be one that the
schema names.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_enum(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-fields"></a>

### `decode_fields`

Splits an encoded message into its fields. Returns `Some` of the number
and value of each field, in the order they were written. Repeated fields
and fields the schema does not know are all kept.

Returns `None` if `bytes` is not a valid message: it ends in the middle of
a field, a field number is not from 1 through 0x1fffffff, a
variable-length integer does not fit in 64 bits, or a field uses a wire
type that `FieldValue` does not have. Those include the deprecated groups.

An empty `bytes` is a message with no fields. Each `LengthDelimited`
payload shares the storage of `bytes`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`FieldValue`](#type-fieldvalue), [`Int`](../Predef.html#type-int), [`List`](../Predef.html#type-list), [`Option`](../Predef.html#type-option), [`Tuple2`](../Predef.html#type-tuple2)

```bosatsu
def decode_fields(bytes: Bosatsu/Bytes::Bytes) -> Option[List[(Int, FieldValue)]]
```

<a id="value-decode-fixed32"></a>

### `decode_fixed32`

Returns the `fixed32` that the `Fixed32` value `bits` encodes: its low 32
bits, from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_fixed32(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-fixed64"></a>

### `decode_fixed64`

Returns the `fixed64` that the `Fixed64` value `bits` encodes, which is
`bits` itself. A number of 2^63 or more is a negative `Int64` with the
same bits.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_fixed64(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-float"></a>

### `decode_float`

Returns the `float` that the `Fixed32` value `bits` encodes, reading its
low 32 bits as an IEEE 754 binary32 number. Every `float` is also a
`Float64`, so nothing is rounded.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Float64`](../Predef.html#type-float64)

```bosatsu
def decode_float(bits: Bosatsu/Num/Int64::Int64) -> Float64
```

<a id="value-decode-int32"></a>

### `decode_int32`

Returns the `int32` that the `Varint` value `bits` encodes: its low 32
bits as a signed number, from -2^31 through 2^31 - 1.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_int32(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-int64"></a>

### `decode_int64`

Returns the `int64` that the `Varint` value `bits` encodes, which is
`bits` itself.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_int64(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-packed-fixed32"></a>

### `decode_packed_fixed32`

Reads the payload of a packed repeated field of four-byte items. Returns
`Some` of the bits of each item, in order, each from 0 through 0xffffffff.
Returns `None` if the length of `bytes` is not a multiple of 4. Pass each
item to the function for its type, such as `decode_float`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`List`](../Predef.html#type-list), [`Option`](../Predef.html#type-option)

```bosatsu
def decode_packed_fixed32(bytes: Bosatsu/Bytes::Bytes) -> Option[List[Bosatsu/Num/Int64::Int64]]
```

<a id="value-decode-packed-fixed64"></a>

### `decode_packed_fixed64`

Reads the payload of a packed repeated field of eight-byte items. Returns
`Some` of the bits of each item, in order, or `None` if the length of
`bytes` is not a multiple of 8. Pass each item to the function for its
type, such as `decode_double`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`List`](../Predef.html#type-list), [`Option`](../Predef.html#type-option)

```bosatsu
def decode_packed_fixed64(bytes: Bosatsu/Bytes::Bytes) -> Option[List[Bosatsu/Num/Int64::Int64]]
```

<a id="value-decode-packed-varints"></a>

### `decode_packed_varints`

Reads the payload of a packed repeated field of variable-length integers.
Returns `Some` of the bits of each item, in order, or `None` if `bytes`
ends in the middle of an item or an item does not fit in 64 bits. Pass
each item to the function for its type, such as `decode_int32`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`List`](../Predef.html#type-list), [`Option`](../Predef.html#type-option)

```bosatsu
def decode_packed_varints(bytes: Bosatsu/Bytes::Bytes) -> Option[List[Bosatsu/Num/Int64::Int64]]
```

<a id="value-decode-sfixed32"></a>

### `decode_sfixed32`

Returns the `sfixed32` that the `Fixed32` value `bits` encodes: its low 32
bits as a signed number, from -2^31 through 2^31 - 1.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_sfixed32(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-sfixed64"></a>

### `decode_sfixed64`

Returns the `sfixed64` that the `Fixed64` value `bits` encodes, which is
`bits` itself.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_sfixed64(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-sint32"></a>

### `decode_sint32`

Returns the `sint32` that the `Varint` value `bits` encodes, by undoing
the ZigZag code of `encode_sint32` on its low 32 bits. The result is from
-2^31 through 2^31 - 1.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_sint32(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-sint64"></a>

### `decode_sint64`

Returns the `sint64` that the `Varint` value `bits` encodes, by undoing
the ZigZag code of `encode_sint64`.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_sint64(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-uint32"></a>

### `decode_uint32`

Returns the `uint32` that the `Varint` value `bits` encodes: its low 32
bits, from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_uint32(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-decode-uint64"></a>

### `decode_uint64`

Returns the `uint64` that the `Varint` value `bits` encodes, which is
`bits` itself. A number of 2^63 or more is a negative `Int64` with the
same bits.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def decode_uint64(bits: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-bool"></a>

### `encode_bool`

Returns the bits for `field_varint` that encode `value` as a `bool`: 1 for
`True` and 0 for `False`.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_bool(value: Bool) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-double-bits"></a>

### `encode_double_bits`

Returns the bits for `field_fixed64` that encode `value` as a `double`:
its IEEE 754 binary64 form.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Float64`](../Predef.html#type-float64)

```bosatsu
def encode_double_bits(value: Float64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-enum"></a>

### `encode_enum`

Returns the bits for `field_varint` that encode the number `value` of an
enum case. Protobuf writes an enum as an `int32`, so this is
`encode_int32`.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_enum(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-fixed32"></a>

### `encode_fixed32`

Returns the low 32 bits of `value` as four bytes, the least significant
first. Higher bits are ignored.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_fixed32(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```

<a id="value-encode-fixed32-bits"></a>

### `encode_fixed32_bits`

Returns the bits for `field_fixed32` that encode `value` as a `fixed32`:
its low 32 bits, from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_fixed32_bits(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-fixed64"></a>

### `encode_fixed64`

Returns `value` as eight bytes, the least significant first.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_fixed64(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```

<a id="value-encode-fixed64-bits"></a>

### `encode_fixed64_bits`

Returns the bits for `field_fixed64` that encode `value` as a `fixed64`,
which are `value` itself. A number of 2^63 or more is a negative `Int64`
with the same bits.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_fixed64_bits(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-float-bits"></a>

### `encode_float_bits`

Returns the bits for `field_fixed32` that encode `value` as a `float`: the
IEEE 754 binary32 form of the nearest binary32 number, from 0 through
0xffffffff. A finite `value` too large for a `float` becomes an infinity.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Float64`](../Predef.html#type-float64)

```bosatsu
def encode_float_bits(value: Float64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-int32"></a>

### `encode_int32`

Returns the bits for `field_varint` that encode `value` as an `int32`.
They are the low 32 bits of `value` with the sign extended to 64 bits, as
Protobuf requires, so a negative number takes ten bytes. `encode_sint32`
is shorter for those.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_int32(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-int64"></a>

### `encode_int64`

Returns the bits for `field_varint` that encode `value` as an `int64`,
which are `value` itself. A negative number takes ten bytes.
`encode_sint64` is shorter for those.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_int64(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-sfixed32-bits"></a>

### `encode_sfixed32_bits`

Returns the bits for `field_fixed32` that encode `value` as an `sfixed32`:
its low 32 bits, from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_sfixed32_bits(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-sfixed64-bits"></a>

### `encode_sfixed64_bits`

Returns the bits for `field_fixed64` that encode `value` as an `sfixed64`,
which are `value` itself.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_sfixed64_bits(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-sint32"></a>

### `encode_sint32`

Returns the bits for `field_varint` that encode `value` as a `sint32`. It
uses the ZigZag code on the low 32 bits of `value`: 0, -1, 1 and -2 become
0, 1, 2 and 3. A number near zero is then short, whatever its sign. The
result is from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_sint32(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-sint64"></a>

### `encode_sint64`

Returns the bits for `field_varint` that encode `value` as a `sint64`. It
uses the ZigZag code: 0, -1, 1 and -2 become 0, 1, 2 and 3. A number near
zero is then short, whatever its sign.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_sint64(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-uint32"></a>

### `encode_uint32`

Returns the bits for `field_varint` that encode `value` as a `uint32`: its
low 32 bits, from 0 through 0xffffffff.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_uint32(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-uint64"></a>

### `encode_uint64`

Returns the bits for `field_varint` that encode `value` as a `uint64`,
which are `value` itself. A number of 2^63 or more is a negative `Int64`
with the same bits.

references: [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_uint64(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Num/Int64::Int64
```

<a id="value-encode-varint-u64"></a>

### `encode_varint_u64`

Returns `value` as a variable-length integer: seven bits to a byte, the
least significant first. It reads `value` as unsigned, so the result has
from 1 through 10 bytes, and always 10 if `value` is negative.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64)

```bosatsu
def encode_varint_u64(value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```

<a id="value-field-fixed32"></a>

### `field_fixed32`

Returns one encoded field that holds four bytes: the key and then
`encode_fixed32(value)`.

- `field_number`: the number of the field in the schema. It must be from 1
  through 0x1fffffff, which is not checked.
- `value`: the bits to write, such as the result of `encode_float_bits`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Int`](../Predef.html#type-int)

```bosatsu
def field_fixed32(field_number: Int, value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```

<a id="value-field-fixed64"></a>

### `field_fixed64`

Returns one encoded field that holds eight bytes: the key and then
`encode_fixed64(value)`.

- `field_number`: the number of the field in the schema. It must be from 1
  through 0x1fffffff, which is not checked.
- `value`: the bits to write, such as the result of `encode_double_bits`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Int`](../Predef.html#type-int)

```bosatsu
def field_fixed64(field_number: Int, value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```

<a id="value-field-length-delimited"></a>

### `field_length_delimited`

Returns one encoded field that holds a sequence of bytes: the key, the
length of `payload` and then `payload`.

- `field_number`: the number of the field in the schema. It must be from 1
  through 0x1fffffff, which is not checked.
- `payload`: the UTF-8 bytes of a string, plain bytes, an encoded message,
  or the joined values of a packed repeated field.

Protobuf limits a payload to 0x7fffffff bytes. A longer one fails at
runtime, because returning an empty result would silently drop the field
from its message.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Int`](../Predef.html#type-int)

```bosatsu
def field_length_delimited(field_number: Int, payload: Bosatsu/Bytes::Bytes) -> Bosatsu/Bytes::Bytes
```

<a id="value-field-varint"></a>

### `field_varint`

Returns one encoded field that holds a variable-length integer: the key
and then `encode_varint_u64(value)`.

- `field_number`: the number of the field in the schema. It must be from 1
  through 0x1fffffff, which is not checked.
- `value`: the bits to write. Get them from the function for the type of
  the field, such as `encode_int32` or `encode_bool`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Num/Int64::Int64`](../Num/Int64.html#type-int64), [`Int`](../Predef.html#type-int)

```bosatsu
def field_varint(field_number: Int, value: Bosatsu/Num/Int64::Int64) -> Bosatsu/Bytes::Bytes
```
