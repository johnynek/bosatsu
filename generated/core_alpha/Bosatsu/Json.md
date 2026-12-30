---
github.base_url=
---

# `Bosatsu/Json`

source code:
- [`test_workspace/Bosatsu/Json.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Json.bosatsu)

## Index

- Types: [`Json`](#type-json), [`Nullable`](#type-nullable), [`Optional`](#type-optional)
- Values: [`eq_Json`](#value-eq-json), [`json_to_String`](#value-json-to-string),
[`json_to_String_List`](#value-json-to-string-list), [`string_to_Json`](#value-string-to-json)

## Types

<a id="type-json"></a>

### `Json`

A JSON value.

- `JNull`: `null`.
- `JBool(value)`: `true` or `false`.
- `JString(value)`: a string, without its quotes or escapes.
- `JInt(value)`: a number written without a fraction or an exponent, of
  any size.
- `JFloat(value)`: any other number. NaN and the infinities, which JSON
  cannot write as numbers, are written as strings.
- `JArray(items)`: an array.
- `JObject(items)`: an object, as pairs of a key and a value in the order
  they were written. It can hold the same key more than once.

```bosatsu
type Json
```

#### Constructors

- `JArray(items: List[Json])`
- `JBool(value: Bool)`
- `JFloat(value: Float64)`
- `JInt(value: Int)`
- `JNull`
- `JObject(items: List[(String, Json)])`
- `JString(value: String)`

<a id="type-nullable"></a>

### `Nullable[a]`

A JSON value that can be `null`.

- `Null`: the value is `null`.
- `NonNull(value)`: the value is not `null`.

```bosatsu
type Nullable[a: +*]
```

#### Constructors <!-- type-nullable -->

- `NonNull(value: a)`
- `Null`

<a id="type-optional"></a>

### `Optional[a]`

A field that can be left out of a JSON object. Use it as the type of a
field of a struct or enum that `bosatsu json` reads or writes.

- `Missing`: the object has no such key.
- `Present(value)`: the object has the key with this value.

Anywhere else, `Optional[a]` is encoded as `Option[a]` is, usually with
`null` for `Missing`. To allow a key that is present with the value
`null`, use `Optional[Nullable[a]]`.

```bosatsu
type Optional[a: +*]
```

#### Constructors <!-- type-optional -->

- `Missing`
- `Present(value: a)`

## Values

<a id="value-eq-json"></a>

### `eq_Json`

Returns `True` if `left` and `right` are the same JSON value. The order of
the keys of an object matters. A `JInt` never equals a `JFloat`, even when
they are the same number. Two `JFloat` values are compared with
`eq_Float64`, so NaN equals NaN.

references: [`Bool`](Predef.html#type-bool), [`Json`](#type-json)

```bosatsu
def eq_Json(left: Json, right: Json) -> Bool
```

<a id="value-json-to-string"></a>

### `json_to_String`

Returns `j` as compact JSON text, with no whitespace between tokens.
Object keys are written in the order they are stored.

`string_to_Json` reads the text back as a value equal to `j`. The one
exception is a `JString` that spells NaN or an infinity, which comes back
as a `JFloat`.

references: [`Json`](#type-json), [`String`](Predef.html#type-string)

```bosatsu
def json_to_String(j: Json) -> String
```

<a id="value-json-to-string-list"></a>

### `json_to_String_List`

Returns the text of `j` in pieces that, joined in order, are
`json_to_String(j)`. Write the pieces one at a time to avoid building one
large string.

references: [`Json`](#type-json), [`List`](Predef.html#type-list), [`String`](Predef.html#type-string)

```bosatsu
def json_to_String_List(j: Json) -> List[String]
```

<a id="value-string-to-json"></a>

### `string_to_Json`

Parses all of `s` as one JSON document. Returns `Some` of the value, or
`None` if `s` is not valid JSON or has anything but whitespace after the
value. Nesting can be as deep as memory allows.

A number without a fraction or an exponent becomes a `JInt` and any other
number a `JFloat`, rounded to the nearest `Float64`. A string that
`string_to_Float64` reads as NaN or an infinity, such as `"NaN"` or
`"Infinity"`, becomes a `JFloat`, because that is how `json_to_String` writes
one. The order of the keys of an object is kept, and so are repeated keys.

references: [`Json`](#type-json), [`Option`](Predef.html#type-option), [`String`](Predef.html#type-string)

```bosatsu
def string_to_Json(s: String) -> Option[Json]
```
