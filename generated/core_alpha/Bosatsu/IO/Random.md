---
github.base_url=
---

# `Bosatsu/IO/Random`

source code:
- [`test_workspace/Bosatsu/IO/Random.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Random.bosatsu)

public dependencies: [`Bosatsu/Bytes`](../Bytes.html), [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Values: [`random_below`](#value-random-below), [`random_bytes`](#value-random-bytes),
[`random_hex`](#value-random-hex)

## Values

<a id="value-random-below"></a>

### `random_below`

A uniform Int in [0, bound). Nonpositive bounds give InvalidArgument.
Out-of-range draws are retried to avoid modulo bias.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
def random_below(bound: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-random-bytes"></a>

### `random_bytes`

Exactly count bytes from the host's cryptographic generator, suitable
for tokens, keys and unguessable names. Zero returns empty_Bytes.
Counts outside 0 through 2^31 - 1 give InvalidArgument. A host without
a cryptographic generator gives Unsupported and never substitutes a
weaker source.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
def random_bytes(count: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/Bytes::Bytes]
```

<a id="value-random-hex"></a>

### `random_hex`

2 * byte_count lowercase hex digits. A result too long for the host
String fails like running out of memory, as in bytes_to_hex_String.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`String`](../Predef.html#type-string)

```bosatsu
def random_hex(byte_count: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, String]
```