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

Returns a program that succeeds with a random integer from 0 through
`bound` minus 1 each time it runs. Every value is equally likely, and
`bound` can be of any size. A `bound` of zero or less gives
`InvalidArgument`.

It draws from `random_bytes` and tries again when a draw is out of range,
which avoids modulo bias.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
def random_below(bound: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-random-bytes"></a>

### `random_bytes`

Returns a program that succeeds with exactly `count` new random bytes each
time it runs. They come from the host's cryptographic generator, which is
suitable for tokens, keys and unguessable names.

A `count` of zero gives `empty_Bytes`. A `count` outside 0 through 2^31 -
1 gives `InvalidArgument`. A host without a cryptographic generator gives
`Unsupported` and never substitutes a weaker source.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
def random_bytes(count: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/Bytes::Bytes]
```

<a id="value-random-hex"></a>

### `random_hex`

Returns a program that succeeds with `byte_count` new random bytes,
written as 2 * `byte_count` lowercase hex digits. The limits and errors
are those of `random_bytes`.

A result too long for the host String fails like running out of memory, as
in `bytes_to_hex_String`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`String`](../Predef.html#type-string)

```bosatsu
def random_hex(byte_count: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, String]
```
