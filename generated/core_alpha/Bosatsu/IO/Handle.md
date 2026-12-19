---
github.base_url=
---

# `Bosatsu/IO/Handle`

source code:
- [`test_workspace/Bosatsu/IO/Handle.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Handle.bosatsu)

public dependencies: [`Bosatsu/Bytes`](../Bytes.html), [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Handle`](#type-handle)
- Values: [`close`](#value-close), [`copy_bytes`](#value-copy-bytes), [`flush`](#value-flush),
[`read_all_bytes`](#value-read-all-bytes), [`read_bytes`](#value-read-bytes),
[`read_utf8`](#value-read-utf8), [`stderr`](#value-stderr), [`stdin`](#value-stdin),
[`stdout`](#value-stdout), [`with_handle`](#value-with-handle), [`write_bytes`](#value-write-bytes),
[`write_utf8`](#value-write-utf8)

## Types

<a id="type-handle"></a>

### `Handle`

```bosatsu
type Handle
```

## Values

<a id="value-close"></a>

### `close`

Release an owned handle. Repeated close is harmless. Without host
streams, use in-memory values that need no close. Never ignore a
close failure on a real resource.
A handle the program opened and never closed is closed when the run
ends. That only bounds the leak, and a close that fails then fails the
run. Use `with_handle` or a scope built on it to close at the right time.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def close(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-copy-bytes"></a>

### `copy_bytes`

Transfer up to max_total bytes, or to EOF for None. Without streams,
pass the original `Bytes` or a bounded `slice_Bytes` to the recipient.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def copy_bytes(src: Handle, dst: Handle, chunk_size: Int, max_total: Option[Int]) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-flush"></a>

### `flush`

Drain runtime buffers. Without streams, pass buffered bytes directly
to the caller. There is no portable way to flush an unsupported device.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def flush(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-read-all-bytes"></a>

### `read_all_bytes`

Read to EOF. Without host streams, accept the input as `Bytes`,
or use `concat_all_Bytes` on chunks already in memory.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int)

```bosatsu
def read_all_bytes(h: Handle, chunk_size: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/Bytes::Bytes]
```

<a id="value-read-bytes"></a>

### `read_bytes`

Read at most max_bytes. On hosts without streams, accept `Bytes`
as input and use `slice_Bytes` to select a range.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def read_bytes(h: Handle, max_bytes: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Bosatsu/Bytes::Bytes]]
```

<a id="value-read-utf8"></a>

### `read_utf8`

Read up to max_chars Unicode scalars (one to four bytes each). Use a
positive limit. Short reads are legal, so repeat until None for EOF.
Without host streams, decode a complete in-memory buffer with `utf8_Bytes_to_String`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def read_utf8(h: Handle, max_chars: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-stderr"></a>

### `stderr`

references: [`Handle`](#type-handle)

```bosatsu
stderr: Handle
```

<a id="value-stdin"></a>

### `stdin`

references: [`Handle`](#type-handle)

```bosatsu
stdin: Handle
```

<a id="value-stdout"></a>

### `stdout`

references: [`Handle`](#type-handle)

```bosatsu
stdout: Handle
```

<a id="value-with-handle"></a>

### `with_handle`

Acquire ownership once per execution and close the handle on every
exit: when use returns, when it fails and when it is canceled. A
callback only borrows the handle. If use fails with `first` and the
close with `second`, the error is
`MultipleErrors("closing handle", first, second)`.
If the host lacks streams, work directly with `Bytes`. An unsupported
operation in the callback or cleanup may follow successful effects.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle)

```bosatsu
def with_handle[a](
    acquire: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Handle],
    use: Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-write-bytes"></a>

### `write_bytes`

Write bytes. Without host streams, return the bytes to the caller
or collect chunks with `concat_all_Bytes`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_bytes(h: Handle, bytes: Bosatsu/Bytes::Bytes) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-write-utf8"></a>

### `write_utf8`

Write UTF-8. Without host streams, return `string_to_utf8_Bytes(s)`
to the caller for delivery.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_utf8(h: Handle, s: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```