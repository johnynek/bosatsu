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

An open resource of the host, such as a file, a directory, a pipe or a
standard stream. Functions such as `open_file` in `Bosatsu/IO/File` return
one, and whoever owns it must close it. `with_handle` does that on every
exit.

Using a handle after it is closed gives `BadFileDescriptor`, and so does
reading one that is open only for writing or writing one that is open only
for reading.

```bosatsu
type Handle
```

## Values

<a id="value-close"></a>

### `close`

Writes out anything still buffered for `h` and releases it. Do not use `h`
afterward. Repeated close is harmless. Never ignore a close failure on a
real resource, because it can mean that written data was lost.

A handle the program opened and never closed is closed when the run ends.
That only bounds the leak, and a close that fails then fails the run. Use
`with_handle` or a scope built on it to close at the right time.

Without host streams, use in-memory values that need no close.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def close(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-copy-bytes"></a>

### `copy_bytes`

Copies bytes from one handle to another without holding them all in
memory.

- `src`: the handle to read.
- `dst`: the handle to write.
- `chunk_size`: how many bytes to move at a time, such as 65536. It
  affects speed and not the result. Zero or less gives `InvalidArgument`.
- `max_total`: `Some` of the most bytes to copy, or `None` to copy to the
  end of the input. A negative limit gives `InvalidArgument`.

Succeeds with the number of bytes copied. With a limit, that is less than
the limit only if the input ended first.

Without streams, pass the original `Bytes` or a bounded `slice_Bytes` to
the recipient.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def copy_bytes(src: Handle, dst: Handle, chunk_size: Int, max_total: Option[Int]) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-flush"></a>

### `flush`

Sends what is still in the runtime's buffers for `h` to the host. It does
not make a file durable. Use `sync` in `Bosatsu/IO/File` for that.

Without streams, pass buffered bytes directly to the caller. There is no
portable way to flush an unsupported device.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def flush(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-read-all-bytes"></a>

### `read_all_bytes`

Reads everything that is left.

- `h`: the handle to read.
- `chunk_size`: how many bytes to ask the host for at a time, such as
  65536. It affects speed and not the result. Zero or less gives
  `InvalidArgument`.

Succeeds with every byte up to the end of the input, or `empty_Bytes` if
there are none. The bytes must fit in memory.

Without host streams, accept the input as `Bytes`, or use
`concat_all_Bytes` on chunks already in memory.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int)

```bosatsu
def read_all_bytes(h: Handle, chunk_size: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/Bytes::Bytes]
```

<a id="value-read-bytes"></a>

### `read_bytes`

Reads some bytes.

- `h`: the handle to read.
- `max_bytes`: the most bytes to return. Zero or less gives
  `InvalidArgument`.

Succeeds with `Some` of at least one byte, or `None` at the end of the
input. It can return fewer bytes than `max_bytes` before the end, so
repeat until `None`, or use `read_all_bytes`, to read everything.

On hosts without streams, accept `Bytes` as input and use `slice_Bytes` to
select a range.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def read_bytes(h: Handle, max_bytes: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Bosatsu/Bytes::Bytes]]
```

<a id="value-read-utf8"></a>

### `read_utf8`

Reads some UTF-8 text.

- `h`: the handle to read.
- `max_chars`: the most characters to return. A character takes one to
  four bytes. Zero or less gives `InvalidArgument`.

Succeeds with `Some` of at least one character, or `None` at the end of
the input. It can return fewer characters than `max_chars` before the end,
so repeat until `None` to read everything. Bytes that are not valid UTF-8
give `InvalidUtf8`.

Without host streams, decode a complete in-memory buffer with
`utf8_Bytes_to_String`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def read_utf8(h: Handle, max_chars: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-stderr"></a>

### `stderr`

The standard error of this process. The program does not own it and need
not close it.

references: [`Handle`](#type-handle)

```bosatsu
stderr: Handle
```

<a id="value-stdin"></a>

### `stdin`

The standard input of this process. The program does not own it and need
not close it.

references: [`Handle`](#type-handle)

```bosatsu
stdin: Handle
```

<a id="value-stdout"></a>

### `stdout`

The standard output of this process. The program does not own it and need
not close it. Output can be buffered until `flush`.

references: [`Handle`](#type-handle)

```bosatsu
stdout: Handle
```

<a id="value-with-handle"></a>

### `with_handle`

Lends an owned handle to a program and closes it on every exit: when the
program returns, when it fails and when it is canceled.

- `acquire`: opens the handle, such as `open_file(path, Read)`. It runs
  once each time the result runs. If it fails, nothing else happens.
- `use`: takes the handle and returns the program that needs it. It only
  borrows the handle and must not close it.

Succeeds with the value of `use`. If `use` fails with `first` and the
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

Writes all of `bytes` to `h`. They can stay in a buffer until `flush` or
`close`.

Without host streams, return the bytes to the caller or collect chunks
with `concat_all_Bytes`.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_bytes(h: Handle, bytes: Bosatsu/Bytes::Bytes) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-write-utf8"></a>

### `write_utf8`

Writes all of `s` to `h` as UTF-8. The text can stay in a buffer until
`flush` or `close`.

Without host streams, return `string_to_utf8_Bytes(s)` to the caller for
delivery.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_utf8(h: Handle, s: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```
