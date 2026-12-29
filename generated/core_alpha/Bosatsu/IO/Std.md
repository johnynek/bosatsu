---
github.base_url=
---

# `Bosatsu/IO/Std`

source code:
- [`test_workspace/Bosatsu/IO/Std.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Std.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Values: [`print`](#value-print), [`print_err`](#value-print-err),
[`print_errln`](#value-print-errln), [`println`](#value-println),
[`read_all_stdin`](#value-read-all-stdin), [`read_line`](#value-read-line),
[`show_error`](#value-show-error)

## Values

<a id="value-print"></a>

### `print`

Writes `str` to standard output with nothing added, and flushes it.

Without host streams, return the text to the caller.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def print(str: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-print-err"></a>

### `print_err`

Writes `str` to standard error with nothing added, and flushes it.

Without stderr, return the diagnostic to the caller.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def print_err(str: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-print-errln"></a>

### `print_errln`

Writes `str` and a newline to standard error, and flushes it.

Without stderr, return the diagnostic with its newline to the caller.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def print_errln(str: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-println"></a>

### `println`

Writes `str` and a newline to standard output, and flushes it.

Without host streams, return the text with its newline to the caller.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def println(str: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-read-all-stdin"></a>

### `read_all_stdin`

Reads all the text left on standard input, up to its end. Newlines are
kept as they are, and an empty input gives `""`. Bytes that are not valid
UTF-8 give `InvalidUtf8`.

Without stdin, accept a String as input.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string)

```bosatsu
read_all_stdin: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, String]
```

<a id="value-read-line"></a>

### `read_line`

Reads one line from standard input. Succeeds with `Some` of the line,
without its newline or the carriage return before that. An empty line
gives `Some("")`. Succeeds with `None` only if the input ends before any
characters are read, so a last line without a newline is still returned.
Bytes that are not valid UTF-8 give `InvalidUtf8`.

Without stdin, split a supplied String with `partition_String`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
read_line: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-show-error"></a>

### `show_error`

Runs `prog` and succeeds with its value. If it fails, writes the error to
standard error as one line, using `error_to_String`, and succeeds with
`default`. The result cannot fail, so it is a simple way to turn the
errors of a program into an exit code for `Main`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def show_error[a
](prog: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a], default: a) -> forall b: *. Bosatsu/Prog::Prog[b, a]
```
