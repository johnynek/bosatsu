---
github.base_url=
---

# `Bosatsu/IO/Error`

source code:
- [`test_workspace/Bosatsu/IO/Error.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Error.bosatsu)

## Index

- Types: [`IOError`](#type-ioerror)
- Values: [`error_to_String`](#value-error-to-string), [`first_error`](#value-first-error),
[`flatten_errors`](#value-flatten-errors)

## Types

<a id="type-ioerror"></a>

### `IOError`

Unsupported means the requested operation or guarantee is unavailable.
Choose a weaker operation up front only when its guarantees suffice.
Effects can already have happened, including in a callback or cleanup.
MultipleErrors preserves both failures in the order they occurred.

```bosatsu
type IOError
```

#### Constructors

- `AccessDenied(context: String)`
- `AlreadyExists(context: String)`
- `BadFileDescriptor(context: String)`
- `BrokenPipe(context: String)`
- `CrossDeviceLink(context: String)`
- `Interrupted(context: String)`
- `InvalidArgument(context: String)`
- `InvalidUtf8(context: String)`
- `IsDirectory(context: String)`
- `MultipleErrors(context: String, first: IOError, second: IOError)`
- `NameTooLong(context: String)`
- `NoSpace(context: String)`
- `NotDirectory(context: String)`
- `NotEmpty(context: String)`
- `NotFound(context: String)`
- `Other(context: String, code: Int, message: String)`
- `QuotaExceeded(context: String)`
- `ReadOnlyFileSystem(context: String)`
- `TimedOut(context: String)`
- `TooManyOpenFiles(context: String)`
- `Unsupported(context: String)`
- `WouldBlock(context: String)`

## Values

<a id="value-error-to-string"></a>

### `error_to_String`

references: [`IOError`](#type-ioerror), [`String`](../Predef.html#type-string)

```bosatsu
def error_to_String(err: IOError) -> String
```

<a id="value-first-error"></a>

### `first_error`

references: [`IOError`](#type-ioerror)

```bosatsu
def first_error(err: IOError) -> IOError
```

<a id="value-flatten-errors"></a>

### `flatten_errors`

references: [`IOError`](#type-ioerror), [`List`](../Predef.html#type-list), [`Tuple2`](../Predef.html#type-tuple2)

```bosatsu
def flatten_errors(err: IOError) -> (IOError, List[IOError])
```