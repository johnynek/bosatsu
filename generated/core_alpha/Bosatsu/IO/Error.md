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

Why an IO operation failed. Every case but `MultipleErrors` is a single
error, and `context` says what the operation was doing or which path it
was using. `context` is text for a person to read. Match on the case to
choose what to do.

- `NotFound(context)`: the file, directory or program does not exist.
- `PermissionDenied(context)`: the host refused permission.
- `AlreadyExists(context)`: the name to create is already in use.
- `NotDirectory(context)`: a directory was needed and something else was
  found.
- `IsDirectory(context)`: a file was needed and a directory was found.
- `NotEmpty(context)`: the directory to remove still has entries.
- `TooManyOpenFiles(context)`: the process or the host has no more
  handles.
- `ReadOnlyFileSystem(context)`: the filesystem cannot be changed.
- `CrossDeviceLink(context)`: a move or a hard link would cross
  filesystems.
- `NoSpace(context)`: the device is full.
- `QuotaExceeded(context)`: the user has used all the space they may use.
- `NameTooLong(context)`: a path or one of its parts is too long for the
  host.
- `InvalidArgument(context)`: an argument is not one the operation
  accepts.
- `InvalidUtf8(context)`: bytes that had to be text are not valid UTF-8.
- `BadFileDescriptor(context)`: the handle is closed, or was not opened
  for this use.
- `Interrupted(context)`: a signal interrupted the operation.
- `WouldBlock(context)`: the operation would have to wait on a handle that
  does not allow it.
- `TimedOut(context)`: time ran out.
- `BrokenPipe(context)`: nothing is reading the other end.
- `Unsupported(context)`: this host or backend cannot do the operation or
  cannot give a guarantee it makes.
- `Other(context, code, message)`: any other error, with the host's own
  number and text for it.
- `MultipleErrors(context, first, second)`: two failures, in the order
  they happened. Either one can be a `MultipleErrors` too.

After `Unsupported`, choose a weaker operation only if its guarantees are
enough, and choose it before you start. Effects can already have happened
when an error arrives, including in a callback or in cleanup.

```bosatsu
type IOError
```

#### Constructors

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
- `PermissionDenied(context: String)`
- `QuotaExceeded(context: String)`
- `ReadOnlyFileSystem(context: String)`
- `TimedOut(context: String)`
- `TooManyOpenFiles(context: String)`
- `Unsupported(context: String)`
- `WouldBlock(context: String)`

## Values

<a id="value-error-to-string"></a>

### `error_to_String`

Returns a description of `err` for a person to read, such as
`not found: config.json`. It has no newline at the end. A `MultipleErrors`
shows its context and then both errors in brackets, as in
`write [no space left on device: file, permission denied: dir]`. Do not
match on the text, which can change.

references: [`IOError`](#type-ioerror), [`String`](../Predef.html#type-string)

```bosatsu
def error_to_String(err: IOError) -> String
```

<a id="value-first-error"></a>

### `first_error`

Returns the error that happened first. If `err` is a `MultipleErrors`,
that is the first of its first error, and so on down. Otherwise it is
`err` itself. The result is never a `MultipleErrors`, so it is safe to
match on for a decision.

references: [`IOError`](#type-ioerror)

```bosatsu
def first_error(err: IOError) -> IOError
```

<a id="value-flatten-errors"></a>

### `flatten_errors`

Returns every single error inside `err`, in the order they happened, as
the pair of the first one and a list of the rest. A single error gives
`(err, [])`. No error in the result is a `MultipleErrors`, and the
contexts of those are dropped. It works at any depth of nesting.

references: [`IOError`](#type-ioerror), [`List`](../Predef.html#type-list), [`Tuple2`](../Predef.html#type-tuple2)

```bosatsu
def flatten_errors(err: IOError) -> (IOError, List[IOError])
```
