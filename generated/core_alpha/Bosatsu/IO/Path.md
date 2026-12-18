---
github.base_url=
---

# `Bosatsu/IO/Path`

source code:
- [`test_workspace/Bosatsu/IO/Path.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Path.bosatsu)

public dependencies: [`Bosatsu/IO/Bytes`](Bytes.html)

## Index

- Types: [`Path`](#type-path)
- Values: [`bytes_to_Path`](#value-bytes-to-path), [`cmp_Path`](#value-cmp-path),
[`is_absolute`](#value-is-absolute), [`is_file_name`](#value-is-file-name),
[`path_display`](#value-path-display), [`path_file_name`](#value-path-file-name),
[`path_join`](#value-path-join), [`path_parent`](#value-path-parent), [`path_sep`](#value-path-sep),
[`path_to_Bytes`](#value-path-to-bytes), [`path_to_String`](#value-path-to-string),
[`string_to_Path`](#value-string-to-path),
[`string_to_portable_Path`](#value-string-to-portable-path)

## Types

<a id="type-path"></a>

### `Path`

Opaque outside this package because constructor is not exported.
POSIX paths contain arbitrary non-NUL bytes. Windows paths use the
supported Unicode subset of Win32 syntax, with slash separators.

```bosatsu
type Path
```

## Values

<a id="value-bytes-to-path"></a>

### `bytes_to_Path`

On POSIX return None only for empty input or an embedded NUL.
On Windows also return None for invalid UTF-8 or a path rejected by
string_to_portable_Path. No filesystem access is involved.

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def bytes_to_Path(bytes: Bosatsu/IO/Bytes::Bytes) -> Option[Path]
```

<a id="value-cmp-path"></a>

### `cmp_Path`

references: [`Comparison`](../Predef.html#type-comparison), [`Path`](#type-path)

```bosatsu
def cmp_Path(left: Path, right: Path) -> Comparison
```

<a id="value-is-absolute"></a>

### `is_absolute`

Classify the stored path lexically using the host's path syntax.

references: [`Bool`](../Predef.html#type-bool), [`Path`](#type-path)

```bosatsu
def is_absolute(path: Path) -> Bool
```

<a id="value-is-file-name"></a>

### `is_file_name`

Validate the whole input. Taking its basename would accept "../child".

references: [`Bool`](../Predef.html#type-bool), [`Path`](#type-path)

```bosatsu
def is_file_name(path: Path) -> Bool
```

<a id="value-path-display"></a>

### `path_display`

For diagnostics only. Even valid text can contain a newline or the
literal characters '\xff'. Escape controls and backslashes so these
stay on one line and a literal '\xff' is distinct from the byte 255.

references: [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def path_display(path: Path) -> String
```

<a id="value-path-file-name"></a>

### `path_file_name`

Return the last nonempty component, including "." or "..", or None
for a root. The component need not contain valid UTF-8.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def path_file_name(path: Path) -> Option[Path]
```

<a id="value-path-join"></a>

### `path_join`

references: [`Path`](#type-path)

```bosatsu
def path_join(base: Path, child: Path) -> Path
```

<a id="value-path-parent"></a>

### `path_parent`

Drop the last nonempty component. Return None for roots and for a
single relative component, including "." or "..". This is a lexical operation.
"../foo" has parent ".." and "foo/.." has parent "foo". There is no IO
to resolve symlinks or determine a canonical parent.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def path_parent(path: Path) -> Option[Path]
```

<a id="value-path-sep"></a>

### `path_sep`

The host separator is exactly "\\" on Windows and "/" on POSIX.
Stored paths use "/" as their separator on both. On POSIX a backslash
is a literal byte in a file name.

references: [`String`](../Predef.html#type-string)

```bosatsu
path_sep: String
```

<a id="value-path-to-bytes"></a>

### `path_to_Bytes`

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Path`](#type-path)

```bosatsu
def path_to_Bytes(path: Path) -> Bosatsu/IO/Bytes::Bytes
```

<a id="value-path-to-string"></a>

### `path_to_String`

Return None exactly when the stored bytes are not valid UTF-8.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def path_to_String(path: Path) -> Option[String]
```

<a id="value-string-to-path"></a>

### `string_to_Path`

On POSIX encode as UTF-8 and return None only for empty input or NUL.
On Windows use string_to_portable_Path and its rejection rules.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def string_to_Path(s: String) -> Option[Path]
```

<a id="value-string-to-portable-path"></a>

### `string_to_portable_Path`

Treat both slash and backslash as separators on every host. Return None
for empty input, ASCII controls below 32, device namespaces, drive-relative
paths, incomplete UNC paths, or forbidden components (reserved device
names, forbidden characters or a trailing space or dot, except "." and "..").

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def string_to_portable_Path(s: String) -> Option[Path]
```