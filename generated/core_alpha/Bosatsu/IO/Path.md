---
github.base_url=
---

# `Bosatsu/IO/Path`

source code:
- [`test_workspace/Bosatsu/IO/Path.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Path.bosatsu)

public dependencies: [`Bosatsu/Bytes`](../Bytes.html)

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

The name of a file or a directory, as the host spells it. It is never
empty and never contains a NUL. A `Path` is only a name: making one does
not touch the filesystem, and nothing need exist there.

Make one with `string_to_Path` or `bytes_to_Path`, which check their
input, or with `path_join`. POSIX paths contain arbitrary non-NUL bytes,
so a path need not be text. Windows paths use the supported Unicode subset
of Win32 syntax, with slash separators.

```bosatsu
type Path
```

## Values

<a id="value-bytes-to-path"></a>

### `bytes_to_Path`

Reads `bytes` as a path. On POSIX it returns `None` only for empty input
or an embedded NUL. On Windows it also returns `None` for invalid UTF-8 or
a path that `string_to_portable_Path` rejects. `path_to_Bytes` gives the
bytes back. No filesystem access is involved.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def bytes_to_Path(bytes: Bosatsu/Bytes::Bytes) -> Option[Path]
```

<a id="value-cmp-path"></a>

### `cmp_Path`

Compares the spellings of `left` and `right`, byte by byte. It is a total
order. `EQ` means that the bytes are the same, not that the paths name the
same file: `a/b` and `a//b` differ here. To compare open files, use
`same_file` in `Bosatsu/IO/File`.

references: [`Comparison`](../Predef.html#type-comparison), [`Path`](#type-path)

```bosatsu
def cmp_Path(left: Path, right: Path) -> Comparison
```

<a id="value-is-absolute"></a>

### `is_absolute`

Returns `True` if `path` starts at a root and does not depend on the
working directory. It looks only at the spelling, using the host's path
syntax.

references: [`Bool`](../Predef.html#type-bool), [`Path`](#type-path)

```bosatsu
def is_absolute(path: Path) -> Bool
```

<a id="value-is-file-name"></a>

### `is_file_name`

Returns `True` if all of `path` is one ordinary file name, which cannot
lead out of the directory it is used in. That excludes `.`, `..`, anything
with a slash and, on Windows, a drive prefix. The functions of
`Bosatsu/IO/File` whose names end in `_at` need such a name.

Check the whole input. Taking its basename first would accept `../child`.

references: [`Bool`](../Predef.html#type-bool), [`Path`](#type-path)

```bosatsu
def is_file_name(path: Path) -> Bool
```

<a id="value-path-display"></a>

### `path_display`

Returns text that shows `path` to a person. It works for every path.
Control characters, backslashes and bytes that are not UTF-8 are escaped,
as in `\x0a`, so the result stays on one line and different paths look
different.

It is for diagnostics only. Reading the result back with `string_to_Path`
can give a different path.

references: [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def path_display(path: Path) -> String
```

<a id="value-path-file-name"></a>

### `path_file_name`

Returns `Some` of the last nonempty component of `path`, including `.` or
`..`, or `None` for a root. Slashes at the end are ignored. The component
need not contain valid UTF-8.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def path_file_name(path: Path) -> Option[Path]
```

<a id="value-path-join"></a>

### `path_join`

Returns the path that `child` names when it is read relative to `base`.
That is `base`, a `/` unless `base` ends in one, and then `child`. If
`child` is absolute, it is the result and `base` is ignored.

It works on the spelling only and keeps `.` and `..`, so the result can be
outside `base`. If `child` comes from someone you do not trust, check it
with `is_file_name` first.

references: [`Path`](#type-path)

```bosatsu
def path_join(base: Path, child: Path) -> Path
```

<a id="value-path-parent"></a>

### `path_parent`

Returns `Some` of `path` without its last nonempty component, or `None`
for a root and for a single relative component, including `.` or `..`.

This is a lexical operation. `../foo` has parent `..` and `foo/..` has
parent `foo`. There is no IO to resolve symlinks or determine a canonical
parent.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def path_parent(path: Path) -> Option[Path]
```

<a id="value-path-sep"></a>

### `path_sep`

The separator between the parts of a path on this host: exactly `\` on
Windows and `/` on POSIX.

A stored `Path` uses `/` on both. On POSIX a backslash is a literal byte
in a file name.

references: [`String`](../Predef.html#type-string)

```bosatsu
path_sep: String
```

<a id="value-path-to-bytes"></a>

### `path_to_Bytes`

Returns the bytes of `path` as they are stored, with `/` between
components. They are never empty and never contain a zero byte.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Path`](#type-path)

```bosatsu
def path_to_Bytes(path: Path) -> Bosatsu/Bytes::Bytes
```

<a id="value-path-to-string"></a>

### `path_to_String`

Returns `Some` of the text of `path`, or `None` exactly when the stored
bytes are not valid UTF-8. To show any path to a person, use
`path_display`.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def path_to_String(path: Path) -> Option[String]
```

<a id="value-string-to-path"></a>

### `string_to_Path`

Reads `s` as a path on this host. On POSIX it encodes `s` as UTF-8 and
returns `None` only for empty input or a NUL. On Windows it follows the
rules of `string_to_portable_Path`.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def string_to_Path(s: String) -> Option[Path]
```

<a id="value-string-to-portable-path"></a>

### `string_to_portable_Path`

Reads `s` as a path that is valid on Windows and POSIX alike. Both slash
and backslash are separators on every host, and the result uses slashes.

Returns `Some` of the path, or `None` for empty input, ASCII controls
below 32, device namespaces, drive-relative paths, incomplete UNC paths,
or forbidden components. Those are reserved device names, forbidden
characters or a trailing space or dot, except `.` and `..`.

references: [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def string_to_portable_Path(s: String) -> Option[Path]
```
