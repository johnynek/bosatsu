---
github.base_url=
---

# `Bosatsu/IO/File`

source code:
- [`test_workspace/Bosatsu/IO/File.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/File.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/IO/Handle`](Handle.html), [`Bosatsu/IO/Path`](Path.html), [`Bosatsu/IO/Time`](Time.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`CreationMode`](#type-creationmode), [`FileKind`](#type-filekind),
[`FileStat`](#type-filestat), [`OpenMode`](#type-openmode), [`PosixMode`](#type-posixmode),
[`RenameMode`](#type-renamemode), [`TempFile`](#type-tempfile)
- Values: [`canonicalize`](#value-canonicalize), [`create_dir`](#value-create-dir),
[`create_dir_at`](#value-create-dir-at), [`create_file`](#value-create-file),
[`create_file_at`](#value-create-file-at), [`create_hard_link`](#value-create-hard-link),
[`create_hard_link_at`](#value-create-hard-link-at), [`create_symlink`](#value-create-symlink),
[`create_symlink_at`](#value-create-symlink-at), [`create_temp_dir`](#value-create-temp-dir),
[`create_temp_file`](#value-create-temp-file), [`ensure_dirs`](#value-ensure-dirs),
[`ensure_dirs_no_follow`](#value-ensure-dirs-no-follow),
[`int_to_PosixMode`](#value-int-to-posixmode), [`list_dir`](#value-list-dir),
[`list_dir_at`](#value-list-dir-at), [`open_at`](#value-open-at), [`open_dir`](#value-open-dir),
[`open_dir_at`](#value-open-dir-at), [`open_file`](#value-open-file),
[`open_file_follow`](#value-open-file-follow), [`posix_mode_to_Int`](#value-posix-mode-to-int),
[`read_link`](#value-read-link), [`read_link_at`](#value-read-link-at),
[`remove_dir`](#value-remove-dir), [`remove_dir_at`](#value-remove-dir-at),
[`remove_file`](#value-remove-file), [`remove_file_at`](#value-remove-file-at),
[`remove_tree`](#value-remove-tree), [`remove_tree_at`](#value-remove-tree-at),
[`rename`](#value-rename), [`rename_at`](#value-rename-at), [`replace_file`](#value-replace-file),
[`replace_file_at`](#value-replace-file-at), [`same_file`](#value-same-file), [`seek`](#value-seek),
[`set_mode`](#value-set-mode), [`set_mtime`](#value-set-mtime),
[`set_mtime_at`](#value-set-mtime-at), [`stat`](#value-stat), [`stat_at`](#value-stat-at),
[`stat_handle`](#value-stat-handle), [`sync`](#value-sync), [`truncate`](#value-truncate),
[`with_dir`](#value-with-dir), [`with_file`](#value-with-file),
[`with_file_follow`](#value-with-file-follow), [`with_new_file`](#value-with-new-file),
[`with_temp_file`](#value-with-temp-file)

## Types

<a id="type-creationmode"></a>

### `CreationMode`

Apply permissions at creation. On POSIX, Private requests 0600 for
files or 0700 for directories. The host can restrict access further.
If a policy is unsupported, DefaultPermissions accepts host defaults.
Do not make this substitution when private access is required.

```bosatsu
type CreationMode
```

#### Constructors

- `DefaultPermissions`
- `Private`
- `WithMode(mode: PosixMode)`

<a id="type-filekind"></a>

### `FileKind`

```bosatsu
type FileKind
```

#### Constructors

- `Dir`
- `File`
- `Other`
- `Symlink`

<a id="type-filestat"></a>

### `FileStat`

```bosatsu
type FileStat
```

#### Constructors

- `FileStat(kind: FileKind, size_bytes: Int, mtime: Bosatsu/IO/Time::Instant, posix_mode: Option[PosixMode])`

<a id="type-openmode"></a>

### `OpenMode`

```bosatsu
type OpenMode
```

#### Constructors

- `AppendExisting`
- `AppendOrCreate(permissions: CreationMode)`
- `CreateNew(permissions: CreationMode)`
- `Read`
- `ReadWriteExisting`
- `WriteExisting`

<a id="type-posixmode"></a>

### `PosixMode`

```bosatsu
type PosixMode
```

<a id="type-renamemode"></a>

### `RenameMode`

```bosatsu
type RenameMode
```

#### Constructors

- `NoReplace`
- `ReplaceExisting`

<a id="type-tempfile"></a>

### `TempFile`

```bosatsu
type TempFile
```

#### Constructors

- `TempFile(path: Bosatsu/IO/Path::Path, handle: Bosatsu/IO/Handle::Handle)`

## Values

<a id="value-canonicalize"></a>

### `canonicalize`

Resolve symlinks, "." and ".." to an absolute path. A missing component
or dangling link gives NotFound. Use this snapshot for display or a cache
key. A later lookup can resolve elsewhere. For confinement, open a trusted
directory and descend with *_at. For identity use same_file.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def canonicalize(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-create-dir"></a>

### `create_dir`

Create one directory. An existing entry is an error. If the mode is
unsupported, `create_dir(path, DefaultPermissions)` accepts host
defaults. This is unsuitable when private access is required.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_dir(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-dir-at"></a>

### `create_dir_at`

Create one child in the open directory. If unsupported, use
`create_dir(path_join(base, name), permissions)` for a validated name
under a trusted stable base. Parent lookup can follow symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-file"></a>

### `create_file`

Create exclusively. If the requested permissions are unsupported,
`create_file(path, DefaultPermissions)` retains exclusivity but uses
host defaults. Keep the error if privacy or no-follow open is required.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def create_file(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-create-file-at"></a>

### `create_file_at`

Create one child exclusively. If unsupported, use
`create_file(path_join(base, name), permissions)` for a validated name
under a trusted stable base. The parent can change between lookups.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def create_file_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-create-hard-link"></a>

### `create_hard_link`

Create a second name for an existing file or symlink. A symlink itself
gets the new name. Directories are errors, a name in use gives AlreadyExists
and crossing filesystems gives CrossDeviceLink. Never replaces a name.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_hard_link(existing: Bosatsu/IO/Path::Path, link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-hard-link-at"></a>

### `create_hard_link_at`

Link one child into an open directory. If unsupported, create_hard_link
resolves both parents again and requires trusted, stable paths.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_hard_link_at(
    existing_dir: Bosatsu/IO/Handle::Handle,
    existing_name: Bosatsu/IO/Path::Path,
    link_dir: Bosatsu/IO/Handle::Handle,
    link_name: Bosatsu/IO/Path::Path
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-symlink"></a>

### `create_symlink`

Create a symlink exclusively. The target is stored byte for byte and may
be missing. A relative target is interpreted from the link's directory
when followed. Use a trusted parent path. An existing entry is AlreadyExists.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_symlink(target: Bosatsu/IO/Path::Path, link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-symlink-at"></a>

### `create_symlink_at`

Create one link in an open directory. Only name must be a single ordinary
file name. The target can be absolute or contain parent components.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_symlink_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, target: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-temp-dir"></a>

### `create_temp_dir`

Create a private temporary directory. If unsupported, use
`create_dir(path, DefaultPermissions)` for a caller-chosen name only
when the host defaults are acceptable. This gives no privacy guarantee.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def create_temp_dir(dir: Option[Bosatsu/IO/Path::Path], prefix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-create-temp-file"></a>

### `create_temp_file`

Create a private file and return its original read/write handle.
If suffixes are unsupported, pass an empty suffix. If private creation
is unsupported, keep sensitive data in memory. For non-sensitive output
use `create_file(path, DefaultPermissions)` with a caller-chosen name.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string), [`TempFile`](#type-tempfile)

```bosatsu
def create_temp_file(dir: Option[Bosatsu/IO/Path::Path], prefix: String, suffix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, TempFile]
```

<a id="value-ensure-dirs"></a>

### `ensure_dirs`

Create missing directories by ordinary path lookup, following directory
symlinks. Use trusted paths only. Existing permissions stay unchanged.
If the mode is unsupported, `ensure_dirs(path, DefaultPermissions)`
accepts host defaults. Use `ensure_dirs_no_follow` to reject symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def ensure_dirs(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-ensure-dirs-no-follow"></a>

### `ensure_dirs_no_follow`

Create missing directories through open parents without following
symlinks. If unsupported, use `ensure_dirs(path, permissions)` only
when the whole path is trusted and following links is acceptable.
Both operations reject parent traversal and can leave partial progress.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def ensure_dirs_no_follow(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-int-to-posixmode"></a>

### `int_to_PosixMode`

references: [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`PosixMode`](#type-posixmode)

```bosatsu
def int_to_PosixMode(bits: Int) -> Option[PosixMode]
```

<a id="value-list-dir"></a>

### `list_dir`

List joined paths in native spelling order. This is the portable
directory listing operation. Entries may change before a later lookup.
On hosts without filesystem IO, take a list of paths as input.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list)

```bosatsu
def list_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[Bosatsu/IO/Path::Path]]
```

<a id="value-list-dir-at"></a>

### `list_dir_at`

List bare names relative to an open directory. If unsupported, use
`list_dir(base)` with the original trusted path. It resolves the base
again and returns joined paths instead of bare names.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list)

```bosatsu
def list_dir_at(dir: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[Bosatsu/IO/Path::Path]]
```

<a id="value-open-at"></a>

### `open_at`

Open one child through a directory handle. If unsupported, use
`open_file(path_join(base, name), mode)` only with a trusted stable
base and a validated name. Ancestors are resolved again.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-dir"></a>

### `open_dir`

Open a directory without following a final symlink. If directory
handles are unsupported, use `list_dir(path)` to enumerate by name
or `stat(path)` to inspect the entry. Neither pins the directory.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def open_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-dir-at"></a>

### `open_dir_at`

Open one child directory. If unsupported, use
`list_dir(path_join(base, name))` to enumerate a validated child
under a trusted stable base. Path lookup can follow symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def open_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-file"></a>

### `open_file`

Open a file without following a final symlink. If a creation mode
is unsupported, use `DefaultPermissions` only when host defaults are
acceptable. If no-follow opens are unavailable, or the file is a link,
use `open_file_follow` on a trusted path. Never check, then open.
The caller owns the handle and must `close` it. Prefer `with_file`,
which closes on every exit, including cancellation.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_file(path: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-file-follow"></a>

### `open_file_follow`

Open a file by ordinary path lookup, following symlinks including a
final one, as Bazel test data needs. Use trusted paths only: whoever
can replace an entry on the path can redirect the open. `CreateNew`
still fails on an existing link; `AppendOrCreate` follows a dangling one.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_file_follow(path: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-posix-mode-to-int"></a>

### `posix_mode_to_Int`

references: [`Int`](../Predef.html#type-int), [`PosixMode`](#type-posixmode)

```bosatsu
def posix_mode_to_Int(mode: PosixMode) -> Int
```

<a id="value-read-link"></a>

### `read_link`

Read the stored target, including the bytes of a dangling link. A non-link
yields InvalidArgument. Use a trusted parent path. The result describes
the entry at the time of the read and confers no authority to follow it.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def read_link(link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-read-link-at"></a>

### `read_link_at`

Read one link relative to an open directory. If the host cannot perform a
descriptor-relative lookup, both symlink operations with _at are Unsupported.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def read_link_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-remove-dir"></a>

### `remove_dir`

Remove an empty directory. If typed removal is unsupported, leave it
in place. Use `list_dir(path)` to report its contents. Listing first
cannot make a later untyped deletion safe.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-dir-at"></a>

### `remove_dir_at`

Remove one empty child directory. If unsupported, use
`remove_dir(path_join(base, name))` for a validated name under a
trusted stable base. It resolves the parent again.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-file"></a>

### `remove_file`

Unlink a file or symlink. If typed removal is unsupported, leave the
entry in place. `stat(path)` can inspect it but cannot authorize a
later deletion safely.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_file(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-file-at"></a>

### `remove_file_at`

Unlink one child. If unsupported, use `remove_file(path_join(base, name))`
only for a validated name and trusted stable base. It resolves the
parent again. If typed removal is unavailable, leave the entry intact.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_file_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-tree"></a>

### `remove_tree`

Remove a directory and its contents without descending through links.
If unsupported, use `remove_dir(path)` for an empty directory or
`remove_file` for known individual files under trusted stable paths.
There is no safe portable recursive fallback. Partial removal is possible.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_tree(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-tree-at"></a>

### `remove_tree_at`

Remove a directory tree relative to an open parent without descending
through symlinks. If unsupported, use `remove_dir` for a known empty
directory under a trusted stable path. No portable recursive substitute
has this safety property. A failure can leave a partially removed tree.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_tree_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-rename"></a>

### `rename`

Move an entry atomically. If `NoReplace` is unsupported, use
`create_file(dst, permissions)` to reserve fresh output exclusively
when a move is unnecessary. Choose `ReplaceExisting` only if overwriting
is acceptable. There is no portable atomic move without overwrite.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`RenameMode`](#type-renamemode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def rename(src: Bosatsu/IO/Path::Path, dst: Bosatsu/IO/Path::Path, mode: RenameMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-rename-at"></a>

### `rename_at`

Move an entry between open parents. If unsupported and overwriting
is acceptable, use `rename(src, dst, ReplaceExisting)` on a single
filesystem with trusted stable parents and validated names. For
exclusive new output choose `create_file`. Never emulate `NoReplace`
with an existence check.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`RenameMode`](#type-renamemode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def rename_at(
    src_dir: Bosatsu/IO/Handle::Handle,
    src_name: Bosatsu/IO/Path::Path,
    dst_dir: Bosatsu/IO/Handle::Handle,
    dst_name: Bosatsu/IO/Path::Path,
    mode: RenameMode
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-replace-file"></a>

### `replace_file`

Stage beside the destination, then atomically replace its entry.
Keep the parent path stable and control the staging name throughout.
If atomic replacement is unsupported, `with_new_file` can write a fresh
name, visible during writing. Never retry a writer automatically.
Use `replace_file_at` to pin the directory across operations.
Atomic replacement alone does not ensure crash durability.
If the writer fails or is canceled, the staging entry is removed and the
destination keeps its old contents. A cancellation that arrives while
the rename is in flight lets it finish, so the program can end as
canceled with the new contents in place.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def replace_file[a](
    path: Bosatsu/IO/Path::Path,
    permissions: CreationMode,
    write: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-replace-file-at"></a>

### `replace_file_at`

Publish after writing, flushing and closing in the open directory.
Protect the staging entry. Publication alone does not ensure crash
durability. If relative IO is unsupported, use
`replace_file(path_join(base, name), permissions, write)` only with a
validated name and a trusted stable base. Choose before running the writer.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def replace_file_at[a](
    dir: Bosatsu/IO/Handle::Handle,
    name: Bosatsu/IO/Path::Path,
    permissions: CreationMode,
    write: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-same-file"></a>

### `same_file`

Compare the identities of two open objects. If unsupported, reuse one
handle for both operations. For a spelling comparison only, use
`cmp_Path`. No portable comparison of paths establishes file identity.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def same_file(left: Bosatsu/IO/Handle::Handle, right: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bool]
```

<a id="value-seek"></a>

### `seek`

Set an absolute byte offset on a seekable file. If unsupported, consume
bytes sequentially with `read_bytes`. To revisit data, keep the bytes
you need. Streams have no portable rewind operation.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Unit`](../Predef.html#type-unit)

```bosatsu
def seek(h: Bosatsu/IO/Handle::Handle, offset: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mode"></a>

### `set_mode`

Change the mode of this open object. If unsupported, choose `Private`
or `WithMode` at creation on POSIX. There is no portable way to change
permissions on an existing object without risking a different lookup.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`PosixMode`](#type-posixmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mode(h: Bosatsu/IO/Handle::Handle, mode: PosixMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mtime"></a>

### `set_mtime`

Change the open object's modification time, preserving its access time.
The host can round the time (by up to two seconds on some filesystems).
An unrepresentable time gives InvalidArgument. If unsupported, as for
regular files on the JVM, use set_mtime_at with the open parent.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Time::Instant`](Time.html#type-instant), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mtime(h: Bosatsu/IO/Handle::Handle, mtime: Bosatsu/IO/Time::Instant) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mtime-at"></a>

### `set_mtime_at`

Change one child's modification time. A final symlink is itself the
object changed. If the host cannot do this safely, return Unsupported.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/IO/Time::Instant`](Time.html#type-instant), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mtime_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, mtime: Bosatsu/IO/Time::Instant) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-stat"></a>

### `stat`

Inspect the current entry, including a final symlink. Missing entries
yield `None`. This portable snapshot cannot guarantee a later lookup
will resolve to the same object. Without filesystem IO, functions such
as `path_file_name` can inspect the spelling only.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat), [`Option`](../Predef.html#type-option)

```bosatsu
def stat(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[FileStat]]
```

<a id="value-stat-at"></a>

### `stat_at`

Inspect one child relative to an open directory. If unsupported, use
`stat(path_join(base, name))` for a validated name under a trusted
stable base. The lookup can observe a different parent.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat), [`Option`](../Predef.html#type-option)

```bosatsu
def stat_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[FileStat]]
```

<a id="value-stat-handle"></a>

### `stat_handle`

Read metadata from the open object. If unsupported (including regular
files on the JVM), use `stat(path)` for a snapshot of the current entry.
A concurrent rename can make that snapshot describe a different object.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat)

```bosatsu
def stat_handle(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, FileStat]
```

<a id="value-sync"></a>

### `sync`

Request filesystem synchronization. Directory sync can be unsupported.
For a writable stream, `flush` drains runtime buffers only. There is no
portable substitute for durable storage or directory synchronization.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sync(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-truncate"></a>

### `truncate`

Change the length of a writable file while preserving the cursor. The
JVM supports shrinking only. If extension is unsupported, sequential
`write_bytes` can add data at EOF when you control the file and cursor.
For fresh output use `with_new_file`, which creates a different object.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Unit`](../Predef.html#type-unit)

```bosatsu
def truncate(h: Bosatsu/IO/Handle::Handle, size: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-with-dir"></a>

### `with_dir`

Lend a directory handle and close it on either result. If opening
directories is unsupported, use `list_dir(path)` on a trusted path
and work with the returned paths. This gives up stable parent identity.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def with_dir[a](
    path: Bosatsu/IO/Path::Path,
    use: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-with-file"></a>

### `with_file`

Open, lend and close a file. The close runs when use returns, fails
or is canceled. For unsupported creation permissions,
choose `DefaultPermissions` only if appropriate. There is no portable
substitute for no-follow open. Never replay a callback on failure.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def with_file[a](
    path: Bosatsu/IO/Path::Path,
    mode: OpenMode,
    use: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-with-file-follow"></a>

### `with_file_follow`

Open with `open_file_follow`, lend and close the handle. Use trusted
paths only. Never replay a callback on failure.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def with_file_follow[a](
    path: Bosatsu/IO/Path::Path,
    mode: OpenMode,
    use: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-with-new-file"></a>

### `with_new_file`

Create exclusively and close after use. If the creation mode is
unsupported, `with_new_file(path, DefaultPermissions, use)` accepts
host defaults. An error from use or cleanup can leave a file behind.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def with_new_file[a](
    path: Bosatsu/IO/Path::Path,
    permissions: CreationMode,
    use: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-with-temp-file"></a>

### `with_temp_file`

Close and unlink a private temporary file after use, also when use fails
or is canceled. Control its name until cleanup. Pass an empty suffix if
suffixes are unsupported.
If private creation or typed removal is unavailable, keep intermediate
data in `Bytes`. No portable disk alternative guarantees private access.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string), [`TempFile`](#type-tempfile)

```bosatsu
def with_temp_file[a](
    dir: Option[Bosatsu/IO/Path::Path],
    prefix: String,
    suffix: String,
    use: TempFile -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```