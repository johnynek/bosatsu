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
[`list_dir_handle`](#value-list-dir-handle), [`open_dir`](#value-open-dir),
[`open_dir_at`](#value-open-dir-at), [`open_file`](#value-open-file),
[`open_file_at`](#value-open-file-at), [`open_file_follow`](#value-open-file-follow),
[`posix_mode_to_Int`](#value-posix-mode-to-int), [`read_link`](#value-read-link),
[`read_link_at`](#value-read-link-at), [`remove_dir`](#value-remove-dir),
[`remove_dir_at`](#value-remove-dir-at), [`remove_file`](#value-remove-file),
[`remove_file_at`](#value-remove-file-at), [`remove_tree`](#value-remove-tree),
[`remove_tree_at`](#value-remove-tree-at), [`rename`](#value-rename),
[`rename_at`](#value-rename-at), [`replace_file`](#value-replace-file),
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

The permissions of a new file or directory. They are applied as it is
created, so there is no moment when others have more access. Existing
files keep theirs.

- `Private`: only the owner has access. On POSIX this requests 0600 for
  files or 0700 for directories.
- `DefaultPermissions`: whatever the host gives a new file.
- `WithMode(mode)`: these permission bits, on POSIX.

The host can restrict access further, as the umask does. If a policy is
unsupported, `DefaultPermissions` accepts host defaults. Do not make this
substitution when private access is required.

```bosatsu
type CreationMode
```

#### Constructors

- `DefaultPermissions`
- `Private`
- `WithMode(mode: PosixMode)`

<a id="type-filekind"></a>

### `FileKind`

What an entry of a directory is.

- `File`: a regular file.
- `Dir`: a directory.
- `Symlink`: a symbolic link, whatever it points to.
- `Other`: anything else, such as a socket or a device.

```bosatsu
type FileKind
```

#### Constructors <!-- type-filekind -->

- `Dir`
- `File`
- `Other`
- `Symlink`

<a id="type-filestat"></a>

### `FileStat`

What the host knows about a file, a directory or another entry at one
moment.

- `kind`: what it is.
- `size_bytes`: the length of a regular file in bytes. For anything else
  it depends on the host.
- `mtime`: when the contents last changed.
- `posix_mode`: its permission bits, or `None` on a host that has none.

```bosatsu
type FileStat
```

#### Constructors <!-- type-filestat -->

- `FileStat(kind: FileKind, size_bytes: Int, mtime: Bosatsu/IO/Time::Instant, posix_mode: Option[PosixMode])`

<a id="type-openmode"></a>

### `OpenMode`

What a file is opened for.

- `Read`: read from the start. The file must exist.
- `WriteExisting`: write from the start. The file must exist.
- `ReadWriteExisting`: read and write from the start. The file must exist.
- `AppendExisting`: write at the end. The file must exist.
- `AppendOrCreate(permissions)`: write at the end. A missing file is
  created with `permissions`.
- `CreateNew(permissions)`: create the file with `permissions` and write
  it. The name must not be in use.

A missing file gives `NotFound`, and `CreateNew` on a name in use gives
`AlreadyExists`. No mode empties an existing file. Call `truncate` for
that, or `replace_file` to change the contents in one step.

```bosatsu
type OpenMode
```

#### Constructors <!-- type-openmode -->

- `AppendExisting`
- `AppendOrCreate(permissions: CreationMode)`
- `CreateNew(permissions: CreationMode)`
- `Read`
- `ReadWriteExisting`
- `WriteExisting`

<a id="type-posixmode"></a>

### `PosixMode`

The permission bits of a file or a directory on POSIX: a number from 0
through 4095, usually written in octal. The low nine bits say whether the
owner, the group and everyone else can read, write and execute. The three
above them are the special bits. Make one with `int_to_PosixMode`.

```bosatsu
type PosixMode
```

<a id="type-renamemode"></a>

### `RenameMode`

What `rename` does when the new name is already in use.

- `NoReplace`: fail with `AlreadyExists` and change nothing.
- `ReplaceExisting`: replace the old entry in one atomic step.

```bosatsu
type RenameMode
```

#### Constructors <!-- type-renamemode -->

- `NoReplace`
- `ReplaceExisting`

<a id="type-tempfile"></a>

### `TempFile`

A new temporary file.

- `path`: its name.
- `handle`: the handle that created it, open for reading and writing.

```bosatsu
type TempFile
```

#### Constructors <!-- type-tempfile -->

- `TempFile(path: Bosatsu/IO/Path::Path, handle: Bosatsu/IO/Handle::Handle)`

## Values

<a id="value-canonicalize"></a>

### `canonicalize`

Succeeds with the absolute path of what `path` names, with symlinks, `.`
and `..` resolved. A missing component or dangling link gives `NotFound`.

Use this snapshot for display or a cache key. A later lookup can resolve
elsewhere. For confinement, open a trusted directory and descend with the
`_at` functions. For identity use `same_file`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def canonicalize(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-create-dir"></a>

### `create_dir`

Creates the directory `path` with these `permissions`. Its parent must
exist. A name in use gives `AlreadyExists`, even if it is a directory. To
create the parents too, use `ensure_dirs`.

If the mode is unsupported, `create_dir(path, DefaultPermissions)` accepts
host defaults. This is unsuitable when private access is required.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_dir(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-dir-at"></a>

### `create_dir_at`

Creates a directory in an open directory.

- `dir`: the open directory, from `open_dir` or `with_dir`.
- `name`: the name of the new directory in `dir`. It must satisfy
  `is_file_name`. A name in use gives `AlreadyExists`.
- `permissions`: the permissions of the new directory.

If unsupported, use `create_dir(path_join(base, name), permissions)` for a
validated name under a trusted stable base. Parent lookup can follow
symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-file"></a>

### `create_file`

Creates the file `path` with these `permissions` and succeeds with a
handle for writing it. If the name is already in use, even by a symlink,
it fails with `AlreadyExists`. This is `open_file` with `CreateNew`, and
the caller must `close` the handle.

If the requested permissions are unsupported,
`create_file(path, DefaultPermissions)` retains exclusivity but uses host
defaults. Keep the error if privacy or no-follow open is required.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def create_file(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-create-file-at"></a>

### `create_file_at`

Creates a file in an open directory and succeeds with a handle for writing
it, which the caller must `close`.

- `dir`: the directory, from `open_dir` or `with_dir`.
- `name`: the name of the file in `dir`. It must satisfy `is_file_name`. A
  name in use gives `AlreadyExists`.
- `permissions`: the permissions of the new file.

If unsupported, use `create_file(path_join(base, name), permissions)` for
a validated name under a trusted stable base. The parent can change
between lookups.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode)

```bosatsu
def create_file_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-create-hard-link"></a>

### `create_hard_link`

Gives the file `existing` the second name `link`. Both names then stand
for the same file, so writing through one shows in the other, and removing
one leaves the other.

If `existing` is a symlink, the symlink itself gets the new name.
Directories are errors, a name in use gives `AlreadyExists` and crossing
filesystems gives `CrossDeviceLink`. It never replaces a name.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_hard_link(existing: Bosatsu/IO/Path::Path, link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-hard-link-at"></a>

### `create_hard_link_at`

Gives a file a second name, as `create_hard_link` does, using open
directories.

- `existing_dir`, `existing_name`: the directory and name of the file.
- `link_dir`, `link_name`: the directory and name to add. The directory
  can be the same one.

Both names must satisfy `is_file_name`.

If unsupported, `create_hard_link` resolves both parents again and
requires trusted, stable paths.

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

Creates a symbolic link.

- `target`: what the link points to. It is stored byte for byte and may be
  missing. A relative target is interpreted from the link's directory when
  followed, not from the working directory.
- `link`: the name of the link. A name in use gives `AlreadyExists`.

Use a trusted parent path.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_symlink(target: Bosatsu/IO/Path::Path, link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-symlink-at"></a>

### `create_symlink_at`

Creates a symbolic link in an open directory.

- `dir`: the directory, from `open_dir` or `with_dir`.
- `name`: the name of the link in `dir`. It must satisfy `is_file_name`.
- `target`: what the link points to. It can be absolute or contain parent
  components.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def create_symlink_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, target: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-create-temp-dir"></a>

### `create_temp_dir`

Creates a new empty directory with a name nobody can guess, which only the
owner can access. Succeeds with its path. The caller must remove it, for
example with `remove_tree`.

- `dir`: the directory to create it in, or `None` for the host's directory
  for temporary files.
- `prefix`: text to start the name with. It can be empty. A slash, a
  backslash or a control character gives `InvalidArgument`.

If unsupported, use `create_dir(path, DefaultPermissions)` for a
caller-chosen name only when the host defaults are acceptable. This gives
no privacy guarantee.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def create_temp_dir(dir: Option[Bosatsu/IO/Path::Path], prefix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-create-temp-file"></a>

### `create_temp_file`

Creates a new empty file with a name nobody can guess, which only the
owner can access.

- `dir`: the directory to create it in, or `None` for the host's directory
  for temporary files.
- `prefix`: text to start the name with. It can be empty.
- `suffix`: text to end the name with, such as `.json`. It can be empty.

Succeeds with the path and a handle open for reading and writing. The
caller must close the handle and remove the file. `with_temp_file` does
both. A slash, a backslash or a control character in `prefix` or `suffix`
gives `InvalidArgument`.

If suffixes are unsupported, pass an empty suffix. If private creation is
unsupported, keep sensitive data in memory. For non-sensitive output use
`create_file(path, DefaultPermissions)` with a caller-chosen name.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string), [`TempFile`](#type-tempfile)

```bosatsu
def create_temp_file(dir: Option[Bosatsu/IO/Path::Path], prefix: String, suffix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, TempFile]
```

<a id="value-ensure-dirs"></a>

### `ensure_dirs`

Creates the directory `path` and any of its parents that are missing. It
succeeds if they already exist, and leaves their permissions unchanged.
New ones get `permissions`. A path with a `..` component is rejected
before anything is created, and an IO error can leave some of the
directories in place.

It uses ordinary path lookup and follows directory symlinks, so use
trusted paths only. If the mode is unsupported,
`ensure_dirs(path, DefaultPermissions)` accepts host defaults. Use
`ensure_dirs_no_follow` to reject symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def ensure_dirs(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-ensure-dirs-no-follow"></a>

### `ensure_dirs_no_follow`

Creates the directory `path` and any of its parents that are missing, as
`ensure_dirs` does, but fails if any component is a symlink. New
directories get `permissions`. It goes down through open parents, so a
directory replaced meanwhile cannot redirect it.

If unsupported, use `ensure_dirs(path, permissions)` only when the whole
path is trusted and following links is acceptable. Both operations reject
parent traversal and can leave partial progress.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CreationMode`](#type-creationmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def ensure_dirs_no_follow(path: Bosatsu/IO/Path::Path, permissions: CreationMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-int-to-posixmode"></a>

### `int_to_PosixMode`

Returns `Some` of the mode with these `bits`, or `None` if `bits` is not
from 0 through 4095. For example, `int_to_PosixMode(0o644)` lets the owner
write and everyone read.

references: [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`PosixMode`](#type-posixmode)

```bosatsu
def int_to_PosixMode(bits: Int) -> Option[PosixMode]
```

<a id="value-list-dir"></a>

### `list_dir`

Succeeds with the entries of the directory `path`, each joined to `path`,
so they can be opened directly. They are sorted by the bytes of their
names, and `.` and `..` are left out.

This is the portable directory listing operation. Entries may change
before a later lookup. On hosts without filesystem IO, take a list of
paths as input.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list)

```bosatsu
def list_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[Bosatsu/IO/Path::Path]]
```

<a id="value-list-dir-handle"></a>

### `list_dir_handle`

Succeeds with the names of the entries of the open directory `dir`. They
are bare names, for the `_at` functions. They are sorted by their bytes,
and `.` and `..` are left out.

If unsupported, use `list_dir(base)` with the original trusted path. It
resolves the base again and returns joined paths instead of bare names.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list)

```bosatsu
def list_dir_handle(dir: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[Bosatsu/IO/Path::Path]]
```

<a id="value-open-dir"></a>

### `open_dir`

Opens the directory `path` and succeeds with a handle for the `_at`
functions. The handle keeps standing for the same directory if it is
renamed. If `path` itself is a symlink, it fails. The caller must `close`
the handle. Prefer `with_dir`.

If directory handles are unsupported, use `list_dir(path)` to enumerate by
name or `stat(path)` to inspect the entry. Neither pins the directory.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def open_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-dir-at"></a>

### `open_dir_at`

Opens the directory `name` in the open directory `dir` and succeeds with
its handle, which the caller must `close`. It does not follow a symlink.
`name` must satisfy `is_file_name`. Going down one name at a time this way
cannot leave the first directory.

If unsupported, use `list_dir(path_join(base, name))` to enumerate a
validated child under a trusted stable base. Path lookup can follow
symlinks.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def open_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-file"></a>

### `open_file`

Opens the file `path` for what `mode` says and succeeds with its handle.
If `path` itself is a symlink, it fails. Symlinks earlier in the path are
followed.

The caller owns the handle and must `close` it. Prefer `with_file`, which
closes on every exit, including cancellation.

If a creation mode is unsupported, use `DefaultPermissions` only when host
defaults are acceptable. If no-follow opens are unavailable, or the file
is a link, use `open_file_follow` on a trusted path. Never check, then
open.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_file(path: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-file-at"></a>

### `open_file_at`

Opens a file in an open directory. It works even if the directory has
moved, and never follows a symlink.

- `dir`: the directory, from `open_dir` or `with_dir`.
- `name`: the name of the file in `dir`. It must satisfy `is_file_name`,
  or the result is `InvalidArgument`.
- `mode`: what to open it for.

Succeeds with a handle that the caller must `close`.

If unsupported, use `open_file(path_join(base, name), mode)` only with a
trusted stable base and a validated name. Ancestors are resolved again.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_file_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-open-file-follow"></a>

### `open_file_follow`

Opens the file `path` for what `mode` says and succeeds with its handle,
as `open_file` does, but follows symlinks including a final one, as Bazel
test data needs. The caller must `close` the handle.

Use trusted paths only: whoever can replace an entry on the path can
redirect the open. `CreateNew` still fails on an existing link;
`AppendOrCreate` follows a dangling one.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`OpenMode`](#type-openmode)

```bosatsu
def open_file_follow(path: Bosatsu/IO/Path::Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Handle::Handle]
```

<a id="value-posix-mode-to-int"></a>

### `posix_mode_to_Int`

Returns the bits of `mode`, from 0 through 4095.

references: [`Int`](../Predef.html#type-int), [`PosixMode`](#type-posixmode)

```bosatsu
def posix_mode_to_Int(mode: PosixMode) -> Int
```

<a id="value-read-link"></a>

### `read_link`

Succeeds with the target stored in the symlink `link`, byte for byte, also
when the target is missing. An entry that is not a symlink gives
`InvalidArgument`.

Use a trusted parent path. The result describes the entry at the time of
the read and confers no authority to follow it.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def read_link(link: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-read-link-at"></a>

### `read_link_at`

Succeeds with the target stored in the symlink `name` of the open
directory `dir`, as `read_link` does. `name` must satisfy `is_file_name`.

If the host cannot perform a descriptor-relative lookup, both symlink
operations with `_at` are `Unsupported`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def read_link_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-remove-dir"></a>

### `remove_dir`

Removes the directory `path`, which must be empty. A directory with
entries gives `NotEmpty`. To remove the entries too, use `remove_tree`.

If typed removal is unsupported, leave it in place. Use `list_dir(path)`
to report its contents. Listing first cannot make a later untyped deletion
safe.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_dir(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-dir-at"></a>

### `remove_dir_at`

Removes the empty directory `name` from the open directory `dir`, as
`remove_dir` does. `name` must satisfy `is_file_name`.

If unsupported, use `remove_dir(path_join(base, name))` for a validated
name under a trusted stable base. It resolves the parent again.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_dir_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-file"></a>

### `remove_file`

Removes the name `path` of a file or a symlink. A symlink is removed
itself and not its target. A directory is an error. Handles that have the
file open keep working on POSIX.

If typed removal is unsupported, leave the entry in place. `stat(path)`
can inspect it but cannot authorize a later deletion safely.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_file(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-file-at"></a>

### `remove_file_at`

Removes the file or symlink `name` from the open directory `dir`, as
`remove_file` does. `name` must satisfy `is_file_name`.

If unsupported, use `remove_file(path_join(base, name))` only for a
validated name and trusted stable base. It resolves the parent again. If
typed removal is unavailable, leave the entry intact.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_file_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-tree"></a>

### `remove_tree`

Removes the directory `path` with everything in it. Symlinks inside are
removed themselves and never followed. `path` must be a directory, and a
filesystem root is rejected. Partial removal is possible if it fails.

If unsupported, use `remove_dir(path)` for an empty directory or
`remove_file` for known individual files under trusted stable paths. There
is no safe portable recursive fallback.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_tree(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-remove-tree-at"></a>

### `remove_tree_at`

Removes the directory `name`, with everything in it, from the open
directory `dir`. Symlinks inside are removed themselves and never
followed. `name` must satisfy `is_file_name`.

A failure can leave a partially removed tree. If unsupported, use
`remove_dir` for a known empty directory under a trusted stable path. No
portable recursive substitute has this safety property.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove_tree_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-rename"></a>

### `rename`

Moves an entry to another name in one atomic step, so others see the old
name or the new one and never a partial move.

- `src`: the current name. A symlink is moved itself.
- `dst`: the new name. It must be on the same filesystem, or the result is
  `CrossDeviceLink`.
- `mode`: what to do if `dst` is already in use.

If `NoReplace` is unsupported, use `create_file(dst, permissions)` to
reserve fresh output exclusively when a move is unnecessary. Choose
`ReplaceExisting` only if overwriting is acceptable. There is no portable
atomic move without overwrite.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`RenameMode`](#type-renamemode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def rename(src: Bosatsu/IO/Path::Path, dst: Bosatsu/IO/Path::Path, mode: RenameMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-rename-at"></a>

### `rename_at`

Moves an entry in one atomic step, as `rename` does, using open
directories.

- `src_dir`, `src_name`: the directory and current name of the entry.
- `dst_dir`, `dst_name`: the directory and name to move it to. The
  directory can be the same one.
- `mode`: what to do if the new name is already in use.

Both names must satisfy `is_file_name`.

If unsupported and overwriting is acceptable, use
`rename(src, dst, ReplaceExisting)` on a single filesystem with trusted
stable parents and validated names. For exclusive new output choose
`create_file`. Never emulate `NoReplace` with an existence check.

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

Replaces the contents of a file in one step. Anyone who opens it sees all
of the old contents or all of the new ones.

- `path`: the file to replace. It need not exist. If it is a symlink, the
  link is replaced and not its target.
- `permissions`: the permissions of the new file. Those of the old one are
  not kept.
- `write`: takes a handle and returns the program that writes all of the
  new contents. Its value is the result.

It writes to a new file beside the destination, then atomically replaces
its entry. If the writer fails or is canceled, the staging entry is
removed and the destination keeps its old contents. A cancellation that
arrives while the rename is in flight lets it finish, so the program can
end as canceled with the new contents in place.

Keep the parent path stable and control the staging name throughout. Use
`replace_file_at` to pin the directory across operations. Atomic
replacement alone does not ensure crash durability.

If atomic replacement is unsupported, `with_new_file` can write a fresh
name, visible during writing. Never retry a writer automatically.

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

Replaces the contents of a file in an open directory in one step, as
`replace_file` does. It keeps using the same directory even if that is
renamed meanwhile.

- `dir`: the directory, from `open_dir` or `with_dir`.
- `name`: the name of the file in `dir`. It must satisfy `is_file_name`.
  The file need not exist.
- `permissions`: the permissions of the new file.
- `write`: takes a handle and returns the program that writes all of the
  new contents. Its value is the result.

Protect the staging entry. Publication alone does not ensure crash
durability. If relative IO is unsupported, use
`replace_file(path_join(base, name), permissions, write)` only with a
validated name and a trusted stable base. Choose before running the
writer.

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

Succeeds with `True` if `left` and `right` have the same file or directory
open, even if they were opened by different names.

If unsupported, reuse one handle for both operations. For a spelling
comparison only, use `cmp_Path`. No portable comparison of paths
establishes file identity.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def same_file(left: Bosatsu/IO/Handle::Handle, right: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bool]
```

<a id="value-seek"></a>

### `seek`

Moves the position of the file `h`, where the next read or write starts,
to `offset` bytes from the start. A negative `offset` gives
`InvalidArgument`.

If unsupported, consume bytes sequentially with `read_bytes`. To revisit
data, keep the bytes you need. Streams have no portable rewind operation.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Unit`](../Predef.html#type-unit)

```bosatsu
def seek(h: Bosatsu/IO/Handle::Handle, offset: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mode"></a>

### `set_mode`

Changes the permission bits of the object that `h` has open to `mode`.

If unsupported, choose `Private` or `WithMode` at creation on POSIX. There
is no portable way to change permissions on an existing object without
risking a different lookup.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`PosixMode`](#type-posixmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mode(h: Bosatsu/IO/Handle::Handle, mode: PosixMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mtime"></a>

### `set_mtime`

Sets the modification time of the object that `h` has open to `mtime`. The
access time does not change. The host can round the time (by up to two
seconds on some filesystems). An unrepresentable time gives
`InvalidArgument`.

If unsupported, as for regular files on the JVM, use `set_mtime_at` with
the open parent.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Time::Instant`](Time.html#type-instant), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mtime(h: Bosatsu/IO/Handle::Handle, mtime: Bosatsu/IO/Time::Instant) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-set-mtime-at"></a>

### `set_mtime_at`

Sets the modification time of one entry of an open directory.

- `dir`: the directory, from `open_dir` or `with_dir`.
- `name`: the name of the entry in `dir`. It must satisfy `is_file_name`.
  A symlink is changed itself and not followed.
- `mtime`: the new time, which the host can round.

If the host cannot do this safely, it returns `Unsupported`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/IO/Time::Instant`](Time.html#type-instant), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def set_mtime_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path, mtime: Bosatsu/IO/Time::Instant) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-stat"></a>

### `stat`

Succeeds with `Some` of the metadata of the entry `path`, or `None` if
there is no such entry. A final symlink is described itself and not
followed.

This portable snapshot cannot guarantee a later lookup will resolve to the
same object. Without filesystem IO, functions such as `path_file_name` can
inspect the spelling only.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat), [`Option`](../Predef.html#type-option)

```bosatsu
def stat(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[FileStat]]
```

<a id="value-stat-at"></a>

### `stat_at`

Succeeds with `Some` of the metadata of the entry `name` of the open
directory `dir`, or `None` if there is no such entry. A symlink is
described itself and not followed. `name` must satisfy `is_file_name`.

If unsupported, use `stat(path_join(base, name))` for a validated name
under a trusted stable base. The lookup can observe a different parent.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat), [`Option`](../Predef.html#type-option)

```bosatsu
def stat_at(dir: Bosatsu/IO/Handle::Handle, name: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[FileStat]]
```

<a id="value-stat-handle"></a>

### `stat_handle`

Succeeds with the metadata of the object that `h` has open, even if it has
since been renamed.

If unsupported (including regular files on the JVM), use `stat(path)` for
a snapshot of the current entry. A concurrent rename can make that
snapshot describe a different object.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat)

```bosatsu
def stat_handle(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, FileStat]
```

<a id="value-sync"></a>

### `sync`

Asks the host to put everything written to `h` on the storage device, and
waits for it. For a directory, that is its list of names. Directory sync
can be unsupported.

For a writable stream, `flush` drains runtime buffers only. There is no
portable substitute for durable storage or directory synchronization.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sync(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-truncate"></a>

### `truncate`

Changes the length of the writable file `h` to `size` bytes. A shorter
length drops the end of the file, and a longer one adds zero bytes. The
position does not move. A negative `size` gives `InvalidArgument`.

The JVM supports shrinking only. If extension is unsupported, sequential
`write_bytes` can add data at EOF when you control the file and cursor.
For fresh output use `with_new_file`, which creates a different object.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Unit`](../Predef.html#type-unit)

```bosatsu
def truncate(h: Bosatsu/IO/Handle::Handle, size: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-with-dir"></a>

### `with_dir`

Opens the directory `path` as `open_dir` does, passes the handle to `use`
and closes it when the program that `use` returns has finished, failed or
been canceled. The value of that program is the result.

If opening directories is unsupported, use `list_dir(path)` on a trusted
path and work with the returned paths. This gives up stable parent
identity.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def with_dir[a](
    path: Bosatsu/IO/Path::Path,
    use: Bosatsu/IO/Handle::Handle -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, a]
```

<a id="value-with-file"></a>

### `with_file`

Opens a file, lends it to a program and closes it. The close runs when the
program returns, fails or is canceled.

- `path`: the file to open, as `open_file` does.
- `mode`: what to open it for.
- `use`: takes the handle and returns the program that needs it. It must
  not close the handle. Its value is the result.

For unsupported creation permissions, choose `DefaultPermissions` only if
appropriate. There is no portable substitute for no-follow open. Never
replay a callback on failure.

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

Opens a file, lends it to a program and closes it, as `with_file` does,
but follows a final symlink.

- `path`: the file to open, as `open_file_follow` does. Use trusted paths
  only.
- `mode`: what to open it for.
- `use`: takes the handle and returns the program that needs it. It must
  not close the handle. Its value is the result.

Never replay a callback on failure.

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

Creates a file, lends it to a program for writing and closes it.

- `path`: the file to create. A name in use gives `AlreadyExists`.
- `permissions`: the permissions of the new file.
- `use`: takes the handle and returns the program that writes it. Its
  value is the result.

Others can see the file while it is being written, and an error from `use`
or cleanup can leave it behind. Use `replace_file` if readers must only
see the finished file.

If the creation mode is unsupported,
`with_new_file(path, DefaultPermissions, use)` accepts host defaults.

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

Creates a private temporary file, lends it to a program, and closes and
removes it when the program returns, fails or is canceled.

- `dir`, `prefix`, `suffix`: where to create the file and how to name it,
  as in `create_temp_file`.
- `use`: takes the path and handle and returns the program that needs
  them. Its value is the result.

Do not rename or remove the file inside `use`, and use a directory where
nobody else can replace it. Pass an empty suffix if suffixes are
unsupported.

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
