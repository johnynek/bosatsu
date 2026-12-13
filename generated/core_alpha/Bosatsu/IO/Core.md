---
github.base_url=
---

# `Bosatsu/IO/Core`

source code:
- [`test_workspace/Bosatsu/IO/Core.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Core.bosatsu)

public dependencies: [`Bosatsu/IO/Bytes`](Bytes.html), [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command),
[`CommandScopeError`](#type-commandscopeerror), [`Completed`](#type-completed),
[`Duration`](#type-duration), [`Environment`](#type-environment),
[`FailureReason`](#type-failurereason), [`FileKind`](#type-filekind), [`FileStat`](#type-filestat),
[`Handle`](#type-handle), [`Instant`](#type-instant), [`OpenMode`](#type-openmode),
[`Partial`](#type-partial), [`Path`](#type-path), [`PosixMode`](#type-posixmode),
[`Process`](#type-process), [`RunError`](#type-runerror), [`SpawnResult`](#type-spawnresult),
[`Stdio`](#type-stdio), [`StdioConfig`](#type-stdioconfig), [`StopResult`](#type-stopresult),
[`TempFile`](#type-tempfile), [`WorkingDirectory`](#type-workingdirectory)
- Values: [`bytes_to_Path`](#value-bytes-to-path), [`close`](#value-close),
[`cmp_Path`](#value-cmp-path), [`copy_bytes`](#value-copy-bytes),
[`create_temp_dir`](#value-create-temp-dir), [`create_temp_file`](#value-create-temp-file),
[`duration_from_nanos`](#value-duration-from-nanos),
[`duration_to_nanos`](#value-duration-to-nanos), [`env_names`](#value-env-names),
[`flush`](#value-flush), [`get_env`](#value-get-env), [`kill`](#value-kill),
[`list_dir`](#value-list-dir), [`mkdir`](#value-mkdir), [`mkdir_with_mode`](#value-mkdir-with-mode),
[`now_mono`](#value-now-mono), [`now_wall`](#value-now-wall), [`open_file`](#value-open-file),
[`path_display`](#value-path-display), [`path_file_name`](#value-path-file-name),
[`path_join`](#value-path-join), [`path_parent`](#value-path-parent), [`path_sep`](#value-path-sep),
[`path_to_Bytes`](#value-path-to-bytes), [`path_to_String`](#value-path-to-string),
[`poll`](#value-poll), [`posix_mode`](#value-posix-mode),
[`posix_mode_to_Int`](#value-posix-mode-to-int), [`read_all_bytes`](#value-read-all-bytes),
[`read_bytes`](#value-read-bytes), [`read_utf8`](#value-read-utf8), [`remove`](#value-remove),
[`rename`](#value-rename), [`run_capture`](#value-run-capture), [`sleep`](#value-sleep),
[`spawn`](#value-spawn), [`spawn_command`](#value-spawn-command), [`stat`](#value-stat),
[`stderr`](#value-stderr), [`stdin`](#value-stdin), [`stdout`](#value-stdout),
[`string_to_Path`](#value-string-to-path),
[`string_to_portable_Path`](#value-string-to-portable-path), [`terminate`](#value-terminate),
[`wait`](#value-wait), [`wait_timeout`](#value-wait-timeout), [`with_command`](#value-with-command),
[`with_process`](#value-with-process), [`write_bytes`](#value-write-bytes),
[`write_utf8`](#value-write-utf8)

## Types

<a id="type-capturelimits"></a>

### `CaptureLimits`

```bosatsu
type CaptureLimits
```

#### Constructors

- CaptureLimits(
      timeout: Option[Duration],
      idle_timeout: Option[Duration],
      stop_grace: Duration,
      max_output_bytes: Int
  )

<a id="type-command"></a>

### `Command`

```bosatsu
type Command
```

#### Constructors

- `Command(program: String, args: List[String], cwd: WorkingDirectory, env: Environment)`

<a id="type-commandscopeerror"></a>

### `CommandScopeError`

```bosatsu
type CommandScopeError
```

#### Constructors

- `CleanupFailed(error: Bosatsu/IO/Error::IOError)`
- `LaunchFailed(error: Bosatsu/IO/Error::IOError)`

<a id="type-completed"></a>

### `Completed`

```bosatsu
type Completed
```

#### Constructors

- `Completed(exit_code: Int, stdout: Bosatsu/IO/Bytes::Bytes, stderr: Bosatsu/IO/Bytes::Bytes)`

<a id="type-duration"></a>

### `Duration`

```bosatsu
type Duration
```

<a id="type-environment"></a>

### `Environment`

```bosatsu
type Environment
```

#### Constructors

- `EditEnv(changes: Dict[String, Option[String]])`
- `InheritEnv`
- `ReplaceEnv(values: Dict[String, String])`

<a id="type-failurereason"></a>

### `FailureReason`

```bosatsu
type FailureReason
```

#### Constructors

- `CommunicationFailed(error: Bosatsu/IO/Error::IOError)`
- `DeadlineExpired`
- `IdleExpired`
- `OutputLimitExceeded`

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

- `FileStat(kind: FileKind, size_bytes: Int, mtime: Instant, posix_mode: Option[PosixMode])`

<a id="type-handle"></a>

### `Handle`

```bosatsu
type Handle
```

<a id="type-instant"></a>

### `Instant`

Opaque outside this package because constructors are not exported.

```bosatsu
type Instant
```

<a id="type-openmode"></a>

### `OpenMode`

```bosatsu
type OpenMode
```

#### Constructors

- `Append`
- `CreateNew`
- `Read`
- `WriteTruncate`

<a id="type-partial"></a>

### `Partial`

```bosatsu
type Partial
```

#### Constructors

- `Partial(exit_code: Option[Int], stdout: Bosatsu/IO/Bytes::Bytes, stderr: Bosatsu/IO/Bytes::Bytes)`

<a id="type-path"></a>

### `Path`

Opaque outside this package because constructor is not exported.
POSIX paths contain arbitrary non-NUL bytes. Windows paths use the
supported Unicode subset of Win32 syntax, with slash separators.

```bosatsu
type Path
```

<a id="type-posixmode"></a>

### `PosixMode`

```bosatsu
type PosixMode
```

<a id="type-process"></a>

### `Process`

```bosatsu
type Process
```

<a id="type-runerror"></a>

### `RunError`

```bosatsu
type RunError
```

#### Constructors

- `RunFailed(reason: FailureReason, captured: Partial)`
- `StartFailed(error: Bosatsu/IO/Error::IOError)`

<a id="type-spawnresult"></a>

### `SpawnResult`

```bosatsu
type SpawnResult
```

#### Constructors

- `SpawnResult(proc: Process, stdin: Option[Handle], stdout: Option[Handle], stderr: Option[Handle])`

<a id="type-stdio"></a>

### `Stdio`

```bosatsu
type Stdio
```

#### Constructors

- `Inherit`
- `Null`
- `Pipe`
- `UseHandle(handle: Handle)`

<a id="type-stdioconfig"></a>

### `StdioConfig`

```bosatsu
type StdioConfig
```

#### Constructors

- `StdioConfig(stdin: Stdio, stdout: Stdio, stderr: Stdio)`

<a id="type-stopresult"></a>

### `StopResult`

```bosatsu
type StopResult
```

#### Constructors

- `AlreadyExited`
- `StopSent`

<a id="type-tempfile"></a>

### `TempFile`

```bosatsu
type TempFile
```

#### Constructors

- `TempFile(path: Path, handle: Handle)`

<a id="type-workingdirectory"></a>

### `WorkingDirectory`

A failed string_to_Path must never select the caller's working directory.

```bosatsu
type WorkingDirectory
```

#### Constructors

- `InDirectory(path: Path)`
- `InheritCwd`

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

<a id="value-close"></a>

### `close`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def close(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-cmp-path"></a>

### `cmp_Path`

references: [`Comparison`](../Predef.html#type-comparison), [`Path`](#type-path)

```bosatsu
def cmp_Path(left: Path, right: Path) -> Comparison
```

<a id="value-copy-bytes"></a>

### `copy_bytes`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def copy_bytes(src: Handle, dst: Handle, chunk_size: Int, max_total: Option[Int]) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-create-temp-dir"></a>

### `create_temp_dir`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string)

```bosatsu
def create_temp_dir(dir: Option[Path], prefix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Path]
```

<a id="value-create-temp-file"></a>

### `create_temp_file`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`Path`](#type-path), [`String`](../Predef.html#type-string), [`TempFile`](#type-tempfile)

```bosatsu
def create_temp_file(dir: Option[Path], prefix: String, suffix: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, TempFile]
```

<a id="value-duration-from-nanos"></a>

### `duration_from_nanos`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_from_nanos(nanos: Int) -> Duration
```

<a id="value-duration-to-nanos"></a>

### `duration_to_nanos`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_to_nanos(d: Duration) -> Int
```

<a id="value-env-names"></a>

### `env_names`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`String`](../Predef.html#type-string)

```bosatsu
env_names: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[String]]
```

<a id="value-flush"></a>

### `flush`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def flush(h: Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-get-env"></a>

### `get_env`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def get_env(name: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-kill"></a>

### `kill`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def kill(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-list-dir"></a>

### `list_dir`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`Path`](#type-path)

```bosatsu
def list_dir(path: Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[Path]]
```

<a id="value-mkdir"></a>

### `mkdir`

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Path`](#type-path), [`Unit`](../Predef.html#type-unit)

```bosatsu
def mkdir(path: Path, recursive: Bool) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-mkdir-with-mode"></a>

### `mkdir_with_mode`

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Path`](#type-path), [`PosixMode`](#type-posixmode), [`Unit`](../Predef.html#type-unit)

```bosatsu
def mkdir_with_mode(path: Path, recursive: Bool, mode: PosixMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-now-mono"></a>

### `now_mono`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration)

```bosatsu
now_mono: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Duration]
```

<a id="value-now-wall"></a>

### `now_wall`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Instant`](#type-instant)

```bosatsu
now_wall: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Instant]
```

<a id="value-open-file"></a>

### `open_file`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`OpenMode`](#type-openmode), [`Path`](#type-path)

```bosatsu
def open_file(path: Path, mode: OpenMode) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Handle]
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

<a id="value-poll"></a>

### `poll`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def poll(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-posix-mode"></a>

### `posix_mode`

references: [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`PosixMode`](#type-posixmode)

```bosatsu
def posix_mode(bits: Int) -> Option[PosixMode]
```

<a id="value-posix-mode-to-int"></a>

### `posix_mode_to_Int`

references: [`Int`](../Predef.html#type-int), [`PosixMode`](#type-posixmode)

```bosatsu
def posix_mode_to_Int(mode: PosixMode) -> Int
```

<a id="value-read-all-bytes"></a>

### `read_all_bytes`

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int)

```bosatsu
def read_all_bytes(h: Handle, chunk_size: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Bytes::Bytes]
```

<a id="value-read-bytes"></a>

### `read_bytes`

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option)

```bosatsu
def read_bytes(h: Handle, max_bytes: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Bosatsu/IO/Bytes::Bytes]]
```

<a id="value-read-utf8"></a>

### `read_utf8`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def read_utf8(h: Handle, max_chars: Int) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-remove"></a>

### `remove`

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Path`](#type-path), [`Unit`](../Predef.html#type-unit)

```bosatsu
def remove(path: Path, recursive: Bool) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-rename"></a>

### `rename`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Path`](#type-path), [`Unit`](../Predef.html#type-unit)

```bosatsu
def rename(from: Path, to: Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-run-capture"></a>

### `run_capture`

None sends EOF. The byte limit is shared by stdout and stderr. A nonzero
exit is a Completed result, provided both streams were captured completely.

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command), [`Completed`](#type-completed), [`Option`](../Predef.html#type-option), [`RunError`](#type-runerror)

```bosatsu
def run_capture(cmd: Command, input: Option[Bosatsu/IO/Bytes::Bytes], limits: CaptureLimits) -> Bosatsu/Prog::Prog[RunError, Completed]
```

<a id="value-sleep"></a>

### `sleep`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sleep(d: Duration) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-spawn"></a>

### `spawn`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def spawn(cmd: String, args: List[String], stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-spawn-command"></a>

### `spawn_command`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def spawn_command(cmd: Command, stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-stat"></a>

### `stat`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`FileStat`](#type-filestat), [`Option`](../Predef.html#type-option), [`Path`](#type-path)

```bosatsu
def stat(path: Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[FileStat]]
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

<a id="value-terminate"></a>

### `terminate`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def terminate(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-wait"></a>

### `wait`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Process`](#type-process)

```bosatsu
def wait(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-wait-timeout"></a>

### `wait_timeout`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def wait_timeout(p: Process, d: Duration) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-with-command"></a>

### `with_command`

Clean up all returned pipes and the direct child on both success and
failure. Handles borrowed through UseHandle remain caller-owned.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`CommandScopeError`](#type-commandscopeerror), [`Duration`](#type-duration), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def with_command[a, b](
    cmd: Command,
    stdio: StdioConfig,
    grace: Duration,
    on_error: CommandScopeError -> Bosatsu/Prog::Prog[a, b],
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-with-process"></a>

### `with_process`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def with_process[a, b](
    cmd: String,
    args: List[String],
    stdio: StdioConfig,
    grace: Duration,
    on_error: Bosatsu/IO/Error::IOError -> Bosatsu/Prog::Prog[a, b],
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-write-bytes"></a>

### `write_bytes`

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_bytes(h: Handle, bytes: Bosatsu/IO/Bytes::Bytes) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```

<a id="value-write-utf8"></a>

### `write_utf8`

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Handle`](#type-handle), [`String`](../Predef.html#type-string), [`Unit`](../Predef.html#type-unit)

```bosatsu
def write_utf8(h: Handle, s: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```