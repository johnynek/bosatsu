# Minimal IO Functions for Basic Tools (`core_alpha` + `Prog`)

This document records the original IO design. See [Files and directories](../files_and_directories.html) for the core_alpha 10 API.

Date: 2026-02-20  
Issue: <https://github.com/johnynek/bosatsu/issues/1744>  
PR: <https://github.com/johnynek/bosatsu/pull/1745>

## Problem
`core_alpha` currently exposes only `Bosatsu/IO/Std` (`print`, `println`, stderr variants, and `read_stdin_utf8_bytes`).

That is enough for simple CLI output/input, but not enough for basic tool-building tasks (files, directories, process spawning, env lookup, and time/sleep).

The target API is a minimal core IO surface adapted to Bosatsu style and implemented uniformly on JVM evaluator runtime, transpiled Python runtime, and C runtime.

## Decision Summary
1. Add a new package `Bosatsu/IO/Core` in `core_alpha` containing the file/process/env/time primitives and related IO types.
2. Keep `Bosatsu/Prog` as the single effect boundary.
3. Use `Bosatsu/IO/Error::IOError` for primitive IO. Managed capture embeds IO errors in `RunError` so callers can distinguish launch failures and recover partial output.
4. Keep `argv` at the `Main` boundary (`Main(args -> ...)`) and do not duplicate it in `Bosatsu/IO/Core`.
5. Represent `Path` as an opaque Bosatsu `struct Path(bytes: Bytes)` and export `path_sep` + path helpers.
6. Represent `Instant`/`Duration` as opaque Bosatsu structs backed by nanosecond `Int` fields.
7. Keep `Bosatsu/IO/Std` source-compatible and add `read_line` and `read_all_stdin`.
8. Do not add direct `exit` to `Bosatsu/IO/Core`; model termination with `Main` return codes and explicit result types.

## Where in `core_alpha`
### New package
1. `test_workspace/Bosatsu/IO/Core.bosatsu`

### Existing package updates
1. `test_workspace/Bosatsu/IO/Std.bosatsu`: wrappers over `Core` (`stdout`, `stderr`, `write_text`, `read_text`, `flush`) plus `read_line` and `read_all_stdin`.
2. `test_workspace/core_alpha_conf.json`: add `Bosatsu/IO/Core` to `exported_packages`.

### Runtime implementation files
1. JVM evaluator: `core/src/main/scala/dev/bosatsu/Predef.scala`
2. Python runtime: `test_workspace/ProgExt.py`, `test_workspace/Prog.bosatsu_externals`
3. C runtime: new `c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Core.c` and `.h`, plus `c_runtime/Makefile`

## Bosatsu API Shape (adapted)
Naming follows current stdlib style (`snake_case`), except where a type name appears in the identifier (`string_to_Path`, `path_to_String`). Path operations use distinct external names for the byte representation.

```bosatsu
package Bosatsu/IO/Core

from Bosatsu/Prog import Prog
from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Bytes import Bytes

export (
  Path,
  path_sep,
  string_to_Path,
  string_to_portable_Path,
  bytes_to_Path,
  path_to_Bytes,
  path_to_String,
  path_display,
  cmp_Path,
  path_join,
  path_parent,
  path_file_name,
  Handle,
  Process,
  Instant,
  Duration,
  duration_from_nanos,
  FileKind(),
  FileStat(),
  OpenMode(),
  Stdio(),
  StdioConfig(),
  SpawnResult(),
  StopResult(),
  WorkingDirectory(),
  Environment(),
  Command(),
  CaptureLimits(),
  Completed(),
  Partial(),
  FailureReason(),
  RunError(),
  CommandScopeError(),
  stdin,
  stdout,
  stderr,
  read_text,
  write_text,
  flush,
  close,
  open_file,
  list_dir,
  stat,
  mkdir,
  remove,
  rename,
  get_env,
  env_names,
  spawn_command,
  run_capture,
  spawn,
  wait,
  terminate,
  kill,
  poll,
  wait_timeout,
  with_command,
  with_process,
  now_wall,
  now_mono,
  sleep,
)

external path_sep: String

# Opaque in public API because constructor is not exported.
struct Path(bytes: Bytes)

def string_to_Path(s: String) -> Option[Path]
def string_to_portable_Path(s: String) -> Option[Path]
def bytes_to_Path(bytes: Bytes) -> Option[Path]
def path_to_Bytes(path: Path) -> Bytes
def path_to_String(path: Path) -> Option[String]
def path_display(path: Path) -> String
def cmp_Path(left: Path, right: Path) -> Comparison
def path_join(base: Path, child: Path) -> Path
def path_parent(path: Path) -> Option[Path]
def path_file_name(path: Path) -> Option[Path]

external type Handle
external type Process

# Opaque in public API because constructors are not exported.
struct Instant(epoch_nanos: Int)
struct Duration(to_nanos: Int)

enum FileKind:
  File
  Dir
  Symlink
  Other

struct FileStat(kind: FileKind, size_bytes: Int, mtime: Instant)

enum OpenMode:
  Read
  WriteTruncate
  Append

enum Stdio:
  Inherit
  Pipe
  Null
  UseHandle(handle: Handle)

struct StdioConfig(stdin: Stdio, stdout: Stdio, stderr: Stdio)

struct SpawnResult(
  proc: Process,
  stdin: Option[Handle],
  stdout: Option[Handle],
  stderr: Option[Handle],
)

enum StopResult:
  StopSent
  AlreadyExited

enum WorkingDirectory:
  InheritCwd
  InDirectory(path: Path)

enum Environment:
  InheritEnv
  EditEnv(changes: Dict[String, Option[String]])
  ReplaceEnv(values: Dict[String, String])

struct Command(program: String, args: List[String], cwd: WorkingDirectory, env: Environment)

struct CaptureLimits(
  timeout: Option[Duration],
  idle_timeout: Option[Duration],
  stop_grace: Duration,
  max_output_bytes: Int,
)

struct Completed(exit_code: Int, stdout: Bytes, stderr: Bytes)
struct Partial(exit_code: Option[Int], stdout: Bytes, stderr: Bytes)

enum FailureReason:
  DeadlineExpired
  IdleExpired
  OutputLimitExceeded
  CommunicationFailed(error: IOError)

enum RunError:
  StartFailed(error: IOError)
  RunFailed(reason: FailureReason, captured: Partial)

enum CommandScopeError:
  LaunchFailed(error: IOError)
  CleanupFailed(error: IOError)

external stdin: Handle
external stdout: Handle
external stderr: Handle

external def read_text(h: Handle, max_chars: Int) -> Prog[IOError, Option[String]]
external def write_text(h: Handle, s: String) -> Prog[IOError, Unit]
external def flush(h: Handle) -> Prog[IOError, Unit]
external def close(h: Handle) -> Prog[IOError, Unit]
def open_file(path: Path, mode: OpenMode) -> Prog[IOError, Handle]
def list_dir(path: Path) -> Prog[IOError, List[Path]]
def stat(path: Path) -> Prog[IOError, Option[FileStat]]
def mkdir(path: Path, recursive: Bool) -> Prog[IOError, Unit]
def remove(path: Path, recursive: Bool) -> Prog[IOError, Unit]
def rename(from: Path, to: Path) -> Prog[IOError, Unit]
external def get_env(name: String) -> Prog[IOError, Option[String]]
external env_names: Prog[IOError, List[String]]
def spawn_command(cmd: Command, stdio: StdioConfig) -> Prog[IOError, SpawnResult]
def run_capture(cmd: Command, input: Option[Bytes], limits: CaptureLimits) -> Prog[RunError, Completed]
external def spawn(cmd: String, args: List[String], stdio: StdioConfig) -> Prog[IOError, SpawnResult]
external def wait(p: Process) -> Prog[IOError, Int]
external def terminate(p: Process) -> Prog[IOError, StopResult]
external def kill(p: Process) -> Prog[IOError, StopResult]
external def poll(p: Process) -> Prog[IOError, Option[Int]]
external def wait_timeout(p: Process, d: Duration) -> Prog[IOError, Option[Int]]
def with_command[e, a](
  cmd: Command,
  stdio: StdioConfig,
  grace: Duration,
  map_error: CommandScopeError -> e,
  combine_errors: (e, e) -> e,
  use: SpawnResult -> Prog[e, a],
) -> Prog[e, a]
def with_process[e, a](
  cmd: String,
  args: List[String],
  stdio: StdioConfig,
  grace: Duration,
  map_error: IOError -> e,
  combine_errors: (e, e) -> e,
  use: SpawnResult -> Prog[e, a],
) -> Prog[e, a]
def duration_from_nanos(nanos: Int) -> Duration
external now_wall: Prog[IOError, Instant]
external now_mono: Prog[IOError, Duration]
external def sleep(d: Duration) -> Prog[IOError, Unit]
```

## Running commands

For a command with finite input and output, use `run_capture`. This example
asks Git for a NUL-delimited status report in a particular checkout and
keeps diagnostics separate from the binary report.

```bosatsu
from Bosatsu/IO/Core import (
  Command, InDirectory, EditEnv, CaptureLimits, duration_from_nanos, run_capture,
)

def git_status(checkout):
  cmd = Command {
    program: "git",
    args: ["status", "--porcelain=v1", "-z"],
    cwd: InDirectory(checkout),
    env: EditEnv({"GIT_DIR": None, "GIT_TERMINAL_PROMPT": Some("0")}),
  }
  second = duration_from_nanos(1000000000)
  limits = CaptureLimits {
    timeout: Some(duration_from_nanos(30000000000)),
    idle_timeout: None,
    stop_grace: second,
    max_output_bytes: 8388608,
  }
  run_capture(cmd, None, limits)
```

The program receives literal arguments. Use an absolute program path if
executable selection matters. Lookup of a bare name follows the host
runtime and may use the parent's search path even with a child `PATH`.
Choose `InheritCwd` to use the parent's working directory or
`InDirectory(path)` for an explicit directory. When parsing a directory
with `string_to_Path`, handle `None` before constructing the command.
A failed parse cannot silently select the parent directory.

`InheritEnv` takes the
parent environment, `EditEnv` applies changes to a copy, and `ReplaceEnv`
starts with an empty environment. Hosts can supply required variables.
`Some("")` sets an empty value and `None` removes the name. Use `env_names`
to select names by prefix without reading their values. Order is unspecified.
An empty program, empty names, names containing `=`, and embedded NULs in
launch strings are invalid.

`run_capture` owns all three streams. It writes the supplied bytes, closes
stdin (immediately for `None`), and drains stdout and stderr concurrently.
Successful capture requires complete communication and a final status.
A nonzero exit is a `Completed` value. Decode bytes only if the command's
protocol calls for text.

* The combined output limit is inclusive, from 0 through 2147483647 bytes.
  Overflow fails the run and retains at most the limit across both streams.
* Both optional timeouts must be positive. The total budget covers launch,
  input, both outputs and exit. The idle budget resets on observed output
  bytes from either stream. Both use monotonic time. Native launch can
  block and timer precision varies by backend.
* `StartFailed` reports invalid settings or launch failure. `RunFailed`
  preserves partial output and any observed status. The command may have
  made changes already. On failure the runtime requests termination of the
  direct child, allows `stop_grace` for exit, then forces termination if
  needed and reaps it. Zero and negative grace both mean immediate
  escalation. Cleanup takes additional time.
  Descendants may survive or hold pipes open. When capture returns, the
  runtime has stopped sending input. Bytes already in the pipe can still
  be read. Use a finite timeout if
  waiting indefinitely for EOF would be unacceptable.

For scoped access to handles, use `with_command`. Use `spawn_command`
when the caller will manage the lifetime of the child and its pipes.
An absent executable or missing working directory gives `NotFound` when
the host can establish that it is missing. On the JVM the runtime checks
for absence after a failed launch because Java can report only a generic
I/O error. Other launch errors can retain the host's generic error.
`spawn` and `with_process` retain their inherited settings. JVM, Python
and libuv support these commands. The Scala.js evaluator reports
`Unsupported` for process operations.

## Spawned-process lifecycle

`terminate` and `kill` operate only on the direct child represented by the
`Process` returned from `spawn`. `terminate` requests the backend's best
available normal stop and `kill` requests its best available forceful stop;
neither promise a graceful application shutdown. Each returns `AlreadyExited`
after final status is recorded, or `StopSent` when it issues a request. These
are semantic operations: `Bosatsu/IO/Core` exposes neither raw signals nor
control of descendants, process trees, process groups, or job objects.

`poll` is nonblocking. `wait_timeout` returns `None` when its duration expires
without consuming the eventual result. `wait`, `poll`, and `wait_timeout`
observe the same recorded, normalized integer status after exit, so repeated
`wait` calls return the same value.

At the low level, a `spawn` caller owns every handle returned for
`Stdio.Pipe` and must close it. Lifecycle operations do not close or drain
those handles. When a run ends, the runtime kills and reaps each child the
program neither waited for nor scoped, then closes the handles it left
open. A raw `spawn` therefore does not outlive the run, and does not keep
it waiting. This only bounds a leak. Use `with_command` to stop a child in
an orderly way and at the point where the program is done with it. A handle supplied in `Stdio.UseHandle` remains caller-owned.
Supply a readable handle for stdin and writable handles for stdout and
stderr. Avoid concurrent use until `wait` finishes. A child borrowing a
regular file as stdin starts at the caller's logical byte position, even
after a text read. The JVM copies regular files through pipes, so the
position after `wait` can advance beyond what the child consumed.
If a stream cannot be borrowed safely, the operation fails with
`Unsupported` before launch. This includes other processes' pipes on
the JVM and previously read buffered stdin on the JVM and Python.
A child that ignores borrowed stdin retains its exit status.
On the JVM, capture and borrowed file input require POSIX FIFOs, a writable
temporary directory and the system `mkfifo` utility. FIFO names are removed
after launch. Input and output bytes stay in memory.
`Null` delivers EOF on stdin and discards output.

For example, a caller interested only in the status can discard output
without opening pipes it would have to drain.

```bosatsu
from Bosatsu/Prog import Prog, raise_error, map_err
from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Core import (
  Command, InDirectory, InheritEnv, Null, Path,
  CommandScopeError,
  StdioConfig,
  SpawnResult,
  duration_from_nanos,
  wait,
  with_command,
)

enum DiffError:
  ScopeFailed(error: CommandScopeError)
  WaitFailed(error: IOError)
  Both(first: DiffError, second: DiffError)

def diff_status(checkout: Path) -> Prog[DiffError, Int]:
  with_command(
    Command("git", ["diff", "--quiet"], InDirectory(checkout), InheritEnv),
    StdioConfig(Null, Null, Null),
    duration_from_nanos(1000000000),
    ScopeFailed,
    Both,
    SpawnResult(proc, ...) -> wait(proc).map_err(WaitFailed),
  )
```

`with_command` is a `bracket` from `Bosatsu/Prog/Concurrent`. It has no
error type of its own. `map_error` turns a scope failure into the caller's
type. `LaunchFailed(err)` means the command never started.
`CleanupFailed(err)` means it was launched and stopping, reaping or closing
then failed, whether or not `use` completed. Retrying then can repeat the
command's effects. If `use` fails with `first` and cleanup fails with
`second`, the scope raises
`combine_errors(first, map_error(CleanupFailed(second)))`, so neither is
lost. Several cleanup failures arrive as one `MultipleErrors` in the order
they happened. To turn a failure into a value, use `recover` around the
scope. `with_process` uses `InheritCwd` and `InheritEnv` and maps the
underlying `IOError` of either phase.

Cleanup runs on every exit from `use`: a result, an error, or cancellation
of the fiber that runs the scope. The scope observes or stops the direct
child, waits up
to the grace duration before escalating to `kill`, attempts a final `wait`,
then closes returned pipes. Negative grace is equivalent to zero. Stopping
the child first prevents an implicit flush to a full pipe from blocking
termination. If the child needs input, flush or close its stdin during
`use`. Close it before waiting when the child needs EOF. The scope does
not drain output or close caller-supplied `UseHandle` resources.

## Native paths and Unicode in core_alpha 10

A file name can contain bytes that do not form a Unicode string. For example,
on Linux the names with bytes `78 ff` and `78 ef bf bd` can identify two different
files. Replacing the first invalid byte with U+FFFD would send a later
`remove` to the second file. A literal backslash in a POSIX filename presents
the same problem if a runtime turns it into a slash.

`Path` privately wraps `Bytes`. Keep each path from `list_dir` or a temporary
file operation intact for subsequent IO. The constructor is hidden.

- On POSIX, `bytes_to_Path` takes the original bytes and `string_to_Path` uses
  UTF-8. Both reject empty paths and embedded NUL. Only slash separates
  components. Names such as `NUL.txt`, newlines and literal backslashes are
  valid inputs. A filesystem may impose further restrictions during IO.
- On Windows, these constructors accept the existing portable profile in
  Unicode, normalizing separators to slash. The byte interface uses strict
  UTF-8. Ill-formed UTF-16 names are outside this profile. A backend that
  cannot return a name losslessly must report an IO error.
- `string_to_portable_Path` opts into the previous parser on any host. It
  accepts relative names, slash roots, absolute drive paths and UNC shares.
  It rejects drive-relative paths, device namespaces, control characters,
  reserved names and characters, and trailing spaces or dots. The host
  still supplies the semantics of a constructed path.
- `path_to_Bytes` returns the stored spelling. `path_to_String` decodes it as
  strict UTF-8 and returns `None` on invalid input. No decoder runs implicitly
  when opening a file. `cmp_Path` calls `Bosatsu/IO/Bytes`'s `cmp_Bytes` to
  compare unsigned bytes lexicographically, with shorter prefixes first.
  This orders spellings and makes no claim about filesystem identity.
- `path_join`, `path_parent` and `path_file_name` work lexically. An absolute
  child replaces the base. They keep dot and dot-dot components and never
  follow symlinks. `path_file_name` returns a single-component path, so
  `None` means there is no component, even for names that fail decoding.

### Migrating from core_alpha 9

For logging, replace `path_to_String(p)` with `path_display(p)`. It escapes
backslashes and ASCII controls. When the path contains invalid UTF-8 it
also prints non-ASCII bytes as `\xhh`. Never parse this display text for IO.
For text processing, handle the optional result explicitly. For moving a
file to another directory, use the returned component directly.

```bosatsu
def in_directory(dir: Path, file: Path) -> Option[Path]:
  match path_file_name(file):
    case None: None
    case Some(name): Some(path_join(dir, name))
```

The public IO operations keep their types, except `with_command` and
`with_process`. Their `on_error` callback, which returned a `Prog`, is
replaced by a pure `map_error` and a `combine_errors`. A callback that
re-raised becomes the mapping alone. One that recovered a value moves to a
`recover` around the scope. The mapping is pure so that the helper can
raise a cleanup failure inside its protected release, where a
cancellation request cannot cause it to be lost.

```bosatsu
# core_alpha 9
with_process(cmd, args, stdio, grace, err -> raise_error(Failed(err)), use)
with_process(cmd, args, stdio, grace, _ -> pure(default), use)

# core_alpha 10
with_process(cmd, args, stdio, grace, Failed, Both, use)
with_process(cmd, args, stdio, grace, Failed, Both, use)
  .recover(_ -> pure(default))
```

A cleanup failure is no longer dropped when `use` fails: both errors
reach `combine_errors`, the callback's first. The scopes of
`Bosatsu/IO/File` and `Bosatsu/IO/Handle` keep their types and now also
release when the fiber running them is canceled.

Rebuild with the matching
compiler, runtime and `core_alpha`. Alpha releases do not support mixing
versions of the library and runtime.

The C backend erases types to `BValue`. When an argument or result changes
representation incompatibly, give the external a fresh C symbol, even if
the change is inside a record or an option. For example, `native_open_file`
replaces `open_file` for byte paths. A future incompatible change could
use `native_open_file_v2`. This lets the linker reject a mismatched runtime
before either side interprets the other's values.

C passes NUL-terminated copies of byte slices to libuv. Python uses bytes
on POSIX and Node uses Buffer paths and byte directory listings. The JVM
checks that each entry round-trips through the default filesystem provider.
For names that lose information through Java text it uses a percent-quoted
file URI and verifies the recovered bytes against the original path.

A child working directory uses the same `Path` as file IO. C and Python
can pass its bytes directly on POSIX. Java's `ProcessBuilder` requires a
`File`. If converting to it changes the directory, the JVM reports
`InvalidUtf8` before launching the command. Executable names, arguments
and environment edits remain Unicode strings.

## Current-program exit tradeoff
1. This design intentionally omits direct `exit` for the current Bosatsu program from `Bosatsu/IO/Core`; it does support stopping a spawned direct child through the lifecycle API above.
2. Abrupt process termination from inside arbitrary `Prog` code makes cleanup and structured error handling less safe.
3. Preferred pattern: return status from `Main` (`Prog[err, Int]`), or encode early termination in program types such as `Prog[IOError, Result[Int, a]]`.

## Mapping from the requested primitives
1. `stdin` -> `Bosatsu/IO/Core::stdin`
2. `stdout` -> `Bosatsu/IO/Core::stdout`
3. `stderr` -> `Bosatsu/IO/Core::stderr`
4. `readText` -> `read_text`
5. `writeText` -> `write_text`
6. `flush` -> `flush`
7. `close` -> `close`
8. `openFile` -> `open_file`
9. `listDir` -> `list_dir`
10. `stat` -> `stat`
11. `mkdir` -> `mkdir`
12. `remove` -> `remove`
13. `rename` -> `rename`
14. `argv` -> `Main(args -> ...)` argument list (not duplicated in `Bosatsu/IO/Core`)
15. `getEnv` -> `get_env`
16. `exit` -> intentionally omitted; use `Main` return codes and typed early-termination (`Result[Int, a]`) instead
17. `spawn` -> `spawn`
18. `wait` -> `wait`
19. `terminate` -> `terminate`
20. `kill` -> `kill`
21. `poll` -> `poll`
22. `waitTimeout` -> `wait_timeout`
23. `nowWall` -> `now_wall`
24. `nowMono` -> `now_mono`
25. `sleep` -> `sleep`

## Type mapping in Bosatsu / Predef / core_alpha
1. `String`, `Int`, `Bool`, `List[a]`, `Option[a]`, `Unit` map to existing `Bosatsu/Predef` builtins.
2. `Path` maps to opaque `struct Path(bytes: Bytes)` in `Bosatsu/IO/Core` with helpers (`string_to_Path`, `path_to_String`, `path_join`, `path_parent`, `path_file_name`) and external `path_sep`.
3. `Int64 sizeBytes` maps to `Int` (Bosatsu `Int` is arbitrary precision; runtimes convert native 64-bit values).
4. `Instant` maps to opaque `struct Instant(epoch_nanos: Int)`.
5. `Duration` maps to opaque `struct Duration(to_nanos: Int)`.
6. `FileKind`, `FileStat`, `OpenMode`, `Stdio`, `StdioConfig`, `SpawnResult` are new `enum`/`struct` types in `Bosatsu/IO/Core`.
7. `Handle` and `Process` map to opaque `external type` types in `Bosatsu/IO/Core`.
8. Program entrypoint args use `Bosatsu/Prog::Main(run: List[String] -> forall err. Prog[err, Int])`.
9. Constructors for `Path`, `Instant`, and `Duration` are intentionally hidden from consumers (type exported, constructor not exported).

## Runtime semantics (shared contract)
1. `read_text` returns `None` only for EOF; otherwise `Some(chunk)` where chunk length is `1..max_chars`.
2. `read_text(max_chars <= 0)` returns `InvalidArgument`.
3. `list_dir` returns child paths sorted by `cmp_Path` for deterministic behavior.
4. `stat` returns `None` for missing path, `Some(FileStat(...))` otherwise.
5. `stat.kind` is `Symlink` when path itself is a symlink (`lstat`-style classification).
6. `remove(recursive = true)` removes directory trees without following symlinks.
7. `spawn` never invokes a shell; `cmd` + `args` are executed directly.
8. `wait` is idempotent: once complete, repeated waits return the same exit code; `poll` and `wait_timeout` observe that same recorded normalized integer status, and a timed-out `wait_timeout` does not consume it.
9. Time precision is nanoseconds.
10. `now_wall` returns a wall-clock timestamp value (`Instant`) whose intended encoding is UNIX epoch nanoseconds.
11. `now_mono` returns a monotonic elapsed-time reading (`Duration`) and is not affected by wall-clock changes.
12. `sleep` consumes `Duration` in nanoseconds and returns `InvalidArgument` for negative durations.

## `Bosatsu/IO/Std` additions
1. Add `read_line: Prog[IOError, Option[String]]`.
2. Add `read_all_stdin: Prog[IOError, String]`.
3. `read_line` blocks until newline (`\n`) or EOF; returns `None` only when EOF is reached before reading any characters.
4. `read_line` strips trailing line ending (`\n` or `\r\n`) from returned text.
5. `read_all_stdin` reads until EOF (stdin stream closed), not merely until "nothing currently available".
6. Both functions are implemented in `Bosatsu/IO/Std` via repeated `Bosatsu/IO/Core::read_text(stdin, chunk_size)`.

## Java/Python/C implementation plan

### JVM (`Predef.scala`)
1. Extend `jvmExternals` with all `Bosatsu/IO/Core` symbols.
2. Add internal runtime objects:
   1. `HandleValue` (`stdin`, `stdout`, `stderr`, file, child pipe read/write)
   2. `ProcessValue` (wrap `java.lang.Process`, cached exit status)
3. Implement IO effects using `prog_effect` dispatch:
   1. Files: `java.nio.file.Files` + `java.io` streams
   2. Process: `ProcessBuilder` + redirected streams
   3. Env: `System.getenv`
   4. Path conversion: convert path bytes to `java.nio.file.Path` at each filesystem call
   5. Wall clock: `java.time.Instant.now()` converted to epoch nanoseconds
   6. Monotonic clock: `System.nanoTime()`
   7. Sleep: `Thread.sleep`/`LockSupport.parkNanos` from duration nanoseconds
4. Keep existing `ProgRunResult` testability by preserving capture-mode behavior for stdio when run under evaluator tests.

### Python (`ProgExt.py` + externals map)
1. Add runtime classes for `Handle` and `Process` wrapper values (`Path`/`Instant`/`Duration` remain Bosatsu struct values).
2. Add new `ProgExt` constructors returning `effect(...)` thunks for each primitive.
3. Implement using stdlib:
   1. Files/dirs/stat/remove/rename/path ops: `os`, `pathlib`, `shutil`
   2. Spawn/wait/pipes: `subprocess.Popen`
   3. Wall clock: `time.time_ns`
   4. Monotonic clock: `time.monotonic_ns`
   5. Sleep: `time.sleep(nanos / 1_000_000_000.0)`
   6. Env: `os.environ.get`
4. Update `test_workspace/Prog.bosatsu_externals` for `Bosatsu/IO/Core` symbol remapping.

### C (`c_runtime`)
1. Add `bosatsu_ext_Bosatsu_l_IO_l_Core.c/.h` and include in build/install targets.
2. Represent opaque runtime handles/processes as `alloc_external(...)` payloads (`Path`/`Instant`/`Duration` stay Bosatsu struct values).
3. Implement using POSIX APIs first (same approach as current IO/Error errno mapping):
   1. Files/dirs/stat/remove/rename/path ops: `open/fopen`, `readdir`, `lstat`, `mkdir`, `unlink/rmdir`, `rename`
   2. Process handling uses `uv_spawn`, exit callbacks, nonblocking capture streams and a libuv timer.
   3. Wall clock: `clock_gettime(CLOCK_REALTIME, ...)`
   4. Monotonic clock: `clock_gettime(CLOCK_MONOTONIC, ...)`
   5. Sleep: `nanosleep`
   6. Env: `getenv`
4. Reuse and extend current errno-to-`IOError` mapper (`c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Core.c`) into shared helpers for `IO/Core`.

## Compatibility and migration
1. `Bosatsu/IO/Std` remains source-compatible.
2. Existing `print`/`println` behavior is preserved.
3. New code can choose either high-level `IO/Std` or low-level `IO/Core`.
4. `argv` remains available at the `Main(args -> ...)` boundary.
5. Program termination should flow through `Main` return codes rather than `IO/Core::exit`.
6. This design assumes the post-#1748 `Bosatsu/Prog` shape (`Prog[err, res]` with no reader env).

## Tests and conformance
1. Add package-level evaluator tests in `core/src/test/scala/dev/bosatsu/EvaluationTest.scala` for each primitive family.
2. Add Python transpile + execute tests using `Prog.bosatsu_externals` mappings.
3. Add C transpile + runtime tests linked against `c_runtime` for file/process/time operations.
4. Add cross-runtime parity tests for:
   1. EOF semantics
   2. error tag parity (`IOError` variants)
   3. spawn stdio pipe behavior
   4. wall/monotonic clock semantics
   5. sleep minimum behavior

## Rollout
1. Land this design doc.
2. Open issue: `add minimal set of IO functions for basic tools`.
3. Implement `Bosatsu/IO/Core` + runtime bindings in JVM/Python/C.
4. Rebase `Bosatsu/IO/Std` on `IO/Core` wrappers and add `read_line` / `read_all_stdin`.
5. Regenerate core_alpha docs and release a new `core_alpha` version.
