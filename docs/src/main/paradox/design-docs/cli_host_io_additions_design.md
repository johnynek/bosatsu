# Host IO Additions for CLI Tools: Timeouts, System Info, Randomness, File Metadata and Terminals

Sections 1 through 5 are implemented. The backend tables describe which
operations are available on each host.

Date: 2026-12-15, updated 2026-12-17

## Problem

`core_alpha` has files, directories, symlinks, child processes, clocks and
structured concurrency. A simple command-line tool still cannot do several
ordinary things:

1. bound how long a step may take,
2. find the working directory or the user's home directory,
3. get unpredictable bytes for a token or a unique name,
4. resolve a path to its canonical spelling, set a modification time or
   create a hard link,
5. tell whether it is writing to a terminal, and how wide that terminal is.

This document proposes an API for each. All five are cheap to implement on
every backend because none needs a new kind of asynchronous wait. On C,
the calls that can block are jobs for the IO worker the runtime already
has. Signals, sockets and file watching do need a new kind of wait and are
out of scope.

## Design rules

Safety comes first, then ease of correct use, then speed. The rules below
come from what Rust, Scala and Haskell got right and from what each later
had to walk back.

1. **No setters for process-global state.** There is no `set_working_dir`,
   `set_env` or `exit`. Rust made `std::env::set_var` `unsafe` in the 2024
   edition because it races with every other reader. A changed working
   directory would also silently change the meaning of every relative path
   held by another fiber. `Command` already sets both for a child.
2. **Host facts are effects, not constants.** A value that can differ
   between two runs is a `Prog`. Haskell's `System.Info.os` and Rust's
   `cfg!(target_os)` are compile-time constants of the target. Bosatsu
   packages are also evaluated by the JVM tool at build time, so a pure
   host constant could be folded on the wrong machine. `path_sep` stays the
   one existing exception.
3. **Closed enums instead of strings.** The classic bug is comparing the OS
   name to `"macos"` on a host that says `"darwin"`. An enum with an
   `Other` case makes the comparison total and the spelling irrelevant.
4. **Units in the type or in the function name.** Haskell's
   `timeout :: Int -> IO a -> IO (Maybe a)` takes microseconds and is a
   well-known source of thousandfold errors. Rust's `Duration::from_secs`
   and Scala's `5.seconds` are the model.
5. **Infallible operations say so.** An operation that cannot fail has type
   `forall e. Prog[e, a]`, as `new_var` does, so callers need no handler.
6. **Never degrade silently.** A backend that cannot give the stated
   guarantee returns `Unsupported`. It never substitutes a weaker one, such
   as a non-cryptographic generator or a path-based lookup in place of a
   handle. This is the existing rule of `Bosatsu/IO/File`.
7. **Operate on the object you hold.** Metadata changes take a `Handle` or a
   directory handle plus a name, like Rust's `File::set_modified` and the
   `cap-std` crate. A terminal query takes the handle that will be written,
   like Rust's `IsTerminal`.
8. **Ship the decision, not just the primitive.** Where a correct decision
   needs several facts (`NO_COLOR`, `TERM`, is it a terminal), a utility
   makes it once. Users should not need to know the conventions.
9. **No new external types and no new `IOError` cases.** Every new type
   below is an ordinary Bosatsu `struct` or `enum`. Adding an `IOError`
   constructor would break every exhaustive match downstream.

## Summary

| Section | Package | New externals | Utilities written in Bosatsu |
|---|---|---|---|
| 1. Timeouts | `Bosatsu/Prog/Concurrent`, `Bosatsu/IO/Time` | none (`sleep` changes type and becomes infallible) | `cancel_when`, `timeout`, `timeout_or`, `duration_from_millis`, `duration_from_seconds` |
| 2. System info | `Bosatsu/IO/System` (new) | `working_dir`, `home_dir`, `hostname`, `process_id`, `available_parallelism`, `native_platform` | `platform`, `absolute_path`, the `Platform`, `OperatingSystem` and `Architecture` types |
| 3. Randomness | `Bosatsu/IO/Random` (new), `Bosatsu/IO/Bytes` | `random_bytes`, `hex_String` | `random_below`, `random_hex` |
| 4. File metadata | `Bosatsu/IO/File` | `canonicalize`, `set_mtime`, `native_set_mtime_at`, `native_create_hard_link`, `native_create_hard_link_at` | `set_mtime_at`, `create_hard_link`, `create_hard_link_at` |
| 5. Terminals | `Bosatsu/IO/Terminal` (new) | `is_terminal`, `terminal_size` | `use_color`, `display_width`, the `ColorChoice` and `TerminalSize` types |

The design adds 15 externals and changes two existing ones. `sleep`
becomes infallible. The private `native_rename_at` takes each directory
handle and name directly, as does `native_create_hard_link_at`, to avoid
allocating two wrappers per call.

"JVM" and "Node" below mean the evaluator on each platform. Both run
programs through the shared `ProgFibers` runner, so they differ only in
the host calls in `Predef.scala` and the two `PredefIoCorePlatform.scala`
files.

## 1. Timeouts

### Prior art

| | Shape | Notes |
|---|---|---|
| Haskell | `timeout :: Int -> IO a -> IO (Maybe a)` | The result shape is right. The bare `Int` of microseconds is not. It cannot interrupt a blocking foreign call. |
| Rust (tokio) | `timeout(dur, fut) -> Result<T, Elapsed>` | Typed `Duration`. Dropping the future is the cancellation. Blocking code is not preempted. |
| Scala (cats-effect) | `io.timeout(d)`, `io.timeoutTo(d, fallback)` | Raises `TimeoutException` or runs a fallback. Waits for the source's finalizers. `timeoutAndForget` exists for callers who accept a leak. |

Bosatsu follows Haskell for the result (`Option[a]`), Rust for the
duration type and cats-effect for cancellation: the timed-out program has
stopped and released everything before `timeout` returns. `timeout_or` is
cats-effect's `timeoutTo`. There is no `timeoutAndForget`. A fiber that
outlives its scope is exactly what structured concurrency rules out.

### API

All the new functions in this section can be written in Bosatsu.

In `Bosatsu/Prog/Concurrent`, one general combinator. It lives here
because it needs the private `run_pair`.

```bosatsu
# Run prog until trigger finishes. Returns Some(value) if prog finished,
# and None if trigger finished first and prog was canceled.
#
# - cancel_when returns only after prog has stopped and its brackets
#   have released.
# - An error from prog is raised, including a release that fails while
#   prog is being stopped. Failure takes precedence over the trigger.
# - If prog finishes while it is being stopped, its value is returned:
#   a finished program keeps the outcome it has.
# - trigger cannot fail, so there are no two errors to combine.
# - The trigger is canceled as soon as prog finishes.
def cancel_when[e, a](
  prog: Prog[e, a], trigger: forall f. Prog[f, Unit]
) -> Prog[e, Option[a]]
```

In `Bosatsu/IO/Time`:

```bosatsu
def duration_from_millis(millis: Int) -> Duration
def duration_from_seconds(seconds: Int) -> Duration

# After limit, request cancellation. Return None if prog was canceled.
# A completed value or an error survives cancellation.
def timeout[e, a](prog: Prog[e, a], limit: Duration) -> Prog[e, Option[a]]

# As timeout, but if the timer cancels prog, run on_timeout in place of
# prog. on_timeout starts only after prog has stopped and released, and
# the limit does not bound it.
def timeout_or[e, a](
  prog: Prog[e, a], limit: Duration, on_timeout: Prog[e, a]
) -> Prog[e, a]
```

`timeout_or` covers what callers do with a `None`. IO code usually fails,
and `IOError` already has a case for it:

```bosatsu
body <- timeout_or(read_all_bytes(h, 65536), duration_from_seconds(30),
  raise_error(TimedOut("reading response"))).await()
```

A default result is `pure(default)`, and any other program works too, such
as a second source or one that reads the clock to report how long it
waited:

```bosatsu
config <- timeout_or(fetch_config, duration_from_seconds(5),
  pure(default_config)).await()
```

Only the effects of `on_timeout` wait for the timeout. Bosatsu is strict,
so the argument of `raise_error(TimedOut(message))` is built before
`timeout_or` runs, as it would be for any function.

Alternatives considered: take the error itself (`error: e`), or a thunk
for it (`on_timeout: () -> e`). Both save little at the call site and
cover only failure, so a default or a retry would send the caller back to
`timeout` and a `match`. The thunk defers building the error, but its
closure costs about what a small error value does.

### Implementation

`cancel_when` uses `run_pair` to stop both fibers and inspect the final
outcome of `prog`. When the trigger wins, only a canceled program gives
`None`. A program that finishes while stopping keeps its value or error.

```bosatsu
def cancel_when[e, a](
  prog: Prog[e, a], trigger: forall f. Prog[f, Unit]
) -> Prog[e, Option[a]]:
  def decide(first, left, _):
    match left:
      case Succeeded(value): Succeeded(Some(value))
      case Errored(err): Errored(err)
      case Canceled:
        match first:
          case RightFirst(_): Succeeded(None)
          case LeftFirst(_): Canceled

  run_pair(prog, trigger, _ -> True, decide, (body, left, _) ->
    match left:
      case Errored(err): Errored(err)
      else: body
  )

def timeout[e, a](prog: Prog[e, a], limit: Duration) -> Prog[e, Option[a]]:
  cancel_when(prog, sleep(limit))

def timeout_or[e, a](
  prog: Prog[e, a], limit: Duration, on_timeout: Prog[e, a]
) -> Prog[e, a]:
  result <- timeout(prog, limit).await()
  match result:
    case Some(value): pure(value)
    case None: on_timeout
```

Public `race` is not enough. It needs one error type on both sides and a
`combine_errors` argument, and when the timer publishes first it discards a
value that `prog` completed while stopping. `run_pair` already keeps the
two error types apart.

`cancel_when` is also the building block for a later signals design:
`cancel_when(serve, await_signal(Interrupt))`.

### `sleep` becomes infallible

`cancel_when` needs a trigger that cannot fail. The existing `sleep`
external now matches the infallible timers in the three reference
ecosystems (`threadDelay`, `tokio::time::sleep`, `IO.sleep`).

```bosatsu
# Park this fiber for at least d. A zero or negative d returns at once.
external def sleep(d: Duration) -> forall e. Prog[e, Unit]
```

What changes:

- **Types.** `Prog` is covariant in its error, so every current use at
  `Prog[IOError, Unit]` still type checks.
- **Zero and negative durations.** All four backends return `pure(())`
  when constructing the program. Only positive durations need a timer.
- **Long durations.** Each runtime checks elapsed monotonic time after
  each bounded wait and sleeps again until the full duration has passed.
- **Host failures.** A host timer that fails to start is a runner fault,
  as an allocation failure is. It is no longer an `IOError`.

`core_alpha` 10 is unreleased, so this lands as part of it.

Alternative considered: keep `sleep` fallible and write `timeout` as
`cancel_when(prog, sleep(limit).recover(_ -> pure(())))`. A failed timer
would then fire at once and end the program early with no error to say
why. Ignoring the failure instead would remove the deadline and could
hang. Neither is as good as a timer that cannot fail.

### What the limit bounds

The limit bounds when cancellation is **requested**. `timeout` returns when
`prog` reaches its next safe point and has released.

- On the C runtime, parked IO is withdrawn, so a read from a pipe or a
  `wait` on a child stops promptly.
- On Python, JVM and Node, a host effect runs to completion before any
  other fiber steps. `timeout(read_bytes(stdin, n), limit)` returns only
  after the read does. `sleep`, joins, `cede` and `compute` are the points
  where the timer can win.
- A pure function is never interrupted on any backend.

The same limit applies to `timeout` in Haskell and tokio. It must be stated
in the doc comment, because a deadline that is silently not enforced is the
main way to misuse this API.

### Edge cases

- A zero or negative limit makes the timer ready immediately. The program
  still gets a turn. Running `timeout(pure(7), duration_from_nanos(0))`
  yields `Some(7)`. An immediate error also reaches the caller.
- `uncancelable` and `bracket` acquire and release sections inside `prog`
  delay the return, as they delay any cancellation.
- The timer starts when the `timeout` program runs, not when it is built.
- The fallback of `timeout_or` is an ordinary program. It has no time
  limit of its own, and canceling the caller cancels it.

## 2. System information

### Prior art for system information

| | Working dir | Home | CPUs | OS |
|---|---|---|---|---|
| Rust | `env::current_dir() -> io::Result<PathBuf>` | `env::home_dir() -> Option<PathBuf>` | `thread::available_parallelism() -> io::Result<NonZero<usize>>` | `env::consts::OS: &str` |
| Haskell | `getCurrentDirectory :: IO FilePath` | `getHomeDirectory`, `getXdgDirectory` | `getNumCapabilities` | `System.Info.os :: String` |
| Scala | `os.pwd`, `sys.props("user.dir")` | `os.home`, `sys.props("user.home")` | `Runtime.availableProcessors` | `sys.props("os.name")` |

Lessons taken:

- Rust's `available_parallelism` is non-zero by type, so `n / cpus` and
  "start `cpus` workers" are safe. Bosatsu guarantees a result of at least 1.
- Rust's `home_dir` was deprecated for years because it could return a
  surprising path. Bosatsu returns `None` unless the answer is an
  absolute path.
- Rust documents security warnings on `env::temp_dir` (predictable names in
  a shared directory) and `env::current_exe` (the path can be replaced).
  Neither is offered here.
- Java's `user.home` ignores `$HOME`. Every backend must apply one rule.

### System information API

New package `Bosatsu/IO/System`.

```bosatsu
package Bosatsu/IO/System

from Bosatsu/Prog import Prog, map
from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Path import Path, path_join

export (
  working_dir, absolute_path, home_dir, hostname, process_id,
  available_parallelism,
  OperatingSystem(), Architecture(), Platform(), platform,
)
exposes Bosatsu/IO/Error, Bosatsu/IO/Path, Bosatsu/Prog

# The absolute path of the working directory. It fails, usually with
# NotFound, if the directory was removed. Nothing in Bosatsu changes it,
# so two reads in one run agree unless something outside did.
external working_dir: Prog[IOError, Path]

# The user's home directory. None when the host has none or reports a
# path that is not absolute. POSIX: $HOME if set and not empty, otherwise
# the account database. Windows: %USERPROFILE%.
external home_dir: Prog[IOError, Option[Path]]

# The host's own name for itself. It is a label for logs and lock files,
# not an address: it need not resolve. InvalidUtf8 if it is not text.
external hostname: Prog[IOError, String]

# The id of this process. Never build a temporary file name from it. The
# name would be predictable; use create_temp_file.
external process_id: forall e. Prog[e, Int]

# How many CPUs this process may use, always at least 1. It respects CPU
# affinity where the host reports it. Use it to size a fan-out of child
# processes. `compute` already bounds its own workers.
external available_parallelism: forall e. Prog[e, Int]

enum OperatingSystem:
  Linux
  MacOs
  Windows
  OtherOs(name: String)

enum Architecture:
  Amd64
  Arm64
  OtherArch(name: String)

struct Platform(os: OperatingSystem, arch: Architecture)

# Private. The host's own spellings, e.g. ("Darwin", "arm64").
external native_platform: forall e. Prog[e, (String, String)]

# The platform this program is running on.
platform: forall e. Prog[e, Platform]

# Join a relative path to the working directory. An absolute path is
# returned unchanged. This is lexical: no symlink is resolved and no ".."
# is removed, since removing one is wrong when its parent is a symlink.
def absolute_path(path: Path) -> Prog[IOError, Path]:
  working_dir.map(cwd -> path_join(cwd, path))
```

### External or utility

| Name | Kind | Why |
|---|---|---|
| `working_dir`, `home_dir`, `hostname`, `process_id`, `available_parallelism` | external | Each is a host call. |
| `native_platform` | external, private | Returns the host's raw names. |
| `platform`, `OperatingSystem`, `Architecture`, `Platform` | Bosatsu | One table maps `"darwin"`, `"Darwin"`, `"Mac OS X"` and `"macos"` to `MacOs`. Four runtimes would otherwise each carry a copy, and the table is testable as pure code. |
| `absolute_path` | Bosatsu | `path_join` already returns an absolute child unchanged. |

`home_dir` could be approximated in Bosatsu with `get_env("HOME")`. It is
external because the account-database fallback and the Windows rule cannot
be written that way.

Per-user configuration and cache directories (Haskell's `getXdgDirectory`,
Rust's `dirs` crate) can be implemented in Bosatsu using `home_dir`, `get_env`
and `platform`. They are left to a follow-up, since the macOS convention
needs its own decision.

### Left out on purpose

| Not added | Reason | Use instead |
|---|---|---|
| `set_working_dir` | Process-global. Changes the meaning of relative paths in other fibers and defeats the `*_at` functions. | `Command`'s `cwd`, or `open_dir` and the `*_at` functions |
| `set_env`, `unset_env` | Process-global and racy. | `Command`'s environment edits |
| `temp_dir` | Invites predictable names in a shared directory. | `create_temp_file(None, ...)`, `with_temp_file`, `create_temp_dir` |
| `executable_path` | Means the interpreter on Python, JVM and Node, and is replaceable on disk. | A path passed in `Main`'s arguments |
| `exit` | Skips releases. Already decided in the IO design. | The `Int` returned from `Main` |

### Backends

| | C | Python | JVM | Node |
|---|---|---|---|---|
| `working_dir` | `uv_cwd` | `os.getcwdb()` | `Paths.get("").toAbsolutePath`, if it is still a directory | `fs.realpathSync.native(".")` as bytes |
| `home_dir` | `uv_os_homedir`, then `uv_os_get_passwd` | `$HOME`, then `pwd.getpwuid` | `$HOME`, then `user.home` | `$HOME`, then `os.userInfo()` |
| `hostname` | `uv_os_gethostname` | `socket.gethostname()` | `$HOSTNAME` / `%COMPUTERNAME%`, then `/proc/sys/kernel/hostname`, then `InetAddress.getLocalHost` | `os.hostname()` |
| `process_id` | `uv_os_getpid` | `os.getpid()` | `ProcessHandle.current().pid()` | `process.pid` |
| `available_parallelism` | `uv_available_parallelism` (already used) | `os.process_cpu_count()`, else `sched_getaffinity`, else `os.cpu_count()` | `Runtime.availableProcessors` | `os.availableParallelism()`, else `os.cpus().length` |
| `native_platform` | `uv_os_uname` | `sys.platform`, `platform.machine()` | `os.name`, `os.arch` | `process.platform`, `process.arch` |

All are synchronous and none parks the fiber. The only awkward cell is the
JVM hostname. `InetAddress.getLocalHost` can consult the resolver and be
slow, so it is the last resort.

Notes from the implementation:

- **Empty `$HOME`.** `uv_os_homedir` and Node's `os.homedir()` return an
  empty `$HOME` as it is. The rule is that an empty `$HOME` counts as
  unset, so C and Node read the account database themselves in that case.
  On Windows the JVM and Python read `%USERPROFILE%`, and Node calls
  `os.homedir()`, which reads it first.
- **A removed working directory on the JVM and Node.** The JVM answers
  from the directory it started in, and Node's `process.cwd()` answers
  from a cache. Neither notices that the directory is gone. The JVM
  checks that the path is still a directory and reports `NotFound`
  otherwise. Node asks for the physical path of `.` instead, which is
  what `getcwd` returns and fails the same way.
- **A working directory that is not UTF-8 on Node.** `process.cwd()`
  replaces bytes that are not UTF-8 with U+FFFD. The physical path of `.`
  is read as bytes, so the name is exact.
- **The JVM host name.** `InetAddress.getLocalHost` fails for a name
  that does not resolve, and a host name need not resolve. On Linux the
  JVM reads `/proc/sys/kernel/hostname`, which is what `gethostname`
  returns, before it tries the lookup. Other hosts have no such file, so
  there the lookup can still fail, with an `IOError`.
- **Scala.js outside Node.** `process_id`, `available_parallelism` and
  `native_platform` cannot fail by their types. In a browser they answer
  `0`, `1` and `("unknown", "unknown")`. The three fallible operations
  return `Unsupported`.
- **Spellings.** The table in `Bosatsu/IO/System` compares names without
  regard to ASCII case. `win32` and any name that starts with `windows`
  are `Windows`; `darwin`, `mac os x` and `macos` are `MacOs`; `amd64`,
  `x86_64` and `x64` are `Amd64`; `arm64` and `aarch64` are `Arm64`.
  Cygwin and MSYS report their own names and are `OtherOs`.

## 3. Randomness

### Prior art for randomness

| | Shape | Notes |
|---|---|---|
| Rust | `getrandom::fill(&mut buf) -> Result<(), Error>` | OS generator only. Never falls back to a weaker source. `rand`'s `random_range` is unbiased. |
| Haskell | `getEntropy :: Int -> IO ByteString` (`entropy`), `uniformRM` (`random`) | Pure generators are split from system entropy. |
| Scala | `cats.effect.std.SecureRandom[F]`, `java.security.SecureRandom` | A separate type from the non-secure `Random[F]`. |

Lessons taken:

- Keep reproducible and unpredictable randomness apart. `Bosatsu/Rand` is
  already a pure generator with an explicit seed. This package is only the
  unpredictable kind. There is no global seed to set, unlike Python's
  `random.seed`.
- `bytes % n` is biased. Offer the unbiased function so nobody writes the
  biased one.

### Randomness API

One addition to `Bosatsu/IO/Bytes`:

```bosatsu
# Two lowercase hex digits for each byte, high digit first, so the
# result has 2 * size_Bytes(bytes) characters.
# hex_String(from_List_Int([0, 171, 255])) is "00abff".
# A result too long for the backend's String ends the program, as
# running out of memory does. It is never shortened or empty.
external def hex_String(bytes: Bytes) -> String
```

Printing a digest, a token or a dump of bytes is common, and the host can
do it much better than a fold can. It knows the length before it starts,
so it allocates the string once, and it skips UTF-8 validation because hex
digits are ASCII. No decoder is proposed here, since nothing in this
design needs one. "`hex_String` when the result does not fit" below gives
the size limits.

New package `Bosatsu/IO/Random`.

```bosatsu
package Bosatsu/IO/Random

from Bosatsu/Prog import Prog, map
from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Bytes import Bytes, hex_String

export (random_bytes, random_below, random_hex)
exposes Bosatsu/IO/Bytes, Bosatsu/IO/Error, Bosatsu/Prog

# Exactly `count` bytes from the operating system's cryptographic
# generator. They are suitable for tokens, keys and unguessable names.
# - count < 0 is InvalidArgument. count == 0 returns empty_Bytes.
# - count above 2^31 - 1 is InvalidArgument on every backend. C, the
#   JVM and Node cannot hold more in one value, and Python follows them
#   so that no program depends on a larger count.
# - A host with no such generator returns Unsupported. No backend
#   substitutes a weaker source or returns fewer bytes.
external def random_bytes(count: Int) -> Prog[IOError, Bytes]

# A uniform Int in 0 <= result < bound. InvalidArgument unless bound > 0.
# Sampling rejects out-of-range draws, so there is no modulo bias.
def random_below(bound: Int) -> Prog[IOError, Int]

# 2 * byte_count lowercase hex digits from byte_count random bytes.
# 16 bytes is enough for a name no one can guess.
# A byte_count whose hex does not fit in a String ends the program, as
# hex_String does.
def random_hex(byte_count: Int) -> Prog[IOError, String]:
  random_bytes(byte_count).map(hex_String)
```

### Randomness primitives and utilities

| Name | Kind | Why |
|---|---|---|
| `random_bytes` | external | The one host call. |
| `hex_String` | external | Pure, and Bosatsu could write it as a fold. The host allocates the result once and does not validate it. |
| `random_below` | Bosatsu | Draw `ceil(bits(bound) / 8)` bytes, mask to `bits(bound)`, retry if the value is not below `bound`. Fewer than two draws are expected. |
| `random_hex` | Bosatsu | `map` of `hex_String` over `random_bytes`. |

Seeding a `Rand` from the OS is a one-line utility, but `Bosatsu/Rand` is
not an exported `core_alpha` package today. It belongs with the decision to
export it.

### Randomness backends

| | C | Python | JVM | Node |
|---|---|---|---|---|
| `random_bytes` | synchronous `uv_random` on the IO worker | `os.urandom` | `new SecureRandom().nextBytes` | `crypto.randomBytes` |
| `hex_String` | one `bsts_string_mut(2 * (size_t)len)`, filled from a 16-entry table | `.hex()` on the slice | the size check, then one `Array[Char]` of `2 * len`, in the shared `Predef.scala` | the same code as the JVM, with Node's limit |

On the JVM use `new SecureRandom()`, not `getInstanceStrong`, which can
block for a long time on some hosts.

#### `hex_String` when the result does not fit

A `Bytes` can be large enough that its hex is longer than a `String` can
be. Whether that can happen depends on the backend:

| | Largest `Bytes` | Largest `String` | Largest `Bytes` whose hex fits |
|---|---|---|---|
| C | 2^31 - 1 bytes (`int len`) | 2^63 - 1 UTF-8 bytes (`BSTS_STRING_LEN_LIMIT`) | any |
| Python | host memory | host memory | any |
| JVM | 2^31 - 1 bytes | 2^31 - 1 chars | 2^30 - 1 bytes |
| Node | 2^31 - 1 bytes | 2^29 - 24 chars in current V8 | 2^28 - 12 bytes |

So C and Python always have room, the JVM runs out above 1 GiB of bytes
and Node above 256 MiB.

When the result does not fit, `hex_String` ends the program the way
running out of memory does. The program asked for a value the host cannot
hold, which is what out of memory means, and
[Prog Concurrency API Design](prog_concurrency_design.html) allows that as
the only runtime crash. It is also not a new failure: any function that
builds a `String`, such as concatenation, can meet the same limit.

Each backend has to do this on purpose:

- **C.** No length fails the limit, but the doubling must be done in
  `size_t`. `2 * len` in `int` overflows from 2^30 bytes up, which is
  undefined behavior. `bsts_string_mut` already aborts when the
  allocation fails.
- **JVM.** `2 * len` in `Int` is negative from 2^30 bytes up, and
  `new Array[Char]` would throw `NegativeArraySizeException`. That is an
  ordinary exception, and the wrong kind of failure. Compare in `Long`
  first and throw `OutOfMemoryError`, as the JDK's `String.repeat` does.
  The evaluator already treats that error as fatal: it catches only
  non-fatal exceptions, and a run rethrows it after releasing what it
  owns.
- **Node.** The same code and the same `OutOfMemoryError`, with the limit
  read from `buffer.constants.MAX_STRING_LENGTH`. Without the check V8
  throws `RangeError: Invalid string length`, which Scala.js presents as
  an ordinary exception.
- **Python.** `.hex()` raises `MemoryError` when it cannot allocate.
  There is no fixed limit to check.

`random_hex` passes a count that `random_bytes` accepts straight to
`hex_String`, so it ends the program above the same sizes. It adds no
check of its own, because the limit differs by backend and a request that
large is gigabytes of output.

Alternatives considered:

- **Return `Option[String]`.** Every caller would handle a case that
  takes a gigabyte of input to reach, and which inputs give `None` would
  differ by backend.
- **Return the empty string.** `concat_all_Bytes` and
  `utf8_bytes_from_String` do return empty `Bytes` today when a result
  passes 2^31 - 1 bytes. That is a wrong answer with no signal, and
  `hex_String` does not copy it.

#### `random_bytes` on C

`random_bytes` is one more job for the runtime's IO worker. It is
submitted with `bsts_Bosatsu_Prog_suspended_submit_io`, as every file
operation is:

1. The effect checks `count` on the loop and suspends the fiber.
2. The IO worker allocates the bytes and fills them with the synchronous
   form of `uv_random`.
3. The completion runs on the loop and resumes the fiber with the `Bytes`
   or the `IOError`.

Every request takes this path, whatever its count, so the loop never runs
the generator itself. The fiber parks, the loop keeps running, and the
result arrives in a completion on the loop. Like the file operations, the
job registers no cancel hook: it is short, and a canceled fiber stops when
it completes. The IO pool has one worker today, so a request waits its
turn behind file operations.

Alternative considered: the asynchronous form of `uv_random`, which takes
a callback. It runs on libuv's own thread pool, and the C runtime does not
use that pool. In the pinned libuv it can abort the process when a thread
fails to start. The section "Keep computation separate from filesystem
work" in [Prog Concurrency API Design](prog_concurrency_design.html) gives
the rule, and it covers indirect users of the pool such as this one. If
the runtime later accepts libuv's pool, this call can move with the file
operations.

The staging name behind `replace_file` already calls `uv_random` this way.
With `random_bytes` and `hex_String` that name can be built in Bosatsu as
a prefix and `random_hex(16)`. That removes `native_stage_name` from all
four backends, which build the name three different ways today.

Cost is one host call per `random_bytes`, and on C one trip to the IO
worker. A tool that needs many non-secret random values should seed
one pure generator rather than call `random_below` in a loop.

## 4. File metadata: canonical paths, modification times, hard links

All additions go in `Bosatsu/IO/File` and follow its existing conventions.
A lookup has a path form and an `_at` form relative to an open directory.
An operation on an open object takes its `Handle` under the plain name, as
`set_mode` and `sync` do.

### Prior art for file metadata

| | Canonical path | Set mtime | Hard link |
|---|---|---|---|
| Rust | `fs::canonicalize(p) -> io::Result<PathBuf>` | `File::set_modified(SystemTime)`, on the open file | `fs::hard_link(original, link)` |
| Haskell | `canonicalizePath :: FilePath -> IO FilePath` | `setModificationTime :: FilePath -> UTCTime -> IO ()` | `createLink` (`unix`) |
| Scala | `path.toRealPath()` | `Files.setLastModifiedTime(path, t)`, `os.mtime.set` | `Files.createLink(link, existing)`, `os.hardlink` |

Lessons taken:

- Rust's `canonicalize` fails when the path does not exist. Haskell's
  returns a partly resolved path instead, and the caller cannot tell which
  part was checked. Bosatsu fails.
- Rust's `canonicalize` returns `\\?\` verbatim paths on Windows, which
  many programs then mishandle (hence the `dunce` crate). Bosatsu returns
  the ordinary drive-absolute spelling whenever one exists.
- Rust sets times on the open `File`. That is the form that cannot be
  redirected by a concurrent rename, and it is how `set_mode` already
  works here.
- Rust and Java take the two hard-link arguments in opposite orders.
  Bosatsu uses the order `create_symlink` already has.

### File metadata API

```bosatsu
# Resolve every symlink, "." and ".." and return the absolute path of an
# existing entry. NotFound if any component, including the last, is
# missing.
#
# The result is a snapshot. It is right for display, for a cache key and
# for choosing a base directory once. It is not a security check: a path
# that is canonical now can resolve elsewhere by the next lookup. To
# confine access to a directory, use open_dir and the *_at functions.
# To ask whether two paths name one object, open both and use same_file.
external def canonicalize(path: Path) -> Prog[IOError, Path]

# Set the modification time of this open object and leave its access
# time alone, as set_mode changes its mode. Filesystems round: after
# setting, stat can report an earlier time, by up to two seconds on
# some. InvalidArgument for a time the host cannot represent. If
# unsupported (including regular files on the JVM), use set_mtime_at
# with the open parent.
external def set_mtime(h: Handle, mtime: Instant) -> Prog[IOError, Unit]

# Set the modification time of one child of an open directory. A final
# symlink is changed itself, not followed, matching stat_at.
def set_mtime_at(dir: Handle, name: Path, mtime: Instant) -> Prog[IOError, Unit]

# Create `link` as a second name for the file `existing`. Never replaces:
# an existing `link` is AlreadyExists. A symlink at `existing` is linked
# itself, not followed. A directory is an error. Different filesystems
# give CrossDeviceLink.
def create_hard_link(existing: Path, link: Path) -> Prog[IOError, Unit]

def create_hard_link_at(
  existing_dir: Handle, existing_name: Path, link_dir: Handle, link_name: Path
) -> Prog[IOError, Unit]
```

### File metadata primitives and utilities

| Name | Kind | Why |
|---|---|---|
| `canonicalize` | external | Host call. No leaf validation is needed. |
| `set_mtime` | external | Host call on a descriptor. |
| `native_set_mtime_at` | external, private | Host call. |
| `set_mtime_at` | Bosatsu | `checked(name, native_set_mtime_at(...))`, as every other `_at` function validates its name. |
| `native_create_hard_link`, `native_create_hard_link_at` | external, private | Host calls. |
| `create_hard_link`, `create_hard_link_at` | Bosatsu | Validate names with `file_target` and `checked`, then call the native form. |

`set_mtime` has no form that takes a path. The plain name is the handle
form, as with `set_mode`, so a path form would need another name. With a
path, open the parent and name the child:
`with_dir(parent, dir -> set_mtime_at(dir, name, mtime))`. That also works
for regular files on the JVM, where the handle form does not. A "touch" is
`now_wall` followed by either form.

Copying a file is already expressible with `with_file`, `replace_file`
and `copy_bytes`. A
`copy_file` utility that uses the host's clone call (`uv_fs_copyfile`) for
speed is worth a separate proposal.

### Why these are hard to misuse

- `canonicalize` then "check the prefix" then "open the path" is the
  classic insecure sandbox. The doc comment names the safe alternative,
  and that alternative already exists.
- Mode and time changes have no form that silently follows a final
  symlink.
- `create_hard_link` is exclusive. Swapping its arguments yields
  `NotFound` or `AlreadyExists`, never a replaced file.
- The filesystem and host binding can round a timestamp. Compare against
  the stored value read back with `stat`.

### File metadata backends

| | C | Python | JVM | Node |
|---|---|---|---|---|
| `canonicalize` | `realpath(3)` on the IO worker | `os.path.realpath(p, strict=True)` | `toRealPath()` | `fs.realpathSync.native` |
| `set_mtime` | `futimens` with `UTIME_OMIT` | `os.utime(fd, ns=...)` | directories only, else Unsupported | `fs.futimesSync` |
| `native_set_mtime_at` | `utimensat` with `AT_SYMLINK_NOFOLLOW` | `os.utime(name, dir_fd=..., follow_symlinks=False)` | `SecureDirectoryStream.getFileAttributeView(name, ..., NOFOLLOW_LINKS).setTimes` | Unsupported unless descriptor-relative lookup exists |
| `native_create_hard_link` | `linkat` with flags `0` | `os.link(..., follow_symlinks=False)` | `linkat` on Linux and macOS | `fs.linkSync` on Linux |
| `native_create_hard_link_at` | `linkat` | `os.link` with both `dir_fd`s | Unsupported | Unsupported |

Notes:

- The C runtime calls `futimens` and `utimensat` directly.
  `uv_fs_futime` takes seconds as a `double`, which cannot hold nanosecond
  times, and only recent libuv can leave the access time unchanged.
- On macOS and in Python, `realpath` can resolve `regular-file/..` even
  though the lookup fails. Check the original spelling with `stat` first.
  Python 3.9 lacks the strict option and uses `Path.resolve(strict=True)`.
- POSIX leaves the behavior of `link()` on symlinks to the host. On macOS
  it follows the symlink. The JVM uses `linkat` with flags `0` to link the
  entry itself and to identify `EXDEV` without parsing an error message.
  Node has no `linkat` and returns `Unsupported` outside Linux.
- Python and Node set both times in one call. They read the access time
  from the same descriptor or directory-relative entry and pass it back.
  Node takes seconds as a double. Passing numeric strings preserves the
  sign of pre-epoch times that Node would otherwise replace with "now".
- The JVM needs a secure directory stream to set times. Its no-follow
  attribute view opens the child to change its times, so `set_mtime_at`
  supports regular files and directories and returns `Unsupported` for
  symlinks and special files.

## 5. Terminals

### Prior art for terminals

| | Is it a terminal | Size |
|---|---|---|
| Rust | `std::io::IsTerminal`: `stdout().is_terminal() -> bool` | `terminal_size() -> Option<(Width, Height)>` (crate) |
| Haskell | `hIsTerminalDevice :: Handle -> IO Bool` | `size :: IO (Maybe (Window n))` (`terminal-size`) |
| Scala / Java | `System.console() != null`, `Console.isTerminal()` since JDK 22 | none in the JDK; JLine's `Terminal.getSize` |

Lessons taken:

- Rust and Haskell ask about a specific stream. Java asks about the
  process, which is wrong as soon as only one of stdout and stderr is
  redirected. The API takes the `Handle`.
- A terminal can report a size of 0 by 0. Code that divides by the width
  then fails only inside some CI systems. The size is an `Option`, and
  both numbers are at least 1 when it is present.
- Color decisions are made wrongly in many tools because the conventions
  (`NO_COLOR`, `TERM=dumb`, a `--color` flag) are folklore. Rust's `clap`
  and `anstream` settled on a three-way `ColorChoice`. Bosatsu ships the
  same decision as a function.

### Terminal API

New package `Bosatsu/IO/Terminal`.

```bosatsu
package Bosatsu/IO/Terminal

from Bosatsu/Prog import Prog, pure, map, recover, await
from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Handle import Handle
from Bosatsu/IO/Process import get_env

export (
  is_terminal, TerminalSize(), terminal_size,
  ColorChoice(), use_color, display_width,
)
exposes Bosatsu/IO/Error, Bosatsu/IO/Handle, Bosatsu/Prog

# Whether this handle is connected to a terminal. Ask about the handle
# you are going to read or write. BadFileDescriptor for a closed handle.
# Unsupported when the backend cannot answer for this handle.
external def is_terminal(h: Handle) -> Prog[IOError, Bool]

# Both fields are at least 1 in a value the runtime returns.
struct TerminalSize(columns: Int, rows: Int)

# The size of the terminal behind this handle. None when the handle is
# not a terminal or the terminal reports no size. The answer is a
# snapshot. Ask again before each redraw; the query is cheap.
external def terminal_size(h: Handle) -> Prog[IOError, Option[TerminalSize]]

# What the user asked for, usually from a --color flag.
enum ColorChoice:
  Auto
  Always
  Never

# Whether to write color and other escape sequences to `out`.
# Always and Never are obeyed. Auto is True only if NO_COLOR is unset or
# empty, TERM is not "dumb", and `out` is a terminal. Any failure to find
# out is False: when in doubt, write plain text.
def use_color(out: Handle, choice: ColorChoice) -> forall e. Prog[e, Bool]

# The width to wrap or truncate to when writing to `out`: a positive
# integer in COLUMNS if set, else the terminal's width, else `default`.
def display_width(out: Handle, default: Int) -> forall e. Prog[e, Int]
```

### Terminal primitives and utilities

| Name | Kind | Why |
|---|---|---|
| `is_terminal`, `terminal_size` | external | Host calls on a descriptor. |
| `TerminalSize`, `ColorChoice` | Bosatsu types | Plain data. |
| `use_color` | Bosatsu | `get_env` twice, then `is_terminal`, with errors recovered to `False`. |
| `display_width` | Bosatsu | `get_env("COLUMNS")` with `string_to_Int`, then `terminal_size`. The order is Python's `shutil.get_terminal_size`: an exported `COLUMNS` is a deliberate override. |

The two utilities are infallible by type. A formatting decision should
never be the reason a tool fails, and the conservative answer is always
available.

### Out of scope

Raw mode, echo control and cursor movement change terminal state that must
be restored on every exit path, including a signal. They need `bracket`
and the signal design. Escape sequences themselves need no runtime support
and can be an ordinary Bosatsu library. Window-size change notifications
come with signals.

### Terminal backends

| | C | Python | JVM | Node |
|---|---|---|---|---|
| `is_terminal` | `isatty(fd)` | `os.isatty(fd)` | see below | `tty.isatty(fd)` |
| `terminal_size` | `ioctl(fd, TIOCGWINSZ)` | `os.isatty(fd)`, then `os.get_terminal_size(fd)` | see below | `process.stdout` / `process.stderr` `columns` and `rows`; Unsupported for a terminal behind any other handle |

Both C calls return at once, so they run as direct effects with no trip
through the IO worker. `uv_tty_get_winsize` needs an initialized
`uv_tty_t`, which reopens the terminal and changes its mode, so the
runtime uses `ioctl` on the descriptor it already has.

The JVM cannot ask about one descriptor. What it answers depends on the
handle:

| Handle | `is_terminal` | `terminal_size` |
|---|---|---|
| stdin or stdout of the process | `True` if the console is a terminal, else Unsupported | Unsupported |
| stderr of the process | Unsupported | Unsupported |
| a file | Unsupported | Unsupported |
| a pipe to a child, a directory | `False` | `None` |
| a file, a pipe or a directory after its close | BadFileDescriptor | BadFileDescriptor |

1. On JDK 22 or later, if `System.console()` is present and its
   `isTerminal()` is true, both stdin and stdout are terminals.
2. Otherwise the answer is `Unsupported`. A false `isTerminal()` does
   not say which of the two was redirected.

`use_color` then answers `False` and `display_width` falls back to
`COLUMNS` or the caller's value, so a tool run through the JVM evaluator
usually prints plain text at a fixed width. That is the right degradation
for an evaluator used mostly in builds and tests.

Notes from the implementation:

- **What the JVM does know.** A pipe to a child and a directory are never
  terminals, so they get `False` and `None`, not Unsupported. A file
  stays Unsupported: its path may have named a terminal device.
- **`Console.isTerminal` by name.** The method arrived in JDK 22 and the
  build compiles against JDK 17, so the evaluator looks it up by
  reflection. The native image is built from GraalVM for JDK 23, and a
  `reflect-config.json` in the core jar registers the method there. On an
  older JDK the lookup finds nothing and stdin and stdout are
  Unsupported.
- **Runs that read a string.** Both evaluators can run a program on a
  string for stdin and return what it printed as strings. `tool test`
  does, and so does a host that embeds the evaluator. The three standard
  handles of such a run are not terminals on the JVM or on Node, whatever
  the process is attached to: `False` and `None`.
- **A stale size on Node.** Node reads the size when it makes the stream
  and again when its event loop handles a resize. The evaluator runs a
  program to its end without returning to that loop, so a resize during
  the run is not seen. Node has no public call that asks the terminal.
- **A terminal Node cannot measure.** `tty.isatty` answers for any
  descriptor, but only the stdout and stderr streams carry a size. A
  terminal on stdin, or one a program opened as a file, is `True` for
  `is_terminal` and Unsupported for `terminal_size`.
- **No size.** A terminal that reports zero columns or zero rows has no
  size on any backend. On C every failure of the `ioctl` means "not a
  terminal". Python asks `os.isatty` first, because hosts disagree on the
  error the size query gives for a descriptor that is not a terminal.
- **A descriptor that is not open.** BadFileDescriptor is for a handle
  the program closed. A handle that is open over a descriptor that is
  not, such as stdin in a process started with `<&-`, is not a terminal:
  `False` and `None` on C, Python and Node. On C a handle whose close is
  still in flight counts as closed.
- **`TERM` not set.** Only `TERM=dumb` turns color off. A `TERM` that is
  not set does not, and a `NO_COLOR` that is set to the empty string is
  treated as unset, as https://no-color.org says.
- **`COLUMNS`.** The value counts only when `string_to_Int` reads it as
  a positive integer: base-10 digits and nothing else. Anything else is
  ignored and the terminal is asked.

## Implementation plan

Each new external needs the same five edits:

1. the declaration in the package source under `test_workspace/Bosatsu/`,
2. JVM and Node: a `ReservedPackage` entry for each new package, the
   registration in `Predef.scala` or the platform's
   `PredefIoCorePlatform.scala`, and `ReservedNamesTest`,
3. Python: the function in `test_workspace/ProgExt.py` and its line in
   `test_workspace/Prog.bosatsu_externals`,
4. C: a `bosatsu_ext_Bosatsu_l_IO_l_<Package>.h` header and the
   implementation in `bosatsu_ext_Bosatsu_l_IO_l_Core.c`
   (`hex_String` goes in the existing `Bosatsu/IO/Bytes` files),
5. `test_workspace/core_alpha_conf.json`: add `Bosatsu/IO/System`,
   `Bosatsu/IO/Random` and `Bosatsu/IO/Terminal` to `exported_packages`.

The sections are independent and can land in any order. Suggested order,
smallest first:

1. Timeouts. The only runtime change is `sleep`: its type, and what each
   runtime does with a negative or very long duration.
2. Randomness. `hex_String` first: it is pure and stands alone. Then
   `random_bytes`, which on C is one more job for the IO worker.
3. System info. Six externals, all one-line host calls.
4. Terminals. Two externals and the JVM decision above.
5. File metadata. Five externals with the most per-backend variation.

## Tests

- **`sleep`.** A negative and a zero duration return without parking; a
  sleep longer than the host timer's range parks and can still be
  canceled.
- **Timeouts.** Extend `ConcurrentTest.bosatsu`: `prog` wins, the timer
  wins, `prog` fails, a release fails while stopping, `prog` completes
  while stopping, and cancellation of the caller. For `timeout_or`: the
  fallback does not run when `prog` wins, and when the timer wins it runs
  once, after `prog`'s release. All use `sleep` and joins, so they run the
  same on every backend.
- **System info.** `working_dir` is absolute and `stat` finds it;
  `available_parallelism` is at least 1; `platform` maps every spelling in
  the table, tested as a pure function over strings; a child that inherits
  the directory prints the same path with `pwd -P`. The C and Python tests
  also move the process with `chdir`, read the directory again, and remove
  it to get `NotFound`. A Bosatsu child started with `Command`'s `cwd`
  needs a launcher for each backend and is not tested.
- **`hex_String`.** Added to the `Bytes` tests: the empty value, every
  byte from 0 to 255 against a table, and a slice with a non-zero offset.
  On the JVM and Node the size check is its own function of a length and
  a limit, tested on both sides of the limit without allocating.
- **Randomness.** Sizes 0, 1 and a large count have exact lengths; a
  negative count and one above 2^31 - 1 are `InvalidArgument`; two 32-byte
  draws differ; `random_hex(16)` has 32 characters; `random_below` stays
  in range for bounds 1, 2, 255, 256, 257 and a bound wider than 64 bits.
  On C, several fibers that call `random_bytes` at once all complete, and
  a timer on another fiber fires while a large request is being filled.
- **File metadata.** `canonicalize` through a symlink chain, on a
  missing leaf and on a dangling link; `set_mtime` on an open file, then
  `stat_handle`, within the filesystem's rounding; `set_mtime_at` on a symlink leaves the target's
  time alone; a hard link passes `same_file`; an existing link name is
  `AlreadyExists`.
- **Terminals.** A handle on a regular file, a directory and a pipe is
  not a terminal and has no size; a closed handle is `BadFileDescriptor`.
  `TerminalTest.bosatsu` checks these on every backend, and that the two
  utilities give the plain-text answer for each. What `NO_COLOR` and
  `TERM` allow, and what `COLUMNS` asks for, are pure functions tested
  over a table in the package. A true terminal needs a pty. The C tests
  open one and resize it. The Python tests open one too, and there run
  `use_color` and `display_width` over a table of choice, `NO_COLOR`,
  `TERM` and `COLUMNS`, with the environment edited in place.
  The JVM tests supply the console's answer, and the Node tests supply
  `tty.isatty` and the stream's size.

## Open questions

1. `Bosatsu/IO/System` or `Bosatsu/IO/Host` for the package name?
2. Should `get_env` and `env_names` be re-exported from the new system
   package, since that is where users will look for them?
3. Is `Unsupported` right for terminal queries on the JVM, or should the
   evaluator probe with a child process that inherits the descriptor?
   A third way: the JVM backend already calls libc for `remove` and for
   symlinks, through JNA and through the native image's C interface.
   `isatty` and the window size `ioctl` on descriptors 0, 1 and 2 could
   go the same way and answer for each standard handle by itself.
4. Should `OperatingSystem` name more systems now? Adding a case later breaks
   exhaustive matches, while `OtherOs(name)` already carries the name.
