---
github.base_url=
---

# `Bosatsu/IO/Process`

source code:
- [`test_workspace/Bosatsu/IO/Process.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Process.bosatsu)

public dependencies: [`Bosatsu/IO/Bytes`](Bytes.html), [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/IO/Handle`](Handle.html), [`Bosatsu/IO/Path`](Path.html), [`Bosatsu/IO/Time`](Time.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command),
[`CommandScopeError`](#type-commandscopeerror), [`Completed`](#type-completed),
[`Environment`](#type-environment), [`FailureReason`](#type-failurereason),
[`Partial`](#type-partial), [`Process`](#type-process), [`RunError`](#type-runerror),
[`SpawnResult`](#type-spawnresult), [`Stdio`](#type-stdio), [`StdioConfig`](#type-stdioconfig),
[`StopResult`](#type-stopresult), [`WorkingDirectory`](#type-workingdirectory)
- Values: [`env_names`](#value-env-names), [`get_env`](#value-get-env), [`kill`](#value-kill),
[`poll`](#value-poll), [`run_capture`](#value-run-capture), [`spawn`](#value-spawn),
[`spawn_command`](#value-spawn-command), [`terminate`](#value-terminate), [`wait`](#value-wait),
[`wait_timeout`](#value-wait-timeout), [`with_command`](#value-with-command),
[`with_process`](#value-with-process)

## Types

<a id="type-capturelimits"></a>

### `CaptureLimits`

```bosatsu
type CaptureLimits
```

#### Constructors

- CaptureLimits(
      timeout: Option[Bosatsu/IO/Time::Duration],
      idle_timeout: Option[Bosatsu/IO/Time::Duration],
      stop_grace: Bosatsu/IO/Time::Duration,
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

<a id="type-partial"></a>

### `Partial`

```bosatsu
type Partial
```

#### Constructors

- `Partial(exit_code: Option[Int], stdout: Bosatsu/IO/Bytes::Bytes, stderr: Bosatsu/IO/Bytes::Bytes)`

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

- SpawnResult(
      proc: Process,
      stdin: Option[Bosatsu/IO/Handle::Handle],
      stdout: Option[Bosatsu/IO/Handle::Handle],
      stderr: Option[Bosatsu/IO/Handle::Handle]
  )

<a id="type-stdio"></a>

### `Stdio`

```bosatsu
type Stdio
```

#### Constructors

- `Inherit`
- `Null`
- `Pipe`
- `UseHandle(handle: Bosatsu/IO/Handle::Handle)`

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

<a id="type-workingdirectory"></a>

### `WorkingDirectory`

A failed string_to_Path must never select the caller's working directory.

```bosatsu
type WorkingDirectory
```

#### Constructors

- `InDirectory(path: Bosatsu/IO/Path::Path)`
- `InheritCwd`

## Values

<a id="value-env-names"></a>

### `env_names`

List environment variable names. When enumeration is unsupported
(as in the Node evaluator), use `get_env(name)` for each known key.
This cannot discover unknown keys.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`String`](../Predef.html#type-string)

```bosatsu
env_names: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[String]]
```

<a id="value-get-env"></a>

### `get_env`

Read one environment variable by name. Hosts without an environment
can pass configuration as an explicit argument instead.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def get_env(name: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-kill"></a>

### `kill`

Request forced termination. There is no portable way to force exit
on a host without signaling. Closing the child's input pipe can ask
a cooperative child to exit if its protocol recognizes EOF.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def kill(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-poll"></a>

### `poll`

Check for an exit without blocking. Where polling is unsupported,
`wait` suffices if blocking is acceptable and a child was started.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def poll(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-run-capture"></a>

### `run_capture`

None sends EOF. The byte limit is shared by stdout and stderr. A nonzero
exit is a Completed result, provided both streams were captured completely.
Scala.js reports `StartFailed(Unsupported(...))`. Accept precomputed
`Bytes` for portable processing. No stream helper can run a command there.

references: [`Bosatsu/IO/Bytes::Bytes`](Bytes.html#type-bytes), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command), [`Completed`](#type-completed), [`Option`](../Predef.html#type-option), [`RunError`](#type-runerror)

```bosatsu
def run_capture(cmd: Command, input: Option[Bosatsu/IO/Bytes::Bytes], limits: CaptureLimits) -> Bosatsu/Prog::Prog[RunError, Completed]
```

<a id="value-spawn"></a>

### `spawn`

Start a child with inherited working directory and environment.
The effect returns when launch succeeds or fails.
The caller owns the child and each `Pipe` handle in the result. Prefer
`with_process`, which stops, reaps and closes on every exit, including
cancellation. A child that has not been waited for when the run ends is
killed and reaped then, and pipes left open are closed.
If borrowing a handle is unsupported, choose `Pipe` and transfer data
explicitly, or `Inherit` for the parent's streams. The Scala.js evaluator
cannot spawn children. For portable code, accept the result as input.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def spawn(cmd: String, args: List[String], stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-spawn-command"></a>

### `spawn_command`

Start a configured child. Choose `Pipe` instead of an unsupported
`UseHandle` and arrange to service the pipe. With inherited settings
`spawn` is sufficient. Neither launches children on Scala.js.
Ownership is as for `spawn`. Prefer `with_command`.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def spawn_command(cmd: Command, stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-terminate"></a>

### `terminate`

Request termination. If signaling is unsupported and the protocol
treats EOF as a stop request, close the child's input pipe. Waiting
for a cooperative exit can block indefinitely.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def terminate(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-wait"></a>

### `wait`

Wait for the child to exit and return its status. On C this suspends
the calling Prog while the event loop continues. Scala.js has no child
process support or substitute.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Process`](#type-process)

```bosatsu
def wait(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-wait-timeout"></a>

### `wait_timeout`

Wait for at most the given duration. If a bounded wait is unsupported,
use `wait` only if an unbounded wait is acceptable.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def wait_timeout(p: Process, d: Bosatsu/IO/Time::Duration) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-with-command"></a>

### `with_command`

Start a child and lend it to use. On every exit, including a failure
or cancellation of use, stop the direct child if it is still running,
reap it and close all returned pipes. A child that is still running
gets terminate, then grace to exit, then kill. Handles borrowed through
UseHandle remain caller-owned.
The scope has no error type of its own. map_error turns
`LaunchFailed(err)` and `CleanupFailed(err)` into the caller's type. If
use fails with `first` and cleanup with `second`, the error is
`combine_errors(first, map_error(CleanupFailed(second)))`. Several
cleanup failures arrive as one MultipleErrors, in the order they
happened. CleanupFailed means the command was launched, so do not
restart it on that basis.
map_error is a pure function, where core_alpha 9 took a handler that
returned a Prog. Keep it pure. The two failures are raised inside the
bracket's protected acquire and release, whose results are a
SpawnResult and Unit, so a handler's `a` has nowhere to go there.
Raised there, a cleanup failure is the scope's error even when use was
canceled. A handler with effects could only run after the bracket:
- Unprotected, a request that arrives before the handler raises ends
  the program as `Canceled` and the cleanup failure is never reported.
- Protected, the caller's handler cannot be canceled, and its value is
  still dropped whenever use failed or was canceled.
To run effects on a failure or turn it into a value, use `recover`
around the scope.
If borrowing is unsupported, choose `Pipe` up front and service it
explicitly. Scala.js callers must supply input without spawning.

references: [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`CommandScopeError`](#type-commandscopeerror), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def with_command[a, b](
    cmd: Command,
    stdio: StdioConfig,
    grace: Bosatsu/IO/Time::Duration,
    map_error: CommandScopeError -> a,
    combine_errors: (a, a) -> a,
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-with-process"></a>

### `with_process`

Scope a child with inherited working directory and environment, as
`with_command` does. map_error receives a launch or cleanup failure.
Use `Pipe` for explicit transfers when `UseHandle` is unsupported.
Scala.js cannot launch a child. Supply the data directly there.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def with_process[a, b](
    cmd: String,
    args: List[String],
    stdio: StdioConfig,
    grace: Bosatsu/IO/Time::Duration,
    map_error: Bosatsu/IO/Error::IOError -> a,
    combine_errors: (a, a) -> a,
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```