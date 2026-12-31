---
github.base_url=
---

# `Bosatsu/IO/Process`

source code:
- [`test_workspace/Bosatsu/IO/Process.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Process.bosatsu)

public dependencies: [`Bosatsu/Bytes`](../Bytes.html), [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/IO/Handle`](Handle.html), [`Bosatsu/IO/Path`](Path.html), [`Bosatsu/IO/Time`](Time.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command),
[`CommandScopeError`](#type-commandscopeerror), [`Completed`](#type-completed),
[`Environment`](#type-environment), [`FailureReason`](#type-failurereason),
[`Partial`](#type-partial), [`Process`](#type-process), [`RunError`](#type-runerror),
[`SpawnResult`](#type-spawnresult), [`Stdio`](#type-stdio), [`StdioConfig`](#type-stdioconfig),
[`StopResult`](#type-stopresult), [`WorkingDirectory`](#type-workingdirectory)
- Values: [`command`](#value-command), [`kill`](#value-kill), [`poll`](#value-poll),
[`run_capture`](#value-run-capture), [`spawn`](#value-spawn),
[`spawn_command`](#value-spawn-command), [`terminate`](#value-terminate), [`wait`](#value-wait),
[`wait_timeout`](#value-wait-timeout), [`with_command`](#value-with-command),
[`with_process`](#value-with-process)

## Types

<a id="type-capturelimits"></a>

### `CaptureLimits`

What `run_capture` allows a command to use.

- `timeout`: the most time the whole run can take, or `None` for no limit.
  It covers starting the child, its input, its output and its exit.
- `idle_timeout`: the most time that can pass with no output on either
  stream, or `None` for no limit.
- `stop_grace`: when a limit is passed, how long the child has to exit
  after `terminate` before `kill`. Zero or less means `kill` follows at
  once.
- `max_output_bytes`: the most bytes to accept from stdout and stderr
  together, from 0 through 2147483647. Exactly this many is allowed.

A timeout must be more than zero. Settings outside these ranges give
`StartFailed(InvalidArgument(...))`, and nothing is started.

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

A program to run and how to run it. `command` makes one with the usual
settings.

- `program`: the program. A name without a slash is looked up as the host
  does, usually in `PATH`. Give an absolute path if it matters which one
  runs.
- `args`: the arguments, not including the name of the program. The child
  gets each one exactly as it is. No shell splits or expands them.
- `cwd`: the working directory.
- `env`: the environment variables.

An empty `program`, or a NUL in it or in an argument, makes the command
invalid. Starting an invalid command gives `InvalidArgument`.

```bosatsu
type Command
```

#### Constructors <!-- type-command -->

- `Command(program: String, args: List[String], cwd: WorkingDirectory, env: Environment)`

<a id="type-commandscopeerror"></a>

### `CommandScopeError`

A failure of `with_command` itself, not of the program that uses the
child.

- `LaunchFailed(error)`: the child could not be started.
- `CleanupFailed(error)`: stopping the child, waiting for it or closing
  its pipes failed. The command did run, so do not start it again because
  of this error.

```bosatsu
type CommandScopeError
```

#### Constructors <!-- type-commandscopeerror -->

- `CleanupFailed(error: Bosatsu/IO/Error::IOError)`
- `LaunchFailed(error: Bosatsu/IO/Error::IOError)`

<a id="type-completed"></a>

### `Completed`

A command that ran to its end within its limits.

- `exit_code`: the exit status of the child, as `wait` returns it. It need
  not be 0.
- `stdout`, `stderr`: everything that the child wrote to each stream.

```bosatsu
type Completed
```

#### Constructors <!-- type-completed -->

- `Completed(exit_code: Int, stdout: Bosatsu/Bytes::Bytes, stderr: Bosatsu/Bytes::Bytes)`

<a id="type-environment"></a>

### `Environment`

The environment variables a child starts with.

- `InheritEnv`: the same ones as this program.
- `EditEnv(changes)`: those with some changes. For each name,
  `Some(value)` sets the variable and `None` removes it.
- `ReplaceEnv(values)`: only these. The host can add variables that it
  requires.

A name that is empty or contains `=`, or a NUL in a name or a value, makes
the command invalid.

```bosatsu
type Environment
```

#### Constructors <!-- type-environment -->

- `EditEnv(changes: Dict[String, Option[String]])`
- `InheritEnv`
- `ReplaceEnv(values: Dict[String, String])`

<a id="type-failurereason"></a>

### `FailureReason`

Why `run_capture` gave up on a command that had started.

- `DeadlineExpired`: `timeout` passed.
- `IdleExpired`: `idle_timeout` passed with no output.
- `OutputLimitExceeded`: the child wrote more than `max_output_bytes`.
- `CommunicationFailed(error)`: reading, writing or waiting failed.

```bosatsu
type FailureReason
```

#### Constructors <!-- type-failurereason -->

- `CommunicationFailed(error: Bosatsu/IO/Error::IOError)`
- `DeadlineExpired`
- `IdleExpired`
- `OutputLimitExceeded`

<a id="type-partial"></a>

### `Partial`

What is known about a command that did not complete.

- `exit_code`: the exit status of the child, or `None` if none was
  observed.
- `stdout`, `stderr`: the output received before the failure. Together
  they are never longer than `max_output_bytes`.

```bosatsu
type Partial
```

#### Constructors <!-- type-partial -->

- `Partial(exit_code: Option[Int], stdout: Bosatsu/Bytes::Bytes, stderr: Bosatsu/Bytes::Bytes)`

<a id="type-process"></a>

### `Process`

A child process started by `spawn`, `spawn_command`, `with_process` or
`with_command`. The functions here act only on that direct child, never on
processes that it started. Whoever owns the child must `wait` for it.

```bosatsu
type Process
```

<a id="type-runerror"></a>

### `RunError`

Why `run_capture` failed.

- `StartFailed(error)`: the command or the limits were invalid, or the
  child could not be started. A missing program or directory gives
  `NotFound` where the host can tell.
- `RunFailed(reason, captured)`: the child started and then failed for
  `reason`. `captured` is what it had written. It may already have had
  effects, so running it again may not be safe.

```bosatsu
type RunError
```

#### Constructors <!-- type-runerror -->

- `RunFailed(reason: FailureReason, captured: Partial)`
- `StartFailed(error: Bosatsu/IO/Error::IOError)`

<a id="type-spawnresult"></a>

### `SpawnResult`

A child that was started.

- `proc`: the child itself, for `wait`, `terminate` and the others.
- `stdin`: a handle to write the input of the child. Close it to send the
  end of the input.
- `stdout`, `stderr`: handles to read the output of the child.

Each of the three handles is `Some` exactly when `StdioConfig` had `Pipe`
for that stream.

```bosatsu
type SpawnResult
```

#### Constructors <!-- type-spawnresult -->

- SpawnResult(
      proc: Process,
      stdin: Option[Bosatsu/IO/Handle::Handle],
      stdout: Option[Bosatsu/IO/Handle::Handle],
      stderr: Option[Bosatsu/IO/Handle::Handle]
  )

<a id="type-stdio"></a>

### `Stdio`

Where one standard stream of a child goes.

- `Inherit`: the same place as this program's own stream.
- `Pipe`: a new pipe. This program gets the other end as a handle in
  `SpawnResult`, and has to read or write it so that the child does not
  block.
- `Null`: nowhere. Output is thrown away and input is empty.
- `UseHandle(handle)`: an open handle, such as a file. The child borrows
  it, and the caller still has to close it.

```bosatsu
type Stdio
```

#### Constructors <!-- type-stdio -->

- `Inherit`
- `Null`
- `Pipe`
- `UseHandle(handle: Bosatsu/IO/Handle::Handle)`

<a id="type-stdioconfig"></a>

### `StdioConfig`

Where the three standard streams of a child go: `stdin`, `stdout` and
`stderr`.

```bosatsu
type StdioConfig
```

#### Constructors <!-- type-stdioconfig -->

- `StdioConfig(stdin: Stdio, stdout: Stdio, stderr: Stdio)`

<a id="type-stopresult"></a>

### `StopResult`

What `terminate` or `kill` did.

- `StopSent`: it asked the child to stop. The child may still be running,
  so `wait` for it.
- `AlreadyExited`: the child had already ended, so nothing was sent.

```bosatsu
type StopResult
```

#### Constructors <!-- type-stopresult -->

- `AlreadyExited`
- `StopSent`

<a id="type-workingdirectory"></a>

### `WorkingDirectory`

The working directory a child starts in.

- `InheritCwd`: the same one as this program.
- `InDirectory(path)`: the directory `path`.

If `string_to_Path` fails on the name of the directory, report that. A
failed parse must never select the caller's working directory.

```bosatsu
type WorkingDirectory
```

#### Constructors <!-- type-workingdirectory -->

- `InDirectory(path: Bosatsu/IO/Path::Path)`
- `InheritCwd`

## Values

<a id="value-command"></a>

### `command` <!-- value-command -->

Returns a `Command` that runs `program` with the arguments `args` in the
working directory and environment of this program. Nothing is started.

references: [`Command`](#type-command), [`List`](../Predef.html#type-list), [`String`](../Predef.html#type-string)

```bosatsu
def command(program: String, args: List[String]) -> Command
```

<a id="value-kill"></a>

### `kill`

Forces the child `p` to end, such as with `SIGKILL` on POSIX. The result
says whether a request was sent. It does not wait, so `wait` for the child
afterward.

There is no portable way to force exit on a host without signaling.
Closing the child's input pipe can ask a cooperative child to exit if its
protocol recognizes EOF.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def kill(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-poll"></a>

### `poll`

Succeeds at once with `Some` of the exit status of `p` if it has ended, as
`wait` gives it, or `None` if it is still running. It is `wait_timeout`
with a duration of zero.

Where polling is unsupported, `wait` suffices if blocking is acceptable
and a child was started.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def poll(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-run-capture"></a>

### `run_capture`

Runs a command to its end and collects its output. It is the simplest way
to run a program that needs no conversation.

- `cmd`: the command to run.
- `input`: `Some` of the bytes to send to its standard input, or `None` to
  send none. The input ends after them.
- `limits`: how long it can take and how much it can write.

Succeeds with `Completed` if the child exits within the limits and all its
output was read, whatever its exit code is. Check `exit_code` yourself.
Fails with a `RunError` otherwise. By then the child has been stopped,
though processes that it started can still be running.

Scala.js reports `StartFailed(Unsupported(...))`. Accept precomputed
`Bytes` for portable processing. No stream helper can run a command there.

references: [`Bosatsu/Bytes::Bytes`](../Bytes.html#type-bytes), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`CaptureLimits`](#type-capturelimits), [`Command`](#type-command), [`Completed`](#type-completed), [`Option`](../Predef.html#type-option), [`RunError`](#type-runerror)

```bosatsu
def run_capture(cmd: Command, input: Option[Bosatsu/Bytes::Bytes], limits: CaptureLimits) -> Bosatsu/Prog::Prog[RunError, Completed]
```

<a id="value-spawn"></a>

### `spawn`

Starts a child with this program's working directory and environment. It
succeeds as soon as the child is running or fails if it cannot be started.

- `program`: the program, as in `Command`.
- `args`: its arguments, not including its name.
- `stdio`: where its three standard streams go.

The caller owns the child and each `Pipe` handle in the result. Prefer
`with_process`, which stops, reaps and closes on every exit, including
cancellation. A child that has not been waited for when the run ends is
killed and reaped then, and pipes left open are closed.

If borrowing a handle is unsupported, choose `Pipe` and transfer data
explicitly, or `Inherit` for the parent's streams. The Scala.js evaluator
cannot spawn children. For portable code, accept the result as input.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def spawn(program: String, args: List[String], stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-spawn-command"></a>

### `spawn_command`

Starts a child and succeeds as soon as it is running or fails if it cannot
be started.

- `cmd`: the program, its arguments, working directory and environment.
- `stdio`: where its three standard streams go.

The caller owns the child and each `Pipe` handle in the result, as for
`spawn`. Prefer `with_command`, which cleans up. An invalid `cmd` gives
`InvalidArgument`.

Choose `Pipe` instead of an unsupported `UseHandle` and arrange to service
the pipe. With inherited settings `spawn` is sufficient. Neither launches
children on Scala.js.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def spawn_command(cmd: Command, stdio: StdioConfig) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, SpawnResult]
```

<a id="value-terminate"></a>

### `terminate`

Asks the child `p` to end in the way a normal program can handle, such as
`SIGTERM` on POSIX. The result says whether a request was sent. A child
can ignore it, so follow with `wait_timeout` and then `kill` if it must
end.

If signaling is unsupported and the protocol treats EOF as a stop request,
close the child's input pipe. Waiting for a cooperative exit can block
indefinitely.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Process`](#type-process), [`StopResult`](#type-stopresult)

```bosatsu
def terminate(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, StopResult]
```

<a id="value-wait"></a>

### `wait`

Waits for the child `p` to exit and succeeds with its exit status. A child
that was killed by a signal gives 128 plus the number of the signal.
Waiting again gives the same status.

If the child has a pipe for output, read it before you wait or at the same
time. A child that fills a pipe nobody reads never exits.

On C this suspends the calling Prog while the event loop continues.
Scala.js has no child process support or substitute.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Process`](#type-process)

```bosatsu
def wait(p: Process) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Int]
```

<a id="value-wait-timeout"></a>

### `wait_timeout`

Waits for the child `p` to exit, but no longer than `d`. Succeeds with
`Some` of its exit status, as `wait` gives it, or `None` if it is still
running. The child is not stopped. A zero or negative `d` does not wait,
as with `poll`.

If a bounded wait is unsupported, use `wait` only if an unbounded wait is
acceptable.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int), [`Option`](../Predef.html#type-option), [`Process`](#type-process)

```bosatsu
def wait_timeout(p: Process, d: Bosatsu/IO/Time::Duration) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Int]]
```

<a id="value-with-command"></a>

### `with_command`

Starts a child, lends it to a program and cleans up on every exit,
including a failure or cancellation of that program.

- `cmd`: the command to run.
- `stdio`: where its three standard streams go.
- `grace`: how long the child has to exit after `terminate` before `kill`.
- `on_scope_error`: turns a failure to start or clean up into the caller's
  error type.
- `combine_errors`: makes one error of two when both `use` and the cleanup
  fail.
- `use`: takes the started child and returns the program that needs it.
  Its value is the result.

The cleanup stops the direct child if it is still running, reaps it and
closes all returned pipes. A child that is still running gets `terminate`,
then `grace` to exit, then `kill`. To let it finish, `wait` for it inside
`use`. Handles borrowed through `UseHandle` remain caller-owned.

If `use` fails with `first` and cleanup with `second`, the error is
`combine_errors(first, on_scope_error(CleanupFailed(second)))`. Several
cleanup failures arrive as one `MultipleErrors`, in the order they
happened.

`on_scope_error` is a pure function, where core_alpha 9 took a handler
that returned a `Prog`. Keep it pure. The two failures are raised inside
the bracket's protected acquire and release, whose results are a
`SpawnResult` and `Unit`, so a value from a handler has nowhere to go
there. Raised there, a cleanup failure is the scope's error even when
`use` was canceled. A handler with effects could only run after the
bracket:

- Unprotected, a request that arrives before the handler raises ends the
  program as `Canceled` and the cleanup failure is never reported.
- Protected, the caller's handler cannot be canceled, and its value is
  still dropped whenever `use` failed or was canceled.

To run effects on a failure or turn it into a value, use `recover` around
the scope.

If borrowing is unsupported, choose `Pipe` up front and service it
explicitly. Scala.js callers must supply input without spawning.

references: [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Command`](#type-command), [`CommandScopeError`](#type-commandscopeerror), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig)

```bosatsu
def with_command[a, b](
    cmd: Command,
    stdio: StdioConfig,
    grace: Bosatsu/IO/Time::Duration,
    on_scope_error: CommandScopeError -> a,
    combine_errors: (a, a) -> a,
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```

<a id="value-with-process"></a>

### `with_process`

Starts a child with this program's working directory and environment,
lends it to a program and cleans up, as `with_command` does.

- `cmd`: the program, as in `Command`.
- `args`: its arguments, not including its name.
- `stdio`: where its three standard streams go.
- `grace`: how long the child has to exit after `terminate` before `kill`.
- `on_scope_error`: turns a failure to start or clean up into the caller's
  error type. It does not say which of the two failed. Use `with_command`
  to tell them apart.
- `combine_errors`: makes one error of two when both `use` and the cleanup
  fail.
- `use`: takes the started child and returns the program that needs it.
  Its value is the result.

Use `Pipe` for explicit transfers when `UseHandle` is unsupported.
Scala.js cannot launch a child. Supply the data directly there.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Time::Duration`](Time.html#type-duration), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`SpawnResult`](#type-spawnresult), [`StdioConfig`](#type-stdioconfig), [`String`](../Predef.html#type-string)

```bosatsu
def with_process[a, b](
    cmd: String,
    args: List[String],
    stdio: StdioConfig,
    grace: Bosatsu/IO/Time::Duration,
    on_scope_error: Bosatsu/IO/Error::IOError -> a,
    combine_errors: (a, a) -> a,
    use: SpawnResult -> Bosatsu/Prog::Prog[a, b]
) -> Bosatsu/Prog::Prog[a, b]
```
