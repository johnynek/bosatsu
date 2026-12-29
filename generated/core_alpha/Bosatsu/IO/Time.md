---
github.base_url=
---

# `Bosatsu/IO/Time`

source code:
- [`test_workspace/Bosatsu/IO/Time.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Time.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Duration`](#type-duration), [`Instant`](#type-instant)
- Values: [`duration_to_nanos`](#value-duration-to-nanos),
[`millis_to_Duration`](#value-millis-to-duration), [`nanos_to_Duration`](#value-nanos-to-duration),
[`now_mono`](#value-now-mono), [`now_wall`](#value-now-wall),
[`seconds_to_Duration`](#value-seconds-to-duration), [`sleep`](#value-sleep),
[`timeout`](#value-timeout), [`timeout_or`](#value-timeout-or)

## Types

<a id="type-duration"></a>

### `Duration`

A length of time, to the nanosecond. It can be negative. Make one with
`seconds_to_Duration`, `millis_to_Duration` or `nanos_to_Duration`.

```bosatsu
type Duration
```

<a id="type-instant"></a>

### `Instant`

A point in time, to the nanosecond, on the clock that `now_wall` reads. It
is stored as the number of nanoseconds since the start of 1970 in UTC.
`FileStat` has one for the time a file was changed.

An `Instant` is opaque: there is no function here to read or build one. To
measure how long something takes, use `now_mono`.

```bosatsu
type Instant
```

## Values

<a id="value-duration-to-nanos"></a>

### `duration_to_nanos`

Returns the length of `d` in nanoseconds. It is exact.

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_to_nanos(d: Duration) -> Int
```

<a id="value-millis-to-duration"></a>

### `millis_to_Duration`

Returns a duration of `millis` milliseconds.

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def millis_to_Duration(millis: Int) -> Duration
```

<a id="value-nanos-to-duration"></a>

### `nanos_to_Duration`

Returns a duration of `nanos` nanoseconds.

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def nanos_to_Duration(nanos: Int) -> Duration
```

<a id="value-now-mono"></a>

### `now_mono`

Succeeds with a reading of a clock that never goes back. It counts from an
arbitrary moment, so only the difference between two readings in one run
means anything. Subtract their `duration_to_nanos` to measure elapsed
time.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration)

```bosatsu
now_mono: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Duration]
```

<a id="value-now-wall"></a>

### `now_wall`

Succeeds with the current date and time by the host's clock. That clock
can be set, so a later reading can be earlier than this one.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Instant`](#type-instant)

```bosatsu
now_wall: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Instant]
```

<a id="value-seconds-to-duration"></a>

### `seconds_to_Duration`

Returns a duration of `seconds` seconds.

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def seconds_to_Duration(seconds: Int) -> Duration
```

<a id="value-sleep"></a>

### `sleep`

Returns a program that waits for at least `d` and succeeds with `()`.
Other fibers run meanwhile. A zero or negative `d` returns at once.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sleep(d: Duration) -> forall e: *. Bosatsu/Prog::Prog[e, ()]
```

<a id="value-timeout"></a>

### `timeout`

Runs `prog` and cancels it if it takes too long.

- `prog`: the program to run.
- `limit`: how long to wait before requesting cancellation, counted from
  when this program runs. Zero or less makes the timer ready immediately.
  `prog` still runs then, and may finish before cancellation reaches it.

Succeeds with `None` if `prog` was canceled, or `Some(value)` if it
finished, even while stopping. Errors, including release failures, are
raised.

The limit bounds the cancellation request. The caller still waits for a
safe point and all releases. Pure code is never interrupted, and
uncancelable regions, bracket acquisition and release can delay return. C
can withdraw parked IO. On JVM, Node and Python a blocking host call holds
up the timer too. Use `sleep`, joins, `cede` or `compute` to give other
fibers a turn.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Option`](../Predef.html#type-option)

```bosatsu
def timeout[a,
    b](prog: Bosatsu/Prog::Prog[a, b], limit: Duration) -> Bosatsu/Prog::Prog[a, Option[b]]
```

<a id="value-timeout-or"></a>

### `timeout_or`

Runs `prog` as `timeout` does, and runs another program if it was
canceled.

- `prog`: the program to run.
- `limit`: how long to wait before requesting cancellation of `prog`.
- `on_timeout`: the program to run if the limit cancels `prog`. Use
  `raise_error` here to make a timeout an error.

Succeeds with the value of `prog` or of `on_timeout`. The effects of
`on_timeout` start only after `prog` has released. It has no time limit of
its own and can be canceled by the caller.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration)

```bosatsu
def timeout_or[a,
    b
](prog: Bosatsu/Prog::Prog[a, b], limit: Duration, on_timeout: Bosatsu/Prog::Prog[a, b]) -> Bosatsu/Prog::Prog[a, b]
```
