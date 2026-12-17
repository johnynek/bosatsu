---
github.base_url=
---

# `Bosatsu/IO/Time`

source code:
- [`test_workspace/Bosatsu/IO/Time.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Time.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Duration`](#type-duration), [`Instant`](#type-instant)
- Values: [`duration_from_millis`](#value-duration-from-millis),
[`duration_from_nanos`](#value-duration-from-nanos),
[`duration_from_seconds`](#value-duration-from-seconds),
[`duration_to_nanos`](#value-duration-to-nanos), [`now_mono`](#value-now-mono),
[`now_wall`](#value-now-wall), [`sleep`](#value-sleep), [`timeout`](#value-timeout),
[`timeout_or`](#value-timeout-or)

## Types

<a id="type-duration"></a>

### `Duration`

```bosatsu
type Duration
```

<a id="type-instant"></a>

### `Instant`

Opaque outside this package because constructors are not exported.

```bosatsu
type Instant
```

## Values

<a id="value-duration-from-millis"></a>

### `duration_from_millis`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_from_millis(millis: Int) -> Duration
```

<a id="value-duration-from-nanos"></a>

### `duration_from_nanos`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_from_nanos(nanos: Int) -> Duration
```

<a id="value-duration-from-seconds"></a>

### `duration_from_seconds`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_from_seconds(seconds: Int) -> Duration
```

<a id="value-duration-to-nanos"></a>

### `duration_to_nanos`

references: [`Duration`](#type-duration), [`Int`](../Predef.html#type-int)

```bosatsu
def duration_to_nanos(d: Duration) -> Int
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

<a id="value-sleep"></a>

### `sleep`

Park this fiber for at least d. A zero or negative d returns at once.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sleep(d: Duration) -> forall e: *. Bosatsu/Prog::Prog[e, ()]
```

<a id="value-timeout"></a>

### `timeout`

Start a timer when this program runs. After limit, request cancellation
of prog. A zero or negative limit makes the timer ready immediately.
The program still runs and may finish before cancellation reaches it.
Return None if prog was canceled, or Some(value) if it finished, even
while stopping. Errors, including release failures, are raised.
The limit bounds the cancellation request. The caller still waits for
a safe point and all releases. Pure code is never interrupted, and
uncancelable regions, bracket acquisition and release can delay return.
C can withdraw parked IO. On JVM, Node and Python a blocking host call
holds up the timer too. Use sleep, joins, cede or compute to give other
fibers a turn.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Option`](../Predef.html#type-option)

```bosatsu
def timeout[a,
    b](prog: Bosatsu/Prog::Prog[a, b], limit: Duration) -> Bosatsu/Prog::Prog[a, Option[b]]
```

<a id="value-timeout-or"></a>

### `timeout_or`

As timeout, but run on_timeout if the limit cancels prog. Its effects
start only after prog has released. The fallback has no time limit of
its own and can be canceled by the caller.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration)

```bosatsu
def timeout_or[a,
    b
](prog: Bosatsu/Prog::Prog[a, b], limit: Duration, on_timeout: Bosatsu/Prog::Prog[a, b]) -> Bosatsu/Prog::Prog[a, b]
```