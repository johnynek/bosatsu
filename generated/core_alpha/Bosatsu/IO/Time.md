---
github.base_url=
---

# `Bosatsu/IO/Time`

source code:
- [`test_workspace/Bosatsu/IO/Time.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Time.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Duration`](#type-duration), [`Instant`](#type-instant)
- Values: [`duration_from_nanos`](#value-duration-from-nanos),
[`duration_to_nanos`](#value-duration-to-nanos), [`now_mono`](#value-now-mono),
[`now_wall`](#value-now-wall), [`sleep`](#value-sleep)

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

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Duration`](#type-duration), [`Unit`](../Predef.html#type-unit)

```bosatsu
def sleep(d: Duration) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, ()]
```