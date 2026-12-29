---
github.base_url=
---

# `Bosatsu/IO/System`

source code:
- [`test_workspace/Bosatsu/IO/System.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/System.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/IO/Path`](Path.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`Architecture`](#type-architecture), [`OperatingSystem`](#type-operatingsystem),
[`Platform`](#type-platform)
- Values: [`absolute_path`](#value-absolute-path),
[`available_parallelism`](#value-available-parallelism), [`env_names`](#value-env-names),
[`get_env`](#value-get-env), [`home_dir`](#value-home-dir), [`hostname`](#value-hostname),
[`platform`](#value-platform), [`process_id`](#value-process-id),
[`working_dir`](#value-working-dir)

## Types

<a id="type-architecture"></a>

### `Architecture`

A family of processors.

- `Amd64`: 64-bit x86, also called x86_64 or x64.
- `Arm64`: 64-bit ARM, also called aarch64.
- `OtherArch(name)`: any other one. `name` is the host's own spelling,
  which differs between backends on one machine.

```bosatsu
type Architecture
```

#### Constructors

- `Amd64`
- `Arm64`
- `OtherArch(name: String)`

<a id="type-operatingsystem"></a>

### `OperatingSystem`

A family of operating systems.

- `Linux`, `MacOs`, `Windows`: the systems with a name of their own here.
- `OtherOs(name)`: any other one. `name` is the host's own spelling, which
  differs between backends on one machine.

Match on the named cases.

```bosatsu
type OperatingSystem
```

#### Constructors <!-- type-operatingsystem -->

- `Linux`
- `MacOs`
- `OtherOs(name: String)`
- `Windows`

<a id="type-platform"></a>

### `Platform`

What a program is running on.

- `os`: the operating system.
- `arch`: the architecture of the processor, as the runtime reports it.

```bosatsu
type Platform
```

#### Constructors <!-- type-platform -->

- `Platform(os: OperatingSystem, arch: Architecture)`

## Values

<a id="value-absolute-path"></a>

### `absolute_path`

Succeeds with an absolute spelling of `path`. A path that is already
absolute is returned unchanged, without reading the working directory. A
relative one is joined to `working_dir`, which can fail.

It does not check that anything exists there. It keeps `..`, because
removing it can change where a symlinked path leads. `canonicalize` in
`Bosatsu/IO/File` resolves links.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def absolute_path(path: Bosatsu/IO/Path::Path) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```

<a id="value-available-parallelism"></a>

### `available_parallelism`

How many CPUs this process may use, always at least 1. It respects CPU
affinity where the host reports it. Use it to size a fan-out of child
processes. `compute` already bounds its own workers.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
available_parallelism: forall e: *. Bosatsu/Prog::Prog[e, Int]
```

<a id="value-env-names"></a>

### `env_names`

Succeeds with the names of all environment variables, in no particular
order.

When enumeration is unsupported (as in the Node evaluator), use
`get_env(name)` for each known key. This cannot discover unknown keys.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`List`](../Predef.html#type-list), [`String`](../Predef.html#type-string)

```bosatsu
env_names: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, List[String]]
```

<a id="value-get-env"></a>

### `get_env`

Reads the environment variable called `name`. Succeeds with `Some` of its
value, which can be empty, or `None` if it is not set. A value that is not
text gives `InvalidUtf8`.

Hosts without an environment can pass configuration as an explicit
argument instead.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`String`](../Predef.html#type-string)

```bosatsu
def get_env(name: String) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[String]]
```

<a id="value-home-dir"></a>

### `home_dir`

The user's home directory. None when the host has none or reports a
path that is not absolute. POSIX: $HOME if set and not empty, otherwise
the account database. Windows: %USERPROFILE%.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option)

```bosatsu
home_dir: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[Bosatsu/IO/Path::Path]]
```

<a id="value-hostname"></a>

### `hostname`

The host's own name for itself. It is a label for logs and lock files,
not an address: it need not resolve. InvalidUtf8 if it is not text.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`String`](../Predef.html#type-string)

```bosatsu
hostname: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, String]
```

<a id="value-platform"></a>

### `platform` <!-- value-platform -->

Succeeds with the platform this program is running on. It is an effect and
not a constant because a package can be evaluated on one machine at build
time and run on another.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Platform`](#type-platform)

```bosatsu
platform: forall a: *. Bosatsu/Prog::Prog[a, Platform]
```

<a id="value-process-id"></a>

### `process_id`

The id of this process. Never build a temporary file name from it. The
name would be predictable; use create_temp_file.

references: [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
process_id: forall e: *. Bosatsu/Prog::Prog[e, Int]
```

<a id="value-working-dir"></a>

### `working_dir`

The absolute path of the working directory. It fails, usually with
NotFound, if the directory was removed. Nothing in Bosatsu changes it,
so two reads in one run agree unless something outside did. To run a
child somewhere else, set `Command`'s cwd. For a base that stays put,
use `open_dir` and the `*_at` functions.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Path::Path`](Path.html#type-path), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
working_dir: Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/IO/Path::Path]
```
