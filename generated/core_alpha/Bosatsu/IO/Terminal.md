---
github.base_url=
---

# `Bosatsu/IO/Terminal`

source code:
- [`test_workspace/Bosatsu/IO/Terminal.bosatsu`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Terminal.bosatsu)

public dependencies: [`Bosatsu/IO/Error`](Error.html), [`Bosatsu/IO/Handle`](Handle.html), [`Bosatsu/Prog`](../Prog.html)

## Index

- Types: [`ColorChoice`](#type-colorchoice), [`TerminalSize`](#type-terminalsize)
- Values: [`display_width`](#value-display-width), [`is_terminal`](#value-is-terminal),
[`terminal_size`](#value-terminal-size), [`use_color`](#value-use-color)

## Types

<a id="type-colorchoice"></a>

### `ColorChoice`

What the user asked for, usually from a --color flag.

```bosatsu
type ColorChoice
```

#### Constructors

- `Always`
- `Auto`
- `Never`

<a id="type-terminalsize"></a>

### `TerminalSize`

Both fields are at least 1 in a value the runtime returns.

```bosatsu
type TerminalSize
```

#### Constructors

- `TerminalSize(columns: Int, rows: Int)`

## Values

<a id="value-display-width"></a>

### `display_width`

The width to wrap or truncate to when writing to `out`: a positive
integer in COLUMNS if set, else the terminal's width, else `default`.
An exported COLUMNS is a deliberate override, so it comes first, as in
Python's shutil.get_terminal_size. A failure to read either source
counts as that source having no answer.

references: [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Int`](../Predef.html#type-int)

```bosatsu
def display_width(out: Bosatsu/IO/Handle::Handle, default: Int) -> forall e: *. Bosatsu/Prog::Prog[e, Int]
```

<a id="value-is-terminal"></a>

### `is_terminal`

Whether this handle is connected to a terminal. Ask about the handle
you are going to read or write: stdout can be a terminal when stderr is
a file. BadFileDescriptor for a closed handle. Unsupported when the
backend cannot answer for this handle, which on the JVM is most of them.
To decide about color, call use_color, which never fails.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog)

```bosatsu
def is_terminal(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bool]
```

<a id="value-terminal-size"></a>

### `terminal_size`

The size of the terminal behind this handle. None when the handle is
not a terminal or the terminal reports no size, as some do inside CI.
The answer is a snapshot. Ask again before each redraw; the query is
cheap. BadFileDescriptor for a closed handle. Unsupported when the
backend cannot ask about this handle. To choose a width to wrap to,
call display_width, which never fails.

references: [`Bosatsu/IO/Error::IOError`](Error.html#type-ioerror), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`Option`](../Predef.html#type-option), [`TerminalSize`](#type-terminalsize)

```bosatsu
def terminal_size(h: Bosatsu/IO/Handle::Handle) -> Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Option[TerminalSize]]
```

<a id="value-use-color"></a>

### `use_color`

Whether to write color and other escape sequences to `out`.
Always and Never are obeyed. Auto is True only if NO_COLOR is unset or
empty, TERM is not "dumb", and `out` is a terminal. Any failure to find
out is False: when in doubt, write plain text.

references: [`Bool`](../Predef.html#type-bool), [`Bosatsu/IO/Handle::Handle`](Handle.html#type-handle), [`Bosatsu/Prog::Prog`](../Prog.html#type-prog), [`ColorChoice`](#type-colorchoice)

```bosatsu
def use_color(out: Bosatsu/IO/Handle::Handle, choice: ColorChoice) -> forall e: *. Bosatsu/Prog::Prog[e, Bool]
```