# Debugging with `eval`

`eval` is for inspecting values while iterating on Bosatsu code.

It is intended for debugging and exploration (and future REPL-like workflows),
not for machine parsing or stable serialization.

## Quick start

In a [new project](getting_started.html), use the launcher in the project
root. For example, to inspect the delivery fee from the quickstart, run
`./bosatsu eval --main MyLib/Delivery::quote`.

The commands below use the Bosatsu compiler checkout. Run `sbt cli/assembly`
first to build the compiler used by `./bosatsuj`.

1. Typecheck while iterating:

```bash
./bosatsuj check --name core_alpha
```

2. Evaluate a value:

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::delete_char
```

## Command reference

```bash
./bosatsuj eval [--repo_root <path>] [--name <lib_name>] [--cas_dir <path>] --main <valueIdent> [--color <color>]
```

Common flags:

- `--name`: library name from `bosatsu_libs.json`
- `--main`: package or `package::value` to evaluate
- `--color`: output mode (`none`, `ansi`, `html`)

Passing args to `--run`:

- Use `--` to separate bosatsu CLI flags from program args.
- This is required when a program arg starts with `-`.

```bash
./bosatsuj eval --name core_alpha --main MyLib/Foo --run -- --compact
```

## Finding values to inspect

Use `show` to see which definitions remain in the compiled package:

```bash
./bosatsuj show --name core_alpha --package Bosatsu/Array --color none
```

Then pass a package or package value to `--main`.

## Examples from this repo

All examples below were run from this repository root.

### 1) Small scalar-like value (`Char`)

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::delete_char --color none
```

```text
.'': Bosatsu/Predef::Char
```

### 2) Function values

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::char_to_Int --color none
```

```text
<fn arity=1>: Bosatsu/Predef::Char -> Bosatsu/Predef::Int
```

`eval` shows function arity and type, not function body.

### 3) External `Array` values

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Array::a5 --color none
```

```text
[0, 1, 2, 3, 4]: Bosatsu/Array::Array[Bosatsu/Predef::Int]
```

### 4) `Prog` values (opaque)

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Prog::unit --color none
```

```text
Prog(...): forall a: *. Bosatsu/Prog::Prog[a, ()]
```

`Prog` is an external effectful representation, so eval prints an opaque form.

### 5) Larger structured values

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/Ci::workflow --color none
```

Excerpt:

```text
Workflow {
    jobs: WorkflowJobs {
            typedAstCompatibility: WorkflowJobsTypedAstCompatibility {
                    ...
```

You can also evaluate package mains that are large test structures:

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Array --color none
```

## Common gotchas

### Constructors are not valid `--main` values

This fails:

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Bool::True --color none
```

With:

```text
Bosatsu/Bool::True is a constructor or type name, not a value. A top-level value is required.
```

### Missing values are reported directly

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::missing --color none
```

```text
value Bosatsu/Char::missing not found
```

A private value can also disappear when the compiler inlines it into its
callers. In the quickstart project, compare
`./bosatsu show --package MyLib/Delivery` with
`./bosatsu show --package MyLib/Delivery --no-opt` to see which definitions
survive optimization. To evaluate a missing private value while debugging,
temporarily add it to the package's `export` list.

### Output format is for humans

- It is intended for debugging readability.
- It is not a stable parse/serialization format.
- If you need JSON output for tooling, use `json`.

### Large values can be noisy

Use shell tools for workflow:

```bash
./bosatsuj eval ... --color none | less
./bosatsuj eval ... --color none > /tmp/eval.txt
```
