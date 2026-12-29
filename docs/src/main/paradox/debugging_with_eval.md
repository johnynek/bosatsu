# Debugging with `eval`

Use `eval` to inspect a value and its type. For machine-readable output,
see [Generating JSON](generating_json.html).

## Quick start

In the [quickstart project](getting_started.html), run these commands
from the project root.

```bash
./bosatsu eval --main MyLib/Delivery::quote
./bosatsu eval --main MyLib/Delivery
```

The first command selects the exported value `quote`. The second selects
the package's final top-level value, `test`. Each command prints the
selected value and its type.

```text
5: Bosatsu/Predef::Int
Assertion { value: True, message: 'shipping costs 5' }: Bosatsu/Predef::Test
```

## Finding values to inspect

On the development compiler, `eval` and `tool eval` accept three kinds of
**stable values**. Their availability is independent of optimization.

- **Exports** include functions and external values. An external also
  needs an implementation in the evaluator.
- **Test** is the last `ProgTest` or, when there is none, the last `Test`.
  A plain `Test` after the last `ProgTest` is a test discovery error.
- **Main** is the final top-level value in source order. It can have any
  name or type. An earlier binding named `main` gets no special treatment.

`--main Pkg` selects the main value. `--main Pkg::name` selects any stable
value by name, including a private test or main. In the quickstart,
`MyLib/Delivery::test` and `MyLib/Delivery` select the same assertion.
If you append `preview = fee(Pickup)`, the package now selects `preview`
and you can still inspect `test` by name. Remove `preview` when done.

Use [`show --summary --package Pkg`](debugging_with_show.html) to list
the choices. Full `show --value Pkg::name` can also inspect private
helpers that survive compilation. Use `--no-opt` with source inputs to
inspect a helper before optimization.

## Command reference

```bash
./bosatsu eval [--repo_root <path>] [--name <lib_name>] [--cas_dir <path>] --main <valueIdent> [--color <color>] [--run [-- <args>...]]
```

- `--name` selects a library from `bosatsu_libs.json`.
- `--main` selects a package or a value as described above.
- `--color` controls the output format (`none`, `ansi` or `html`).

## Examples from this repo

The examples below use the Bosatsu compiler checkout. Run `sbt cli/assembly`
first to build the compiler used by `./bosatsuj`.

### Running a program

Pass `--run` to execute a value of type `Bosatsu/Prog::Main`. This type
is required only for execution. Use `--` to separate program arguments from
compiler options, especially when an argument starts with `-`.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/FibBench --run -- 5
```

```text
fib(5) = 8
```

### Function values

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::char_to_Int --color none
```

```text
<fn arity=1>: Bosatsu/Predef::Char -> Bosatsu/Predef::Int
```

`eval` shows the number of arguments in the first parameter list and the
function's type. Use `show` to inspect its body.

### Exported externals

The development compiler can look up exported external declarations
directly. For example, this one evaluates to the largest signed 64-bit
integer.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Num/Int64::max_value_Int64
```

```text
9223372036854775807i64: Bosatsu/Num/Int64::Int64
```

The summary includes external declarations even when the evaluator lacks
a host implementation. Values such as IO handles display an opaque form
like `Handle(...)`.

### Opaque `Prog` values

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Prog::unit --color none
```

```text
Prog(...): forall a: *. Bosatsu/Prog::Prog[a, ()]
```

`Prog` is an external effectful representation, so eval prints an opaque form.

### Larger structured values

The final value in this package is named `workflow`. You can select it
directly with the package name.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Example/Json/Github/Workflows/Ci --color none
```

Excerpt:

```text
Workflow {
    jobs: WorkflowJobs {
            typedAstCompatibility: WorkflowJobsTypedAstCompatibility {
                    ...
```

For large values such as the test suite at the end of `Bosatsu/Array`,
pipe the output to a pager.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Array --color none | less
```

## Common gotchas

### Constructors are not valid `--main` values

The name after `::` must refer to a value. Passing a constructor such as
`True` produces an error.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Bool::True --color none
```

```text
Bosatsu/Bool::True is a constructor or type name, not a value. A top-level value is required.
```

### Private and missing values

A retained private helper is still unavailable to `eval`.

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Array::a5 --color none
```

```text
value Bosatsu/Array::a5 is private and is not a stable value for eval.
Export a5 or make it the final top-level value in Bosatsu/Array.
List exports, test and main with 'show --summary --package Bosatsu/Array'.
```

If the name is missing from the compiled package, check the spelling and
the source. Optimization can remove a private helper entirely.
