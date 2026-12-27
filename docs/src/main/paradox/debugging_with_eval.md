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

`eval` accepts only exported values and the package's **main value**.
The main value is the final top-level value in source order. It can be
private and can have any name.

- `--main Pkg` selects the main value.
- `--main Pkg::name` selects an exported value or the main value by name.
  For example, `MyLib/Delivery::test` and `MyLib/Delivery` select the same
  assertion.

To inspect a private intermediate result, add a final binding such as
`preview = fee(Pickup)` and evaluate the package. Remove the binding when
you're done. For a list of public names, look at the package's `export`
declaration. [`show`](debugging_with_show.html) can also display private
helpers that are unavailable to `eval`.

## Command reference

```bash
./bosatsu eval [--repo_root <path>] [--name <lib_name>] [--cas_dir <path>] --main <valueIdent> [--color <color>]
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

`eval` shows the function's arity and type. Use `show` to inspect its body.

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

### Missing values are reported directly

```bash
./bosatsuj eval --name core_alpha --main Bosatsu/Char::missing --color none
```

```text
value Bosatsu/Char::missing not found
```
