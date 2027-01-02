# Debugging with `eval`

Use `eval` to inspect a value and its type, or `eval --run` to
[run a program](#opaque-prog-values). For machine-readable output, see
[Generating JSON](generating_json.html).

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

## Run code in the playground

Open the [Bosatsu playground](https://johnynek.github.io/bosatsu/compiler/)
and paste this into an empty tab. The playground includes every public
package in [`core_alpha`](generated/core_alpha/index.html), so you can
try the imports without installing anything.

```bosatsu
from Bosatsu/Prog import Main, await, pure
from Bosatsu/IO/Std import println, show_error

main = Main(_ -> show_error((
  _ <- println("Hello, world!").await()
  pure(0)
), 1))
```

Click **Evaluate** to inspect the last value in the active tab. Then
click **Run** to execute that `Main` with `eval --run`. You should see
`Hello, world!` in the output pane. Try changing `pure(0)` to `pure(7)`
and running it again to see how the playground reports a nonzero exit.

The program gets no extra arguments and reads an empty standard input.
When it finishes, the pane shows standard output followed by any standard
error. Operations that need access to the host, such as opening a file
or reading an environment variable, can return `IOError.Unsupported`.
Long-running programs can make the page unresponsive.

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
- `--run` runs the selected `Bosatsu/Prog::Main` and returns its exit code.
  Pass [program arguments](#running-a-program) after `--`.

## Opaque `Prog` values

If `eval` prints `Prog(...)`, you have a **description of a program**.
Bosatsu functions build up instructions as a pure value of type
[`Prog[e, a]`](generated/core_alpha/Bosatsu/Prog.html#type-prog).
When run, the program can fail with an error of type `e` or succeed
with a result of type `a`.

To run those instructions from the command line, give the program a
[`Main`](generated/core_alpha/Bosatsu/Prog.html#type-main) entry point.
You can then interpret it with `eval --run` or compile it and run the
executable.

### Check a configuration file

Suppose you want to catch malformed JSON before deploying the
[shop configuration](generating_json.html#write-json). In the
[quickstart project](getting_started.html), add
[`core_alpha` 9.0.2](dependencies.html#try-a-published-library) for Bosatsu
0.0.71 and save this package as `src/App/CheckJson.bosatsu`.

```bosatsu
package App/CheckJson

from Bosatsu/IO/Error import IOError
from Bosatsu/IO/Std import println, print_errln, read_all_stdin, show_error
from Bosatsu/Json import string_to_Json
from Bosatsu/Prog import Main, Prog, await, pure

export check
exposes Bosatsu/IO/Error, Bosatsu/Prog

check: Prog[IOError, Int] = (
  text <- read_all_stdin.await()
  if string_to_Json(text) matches Some(_):
    _ <- println("Valid JSON").await()
    pure(0)
  else:
    _ <- print_errln("Invalid JSON").await()
    pure(1)
)

main = Main(_ -> show_error(check, 1))
```

First inspect the exported `check`. The evaluator shows its type
without reading standard input or printing a verdict.

```bash
./bosatsu eval --main App/CheckJson::check
```

```text
Prog(...): Bosatsu/Prog::Prog[Bosatsu/IO/Error::IOError, Bosatsu/Predef::Int]
```

Now select the package's final value, `main`, and let the evaluator
interpret the instructions.

```bash
printf '%s\n' '{"name":"shop","replicas":3}' | ./bosatsu eval --main App/CheckJson --run
```

The program prints `Valid JSON` and exits with status `0`. Try removing
the `3`. The program writes `Invalid JSON` to standard error and exits
with status `1`. This checks JSON syntax only.

Why switch from `App/CheckJson::check` to `App/CheckJson`? The former
selects a `Prog`, but `--run` requires a `Main`. The function inside
`Main` receives the command-line arguments (ignored here with `_`) and
returns a program whose result is the exit code.
[`show_error(check, 1)`](generated/core_alpha/Bosatsu/IO/Std.html#value-show-error)
reports any I/O error and turns it into exit status `1`.

With the [C runtime installed](platforms.html#install-only-what-you-need),
you can build the same checker and run it on a file such as `shop.json`.

```bash
./bosatsu build --main_pack App/CheckJson --outdir dist --exe_out check-json
./dist/check-json < shop.json
```

### What happens at run time

Bosatsu functions terminate, including the functions that build a
`Prog`. The program they describe can wait for input or
[loop forever](generated/core_alpha/Bosatsu/Prog.html#value-recursive).
For example, `read_all_stdin` keeps reading until it reaches the end
of the input.

With [`core_alpha` 10](generated/core_alpha/index.html), a running
program can update a mutable [`Var`](language_testing.html#mutable-cells),
[run two tasks concurrently](generated/core_alpha/Bosatsu/Prog/Concurrent.html#value-both),
[read and write files](files_and_directories.html),
[read environment variables](generated/core_alpha/Bosatsu/IO/System.html#value-get-env)
and [start other programs](generated/core_alpha/Bosatsu/IO/Process.html#value-spawn).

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
