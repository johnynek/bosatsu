# Platforms and outputs

You can run the Bosatsu compiler on the JVM, evaluate a value in that
process and build a native executable from the same source. Choosing
`java` in `.bosatsu_platform` only decides how the launcher starts the
compiler. Choose the output with a [command](cli.html).

For a comparison with hand-written C, see the
[JSON parser benchmark](why_bosatsu.html#how-fast-is-the-generated-c-).

## Choose a compiler

The [quickstart](getting_started.html#set-up-a-repository) uses the
`./bosatsu` Bash launcher. Set `.bosatsu_platform` to one of these
values for 0.0.71.

| Value | What runs the compiler | Release file |
| --- | --- | --- |
| `native` | macOS on Apple silicon | `bosatsu-macos` |
| `native` | Linux on x86-64 | `bosatsu-linux` |
| `java` | JVM with JDK 17 or later | `bosatsu.jar` |
| `node` | Node.js | `bosatsu_node.js` |

The [browser compiler](start.html) includes [`core_alpha`](generated/core_alpha/index.html).
You can [run a `Main` with empty standard input](debugging_with_eval.html#run-code-in-the-playground),
run tests, evaluate the final value in the active tab or
[generate JSON and YAML](generating_json.html#quick-start).

## Choose how to run your code

| Command | Execution or output | Needs a C toolchain? |
| --- | --- | --- |
| `check` | Type checking only | No |
| `eval`, `tool eval` | A value and its type in the compiler's evaluator | No |
| `eval --run` | The evaluator runs a [`Main`](language_testing.html#purity-effects-and-prog) program | No |
| `tool test` | The evaluator runs tests from explicit inputs | No |
| `bundle`, `tool bundle build`, `tool bundle emit` | A [Matchless bundle](cli.html#write-a-matchless-bundle) from a library, explicit sources or a compiled graph | No |
| `tool bundle run`, `tool bundle test` | The evaluator runs a main or tests from a [written bundle](cli.html#run-a-matchless-bundle) | No |
| `test` | A native test executable runs locally | Yes |
| `build --outdir dist` | C source in `dist/` | No |
| `build --exe_out app` | A native executable for the build machine | Yes |
| `tool transpile … python` | [Python modules](transpile_python.html) to run with Python | No |

If `eval` succeeds but `test` reports a missing `cc_conf.json`,
install the C runtime even if the compiler runs on the JVM or Node.js.

## Install only what you need

After creating the [launcher files](getting_started.html#set-up-a-repository),
choose a setup command.

- `./bosatsu --fetch version` downloads the selected compiler if missing
  and prints its version. This is enough to check or evaluate code
  that uses only Predef.
- `./bosatsu --fetch` with no command also installs the matching C
  runtime. Use this for `test` or native executables. If the compiler
  is already installed, `./bosatsu c-runtime install` runs the runtime
  step directly.
- `./bosatsu fetch` downloads the libraries declared by your project.
  Run it after the compiler is installed if your code imports dependencies.

## Run the same program two ways

In the [delivery library](library.html), add
[`core_alpha` 9.0.2](dependencies.html#try-a-published-library) with
the `deps add` command for Bosatsu 0.0.71. Create `src/App/Main.bosatsu`
with the following contents.

```bosatsu
package App/Main

from Bosatsu/IO/Std import println, show_error
from Bosatsu/Prog import Main, await, pure
from MyLib/Delivery import quote

def run():
  _ <- println("Shipping costs ${int_to_String(quote)}").await()
  pure(0)

main = Main(_ -> show_error(run(), 1))
```

First run the package's final value in the evaluator. Then build an
executable and run it directly.

```sh
./bosatsu eval --main App/Main --run
./bosatsu build --main_pack App/Main --outdir dist --exe_out app
./dist/app
```

Both runs print `Shipping costs 5` and exit successfully. `println`
describes the output, `pure(0)` gives the success status and `show_error`
handles an I/O failure with exit status `1`. The native build also leaves
`dist/output.c` for inspection. To make `App/Main` the default for
`build`, set [`default_main`](project_configuration.html#entry-point-and-documentation).
