# Getting started

Create a small library that calculates a delivery fee, evaluate a value and
run a test. You can also try the code in the
[browser compiler](https://johnynek.github.io/bosatsu/compiler/) without installing anything.

This guide uses [Bosatsu 0.0.71](https://github.com/johnynek/bosatsu/releases/tag/v0.0.71),
which ships with `core_alpha` 9.0.2. The example only needs the built-in
`Bosatsu/Predef` package.

## Set up a repository

On macOS with Apple silicon or Linux on x86-64, install Bash, Git, curl,
tar, a C compiler, Make, CMake and Python 3. These commands use the native
compiler. For the JVM or Node.js, replace `native` with `java` (JDK 17 or
later) or `node` (Node.js). All three options use a C toolchain for tests.

```sh
mkdir my-bosatsu-project
cd my-bosatsu-project
git init
echo '0.0.71' > .bosatsu_version
echo 'native' > .bosatsu_platform
printf '%s\n' .bosatsu_platform .bosatsuc/ >> .gitignore
curl -fLsS -o bosatsu https://github.com/johnynek/bosatsu/releases/download/v0.0.71/bosatsu
chmod +x bosatsu
./bosatsu --fetch
```

The launcher reads the compiler version from `.bosatsu_version` and the
platform from `.bosatsu_platform`. Running `./bosatsu --fetch` by itself
downloads the compiler and installs the matching C runtime under
`.bosatsuc/`. The first build may take a few minutes.

Later, use `./bosatsu fetch` without the dashes to fetch library dependencies.
See [Platforms and outputs](platforms.html#install-only-what-you-need)
if you only need the compiler or want to run tests in the evaluator.

## Create a library

Use the example repository URL for local work or substitute your own.
The library version is independent of the compiler version.

```sh
mkdir -p src/MyLib
./bosatsu init \
  --name mylib \
  --repo_uri https://example.com/my-bosatsu-project.git \
  --src_root src \
  --version 0.1.0
```

`init` finds the repository root through Git. It adds the library name and
source directory to `bosatsu_libs.json` and writes the library configuration
to `src/mylib_conf.json`.

## Write a function and a test

Save this as `src/MyLib/Delivery.bosatsu`.

```bosatsu
package MyLib/Delivery

export (Delivery(), fee, quote)

enum Delivery: Pickup, Shipping

def fee(delivery: Delivery) -> Int:
  match delivery:
    case Pickup: 0
    case Shipping: 5

quote = fee(Shipping)

test = Assertion(quote.eq_Int(5), "shipping costs 5")
```

`Delivery()` exports the type and both constructors. The package also
exports the function `fee` and the value `quote`. The final value, `test`,
checks the shipping fee.

## Check, evaluate and test

Run these commands from the project root.

```sh
./bosatsu check
./bosatsu eval --main MyLib/Delivery::quote
./bosatsu test
```

`check` succeeds quietly. `eval` prints `5: Bosatsu/Predef::Int`, and
`test` reports one passing test.

You can [evaluate](debugging_with_eval.html) an exported value such as
`quote` or the package's final top-level value. Try
`./bosatsu eval --main MyLib/Delivery` to inspect `test` without exporting it.

Try adding `Express` to the enum and run `./bosatsu check` again. The
compiler reports `non-total match, missing: Express`. Add
`case Express: 10` alongside the other cases and rerun the tests.

If another message comes up, look up the wording in
[Common compiler errors](compiler_errors.html).

## Next steps

Commit the launcher, `.bosatsu_version`, `.gitignore`, `bosatsu_libs.json`
and `src/`. On another machine, choose a platform in `.bosatsu_platform`
and run `./bosatsu --fetch` before testing.

- [Turn the delivery example into a library](library.html), then use it
  with the [standalone CLI](dependencies.html) or [Bazel](bazel.html).
- [Set up GitHub Actions and publish a release](publishing.html) or
  [explore the language](learn.html) through short examples.
- Run `./bosatsu --help` to explore project commands and
  `./bosatsu init --help` for initialization options such as `--repo_root`.
- With a development build, use [`show --summary`](debugging_with_show.html)
  to list the exports, selected test and final value in `MyLib/Delivery`.
- For a debug runtime, use `./bosatsu c-runtime install --profile debug`.
  The installer honors `CC`, `CFLAGS`, `CPPFLAGS`, `LDFLAGS` and `LIBS`.
- For build system integration, see [Compiler commands for build tools](build_tools.html).
