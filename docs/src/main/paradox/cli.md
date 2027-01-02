# Command-line reference

Run `./bosatsu` from your project root. Most commands read the
[project configuration](project_configuration.html). If your build system
already knows the input files, use [`tool` commands](#explicit-file-inputs).

This reference follows `main`. The [quickstart](getting_started.html)
pins 0.0.71. To see exactly what your copy supports, ask for help at
any level.

```sh
./bosatsu version
./bosatsu --help
./bosatsu deps add --help
```

## Check, test and inspect

Try these commands in the [delivery library](library.html).

```sh
./bosatsu check
./bosatsu test --filter 'MyLib/Delivery'
./bosatsu eval --main MyLib/Delivery::quote
./bosatsu json write --main MyLib/Delivery::quote
```

The test checks the shipping fee. `eval` prints `5: Bosatsu/Predef::Int`
for a reader and `json write` prints `5` for another program.

- `check` type-checks the library. Use `--warn` to see postponable lint
  errors as warnings or `--lax` to suppress them. Run a strict check in CI.
- `test` builds and runs native tests. Both `check` and `test` accept
  repeatable `--filter` package regular expressions. To run one exported
  test, use `test --value Pkg::name` instead of a filter.
  [Test discovery](language_testing.html#test-discovery) also finds
  private tests. Even with `--warn` or `--lax`, tests reject `todo`.
- `eval` prints a value and its type. `--main Pkg` selects the final
  top-level value. In the example, that's the test. `--main Pkg::name`
  selects a [specific value](debugging_with_eval.html#finding-values-to-inspect)
  such as the exported `quote`. Add `--run` to [execute a
  `Bosatsu/Prog::Main`](debugging_with_eval.html#opaque-prog-values) and
  return its exit code.
- `show` prints the compiler's representation of a package, type or value.
  Filter with `--package`, `--type` or `--value` and add `--json` for
  tools. On **main**, [`show --summary`](debugging_with_show.html#discover-stable-values-with-summary)
  lists exports, test and main without printing their implementations.

## Set up a project

- `version` prints the compiler version. `--git` prints the commit used
  to build it. To install a missing compiler, use the
  [launcher flag `--fetch`](platforms.html#install-only-what-you-need).
- `init` registers a library and writes its configuration. Supply
  `--name`, `--src_root`, `--repo_uri` and `--version` as in
  [Create a library](getting_started.html#create-a-library).
- `list` shows the mapping from library names to source roots in this
  repository. If you have several libraries, select one with `--name`,
  for example `./bosatsu check --name mylib`.
- `deps` manages the selected library's
  [direct dependencies](dependencies.html#pin-and-fetch-the-library).
  `deps add` takes `--dep`, `--version`, `--hash` and `--uri`. It defaults
  to `--private` and fetches the library unless you pass `--no-fetch`.
  Use `--public` for a dependency exposed by your API. Run `deps add`
  again to update a pin, `deps list --json` to inspect pins or
  `deps remove --dep NAME` to remove one.
- `fetch` downloads dependencies, including transitive ones, to the
  [local store](project_configuration.html#local-files-and-overrides).
  Run it after cloning a project or pulling changes to its dependencies.

## Generate files and publish

- `json` converts Bosatsu values to [JSON](generating_json.html#write-json)
  or [YAML](generating_json.html#write-yaml). Use `json write` for a
  value, `json apply` to call a function with a JSON array of arguments
  or `json traverse` for an array of argument arrays. Supply JSON
  inline with `--json_string` or from a file with `--json_input`.
  `--yaml` changes only the output. Use `--output` to write a file.
  For binary messages, see [Protobuf](generating_protobuf.html#encode-a-message).
- `doc` generates Markdown API pages in `--outdir`. Include only public
  packages with `--exclude_private_packages`. Add `--include_predef`
  for the built-ins.
- `build` takes a **package** with `--main_pack` or uses `default_main`.
  For the [command-line program](platforms.html#run-the-same-program-two-ways),
  `build --main_pack App/Main --outdir dist` writes `dist/output.c`.
  Add `--exe_out app` to compile `dist/app`. An explicit `--output app.c`
  writes C to `app.c` relative to the working directory, even with `--outdir`.
- `bundle` writes a [Matchless bundle](#write-a-matchless-bundle) containing
  the library's tests, selected mains and the code they need.
- `c-runtime` provides `c-runtime install` to install the C runtime
  matching the compiler. Both `test` and `build --exe_out` accept
  `--cc_conf` to select a different `cc_conf.json`.
- `publish` validates **all libraries** in the repository and writes
  `.bosatsu_lib` files locally. Start with `--dry-run` to leave release
  metadata unchanged. [Publish on GitHub](publishing.html) covers
  `--git_sha`, `--uri-base` and uploading the files.
- `assemble` builds one `.bosatsu_lib` from project configuration and
  compiled `--packages` files. Use `--dep` for dependency libraries
  and `--output` for the result.

For example, preview the delivery library's public documentation and
release artifact after committing the source.

```sh
./bosatsu doc --exclude_private_packages --outdir dist/api
./bosatsu publish --dry-run --outdir dist/check
```

## Write a Matchless bundle

A Matchless bundle contains the code needed by its recorded mains and tests.
You can run it with the interpreter or embed it in another host.
Choose the writer that matches your inputs.

| Command | Inputs |
| --- | --- |
| `bundle` | A library and its configuration |
| `tool bundle build` | Explicit sources, optional compiled includes and dependencies |
| `tool bundle emit` | A [graph of compiled groups and libraries](build_tools.html#emit-a-matchless-bundle-from-compiled-groups) |

All three writers take `--output FILE` or `-o FILE`. Choose a path separate
from the inputs, including through symlinks. The following commands
select the same value from a library and from source files.

```sh
./bosatsu bundle --main MyLib/Delivery::quote -o delivery.edn
./bosatsu tool bundle build --input_dir src/MyLib --main MyLib/Delivery::quote -o delivery.edn
```

By default the writers discover `Test` and `ProgTest` values. The library
command searches the root library. `tool bundle build` searches the source
inputs, as `tool test` does. Packages supplied by `--include` and library
dependencies can provide code without adding tests. `tool bundle emit`
searches the compiled groups named by `--root-bundle`. Use `--no-tests`
to omit all tests.

Repeat `--main` to select several values. With `bundle` and `tool bundle build`,
a package selects its final value, as in `eval`. Use `Pkg::name` to select an
export, a selected test or the final value. `tool bundle emit` requires
`Pkg::name` for each named main and accepts only exports from library roots.
Only the library command uses `default_main`, and only when no mains or
main types are specified.

All bundle commands use the same encoding rules for the bundle file.
A `.json` suffix selects the JSON projection used by `show`. A `.edn`
suffix or any other name selects EDN. Pass `--edn` or `--json` to
override the filename when reading or writing.

Use `--main-type` and `--test-type` to select values by type. Each option
takes a closed type with fully qualified names. A value qualifies if its
type is a subtype of the entry type. For example, a runner that accepts
any `Work` can take a `Work[String, Int]`.

```sh
./bosatsu bundle --main-type 'exists e, a. MyLib/Work::Work[e, a]' \
  --test-type Bosatsu/Predef::Test --test-type MyLib/Work::Check -o work.edn
```

Repeat an option in order of preference. The bundle records the first
matching entry for each selected value. Each list replaces the corresponding
[library setting](project_configuration.html#entry-point-and-documentation).

- With main types, each source package contributes its last matching
  binding, if any. Automatic discovery skips the compiler's embedded
  Predef. Explicit mains must also match. Without main types, a named
  main can have any type. If it fits `Bosatsu/Prog::Main`, the writer
  records that runner so you can execute it directly. This also applies to
  `default_main` and does not discover additional mains.
- A test list replaces both defaults. Include the standard tests you use
  or discovery reports an excluded test. The last matching test other
  than a plain `Test` takes precedence. A plain `Test` after it is an error.
  With only plain tests, the last one wins. Use `--no-tests` to skip discovery.

The file is a single `(bundle …)` form. Its `:tests` and `:mains` name
entry points. Each origin in `:origins` holds the same
[package forms as Matchless show](debugging_with_show.html#show-matchless-ir-instead-of-typedexpr).
Only reachable definitions and externals remain. A host supplies the
externals and runs the tests or evaluates the mains. Writing the file
does neither. See [Matchless execution semantics](https://github.com/johnynek/bosatsu/blob/main/docs/design/matchless-semantics.md)
for the linking rules, evaluation order and conformance tests.

## Run a Matchless bundle

Build the [delivery program](platforms.html#run-the-same-program-two-ways)
once, then let the interpreter read the file.

```sh
./bosatsu bundle --main App/Main -o delivery.edn
./bosatsu tool bundle list --input delivery.edn
./bosatsu tool bundle run --input delivery.edn --main App/Main::main
./bosatsu tool bundle test --input delivery.edn --quiet
./bosatsu tool bundle test --input delivery.edn --value MyLib/Delivery::test
```

`list`, `run` and `test` each read one file from any bundle writer. The
interpreter needs no source files, build graph, library configuration or
cache. Outside a project you can invoke the compiler directly, for example
`java -jar bosatsu.jar tool bundle list --input delivery.edn`.
Only run trusted bundles. Their programs and tests have access to the
interpreter's host functions, including files and processes.

- `tool bundle list` shows each main and test with its value selector, runner type
  (if any) and origin. It works without host implementations and never
  executes code. Use `--output-json` for a machine-readable list.
- `tool bundle run` runs the sole main. With several mains, select one with
  `--main Package::name`. A package alone works when it has one recorded
  main. Use `--` before program arguments, as in
  `tool bundle run --input app.json -- --verbose`. Standard input, output
  and the exit code work as in `eval --run`.
- `tool bundle test` runs all recorded tests. Repeat `--value Package::name` for
  specific tests or `--test_package Package` for packages. The interpreter
  runs each selected test once in bundle order. Use `--quiet` and
  `--color` as in `tool test`. An empty test selection is an error.

Only recorded entries can be selected. The interpreter supports
`Bosatsu/Prog::Main`, `Bosatsu/Predef::Test` and `Bosatsu/Prog::ProgTest`.
Other runner types and mains without a runner need an embedding host.
The interpreter checks external functions and their arities before running.

### Using bundles from Scala

Use `BundleFile.read` for serialized text, or `matchless.Bundle.read` for
an already parsed EDN value. Both return an `Either[String, Bundle]`.

```scala
import dev.bosatsu.Predef
import dev.bosatsu.tool.BundleFile
import dev.bosatsu.tool.BundleFile.FileType

val loaded = BundleFile.read(FileType.Json, text)
val mains = loaded.map(_.mains.map(_.address.selector))
val run = loaded.flatMap(_.runMain(Predef.evalExternals, None, List("10"), ""))
val results = loaded.flatMap(_.runTests(Predef.evalExternals, Nil))
```

`None` selects the sole main and `Nil` selects all tests. A selector is a
package paired with an optional source name. Force the returned `Eval`
values with `.value` to execute. The main receives the supplied stdin string
and returns its result with captured stdout and stderr.

For a custom runner, use `selectMain` or `selectTests`, then look up each
entry's `address` in the map returned by `bundle.link(host)`. Each link
shares lazy globals across entries. Use `bundle.originFor(entry.address.origin, packageName)`
to resolve a package in the runner type. The `bundle.externals` list gives
each required address and arity. Choose the host explicitly. For example,
`Predef.pureExternals` omits the interpreter's I/O functions.

## Explicit file inputs

`tool` groups commands for build systems. With `tool eval` and
`tool test`, pass files with `--input`, a single directory with
`--input_dir` or a whole source tree with `--input_all_subdir`.
These examples work without a registered library or a C compiler.

```sh
./bosatsu tool eval --input_dir src/MyLib --main MyLib/Delivery::quote
./bosatsu tool test --input_dir src/MyLib
```

See [Compiler commands for build tools](build_tools.html) for a complete
compilation sequence. Entries marked **main** are newer than 0.0.71.

### Work with sources

- `tool check` type-checks explicit packages.
- `tool test` runs tests in the evaluator.
- `tool eval` evaluates a selected value.
- `tool show` inspects compiled packages and interfaces.
- `tool deps` emits a package dependency graph.
- `tool doc` generates Markdown API pages.
- `tool json` supports `write`, `apply` and `traverse` on explicit inputs.
- `tool bundle` (**main**) [writes a Matchless bundle](#write-a-matchless-bundle)
  with `build` or `emit`. Use `list`, `run` and `test` to
  [work with a written bundle](#run-a-matchless-bundle).
- `tool transpile` translates sources to [Python](transpile_python.html)
  or C. Put input options before `python` or `c` and output options after it.

### Compile a build graph

- `tool headers` reads package names and imports from source files.
- `tool validate-graph` checks package groups and imported library scopes.
- `tool compile-packages` compiles a group and writes its interface.
- `tool emit-c` emits C from compiled packages.
- `tool bundle emit` (**main**) [writes a Matchless bundle from compiled groups](build_tools.html#emit-a-matchless-bundle-from-compiled-groups).
- `tool render-json` (**main**) renders JSON from compiled packages.
- `tool assemble` builds a library from compiled packages and explicit dependencies.
- `tool extract-iface` extracts an interface-only `.bosatsu_ifacelib`.

### Resolve inputs

- `tool lock` (**main**) selects releases and records their URIs and hashes.
  See [Build with Bazel](bazel.html) for the dependency lock workflow.
- `tool inspect-library` verifies and inspects a pinned library.
- `tool verify-toolchain` checks files against a manifest the launcher
  has already authenticated.
- `tool protoc-plugin` runs the [`protoc` plugin](generating_protobuf.html).
- `tool generate-protobuf` (**main**) generates Bosatsu sources from
  proto3 descriptors.
