# Build projects

@@@ index
* [Compiler commands for build tools](build_tools.md)
@@@

For a new project, the Bosatsu CLI can manage libraries and dependencies.
If your repository already uses Bazel, you can keep its build graph and
declare Bosatsu targets alongside the rest of your code.

## Use the standalone CLI

[Create and test a library](getting_started.html) with the launcher in
your repository. In the quickstart, `.bosatsu_version` selects the compiler
version and `src/mylib_conf.json` sets the library's own version.

Two choices determine what another library can use. The package's
[`export` declaration](language_guide.html#packages) names its public types
and values. The library's `exported_packages` lists which packages to share.
See [Zafu's library configuration](https://github.com/johnynek/zafu/blob/main/src/zafu_conf.json)
for an example with several packages.

## Use Bazel

Follow the [Bazel rules](https://github.com/johnynek/bosatsu/blob/main/rules_bosatsu/README.md)
to select a toolchain and group source files with `bosatsu_packages`.
The [published library instructions](https://github.com/johnynek/bosatsu/blob/main/rules_bosatsu/README.md#using-published-libraries)
cover explicit imports and pinning dependencies with a lockfile.
[Gazelle](https://github.com/johnynek/bosatsu/tree/main/rules_bosatsu_gazelle)
can generate BUILD files for local packages.

The rules on `main` require a compiler newer than the quickstart's
0.0.71 for `bosatsu_test` and `bosatsu_binary`. Check the toolchain
requirements before copying a build.

## Integrate another build system

Use the [compiler commands for build tools](build_tools.html) to read
package headers, compile a group of files and pass its interface to a
downstream group. These commands take explicit inputs so your build
system can decide what to rebuild.
