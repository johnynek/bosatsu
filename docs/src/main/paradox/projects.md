# Build projects

@@@ index
* [Build a library](library.md)
* [Use a dependency](dependencies.md)
* [Publish on GitHub](publishing.md)
* [Build with Bazel](bazel.md)
* [Compiler commands for build tools](build_tools.md)
@@@

Build a delivery library and a separate shop that uses it. Both the
standalone CLI and Bazel should produce the same receipt.

```json
{"shipping": 5}
```

## Use the standalone CLI

The CLI manages packages, downloads dependencies and checks releases.
All three guides use [Bosatsu 0.0.71](https://github.com/johnynek/bosatsu/releases/tag/v0.0.71).

1. [Build a library](library.html). Split the quickstart into two packages
   and choose the API that other projects can see.
2. [Use a dependency](dependencies.html). Install the library in a separate
   repository and generate the receipt. You can do this entirely locally.
3. [Publish on GitHub](publishing.html). Organize the repository, run CI
   and distribute a versioned library with its checksum.

For a specific command or setting, see the [command-line reference](cli.html)
and [project configuration](project_configuration.html).

## Use Bazel

If Bazel already manages your build, [build the same shop](bazel.html)
with a dependency lock, a native test and a command-line program. Start
with the [local library](library.html#serve-a-trial-release) or a GitHub
release. You can skip the standalone consumer.

The Bazel tutorial pins a development compiler and matching rules.
The [GitHub Actions job](bazel.html#run-bazel-on-github) checks that
the committed lock still matches the declared dependencies.

## Integrate another build system

Use the [compiler commands for build tools](build_tools.html) to read
package headers, compile a group of files and pass its interface to a
downstream group. These commands take explicit inputs so your build
system can decide what to rebuild.
