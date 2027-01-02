# Reference

@@@ index
* [Core Alpha API](generated/core_alpha/index.md)
* [Common compiler errors](compiler_errors.md)
* [Command-line reference](cli.md)
* [Project configuration](project_configuration.md)
* [Platforms and outputs](platforms.md)
* [Glossary](glossary.md)
* [Migrating to core_alpha 10](core_alpha_10.md)
@@@

## Find a type or function

[Open the Core API](generated/core_alpha/index.html) to browse all public
packages on `main`. For names available without an import, start with
[Bosatsu/Predef](generated/core_alpha/Bosatsu/Predef.html).

- [Lists](generated/core_alpha/Bosatsu/List.html), [arrays](generated/core_alpha/Bosatsu/Array.html),
  [dictionaries](generated/core_alpha/Bosatsu/Dict.html),
  [sets](generated/core_alpha/Bosatsu/Set.html) and [options](generated/core_alpha/Bosatsu/Option.html)
- [Bytes](generated/core_alpha/Bosatsu/Bytes.html) and
  [fixed-width integers](generated/core_alpha/Bosatsu/Num/Int64.html)
- [Programs](generated/core_alpha/Bosatsu/Prog.html),
  [files](generated/core_alpha/Bosatsu/IO/File.html) and
  [processes](generated/core_alpha/Bosatsu/IO/Process.html)

If you used `Bosatsu/IO/Core` or are updating an existing project,
see [Migrating to core_alpha 10](core_alpha_10.html).

## Understand a compiler message

Find the wording in [Common compiler errors](compiler_errors.html)
to see the failing code, why the compiler rejected it and a tested fix.
The [glossary](glossary.html) explains terms such as *arity*,
*scrutinee* and *tail position* using the delivery example.

## Look up syntax and commands

The [Language Guide](language_guide.html) covers
[patterns](language_patterns.html), [types](language_types.html),
[package visibility](language_packages.html) and
[test discovery](language_testing.html#test-discovery).

Use the [command-line reference](cli.html) to find a command, then add
`--help` to see the options in your installed version.
See [build tool commands](build_tools.html) for explicit file inputs and
the [Bazel rules](https://github.com/johnynek/bosatsu/tree/main/rules_bosatsu)
for the corresponding build targets.

## Configure a project

- [Project configuration](project_configuration.html) explains the
  launcher files, library settings, dependency pins and local caches.
- [Platforms and outputs](platforms.html) shows which commands use
  the evaluator, which require a C compiler and how to run the same
  program both ways.
