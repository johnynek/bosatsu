# Bosatsu

Bosatsu is a statically typed functional language for configuration, libraries
and command-line tools. It combines Python's indentation with immutable data,
exhaustive pattern matching and compile-time checks for termination.

[Try Bosatsu](https://johnynek.github.io/bosatsu/compiler/) ·
[Why Bosatsu?](https://johnynek.github.io/bosatsu/why_bosatsu.html) ·
[Get started](https://johnynek.github.io/bosatsu/getting_started.html) ·
[Language guide](https://johnynek.github.io/bosatsu/language_guide.html) ·
[Core API](https://johnynek.github.io/bosatsu/generated/core_alpha/index.html) ·
[FAQ](https://johnynek.github.io/bosatsu/faq.html)

## What happens when a requirement changes?

Suppose a shop offers pickup and shipping. Paste this into the
[browser compiler](https://johnynek.github.io/bosatsu/compiler/) and click **evaluate**.

```bosatsu
enum Delivery: Pickup, Shipping

def fee(delivery: Delivery) -> Int:
  match delivery:
    case Pickup: 0
    case Shipping: 5

quote = fee(Shipping)
```

The result is `5`. Now add `Express` to the enum. Even though the example
still asks for ordinary shipping, the compiler points out the missing case
in `fee`. Add `case Express: 10` to finish the change.

Continue with [Bosatsu for Pythonistas](https://johnynek.github.io/bosatsu/pythonistas.html)
or take the [functional programming tour](https://johnynek.github.io/bosatsu/already_functional.html).
Both introductions build the same checkout and run in the browser.

## Build with Bosatsu

- Generate [JSON](https://johnynek.github.io/bosatsu/generating_json.html#write-json),
  [YAML](https://johnynek.github.io/bosatsu/generating_json.html#write-yaml) or
  [protobuf messages](https://johnynek.github.io/bosatsu/generating_protobuf.html#encode-a-message)
  from typed configuration.
- [Build a library](https://johnynek.github.io/bosatsu/library.html),
  [use it in a second project](https://johnynek.github.io/bosatsu/dependencies.html)
  and [publish it on GitHub](https://johnynek.github.io/bosatsu/publishing.html).
- [Build with Bazel](https://johnynek.github.io/bosatsu/bazel.html) to lock
  dependencies, run native tests and compile a command-line program.
- [Write a command-line tool](https://johnynek.github.io/bosatsu/language_testing.html#purity-effects-and-prog)
  by separating pure functions from I/O. See [Zafu's JSON formatter](https://github.com/johnynek/zafu/blob/main/src/Zafu/Tool/JsonFormat.bosatsu).

The [documentation](https://johnynek.github.io/bosatsu/) follows `main`
and covers `core_alpha` 10. The quickstart uses
[Bosatsu 0.0.71](https://github.com/johnynek/bosatsu/releases/tag/v0.0.71)
with `core_alpha` 9.0.2.

## Contributing

[Open an issue](https://github.com/johnynek/bosatsu/issues) to ask a question
or propose a change. See [Contribute](https://johnynek.github.io/bosatsu/contribute.html)
for build, test and release instructions, and the
[Tree-sitter README](syntax/tree-sitter-bosatsu/README.md) for Neovim setup.
