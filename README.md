# Bosatsu

Bosatsu is a **total, statically typed functional language** that compiles to C.
Use it for configuration, libraries and command-line tools.

**If a pure function says it returns an `Int`, you get an `Int`.**
Bosatsu checks that the function terminates and returns the promised
type for every input of its declared type. There are no casts. Even a
helper ten calls deep can't panic, throw an exception or loop forever.
Purity and totality let the optimizer [reorder independent calculations](https://johnynek.github.io/bosatsu/why_bosatsu.html#substitution-and-evaluation-order)
without changing the result.

[Resource exhaustion](https://johnynek.github.io/bosatsu/faq.html#can-well-typed-code-crash-)
is the remaining way pure code can crash. You can run out of memory (OOM),
including stack space. Ordinary errors are values you handle or pass on.

Bosatsu is designed for [safe composition](https://johnynek.github.io/bosatsu/why_bosatsu.html#safe-composition)
from individual functions to whole libraries.
The compiler checks that private dependencies stay out of your public
API. Two libraries can privately use incompatible versions of a third.
The package manager checks that patch and minor releases preserve the
API you compile against.

You can ship a [native executable](https://johnynek.github.io/bosatsu/platforms.html#run-the-same-program-two-ways).
In the project's [JSON parser benchmark](https://johnynek.github.io/bosatsu/why_bosatsu.html#how-fast-is-the-generated-c-),
the generated code took roughly **2–3× as long as hand-tuned C** to parse
three files from this repository.

[Try Bosatsu](https://johnynek.github.io/bosatsu/compiler/) ·
[Why Bosatsu?](https://johnynek.github.io/bosatsu/why_bosatsu.html) ·
[Get started](https://johnynek.github.io/bosatsu/getting_started.html) ·
[Language guide](https://johnynek.github.io/bosatsu/language_guide.html) ·
[Core API](https://johnynek.github.io/bosatsu/generated/core_alpha/index.html) ·
[FAQ](https://johnynek.github.io/bosatsu/faq.html)

<a id="what-happens-when-a-requirement-changes"></a>

## What does `Delivery -> Int` promise?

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

The result is `5`. Now change `match delivery:` to `loop delivery:` and
replace `case Shipping: 5` with `case Shipping: fee(Shipping)`.
Both cases are still covered. The compiler rejects the recursive call
because it would repeat the same work forever.

If a price can be unavailable, return `Option[Int]`. A caller that needs
an `Int` must decide what to do with `None`. It can also pass the
`Option` on to its caller. [Try adding express delivery](https://johnynek.github.io/bosatsu/start.html)
to see how the compiler checks coverage too.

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

## Bosatsu and AI

Bosatsu's [first commit](https://github.com/johnynek/bosatsu/commit/bcc1fc9049f6d055fd99b04401a9886c2daec29f)
was on October 18, 2017. The language's design and implementation
predate today's AI coding assistants by years.

AI can write code faster than we can review it. That makes Bosatsu's
emphasis on readability especially useful. If you can read Python,
you can follow much of Bosatsu right away. An AI assistant can work
through strict compiler checks, and every reader benefits from
explicit imports, visible recursion and exhaustive matches.

We use AI to work through our backlog and fix bugs. We welcome
AI-assisted contributions and make sure a human has reviewed and
understood each change before we merge it.
[Read the story behind Bosatsu and AI](https://johnynek.github.io/bosatsu/bosatsu_and_ai.html).

## Contributing

[Open an issue](https://github.com/johnynek/bosatsu/issues) to ask a question
or propose a change. See [Contribute](https://johnynek.github.io/bosatsu/contribute.html)
for build, test and release instructions, and the
[Tree-sitter README](syntax/tree-sitter-bosatsu/README.md) for Neovim setup.
