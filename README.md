# Bosatsu

Bosatsu is a **total, statically typed functional language** that compiles to C.
Use it for configuration, libraries and command-line tools.

[Try Bosatsu](https://johnynek.github.io/bosatsu/compiler/) ·
[Why Bosatsu?](https://johnynek.github.io/bosatsu/why_bosatsu.html) ·
[Get started](https://johnynek.github.io/bosatsu/getting_started.html) ·
[Language guide](https://johnynek.github.io/bosatsu/language_guide.html) ·
[Core API](https://johnynek.github.io/bosatsu/generated/core_alpha/index.html) ·
[FAQ](https://johnynek.github.io/bosatsu/faq.html)

<a id="what-happens-when-a-requirement-changes"></a>

## What changes when you add staging?

Your team runs one copy of the shop service in preview and three in
production. When you add staging, how do you find every setting that
needs a decision?

In Bosatsu you can write the rule once and generate the configuration
for each environment. Paste this [package](docs/examples/config/Config.bosatsu)
into the [browser compiler](https://johnynek.github.io/bosatsu/compiler/).

```bosatsu
package MyLib/Config

export (Config(), production)

enum Environment: Preview, Production
struct Config(name: String, replicas: Int)

def replicas(env: Environment) -> Int:
  match env:
    case Preview: 1
    case Production: 3

test = Assertion(
  replicas(Production) matches 3,
  "production needs three copies"
)

production = Config { name: "shop", replicas: replicas(Production) }
```

Click **Evaluate** to inspect `production`. Try **JSON** and **YAML**
to see the same value in both formats. The YAML matches what the
[CLI writes to a file](https://johnynek.github.io/bosatsu/generating_json.html#write-yaml).

```yaml
name: shop
replicas: 3
```

**Add `Staging` to the enum** and click **Evaluate** again. Even though
you're still generating production config, the compiler points to
`replicas` and reports `non-total match, missing: Staging`. Add
`case Staging: 2` to make the choice explicit. If you also list the
environments in rules for memory limits and database endpoints, the
compiler flags each rule that needs a staging case.

**Change `case Production: 3` to `case Production: 30`.** Every environment
still has a replica count, so the code compiles. Click **Test** and the
assertion catches the extra zero.

For a larger example, compare [this repository's CI configuration](test_workspace/Bosatsu/Example/Json/Github/Workflows/Ci.bosatsu)
with [the workflow GitHub runs](.github/workflows/ci.yml). Jobs share
[setup steps and tool versions](test_workspace/Bosatsu/Example/Json/Github/Workflows/Util.bosatsu).
The [workflow tests](cli/src/test/scala/dev/bosatsu/GithubWorkflowJsonParityTest.scala)
check that the generated values match the checked-in YAML.

## What can you rely on?

**Every Bosatsu function is pure and total.** Given enough resources,
`replicas` returns an `Int` for every `Environment`. This holds even
if a helper three libraries away computes the count. No library can
opt out of exhaustive matching or termination checking, throw an
exception, panic or make an unchecked cast.

You can also [spot a change in stack use](https://johnynek.github.io/bosatsu/already_functional.html#show-what-gets-smaller)
from the source. Without `loop` or `recur`, a function can't call
itself. `loop` guarantees constant stack space for self-calls.
`recur` flags calls that can grow the stack. Moving work after a
self-call in a `loop` breaks the build.

[Resource exhaustion](https://johnynek.github.io/bosatsu/faq.html#can-well-typed-code-crash-)
is still possible, including running out of stack space. Ordinary
errors are values you handle or pass on. See
[how these guarantees compare across languages](https://johnynek.github.io/bosatsu/why_bosatsu.html#how-does-bosatsu-compare-)
and [what they let the optimizer do](https://johnynek.github.io/bosatsu/why_bosatsu.html#substitution-and-evaluation-order).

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
  by describing I/O with `Prog`. See [Zafu's JSON formatter](https://github.com/johnynek/zafu/blob/main/src/Zafu/Tool/JsonFormat.bosatsu).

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
