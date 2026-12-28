# Why Bosatsu?

Bosatsu is a statically typed functional language. It helps you
answer two questions when you change a rule. **Did I cover every
case? What can this change affect?**

Consider a shop that runs one copy of its service in preview and three
in production. Two lines of YAML are enough to describe production.
Now the team adds a staging environment. Should staging inherit the
production settings, or should someone choose a capacity for it?

## Try changing a rule

Paste this package into the [browser compiler](https://johnynek.github.io/bosatsu/compiler/)
and click **evaluate**. Look for `name: 'shop'` and `replicas: 3`.

@@snip [Config.bosatsu](../../../examples/config/Config.bosatsu) { type=bosatsu }

Try two changes, one at a time.

1. **Add `Staging` to `Environment`.** Click **evaluate** again. The
   compiler reports `non-total match, missing: Staging`. Even though
   the last line still asks for production, `replicas` promises an
   answer for every environment. Add `case Staging: 2` to make that
   decision explicit.
2. **Change the production count to `30`.** Evaluation succeeds. Both
   `3` and `30` are integers. Click **test** and the assertion catches
   the extra zero. Put `3` back and run the test again.

The compiler checks that every environment has a count. The test
records the count the shop actually wants. The deployment system
still decides whether it has capacity to run those copies.

## Use the result

Keep the decision in `replicas` and choose the output your consumer needs.

- [Write JSON](generating_json.html#write-json) for a service that
  expects `{"name": "shop", "replicas": 3}`.
- [Write YAML](generating_json.html#write-yaml) for a deployment file
  from the same `production` value.
- [Encode a protobuf message](generating_protobuf.html#encode-a-message)
  when another program already defines the fields in a `.proto` schema.
  The example maps `production` into the generated `AppConfig` type and
  checks the bytes by decoding them.

If several teams need the rule, [publish a library](publishing.html).
The `export` line lets clients use `production` and take a `Config`
apart. To let clients compute their own configurations, you can also
export `Environment()` and `replicas`.

For an executable, keep the rule pure and use [`Prog` and `Main`](already_functional.html#where-effects-run)
for the part that reads input or writes a file. See how
[Zafu's JSON formatter](https://github.com/johnynek/zafu/blob/main/src/Zafu/Tool/JsonFormat.bosatsu)
separates formatting from terminal I/O.

## What can I tell from one file?

Imagine reviewing a change to `replicas`. Could it read an environment
variable, update a global counter or wait for a network request?

The type `Environment -> Int` tells you the function computes a number
from its input. Values are immutable. Pure functions can't perform I/O
or throw exceptions, and the compiler checks that recursive calls make
progress. You can call the function in a test without setting up the
deployment environment.

You can also trace each name. `Config` comes from this file. `Int`
and `Assertion` come from the built-in [Predef](generated/core_alpha/Bosatsu/Predef.html).
If you move `replicas` to another package, the file that uses it must
name the import. See the [design philosophy](design.html) for the
reason Bosatsu is stricter about names than type annotations.

## How does Bosatsu compare?

| If you know | What to look for in Bosatsu |
|---|---|
| [Python](https://docs.python.org/3/library/typing.html) | Indentation and comprehensions carry over. Bosatsu checks types before evaluation and can infer types you leave out. Try [Bosatsu for Pythonistas](pythonistas.html). |
| [Starlark in Bazel](https://bazel.build/rules/language) | Both use Python-like syntax for configuration. Bosatsu checks types statically, keeps lists immutable and allows recursion when the compiler can prove it terminates. |
| [Dhall](https://docs.dhall-lang.org/howtos/How-to-translate-recursive-code-to-Dhall.html) | Both check termination. In Bosatsu you can define a recursive tree type and use `recur` directly on its children. |
| [Haskell](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-260003.3) | Pure functions and explicit effects will feel familiar. Bosatsu functions take a fixed number of arguments. To add five to each price, pass `n -> add(n, 5)` to `map_List`. |
| [Scala](https://docs.scala-lang.org/tour/classes.html) | You can chain calls with dots. In Bosatsu, `order.price()` calls the function `price` in scope. The type of `order` has no methods. |
| [Rust](https://doc.rust-lang.org/book/ch06-02-match.html) | Enums and exhaustive matches work much the same way. In Bosatsu you can reuse the original value after matching on it without managing ownership. |
| [Elm](https://guide.elm-lang.org/architecture/) | You can write a pure update function that computes a new model. Where Elm applications return commands to the runtime, Bosatsu programs describe effects with `Prog`. |
| [Gleam](https://tour.gleam.run/functions/pipelines/) | A pipeline can pass its result to the next function's first argument. Bosatsu puts that argument before the dot, as in `prices.foldl_List(0, add)`. |

If you're comfortable with functional programming, [Already Functional?](already_functional.html)
walks through arity, sequencing and recursion in one checkout.

## When is Bosatsu a poor fit?

- **A short, static file.** If you only need two literal settings,
  keeping the YAML may be simpler. A generator pays off when several
  files share a rule or need to change together.
- **A project built around a specific library.** Check the
  [available packages](generated/core_alpha/index.html) first. The
  ecosystem is small. If a Python SDK does most of the work, keeping
  that part in Python and exchanging JSON can be easier.
- **An algorithm whose termination argument is hard to express.**
  The compiler can reject a function you know terminates. You may
  need to change the data structure, supply a step limit or describe
  an ongoing process with `Prog`.

Try [running a project locally](getting_started.html) or read the
[FAQ](faq.html) for the limits of the guarantees.
