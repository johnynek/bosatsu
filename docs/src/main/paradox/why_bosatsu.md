# Why Bosatsu?

**What can go wrong when you call a function you've never read?**
Suppose a library offers `replicas: Environment -> Int`. In Bosatsu,
you can rely on getting an integer for every environment, even if
the implementation calls a hundred other functions.

[**Type soundness**](language_types.html#type-soundness-and-system-f)
means the result has the promised type.
**Totality** means `replicas` must produce a result for every
`Environment`. **Purity** lets you replace two calls on the same input with
one call and use its result twice.

**A library can't opt out.** Even a private helper in a transitive
dependency has to cover every case and pass the termination check.
It can't panic, throw an exception, make an unchecked cast or run a
[`Prog`](language_testing.html#purity-effects-and-prog) to get an answer.

That leaves [**resource exhaustion**](faq.html#can-a-terminating-function-still-run-out-of-resources-).
A computation can run out of memory (OOM), including stack space, or
exceed a runtime size limit.
The guarantee assumes a working compiler and runtime and that any
external implementations honor their contracts. It gives no deadline
and can't tell you whether the integer is the right one.

Bosatsu [compiles to C](platforms.html#run-the-same-program-two-ways).
In a [JSON parsing benchmark](#how-fast-is-the-generated-c-), the
generated code took roughly **2–3× as long as hand-tuned C** on three
files from the repository.

## Try changing a rule

Suppose a shop runs one copy of its service in preview and three in
production. What does the compiler check about that rule?

Paste this package into the [browser compiler](https://johnynek.github.io/bosatsu/compiler/)
and click **evaluate**. Look for `name: 'shop'` and `replicas: 3`.

@@snip [Config.bosatsu](../../../examples/config/Config.bosatsu) { type=bosatsu }

Try these three changes in order.

1. **Make the function call itself forever.** Replace `match env:`
   with `loop env:` and `case Production: 3` with
   `case Production: replicas(Production)`. Every case is covered and
   the recursive call promises an `Int`. Click **evaluate**. The compiler
   rejects the call because it repeats the same input. Undo both edits.
2. **Add `Staging` to `Environment`.** Click **evaluate** again. The
   compiler reports `non-total match, missing: Staging`. Even though
   the last line still asks for production, `replicas` promises an
   answer for every environment. Add `case Staging: 2` to make that
   decision explicit.
3. **Change the production count to `30`.** Evaluation succeeds. Both
   `3` and `30` are integers. Click **test** and the assertion catches
   the extra zero. Put `3` back and run the test again.

The compiler checks that every environment gets a count. The test
records the count the shop actually wants.

## Where do errors go?

If a user supplies the count as text, some inputs won't be numbers.
The built-in [`string_to_Int`](generated/core_alpha/Bosatsu/Predef.html#value-string-to-int)
has type `String -> Option[Int]`. It returns `Some(3)` for `"3"` and
`None` for `"three"`. Both are ordinary return values.

To get an `Int`, the caller must decide what to do when parsing fails.
It might use a default for preview. For production it might pass
`None` back to the command-line tool so the tool can reject the
deployment. The type keeps that choice visible across calls.

Reading a file adds another possibility. The file might be missing.
[`Prog[err, a]`](language_testing.html#purity-effects-and-prog) describes
an action with an explicit error type. Constructing the description
terminates. [Running it](faq.html#can-i-write-an-interpreter-or-a-server-loop-)
can wait for input or keep serving requests indefinitely.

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

For an executable, use [`Prog` and `Main`](already_functional.html#where-effects-run)
for the part that reads input or writes a file. See how
[Zafu's JSON formatter](https://github.com/johnynek/zafu/blob/main/src/Zafu/Tool/JsonFormat.bosatsu)
separates formatting from terminal I/O.

## What can I tell from one file?

Imagine reviewing a change to `replicas`. Could it read an environment
variable, update a global counter or wait for a network request?

The type `Environment -> Int` tells you the function computes a number
from its input. It can't read the environment or change a counter.
You can test it without setting up the deployment environment.

What about the stack? In the first experiment, why did you have to
change `match` to `loop` as well as add the call? **A function can't
quietly become recursive.** A self-call requires either `loop` or
`recur`. Moving work after a self-call in a `loop` costs you the
constant-stack guarantee and requires a visible change to `recur`.
[Try the two versions of a sum](already_functional.html#show-what-gets-smaller)
to see both checks in action.

You can also [trace each name](design.html#names-are-stricter-than-types).
`Config` comes from this file. `Int`
and `Assertion` come from the built-in [Predef](generated/core_alpha/Bosatsu/Predef.html).
The `export` line lets clients use `production` and take a `Config`
apart. Everything else, including `replicas`, is private by default.

See [Bosatsu and AI](bosatsu_and_ai.html) for why these design
choices help when you're reviewing code an AI assistant wrote.

## Safe composition

You can pass `replicas(Production)` straight to `Config` because you
can trust the result type. What if another team takes over the scaling
rule? Move `Environment` and `replicas` to `MyLib/Scaling` and export
`Environment()` and `replicas` there. Here's the new header for
`MyLib/Config`.

```bosatsu
package MyLib/Config

from MyLib/Scaling import Production, replicas
export (Config(), production)
```

The [header](language_packages.html#public-dependencies) tells you
that the dependency is private. There's no `exposes MyLib/Scaling`.
If you add `default_env = Production` and export `default_env`, the
compiler flags the missing declaration. The inferred type `Environment`
would make the scaling package part of your API.

With the original exports, clients can [compile against the interface](build_tools.html#separate-compilation)
of `MyLib/Config` alone. If each team publishes a library, clients
can even [use a different major version](dependencies.html#the-diamond-dependency-problem)
of the scaling library in the same program. When you publish an update,
Bosatsu [checks that compatible releases preserve the public API](publishing.html#check-the-next-version).

## Substitution and evaluation order

Suppose the shop can disable a service. Add these lines to the
[original configuration example](#try-changing-a-rule).

```bosatsu
def count(env: Environment, enabled: Bool) -> Int:
  n = replicas(env)
  n if enabled else 0

disabled = count(Production, False)
```

The **substitution principle** lets you replace an expression with
its value. You can also substitute `replicas(env)` for `n` and write
the whole body as `replicas(env) if enabled else 0`.

Both versions return `0` here. The second can skip the call to
`replicas`. Purity means there's no side effect to lose. Totality
means there's no exception or infinite loop that skipping the call
could hide.

The optimizer can use the same reasoning to move work into or out
of a branch, share a repeated calculation or evaluate independent
expressions in either order. These choices can change time and
memory use while preserving the result.

## How does Bosatsu compare?

We learned from each of these languages. Their communities have built
remarkable software with them. In Bosatsu we took one principle
particularly far. **You should be able to rely on a function's type
without knowing which programming practices its author follows.**

Consider what you'd need to check before trusting a function to return
an integer for every environment.

### Can a branch fail to produce a value?

**Rust** [requires exhaustive matches](https://doc.rust-lang.org/book/ch06-02-match.html).
Even in safe Rust, a branch of a function returning an integer can
[panic](https://doc.rust-lang.org/book/ch09-01-unrecoverable-errors-with-panic.html)
or [loop forever](https://doc.rust-lang.org/reference/expressions/loop-expr.html#infinite-loops).
Rust also offers [`transmute`](https://doc.rust-lang.org/std/mem/fn.transmute.html)
in `unsafe` code. The programmer must ensure the bits represent a
valid value of the destination type. Bosatsu has no unchecked cast.
It checks [coverage even inside strings and lists](language_patterns.html)
and [checks termination separately](#try-changing-a-rule).

**Haskell** separates I/O from pure computation. A pure expression
of type `Int` can still fail or diverge when evaluated. Haskell calls
this [bottom (`⊥`)](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html).
[`head []`](already_functional.html) is one example. A function with
a missing case can also compile, though GHC can
[warn about incomplete patterns](https://downloads.haskell.org/ghc/latest/docs/users_guide/using-warnings.html#ghc-flag-Wincomplete-patterns).
Recursive functions need no termination proof.

Haskell also supports substitution. Its [non-strict evaluation](https://www.haskell.org/onlinereport/haskell2010/haskellch6.html)
lets `const 0 loop` return `0` even if `loop` runs forever. Forcing that
unused argument would turn a terminating program into an infinite
loop. Totality rules out that possibility in Bosatsu.

### Whose compiler settings matter?

**Scala** can [warn about a missing case](https://docs.scala-lang.org/scala3/reference/error-codes/E029.html).
You can [make warnings fatal](https://docs.scala-lang.org/scala3/guides/migration/compiler-options.html)
with `-Werror`. Your flag doesn't recheck the sources of libraries
you import as binaries, or their transitive dependencies. An author
can also opt into a [tail recursion check with `@tailrec`](already_functional.html#what-if-i-forget-to-mark-a-loop-).

**OCaml** also [warns about partial matches](https://ocaml.org/manual/5.3/comp.html#s:comp-warnings).
`let rec` introduces a recursive definition without requiring proof
that the calls terminate. A function of type `string -> int` can
[print its argument](https://ocaml.org/manual/5.3/api/Stdlib.html#VALprint_endline)
without mentioning I/O in its type. In Bosatsu, `println` returns a
[`Prog`](language_testing.html#purity-effects-and-prog). Only the
runtime can execute that program.

### What can a polymorphic function do?

**Elm** also [checks that pattern matches cover every case](https://github.com/elm/compiler/blob/0.19.1/compiler/src/Nitpick/PatternMatches.hs#L362-L370).
Its [recursion rules](https://github.com/elm/compiler/blob/main/hints/bad-recursion.md)
allow `cast x = cast x` with type `a -> b`. The call never produces
a `b`. In Bosatsu, the caller chooses `b` and the function must
[actually produce one](language_types.html#function-types). There's
no way to implement that type.

Elm's [`(==) : a -> a -> Bool`](https://package.elm-lang.org/packages/elm/core/latest/Basics#==)
can fail at runtime if the comparison reaches a function, even one
nested in a record. Bosatsu has no universal equality operator.
To compare two lists of integers, write
[`eq_List(eq_Int)(xs, ys)`](generated/core_alpha/Bosatsu/List.html#value-eq-list).
The caller supplies the operation for the elements. If each item
contains an ID and a function, you can choose to compare just the IDs.

### How close is this to a proof assistant?

[**Rocq** (formerly Coq)](https://rocq-prover.org/refman/language/core/inductive.html#rocq:cmd.Fixpoint)
and [**Lean**](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/#partial-functions)
come closer to Bosatsu on termination. Both check recursive
definitions. Lean also offers `partial def` for executable code that
may diverge. It requires an inhabited result type and treats the
definition as opaque in proofs. Rocq can
[disable guard checking](https://rocq-prover.org/refman/proof-engine/vernacular-commands.html#rocq:flag.Guard-Checking)
and reports the unchecked assumption with `Print Assumptions`.

Proof assistants also let you work with unfinished proofs. Lean's
[`sorry`](https://lean-lang.org/doc/reference/latest/Tactic-Proofs/Tactic-Reference/#sorry)
and Rocq's [`Admitted`](https://rocq-prover.org/refman/proofs/writing-proofs/proof-mode.html#rocq:cmd.Admitted)
leave assumptions you can inspect. Bosatsu's [`todo`](language_testing.html#type-check-only-todo)
helps you check surrounding code while editing. You have to fill the
hole before you can run tests or build a library.

Bosatsu's scope is narrower. The compiler checks that every
environment gets a count. Whether three replicas are enough for
production is still a question for the shop.

### Where can I start?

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

## How fast is the generated C?

The project compared [Bosatsu's JSON parser](generated/core_alpha/Bosatsu/Json.html#value-string-to-json)
compiled to C with a hand-written C parser on the same inputs. The
optimized build took **2.35–3.45× the C reference time** on three
repository files. For the library configuration, the median parse
took 9.19 microseconds in generated C and 3.61 in hand-written C.

The ratio depends on the input. The same experiment measured 1.75× on
an array of 512 short strings and 10.26× on a string with many escapes
and surrogate pairs. The [measurements and reproduction steps](https://github.com/johnynek/bosatsu/blob/7dfbae842eacd2d6460a9d0b3f3b830ebac7e84a/docs/design/matchless-cursor-spike.md#end-to-end-times)
cover parsing on arm64 with Apple Clang, excluding file I/O.
Benchmark your own workload when performance matters.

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
