# Inspecting Compiled Output with `show`

`show` prints typed expressions or lowered Matchless code as EDN. Use it to
inspect what Bosatsu inferred and how the compiler lowered a definition.
Use `--summary` to list stable values and entry points. Add `--json` to
either form for machine-readable output.

## Discover stable values with `--summary`

Use the development compiler to see what you can [evaluate](debugging_with_eval.html)
or test without reading the compiled definitions. For example, in the
[quickstart project](getting_started.html), run a development build of the
compiler against `MyLib/Delivery`.

```sh
./bosatsu show --package MyLib/Delivery --summary
```

```text
package MyLib/Delivery
  export fee: MyLib/Delivery::Delivery -> Bosatsu/Predef::Int
  export quote: Bosatsu/Predef::Int
  test test: Bosatsu/Predef::Test (private)
  main test: Bosatsu/Predef::Test (private)
```

Here the same private value is both the package test and the default for
`eval --main MyLib/Delivery`. Appending `preview = fee(Pickup)` changes the
main to `preview` and leaves the selected test in place.

Repeat `--package` to select several packages. Without it, `show --summary`
lists the local library packages and `tool show --summary` lists the supplied
packages. Both omit implicit Predef. Use `--output FILE` to write either
format to a file. [Build tools](build_tools.html) can use `tool show` with
explicit inputs outside a repository.

Summaries describe whole packages. Use `--type`, `--value`, `--externals`,
`--package-names` or `--ir` separately to inspect compiled output. Typed
pass controls such as `--no-opt` work on source inputs. Removing private
helpers during optimization leaves the summary unchanged.

### Summary JSON version 1

```sh
./bosatsu show --package MyLib/Delivery --summary --json --output summary.json
```

```json
{
  "schema_version": 1,
  "packages": [
    {
      "package": "MyLib/Delivery",
      "exports": [
        {"name": "fee", "type": "MyLib/Delivery::Delivery -> Bosatsu/Predef::Int"},
        {"name": "quote", "type": "Bosatsu/Predef::Int"}
      ],
      "interface_only": false,
      "test": {"name": "test", "type": "Bosatsu/Predef::Test", "exported_as": null},
      "main": {"name": "test", "type": "Bosatsu/Predef::Test", "exported_as": null}
    }
  ]
}
```

The same object and array shape applies to any number of packages. This
schema is independent of the full IR's JSON encoding.

- `packages` and each `exports` array are sorted lexicographically by package
  name and value name respectively. Names use Bosatsu source spelling.
  Types are single-line signatures with fully qualified type names and
  canonical names for bound type variables.
- `exports` includes exported value bindings, including external declarations.
  It omits type declarations, constructors and implementation bodies.
- `test` identifies the last `ProgTest`, or the last `Test` if there is no
  `ProgTest`. A `Test` after the last `ProgTest` makes the command fail.
- `main` identifies the final top-level definition, regardless of its name or
  type. Only `Bosatsu/Prog::Main` supports `eval --run`.
- Each present role gives the binding's `name`, `type` and public name
  `exported_as`. A private binding has `exported_as: null`. Its `name` can
  still be used with `eval --main Package::name`.
- With an implementation, `interface_only` is `false` and a missing role is
  `null`. With only an interface, `interface_only` is `true` and both roles
  are `null` because discovery is unavailable. An implementation takes
  precedence when both inputs describe the same package.

## Inspect the full IR

Run the following commands from the compiler repository root after `sbt cli/assembly`.

### Show a whole package

```bash
./bosatsuj show --name core_alpha --package Bosatsu/Char --color none
```

This prints one `(package ...)` form with sections like `:imports`, `:types`,
`:externals`, and `:defs`.

### Emit JSON instead of EDN

```bash
./bosatsuj show --name core_alpha --package Bosatsu/Char --json
```

`--json` emits a deterministic JSON projection of the same `show` data. The
top-level value is an object with `"$form": "show"` and fields such as
`ir`, `typed-passes`, and `packages`. Typed output also includes
`interfaces`.

### Show Matchless IR instead of typedexpr

```bash
./bosatsuj show --name core_alpha --package Bosatsu/Char --ir matchless --color none
```

The top-level `show` form reports `:ir matchless` and `:matchless-passes`.
Matchless output omits typed sections such as `:interfaces` and package
`:types`. Each entry in `:defs` has the form `(def name body)`. The body is
the exact expression after the selected passes. A recursive function keeps
its name in `fn`. A branch that returns functions stays a branch.

Matchless imports, exports, externals and definitions all use the same
spelling for value names. For example, the Bosatsu name `nil` appears
as `(name "nil")` so an EDN reader can distinguish it from the value `nil`.

Each entry in `:externals` is a pair such as `[add 2]`. The number is
the arity, with zero for a value. [Matchless bundles](cli.html#write-a-matchless-bundle)
use the same package forms and include the reachable externals so a
host can check its implementations when it loads the file.

### Copy a Matchless body into a Scala test

Run the following command to inspect a single definition.

```bash
./bosatsuj show --name core_alpha --value Bosatsu/Char::char_to_Int --ir matchless
```

For example, with version 9.1.0 the definition is

```clojure
(def char_to_Int
  (with-origins [["core_alpha" "9.1.0"]]
    Bosatsu.Predef/char_to_Int))
```

Copy the third element of `def`, including any `with-origins` wrapper. It
records the library and version of each global. The first entry is the
default, and `(at 1 Some.Package/f)` refers to the second entry.

The public Scala 3 macros ship in the main `compiler-core` artifact. If you
maintain a separate backend, put that artifact on your test classpath and
paste the body into `mlLibrary` to check it at compile time.

```scala
import dev.bosatsu.matchless.Syntax.*

val expr = mlLibrary("""
  (with-origins [["core_alpha" "9.1.0"]]
    Bosatsu.Predef/char_to_Int)
""")
```

Use `ml` for `tool show` or a body lowered with global inlining disabled.
Use `mlBool` or `mlLibraryBool` for a standalone condition. The reader
determines whether `let` produces a value or a condition.

```scala
val value = ml"(let [x 1 y x] true)"     // Let → Let → TrueExpr
val pred  = mlBool"(let [x 1 y x] true)" // LetBool → LetBool → TrueConst
```

You can splice whole trees into the interpolators. Scala checks the literal
parts and the type of each splice at compile time.

```scala
val x = ml"x"
val guard = mlBool"(= $x 0)"
val step = ml"(Demo/step $x)"
val fn = ml"(fn [x] (if $guard nil $step))"
```

The condition takes a `BoolExpr[Unit]` and the branches take `Expr[Unit]`.
Comparison operands require `CheapExpr[Unit]`, which Scala infers for
`ml"x"`. Closure slots copy directly from `show`, as in `ml"(slot-1 $x)"`.
For a literal dollar sign elsewhere in the EDN, use `$$` or paste the body
into the ordinary `ml("…")` method.

An enum's family vector lists field counts in tag order. In `[0 2]`, tag
zero has no fields and tag one has two. The constructor, guard and projection
can all read the field count from the same vector.

```scala
val cons = ml"(make-enum 1 [0 2])"
val nonEmpty = mlBool"(variant? xs 1 [0 2])"
val head = ml"(get-enum xs 1 0 [0 2])"
val first = ml"(fn [xs] (if $nonEmpty $head nil))"
```

If `show` prints an extra size before the family, keep it when copying the
tree. It records a size that the family alone would not reproduce.

For strings read at runtime, `tryMl` and `tryMlBool` return a Scala `Try`.
Invalid EDN or Matchless syntax yields a `Failure` with the reader's message.

```scala
def guarded(body: String, condition: String) =
  for {
    value <- tryMl(body)
    test <- tryMlBool(condition)
  } yield ml"(if $test $value nil)"
```

If your backend uses its own origin type, use `matchless` and `matchlessBool`
to supply one origin for every global in a body without an origin table.

```scala
val call = matchless("fixture")("(Demo/run Demo/input)")
val ready = matchlessBool("fixture")("Demo/ready")
```

For a runtime string with library origins, import
`dev.bosatsu.matchless.MatchlessEdn` and call `MatchlessEdn.parseExpr` or
`MatchlessEdn.parseBool` with the origin type `(library.Name, library.Version)`.
Use `MatchlessEdn.exprDoc(tree).render(80)` or `MatchlessEdn.boolDoc(test).render(80)`
to print a tree with the same layout as `show`.

### Show a single type

```bash
./bosatsuj show --name core_alpha --type Bosatsu/Option::Option --color none
```

Use `--type <package::Type>` when you only want one type definition instead of
the full package.

### Show a single value

```bash
./bosatsuj show --name core_alpha --value Bosatsu/Num/Binary::not --color none
```

Use `--value <package::value>` to focus on one top-level value.
This selects values that exist in compiled package output. If a helper value is
fully inlined or otherwise eliminated, it will not be available by name.

If you want to inspect values before a pass erases them, disable the relevant
pass explicitly:

```bash
./bosatsuj show --name core_alpha \
  --value Bosatsu/Num/Binary::helper \
  --disable-typed-pass discard-unused \
  --color none
```

You can mix selectors:

```bash
./bosatsuj show --name core_alpha \
  --package Bosatsu/Char \
  --type Bosatsu/Option::Option \
  --value Bosatsu/Num/Binary::not \
  --color none
```

If no `--package`, `--type`, or `--value` is given, `show` shows all local
library packages (the existing default behavior).

## Pass controls

Typed output keeps the current fixed pass order and lets you disable stages
individually:

```bash
./bosatsuj show --name core_alpha \
  --package Bosatsu/FibBench \
  --disable-typed-pass loop-recur-lowering \
  --disable-typed-pass normalize \
  --color none
```

Both `show` and `tool show` accept `--no-opt` to disable all typed passes at once.

Matchless output supports three named stages:

```bash
./bosatsuj show --name core_alpha \
  --package Bosatsu/Char \
  --ir matchless \
  --disable-matchless-pass hoist-invariant-loop-lets \
  --disable-matchless-pass reuse-constructors \
  --color none
```

`hoist-invariant-loop-lets` names both steps that move work in front of a
loop: the lets at the head of a loop body that no pass changes, and the
closures in a loop that no pass changes, which are then created once.

To inspect Matchless before and after namespace-level inlining, toggle
`global-inlining`:

```bash
./bosatsuj show --name core_alpha \
  --value Bosatsu/FibBench::fib \
  --ir matchless \
  --disable-matchless-pass global-inlining \
  --color none
```

```bash
./bosatsuj show --name core_alpha \
  --value Bosatsu/FibBench::fib \
  --ir matchless \
  --color none
```

The first command shows raw lowered Matchless with local cleanup only. The
second shows the default Matchless pipeline, including global inlining.

## Why this helps

### See inferred types on values

Entries in `:defs` include typed expressions, so you can inspect the inferred
type information attached to each value.

### See tail-recursive lowering shape

Look at [`find_List`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/List.bosatsu).
It uses `loop xs:` to walk down a list until a predicate succeeds.
Inspect just that function.

```sh
./bosatsuj tool show --input test_workspace/List.bosatsu --value Bosatsu/List::find_List --color none
```

The outer `loop` introduces variables for the remaining list and the
predicate. Look for `recur` in the `False` branch. It starts the next
iteration with `tail` and the same predicate. Here `recur` is a jump
back to the loop. In [Bosatsu source](language_recursion.html) the
two keywords are alternatives, and `find_List` uses only `loop`.

For package headers, compiled signatures and C emission, see
[Compiler commands for build tools](build_tools.html).
