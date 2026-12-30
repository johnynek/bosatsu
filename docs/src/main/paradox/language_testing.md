# Tests and effects

Use `Test` for a result you can check directly and `ProgTest` when
the check needs to run an effect, such as reading a file.

## Testing

The two constructors for `Test` are in [Predef](language_packages.html#the-bosatsu-predef).
`Assertion` takes a `Bool` and a message to report if it is false.

```bosatsu
test = Assertion(eq_Int(add(1, 1), 2), "1 + 1 == 2")
```

Give a group of tests a name with `TestSuite`. Put the tests you
want to run in the same suite.

```bosatsu
tests = TestSuite("math tests", [
  Assertion(eq_Int(add(1, 2), 3), "1 + 2"),
  Assertion(eq_Int(mul(3, 4), 12), "3 * 4"),
])
```

A suite is itself a `Test`. Here the package defines two suites.
Running it checks all four assertions because the final suite
includes the first one.

```bosatsu
package Demo/Arithmetic

unit_tests = TestSuite("addition", [
  Assertion(add(1, 2).eq_Int(3), "1 + 2"),
])

def check_double(i: Int) -> Test:
  Assertion(mul(i, 2).eq_Int(i.add(i)), "double ${int_to_String(i)}")

tests = TestSuite("all tests", [
  unit_tests,
  TestSuite("generated", [check_double(i) for i in range(3)]),
])
```

## Test discovery

The `test` and `tool test` commands select **one test value per package**.
Its type and position matter. Its name can be anything.

- With only plain tests, the runner selects the last top-level `Test`.
- For effectful tests, import [`ProgTest`](generated/core_alpha/Bosatsu/Prog.html#type-progtest).
  If the package defines any, the runner selects the last top-level `ProgTest`.
- A plain `Test` after the selected `ProgTest` is an ordering error.

`ProgTest` wraps a function of type `List[String] -> forall e. Prog[e, Test]`.
The runner currently passes `[]` as the argument. To include earlier
assertions, return a suite containing them from that program.

Run every test from the library repository root, or filter by package
name with a regular expression.

```sh
./bosatsu test
./bosatsu test --filter "Demo/.*"
```

You can pass `--filter` more than once.

## Purity, effects, and `Prog`

Every Bosatsu function is pure, including `println`. Calling it
builds a value describing a program. The runtime performs the write
when it runs that program. This separation lets you test the function
that builds a message without capturing standard output.

[`Prog[err, a]`](generated/core_alpha/Bosatsu/Prog.html#type-prog)
describes a computation that can fail with `err` or succeed with `a`.
Like Haskell's `IO` or Scala's `cats.effect.IO`, it lets you compose
effects in a pure language. Use `map` to transform a result and
[`await` with `<-`](language_functions.html#left-apply-syntax) to
choose the next program from that result.

The runtime runs a [`Main`](generated/core_alpha/Bosatsu/Prog.html#type-main)
for a command-line program or a `ProgTest` for a test. No Bosatsu
function can run a `Prog` to extract its result.
Try [running a JSON checker with `eval --run`](debugging_with_eval.html#opaque-prog-values)
or [building a checkout program with Bazel](bazel.html#connect-source-files-and-targets).

### Mutable cells

`Bosatsu/Prog` also exposes `Var[a]` for effectful mutable cells. Allocate a
cell with `new_var`, read with `get`, transform atomically with `update` (or
with `modify`, which also returns a result), and write with either `set` or
`swap`. Choose the write operation by
which result you need.

1. `set(v, next)` stores `next` and returns `()`.
1. `swap(v, next)` stores `next` and returns the previous value.

### Benchmarks

Use [`black_box`](generated/core_alpha/Bosatsu/Prog.html#value-black-box)
to make a benchmark consume its result. Its type is
`forall a. a -> forall err. Prog[err, Unit]`. Sequence it with `await`
in a program the runtime executes. Simply constructing the `Prog`
has no effect.

## Type-check-only `todo`

If you know a function’s arguments before its implementation, use
`todo` as a placeholder while type checking. The type of `todo` lets
the surrounding code determine the result type.

```bosatsu
def todo[a](a: a) -> forall b. b
```

`todo` consumes a value (often a tuple of values you plan to use) and can stand
in for any return type so the rest of your code can still typecheck.

```bosatsu
def big_hard_function(a: Arg1, b: Arg2) -> Result:
  todo((a, b))
```

`todo` is intentionally unsound, so strict `tool check` and strict `check`
reject it. For a relaxed edit loop, `check --warn` accepts built-in `todo`
and reports each use as a warning, while `check --lax` accepts it without
running that warning pass. Commands that emit or execute outputs
(`show`/`json`/`eval`/`build`/`transpile`/`test`) still do not include `todo`,
so those commands fail until all `todo` calls are removed.
