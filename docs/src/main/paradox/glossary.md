# Glossary

The same delivery example runs through these terms. A shop charges five
credits for shipping. It publishes the rule in a library and tests it
before a release. If you have an error message, jump to
[common compiler errors](compiler_errors.html).

## Names and values

**Binding.** A name associated with a value. In `quote = fee(Shipping)`,
the name is `quote`. A pattern can introduce several bindings at once,
as in `(subtotal, shipping) = prices`.

**Scope.** The part of a program where a name is available. In
`case Some(n): n.add(5)`, the pattern introduces `n` for that branch.
Another branch cannot use that `n`.

**Shadowing.** A new binding hides an earlier one with the same name.
In `price = price.add(5)` the right side reads the previous `price`.
An earlier function that captured the old value still sees it. See
[what happens if the type changes](compiler_errors.html#shadowed-binding).

**Predef.** The package [`Bosatsu/Predef`](generated/core_alpha/Bosatsu/Predef.html)
supplies names such as `Int`, `List`, `add` and `Assertion` to every
package. An [operator](faq.html#where-do-operators-come-from-) such as
`+` needs its own definition or import.

## Functions and types

**Arity.** The number of arguments a function takes in one call.
`add(12, 5)` supplies two. `add((12, 5))` supplies [one tuple](compiler_errors.html#wrong-number-of-arguments).

**Lambda.** A function written as an expression. In
`prices.map_List(p -> p.add(5))`, the lambda adds five to each price.

**Continuation.** A function that receives a result and specifies what
to do next. In a block, `x <- f(a)` passes the remaining lines to `f`
as a final argument, a lambda that starts with `x ->`. See
[left-apply](already_functional.html#read-as-a-final-argument).

**Constructor.** A way to create a value of a particular type.
`Shipping` is a constructor of `Delivery`. `Some(5)` uses the constructor
`Some` to create an `Option[Int]`. Constructors also appear in patterns.

**Type parameter.** A name for a type that can vary. In `Option[a]`,
`a` could be `Int` for an optional fee or `String` for an optional address.
The capital `I` in `Int` matters. A lowercase `int` in a signature
names a type variable.

**Opaque type.** A type that clients can name but whose constructors
they cannot access. A package can [export `Quote`](compiler_errors.html#unexported-type)
and a function that creates valid quotes. Exporting `Quote()` would
also let clients build quotes and take them apart directly.

## Patterns and recursion

**Scrutinee.** The value a pattern examines. In `match delivery:`
the scrutinee is `delivery`. The pattern in `case Shipping: 5`
succeeds when that value is `Shipping`.

**Guard.** An extra condition on a branch. In
`case Some(n) if n.eq_Int(0): ...` the guard runs after the pattern
has bound `n`. When it returns `False`, matching continues.

**Exhaustive match.** A match that handles every possible input.
The compiler reports a [non-total match](compiler_errors.html#non-total-match)
if it cannot establish coverage. A wildcard `_` ignores a value.
`Some(_)` covers every `Some` but leaves `None` to handle.

**Totality.** A total function gives a result for every input of its
declared type. Even a match that covers every case could loop forever
in one branch, so Bosatsu also checks termination.
[Resource limits](faq.html#can-a-terminating-function-still-run-out-of-resources-)
still apply.

**Type soundness.** The result has the type the compiler assigned to the
expression. Together with totality, this means a function of type
`Delivery -> Int` must produce an integer. If a price can be missing,
the function can [make that explicit](faq.html#what-does-totality-buy-me-) with `Option[Int]`.

**Self-call.** A call a function makes to itself. In Bosatsu this
requires [`loop` or `recur`](language_recursion.html). Both require
progress. Only `loop` guarantees constant stack space for these calls.

**Recursion target.** The argument the compiler checks for progress.
In `loop items:` the target is `items`. Matching `[_, *rest]` gives
a [smaller list](compiler_errors.html#not-lexicographically-smaller) to
pass to the next call.

**Tail position.** A call is in tail position when its result is the
branch's result, with no work left to do. `loop` requires this of
self-calls so it can use constant stack space. In `price.add(total(rest))`
the call to `total` still has an addition waiting. See
[how to move the work before the call](compiler_errors.html#tail-position).

## Packages and libraries

**Package.** One source file's namespace. `package MyLib/Delivery`
declares it, and `from MyLib/Delivery import fee` brings a name
from it into another package.

**Export.** A definition made available to other packages. The
`export` line identifies the public names. Everything else is
private to that package.

**Exposed dependency.** Another package whose types appear in this
package's public interface. If you export `selected = Shipping`, its
type comes from `MyLib/Delivery`. Declare that dependency with
[`exposes MyLib/Delivery`](compiler_errors.html#exposes-mismatch).
Using `Shipping` internally to compute an `Int` can keep the dependency private.

**Library.** A versioned collection of packages. The
[delivery library](library.html#choose-the-public-api) contains
`MyLib/Rates` and `MyLib/Delivery`. Its
[`exported_packages` setting](project_configuration.html#library-configuration)
determines which packages consumers can import. The `export` line in
each package determines which names consumers can use.

**Artifact.** A file produced by a build. For example, a
[release](publishing.html) can distribute a `.bosatsu_lib` file.
A consumer [pins the dependency](dependencies.html#pin-and-fetch-the-library)
with a version, a download location and a content hash.

## Running a program

**Main value.** The final top-level value in a package. It can have
any name and type. `eval --main MyLib/Delivery` selects that value.
The [quickstart](getting_started.html#check-evaluate-and-test) ends
with an assertion, so that assertion is the main value.

**Test entry.** The value the runner selects for one package. Normally
it is the last `Test`. If the package defines a `ProgTest`, the last
`ProgTest` wins and no plain `Test` may follow it. A `TestSuite`
groups many tests into one value. [Inspect the selection](debugging_with_eval.html#finding-values-to-inspect)
with `show --summary`.

**Effect.** An interaction such as printing a receipt. A
[`Prog[err, a]`](generated/core_alpha/Bosatsu/Prog.html#type-prog)
describes a computation that can fail with `err` or succeed with
`a`. The runtime performs the work.

**`Main`.** The [entry point type](generated/core_alpha/Bosatsu/Prog.html#type-main)
for an executable. It wraps a function that takes command-line
arguments and returns a program that produces an integer exit code.
A package can have a main value without defining a `Main` program.
