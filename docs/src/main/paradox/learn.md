# Learn

@@@ index
* [Bosatsu for Pythonistas](pythonistas.md)
* [Already Functional?](already_functional.md)
* [Writing Bosatsu in 5 minutes](writing_bosatsu_5_minutes.md)
* [Language Guide](language_guide.md)
* [Idiomatic Bosatsu](idiomatic_bosatsu.md)
* [Naming Bosatsu APIs](naming_conventions.md)
* [Recursion in Bosatsu](recursion.md)
@@@

Start with the language you know. Both introductions end with the same
checkout and four tests you can run in the browser.

- [Bosatsu for Pythonistas](pythonistas.html) starts with a dataclass, a
  list comprehension and a typo that gives a customer free shipping.
- [Already Functional?](already_functional.html) asks what `head []`
  could return. Compare [two recursive sums](already_functional.html#show-what-gets-smaller),
  hide a type with `exists` and pass [`Monoid` and `Monad` dictionaries](already_functional.html#pass-type-class-dictionaries).

For a quick refresher, take the [five-minute tour](writing_bosatsu_5_minutes.html).
To look up a specific language feature, browse the [Language Guide](language_guide.html).

## Reading a function

Start with [bindings](language_values.html#bindings) and
[functions](language_functions.html#functions). Values are immutable.
When you see `quote.eq_Int(5)`, read it as `eq_Int(quote, 5)`.
The name comes from [Predef](generated/core_alpha/Bosatsu/Predef.html),
which every package can use.

Operators are functions too. In the
[Project Euler example](https://github.com/johnynek/bosatsu/blob/main/test_workspace/euler1.bosatsu),
`operator % = mod_Int` gives the remainder function its infix spelling.

## Modeling data

For a first encounter with pattern matching, [try a small change](start.html).
A struct groups fields that belong together. An enum lists alternatives.
Learn how to [define both](language_data.html#custom-data-types) and
[match on their contents](language_patterns.html).
See [Idiomatic Bosatsu](idiomatic_bosatsu.html) for when to name fields,
spell out each case or use a fallback.
When you design an API, see [naming conventions](naming_conventions.html)
for advice on constructors, functions and choosing between `Int` and `Int64`.

## Working with repetition and effects

For a computation over a list, try a comprehension or a fold first.
If you need recursion, [choose between `loop` and `recur`](language_recursion.html).
The compiler must be able to prove that each call makes progress.
[Recursion in Bosatsu](recursion.html) shows how to express that progress
for lists, trees, strings and integers.

Building a program terminates. Running it can wait indefinitely for input.
Read about [effects and `Prog`](language_testing.html#purity-effects-and-prog)
to see where a running program can interact with the outside world.
