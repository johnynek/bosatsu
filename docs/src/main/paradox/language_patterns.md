# Pattern matching

Use `match` to choose a branch and bind names to parts of a value.
Bosatsu tries the branches in order. The first successful branch
determines the result. Every possible input must have a branch.
If you miss one, the compiler tells you which cases are missing.

The compiler checks **how the patterns fit together**, even when you
nest alternatives, strings and lists inside constructors. Try the next
two examples in the
[browser compiler](https://johnynek.github.io/bosatsu/compiler/).

## Check every length of a string

A shop prints just the first and last characters of a tracking code
on a receipt. A one-character code should appear only once. Can the
compiler tell if we forget that rule?

@@snip [Parcels.bosatsu](../../../examples/learn/Parcels.bosatsu) { #tracking type=bosatsu }

Click **evaluate** to get `["-", "A", "A…Z"]`. There is no catch-all.

- The first branch uses two **union patterns** (`|`). A missing order,
  pickup and an empty tracking code all print a dash.
- `$.{c}` matches exactly one Unicode scalar value and binds it as a
  `Char`. The same syntax puts it back into the result string.
- In the last branch, `${_}` skips any number of characters, including
  zero. The two `Char` captures require at least two characters.

**Delete the middle branch.** The compiler reports
`non-total match, missing: Some(Order(Ship('$.{_}')))`. It followed
the type through `Option`, `Order` and `Delivery` and found the exact
length we missed. You get the same error even if you remove `"A"`
from the sample inputs.

## Split a list at the first match

Find the first order that left the shop and keep the orders on both
sides. The list can be arbitrarily long, and either side can be empty.

@@snip [Parcels.bosatsu](../../../examples/learn/Parcels.bosatsu) { #dispatch type=bosatsu }

The result is `Some(([Pending], "A", [Pending, PickedUp("B")]))`.
The first branch tries the shortest `*before` that lets the rest of
the pattern match. Both sides of the union bind `code` as a `String`.
The second branch is enough to finish the match. If the search failed,
the queue must be empty or start with `Pending`. Branch order matters
because the example queue starts with `Pending` too.

**Remove `| Shipped(code)`.** Bosatsu now reports
`non-total match, missing: [Shipped(_), *_]`. It knows the gap starts
at the head of the list.

Here we bind **two variable-length parts of one list**.
[Python sequence patterns](https://docs.python.org/3/reference/compound_stmts.html#sequence-patterns)
and [Rust slice patterns](https://doc.rust-lang.org/reference/patterns.html#rest-patterns)
allow one such capture per sequence. [Scala 3 sequence patterns](https://docs.scala-lang.org/scala3/reference/changed-features/vararg-splices.html)
put the splice last. Bosatsu lets you use several, as in the
[packing log](index.html#whats-inside-the-first-parcel-).

## Matching strings and lists

Use `case` for a pattern and `else` for an unconditional fallback.
The wildcard `_` matches any value without giving it a name.

In string patterns, `${name}` binds a substring and `$.{name}` binds a single
`Char`. Use `_` to ignore the matched part.

```bosatsu
case "${_}$.{c}": c
```

List patterns support "globs" using `*`. `*_` matches any (possibly empty)
sublist, and `*name` binds that sublist. Separate consecutive globs
with at least one element pattern. Likewise, separate two substring
captures with literal text or a single-character pattern.

```bosatsu
case [*_, True, *_]: "contains True"
```

You can nest a string pattern inside a list pattern. This function
extracts the name from either `get size` or `get=size`. The fallback
handles an empty list, a bare `get` or a different command.

```bosatsu
package Demo/Commands

def key(args: List[String]) -> Option[String]:
  match args:
    case ["get", name, *_] | ["get=${name}", *_]: Some(name)
    else: None

tests = TestSuite("get", [
  Assertion(key(["get", "size"]) matches Some("size"), "two words"),
  Assertion(key(["get=size"]) matches Some("size"), "one word"),
  Assertion(key([]) matches None, "empty input"),
])
```

The first `*_` in the next example skips up to the first `True`.
The inner `match` examines the remaining list, `[True]`.

```bosatsu
result = match [False, True, True]:
  case [*_, True, *tail]:
    match tail:
      case []: "True with tail empty"
      case [True]: "True with tail == [True] (this branch matches)"
      else: "True with something else"
  else: "all items are false, or the list is empty"
```

## Guards and fallbacks

`match`, `recur`, and `loop` branches can also have guards.

```bosatsu
label = match Some(1):
  case Some(v) if v.eq_Int(0): "zero"
  case Some(v): "non-zero ${int_to_String(v)}"
  case None: "none"
```

Guards run after the pattern matches, in the same scope as the pattern bindings.
The guard expression must have type `Bool`. If the guard is `False`, matching
continues with the next branch. Leave at least one space between a pattern and
its `if`.

In an indented branch list, `if condition:` means `case _ if condition:`,
and `else:` means `case _:`. Use `if` when the condition can use names
already in scope. You can mix `case` and `if` in any order. Write `if` for each
condition and put `else`, if present, last. The first successful branch runs.
A match whose unguarded patterns already cover every value can omit `else`.
An inline branch list, such as `match x: case _: x`, uses `case` branches.
When a match is nested in an `if`, an `else` at the match's branch indentation
belongs to the match. Align the enclosing `else` with its `if` to keep the two
fallbacks distinct.

```bosatsu
def describe(n: Int) -> String:
  match n:
    case 0: "zero"
    if cmp_Int(n, 0) matches LT: "negative"
    else: "positive"
```

### Bindings in a branch guard

If the whole branch guard is a `matches` condition, it behaves like a
branch-local conditional match.

```bosatsu
match foo:
  case (x, y) if as_even(x) matches Some(even_x):
    use(y, even_x)
  else:
    fallback
```

The outer pattern runs first, then the `matches` scrutinee runs once for that
branch attempt. Any names bound by the inner `matches` pattern are available in
that `matches` guard, if it has one, and in the same branch body only. They are
not available in later branches or after the whole `match`.

This extra scope opens only when the entire branch guard is that `matches`
form. If a `matches` appears inside a larger boolean expression, it behaves like
an ordinary boolean subexpression and its pattern bindings stay local to that
subexpression.

For totality checking, these branch-guard `matches` forms are still treated as
guarded unless the inner `matches` is trivially guaranteed to succeed, such as
`value matches name` with no inner guard. In all other cases, keep an unguarded
fallback branch.

## Testing a pattern with `matches`

Use `matches` when you only want a `Bool`. These expressions agree.

```bosatsu
long = match ["foo", "bar"]:
  case ["foo", *_]: True
  else: False

short = ["foo", "bar"] matches ["foo", *_]
```

A `matches` expression can include a guard.

```bosatsu
is_even = x -> x.mod_Int(2).eq_Int(0)
contains_even = [1, 2, 3] matches [*_, x, *_] if is_even(x)
```

Any names bound by the pattern are only in scope inside that guard. They are
not available after the `matches` expression itself.

A ternary expression can include a guarded `matches` without extra parentheses.

```bosatsu
result = xs matches [*_, x, *_] if pred(x) else fallback
```

This is equivalent to `True if (xs matches [*_, x, *_] if pred(x)) else fallback`,
so names from the pattern are available in `pred(x)` but not in `fallback`.
If the guard itself is another guarded `matches`, add parentheses around the
inner expression to make the grouping explicit.

### Conditional expressions

`matches` can also appear directly as the condition of `if`, `elif`, and
ternary expressions.

```bosatsu
if foo matches Some(a):
  use(a)
elif bar matches Some(b):
  use_other(b)
else:
  fallback

result = use(a) if foo matches Some(a) else fallback
```

These forms behave the same as writing the equivalent explicit `match`, so any
names bound by the pattern are available in the `matches` guard and the
corresponding true arm only. They are not available in later `elif` branches,
the `else` branch, or after the whole conditional.

## Naming and annotating a pattern

Patterns can bind the matched value with `as`.

```bosatsu
case Some(v) as whole: whole
case [*_, 4 as four]: four
```

Patterns can also be annotated with types using `pattern: Type`.

```bosatsu
case (_: Int) as last: last
```

These annotations guide type inference. Bosatsu resolves the type at
compile time.

## Pattern matching on custom types

A pattern can use any [constructor](language_data.html) in scope.
Nest patterns to reach inside a constructor, or combine them with
`|`. In a union, each alternative must bind the same names with
the same types.

```bosatsu
enum Either: Left(a), Right(b)

def choose(y: Either[Either[a, b], a]) -> Option[a]:
  match y:
    case Left(Left(x)) | Right(x): Some(x)
    case Left(Right(_)): None
```

If a single pattern covers every possibility, use it in a binding.
Here both constructors carry the same type, so `x` has type `a`
regardless of which side matched.

```bosatsu
def merge(y: Either[a, a]) -> a:
  Left(x) | Right(x) = y
  x
```

For help choosing between `if`, `matches` and `match`, see
[Idiomatic Bosatsu](idiomatic_bosatsu.html#choose-a-branch).
