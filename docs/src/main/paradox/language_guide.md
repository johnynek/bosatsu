# Language Guide

Use this guide to look up Bosatsu syntax. For a hands-on introduction,
start with [Bosatsu for Pythonistas](pythonistas.html) or the
[functional programming tour](already_functional.html).
To install Bosatsu and run code locally, see [Getting started](getting_started.html).

## What "simple" means
Bosatsu aims to be simple, but not always easy.

Simple here means the language has a small core model:

1. structs and enums
1. creating values
1. creating functions
1. calling functions
1. matching on values to take them apart

Conceptually, this is close to the simply typed lambda calculus with algebraic
data types, mapped onto a Python-like syntax. It is combined with a package
system (`package`, `from ... import`, `export`) so code can be composed safely
across libraries.

It is deliberately missing many common language features: methods, subtyping,
mutable variables (or any mutation), casts, exceptions, and built-in magical
hash/equals/string rendering behavior.

We want the language to be as simple as possible, but no simpler. If we relax
the constraints too far, we risk losing non-negotiable properties: a sound type
system we can trust, and recursion/loop forms with proven termination (so we do
not admit nonsense inhabitants of types such as `forall a, b. a -> b`).

Bosatsu also aims for source that is easy for humans to reason about locally.
The compiler may do sophisticated work such as type inference, totality
checking, and recursion checking, but the logic flow should remain literal in
the code. A reader should be able to see:

1. the package interface at the top of the file
1. where each non-predef name comes from
1. control flow directly from syntax rather than hidden mutation, implicit
   effects, or implicit currying

## Quick start (5 minutes)
A tiny, complete file:

```bosatsu
package Demo/Hello

enum Mood: Happy, Sad

def greet(m: Mood) -> String:
  match m:
    case Happy: "hello"
    case Sad: "cheer up"

test = Assertion(greet(Happy) matches "hello", "greet")
```

Run tests from the repo root:

```sh
./bosatsu test
```

## Source files and packages
Each file declares exactly one package at the top. Here is a package
that exports an animal type, its constructor and a list of animals.

```bosatsu
package Animals/Favorites

export (Animal(), mammals)

struct Animal(name: String)
mammals = [Animal("elephant"), Animal("whale")]
```

All external names must be explicitly imported, and all values are private unless
exported:

```bosatsu
package Animals/Report

from Animals/Favorites import Animal, mammals
export most_fav
exposes ()

most_fav = match mammals:
  case [Animal(name), *_]: name
  case []: "who knows?"
```

This is a design philosophy, not just a parser rule. A human reading a file
should be able to answer:

1. which packages this file depends on
1. what values and types this package exposes
1. which package dependencies its exported API exposes
1. where each external name used below came from

Bosatsu is stricter about names than about type annotations. If source
literally mentions a type from another package, import that type so the
dependency stays explicit. If a foreign type appears only through inference
from values you already import from a direct dependency, no extra type import
is required.

`Bosatsu/Predef` is the standard exception: its names are available by default,
though you can still import or rename predef names explicitly when that is
clearer.

`Animals/Report` uses `Animal` internally, but clients only see a
`String`. Now export the list itself. Its type, `List[Animal]`, makes
`Animals/Favorites` part of the public interface, so declare that
dependency with `exposes` after `export`.

```bosatsu
package Animals/Public

from Animals/Favorites import mammals
export favorites
exposes Animals/Favorites

favorites = mammals
```

`exposes` is checked against the typed exported API. Omitting it is the same as
writing `exposes ()`. If you import a value whose type mentions an exposed
package, the compiler can infer that type using the exposed package’s
interface. To write a type or constructor name in your own source, import the
name in that package as usual.

## Literals

### Signed big integers
Like Python, Bosatsu supports literal signed big integers.
```bosatsu
x = 1
y = 42
z = -1024
```

### Unicode strings
Bosatsu files are UTF-8 files and between `"` or `'` characters we can create any
unicode string:
```bosatsu
message1 = 'bar'
message2 = "this has 'single quotes'"
```

There is string interpolation syntax:
```bosatsu
profile = "my favorite animal is ${animal}"
first = "first letter: $.{letter}"
```
Where `animal` would be any expression that has type `String`, and `letter` has
type `Char`.

### Character literals
Characters are single Unicode codepoints written with a leading dot:
```bosatsu
letter = .'x'
```

### Lists and list comprehensions
Like Python, Bosatsu supports a syntax for literal lists:

```bosatsu
favorite_animals = ["elephant", "humpback whale", "dog"]
```

Unlike Python, but like all of Bosatsu, lists are immutable values.
In addition to ability to construct lists from items, we can also "splice" in
other lists:

```bosatsu
new_favorites = ["mammoth", *favorite_animals]
```

We can also build lists with comprehensions:

```bosatsu
squares = [mul(i, i) for i in range(10)]
```

Just as we can build up lists literally, we can also use match to tear them down
which we discuss more later:

```bosatsu
top_animal = match new_favorites:
  case [most_fav, *_]: most_fav
  case []: "no favorites, :("
```

### Dictionary literals and comprehensions
A `Dict[k, v]` maps keys of type `k` to values of type `v`. Literals and
comprehensions default to `String` keys. The empty literal `{}` is equivalent
to `string_Dict`.

```bosatsu
ages = {"mammoth": 4000, "dog": 12}
name_lengths = {name: length_String(name) for name in favorite_animals}
```

Use `..base` at the end of a literal to start with an existing dictionary.
The new dictionary inherits the key ordering and keeps any entries you
don't replace. The original dictionary stays unchanged.

```bosatsu
updated = {"dog": 13, "cat": 5, ..ages}
# updated.items() is [("cat", 5), ("dog", 13), ("mammoth", 4000)]
```

For integer keys, start with `int_Dict`. Both `int_Dict` and `string_Dict`
are available from Predef and can hold values of any one type.

```bosatsu
names = {1: "one", 2: "two", ..int_Dict}
squares = {i: mul(i, i) for i in range(5), ..int_Dict}
odds = {
  i: v for (i, v) in squares.items() if eq_Int(mod_Int(i, 2), 1),
  ..int_Dict
}
# odds.items() is [(1, 1), (3, 9)]
```

Write at most one `..base`, after one or more entries or after the entire
comprehension, including any `if` filter. Bosatsu evaluates the base once,
outside the scope of the loop variables. If the loop produces no entries,
the result is the base.

To choose your own ordering, pass an `Order` to `empty_Dict`. For example,
you can reverse the order of integer keys by swapping the arguments to
`cmp_Int`.

```bosatsu
descending = Order((x, y) -> cmp_Int(y, x))
codes = {200: "OK", 404: "Missing", ..empty_Dict(descending)}
# codes.items() is [(404, "Missing"), (200, "OK")]
```

Other empty dictionaries are available as imports.

```bosatsu
from Bosatsu/Char import char_Dict
from Bosatsu/Num/Int64 import int64_Dict
from Bosatsu/Num/Float64 import float64_Dict
```

Entries are inserted into the base in order, exactly like chained `add_key`
calls. When the ordering compares two keys as equal, the later value
replaces the earlier one. A comprehension inserts in iteration order and
skips entries excluded by its filter. All three of these map `"k"` to `2`.

```bosatsu
literal = {"k": 1, "k": 2}
comprehension = {"k": n for n in [1, 2]}
explicit = empty_Dict(string_Order).add_key("k", 1).add_key("k", 2)
```

Earlier versions kept the first value when a literal repeated a key, while
comprehensions kept the last. A literal that relied on that should drop its
later duplicate entries.

## Bindings
All bindings start with a lowercase character and do not contain whitespace.

All bindings point to immutable values, because all values are immutable in
Bosatsu. Bindings, however, are almost like mutable variables due to the ability
to shadow:

```bosatsu
def increment_by_2(x):
  x = add(x, 1)
  x = add(x, 1)
  x
```

This is a legal program. Don't think of x being mutated (since it isn't if it is
captured by an anonymous function). Think of each new line being a new variable
that happens to have the same value.

Note this is a difference from python: in python capturing works by reference, not
by value, so if the original value is changed, so is the capture. Not so in
Bosatsu: lexical scope is always in play.

Bosatsu enforces that shadowing for `let` bindings and `match` pattern
bindings within a `def`, and within the body of a top-level binding, keeps the
same type. `def` and lambda parameters may always start a new shadow.

### Naming style
Use `UpperCamelCase` for types and constructors and `snake_case` for functions,
values, parameters and locals. When callers need to distinguish operations
by type, put the full type name last, as in `words.map_List(length_String)`.
Keep names like `open_file` short. Use `as` for a clash specific to one file.
See [Naming Bosatsu APIs](naming_conventions.html) for the decision rules.

### Block expressions
You can group a sequence of bindings and defs in parentheses to produce a
value. The last expression is the result:
```bosatsu
result = (
  x = 1
  y = x.add(1)
  (x, y)
)
```

### Left-Apply Syntax
Left-apply (`<-`) is syntax for continuation-style bindings inside blocks.

A line `pat <- expr` appends the continuation lambda (`pat -> ...`) to the
outermost function application in `expr`:

```bosatsu
p <- foo(a, b)              # foo(a, b, p -> ...)
p <- foo(a)(b)              # foo(a)(b, p -> ...)
p <- x.await()              # await(x, p -> ...)
p <- x.await().map(f)       # map(await(x), f, p -> ...)
```

This is the Bosatsu form of await-style code, monadic-do notation, and Scala
for-comprehensions.

Await-style example:
```bosatsu
from Bosatsu/Prog import await, pure
from Bosatsu/IO/Std import println

greeting = (
  name <- pure("Bosatsu").await()
  println("Hello, ${name}")
)
```

For `Prog`, [`await`](generated/core_alpha/Bosatsu/Prog.html#value-await)
is the operation called `flatMap` in Scala and `>>=` in Haskell.
It passes a successful result to the continuation and propagates a
failure without calling it. The `<-` syntax also works with other
functions.

List `flat_map_List` example:
```bosatsu
pair_sums = (
  x <- [1, 2, 3].flat_map_List()
  y <- [x, x.add(10)].flat_map_List()
  [add(x, y)]
)
```

`Option` helper example:
```bosatsu
from Bosatsu/Option import if_Some

sum_if_both_some = (oa: Option[Int], ob: Option[Int]) -> (
  a <- oa.if_Some()
  b <- ob.if_Some()
  Some(add(a, b))
)
```

## Functions
As we have seen in above examples, each function returns a single value which is
the final expression in the function block. The reason for this difference with
Python is that in Bosatsu, there are no side-effects. There is no reason to
compute something if it is not going to be returned, and as such, the last line
of every def is the return value. Like Python chooses to omit return in `lambda`
expressions, we remove `return` entirely from Bosatsu.

Bosatsu has 32 function arities (Fn1..Fn32). A `def` with N parameters defines
an FnN, and each arity is a distinct type. There is no automatic currying. If
you want a function that returns a function, write that explicitly with a
lambda.

So, we can write:
```bosatsu
def add_with_three(x, y):
  add(add(x, y), 3)
```

Bosatsu has anonymous function syntax. The above is almost exactly the same as:
```bosatsu
add_with_three = (x, y) -> add(add(x, y), 3)
```

A few forms to know:

```bosatsu
inc = x -> add(x, 1)                 # Fn1
add2 = (x, y) -> add(x, y)           # Fn2
add_curried = x -> y -> add(x, y)    # Fn1 returning Fn1
add_tuple = ((x, y)) -> add(x, y)    # Fn1 taking a tuple
```

Note the distinction between `(x, y) -> ...` (Fn2) and `((x, y)) -> ...`
(Fn1 that takes a tuple).

Bosatsu also supports Python-style zero-arg function sugar for `Unit -> a`:
```bosatsu
def later():
  compute()

value = later()
```

These are equivalent to:
```bosatsu
def later(()):
  compute()

value = later(())
```

The corresponding function type is still written as `() -> a`.

Function parameters are patterns, so you can destructure arguments directly:
```bosatsu
def fst((a, _)): a
sum = ((x, y)) -> add(x, y)
```

### Scope difference for defs
Unlike normal bindings, defs ARE in scope in their body. However, in order to
prevent unbounded loops there are strict rules on accessing defs inside
themselves. If you don't intend to write a recursive def, then you can never
reuse or access the def's name anywhere inside the body. Specifically, shadowing
the def name is not allowed. To write a recursive def see the section on
recursive functions below.

### Method syntax
Bosatsu lets you call a function with a dot. The value on the left
becomes the first argument to the function in scope.

```bosatsu
form1 = add(x, y)
form2 = x.add(y)
```

These forms are equivalent. With a single argument, `x.f()` means
`f(x)`. With more arguments, pass the rest inside the parentheses.

```bosatsu
form3 = f(x, y, z)
form4 = x.f(y, z)
```

When one call supplies the first argument of the next, dots can
replace nested parentheses. See [how to keep calls shallow](idiomatic_bosatsu.html#keep-calls-shallow)
with dots and `<-`.

### Operators
Operators are just functions whose names are written with the `operator`
prefix, and infix expressions call those functions:
```bosatsu
def operator +(a, b): a.add(b)
operator == = eq_Int

x = 1 + 2
y = 1 == 1
```

You can also import or rename operators:
```bosatsu
from Bosatsu/Predef import add as operator +
```

### Recursive functions
Bosatsu supports recursion through `recur` and `loop`, but only in forms the
compiler can prove terminate. A simple structural example:
```bosatsu
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
```

This version leaves one addition on the call stack per element. A long
list can exhaust the stack. Prefer an accumulator and `loop` here.
```bosatsu
def len(lst):
  def loop(acc, lst):
    loop lst:
      case []: acc
      case [_, *tail]: loop(acc.add(1), tail)

  loop(0, lst)
```

`loop` requires tail calls and compiles the self-recursion into a
constant-stack loop. `recur` keeps the termination checks and allows
non-tail calls. Generally reserve direct non-tail recursion for depths
at most logarithmic in the size of one argument, as with a balanced tree.
For deeper traversals, see [stack space and termination](recursion.html#stack-space-and-termination).

`recur` can also follow delayed values. If a branch binds `th: () -> T` or
`l: Lazy[T]`, then `th()` and `get_Lazy(l)` are treated like smaller children
of the current value. Those facts compose through `let` bindings and nested
`match` destructuring.

A recursive call can also be made from a callback. A function that is
polymorphic in its element type, such as `foldl_List` or a fold you write
yourself, can only hand its callback the elements it was given, so
`children.foldl_List(0, (n, c) -> n.add(size(c)))` is accepted when `children`
is a part of the value being recurred on. See
[Recursion in Bosatsu](recursion.html) for the rule, and for local defs and
same-package helpers.

```bosatsu
enum Stream[a]:
  End
  More(next: () -> Stream[a])

def consume(s: Stream[a]) -> Stream[a]:
  loop s:
    case End:
      End
    case More(th):
      next = th()
      consume(next)
```

Tuple recursion targets are also supported and checked lexicographically in the
target order:
```bosatsu
def ack(n: Nat, m: Nat) -> Nat:
  recur (n, m):
    case (Zero, _): Succ(m)
    case (Succ(n_prev), Zero): ack(n_prev, Succ(Zero))
    case (Succ(n_prev), Succ(m_prev)): ack(n_prev, ack(n, m_prev))
```

In `recur (a, b, ...)`, a recursive call is accepted when the first target
position that changes is smaller; earlier target positions must stay equal.

For full recursion rules and advanced patterns (fuel, divide-and-conquer with a
size bound, string recursion, trees, Ackermann-style nested recursion), see
[Recursion in Bosatsu](recursion.html).

## Loops (with `recur` and `loop`)
Bosatsu has no `while` or `for`. Loops are recursive defs using `recur` or
`loop`. In practice this is stricter than loops in most languages users have
seen: we allow loops, but only when the compiler can prove they terminate. That
restriction is what preserves type-system soundness.

Most loops are either:

1. structural recursion on subvalues (like a list tail or tree branch), or
1. explicit fuel recursion on a decreasing `Nat`.

Prefer `loop` for constant-stack iteration. Before using `recur`, check
[how deep the calls can get](recursion.html#stack-space-and-termination).
Use `match` when there is no recursive self-call.

When a loop tests a condition on its parameters, use an `if` branch to
test it directly. The test contributes to the termination proof.

```bosatsu
def count_down(i: Int) -> Int:
  loop i:
    if cmp_Int(i, 0) matches GT: count_down(i.sub(1))
    else: i
```

See [Recursion in Bosatsu](recursion.html) for detailed examples from
`test_workspace`.

## Pattern Matching

For help choosing between `if`, `matches` and `match`, see
[Idiomatic Bosatsu](idiomatic_bosatsu.html#choose-a-branch).

Bosatsu has powerful pattern matching. You can match on literal values, strings
and lists in addition to user-defined types. Use `case` to match a pattern
and `else` for an unconditional fallback.

Here are some examples:
```bosatsu
result0 = match "foo":
  case "baz":
    "we matched baz"
  case "foo":
    "we matched foo"
  else:
    "hmmm, didn't match"

result1 = match "foo":
  case "f${rest}":
    "we start with f followed by ${rest}"
  else:
    "hmmm, didn't match"

result2 = match ["foo", "bar"]:
  case ["f${_}", "baz"]:
    "this won't match"
  case ["f${rest}", *_]:
    "we start with f followed by ${rest}"
  else:
    "hmmm, didn't match"

result3 = match [False, True, True]:
  case [*_, True, *_]: "at least one is true"
  else: "all items are false, or the list is empty"

result4 = match [False, True, True]:
  case [*_, True, *tail]:
    match tail:
      case []: "True with tail empty"
      case [True]: "True with tail == [True] (this branch matches)"
      else: "True with something else"
  else: "all items are false, or the list is empty"
```

`match`, `recur`, and `loop` branches can also have guards.
```bosatsu
result5 = match Some(1):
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

If the whole branch guard is a `matches` condition, it behaves like a
branch-local conditional match:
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

A common shorthand for checking if something matches is:
```bosatsu
long = match ["foo", "bar"]:
  case ["foo", *_]: True
  else: False

short = ["foo", "bar"] matches ["foo", *_]
```
`matches` can also take a guard:
```bosatsu
is_even = x -> x.mod_Int(2).eq_Int(0)
contains_even = [1, 2, 3] matches [*_, x, *_] if is_even(x)
```
Any names bound by the pattern are only in scope inside that guard. They are
not available after the `matches` expression itself.

This also works with ternary syntax without extra parentheses:
```bosatsu
result = xs matches [*_, x, *_] if pred(x) else fallback
```
This is equivalent to `True if (xs matches [*_, x, *_] if pred(x)) else fallback`,
so names from the pattern are available in `pred(x)` but not in `fallback`.
If the guard itself is another guarded `matches`, add parentheses around the
inner expression to make the grouping explicit.

`matches` can also appear directly as the condition of `if`, `elif`, and
ternary expressions:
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

Patterns can bind the matched value with `as`:
```bosatsu
case Some(v) as whole: whole
case [*_, 4 as four]: four
```

Patterns can also be annotated with types using `pattern: Type`:
```bosatsu
case (_: Int) as last: last
```
These annotations only guide type inference; they are not runtime checks.
Bosatsu has no runtime type checks—types are fully determined at compile time.

In string patterns, `${name}` binds a substring and `$.{name}` binds a single
`Char`. Use `_` to ignore the matched part:
```bosatsu
case "${_}$.{c}": c
```

List patterns support "globs" using `*`. `*_` matches any (possibly empty)
sublist, and `*name` binds that sublist. Globs can appear anywhere in the list:
```bosatsu
case [*_, True, *_]: "contains True"
```

A key feature of Bosatsu pattern matching: at least one branch must match.
The compiler will check this and fail to compile any code that could fail
to match at runtime. The error will list the branches that are not covered.

## Custom Data Types
All type names start with an uppercase character. We can think of a definition
as two things:

1. defining a new type
2. defining a set of constructor functions to create that type

### Structs

See [when to name fields](idiomatic_bosatsu.html#prefer-records-for-large-structs)
for examples of choosing between positional and record syntax.

In the case of a `struct`, there is a single constructor function that can take
a number of arguments which we can think of as fields to the struct. The
constructor function has the same name as the type for `struct`s.

```bosatsu
struct HashResult(as_string: String)

struct File(name: String, modified_time: Int, size: Int, hash: HashResult)
```

You can call a constructor as a function or give it named fields.
The positional call `HashResult("...")` is easy to read with one field.
For `File`, prefer a record so readers can distinguish the two integers.

```bosatsu
my_file = File {
  name: "readme.txt",
  modified_time: 1540951025,
  size: 10240,
  hash: HashResult("b9f32037daab5a0aff8e437ff1dd0f0d")
}
```
Use one form per constructor call. You can nest a positional call
inside a record, as with `HashResult` above.

Struct and enum constructors may declare default values on fields:
```bosatsu
struct Rec(a: Int, b: Int = 10)
```
Defaults are only applied when using record syntax (`Rec { ... }`), and only for
omitted fields. Positional constructor calls (`Rec(...)`) do not fill defaults.

Two rules apply to constructor defaults:

1. A field with a default must have an explicit type annotation.
1. A default expression may only reference imports, or top-level values defined
earlier in the same file (including earlier defaults). It may not reference
constructor parameters, including earlier parameters.

If all required fields are defaulted, `Rec {}` is valid and means "construct
using defaults." This is different from `Rec` by itself: bare `Rec` refers to
the constructor value (and only behaves like a zero-argument construction for
truly zero-argument constructors).
`Rec()` is not constructor syntax.

Like Rust, if a value is already in scope matching a field name, we can omit
the colon:
```bosatsu
name = "readme.txt"
size = 10240
hash = HashResult("b9f32037daab5a0aff8e437ff1dd0f0d")

my_file_rec = File { name, modified_time: 1540951025, size, hash }
```

Record syntax also supports updates from an existing value:
```bosatsu
base = File {
  name: "readme.txt",
  modified_time: 1540951025,
  size: 10240,
  hash: HashResult("b9f32037daab5a0aff8e437ff1dd0f0d"),
}

smaller = File { size: 4096, ..base }
```
In `File { size: 4096, ..base }`, explicitly listed fields override values from
`base`, and omitted fields are copied from `base`.

Rules for record updates:

1. They are written with `..expr` in record construction syntax.
1. `...` is only for patterns (not construction).
1. You must explicitly set at least one field.
1. At least one field must be copied from the base expression.
1. Updates are supported on single-constructor types (for example, `struct`s).

To read a few fields, use a record pattern. Since `File` has just one
constructor, the pattern covers every `File` and works in a binding.

```bosatsu
File { name, size: bytes, ... } = my_file
```

`name` keeps its field name, `size: bytes` binds the size to `bytes`
and `...` ignores all other fields. You can also use positional patterns.
`File(name, ...)` takes the first field, and `File(_, _, bytes, _)`
takes the third. Named patterns save you from counting positions.

Use the same record pattern inside a `match` when there are several
possible shapes.

```bosatsu
def file_name(file: Option[File]) -> String:
  match file:
    case Some(File { name, ... }): name
    case None: "untitled"
```

In the above we have added a type annotation for each field. If we omit a type
annotation, we assume any type will do so we create a new type parameter. If we
need to have alignment in two type parameters, we need to explicitly name them:
```bosatsu
# Here is a Tuple with 2 items of *any* type
struct Tuple2(fst, snd)

num_str = Tuple2(1, "1")

# Here is a Pair: both have the same type:
struct Pair(fst: a, snd: a)

neg = Pair(1, -1)
```

Sometimes it is important to assign type parameters in a specific order. In
those cases we can manually write them:
```bosatsu
# put the right side type parameter first, otherwise, we would have gotten b
# first in left to right order.
struct Tuple[a, b](fst: b, snd: a)
```

Types are assigned left to right when they are omitted.

### Limited Recursion in Custom Data Types
Types must form a directed acyclic graph (DAG) with the exception that they
may refer to themselves in covariant positions (i.e. not in the inputs to
functions).

An example of a type that does not refer to itself in a covariant position is:
```bosatsu
struct W(fn: W[a, b] -> a -> b)
```
Here `W` is in scope inside the definition of W. The types, like packages, must
form an acyclic graph. If we allow types like the above, we open the door to
recursion at the value level since we allow the Y-combinator to be typed. By
banning some recursive types, the type of fix-point combinators becomes infinite,
and thus ill-typed. This restriction is currently required to preserve totality
in Bosatsu (a more advanced language can allow more recursion that it can prove
 does not violate totality).

An important recursive type we can write is `List`. In Predef we will find a
standard linked list:
```bosatsu
enum List:
  EmptyList, NonEmptyList(head: a, tail: List[a])
```

Data-structures have two simple rules:

1. they must form a DAG
2. if they refer to themselves, they do so in covariant positions (roughly, not
   as inputs to functions).

### Tuples
A built-in family of structs are tuples, which you can think of as either lists
with potentially a different type in each position and a statically known size,
or as an anonymous struct. We write and match them exactly as you might imagine:
```bosatsu
x = (1, "2", ["three"])
# this match is total, so we can do a destructuring assignment:
(a, b, c) = x
# or we can use match syntax if that is more appropriate
match x:
  case (x, y, z): do_something(x, y, z)
```
The 0-arity tuple is written `()` and has type `Unit`.
Tuples are also real predef types and can be named explicitly as `Tuple1` up to
`Tuple32` (there is no `Tuple0`; `Unit` fills that role), with fields `item1`,
`item2`, and so on. That lets you select parts of a tuple using record-style
patterns:
```bosatsu
Tuple3 { item2, ... } = (1, 2, 3)
# now item2 = 2
```
This pattern is handy when you only need specific tuple positions.

### Enums
While `struct` represents a named tuple or product type, an `enum` represents a
named sum type. This is something similar to `union` in C, `sealed trait`
subclasses in Scala, or its namesake `enum` from Rust. Perhaps the most famous
example is below:

```bosatsu
enum Option:
  None, Some(get)
```
In this example, we have omitted the type for `get`, so it can be any type.
There is thus one type parameter on `Option` because `Some` requires it.

Consider if we want a type to be the same on two branches: we just use the same
type parameter name. There is only one namespace per enum for such variables:
```bosatsu
enum GoodOrBad:
  Bad(bad: a), Good(good: a)
```
In the above example, `GoodOrBad` has a single type parameter `a`. So `Bad(1)`
and `Good(1)` are of the same type.

### Pattern Matching on Custom Types
As we have already seen examples of, Bosatsu features powerful pattern matching.
Literal values, such as integers or strings, as well as lists and tuples can
appear in pattern matches. Patterns can be nested and combined in unions. There
is a special wildcard term that can appear in a pattern match that is written as
`_`. The wildcard matches everything but introduces no new bindings.

One restriction is that all match expressions in Bosatsu must be complete
matches. It is a compilation error if a pattern match can fail. Remember,
Bosatsu is a total language, so we must check for match totality in order to
preserve totality of our functions.

Here are some examples of pattern matches:
```bosatsu
enum Either: Left(a), Right(b)

match x:
  case Left(Left(Left(_)) | Right(_)): 0
  case Left(Left(Right(_))): 1
  case Right(_): 2

match y:
  case Left(Left(x)) | Right(x):
    # here we require that the bindings in the left and right sides of
    # the union are the same and that they have the same type
    Some(x)
  case Left(Right(_)): None

# if we can write a match in a single arm, we can write it as a binding:
Left(x) | Right(x) = y
```

## Types
Type variables are all lower case. There is an explicit syntax for function
types: `a -> b` for Fn1. For higher arities, use tuple-style argument lists:
`(a, b) -> c` for Fn2, `(a, b, c) -> d` for Fn3, and so on.

To write a function that takes a tuple as its single argument, use an extra
layer of parentheses in both values and types. For example:

```bosatsu
# Fn1 taking a tuple
add_tuple: ((Int, Int)) -> Int = ((x, y)) -> add(x, y)
```

There is support for universal quantification sometimes called generic values
or generic functions: `forall a. a -> List[a]`.

### Kinds and variance annotations
You can annotate type parameters with kinds and variance. `*` is the kind of
value types, and `* -> *` (or higher) are type constructors. Variance markers
`+*` and `-*` mark covariant and contravariant parameters:
```bosatsu
enum NEList[a: +*]: NEOne(head: a), NEMore(head: a, tail: NEList[a])
struct Box[a: *](value: a)
def map[f: * -> *, a, b](fa: f[a], fn: a -> b) -> f[b]: ...
def wrap2[shape: (* -> *) -> *](s: shape[List]) -> shape[List]: s
```
For `struct`/`enum` definitions, kinds are inferred. For functions, kinds are
not currently inferred; unannotated type parameters are assumed to be `*`.

### Existential types
Bosatsu also supports existential quantification to hide a type parameter chosen
by the producer of a value. The syntax is `exists a. ...`, and you can quantify
multiple variables with commas, e.g. `exists a, b. ...`.

Here is a simple example that stores an internal type but keeps it opaque in the
public constructor:
```bosatsu
enum Build[a: *]:
  Mapped(consume: exists b. (Build[b], b -> a))
  Map2(consume: exists b, c. (Build[b], Build[c], (b, c) -> a))
```

When you pattern match on a constructor that contains an existential, the hidden
type is scoped to that branch, so the parts that depend on it stay consistent:
```bosatsu
enum FreeF[a]:
  Pure(a: a)
  Mapped(tup: exists b. (FreeF[b], b -> a))

def run[a](fa: FreeF[a]) -> a:
  recur fa:
    case Pure(a): a
    case Mapped((prev, fn)):
      fn(run(prev))
```

Each `Mapped` leaves a call to `fn` waiting on the stack. For long
chains, see [how to defer pure recursion](recursion.html#defer-pure-recursion).

When to use existentials:

- To hide intermediate types in data constructors while still allowing later
  consumption (e.g. `Mapped`/`Map2` store an internal `b` or `c` plus functions
  that know how to use them).

- To model heterogeneous or stateful structures where the internal type varies
  but is not part of the public API (e.g. existential tails in custom list-like
  structures, or continuations with hidden state).

- To return or store values that must remain opaque to callers while keeping
  internal consistency inside a match branch.

## The Bosatsu Predef
`Bosatsu/Predef` includes `Int`, `String`, `List`, `Option`, `Dict` and their
associated functions. It also defines the built-in `Test` type with
constructors `Assertion` and `TestSuite`.

## Packages
Names are private unless exported. Package dependencies must be acyclic.
See [the animal packages](#source-files-and-packages) for examples of
`import`, `export` and `exposes`.

Group imports with parentheses and rename with `as`. Even an operator
is a function you can pass to a fold.

```bosatsu
package Shop/Totals

from Bosatsu/Predef import (foldl_List as foldl, add as operator +)
export total

def total(prices: List[Int]) -> Int:
  prices.foldl(0, operator +)
```

We export types slightly differently. We can export just the type, or the type
and the constructors. To export the type and the constructors use `Type()`
whereas `Type` exports only the type to be visible.

```bosatsu
package Great/Types

export ClearOption(), OpaqueOption, foldO, noneO, someO

enum ClearOption:
  CNone, CSome(get)

enum OpaqueOption:
  ONone, OSome(get)

noneO = ONone
def someO(a): OSome(a)

def foldO(oo, if_none, if_some):
  match oo:
    case ONone: if_none
    case OSome(a): if_some(a)
```
Here ClearOption exports all its constructors so they can be pattern matched
upon. In the OpaqueOption example, we export functions to create the opaque
option, and a fold function to tear it down, but we can't explicitly pattern
match on the types.

Sometimes such opacity is useful to enforce modularity.

## Value usage requirements
Bosatsu requires top-level values to be used. A top-level value must be
transitively reachable from at least one of these roots:

1. an exported value
1. the package main value (the last top-level value in the package)
1. the package test entry:
   - if no `Bosatsu/Prog::ProgTest` exists, the last top-level
     `Bosatsu/Predef::Test`
   - if one or more `ProgTest` values exist, the last top-level `ProgTest`

If a top-level value is not reachable from any of those roots, compilation
fails with an unused-value error.

This rule is intentional. Unused names are often caused by typos, mistaken
refactors, or dead code that is no longer needed. Requiring explicit reachability
adds a small amount of friction that catches these issues early.

When you intentionally want to evaluate/check something and then discard it,
bind it to `_`:
```bosatsu
_ = some_expression
```

That makes the intent explicit to readers and to the compiler.

## Type-check-only `todo`
When iterating on larger changes, you may know the arguments you need but not
yet know the final implementation. In check-only mode, Bosatsu includes:
```bosatsu
def todo[a](a: a) -> forall b. b
```

`todo` consumes a value (often a tuple of values you plan to use) and can stand
in for any return type so the rest of your code can still typecheck:
```bosatsu
def big_hard_function(a: Arg1, b: Arg2) -> Result:
  todo((a, b))
```

This is useful for an "always-be-compiling" workflow: keep moving from one
typechecking state to the next, then remove placeholders incrementally.

`todo` is intentionally unsound, so strict `tool check` and strict `check`
reject it. For a relaxed edit loop, `check --warn` accepts built-in `todo`
and reports each use as a warning, while `check --lax` accepts it without
running that warning pass. Commands that emit or execute outputs
(`show`/`json`/`eval`/`build`/`transpile`/`test`) still do not include `todo`,
so those commands fail until all `todo` calls are removed.

## Testing
Bosatsu supports two test entrypoint styles:

1. Plain tests as values of type `Bosatsu/Predef::Test`
1. Effectful tests as `Bosatsu/Prog::ProgTest`

`Bosatsu/Predef` defines:

1. `Assertion(value: Bool, message: String)`
1. `TestSuite(name: String, tests: List[Test])`

Common patterns in `test_workspace/*.bosatsu`:

1. A single assertion:
```bosatsu
test = Assertion(eq_Int(add(1, 1), 2), "1 + 1 == 2")
```

1. A suite of assertions:
```bosatsu
tests = TestSuite("math tests", [
  Assertion(eq_Int(add(1, 2), 3), "1 + 2"),
  Assertion(eq_Int(mul(3, 4), 12), "3 * 4"),
])
```

1. Nested/composed suites, including generated tests:
```bosatsu
tests = TestSuite("all tests", [
  unit_tests,
  TestSuite("generated", [mk_test(i) for i in range(10)]),
])
```

`Bosatsu/Prog` defines:

1. `ProgTest(test_fn: List[String] -> forall e. Prog[e, Test])`

Test discovery rules (`tool test` and `test`) are:

1. If no `ProgTest` exists, run the final top-level `Test` value in source
   order.
1. If one or more `ProgTest` values exist, run the final top-level `ProgTest`
   value in source order.
1. If any plain `Test` value appears after that selected `ProgTest`, test
   discovery fails for that package with an ordering error.

Current argument behavior: runners pass `[]` into `ProgTest.test_fn`.

From the repo root, run tests with:
```sh
./bosatsu test
```

When iterating, you can run only matching package tests with a regular
expression filter:
```sh
./bosatsu test --filter "MyLib/.*"
```

`--filter` matches package names and can be provided more than once.

## Purity, Effects, and `Prog`
Bosatsu expressions are pure: evaluating Bosatsu code does not directly read
stdin, write stdout, mutate state, or throw exceptions.

Instead, effectful behavior is represented as data using `Prog[err, a]`.
When you write I/O-heavy code, you are building a program description inside
Bosatsu. That description can be transformed and composed (for example with
`map` or `await`-style syntax), but it is not executed by Bosatsu
itself.

Execution happens only when a runtime is given a `Main` program entrypoint. In
other words, Bosatsu builds the effectful program, and the runtime executes it.

This is the same core idea used in pure functional programming (for example,
Haskell `IO` or Scala `cats.effect.IO`): represent effects explicitly and keep
core language evaluation pure. Bosatsu goes further by not exposing a general
in-language escape hatch to "unsafely run" a `Prog` immediately.

You can think of Bosatsu as a pure language for constructing executable programs
with effects at the boundary. The goal is practical usability with strong safety:
if pieces typecheck, they can be composed with confidence.

For benchmarks, `Bosatsu/Prog` also exposes:

1. `observe[a](a: a) -> forall err. Prog[err, Unit]`

`observe` is an effectful consume barrier. It only runs when sequenced into an
executed `Prog` (for example inside `Main` or `ProgTest` via `await`).
If you call `observe` but never execute that `Prog`, it has no effect.

`Bosatsu/Prog` also exposes `Var[a]` for effectful mutable cells. Allocate a
cell with `new_var`, read with `get`, transform atomically with `update`, and
write with either `set` or `swap`. The return values differ:

1. `set(v, next)` stores `next` and returns `()`.
1. `swap(v, next)` stores `next` and returns the previous value.

## External types, functions, and values
There is syntax for declaring external types, values, and functions, but regular
Bosatsu library code cannot define new externals today.

An opaque type whose representation is owned by the runtime is declared with
`external type`:

```bosatsu
external type Bytes
external type Array[a: +*]
```

External types have no Bosatsu constructors or fields. Unannotated type
parameters are invariant; explicit variance and kind annotations use the same
syntax as other type declarations. Unlike a transparent alias such as
`type IntList = List[Int]`, an external type defines a distinct opaque type.

At the moment, external defs are only allowed in trusted libraries implemented
inside the bosatsu compiler repository. This is intentional: Bosatsu is designed
for safe composition, and if any dependency could hide unsafe behavior, that
safety story gets much weaker.

So "use with caution" mostly applies to maintainers of trusted runtime/predef
code, not to ordinary Bosatsu library authors.

Bosatsu allows recursion on `Int` when the recursion checker can prove that on
recursive paths (for example under `cmp_Int(int_v, 0) matches GT`), the next
recursive argument is still non-negative and strictly smaller than the current
value. For tail recursion, use `loop`:
```bosatsu
def int_loop(int_v: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
  loop int_v:
    if cmp_Int(int_v, 0) matches GT:
      (next_i, next_state) = fn(int_v, state)
      if cmp_Int(next_i, 0) matches GT:
        if cmp_Int(next_i, int_v) matches LT:
          int_loop(next_i, next_state, fn)
        else:
          next_state
      else:
        next_state
    else:
      state
```

External values and types work exactly like internally defined types from any
other point of view.

External defs are only supported in libraries implemented inside the compiler
repo. The functions must be implemented in the C runtime, and there is currently
no provision for providing external implementations from outside the compiler
repo. This restriction is intentional to preserve totality, and we do not expect
to lift it any time soon.

Because these externals are trusted code, each external def included with the
compiler is reviewed and tested carefully to avoid breaking sound typing. This
is the central safety goal: if a program typechecks, running it should not
produce a value that violates its type.

In the future, we may consider an explicit unsafe boundary (similar in spirit to
Rust `unsafe`) where external defs and calls are marked and that annotation is
propagated through callers. That would make the safety/power trade-off explicit.
Our bias is strongly toward safety; if you want maximum unrestricted power, this
is likely not the right language.

## Note on Totality
Totality is an interesting property that limits a language from being turing
complete, however, it is not obvious if that is much of a practical limit.
People often criticize fully general languages for configuration, but it is not
clear that non-termination or partial functions are the problems.

One can easily argue that total languages are still too big. For instance
imagine a function with type `a -> Either[a, b]` which takes an `a` and either
returns a final `b` value or the next step `a` that we should call again. If we
have a non-total language we could repeatedly call the function when we have
left to build `a -> b`. In a total language, we could build a
```bosatsu
def repeat(n: Int, fn: a -> Either[a, b]) -> (a -> Either[a, b])
```
to repeat `n` times the fn unless we find a b and build a function of the same
type that loops more times. By repeatedly applying this function:
`repeat(1000, repeat(1000, ... repeat(1000, fn)...` we can make an
exponentially large number of attempts. So we could easily build a function that
would take `2^128` attempts which would take longer than the life of the sun to
complete. Is this meaningfully different from an infinite loop?

Our view is that the first goal is a sound type system we can trust. Totality is
one important tool for that goal: it helps ensure evaluation produces values of
the declared type instead of getting stuck in partial behavior. Termination by
itself is not a performance guarantee, since terminating programs can still be
exponentially expensive. Therefore, the only possible runtime failure for
well-typed pure Bosatsu code is exhausting memory, which is a risk in virtually
every programming language.
