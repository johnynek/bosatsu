# Common compiler errors

Run `./bosatsu check` from the root of your [project](getting_started.html).
Start at the file, line and column in the first error. The caret (`^`)
points to the expression the compiler was checking. If you see two
locations, compare the types or definitions at both.

- **Syntax and names** · [Failed to parse](#failed-to-parse) · [Unknown name](#unknown-name) · [Ambiguous operators](#ambiguous-operators) · [Unused value](#unused-value) · [Shadowed binding](#shadowed-binding)
- **Types and calls** · [Type mismatch in call](#type-mismatch-in-call) · [Branch result type mismatch](#branch-result-type-mismatch) · [Wrong number of arguments](#wrong-number-of-arguments) · [Constructor arguments](#constructor-arguments)
- **Patterns and recursion** · [Non-total match](#non-total-match) · [Not lexicographically smaller](#not-lexicographically-smaller) · [Tail position](#tail-position)
- **Package interfaces** · [Unexported type](#unexported-type) · [`exposes` mismatch](#exposes-mismatch)

Each example shows a message from the development compiler, the code
that triggers it and a replacement with a test. Wording can vary by
release. Try one block at a time in a fresh [browser editor](https://johnynek.github.io/bosatsu/compiler/).
Choose **Evaluate** for the first block, then replace it and choose
**Test**. The last example uses the two packages from the library tutorial.

## Syntax and names

### Failed to parse

```text
failed to parse
```

```bosatsu
shipping_fee = 5  # credits
```

In a fresh browser tab the location ends in `:3:19`. The browser
supplies the package header and a blank line, so the first line you
typed is line 3. Column 19 is the `#`. The parser has read `5` and
expects the line to end. Put the comment on its own line. If the caret
points to the start of a new line instead, check the preceding line for a
missing colon or closing parenthesis and check the indentation.

```bosatsu
# Delivery fees are in credits.
shipping_fee = 5

test = Assertion(shipping_fee.eq_Int(5), "shipping fee")
```

### Unknown name

```text
Unknown name `operator +`.
```

```bosatsu
bill = 12 + 5
```

For a name like `shipping_fee`, check the spelling, the scope of the
[binding](glossary.html#names-and-values) and the imports at the top
of the file. The same rule applies to operators. Here `+` needs a
definition. For integers, use `add` from [Predef](generated/core_alpha/Bosatsu/Predef.html)
or give it the infix spelling used in the expression.

```bosatsu
operator + = add
bill = 12 + 5

test = Assertion(bill.eq_Int(17), "price plus shipping")
```

If the name is `todo`, the [placeholder](language_guide.html#type-check-only-todo)
is available only in relaxed check modes. Implement the function before
running tests.

### Ambiguous operators

```text
The relative precedence of `++` and `*` is undefined.
```

```bosatsu
operator ++ = add
operator * = mul
total = 2 ++ 3 * 4
```

The compiler points at the second operator. The spelling `++` has no
[assigned precedence](language_functions.html#operator-precedence), even
when you bind it to `add`. Choose which call happens first.
`(2 ++ 3) * 4` gives `20`. To get `14`, group the multiplication.

```bosatsu
operator ++ = add
operator * = mul
total = 2 ++ (3 * 4)

test = Assertion(total.eq_Int(14), "multiply first")
```

### Shifts and arithmetic

```text
Mixing shifts and arithmetic (`<<` and `-`) requires parentheses.
```

```bosatsu
operator << = shift_left_Int
operator - = sub
mask = 1 << 3 - 1
```

To shift by two places, write `1 << (3 - 1)`. To set the lowest three
bits, shift by three places first and then subtract one.

```bosatsu
operator << = shift_left_Int
operator - = sub
mask = (1 << 3) - 1

test = Assertion(mask matches 7, "three low bits")
```

### Negative power base

```text
A negative literal before `**` needs parentheses.
```

```bosatsu
def operator **(n, e):
  foldl_List(range(e), 1, (p, _) -> mul(p, n))

result = -2 ** 2
```

The minus sign belongs to the literal in Bosatsu. Specify whether to
square the negative number or negate the result of squaring.

```bosatsu
def operator **(n, e):
  foldl_List(range(e), 1, (p, _) -> mul(p, n))

test = TestSuite("powers", [
  Assertion(((-2) ** 2) matches 4, "square a negative base"),
  Assertion(sub(0, 2 ** 2) matches -4, "negate the result")
])
```

### One-sided angle operators

```text
`*>` cannot follow `<*` without parentheses.
```

```bosatsu
operator <* = (x, _) -> x
operator *> = (_, y) -> y
result = 1 <* 2 *> 3
```

At the same precedence, every [trailing angle](language_functions.html#one-sided-angles)
must come before every leading angle. Here `<*` keeps its left argument
and `*>` keeps its right argument. Grouping `(1 <* 2) *> 3` gives `3`.
To keep `1`, group the last two values.

```bosatsu
operator <* = (x, _) -> x
operator *> = (_, y) -> y
result = 1 <* (2 *> 3)

test = Assertion(result matches 1, "keep the first value")
```

### Unused value

```text
unused value 'quote'
```

```bosatsu
quote = 5
test = Assertion(5.eq_Int(5), "shipping")
```

The test compares two constants. It would still pass if the quote
changed. Use the value you meant to check.

```bosatsu
quote = 5
test = Assertion(quote.eq_Int(5), "shipping")
```

At the top level, Bosatsu follows references from exports, the selected
test and the final value. Here `test` is both the selected test and
the final value. Delete dead helpers. Export a name only when clients
should use it. See [how to find those entry points](debugging_with_eval.html#finding-values-to-inspect).

### Shadowed binding

```text
shadowed binding `price` changes type.
previous type: Int
current type: String
```

```bosatsu
def label(price: Int) -> String:
  price = int_to_String(price)
  price
```

The second `price` hides the parameter. A local binding that
[shadows a name](glossary.html#names-and-values) here must keep its
type. Give the text a different name if you need both values. If the
text is the result, return it directly.

```bosatsu
def label(price: Int) -> String:
  int_to_String(price)

test = Assertion(label(5) matches "5", "price label")
```

## Types and calls

### Type mismatch in call

```text
type mismatch in call to Bosatsu/Predef::add, argument 2 of 2:
expected: Int
found: String
```

```bosatsu
bill = add(12, "5")
```

Read `argument 2 of 2` as the second input to `add`. Its signature
is `(Int, Int) -> Int`. The quotes make `"5"` a `String`. Use an
integer literal for arithmetic. For text from a user,
[`string_to_Int`](generated/core_alpha/Bosatsu/Predef.html#value-string-to-int)
returns `Option[Int]`. Handle `None` when the input isn't a number.

```bosatsu
bill = add(12, 5)

test = Assertion(bill.eq_Int(17), "bill")
```

### Branch result type mismatch

```text
match branch result type mismatch:
expected branch type: Int
found branch type: String
```

```bosatsu
def fee(pickup: Bool) -> Int:
  if pickup: 0
  else: "5"
```

An `if` can produce a message about a `match`. Both expressions select
one result, and every branch must agree on its type. The annotation
promises callers an `Int`. Keep both prices numeric and format the
result only when you display it.

```bosatsu
def fee(pickup: Bool) -> Int:
  if pickup: 0
  else: 5

test = Assertion((fee(True), fee(False)) matches (0, 5), "fees")
```

### Wrong number of arguments

```text
function with 2 arguments
```

```bosatsu
prices = (12, 5)
bill = add(prices)
```

The compiler points to `add` and then to `prices`. The function has
[arity](glossary.html#functions-and-types) two. A pair counts as
one argument, even when it holds two integers. Unpack it at the call site.

```bosatsu
prices = (12, 5)
(subtotal, shipping) = prices
bill = add(subtotal, shipping)

test = Assertion(bill.eq_Int(17), "bill from pair")
```

### Constructor arguments

```text
Quote is a constructor that takes 2 arguments, but this call passes one argument.
```

```bosatsu
struct Quote(price: Int, fee: Int = 5)

quote = Quote(12)
```

A positional call needs every argument, including `fee`. Use
[record syntax](language_guide.html#structs) to take the default, or
write `Quote(12, 5)` to supply both fields explicitly.

```bosatsu
struct Quote(price: Int, fee: Int = 5)

quote = Quote { price: 12 }

test = Assertion(quote matches Quote(12, 5), "default fee")
```

## Patterns and recursion

### Non-total match

```text
non-total match, missing: Some(_)
```

```bosatsu
def credit(amount: Option[Int]) -> Int:
  match amount:
    case Some(n) if cmp_Int(n, 0) matches GT: n
    case None: 0
```

Try `Some(-1)`. It matches the pattern but fails the [guard](glossary.html#patterns-and-recursion).
The compiler still needs a result for that input. Handle the remaining
`Some` values with an unguarded case.

```bosatsu
def credit(amount: Option[Int]) -> Int:
  match amount:
    case Some(n) if cmp_Int(n, 0) matches GT: n
    case Some(_) | None: 0

test = Assertion(credit(Some(-1)).eq_Int(0), "negative credit")
```

If the missing case names a new variant such as `Express`, give it
[its own price](start.html#set-the-price). An [unconditional fallback](idiomatic_bosatsu.html#decide-whether-to-include-a-fallback)
would silently set the price of future variants too.

### Not lexicographically smaller

```text
recursive call to last is not lexicographically smaller on recur target (items).
```

```bosatsu
def last(items: List[Int]) -> Option[Int]:
  loop items:
    case []: None
    case [x]: Some(x)
    case [_, *_]: last(items)
```

`last([2, 5])` would call itself with `[2, 5]` again. Bind the tail
and pass it to the next call. For a single target, “smaller” here
means a shorter list. For [multiple targets](recursion.html#the-recur-form),
the first one that changes must decrease.

```bosatsu
def last(items: List[Int]) -> Option[Int]:
  loop items:
    case []: None
    case [x]: Some(x)
    case [_, *rest]: last(rest)

test = Assertion(last([2, 5]) matches Some(5), "last item")
```

If you started with `match items:`, the compiler reports
`invalid recursion`. The call to `last` gives the branch's result
directly, so use `loop`. If you write `recur` here, the default
check [asks for `loop`](language_recursion.html#recursive-functions)
because all the self-calls are in tail position.

### Tail position

```text
loop requires all recursive calls to total to be in tail position.
```

```bosatsu
def total(prices: List[Int]) -> Int:
  loop prices:
    case []: 0
    case [price, *rest]: price.add(total(rest))
```

The list gets shorter, but each call still has an addition waiting.
A `loop` must return the recursive call's result immediately. Move
the addition before the call and pass the running sum along.

```bosatsu
def total(prices: List[Int]) -> Int:
  def go(items, acc):
    loop items:
      case []: acc
      case [price, *rest]: go(rest, acc.add(price))

  go(prices, 0)

test = Assertion(total([12, 5]).eq_Int(17), "sum")
```

For this sum, `prices.foldl_List(0, add)` also works. Switching to
`recur` would leave one pending addition per item and could exhaust the
stack. Generally reserve direct non-tail recursion for depths at most
logarithmic in one argument. See [stack-safe alternatives with `Eval` and `Prog`](recursion.html#stack-space-and-termination).

## Package interfaces

If the compiler reports `Unknown package`, check the package name and
the [dependencies available to the build](dependencies.html#pin-and-fetch-the-library).
If it finds the package but cannot import a name, check the spelling
and the package's [export list](library.html#split-the-packages).
The next two errors arise when publishing a name from your own package.

### Unexported type

```text
export quote of type Quote has an unexported (private) type.
```

```bosatsu
export quote

struct Quote(price: Int)
quote = Quote(12)
```

Read the exported value's type. A client needs to be able to name
`Quote`. Export the type alone for an [opaque type](glossary.html#functions-and-types),
or `Quote()` if clients should also construct and match it.

```bosatsu
export Quote, quote

struct Quote(price: Int)
quote = Quote(12)

test = Assertion(quote matches Quote(12), "quoted price")
```

### Exposes mismatch

```text
declared `exposes` does not match the exported API.
```

After [splitting the delivery library](library.html#split-the-packages),
add `src/MyLib/Selection.bosatsu` in the same project.

```bosatsu
package MyLib/Selection

from MyLib/Delivery import Shipping
export selected

selected = Shipping
```

The inferred type of `selected` is `Delivery`. It comes from another
package, so that package is part of the public interface. Check the
compiler's `missing declarations` and put `exposes` after `export`.

```bosatsu
package MyLib/Selection

from MyLib/Delivery import Shipping
export selected
exposes MyLib/Delivery

selected = Shipping

test = Assertion(selected matches Shipping, "default delivery")
```

Run `./bosatsu check` and `./bosatsu test`. If clients only need an
integer, export a price such as `fee(Shipping)` instead. That keeps
`Delivery` internal to the implementation. For types from a separate
library, also [check the dependency's visibility](dependencies.html#decide-who-needs-the-dependency).
