# Functions and calls

The calls `add(x, y)` and `x.add(y)` use the same function. The
second spelling makes it easy to read a sequence of calls from left
to right.

## Functions

The last expression in a `def` gives its result. A lambda is an
expression that creates a function. These two definitions of
`add_with_three` compute the same result.

```bosatsu
def add_with_three(x, y):
  x.add(y).add(3)
```

```bosatsu
add_with_three = (x, y) -> x.add(y).add(3)
```

Bosatsu has 32 function arities (`Fn1` through `Fn32`). The number of
arguments is part of the [function type](language_types.html#function-types).
To return a function, write a lambda explicitly.

These four functions all add two integers. Compare how you supply
the arguments.

```bosatsu
package Demo/Calls

inc = x -> add(x, 1)
add2 = (x, y) -> add(x, y)
add_curried = x -> y -> add(x, y)
add_tuple = ((x, y)) -> add(x, y)

tests = TestSuite("addition", [
  Assertion(inc(2).eq_Int(3), "one argument"),
  Assertion(add2(2, 1).eq_Int(3), "two arguments"),
  Assertion(add_curried(2)(1).eq_Int(3), "one at a time"),
  Assertion(add_tuple((2, 1)).eq_Int(3), "one tuple"),
])
```

`inc` fixes one argument at `1`. Both `inc` and `add_curried` are
`Fn1`, but `add_curried(2)` returns another `Fn1`. The extra pair of
parentheses in `((x, y)) -> ...` makes `add_tuple` a `Fn1` that
takes a tuple. Without them, `add2` takes two arguments (`Fn2`).

### Calls without arguments

Empty parentheses in a definition or call stand for the unit value, `()`.

```bosatsu
def later():
  compute()

value = later()
```

Writing the argument explicitly gives the same definition and call.

```bosatsu
def later(()):
  compute()

value = later(())
```

The corresponding function type is still written as `() -> a`.

Function parameters are patterns, so you can take a tuple apart directly.

```bosatsu
def fst((a, _)): a
sum = ((x, y)) -> add(x, y)
```

### Scope difference for defs

The name of a `def` is in scope in its own body. You cannot shadow
it there. A self-call requires [`loop` or `recur`](language_recursion.html)
for that definition. If you see neither, you know the function
doesn't call itself.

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

Use the `operator` prefix to name a function that you can call
between its two arguments.

```bosatsu
def operator +(a, b): a.add(b)
operator == = eq_Int

x = 1 + 2
y = 1 == 1
```

You can also import a function under an operator name.

```bosatsu
from Bosatsu/Predef import add as operator +
```

#### Operator precedence

The spelling at the call site determines how an expression groups.
The function you bind to that spelling determines what it computes.
For example, with `operator / = div`, `3 * 5 / 2` groups as `(3 * 5) / 2`
and gives the integer `7`.

Each row binds more tightly than the rows below it. Operators on the
same row group to the left, so `a / b / c` means `(a / b) / c`.
Powers, shifts and comparisons require parentheses when chained.

```text
**                               power
* / // %                         multiplication, division and remainder
+ -                              addition and subtraction
<< >>                            shifts
&                                bitwise AND
^                                bitwise XOR
|                                bitwise OR
< <= > >= == != === =!= /= =/=   comparisons
&&                               logical AND
||                               logical OR
```

These levels follow [Python's binary operator precedence](https://docs.python.org/3/reference/expressions.html#operator-precedence),
with `&&` and `||` in the positions of `and` and `or`. Bosatsu also gives
`===`, `=!=`, `/=` and `=/=` comparison precedence. For example,
`a + b === c && d /= e` means `((a + b) === c) && (d /= e)`.
All operators are ordinary two-argument functions. You still need to
define or import each spelling, and `&&` and `||` have no special
short-circuit behavior.

Like multiplication before addition, AND binds more tightly than OR.
Both `a | b & c` and `a || b && c` group the last two operands first.
Bitwise operations also bind more tightly than comparisons, so
`flags & mask == mask` means `(flags & mask) == mask`.

Calls bind more tightly than infix operators, and the conditional
`x if condition else y` binds more loosely.

#### When parentheses are required

- **Shifts.** Write `(a << b) << c` or `a << (b << c)`, even when the
  direction stays the same. Also group a [shift next to arithmetic](compiler_errors.html#shifts-and-arithmetic)
  on either side, including powers. For example, `(1 << 3) - 1` gives
  `7` and `1 << (3 - 1)` gives `4` with integer shifts and subtraction.
  A looser operator separates shifts, so `a << b == c >> d` is valid.
- **Powers.** Choose `(a ** b) ** c` or `a ** (b ** c)`. For a
  [negative literal](compiler_errors.html#negative-power-base), write
  `(-2) ** 2` to square the negative number or `sub(0, 2 ** 2)` to
  negate the integer result. A negative exponent such as `x ** -2`
  needs no extra grouping.
- **Comparisons.** Bosatsu rejects `low < x < high` and `a === b === c`.
  To check two bounds, write `low < x && x < high`. To compare a
  comparison's result with another value, write `(x < y) == flag`.

#### Custom operators

You can wrap a spelling from the table in angle brackets or vertical
bars, or append a dot. The new name inherits the same precedence and
parenthesis requirements. For example, `a <**> b **. c` needs grouping.
Each name has its own binding, so you can mix families.

```bosatsu
package Demo/Operators

operator <+> = add
operator |*| = mul
operator === = eq_Int
operator +. = addf
operator *. = mulf

tests = TestSuite("operator families", [
  Assertion(2 <+> 3 |*| 4 === 14, "multiply first"),
  Assertion(eq_Float64(2.0 +. 3.0 *. 4.0, 14.0), "floating point")
])
```

Only one decoration applies. Names such as `<+>.`, `.+` and `++` have
no assigned precedence. Put spaces around operators, especially before
an operand that starts with punctuation. For example, `1+.2` uses the
operator `+.` with `2`, while `1 + .2` uses `+` with the literal `.2`.

You can repeat any operator with no assigned precedence.
`a >>= b >>= c` means `(a >>= b) >>= c`. To mix it with a different
operator, [use parentheses](compiler_errors.html#ambiguous-operators)
to choose between `(a >>= b) + c` and `a >>= (b + c)`.

#### One-sided angles

You can also put a single `<` before an operator from the table or a
single `>` after it. For example, `<+` and `+>` group like `+`, and
`<*` and `*>` group like `*`. The table and full wrappers take priority.
The shifts `<<` and `>>` keep their usual rules, and `<-` and `->`
remain reserved.

Within a chain at the same precedence, put every `op>` before every
`<op`. For example, `open *> value <* close` groups as
`(open *> value) <* close`. In the other direction, choose explicitly
between `(a <* b) *> c` and `a <* (b *> c)`.

This rule applies even with other operators in between. In
`a <+ b * c +> d`, the multiplication binds first and you still need
parentheses to group `<+` and `+>`. A looser operator starts a new chain,
so `a <* b + c *> d` means `(a <* b) + (c *> d)`.

For applicative expressions, `<$>` has the same precedence as `<*>`,
`<*` and `*>`. All four group to the left. For example,
`f <$> x <*> y <* end` means `((f <$> x) <*> y) <* end`.
The spelling `<**>` still groups like `**`.

## Left-apply syntax

Left-apply (`<-`) is syntax for continuation-style bindings inside blocks.

A line `pat <- expr` turns the rest of the block into a lambda
(`pat -> ...`) and passes it as the last argument of the outermost call.

| Left-apply | Expanded call |
| --- | --- |
| `p <- foo(a, b)` | `foo(a, b, p -> ...)` |
| `p <- foo(a)(b)` | `foo(a)(b, p -> ...)` |
| `p <- x.await()` | `await(x, p -> ...)` |
| `p <- x.await().map(f)` | `map(await(x), f, p -> ...)` |

This is the Bosatsu form of await-style code, monadic-do notation, and Scala
for-comprehensions.

For example, sequence two [programs](language_testing.html#purity-effects-and-prog) with `await`.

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

For lists, `flat_map_List` concatenates the results of the continuation.
Here `pair_sums` is `[2, 12, 4, 14, 6, 16]`.

```bosatsu
pair_sums = (
  x <- [1, 2, 3].flat_map_List()
  y <- [x, x.add(10)].flat_map_List()
  [add(x, y)]
)
```

For `Option`, `if_Some` runs the continuation only when a value is
present. If either input is `None`, the result is `None`.

```bosatsu
from Bosatsu/Option import if_Some

sum_if_both_some = (oa: Option[Int], ob: Option[Int]) -> (
  a <- oa.if_Some()
  b <- ob.if_Some()
  Some(add(a, b))
)
```
