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

The name of a `def` is in scope in its own body. You can call it
[recursively](language_recursion.html) under `loop` or `recur`.
You cannot shadow the function's own name in its body.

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
