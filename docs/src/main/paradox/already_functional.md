# Already Functional?

If you know Haskell, Scala or OCaml, you'll recognize the algebraic data
types and folds. The biggest difference is **totality**. A well-typed
pure function must return, given enough resources. There's no bottom
to inhabit an arbitrary type, so you can't implement
[`forall a, b. a -> b`](language_types.html#function-types) by throwing
an exception or recursing forever.

Bosatsu functions have fixed arity, recursive calls must make provable
progress, and `<-` works with ordinary higher-order functions.
Bosatsu also supports [universal and existential types](#who-chooses-the-type-)
and [higher-kinded types](#monad). You can use them to
[pass type class dictionaries](#pass-type-class-dictionaries) explicitly.
See [type soundness and System F](language_types.html#type-soundness-and-system-f)
for the theory and the status of the Lean proofs.

Open the [browser compiler](https://johnynek.github.io/bosatsu/compiler/).
Replace the editor contents for each example and click **evaluate**
to see the last binding and its type.

## Pass a function

A shop adds 5 to each order it ships. For now, ship both orders.

```bosatsu
shipped = n -> add(n, 5)
prices = [12, 8].map_List(shipped)
bill = prices.foldl_List(0, add)
```

The result is `30`. Notice the two different uses of `add`.

- `map_List` needs a unary function. `add` has type `(Int, Int) -> Int`,
  so `add(5)` would be missing an argument. Write the lambda explicitly.
  The call to `add` lets the compiler infer `Int -> Int` for `shipped`.
- `foldl_List` takes a binary step, so you can pass `add` directly.
  A function taking **one pair**, `((x, y)) -> add(x, y)`, has the
  wrong arity here, as does the curried `x -> y -> add(x, y)`.

The dot just puts the first argument on the left.
`prices.foldl_List(0, add)` calls `foldl_List(prices, 0, add)`.
[`Bosatsu/Predef`](generated/core_alpha/Bosatsu/Predef.html) supplies
all three functions. The name resolves in scope, with no method lookup
on the list.

## Read `<-` as a final argument

Here is the mapping step with the lambda body on its own line.

```bosatsu
prices = (
  n <- [12, 8].map_List()
  add(n, 5)
)
```

The result is `[17, 13]`. First expand the dot, then pass the rest of
the block as the last argument. You get
`map_List([12, 8], n -> add(n, 5))`. The parentheses group the block,
and `n` names one element at a time.

If this looks like `do` notation or a Scala `for` expression, look at the
function to the right of `<-`. Here `map_List` collects one result per
element. With `flat_map_List` the body would have to produce a list,
and the function would concatenate the results. The [same syntax](language_functions.html#left-apply-syntax)
works for both. See [how to keep calls shallow](idiomatic_bosatsu.html#keep-calls-shallow)
for an example with two nested callbacks.

## Show what gets smaller

The second customer opts for free pickup, so the prices are now
`[17, 8]`. To see what Bosatsu checks, write the sum two ways.

```bosatsu
def sum_loop(xs: List[Int], acc: Int) -> Int:
  loop xs:
    case []: acc
    case [x, *rest]: sum_loop(rest, add(acc, x))

def sum_recur(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [x, *rest]: add(x, sum_recur(rest))

prices = [17, 8]
sums = (sum_loop(prices, 0), sum_recur(prices))
```

Both sums are `25`. The signatures make the types explicit. In each
nonempty case, `rest` is the tail of `xs`, one element shorter. The
accumulator can grow because the compiler checks progress on `xs`.

- `loop` requires self-calls in tail position. The addition finishes
  before the call, so each iteration can reuse the same stack frame.
- `recur` permits work after a self-call. Here each pending `add`
  needs the result of `sum_recur(rest)`.
- Use `match` for ordinary case analysis with no self-call.

Try changing `sum_recur(rest)` to `sum_recur([x, *rest])`. The argument
has the right type, but you've rebuilt the entire input. The compiler
reports that the argument isn't smaller.

The compiler also checks coverage when a pattern searches a list.
Try [splitting a queue at the first pickup or shipment](language_patterns.html#split-a-list-at-the-first-match)
with `[*before, PickedUp(code) | Shipped(code), *after]`. Both
captures can have any length. You can even [match on the length of
a string inside a constructor](language_patterns.html#check-every-length-of-a-string).

## Budget for stack space

Both original functions terminate, but the call stack is finite.
`sum_recur` can leave one addition waiting per list element. On a long
list it can overflow the stack. **Use `sum_loop` or `foldl_List` for
this sum.** Both use constant stack space.

As a rule of thumb, use `recur` for direct non-tail calls only when
the maximum depth is at most logarithmic in the size of one argument.
A traversal of a balanced binary tree can visit all `n` nodes
while keeping only `O(log n)` calls active. A skewed tree can go `n`
levels deep.

For deeper recursion that doesn't fit a loop, you can often defer
pure calls with `Bosatsu/Eval` or sequence effectful steps with
`Bosatsu/Prog`. [See how to keep the call stack bounded](recursion.html#stack-space-and-termination).

## Who chooses the type?

Suppose a receipt lists a delivery method and a price. We want to
keep each value with a function that knows how to print it.

```bosatsu
struct Line(item: exists a. (a, a -> String))

def line[a](value: a, show: a -> String) -> Line:
  Line((value, show))

def render(line_item: Line) -> String:
  Line((value, show)) = line_item
  show(value)

receipt = [line("pickup", s -> s), line(25, int_to_String)]
labels = receipt.map_List(render)
```

The result is `["pickup", "25"]`. Follow the type `a` through the example.

- **Universal** (`forall`). The type of `line` is
  `forall a. (a, a -> String) -> Line`. The caller chooses `String`
  for the first call and `Int` for the second.
- **Existential** ([`exists`](language_types.html#existential-types)).
  The producer of each `Line` chooses the hidden type. When `render`
  unpacks the pair, it knows that `show` accepts `value`. That's
  enough to print every line without inspecting its type at runtime.

## Pass type class dictionaries

Bosatsu has no built-in type classes or implicit instance search.
We [prefer simplicity](design.html#literal-source-over-hidden-flow)
and want anyone who reads Python to be able to follow a call and see
which implementation it uses.

[Zafu](https://github.com/johnynek/zafu/tree/main/src/Zafu/Abstract)
uses the pattern `struct Typeclass[t](...)`. Each instance is an ordinary
value, often called a **dictionary**, that holds the operations for
`t`. Pass it as an argument wherever you'd write a type class constraint.
Here are two small, self-contained versions you can run in the browser.

### Monoid

A monoid gives us an identity value and an associative operation.
Those are exactly the two arguments we supplied to `foldl_List` above.
Suppose a shirt comes in two sizes and three colors. How many menu
entries do we need, and how many different shirts can we sell?

```bosatsu
struct Monoid[a](empty: a, combine: (a, a) -> a)

def combine_map_all(inst: Monoid[a], items: List[b], fn: b -> a) -> a:
  Monoid(empty, combine) = inst
  items.foldl_List(empty, (acc, item) -> combine(acc, fn(item)))

def combine_all(inst: Monoid[a], items: List[a]) -> a:
  inst.combine_map_all(items, item -> item)

plus = Monoid(0, add)
times = Monoid(1, mul)
menus = [["S", "L"], ["red", "blue", "green"]]
counts = menus.map_List(length_List)
results = (
  plus.combine_all(counts),
  times.combine_all(counts),
  times.combine_map_all(menus, length_List),
)
```

The result is `(5, 6, 6)`. Both dictionaries have type `Monoid[Int]`.
Passing `plus` counts menu entries. Passing `times` counts combinations.
The last call computes the same product without building the intermediate
list `[2, 3]`, like Haskell's `foldMap`. Try `menus = []` to see why
the sum starts at `0` and the product starts at `1`.

[Zafu's Monoid](https://github.com/johnynek/zafu/blob/main/src/Zafu/Abstract/Monoid.bosatsu)
keeps the operation in a reusable `Semigroup[a]` and tests the identity
and associativity laws. The types alone can't check those laws.

### Monad

A `Monad` instance works for a whole type constructor such as `List`
or `Option`. The [higher-kinded parameter](language_types.html#kinds-and-variance-annotations)
`f: * -> *` takes a value type like `Int` to a value type like
`List[Int]`. Each `forall` inside the struct lets the caller choose
fresh element types on each use of that field.

```bosatsu
struct Monad[f: * -> *](
  pure: forall a. a -> f[a],
  flat_map: forall a, b. (f[a], a -> f[b]) -> f[b],
)

def map[f: * -> *, a, b](fa: f[a], inst: Monad[f], fn: a -> b) -> f[b]:
  Monad(pure, flat_map) = inst
  x <- flat_map(fa)
  pure(fn(x))

def flatten[f: * -> *, a](ffa: f[f[a]], inst: Monad[f]) -> f[a]:
  Monad(_, flat_map) = inst
  flat_map(ffa, x -> x)

def bind_option(opt: Option[a], fn: a -> Option[b]) -> Option[b]:
  match opt:
    case None: None
    case Some(x): fn(x)

lists: Monad[List] = Monad(x -> [x], flat_map_List)
options: Monad[Option] = Monad(Some, bind_option)
shipped = n -> add(n, 5)
results = (
  [[12], [8]].flatten(lists).map(lists, shipped),
  string_to_Int("12").map(options, shipped),
  string_to_Int("oops").map(options, shipped),
)
```

The result is `([17, 13], Some(17), None)`. In `map`, the `<-` passes
`x -> pure(fn(x))` to the dictionary's `flat_map`. For a list this
runs once per price. For `None` it never runs. In `flatten` the inner
value already has type `f[a]`, so the callback just returns it.

[Zafu's Monad](https://github.com/johnynek/zafu/blob/main/src/Zafu/Abstract/Monad.bosatsu)
gets `pure` from an [Applicative](https://github.com/johnynek/zafu/blob/main/src/Zafu/Abstract/Applicative.bosatsu)
dictionary and also supports bounded iteration.

## Put the checkout together

Replace the editor contents with this package. `Order` is a product
with a single constructor, so `price` can unpack it with a binding.
`Delivery` is a sum, so `price` has a branch for each constructor.
`read_order` handles arbitrary input strings with `Option[Order]`.

@@snip [Orders.bosatsu](../../../examples/learn/Orders.bosatsu) { type=bosatsu }

Click **evaluate** for `25` and **test** for four passing checks.
The comprehension in `total` does the same mapping as
`orders.map_List(price)`. Try combining the map and fold into a
single traversal. Replace the body of `total` with this line and
rerun the tests.

```bosatsu
  orders.foldl_List(0, (acc, order) -> add(acc, price(order)))
```

One more rule matters as you experiment. The compiler checks that
[each top-level binding is used](language_packages.html#value-usage-requirements).
Here `tests` and `bill` are separate roots. The test runner finds the
`Test` value, and the evaluator selects the final binding. A library
can also [export names](library.html#split-the-packages) for other packages.

## Where effects run

To print a bill, keep `total` pure and use its result to construct a
[`Prog[err, a]`](generated/core_alpha/Bosatsu/Prog.html#type-prog).
This value describes a computation that can fail with `err` or succeed
with `a`. You can build the description in a terminating function even
when running it might wait for input indefinitely.

In a project with the core library, `_ <- println("paid").await()`
followed by `pure(0)` expands to `await(println("paid"), _ -> pure(0))`.
[`await`](generated/core_alpha/Bosatsu/Prog.html#value-await) is the
`Prog` name for Scala's `flatMap` or Haskell's `>>=` (bind). Read
`p.await(f)` as `p.flatMap(f)` or `p >>= f`. When `p` succeeds, its
result goes to `f`, which returns the next program. If `p` fails, the
error propagates and `f` is skipped. The `<-` syntax supplies the
continuation, just as it did for `map_List`.

[`Main`](generated/core_alpha/Bosatsu/Prog.html#type-main) wraps a
function from command-line arguments to a program that returns an
integer exit code. The [shop's command-line example](bazel.html#connect-source-files-and-targets)
uses `show_error` to handle I/O errors with exit code 1 before handing
the program to the runtime.

Continue with the [Language Guide](language_guide.html) for the type
system and syntax, or [Bosatsu for Pythonistas](pythonistas.html) for
a different route to the checkout.
