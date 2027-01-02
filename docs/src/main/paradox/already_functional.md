# Already Functional?

Suppose a library offers `first: forall a. List[a] -> a`. What does
`first([])` return? In the Haskell 2010 Prelude,
[`head`](https://www.haskell.org/onlinereport/haskell2010/haskellch9.html)
has type `[a] -> a`. It's pure, and it's partial. Evaluating
`head []` raises an error.

**In Bosatsu you can't implement that signature.** The caller chooses
`a`. On an empty list you have no `a` to return. Leaving out the empty
case is a compile error. You can't throw, cast some other value to `a`
or keep calling `first([])` forever. You can
[return `Option[a]`](faq.html#what-does-totality-buy-me-) or require a
nonempty list.

Purity and totality apply to **every function**. There's no escape
hatch for the empty case, even in a private helper several libraries
away. See [how the rules compare across languages](why_bosatsu.html#how-does-bosatsu-compare-)
and [what the guarantees assume](faq.html#can-well-typed-code-crash-).

We'll build a checkout using familiar folds. Watch for
[how Bosatsu marks recursion](#show-what-gets-smaller), who chooses
the type in [`forall` and `exists`](#who-chooses-the-type-) and how
to [pass type class dictionaries](#pass-type-class-dictionaries)
explicitly. The [type system guide](language_types.html#type-soundness-and-system-f)
covers System F and the status of the Lean proofs.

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
`[17, 8]`. Here are two ways to sum them. **Before reading the
`case` branches, can you tell which sum uses constant stack space?**

```bosatsu
def sum_left(xs: List[Int], acc: Int) -> Int:
  loop xs:
    case []: acc
    case [x, *rest]: sum_left(rest, add(acc, x))

def sum_right(xs: List[Int]) -> Int:
  recur xs:
    case []: 0
    case [x, *rest]: add(x, sum_right(rest))

prices = [17, 8]
sums = (sum_left(prices, 0), sum_right(prices))
```

Both sums are `25`. Look at the line after each `def`.

- `loop xs:` means every self-call is in tail position. `sum_left`
  finishes `add(acc, x)` before the call. The compiler turns the calls
  into a loop that uses constant stack space.
- `recur xs:` tells you to look for work that waits for a recursive
  result. Here `add` needs the result of `sum_right(rest)`.
- A `def` with neither form can't call itself. An ordinary `match`
  only chooses a branch.

Both forms name `xs` as the argument to check for progress.
`rest` is one element shorter, so the accumulator can grow.
Try these edits one at a time, undoing each before the next.

| Edit | What the compiler catches |
|---|---|
| Change `loop xs:` to `match xs:`. | The self-call is now illegal, even though `rest` is smaller. |
| Change `recur xs:` to `loop xs:`. | The pending `add` breaks the constant-stack guarantee. |
| Change `loop xs:` to `recur xs:`. | Every self-call is a tail call. The default check requires `loop`. |
| Pass `xs` in place of `rest` in `sum_left`. | The call is still in tail position but makes no progress. |

That third check matters when you refactor. If you move the last
pending addition into an accumulator, the compiler asks you to record
the stronger guarantee. From then on, putting work after the call
breaks the build. See [which checks can be relaxed](language_recursion.html#recursive-functions).

### What if I forget to mark a loop?

What's unusual is that Bosatsu requires the distinction even if
the author never thought about stack space.

In Scala, [`@tailrec`](https://www.scala-lang.org/api/3.x/scala/annotation/tailrec.html)
makes compilation fail if the compiler can't turn the method into a
loop. Leave it off and both versions of the sum can compile.
A reviewer has to read the body to find self-calls and work out
whether each one is in tail position.

OCaml's [`let rec`](https://ocaml.org/manual/5.3/expr.html) makes
recursive bindings visible. It says nothing about stack use. Put
[`[@tailcall]`](https://ocaml.org/manual/5.3/attributes.html#ss:builtin-attributes) on a call
to get a warning if it isn't optimized as a tail call.

Haskell needs no recursion marker at all. Compare the definitions of `foldl` and
`foldr` in the [Prelude](https://www.haskell.org/onlinereport/haskell2010/haskellch9.html).

Clojure uses [`loop` and `recur`](https://clojure.org/reference/special_forms#recur)
together. Its `recur` jumps back in tail position. An ordinary
self-call is still possible. In Bosatsu, `loop` and `recur` are
alternatives. Both require the compiler to prove termination.

## Budget for stack space

Both original functions terminate, but the call stack is finite.
`sum_right` can leave one addition waiting per list element. On a long
list it can overflow the stack. **Use `sum_left` or `foldl_List` for
this sum.** Both use constant stack space.

As a rule of thumb, use `recur` for direct non-tail calls only when
the maximum depth is at most logarithmic in the size of one argument.
A traversal of a balanced binary tree can visit all `n` nodes
while keeping only `O(log n)` calls active. A skewed tree can go `n`
levels deep.

For deeper recursion that doesn't fit a loop, you can often defer
calls with `Bosatsu/Eval` or sequence effectful steps with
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

The compiler also checks coverage when a pattern searches a list.
Try [splitting a queue at the first pickup or shipment](language_patterns.html#split-a-list-at-the-first-match)
with `[*before, PickedUp(code) | Shipped(code), *after]`. Both
captures can have any length. You can even [match on the length of
a string inside a constructor](language_patterns.html#check-every-length-of-a-string).

## Where effects run

To print the bill, use `total` to compute a number and pass its
string representation to `println`. That builds a [`Prog[err, a]`](generated/core_alpha/Bosatsu/Prog.html#type-prog).
Both calls are pure and both terminate. Only the runtime can run the
program. It can fail with `err`, succeed with `a` or wait indefinitely.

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
