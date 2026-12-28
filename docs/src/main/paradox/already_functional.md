# Already Functional?

If you know Haskell, Scala or OCaml, you'll recognize the algebraic data
types and folds. Three details change how you write the code. Functions
have fixed arity, recursive calls must make provable progress, and `<-`
works with ordinary higher-order functions.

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
and the function would concatenate the results. The [same syntax](language_guide.html#left-apply-syntax)
works for both.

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
  before the call.
- Use `recur` when work remains after a self-call. Here `add` still
  needs the result of `sum_recur(rest)`.
- Use `match` for ordinary case analysis with no self-call.

Try changing `sum_recur(rest)` to `sum_recur([x, *rest])`. The argument
has the right type, but you've rebuilt the entire input. The compiler
reports that the argument isn't smaller.
[Recursion in Bosatsu](recursion.html) covers trees, integers and
algorithms where the decreasing argument takes more thought.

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
[each top-level binding is used](language_guide.html#value-usage-requirements).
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
Just as with `map_List`, the function decides what to do with the
continuation. [`await`](generated/core_alpha/Bosatsu/Prog.html#value-await)
sequences the next step on success.

[`Main`](generated/core_alpha/Bosatsu/Prog.html#type-main) wraps a
function from command-line arguments to a program that returns an
integer exit code. The [shop's command-line example](bazel.html#connect-source-files-and-targets)
uses `show_error` to handle I/O errors with exit code 1 before handing
the program to the runtime.

Continue with the [Language Guide](language_guide.html) for the type
system and syntax, or [Bosatsu for Pythonistas](pythonistas.html) for
a different route to the checkout.
