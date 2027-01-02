# Bosatsu for Pythonistas

We admire the readability of Python's syntax. One of the reasons we
built Bosatsu was to make purely functional code easy to read for
people who already know Python.

A shop charges 5 for shipping and offers free pickup. How much does a
customer owe for two orders? Start with a frozen Python dataclass and a
list comprehension.

```python
from dataclasses import dataclass

@dataclass(frozen=True)
class Order:
    subtotal: int
    delivery: str

def price(order: Order) -> int:
    fee = 5 if order.delivery == "shipping" else 0
    return order.subtotal + fee

orders = [Order(12, "shipping"), Order(8, "pickup")]
bill = sum([price(order) for order in orders])
assert bill == 25
```

Change `"shipping"` to `"shiping"` in the first order. The assertion
fails because the bill drops to 20. We told the type checker to expect
a string, and the typo is a perfectly good string. In Python you could
use an `Enum` to spell out the choices. Let's do that in Bosatsu.

## Give delivery its own type

Paste this into the [browser compiler](https://johnynek.github.io/bosatsu/compiler/)
and click **evaluate**. You should get `25`.

```bosatsu
enum Delivery: Pickup, Shipping
struct Order(subtotal: Int, delivery: Delivery)

def price(order: Order) -> Int:
  Order(subtotal, delivery) = order
  match delivery:
    case Pickup: subtotal
    case Shipping: add(subtotal, 5)

orders = [Order(12, Shipping), Order(8, Pickup)]
prices = [price(order) for order in orders]
bill = prices.foldl_List(0, add)
```

Read `def price(order: Order) -> Int:` aloud. The function `price` takes
a value `order` of type `Order` and returns an `Int`. **Capitalization
is part of the syntax.** Names you bind to values, including functions
and parameters, start with a lowercase letter. Type names start with
a capital, so Python's `int` becomes `Int`. Constructors also start
with a capital, as in `Shipping` and `Order(12, Shipping)`.

- A `struct` groups fields like the dataclass. `Order(12, Shipping)`
  builds a value. The same shape on the left of `=` takes it apart,
  binding two local names. Bosatsu values are immutable.
- The `enum` lists every possible `Delivery`. Try spelling `Shipping`
  as `Shiping` in the order. The compiler flags the unknown name and
  suggests `Shipping`. Fix the spelling before continuing.
- The last expression of a block gives its result. Here the `match`
  supplies the price, and each `case` supplies a number. There's no
  `return` to write.

## What carries over from Python?

Indentation groups lines into blocks. Colons introduce those blocks,
`#` starts a comment, and you can use single or double quotes for a
string. Many short expressions look exactly the same.

| Python | Bosatsu |
|---|---|
| `def price(order: Order) -> int:` | `def price(order: Order) -> Int:` |
| `fee = 5` | `fee = 5` |
| `5 if shipped else 0` | `5 if shipped else 0` |
| `[price(o) for o in orders]` | `[price(o) for o in orders]` |
| `first, second = pair` | `(first, second) = pair` |
| `lambda n: n + 5` | `n -> add(n, 5)` |
| `f"Total: {bill}"` | `"Total: ${int_to_String(bill)}"` |
| `type Price = int` | `type Price = Int` |

Here are the differences to watch for as you read.

- **Types.** Python lets you run a function without checking its type
  hints. Bosatsu checks annotations and can often infer types you leave out.
  Both languages have a `type` keyword for aliases
  ([Python 3.12 and later](https://docs.python.org/3/reference/simple_stmts.html#the-type-statement)).
  In Bosatsu, `type Price = Int` gives `Int` another name. Use a
  `struct` if you need the compiler to distinguish a price from an
  ordinary integer.
- **Bindings.** `=` binds a name to a value. A later binding can
  shadow the name. It can't change the original value. To add an
  order to the front of a list, `[new_order, *orders]` builds a new
  list and leaves `orders` intact.
- **Branches.** Both languages use `if`, `elif` and `else`. In Python,
  the indented form is a statement. In Bosatsu, the whole block has a
  value, just like the one-line conditional. The condition must be a
  `Bool`. Where Python can test a list with `if orders:`, Bosatsu
  can test for a nonempty list with `if orders matches [_, *_]:`.
- **Strings.** Python [f-strings](https://docs.python.org/3/tutorial/inputoutput.html#formatted-string-literals)
  format values inside braces. In Bosatsu, `"Hello, ${name}"` expects
  `name` to be a `String`. For an integer, choose a conversion such
  as `int_to_String`. For a single `Char` use `"Initial: $.{letter}"`.

## Call a function with a dot

The call `prices.foldl_List(0, add)` looks like a Python method call.
Bosatsu has no instance methods. The dot passes the value on its left
as the **first argument** to an ordinary function in scope. That works
even for `price`, the function you just defined.

| With a dot | Ordinary call |
|---|---|
| `order.price()` | `price(order)` |
| `subtotal.add(5)` | `add(subtotal, 5)` |
| `prices.foldl_List(0, add)` | `foldl_List(prices, 0, add)` |

Try replacing the last two lines of the checkout with these.

```bosatsu
prices = [order.price() for order in orders]
bill = foldl_List(prices, 0, add)
```

The bill is still `25`. The parentheses in `order.price()` are empty
because `order` supplies the only argument. To read a field, use a
[record pattern](idiomatic_bosatsu.html#prefer-records-for-large-structs)
such as `Order { subtotal, ... } = order`.

Use the dot when it saves you from reading nested calls inside out.
For example, `order.price().add(5)` reads in the order you compute
`add(price(order), 5)`. See [how to keep calls shallow](idiomatic_bosatsu.html#keep-calls-shallow)
for longer chains and callbacks.

## Choose between `match` and a conditional

If you've used [`match` in Python 3.10 or later](https://docs.python.org/3/reference/compound_stmts.html#the-match-statement),
you'll recognize the indented `case` branches in `price`. Watch the
names. In Python, `case Shipping:` would capture the input in a new
name. To test an enum member you'd write something like
`case Delivery.SHIPPING:`. In Bosatsu, `case Shipping:` tests the
constructor directly. A lowercase pattern such as `case delivery:`
binds the input.

The original Python function also has a close translation. Replace
only the `price` definition in the browser and evaluate again.

```bosatsu
def price(order: Order):
  Order(subtotal, delivery) = order
  fee = 5 if delivery matches Shipping else 0
  subtotal.add(fee)
```

The bill is still `25`. The expression `delivery matches Shipping`
returns a `Bool`. The ternary expression chooses one of two fees.
The compiler infers the result type of `price`, so we left off `-> Int`.

Now add `Express` to the enum and change `Order(12, Shipping)` to
`Order(12, Express)`. The bill drops to `20`. Every delivery other than
`Shipping` gets the fallback fee. Use `matches Shipping` when the
question really is “Does this order use standard shipping?”

For pricing, we want someone to **choose a fee for every new option**.
Restore the first `price` definition and keep `Express`. The compiler
reports a missing case. Add `case Express: add(subtotal, 10)` under
the `Shipping` case and the bill becomes `30`.

## Read a fold like a running total

With the original orders, the comprehension produces `[17, 8]`.
Where Python uses `sum`, `foldl_List(0, add)` spells out the starting
value and the combining function. Start at `0`, compute `add(0, 17)`,
then `add(17, 8)`.
For an empty list, you get the starting value back.

Both `add` and [`foldl_List`](generated/core_alpha/Bosatsu/Predef.html#value-foldl-list)
come from `Bosatsu/Predef`, available in every package.

## Handle text from a customer

The checkout form still sends strings. Convert them to orders in one
place, so `price` can keep working with valid orders. Replace the editor
contents with this complete package. Look at `read_order` first.

@@snip [Orders.bosatsu](../../../examples/learn/Orders.bosatsu) { type=bosatsu }

`Option[Order]` has two possibilities. `Some(order)` carries a valid
order. `None` means we couldn't read one. Here `else` catches every
other string. A new delivery option should make us revisit `price`,
while an arbitrary string from a form should always have a fallback.

Click **test** for four passing checks, then **evaluate** for the bill.
The tests are a value of type `Test`. The browser evaluates the last
top-level value, `bill`, when you ask for the result.

Replace just the `bill = total(orders)` line with this block.

```bosatsu
result = (
  match read_order(12, "shiping"):
    case Some(order): Some(price(order))
    case None: None
)
```

Click **evaluate** again. The typo gives `None`. In that last block,
change `"shiping"` to `"shipping"` to get `Some(17)`. The evaluator
shows the field name too, printing `Some { v: 17 }`. Try `"pickup"`
for `Some { v: 12 }`. Free pickup and an unreadable order now have
different results.

## The Zen of Python in Bosatsu

Two lines from Tim Peters' [Zen of Python (PEP 20)](https://peps.python.org/pep-0020/)
capture what we like about Python's syntax.

> Beautiful is better than ugly.

> Simple is better than complex.

The comprehension in the checkout reads the same in both languages.
Even the exhaustive version of `price` fits in five short lines.
But what makes code simple to read once the shop grows? Consider how
you choose a branch, name an operation, or decide which details a
package should share.

### One obvious way?

You can ask whether the shop accepts a label in several ways.
Replace the last `bill = total(orders)` line of the original `Orders.bosatsu`
with the following block.

```bosatsu
order = read_order(12, "shipping")

long_form = match order:
  case Some(_): True
  case None: False

short_form = order matches Some(_)
answer = (long_form, short_form)
```

Both answers are `True`. Try `"shiping"` and both become `False`.
Here `matches` says exactly what we want to know. In the previous
example we needed to **extract** the order to pass it to `price`.
There, `match` with `case Some(order)` gave us a name for it.

The Zen also cautions against guessing or letting errors pass silently.
`read_order` returns `None` for an unknown label so the caller can ask
the customer to try again. In `price`, listing every case makes a
missing fee a compile error. The tests still matter because `50` and
`5` are both valid integers.

### Make operations explicit

**“Explicit is better than implicit.”** Which orders count as equal?
Two orders might have the same price but different delivery methods.
Bosatsu has no universal `==`, `str` or `repr`. You choose what to
compare and how to display it.

Replace the editor contents with this example and click **evaluate**.

```bosatsu
type Price = Int

operator + = add
operator == = eq_Int

def display(amount: Price) -> String:
  if amount == 0: "free"
  elif amount == 1: "1 credit"
  else: "${int_to_String(amount)} credits"

bill = [12 + 5, 8].foldl_List(0, operator +)
labels = [display(n) for n in [0, 1, bill]]
```

You get `['free', '1 credit', '25 credits']`. Each branch of the
`if`/`elif`/`else` produces a `String`. Use this form when you have a
sequence of questions to ask, such as whether a number is zero or one.

- `operator == = eq_Int` gives integer equality an infix name.
  `amount == 0` now means `eq_Int(amount, 0)`. To compare orders by
  price you could write `eq_Int(price(first), price(second))`.
- `operator + = add` lets us write `12 + 5`. An operator is an ordinary
  function value, so we can also pass `operator +` to `foldl_List`.
- The browser shows values for debugging. The `display` function
  decides what a customer should see, including the word `free`.

### Read the cost of recursion

A Python `def` can call itself without any special syntax. In
Bosatsu, look for `loop` or `recur` belonging to that `def`.

- Neither appears in `price`. You know it can't call itself without
  having to read every branch of the `match`.
- `loop` requires every self-call to be the last step in its branch.
  It uses constant stack space for those calls.
- `recur` tells you to look for work left after a self-call. Each
  pending operation can consume stack space. If you move all that
  work before the call, [the default check asks for `loop`](language_recursion.html#recursive-functions).

[Compare two ways to sum the same prices](already_functional.html#show-what-gets-smaller)
or see how [`Eval` and `Prog` handle deeper recursion](recursion.html#stack-space-and-termination).

### Make the public interface explicit

Other packages can only import names that `Shop/Orders` exports.
By default, all its definitions are private.
To try this part locally, use a [quickstart project](getting_started.html).
Create `src/Shop/` and save the [original `Orders.bosatsu`](#handle-text-from-a-customer)
there. Put this line below `package Shop/Orders`.

```bosatsu
export (Order, read_order, price)
```

Exporting `Order` lets callers name the type. They can get an order
from `read_order` and pass it to `price`. Only this package can construct
an `Order` directly or take it apart. That leaves us free to change
its fields. To let callers build `Order(12, Shipping)` themselves,
export `Order()` and `Delivery()` to include the constructors.

Now save this second file as `src/Shop/Receipts.bosatsu`.

```bosatsu
package Shop/Receipts

from Shop/Orders import Order, price
export receipt
exposes Shop/Orders

def receipt(order: Order) -> String:
  "Total: ${int_to_String(price(order))}"
```

Run `./bosatsu check`. Then remove `exposes Shop/Orders` and check
again. The compiler points to `receipt` because its public signature
contains `Order`. Put the line back to fix it.

`import` tells you which names the implementation uses. `export` tells
you which names clients can use. `exposes` names dependencies visible
in the public interface. If the shop only exported a `String` containing
today's total, it could still use `price` internally and keep the
dependency on `Shop/Orders` private. [Try this across libraries](dependencies.html).

### Why purity is practical

**“Although practicality beats purity.”** Bosatsu takes a different
view here. Purity is a practical way to make code easier to combine.

Suppose two functions share the same list of orders. In Python, even a
list of frozen dataclasses can change. If one function calls `orders.pop()`,
the other sees a shorter list. Bosatsu's immutable lists rule out this
bug. You can pass the list to a new pricing function without first
reading its implementation to check whether you need a defensive copy.

Termination lets you trust a function's result type. Imagine a function with the
signature `def cast[a, b](value: a) -> b`. The caller could choose
`Order` for `a` and any unrelated type for `b`. How could the function
produce a value of whatever type the caller picks? In a language that
permits it, a body that loops forever can satisfy the type checker
without ever producing a result.

Bosatsu checks every function for termination. A function can't
throw an exception either. This rules out that universal cast and
any value of type `forall a. a` (a value of every possible type).
[The same rules apply to your dependencies](why_bosatsu.html#how-does-bosatsu-compare-),
including the libraries they depend on.

Effects are explicit too. Calling `println` builds a
[`Prog`](language_testing.html#purity-effects-and-prog) that describes
what to print. The runtime performs the work. A program can still wait
for input indefinitely. For a quick look at the data in the browser,
replace the final line of the original `Orders.bosatsu` with
`preview = orders` and click **evaluate**.

Continue with the [Language Guide](language_guide.html) or try the
[functional programming tour](already_functional.html) to see how
functions and recursion lead to the same checkout.
