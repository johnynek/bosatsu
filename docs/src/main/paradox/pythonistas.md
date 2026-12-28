# Bosatsu for Pythonistas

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

- A `struct` groups fields like the dataclass. `Order(12, Shipping)`
  builds a value. The same shape on the left of `=` takes it apart,
  binding two local names. Bosatsu values are immutable.
- The `enum` lists every possible `Delivery`. Try spelling `Shipping`
  as `Shiping` in the order. The compiler flags the unknown name and
  suggests `Shipping`.
- The last expression of a block gives its result. Here the `match`
  supplies the price, and each `case` supplies a number. There's no
  `return` to write.

Fix the spelling and add `Express` to the enum. Even before anyone orders
express delivery, the compiler asks you to handle it in `price`.
Add `case Express: add(subtotal, 10)` below the `Shipping` case and
evaluate again. The original bill should still be 25.

## Read a fold like a running total

The comprehension produces `[17, 8]`. Where Python uses `sum`,
`foldl_List(0, add)` spells out the starting value and the combining
function. Start at `0`, compute `add(0, 17)`, then `add(17, 8)`.
For an empty list, you get the starting value back.

The dot passes the list as the first argument.
`prices.foldl_List(0, add)` means `foldl_List(prices, 0, add)`.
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

How much of Tim Peters' [Zen of Python (PEP 20)](https://peps.python.org/pep-0020/)
survives the move to Bosatsu?

- **“Readability counts.”** Indentation still tells you which lines
  belong together. You can read the comprehension almost word for word
  in either language.
- **“Explicit is better than implicit.”** `Option[Order]` puts possible
  failure in the signature. The compiler can still infer the type of
  `orders` from the values, so you can leave out a repeated annotation.
- **“Errors should never pass silently.”** Forgetting a variant of
  `Delivery` stops compilation. Charging the wrong amount is still a
  perfectly valid integer calculation. That's why we tested the bill.
- **Resist guessing.** The original `else 0` guessed that any unknown
  delivery meant pickup. Returning `None` lets the caller decide
  whether to ask the customer to try again or reject the order.
- **Namespaces matter.** `Shop/Orders` names a package. To share `price`
  with another package, [export it and import it by name](library.html#split-the-packages).
  You can see where a function comes from even when you call it with a dot.

Python's ideal of one obvious way to do something takes a little
judgment here. You can test for `Some` with either `match` or `matches`.
Use `match` when you need the order inside `Some`, and `matches` when
you just want a yes or no, as in the tests.

**“Although practicality beats purity.”** In Python you could add
`print(order)` inside `price` to debug it. In Bosatsu, calling `println`
builds a [`Prog`](language_guide.html#purity-effects-and-prog) that
describes what to print. The runtime performs the work. That takes
more setup for a quick print, but you can call `price` anywhere without
wondering whether it will write to the terminal. To inspect the orders
in the browser, replace the final `bill = total(orders)` line in
`Orders.bosatsu` with `preview = orders` and click **evaluate**.

Continue with the [Language Guide](language_guide.html) or try the
[functional programming tour](already_functional.html) to see how
functions and recursion lead to the same checkout.
