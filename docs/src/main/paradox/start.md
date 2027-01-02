# Start here

@@@ index
* [Why Bosatsu?](why_bosatsu.md)
* [Getting started](getting_started.md)
* [FAQ](faq.md)
@@@

Start with [Why Bosatsu?](why_bosatsu.html) if you're choosing a language,
or try the exercise below in the [browser compiler](https://johnynek.github.io/bosatsu/compiler/).
You can also [run your first test locally](getting_started.html).
The [FAQ](faq.html) covers termination, I/O and tooling.

## Find a missing case

The shop now offers express delivery. Paste this version into the editor
and click **evaluate**. The function still handles only the two original options.

```bosatsu
enum Delivery: Pickup, Shipping, Express

def fee(delivery: Delivery) -> Int:
  match delivery:
    case Pickup: 0
    case Shipping: 5

quote = fee(Shipping)
```

Look for `non-total match, missing: Express`. The argument type
`Delivery` promises that callers can pass **any** delivery option.
The compiler checks that promise even for options you haven't tested.

## Set the price

Add this line directly below the `Shipping` case, at the same indentation.

```bosatsu
    case Express: 10
```

Change the last line to `quote = fee(Express)` and click **evaluate**.
The browser evaluates the last top-level value and shows its type.

```text
10: Bosatsu/Predef::Int
```

## Test the rule

Append this line and click **test**.

```bosatsu
test = Assertion(quote.eq_Int(10), "express costs 10")
```

You should see one passing test. Try changing the price to 9 in `fee`.
The compiler still knows that every option has a price. The test tells
you that one of those prices is wrong.

The [local quickstart](getting_started.html) shows how to put the original
two options in a package and run the same checks from a terminal.
