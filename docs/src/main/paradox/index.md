# Bosatsu Documentation

@@@ index
* [Start here](start.md)
* [Learn](learn.md)
* [Build projects](projects.md)
* [How-to guides](guides.md)
* [Reference](reference.md)
* [Contribute](contribute.md)
@@@

Bosatsu is a **total, statically typed functional language** that compiles
to C. Every function is pure. Given enough resources, it returns a
value of the promised type for every input its type accepts.

[The same rules apply in every library](why_bosatsu.html#how-does-bosatsu-compare-).
No helper buried in a dependency can panic, throw an exception,
make an unchecked cast or loop forever. You can still
[run out of memory](faq.html#can-well-typed-code-crash-).
Ordinary failures are values you can handle or pass on.

[Build a native executable](platforms.html#run-the-same-program-two-ways)
from the same code. In the [JSON parser benchmark](why_bosatsu.html#how-fast-is-the-generated-c-),
generated C took roughly **2–3× as long as hand-tuned C** on three
repository files.

<p class="actions">
  <a href="why_bosatsu.html">Why Bosatsu?</a>
  <a href="getting_started.html">Install locally</a>
  <a href="language_guide.html">Language guide</a>
</p>

<a id="catch-a-missing-case"></a>

## Can this call fail to return?

A shop offers free pickup and charges 5 for shipping. Paste this code into
the [browser compiler](https://johnynek.github.io/bosatsu/compiler/) and click **evaluate**.

```bosatsu
enum Delivery: Pickup, Shipping

def fee(delivery: Delivery) -> Int:
  match delivery:
    case Pickup: 0
    case Shipping: 5

quote = fee(Shipping)
```

The result is `5`. What if someone implements shipping by asking for
the shipping fee again? Change `match delivery:` to `loop delivery:`
and `case Shipping: 5` to `case Shipping: fee(Shipping)`.

The match still covers every case. The compiler rejects the call
because the argument never gets smaller.

Why change `match` too? **A function can't call itself without saying
so.** `loop` guarantees constant stack space for self-calls. `recur`
marks recursion that can grow the stack. Both require progress.
[Try changing one keyword in a working loop](already_functional.html#show-what-gets-smaller).

If the price might be unavailable, `Delivery -> Option[Int]` tells
callers to [account for that possibility](faq.html#what-does-totality-buy-me-).
To see the coverage check, [add express delivery](start.html).

You can rely on the same type when another team publishes `fee` in
a library. See how [safe composition](why_bosatsu.html#safe-composition)
lets that team change its private dependencies without changing yours.

Build a checkout for the shop in [Bosatsu for Pythonistas](pythonistas.html)
or take the [functional programming tour](already_functional.html).

## What's inside the first parcel?

A packing log records each box or bag, the items inside it and the
moment it's sealed. One pattern can search the list, pull the ID out
of a string and collect everything up to the next `"seal"`.

@@snip [Parcels.bosatsu](../../../examples/learn/Parcels.bosatsu) { #parcel type=bosatsu }

You get `Some(("42", ["tea", "cake"]))`. Try changing `"box:42"` to
`"bag:7"` or removing `"seal"`. The two `*_` patterns ignore the rest
of the log on either side. The `*items` between them keeps a whole list.

Bosatsu checks coverage inside these patterns too. See how the compiler
[spots a missing one-character tracking code](language_patterns.html#check-every-length-of-a-string)
or [finds a gap in a list pattern](language_patterns.html#split-a-list-at-the-first-match).

## What can I build?

- **Configuration.** Write a deployment rule once, then generate
  [JSON](generating_json.html#write-json),
  [YAML](generating_json.html#write-yaml) or a
  [protobuf message](generating_protobuf.html#encode-a-message).
- **Libraries.** [Build and distribute the delivery library](projects.html)
  with the standalone CLI or [use Bazel](bazel.html). See how
  [Zafu](https://github.com/johnynek/zafu/tree/main/src/Zafu) organizes
  collections, parsers and command-line tools.
- **Command-line tools.** Describe I/O with [`Prog`](language_testing.html#purity-effects-and-prog)
  and let the runtime execute it. Zafu's
  [JSON formatter](https://github.com/johnynek/zafu/blob/main/src/Zafu/Tool/JsonFormat.bosatsu)
  reads input, parses it and writes formatted output.

## Which version am I reading?

This site follows `main` and includes [changes for core_alpha 10](core_alpha_10.html).
The [quickstart](getting_started.html) uses the released
[Bosatsu 0.0.71](https://github.com/johnynek/bosatsu/releases/tag/v0.0.71)
and `core_alpha` 9.0.2.

See the [FAQ](faq.html) for what runs in the browser, when to use
Bazel and how to work with Python.
