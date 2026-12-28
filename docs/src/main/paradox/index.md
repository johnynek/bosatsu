# Bosatsu Documentation

@@@ index
* [Start here](start.md)
* [Learn](learn.md)
* [Build projects](projects.md)
* [How-to guides](guides.md)
* [Reference](reference.md)
* [Contribute](contribute.md)
@@@

Bosatsu is a statically typed functional language for configuration, libraries
and command-line tools. Write functions with Python-like syntax and let the
compiler check that every case is covered and recursion terminates.

<p class="actions">
  <a href="why_bosatsu.html">Why Bosatsu?</a>
  <a href="getting_started.html">Install locally</a>
  <a href="language_guide.html">Language guide</a>
</p>

## Catch a missing case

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

The result is `5`. Add `Express` to the enum and try again. The compiler
flags the missing case in `fee` even though the call still asks for
`Shipping`. [Finish the change and test it](start.html) in the browser.

Build a checkout for the shop in [Bosatsu for Pythonistas](pythonistas.html)
or take the [functional programming tour](already_functional.html).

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
