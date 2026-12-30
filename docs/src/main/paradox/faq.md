# Frequently asked questions

## Getting started

### When would I choose Bosatsu?

Choose Bosatsu when you want to rely on a function's return type
without auditing every function it calls. A pure `Delivery -> Int`
has to give you a price for every delivery method. It can't panic or
loop forever on the one method you forgot to test.
[Try changing a rule](why_bosatsu.html#try-changing-a-rule) or see
[how Bosatsu compares with other languages](why_bosatsu.html#how-does-bosatsu-compare-).

You can [compile to C](platforms.html#run-the-same-program-two-ways)
and run a native executable. See the [JSON parser measurements](why_bosatsu.html#how-fast-is-the-generated-c-)
for a comparison with hand-written C.

### What runs in the browser?

The [browser compiler](https://johnynek.github.io/bosatsu/compiler/)
includes [Predef and the rest of `core_alpha`](generated/core_alpha/index.html).
**Evaluate** shows the active tab's final value and its type.
**Run** [executes a `Main`](debugging_with_eval.html#run-code-in-the-playground)
with empty standard input. **JSON** and **YAML** [encode the final value](generating_json.html#quick-start).
**Test** runs tests across your tabs. **Inspect** shows the typed tree,
Matchless, C and Python the compiler makes. Use a
[local project](getting_started.html) for other dependencies or programs
that need host files, arguments or input.

### How do I read a compiler error?

Start with the first location and the expression marked with `^`.
[Common compiler errors](compiler_errors.html) pairs messages with
examples and tested fixes. The [glossary](glossary.html) explains
the terms in the messages.

### Which format should I generate?

Start with what the next program reads. For a text file, you can
[write JSON](generating_json.html#write-json) and
[write YAML](generating_json.html#write-yaml) from the same record.
If another team gives you a `.proto` file, use it to generate Bosatsu
types, then [encode a protobuf message](generating_protobuf.html#encode-a-message)
with the generated functions. The schema supplies field numbers and
wire types that a record's field names alone can't tell you.

### Do I need Bazel?

The [standalone CLI](projects.html#use-the-standalone-cli) can create
a project, fetch dependencies, run tests and package a release.
Use [Bazel](bazel.html) when you want those steps in an existing
build graph, for instance to rebuild a binary when a library changes.
Check the compiler version at the start of each tutorial.

### Can I use Python libraries directly?

Bosatsu has its own types and package system. [Compiling to Python](transpile_python.html)
produces Python modules from Bosatsu source. A Bosatsu `import` still
refers to a Bosatsu package. If your application already uses a Python
library, one way to connect the two is to generate JSON and load it
with Python's `json.load`.

## Termination and effects

### What does totality buy me?

Suppose a library offers `first: forall a. List[a] -> a`. What would
it return for the empty list? The caller chooses `a`. The list contains
no item and there's no default that works for every possible type.
The function can't throw an exception, loop forever or use an
[unchecked cast](language_types.html#function-types) to fill the gap.
That signature is impossible to implement in pure Bosatsu.

`Option[a]` makes both answers visible to the caller. Paste this
into the browser to see `None` and `Some(5)` together.

```bosatsu
def first(items: List[a]) -> Option[a]:
  match items:
    case []: None
    case [head, *_]: Some(head)

results = (first([]: List[Int]), first([5, 10]))
```

Another design is to require the first item as a separate argument.
Then callers have to show that they have one. Choosing between these
APIs is part of the design of your program.

### Can well-typed code crash?

In strictly checked pure Bosatsu, **resource exhaustion is the remaining
failure mode**. There is no operation that panics or throws an exception.
If an operation can fail, its author can return a value such as `None`.
You can handle that result immediately or pass it on. The compiler
won't let you use an `Option[Int]` where an `Int` is required.

This assumes the compiler, runtime and any foreign code implement their
contracts correctly. The [`todo` placeholder](language_testing.html#type-check-only-todo)
is only for relaxed checks while editing. Strict checking rejects it.
And a [running I/O program](#can-i-write-an-interpreter-or-a-server-loop-)
can still fail with a declared error or wait indefinitely.

### Can a terminating function still run out of resources?

Yes. A set of 50 items has more than a quadrillion subsets. Building
a list of them all can exhaust the heap (out of memory, or OOM).
Deep recursion can exhaust the call stack. A collection can also exceed
a [runtime length limit](core_alpha_10.html#index-bytes-with-int64)
even if memory is available. The compiler checks that a computation
terminates without putting a practical bound on time or space.

### How do I replace a mutable loop?

Use a comprehension to build a list, a fold to combine its elements,
or a `loop` with an accumulator to stop early. Each step passes the
next state to the next call. The compiler checks that the call is in
tail position and the arguments make progress.

`loop` uses constant stack space for self-calls. Generally reserve
direct non-tail `recur` for depths at most logarithmic in the size of
one argument, as in a balanced tree. For deeper recursion, see
[how to defer work with `Eval`](recursion.html#defer-pure-recursion)
and [how to sequence effects with `Prog`](recursion.html#sequence-effects).

### Can I write an interpreter or a server loop?

Yes. Separate **one step** from **how long to keep going**. A pure
interpreter can take a step budget and return either a result or a
state to resume. This lets a caller pause it after 1,000 steps.

For an ongoing program, use [`recursive`](generated/core_alpha/Bosatsu/Prog.html#value-recursive)
from `Bosatsu/Prog` to describe a loop that reads input, handles it
and waits again.
Building that description terminates. Running it can block on input
or continue indefinitely. [`Main`](already_functional.html#where-effects-run)
connects the description to the runtime. The available I/O operations
depend on the [libraries and runtime](generated/core_alpha/index.html).

## Reading a package

### Why do I have to import names when the compiler can infer types?

An explicit import tells a reader where a definition comes from
without asking an editor or running the compiler. The compiler can
infer a result type from a call. If you write the type's name in an
annotation, that name must be in scope too. The [package examples](language_guide.html#source-files-and-packages)
show when a dependency also becomes part of the public interface.

### Does a dot call a method?

`order.price()` calls `price(order)`. Look for `price` in the current
package and its imports. Bosatsu has no instance methods, so you can
use this spelling even when someone else defined `Order`. The import
or local definition tells you which function runs.
[Dots and `<-`](idiomatic_bosatsu.html#keep-calls-shallow) both help
keep nested calls easy to read.

### Where do operators come from?

Operators are functions. `operator + = add` gives integer addition
an infix spelling. There is no universal `==`. For example, two
orders can have the same price and different delivery methods.
Choose what equality means for your use case. See
[how to define and pass operators](pythonistas.html#make-operations-explicit).

### Which value will the compiler evaluate?

`./bosatsu eval --main MyLib/Delivery` selects the final top-level
value, whatever its name. Use `MyLib/Delivery::quote` to choose an
export by name. On the development compiler,
[`show --summary`](debugging_with_show.html#discover-stable-values-with-summary)
lists the exports, selected test and final value. See
[debugging with `eval`](debugging_with_eval.html#finding-values-to-inspect)
for the selection rules.

### What does Bosatsu mean?

Bosatsu (菩薩) is the Japanese word for a bodhisattva, someone who
seeks enlightenment for the benefit of others. Read more about the
[goals of the language](design.html).
