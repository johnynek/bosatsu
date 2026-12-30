# Bosatsu and AI

*By Oscar Boykin*

An AI assistant can write code faster than I can review it. That makes
a question I've been thinking about for years even more important.
**How much of a program do I have to read to understand one change?**

## Why I started Bosatsu

I made the [first commit](https://github.com/johnynek/bosatsu/commit/bcc1fc9049f6d055fd99b04401a9886c2daec29f)
on October 18, 2017. It was a type inference algorithm written in Scala.
In 2018 Bosatsu began [checking for missing cases](https://github.com/johnynek/bosatsu/pull/107),
and in 2019 I added [structural recursion](https://github.com/johnynek/bosatsu/pull/164).
I'd designed and implemented the language years before I started using
AI to write code.

I was writing a lot of Scala, and I loved the feeling of “if it
compiles, it runs.” I also loved equational reasoning. With the
[substitution principle](why_bosatsu.html#substitution-and-evaluation-order),
I could replace an expression with its value and simplify a program
the way I'd simplify an equation. I could choose to write Scala that
way. I couldn't make that choice for everyone whose code I called.

I watched people struggle to learn Scala. Many found the syntax
intimidating. I wanted to keep the rigor of that style of programming
and make the result easy to read for anyone who could read Python.

## Composition you can trust

For a small function, almost any language will do. Working on large
Scala systems at Twitter, Stripe and Netflix taught me how much things
change at a few million lines of code.

Suppose an AI assistant spots two calls to `shipping_fee(order)` and
suggests computing the fee once and using the result twice. Can I
tell from the diff whether that's safe?

The shop gives each customer one free delivery. Does `shipping_fee`
just calculate the fee, or does it also mark the offer as used? In the
second case, two calls with the same order could return `0` and then
`5`. With the proposed change I'd get `0` twice. And if the customer
places two orders, whichever one I price first ships free.

I can write immutable types in Scala or Java. But without a language-wide
guarantee, any unfamiliar type could hide mutable state. Every field
of `Order` might be read-only and one could still refer to a mutable
customer record. Even a pricing function could close over that record.
To know whether substitution is safe or the order of evaluation matters,
I may have to understand every type and function involved.

In Bosatsu, values are immutable and functions have no hidden
effects. I can use equational reasoning even with code I've never
read. I can share the result of `shipping_fee(order)` and evaluate
independent calls in either order. If I want to consume the offer,
I can give the function the type `(Order, Offer) -> (Int, Offer)`.
I pass the updated offer from the first call into the second. Now I
can see exactly why the order matters.

I also want to know that I'll get a result at all. That led me to
[totality](faq.html#what-does-totality-buy-me-).

People often hear “total” and think “no infinite loops.” That's true
of Bosatsu functions, but imagine visiting every subset of a million items.
That's at least `2^1000000` steps. If you keep the results, you'll
also need space for that many subsets. Knowing the computation is
finite is of little help here.

What I care about is the promise in `A -> B`. If you give me a
function `f: A -> B` and I have `g: B -> C`, I can write `g(f(a))`.
For every input of type `A`, given
[enough resources](faq.html#can-a-terminating-function-still-run-out-of-resources-),
`f` has to produce a `B` I can hand to `g`. It can't get out of that
obligation by throwing an exception, making a cast or looping forever
on one tricky input. I can use your function without auditing every
function you called.

That's the value of trusting the types. I can compose the pieces.
If an AI rewrites `f`, I can focus my review on whether it produces
the **right** `B`.

## Composing libraries

Suppose I import a function from package `A` and export its result.
The function returns a type from package `B`. With type inference,
I might never have to write `B` anywhere, yet everyone using my
result now depends on it. I wanted a reader to see that dependency
in the file. Bosatsu makes me write [`exposes B`](language_packages.html#public-dependencies)
and checks that declaration against the inferred public interface.
If an AI assistant makes this change, I can see right in the diff
that it's asking all my callers to take on a new dependency.

In the Java ecosystem I've seen two libraries work perfectly well
on their own and fail at runtime when we put them together. Each
needed a different version of a third library, and we had to pick
one for the classpath. In Bosatsu the compiler checks that a private
dependency stays out of the public API. That lets the two libraries
[keep their own versions](dependencies.html#the-diamond-dependency-problem),
even if those versions are incompatible.

Bosatsu also [checks semantic versioning](publishing.html#check-the-next-version)
when you publish. Within a checked release history, if I compile against
`2.3.10`, I can count on `2.4.1` preserving that API. The behavior can
still change. Even `3.0.0` might work for me if I don't use the parts
that changed incompatibly, but there I have to check for myself.

When this works well, programming feels like snapping LEGO bricks
together. I want that same confidence whether I'm putting two
functions together or upgrading a library in a million-line program.

## Writing Bosatsu with AI

A little extra work for the author can save time for everyone who
reads the code. AI makes that trade even more attractive. An assistant
can run `./bosatsu check`, read the [diagnostics](compiler_errors.html)
and revise the code before I ever see the diff.

* If you [read Python](pythonistas.html), you can usually follow the
  control flow right away. You can see effects in types such as
  [`Prog`](language_testing.html#purity-effects-and-prog).
* There are no glob imports. Apart from [Predef](language_packages.html#the-bosatsu-predef),
  you can trace each name to a definition or an explicit import
  without an IDE. By default, the compiler rejects unused imports
  and [unused values](language_packages.html#value-usage-requirements).
* I can see a change from `loop` to `recur` in a diff. That's my
  cue to ask [how deep the stack can get](recursion.html#stack-space-and-termination).
  If the assistant leaves `loop` in place and adds work after a
  self-call, the compiler catches it. Adding the first self-call
  requires [marking the recursion](language_recursion.html).

Suppose an assistant [adds express delivery](start.html#find-a-missing-case)
to the shop in the tutorial. If it adds `Express` to `Delivery` and
forgets to update `fee`, the compiler points out the missing case.
If it sets the price to `9` and writes a test expecting `9`, the code
compiles and the test passes. The shop charges `10`. A reviewer has
to check the change against that requirement.

## Building Bosatsu with AI

In 2026 we used AI to work through a lot of our backlog and to hunt
for and fix bugs. One [fix to string comparison](https://github.com/johnynek/bosatsu/pull/2295)
illustrates the kind of detail that matters in review. Bosatsu orders
characters by Unicode code point, so `U+E000` comes before `U+10000`.
The JVM's native string comparison put them in the opposite order.
The regression tests record exactly where the two orderings disagree.

Seeing how many bugs and security flaws people have found with AI
has made me appreciate how hard it is to get software right. I want
every tool we have, especially formal methods. When the compiler can
prove a property for every input, it's one less thing a reviewer has
to work out from a handful of examples.

## Contributing with AI

We welcome AI-assisted pull requests. You don't need to disclose
whether you used AI. We don't do “vibe coding.” A human reviews
and understands the code before we merge it.

You own the change you submit. Keep it small enough to review, follow
the [style of the repository](https://github.com/johnynek/bosatsu/blob/main/coding_style.md)
and explain why the change works. For a bug fix, show the input that
failed and add a test that catches it. Be ready to answer questions,
revise the implementation and maintain it. These are the same
[review standards](https://github.com/johnynek/bosatsu/blob/main/pre_pr_review_guidance.md)
we use for any contribution.
