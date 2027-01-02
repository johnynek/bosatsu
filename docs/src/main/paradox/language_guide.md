# Language Guide

@@@ index
* [Values and bindings](language_values.md)
* [Functions and calls](language_functions.md)
* [Data types and records](language_data.md)
* [Pattern matching](language_patterns.md)
* [Loops and recursion](language_recursion.md)
* [Packages](language_packages.md)
* [Tests and effects](language_testing.md)
* [Advanced types](language_types.md)
@@@

Look up a topic below or [run a small example](#quick-start-5-minutes-).
For a guided tour, start with [Bosatsu for Pythonistas](pythonistas.html)
or the [functional programming introduction](already_functional.html).

## Chapters

<!-- The topic IDs are bookmarks from the original single-page guide. -->
<dl class="guide-chapters">
  <dt><a href="language_values.html">Values and bindings</a></dt>
  <dd>
    <a id="literals" href="language_values.html#literals">Literals</a>,
    <a id="signed-big-integers" href="language_values.html#signed-big-integers">integers</a>,
    <a id="unicode-strings" href="language_values.html#unicode-strings">strings</a>,
    <a id="character-literals" href="language_values.html#character-literals">characters</a>,
    <a id="lists-and-list-comprehensions" href="language_values.html#lists-and-list-comprehensions">lists</a>,
    <a id="dictionary-literals-and-comprehensions" href="language_values.html#dictionary-literals-and-comprehensions">dictionaries</a>,
    <a href="language_values.html#set-literals-and-comprehensions">sets</a>,
    <a id="bindings" href="language_values.html#bindings">shadowing</a>,
    <a id="naming-style" href="language_values.html#naming-style">names</a> and
    <a id="block-expressions" href="language_values.html#block-expressions">blocks</a>
  </dd>
  <dt><a href="language_functions.html">Functions and calls</a></dt>
  <dd>
    <a id="functions" href="language_functions.html#functions">Definitions and lambdas</a>,
    <a id="scope-difference-for-defs" href="language_functions.html#scope-difference-for-defs">scope</a>,
    <a id="method-syntax" href="language_functions.html#method-syntax">method syntax</a>,
    <a id="operators" href="language_functions.html#operators">operators</a> and
    <a id="left-apply-syntax" href="language_functions.html#left-apply-syntax">left-apply (<code>&lt;-</code>)</a>
  </dd>
  <dt><a href="language_data.html">Data types and records</a></dt>
  <dd>
    <a id="custom-data-types" href="language_data.html#custom-data-types">Constructors</a>,
    <a id="structs" href="language_data.html#structs">structs</a>,
    <a href="language_data.html#record-updates-and-patterns">record updates</a>,
    <a id="tuples" href="language_data.html#tuples">tuples</a> and
    <a id="enums" href="language_data.html#enums">enums</a>
  </dd>
  <dt><a id="pattern-matching" href="language_patterns.html">Pattern matching</a></dt>
  <dd>
    <a href="language_patterns.html#check-every-length-of-a-string">Exhaustiveness inside strings</a>,
    <a href="language_patterns.html#split-a-list-at-the-first-match">list searches and unions</a>,
    <a href="language_patterns.html#matching-strings-and-lists">string and list syntax</a>,
    <a href="language_patterns.html#guards-and-fallbacks">guards and fallbacks</a>,
    <a href="language_patterns.html#testing-a-pattern-with-matches"><code>matches</code></a> and
    <a id="pattern-matching-on-custom-types" href="language_patterns.html#pattern-matching-on-custom-types">nested patterns</a>
  </dd>
  <dt><a href="language_recursion.html">Loops and recursion</a></dt>
  <dd>
    <a id="recursive-functions" href="language_recursion.html#recursive-functions">Choosing <code>loop</code> or <code>recur</code></a>,
    <a id="loops-with-recur-and-loop-" href="language_recursion.html#counting-down">integer loops</a>,
    <a href="language_recursion.html#other-ways-to-show-progress">decreasing arguments</a> and
    <a id="note-on-totality" href="language_recursion.html#note-on-totality">totality</a>
  </dd>
  <dt><a id="packages" href="language_packages.html">Packages</a></dt>
  <dd>
    <a id="source-files-and-packages" href="language_packages.html#source-files-and-packages">Imports and exports</a>,
    <a href="language_packages.html#public-dependencies"><code>exposes</code></a>,
    <a id="the-bosatsu-predef" href="language_packages.html#the-bosatsu-predef">Predef</a> and
    <a id="value-usage-requirements" href="language_packages.html#value-usage-requirements">unused values</a>
  </dd>
  <dt><a href="language_testing.html">Tests and effects</a></dt>
  <dd>
    <a id="testing" href="language_testing.html#testing">Assertions and suites</a>,
    <a href="language_testing.html#test-discovery">test discovery</a>,
    <a id="purity-effects-and-prog" href="language_testing.html#purity-effects-and-prog">running a <code>Prog</code></a> and
    <a id="type-check-only-todo" href="language_testing.html#type-check-only-todo">checking with <code>todo</code></a>
  </dd>
  <dt><a href="language_types.html">Advanced types</a></dt>
  <dd>
    <a id="types" href="language_types.html#function-types">Function types</a>,
    <a href="language_types.html#type-soundness-and-system-f">soundness and System F</a>,
    <a id="kinds-and-variance-annotations" href="language_types.html#kinds-and-variance-annotations">kinds and variance</a>,
    <a id="limited-recursion-in-custom-data-types" href="language_types.html#limited-recursion-in-custom-data-types">recursive types</a>,
    <a id="existential-types" href="language_types.html#existential-types">existentials</a> and
    <a id="external-types-functions-and-values" href="language_types.html#external-types-functions-and-values">externals</a>
  </dd>
</dl>

## Quick start (5 minutes)

In a [local project](getting_started.html#create-a-library), save this
file as `src/Demo/Hello.bosatsu`.

```bosatsu
package Demo/Hello

enum Mood: Happy, Sad

def greet(m: Mood) -> String:
  match m:
    case Happy: "hello"
    case Sad: "cheer up"

test = Assertion(greet(Happy) matches "hello", "greet")
```

From the project root, run the test for this package.

```sh
./bosatsu test --filter Demo/Hello
```

The [enum](language_data.html#enums) lists the two possible moods.
The [match](language_patterns.html) must handle both, even though the
[test](language_testing.html#testing) only exercises `Happy`. Add a
third mood, `Tired`, and rerun the test. Look for
`non-total match, missing: Tired`. Add `case Tired: "rest well"`
alongside the other cases and the test should pass again.

## What "simple" means

You can read `greet` using a small set of ideas. Define data with
structs and enums, bind names to values, define and call functions,
and match on values to take them apart. Generic functions follow
the model of [System F](language_types.html#type-soundness-and-system-f),
the polymorphic lambda calculus.

[Package headers](language_packages.html) show where names come from
and what other packages can use. Inside a function there is no
mutation, implicit currying, exception handling, subtyping or casting.
[Method syntax](language_functions.html#method-syntax) calls a function
in scope. Equality, hashing and rendering are explicit operations.

The compiler infers types and checks that patterns cover every input
and [recursion terminates](language_recursion.html). That last check
rules out implementing a function of type `forall a, b. a -> b` by
looping forever.
