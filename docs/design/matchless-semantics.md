# Matchless execution semantics

This is the contract for **format 1** bundles emitted by Bosatsu. It is
written for an interpreter or code generator that has no Bosatsu compiler
at run time. The [EDN grammar](matchless-edn.md#syntax) also describes
standalone compiler test fragments. A complete bundle has stronger
invariants, especially for names, scope, constructor layouts and linking.
Use the compiler and fixtures from the same release. Regenerate files
from unpublished snapshots that still used source spellings for names.

[Conformance](#conformance) · [Linking](#linking) ·
[Expr and BoolExpr](#evaluation) · [Data](#data-and-constructors) ·
[Control](#control-and-cells) · [Switch](#switch-on-an-enum-tag) ·
[Loops](#while-loops) · [Strings](#strings-and-cursors) ·
[Host interface](#host-interface)

## Conformance

Start with the three files from **one release**. Use the release checksums.
Both EDN files are ordinary compiler outputs. They need no source tree,
signatures, Bazel labels or compiler-specific paths.

| File | What to run |
| --- | --- |
| `matchless-smoke.edn` | One plain test, five assertions, no externals. Exercises a loop that creates closures and a Unicode string pattern. |
| `matchless-conformance.edn` | The [workspace](../../test_workspace) tests used by `tool test`, including `ProgTest`. |
| `matchless-expected.json` | A map from each filename to a map of package names to expected assertion counts. |

For each EDN file, link it, require an empty `:mains` vector, and run every
`:tests` entry once with no command-line arguments. Check the exact set of
packages and the count for **each** package, including any with zero
assertions. Require zero failures. Duplicate packages, missing externals,
unsupported runners, exceptions, timeouts and skipped tests cannot count
as passes. An empty suite contributes zero, even if its parent contains
other tests. The smoke result is `{"Conformance/Smoke": 5}`.

The full run targets the release's Linux JVM environment. It exercises
processes, files, clocks, randomness and concurrency. Give it an isolated
writable working directory, standard Unix tools including `/bin/sh` and
`/bin/cat`, and `python3` on `PATH`. Run only trusted programs with these
capabilities. A host lacking them can report the smoke result separately.
A platform-dependent test can take a different branch on another system.
Report any count difference, even when all executed assertions passed.

### Reproduce the release check

From the repository root, with a jar built from the same checkout, run

```sh
sbt "cli/Test/runMain dev.bosatsu.matchless.MatchlessConformance bosatsu.jar target/matchless"
```

Replace `bosatsu.jar` with the path to the compiler jar. The
[generator](../../cli/src/test/scala/dev/bosatsu/matchless/MatchlessConformance.scala)
invokes that jar's `tool transpile … matchless`, parses the resulting
file with an independent EDN reader and the compiler's decoder, and
evaluates the serialized definitions with the [bundle reader](../../core/src/main/scala/dev/bosatsu/matchless/Bundle.scala)
used by `tool bundle`.
Before writing the files, it checks that each decoded body re-encodes
to the same EDN form and compares every test tree with direct `tool test`
evaluation. The [smoke source](../../cli/src/test/resources/matchless/Smoke.bosatsu)
links with an empty host. Its emitted code must still exercise captures,
loops and string cursors after optimization. The workspace uses the
compiler's externals.
The JSON counts let another host check its execution without reproducing
JVM diagnostics or timing.

## Linking

Read one UTF-8 EDN form as data. Never evaluate it as Clojure. For example,
this small program has a single test and no dependencies. The compiler
and pass annotations are abbreviated here.

```clojure
(bundle :format 1
  :compiler "example" :typed-passes [] :matchless-passes []
  :tests [(test nil "Demo" checks "Bosatsu/Predef::Test")]
  :mains []
  :origins [(origin nil
              :packages [(package :name "Demo"
                           :defs [(def checks (enum 0 [2 2] true "ok"))])])])
```

Read keyword/value fields by name. Reject duplicate fields, unsupported
format numbers and unknown instructions. Skip unknown metadata fields.
`:compiler` is a version string. `:typed-passes` and `:matchless-passes`
are vectors of pass names. Never rerun passes to interpret a bundle.

`show --ir matchless` uses the same package and definition forms inside
`(show :ir matchless :typed-passes […] :matchless-passes […] :packages […])`.
It can restrict the output to package names. Only a bundle supplies the
linking information and entry points below.

### Addresses and order

An address is **(origin key, package string, value key)**. Compare origin
keys structurally. The explicit-input compiler uses `nil`, a library uses
`["name" "version"]`, and a mixed Bazel build can use library keys, package
strings for loose members and `:predef` for the shared compiler Predef.
Never collapse two versions, interpret `nil` as a missing key, or assume
a package has one provider across the whole file.

1. Visit the `:origins` vector in order. Each `(origin key :deps … :packages …)`
   introduces one key. The optional `:deps` map sends package strings to
   **earlier** origin keys. An origin with an empty package vector can
   still supply a mapping needed by an inlined body or a runner type.
2. For each `(package :name "A/B" …)` in order, register `:externals`
   entries `[key arity]`, then process `:defs` in vector order. Omitted
   vectors are empty. Only the definitions and externals create addresses.
3. For `(def key body)`, reserve the address, resolve the body's globals,
   then install a memoized computation of the body. A reference must
   resolve to an earlier binding or that definition itself, even in a
   branch that will never run. Reject duplicate addresses. A self
   reference can be delayed under a function. Forcing an unfinished
   value cannot produce a usable value.
4. Look up the roots in `:tests` and `:mains` by the three address parts
   as given. Preserve the order of each vector. A main can also be a test.

| Root | How to run it |
| --- | --- |
| `(test origin "A/B" key runner-type)` | Pass the value to the test runner for `runner-type`. |
| `(main origin "A/B" key runner-type)` | Pass the value to the main runner for `runner-type`. |
| `(main origin "A/B" key)` | Evaluate the value. The host chooses what to do with it. |

**`runner-type` is always a Bosatsu type.** It is the input type of
the selected runner. It can be more general than
the inferred type of the value. In the example above, `checks` names the
value and `"Bosatsu/Predef::Test"` names the runner's input type. A main
without a runner type omits the field entirely. See [Runner types](#runner-types)
for the type syntax.

### Package metadata

`:exported-values` is a vector of value keys and constructor names.
`:imports` is a vector of forms such as
`(import "A/B" {:values [f {:name g :as h}] :ctors [Some]})`.
Each entry is a name or a map giving its original and local names. Empty
buckets are omitted, so a type-only import can have an empty map.
These fields describe the source interface and can mention constructors
or values removed by tree shaking. Use `:deps` to resolve a global.

### Resolving a global

A symbol such as `A.B/f` has package `"A/B"` and value key `f`. The
uppercase package prefix distinguishes it from instructions such as
`str/slice`. A scoped definition with globals wraps its entire body in
`(with-origins [from0 from1 …] body)`. The table is private to that
definition. A bare global uses index zero. `(at i A.B/f)` uses index `i`.
Explicit-input bundles omit the table and use `nil` as the writing origin.

```text
from     = table[i]                       # [nil] for explicit inputs
provider = origins[from].deps.get(package, default = from)
address  = (provider, package, key)
```

Use the **writing origin** for each reference, even inside a nested
function. Apply the mapping once. For example, if an inlined body in
`"Client"` has table `[["util" "1.0.0"] "Client"]`, then `Api/f` uses
the provider of `"Api"` seen by util 1.0.0. `(at 1 Api/f)` uses Client's
provider. These can be different. An unknown table entry, out-of-range
index or missing address is a link error.

### Names

A value key is the literal text of a symbol. Use the same equality for
locals, globals, externals and roots. Keys start with a lowercase ASCII
letter or underscore and contain ASCII letters, digits and underscores.
`nil`, `true`, `false` and `_` are reserved. Compare `op__plus` and
`q__op____plus` as different keys. They denote the operator `+` and a
user name spelled `op__plus`. Never strip suffixes, unescape backticks,
normalize case or parse a source identifier. A target with its own
reserved words can assign machine names by address or local key.

Within **one complete definition**, each local name binds once, across
all arguments, recursive function names, lets, sibling branches and
nested functions. Each anonymous ID also binds once, across both
immutable `%n` and mutable `!n` bindings. IDs are signed 64-bit integers,
can have gaps and need not fit in a JavaScript number. Index storage by
the binders encountered, never by the largest ID. Named keys and numeric
IDs have separate namespaces. The same keys and IDs can recur in another
definition. `slot-i` is an index into one closure's capture vector and
can recur in another closure.

This removes shadowing from emitted definitions. **Visibility still
matters.** A use needs an in-scope binder of the right kind. A branch
cannot use another branch's local, and a function cannot implicitly
read its creator's frame. Different calls and loop iterations can
instantiate the same static binder many times.

## Evaluation

Matchless has [two kinds of computation](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala).
The parent form determines which one to read. Start every definition in
`Expr` position. An interpreter can follow the [writer](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessEncoder.scala)
and use two functions, `evalExpr(frame, e) → Value` and
`evalBool(frame, p) → Boolean`. Both can write cells in the frame.

### Expr values

An **`Expr`** produces one runtime value. You can bind it, pass it as an
argument, store it in a cell or return it from a function.

| Value | How it arises |
| --- | --- |
| `Int`, `Int64`, `Float64`, `Char`, `String` | [Scalar literals](#scalars-and-comparisons) and computations such as `str/slice` |
| Unit and products | `nil` or a vector of at least two fields |
| Tagged sums, including Bosatsu `Bool` and `List` | `enum`, `false` or `true` |
| Natural | `nat/zero`, `(nat/succ e)` or `(nat/prev e)` |
| Function | A closure, a constructor awaiting fields or a host function |
| String cursor | `str/zero` or a position saved by a successful string test |
| Opaque host value | Supplied by the [host interface](#host-interface) |

A reference reads a value. `x` and `%3` read immutable locals, `!3` reads a
cell, `slot-0` reads a capture and `A.B/f` or `(at 1 A.B/f)` reads a global.
Calls, bindings, branches, switches and `do` also produce values.

In the forms below, `e` denotes any `Expr` and `c` denotes a **`CheapExpr`**.
A cheap operand is a reference, a scalar literal, `str/zero`, or a field
projection from another cheap operand. It contains no calls, bindings,
control flow or writes. A cell read can still change between writes.
Constructors, including `true`, `false`, `nil` and `nat/zero`, are outside
this subset. Bind a computed value with `let` to use it in a cheap position.

### BoolExpr results

A **`BoolExpr`** produces a control decision, success or failure. You
cannot store that decision in a cell, pass it as an argument or return
it from a function. Only the forms in this table can occupy a predicate
position `p`, including the conditions of `if` and `while`. There is no
general truthiness.

| Predicate | When it succeeds |
| --- | --- |
| `true` | Always. There is no standalone `false` predicate. |
| `(true? c)`, `(false? c)` | The Bosatsu Bool has tag 1 or tag 0, respectively. |
| A bare reference symbol such as `flag`, `%3`, `!3`, `slot-0` or `A.B/f` | Shorthand for `(true? ref)`. Use the explicit form for a projection or an indexed global. |
| `(variant? c t fam)`, `(variant-set? c [t …] fam)` | The tag equals `t` or belongs to the nonempty set. No fields are read. |
| `(nat/zero? c)`, `(nat/succ? c)` | The natural is zero or positive, respectively. |
| `(= c 0)`, `(int/< c1 c2)` and the other [comparisons](#scalars-and-comparisons) | The relation holds in the indicated scalar domain. |
| [`str/find?` and `str/next?`](#strings-and-cursors) | The match or character step succeeds. Only success writes the outputs. |
| `(set! !1 e)` | Always, after evaluating `e` and storing its value in `!1`. |
| `(and p1 p2 …)` | Every predicate succeeds. There are at least two operands. Evaluate left to right, stopping at the first failure. Keep all writes made so far. |
| `(let [x e …] p)`, `(let-mut [!1 …] p)` | The body `p` succeeds in the extended scope. Initializers are always `Expr`. |

### Converting between Bool and BoolExpr

A Bosatsu `Bool` is an ordinary sum value in family `[0 0]`. In an
`Expr` position, `false` constructs tag 0 and `true` constructs tag 1.
To **test a value**, `(true? c)` and `(false? c)` are the tag tests
`(variant? c 1 [0 0])` and `(variant? c 0 [0 0])`. To **return a value**
from a predicate, use `(if p true false)`.

```clojure
(let [is_zero (fn [n] (if (= n 0) true false))
      flag (is_zero 0)]
  (if flag 10 20))
```

This returns `10`. The comparison produces a `BoolExpr` decision. The inner
`if` turns it into the value returned by the function. A call cannot serve
directly as a condition, so the `let` binds its result. The outer condition
`flag` tests that value with `(true? flag)`. To select `10` on False
instead, use `(if (false? flag) 10 20)`.

### Evaluation order

Globals are shared across entries. Force a definition on demand, at most
once per linked program. Local evaluation is strict. Evaluate the function
first, then its arguments from left to right, then enter its body. The same
order applies to fields, operands and initializers. Keep the effects of a
discarded result. Only evaluate the selected branch. The compiler may
fold, share or eliminate pure computations. Host effects must follow the
effect protocol of the library that declares them.

### Functions and frames

* `(fn [x y] body)` creates a function. The general form is
  `(fn self [x y] {:captures [a %3 slot-0]} body)`. The optional `self`
  binds this closure inside its body. There is at least one parameter.
  The body must be an `Expr`, even for a function returning a Bosatsu Bool.
* On creation copy the listed **values** in order from the enclosing
  frame. Emitted captures are immutable locals or enclosing slots. A
  mutable cell's contents must first be read into an immutable local.
  Copying a value can share immutable storage. It must never retain a
  pointer to an activation slot that will be overwritten.
* Each call gets the saved vector, the optional self binding, the arguments
  and fresh local storage. `slot-0` denotes the first saved value, never
  `self` or the first argument. An empty vector needs no allocation.
* A call `(f e1 …)` takes an `Expr` as the callee and at least one
  `Expr` as an argument. `(f x y)` calls a two-argument function.
  `((f x) y)` calls two unary functions. Calls are saturated at the arity
  of the actual function. Never flatten calls or insert implicit currying.
* Recognize reserved forms before ordinary applications. The explicit
  form `(app f e1 …)` allows a callee whose name is reserved in list-head
  position. For example, `(app fn x)` calls the local named `fn`.
* A recursive call gets a separate activation. Lower `while` to iteration
  or a trampoline. Non-tail calls can require stack proportional to the
  recursion depth. Long constructor spines and nested IR can also exceed
  a host's parser or evaluator stack. Use explicit stacks where needed.

### Bindings

`(let [x e %3 f] body)` evaluates `e`, binds `x`, evaluates `f` in that
scope, binds `%3`, then evaluates `body`. No binding is visible in its
own initializer. In both `let` and `let-mut`, the body inherits the
surrounding kind. A `let` initializer is always an `Expr`, even when its
body is a `BoolExpr`. Each binding vector must be nonempty.

`(let-mut [!1 !2] body)` introduces fresh **uninitialized** cells each
time control enters the form, including reentry in a loop. Reading `!1`
returns the current contents. An uninitialized read is invalid, even if
a previous iteration left a value in the physical slot.

## Data and constructors

Implement these logical values with any representation that preserves
the following observations. A tag, field index or slot index starts at
zero. The arity vector `fam` lists the number of fields for each tag.
It describes layout and need not identify a type uniquely. All field
counts must be nonnegative, including those of unused tags.

| Expression | Value |
| --- | --- |
| `nil`, `(make-struct 0)` | Unit, the empty product |
| `[e0 e1 …]` | A product with those fields, in order. Unary structs are erased. |
| `(make-struct n)` for `n >= 2` | An `n`-argument product constructor |
| `(enum t fam e0 …)` | Tag `t` carrying exactly `fam[t]` fields, possibly zero |
| `(make-enum t fam)` | The nullary value if `fam[t]` is zero, otherwise a constructor of that arity |
| `false`, `true` | Tags 0 and 1 of `[0 0]` |
| `(get-struct c i n)` | Field `i` of a product of size `n` |
| `(get-enum c t i fam)` | Field `i` of a sum known to have tag `t` |
| `nat/zero`, `nat/succ`, `(nat/prev e)` | Zero, a unary successor function, and the predecessor of a known positive natural |

A natural is a nonnegative arbitrary-precision integer. `nat/prev`
evaluates its operand once. Tags must be in range and projections require
the right shape, tag and field. `make-enum` and `get-enum` can spell
out the field count immediately before `fam`. On constructed or projected
values it agrees with `fam[t]`. The optional size in `(variant? c t size fam)`
or `(variant-set? c [t …] size fam)` can be zero even for a nonempty
payload. It never changes the tag comparison or licenses reading a field.

### Products and linked lists

**Matchless has no list literal.** In an `Expr` position, `[10 20]` is
a two-field product. Neither `[]` nor `[10]` is a valid expression.
In other positions a vector holds the items specified by its parent,
such as parameters, bindings or a family layout.

Bosatsu's linked `List` uses the enum family `[0 2]`. Tag 0 is the empty
list. Tag 1 has two fields, the head and the tail. The list containing
`10` and then `20` is written as

```clojure
(enum 1 [0 2] 10
  (enum 1 [0 2] 20
    (enum 0 [0 2])))
```

### Scalars and comparisons

A bare decimal integer, including one with an `N` suffix, is an unbounded
`Int`. Keep all digits. `(i64 n)` is a signed 64-bit two's-complement
`Int64`. Compare it as signed. Wrapping operations keep the low 64 bits.
Arbitrary-precision values, IDs and raw bit patterns must survive parsing
without going through floating point.

An EDN decimal with a point or exponent denotes a binary64 value.
`(f64-bits "7ff8000000000001")` takes exactly 16 hex digits, most
significant first. Preserve the bits when loading, including signed zeros,
infinities and NaN payloads. **Comparison** treats all NaNs as equal and
less than every non-NaN, and orders other values numerically with
`-0.0` equal to `0.0`. For example, `(f64/< nan negInfinity)` succeeds
for those two values. Never implement this with an ordinary unordered
NaN comparison.

Every comparison is a **`BoolExpr`**. The qualified form takes two
`CheapExpr` operands. Combine any of `int/`, `i64/`, `f64/`, `char/` and
`str/` with any of `=`, `not=`, `<`, `<=`, `>` and `>=`, as in
`(str/not= x y)`. The short form uses the same six relations and requires
a scalar literal on the right. That literal selects the domain, so
`(= x 0)` compares integers and `(< x (i64 2))` compares signed Int64s.

Characters compare by Unicode scalar value. Strings compare lexicographically
by scalar value, shorter first on a common prefix. U+FFFF precedes U+1F600
even on UTF-16 hosts. Do no normalization, locale folding or grapheme
clustering.

## Control and cells

### Branches

`(if p yes no)` is an **`Expr`**. Its condition `p` must be a **`BoolExpr`**.
Evaluate `p` once. On success evaluate `yes`, otherwise evaluate `no`.
Each arm is an `Expr`. Return the value of the selected arm. It sees
any writes made by `p`, including writes on the failure path.

| Form | Equivalent expression |
| --- | --- |
| `(when p e)` | `(if p e nil)` |
| `(when-not p e)` | `(if p nil e)` |
| `(cond p1 e1 p2 e2 :else e3)` | `(if p1 e1 (if p2 e2 e3))` |

A `cond` can have more predicate and expression pairs. Try the predicates
in order and stop at the first success. The final `:else` is mandatory.

### Switch on an enum tag

The compiler writes `SwitchVariant` as **`case`**. It is an `Expr`.
The selector `(tag c fam)` belongs only to `case`. Evaluate the
`CheapExpr` `c` once and dispatch on the resulting sum's tag. This
dispatch takes no `BoolExpr` condition.

```clojure
(let [v (enum 2 [0 0 1] 42)]
  (case (tag v [0 0 1])
    0 10
    2 (get-enum v 2 0 [0 0 1])
    99))
```

Each arm pairs an integer tag with an `Expr`. There must be at least
two arms and their tags must be distinct and in range. A final
unpaired `Expr` is the default. Here tag 0 would
return `10` and tag 1 would return `99`. The actual tag is 2, so only
the projection runs and the result is `42`. There is no fallthrough.
An explicit `nil` default returns Unit. With no default, the compiler
guarantees that an unlisted tag cannot reach the switch.

### Assignment and sequencing

**`(set! !0 e)` is a `BoolExpr` that always succeeds.** Evaluate the
`Expr` `e` once, write its value to the cell and return the predicate
result true. This holds even when the stored value is the Bosatsu Bool
False. A later read of `!0` returns the stored value.

**`(do step … result)` is an `Expr`.** Evaluate one or more effectful
`BoolExpr` steps from left to right, then evaluate the final `Expr`
and return its value. The writer uses exactly two step forms and a
special [loop ending](#while-loops).

* `(set! !0 e)` writes the cell directly.
* `(assert p)` evaluates another `BoolExpr` whose success the compiler
  guarantees. Preserve all its effects. A checking host can trap on
  failure. The wrapper occurs only in a `do` step.

For example, this returns `7`. Dropping the entire assertion would lose
the write and leave the result cell uninitialized.

```clojure
(let-mut [!0]
  (do (assert (and (set! !0 7) (= !0 7)))
      !0))
```

### While loops

The loop expression is `(do (while p effect) !0)`. It can also follow
ordinary steps, as in `(do step … (while p effect) !0)`. The writer
always places `while` immediately before the final result cell. These
two items together encode one `WhileExpr`.

1. Evaluate the **`BoolExpr`** condition `p`.
2. On success, evaluate the **`Expr`** body `effect` once, discard its
   value and return to step 1.
3. On failure, read `!0` and return its current value. Every exit must
   leave that cell initialized, even if the body never ran.

This returns `2`. The first operand of `and` writes `2` and succeeds.
The comparison then fails. That last condition check keeps its write
and the loop exits without running the body.

```clojure
(let-mut [!0]
  (do (set! !0 1)
      (while (and (set! !0 2) (= !0 3)) nil)
      !0))
```

## Strings and cursors

A string is an EDN string such as `"hello"`. A character represents one
Unicode scalar. The writer uses a backslash and an ASCII letter or digit
(`\a`, `\5`), a named character (`\space`, `\tab`, `\newline`, `\return`),
a four-digit BMP escape (`\u03bb`) or `(char "👋")` for a supplementary
scalar. Surrogates are invalid characters.

A cursor is an opaque boundary in one particular string. `str/zero` denotes
its beginning. A host can use byte offsets or UTF-16 indices internally.
Never perform Matchless integer arithmetic on a cursor or transfer a
nontrivial cursor to another subject.

In these forms `s` is a cheap string operand. Each cursor input is
`str/zero`, a reference or a projection holding a cursor. A `nil` end
or limit means the end of the subject. The notation `!0` and `!1`
stands for output cells.

* **`Expr`** — `(str/slice s i j)` returns the string spanning the
  half-open range `[i,j)`. Empty slices are valid.
* **`BoolExpr`** — `(str/find? mode s i limit "lit" !0 !1)` searches within
  `[i,limit)`. `:prefix` must start at `i`, `:suffix` must end at `limit`,
  and `:anywhere` takes the first occurrence that fits. Success writes
  the start and exclusive end of the match. A match extending past the
  limit fails.
* **`BoolExpr`** — `(str/next? mode s i !0 !1)` fails at the end.
  Otherwise `:advance` consumes one scalar. `:require-end` also requires
  that it was the last scalar. Success writes the character and the
  cursor after it.

For both tests, compute all inputs before any write. A destination can
reuse an input cell. A `nil` destination discards just that output. Two
present destinations are distinct. Failure writes **neither** output.
For instance, on `"👋a"` an advance from zero yields `👋` and a position
whose remaining slice is `"a"`. Require-end from zero fails without
changing either cell.

## Host interface

Resolve an external by package and value key, optionally including its
origin when versions have different host implementations. Arity zero
requires a value. A positive arity requires a function of exactly that
many arguments. Check availability and arity when linking, including for
code in unchosen branches. The host owns its primitive implementations.
A bundle supplies neither their implementations nor complete type
definitions. Consult the corresponding library version for argument and
result layouts. In particular, distinguish an external function from
a value representing a suspended computation.

### Runner types

The optional final field of a `main` and the required final field of a
`test` use the [shared type encoding](../../core/src/main/scala/dev/bosatsu/tool/ShowEdn.scala).
Read these forms as types, outside both expression grammars.

| Form | Meaning |
| --- | --- |
| `"Bosatsu/Predef::Test"` | Type constant, qualified by its defining package |
| `a` | Bound type variable. A name unsafe as an EDN symbol is a string. |
| `("Jobs::Work" a)` | Type application with one or more arguments following the head |
| `(forall [a] t)`, `(exists [a] t)` | Universal or existential quantification over the listed binders in type `t` |

A binder is a name for kind `*`, or a pair `[name "kind"]` for another
kind. For example, `(exists [a] ("Jobs::Work" a))` is one runner type,
even though its EDN contains several forms.

Resolve a type constant's package using the root's origin and the same
one-step dependency lookup as for globals. Dispatch on the recorded type
and resolved origin. The compiler has already done the subtype search.
Reject a requested runner that the host does not implement.

### Standard main runner

The interpreter runs a main with the recorded type `Bosatsu/Prog::Main`.
The value is a function from a list of argument strings to a `Prog` returning
an integer exit code. As in `eval --run`, the interpreter prepends
`bosatsu-eval` to the user arguments and supplies standard input.
A raised error fails the run.

With no configured main types, a writer still records this runner for a
named or default main if the subtype judgment succeeds. Other unrestricted
mains omit the runner. A consumer cannot recover the type from the runtime
layout alone.

### Standard test runners

The standard runners use these layouts.

| Value | Representation |
| --- | --- |
| `List` | Family `[0 2]`. Tag 0 is empty. Tag 1 carries head and tail. |
| `Bosatsu/Predef::Test` | Family `[2 2]`. Tag 0 carries a Bool and a message string. Tag 1 carries a suite name string and a list of tests. |
| `Bosatsu/Prog::ProgTest` | A function from a list of argument strings to a `Prog` producing a `Test`. Supply the library's `Prog` implementation, run the computation and inspect the resulting tree. |

Count every tag 0 Test as one assertion and require its Bool to be True.
Visit every child of a suite in list order. Keep the suite path and
message when reporting a failure. A raised `Prog` error is a failed
run. The test runner performs these effects when it runs the computation.

## JSON transport

`--json` uses the same [projection as show](../../core/src/main/scala/dev/bosatsu/tool/ShowEdn.scala).
Recover the EDN distinctions before interpreting a node. In particular,
a JSON string `"42"` can denote the integer token `42`, while the Bosatsu
string literal `"42"` is `{"$str":"42"}`.

| EDN | JSON |
| --- | --- |
| `nil`, booleans | `null`, booleans |
| Symbol, numeric or character token | String containing its token text |
| String, keyword | `{"$str":"text"}`, `{"$kw":"key"}` without the keyword colon |
| Vector | `{"$vec":[…]}` |
| List | Array, or an object with `"$form"` for a symbol head followed by keyword/value pairs |
| Map | Object for keyword keys, otherwise `{"$map":[[key,value],…]}` |

The object shortcuts require distinct keys outside the reserved set
`$form`, `$list`, `$vec`, `$sym`, `$str`, `$kw`, `$map`. Field order
within an object is immaterial. Keep the order of lists and vectors.
The conformance counts file is ordinary JSON, separate from this encoding.

## Checks for producers and readers

Use the compiler as the boundary for language checks. Consumers of
untrusted data should also reject malformed structure before execution.
A valid file alone gives no authority to execute host functions.

* Check addresses and dependency order statically, including unused arms.
  Keep type-only providers, even when inlining removed their last call.
* Validate the whole definition, including captures, with the equivalent
  of [Binders.validate](../../core/src/main/scala/dev/bosatsu/matchless/Binders.scala).
  Reject duplicate binders, free locals, a cell used as an immutable
  reference or the reverse, and slots outside the current capture vector.
* Check constructor arities, projection bounds and tag sets against the
  supplied family. Preserve any explicit tag-only size. A compiler test
  fragment accepted by the syntax reader need not satisfy these rules.
* Check dynamic preconditions where they matter. Only successful string
  tests initialize their destinations. Projection requires the right tag.
  A loop's exit cell must be initialized on every exit. Do not speculate
  a projection or cell read across the guard that makes it valid.

The [reference evaluator](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
and the [conformance tests](../../cli/src/test/scala/dev/bosatsu/PathModuleTest.scala)
exercise these rules. A passing corpus measures agreement on those
programs. It cannot prove behavior on every possible input.
