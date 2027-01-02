# Matchless execution semantics

This is the contract for **format 1** bundles emitted by Bosatsu. It is
written for an interpreter or code generator that has no Bosatsu compiler
at run time. The [EDN grammar](matchless-edn.md#syntax) also describes
standalone compiler test fragments. A complete bundle has stronger
invariants, especially for names, scope, constructor layouts and linking.
Use the compiler and fixtures from the same release. Regenerate files
from unpublished snapshots that still used source spellings for names.

[Run the conformance tests](#conformance) · [Link](#linking) ·
[Evaluate](#evaluation) · [Data](#data-and-constructors) ·
[Control](#control-and-cells) · [Strings](#strings-and-cursors) ·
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
evaluates the serialized definitions with the [JVM test host](../../cli/src/test/scala/dev/bosatsu/matchless/BundleReader.scala).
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
`:compiler` identifies the writer. The two pass lists describe work already
done. Never rerun passes to interpret a bundle.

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
   vectors are empty. `:imports` and `:exported-values` describe the source
   interface and may mention constructors or values removed by tree
   shaking. Uppercase constructor names in those fields are metadata.
   Only the definitions and externals create addresses.
3. For `(def key body)`, reserve the address, resolve the body's globals,
   then install a memoized computation of the body. A reference must
   resolve to an earlier binding or that definition itself, even in a
   branch that will never run. Reject duplicate addresses. A self
   reference can be delayed under a function. Forcing an unfinished
   value cannot produce a usable value.
4. Look up each `(test origin "A/B" key entry)` and each
   `(main origin "A/B" key)` or `(main origin "A/B" key entry)` by the
   three address parts as given. These are roots. Their order is the
   order in the respective vector. A main can also be a test.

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

Each node is read in an **expression** or **predicate** position. A
definition body is an expression. A predicate decides control flow and
may write cells. An expression produces one value and may also write
cells. For example, `true` constructs a Bosatsu Bool in an expression and
unconditionally succeeds in a predicate. There is no general truthiness.
Where the grammar calls for a cheap operand, the writer supplies a
reference, literal, cursor zero or projection on another cheap operand.
A cell read is cheap but can change between writes.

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
* On creation copy the listed **values** in order from the enclosing
  frame. Emitted captures are immutable locals or enclosing slots. A
  mutable cell's contents must first be read into an immutable local.
  Copying a value can share immutable storage. It must never retain a
  pointer to an activation slot that will be overwritten.
* Each call gets the saved vector, the optional self binding, the arguments
  and fresh local storage. `slot-0` denotes the first saved value, never
  `self` or the first argument. An empty vector needs no allocation.
* `(f x y)` calls a two-argument function. `((f x) y)` calls two unary
  functions. Calls are saturated at the arity of the actual function.
  Never flatten calls or insert implicit currying. `(app fn x)` calls
  the local named `fn`. In list-head position recognize the grammar's
  reserved forms before ordinary applications.
* A recursive call gets a separate activation. Lower `while` to iteration
  or a trampoline. Non-tail calls can require stack proportional to the
  recursion depth. Long constructor spines and nested IR can also exceed
  a host's parser or evaluator stack. Use explicit stacks where needed.

### Bindings

`(let [x e %3 f] body)` evaluates `e`, binds `x`, evaluates `f` in that
scope, binds `%3`, then evaluates `body`. No binding is visible in its
own initializer. The body inherits the enclosing expression or predicate
position. Initializers are always expressions.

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
| `(get-struct e i n)` | Field `i` of a product of size `n` |
| `(get-enum e t i fam)` | Field `i` of a sum known to have tag `t` |
| `nat/zero`, `nat/succ`, `(nat/prev e)` | Zero, a unary successor function, and the predecessor of a known positive natural |

A natural is a nonnegative arbitrary-precision integer. `nat/prev`
evaluates its operand once. Tags must be in range and projections require
the right shape, tag and field. `make-enum` and `get-enum` can spell
out the field count immediately before `fam`. On constructed or projected
values it agrees with `fam[t]`. The optional size on a **tag test** can
be zero even for a nonempty payload. It never changes the tag comparison
or licenses reading a field.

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

`int/`, `i64/`, `f64/`, `char/` and `str/` each support `=`, `not=`,
`<`, `<=`, `>` and `>=` as predicates on two operands. A short comparison
like `(= x 0)` or `(< x (i64 2))` takes its domain from the literal on
the right. `nat/zero?` and `nat/succ?` test zero and nonzero respectively.
Characters compare by Unicode scalar value. Strings compare lexicographically
by scalar value, shorter first on a common prefix. U+FFFF precedes U+1F600
even on UTF-16 hosts. Do no normalization, locale folding or grapheme
clustering.

## Control and cells

* `(if p yes no)` evaluates `p` once and chooses exactly one expression.
  `(when p e)` is `(if p e nil)` and `(when-not p e)` is `(if p nil e)`.
  `(cond p a q b :else c)` tries predicates in order until one succeeds.
* A reference alone as a predicate tests for the True tag. `true?` and
  `false?` check Bool tags 1 and 0. `(variant? v t fam)` checks tag `t`.
  `(variant-set? v [t …] fam)` checks membership. Neither inspects fields.
* `(case (tag e fam) 0 a 2 b fallback)` computes the tag once. Evaluate
  the matching arm, otherwise the optional trailing expression. Tags
  are distinct. An explicit `nil` is a real default. Reaching a missing
  arm with no default is invalid.
* `(and p q …)` short-circuits left to right. **Writes persist**, including
  writes before a later predicate fails. `(set! !1 e)` evaluates `e`,
  stores its result and succeeds. A later write sees earlier writes.
* `(do step … result)` runs its steps in order and returns `result`.
  A step is a `set!` or `(assert p)`. The compiler guarantees `p`
  succeeds. Evaluate it for its effects. A checking implementation can
  trap on failure. Omitting a redundant check must preserve every write.
* A terminal pair `(while p effect) !r` in `do` runs `p` before every
  iteration. On success evaluate `effect`, discard its result and repeat.
  On failure return the current value of `!r`, including any write by
  that last evaluation of `p`. The loop can run zero times.

For example, this returns `2`. The first predicate writes even though
the second fails. The loop body is never evaluated.

```clojure
(let-mut [!0]
  (do (set! !0 1)
      (while (and (set! !0 2) (= !0 3)) nil)
      !0))
```

## Strings and cursors

A character represents one Unicode scalar, written e.g. `\a`, `\space`,
`\u03bb` or `(char "👋")`. A cursor is an opaque boundary in one particular
string. `str/zero` denotes its beginning. A host can use byte offsets or
UTF-16 indices internally. Never perform Matchless integer arithmetic on
a cursor or transfer a nontrivial cursor to another subject.

* `(str/slice s i j)` returns the half-open range `[i,j)`. A `nil` end
  means the end of `s`. Empty slices are valid.
* `(str/find? mode s i limit "lit" !a !b)` searches within `[i,limit)`.
  `:prefix` must start at `i`, `:suffix` must end at `limit`, and
  `:anywhere` takes the first occurrence that fits. A `nil` limit means
  the subject end. Success writes the start and exclusive end of the
  match. A match extending past the limit fails.
* `(str/next? mode s i !ch !end)` fails at the end. Otherwise `:advance`
  consumes one scalar. `:require-end` also requires that it was the last
  scalar. Success writes the character and the cursor after it.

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

Evaluating a main yields its value. An entry type selects a runner and
can be more general than the value's inferred type. Use the entry as
encoded. Type constants are strings such as `"Bosatsu/Predef::Test"`.
Type applications are lists and quantified entries can have forms such
as `(exists [a] ("Jobs::Work" a))`. Resolve a type's package using the
entry's origin and the same one-step dependency lookup as for globals.
Hosts can dispatch by exact entry form and resolved origin. They need
no type inference or subtype search. A main without an entry imposes
no runner. A test always has one. Reject a requested runner that the host
does not implement.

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
