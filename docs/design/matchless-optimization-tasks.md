# Matchless correctness and optimization tasks

Plan string and list searches once in the compiler. Lower the plan through
[StringMatcher](../../core/src/main/scala/dev/bosatsu/matchless/StringMatcher.scala)
and [PatternCompiler](../../core/src/main/scala/dev/bosatsu/matchless/PatternCompiler.scala)
to six string instructions and existing control flow. Backends specialize scans, slices and
dispatch. Preserve the evaluation order of `And`, the effects of `Always` and
`SetMut`, and the current loop exit protocol.

## 1. Correctness

- [x] **Make ordering safe for expression keys.** [Expr.scala](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
  now compares `GetEnumElement.famArities` after the existing fields. Reading
  field zero of variant one from families `[0 1]` and `[1 1]` used to produce
  one cached C function. The two reads require `get_tagless_index` and
  `get_enum_index` respectively. [Ordering tests](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessOrderTest.scala)
  exercise both `Expr` and `BoolExpr`, including changes to one field, against
  ScalaCheck order laws and independent structural equality. A [C regression](../../core/src/test/scala/dev/bosatsu/codegen/clang/ClangGenTest.scala)
  checks both lifted functions.
- [x] **Preserve the first decomposition accepted by a guard.** On `"abc"`,
  `case "${_}$.{_}${rest}" if rest matches "c": rest` now retries after
  `rest = "bc"` fails and selects `"c"`. Ambiguity analysis uses the original
  pattern. [StrPart](../../core/src/main/scala/dev/bosatsu/pattern/StrPart.scala)
  keeps the leading glob when a continuation can reject the captured suffix.
  Unguarded matches can still take the first split directly.
- [x] **Preserve separated list splices through validation.** On `[1, 2, 3]`,
  `case [*_, _, *rest] if rest matches [3]: rest` now selects `[3]`.
  [Source conversion](../../core/src/main/scala/dev/bosatsu/SourceConverter.scala)
  and Matchless use the same list conversion. It keeps the last wildcard
  between splices. Originally adjacent splices remain invalid.
- [x] **Check suffix guards against exhaustive search.** [Evaluation tests](../../core/src/test/scala/dev/bosatsu/EvaluationTest.scala)
  compare both matchers with a left-to-right enumeration of splits for all 63
  inputs of up to five items over two symbols, including an astral character.
  They exercise optimized and unoptimized evaluation, nested patterns, multiple
  wildcard separators, rejection of all candidates and competing valid splits.
- [x] **Check several captures and overlapping union arms.** The same tests
  compare all three bindings returned by `PatternCompiler.doesMatchK` with
  enumeration in arm order, then by increasing length of the first and middle
  captures. Guards can reject a split based on the middle or final capture.
- [x] **Retain the list reversal needed by captured splices.** Tree shaking
  runs before Matchless introduces `Predef.reverse`. [Codegen dependencies](../../core/src/main/scala/dev/bosatsu/TypedExpr.scala)
  now include it for a named splice followed by more items, including within
  union arms and guards. A named tail can still use the existing list directly.
- [x] **Keep initializer effects in the interpreter.** [ToValue](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
  shares the binding logic for `Let` and `LetBool`. A static body still runs
  the initializer exactly once. [Regressions](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessRegressionTest.scala)
  cover named and anonymous bindings, a false guard and short-circuiting.
- [x] **Negate every form of string equality in C.** [ClangGen](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala)
  negates the predicate after preparing its operands. Long literals containing
  NULs now share an escaped, length-delimited static string. [Codegen tests](../../core/src/test/scala/dev/bosatsu/codegen/clang/ClangGenTest.scala)
  check negation for strings, integers and Float64. [Backend tests](../../test_workspace/StringPatternBranchTests.bosatsu)
  compare equal strings and strings differing after the NUL.
- [x] **Audit effects before eliminating more bindings.** `hasSideEffect` inspects
  the captures evaluated at closure creation. `readsMutable` counts the result
  cell of a `WhileExpr` even when it runs zero iterations. `CheckVariantSet` only
  tests the tag. Regressions check capture writes before branch selection and
  reads before a later write.

## 2. String and list pattern matching

Use one compile-time algorithm to choose which positions to try, in what order,
and when to stop. A string cursor is a position in the original string. A list
cursor is the remaining list. List matching keeps the existing AST. String
matching uses four `BoolExpr` tests and two `Expr` operations.
The planner disappears during lowering. Generated code should contain direct
tests and loops with only the state the pattern needs. Track both the size
of the Matchless tree and the work in the generated code. A smaller tree
that hides a second scan or allocates a suffix is a regression.

The [cursor spike](matchless-cursor-spike.md) exercises this design on eleven
compiled fixtures. It includes the generated code checks, benchmark driver
and the limits of the current coverage.

### 2.1 Share the search algorithm

- [ ] Replace the separate segment planners in `StringMatcher` and
  `PatternCompiler` with a shared planner parameterized by the operations for
  each sequence. Keep literal runs intact for native string search. Let list
  items use the full pattern compiler, including nested patterns and unions.
- [ ] Consume the anchored prefix first, then plan the remainder. Divide it
  into fixed-width runs separated by globs (`${...}` or `*...`). A run consumes
  a known number of code points or list elements, even when the encoded byte
  length varies. Anchor the final run at the end unless a trailing glob can
  absorb the rest. A lone remaining glob takes the entire suffix. For
  strings, test an anchored final literal before searching the interior.
  Bound earlier searches by its start so the runs cannot overlap. For
  lists, consume the same runs in order on the way to the end.
- [ ] Try each unanchored run at the earliest legal position. On a partial
  match or a retry, advance one element from the candidate **start** so
  overlaps survive. For example, `"${_}aa${rest}"` on `aaa` must allow a
  guard to reject `rest = "a"` and accept `rest = ""`.
- [ ] Stop once a run matches and the remaining pattern starts with a glob
  but has no structural match. Any solution from a later position would
  also work here by letting that glob absorb the extra gap.

For example, match `"p${_}a${_}b"` and `[.'p', *_, .'a', *_, .'b']` against
`p` followed by many `a`s. After consuming `p`, the first `a` leaves a suffix
that cannot end in `b`. Trying every later `a` repeats the same failed search.
Lists already stop after the first such failure in
`searchFixedListWindowEarlyStop`. The default string lowering calls
`buildStringSearchPlan` only at entry. The spike also plans after a prefix.

- [ ] Preserve the first complete decomposition accepted by the continuation.
  Try glob lengths shortest first, varying the rightmost choice fastest.
  Exhaust each outer union arm in source order. For a union inside a list
  item, try its arms at the current position before advancing the window.
  Preserve this order even without a guard.
- [ ] Distinguish a structural miss from rejection of a particular binding.
  A failed guard can depend on an earlier capture. Resume at the next
  choice in order. Skip retries only with a proof that the continuation
  cannot distinguish them. Keep candidate bindings local until success.

### 2.2 Lower the plan to cursors

| Operation | `String` | `List[A]` |
| --- | --- | --- |
| Start and save | Start at zero and save offsets | Start at the list and save tails |
| Test exhaustion | Compare with the end position | Test for the empty constructor |
| Read and advance | Decode one code point and advance to its end | Project head and tail after the nonempty test |
| Find a run | Search for its leading literal when present | Slide a fixed window over successive tails |
| Anchor at the end | Compare a final literal directly at the end | Advance a lead cursor one run ahead of a lagging cursor |
| Capture | Slice a half-open range | Reuse a suffix or construct a bounded prefix |

- [ ] Bind the subject once. Emit comparisons, projections and `If` directly
  for deterministic tests. Use `Let` and `LetBool` to share results and
  `WhileExpr` for scans. Keep the remaining search outside the retry loop
  when a segment can commit to its first match. Avoid duplicating the
  continuation in the tree or allocating runtime iterators and closures.
- [ ] Use [ListExpr](../../core/src/main/scala/dev/bosatsu/matchless/ListExpr.scala)
  for list cursors. An ignored splice needs no accumulator. Reuse a captured
  tail directly. For a named prefix, defer reversal until a guard or the
  selected body needs the value. Avoid rebuilding it for rejected candidates
  whose guards inspect only other bindings.
#### String instructions

Use the six nodes in [Expr.scala](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala).
These are compiler operations. No public Bosatsu functions, synthetic
globals, library dependencies or source access controls are required.
Every subject and input cursor is a `CheapExpr`. Every literal is a static
string. A missing upper bound means the end of the subject.

| Node | Kind | Success or value | Optional outputs, in order |
| --- | --- | --- | --- |
| `StringPrefix(s, start, literal, end)` | `BoolExpr` | The literal matches exactly at `start` | End of match |
| `StringSuffix(s, start, literal, at)` | `BoolExpr` | The literal ends at the end of `s` and begins at or after `start` | Start of match |
| `StringFind(s, start, limit, literal, at, end)` | `BoolExpr` | First match wholly inside `[start, limit)` | Start and end of match |
| `StringNext(s, start, char, end)` | `BoolExpr` | A code point exists at `start` | Character and following boundary |
| `StringEnd(s)` | `Expr` | Boundary just past the last code point | — |
| `StringSlice(s, start, end)` | `Expr` | String spanning `[start, end)` | — |

Each test evaluates its operands before writing any `Option[LocalAnonMut]`
destinations. Two outputs must be distinct. An input may also be a destination,
as in advancing the current cursor in place. On failure return false and leave
every cell unchanged. On success write only the requested results and return
true. With no destinations a test is pure. The backend can use a membership
test or a nonempty check. There is no failure sentinel or invalid `Char` in
Matchless. A native search can still use a sentinel internally.

Use short-circuiting `And` to guard reads of successful results. A later
failure does not undo earlier writes. Keep tentative cursors private, overwrite
them on retry, and publish captures only when needed by the guard or chosen
branch. A rejected split resumes one code point after the **start** returned
by `StringFind`. Its end is already available for the right capture, even for
a multibyte delimiter. For example, the following predicate splits at the
first equals sign and writes the two captures into outer cells.

```clojure
(let-mut [!2 !3]
  (and (str/find? s 0 nil "=" !2 !3)
       (set! !0 (str/slice s 0 !2))
       (set! !1 (str/slice s !3 nil))))
```

The [EDN syntax](matchless-edn.md#predicates) uses `nil` for an omitted bound
or destination. Empty literals match at the supplied boundary in a prefix
or find, and at the subject end for a suffix. A reversed search interval
fails even for an empty needle. Skip empty runs so every retry advances.
`StringNext` fails at the end. A slice may be empty and requires ordered
boundaries. Empty captures remain distinguishable from a failed test.

Keep cursors opaque to source programs. Lowering starts at zero, obtains
all other boundaries from the same subject and compares them using
`Compare` with `CursorDomain`. This keeps cursor comparisons
separate from source integers, with zero as the only portable constant.
C stores an unsigned byte offset shifted left one bit with the low bit set.
The representation covers all 63 bits of `BSTS_STRING_MAX_LEN`, shares
the encoding of integer zero and preserves order in unsigned comparisons.
It avoids an arbitrary precision integer fallback in a bounded search.
The JVM uses UTF-16 indices and Python uses code point indices.
Comparisons preserve order across these encodings. Exposing the offset
or performing arithmetic on it would break portability. Counting from the
start to translate every cursor to a code point index could also make a
linear traversal quadratic.

- [x] Track destination writes in effect analysis, traversal, binder renaming
  and inlining. Check each node in the EDN round-trip and ordering laws.
- [x] Lower the six instructions in C, Python and Value for the spike. Use
  literal widths known to the backend and read and advance in one step.
- [ ] In C, keep positions unboxed in the scan, validate signed length
  conversions, check bounds before byte comparisons and handle embedded NULs.
  Keep the owner alive for inline and heap strings. Never retain a pointer
  into a temporary inline value.
- [ ] Track string captures as boundaries. Materialize only the values a
  guard reads, then any remaining live captures on success. Reuse values
  across the guard and body when the binding is unchanged.

### 2.3 Check equivalent patterns with ScalaCheck

[SequencePatternLawsTest](../../core/src/test/scala/dev/bosatsu/matchless/SequencePatternLawsTest.scala)
extends the [exhaustive split tests](../../core/src/test/scala/dev/bosatsu/EvaluationTest.scala).
Run the suite in separate JVMs because the compiler reads the spike flag
once. The [replay instructions](matchless-cursor-spike.md#reproduce) also
cover generated C and Python.

- [x] Generate a subject, a pattern and a guard in the common language.
  Render each case as both a `String` and a `List[Char]`. Expand a literal into
  individual characters, map `$.{c}` to `c` and `${xs}` to `*xs`, and translate
  wildcards likewise. Separate globs with at least one item. Competing
  alternatives share binders. Shrinking removes corresponding parts from
  both arms and drops conditions that would lose their binding.
- [x] Use an independent oracle over vectors of Unicode scalar values.
  Enumerate arms in order and span lengths from shortest to longest.
  Test each complete binding with the guard and take the first accepted
  result. Encode failure as `None` and success as `Some((branch, captures))`.
  Encode each captured sequence of code points in the subject's type,
  including a singleton sequence for a captured character.
- [x] **Equivalence.** Check both compiled functions against the oracle
  with default optimizations and with raw lowering and typed passes off.
  Check unions with a shared body and separate cases with distinct tags
  to observe branch priority.
- [x] **Priority and retry.** Check no guard, `if True` and a generated
  guard against the same search order. Exercise equality and prefix tests,
  guards on several captures, overlapping delimiters, repeated literals,
  competing arms and all-reject cases. Keep separate list tests for nested
  patterns and item unions.
- [x] Exercise empty inputs and captures, exact boundaries, ASCII, multibyte
  and astral characters, and embedded NULs. Replay a reproducible sample
  against the same oracle in Value, C and Python. Add minimized failures
  to the shared boundary cases.

### 2.4 Verify generated code and search cost

Use the following as acceptance tests for the cursor lowering. Record the
[Matchless output](matchless-edn.md) and generated C before and after. Check
for redundant nodes and duplicated continuations. Verify that scans avoid
temporary suffixes, partition tuples and options. Assert the work performed
and allocations independently of the number of IR loops.

| Pattern without a guard | Expected work |
| --- | --- |
| `"http://${_}"` | One bounded prefix test, no slice |
| `"prefix:${rest}"` | One prefix test and at most one live suffix slice |
| `"${k}=${v}"` | One find, reuse both boundaries, slice only live captures |
| `"${_}foo${_}"` | Existence test only |
| `"${_}!"` | One anchored suffix comparison |
| `"$.{c}end"` | Decode once and compare exactly the remaining range with `end` |
| `"$.{_}${_}"` | Nonempty test only |
| `[head, *tail]` | One nonempty test and live projections, no copy |
| `[*_, x, y]` | One traversal with a two-item lag, no prefix allocation |

- [ ] For a **fixed, flat, unguarded** pattern with constant-cost item tests
  and no nested choices, require linear search work in the input length.
  Count inspected units inside scans as well as cursor steps. Double the
  input length on the missing-`b` example in §2.1, with and without the
  prefix, and check a linear bound for both representations.
- [ ] Count candidate visits, guard calls and capture allocations separately.
  For `[*_, x, *_, y, *_] if pred(x, y)` and its string equivalent, an
  arbitrary predicate can reject all `n(n-1)/2` pairs. Preserve the required
  calls while avoiding repeated work unrelated to the guard.
- [x] Teach [StringLoop](../../core/src/main/scala/dev/bosatsu/matchless/StringLoop.scala)
  to recognize the cursor step alongside existing Predef calls in a two-argument fold.
- [ ] Carry the cursor across iterations when the subject is used only for matching and
  updated only to its own suffix. Check a three-argument tokenizer, early
  exit, reassignment, escaping suffixes and the optimized counting loop.
- [ ] Share literal dispatch across arms using existing comparisons. Preserve
  priority, guard fallthrough and the `SwitchVariant` fast path. Decode a
  character once for a C switch or range test. Check that
  `.'0' | .'1' | .'2'` shares its branch and remains recognizable to
  `StringLoop.countWhen`. For exact strings, compare length buckets and
  shared prefix tests with the current linear chain.
- [ ] Measure generated code size, scans, allocations and throughput for short
  and long subjects, hits and misses. Include the [JSON parser](../../test_workspace/Bosatsu/Json.bosatsu)
  for escape prefixes and four consecutive hex characters, and equivalent
  list workloads for splices, late failures and captures.

## 3. Consistency and a smaller AST

- [x] **Unify comparisons.** [Compare](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
  takes a domain, two cheap operands and a relation. The five source domains cover
  Int, Int64, Float64, String and Char. The spike also supports internal
  cursor comparisons. Lowering and
  [TestComparisonsDirectly](../../core/src/main/scala/dev/bosatsu/matchless/TestComparisonsDirectly.scala)
  can test `cmp_String` and `cmp_Char` directly. C recognizes Int zero on
  either side. String and Char ordering uses Unicode code points. Float64
  comparisons use the runtime total order while keys retain the literal bits
  for signed zeros and NaN payloads.
- [x] **Normalize enum metadata.** `CheckVariantSet` represents singleton and
  multi-tag tests. C still emits a direct test for a single tag. Mixed tags
  have no common size. The [EDN codec](matchless-edn.md) preserves a size
  override when the family cannot reconstruct it. Constructors and projections
  derive arity from the family when needed and cache it to avoid repeated
  indexing into a linked list. Lowering can reuse the arity from `DataRepr`.
- [x] **Clarify what can be duplicated.** `Expr.isStable` excludes writes and
  mutable reads, including projections of mutable cells. Inlining, sinking
  and hoisting share that check. Comparison lowering snapshots a mutable left
  operand before an effectful right operand. [CheapExpr](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
  limits operands to references, literals and field reads. The goal is to
  avoid fresh allocation per use. The cost model also counts `PrevNat` of
  a cheap operand as inexpensive. It remains an `Expr` because its input
  can be a computation whose effects must run exactly once.
- [x] **Consolidate builtin recognition.** [PredefNames](../../core/src/main/scala/dev/bosatsu/PredefName.scala)
  supplies checked identifiers. `PredefGlobal` verifies the package, and
  [BuiltinCompareDomain](../../core/src/main/scala/dev/bosatsu/matchless/BuiltinCompareDomain.scala)
  recognizes comparison and equality calls. String counting and C codegen
  share `IntLoop.unitStep`. Int64 intrinsics retain their separate lookup.
- [x] **Audit variance.** Immutable nodes are covariant in the origin type.
  The C generator uses its existing origin type for calls, lambdas and loops.
- [x] **Check the whole IR.** Traversals visit both operands. The
  [EDN properties](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessEdnTest.scala)
  and [order laws](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessOrderTest.scala)
  cover raw trees. [Regression tests](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessRegressionTest.scala)
  check lowering, evaluation order and interpreter results. Backend tests
  check the C operations and Python code point ordering.
