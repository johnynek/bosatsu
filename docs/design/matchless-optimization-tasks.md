# Matchless correctness and optimization tasks

Plan string and list searches once in the compiler. Lower the plan through
[StringMatcher](../../core/src/main/scala/dev/bosatsu/matchless/StringMatcher.scala)
and [PatternCompiler](../../core/src/main/scala/dev/bosatsu/matchless/PatternCompiler.scala)
to `CursorZero`, three string operations and existing control flow. Backends
specialize scans, slices and dispatch. Preserve the evaluation order of `And`,
the effects of `Always` and `SetMut`, and the current loop exit protocol.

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
matching uses a `CursorZero` constant, two `BoolExpr` tests and a slice
expression.
The planner disappears during lowering. Generated code should contain direct
tests and loops with only the state the pattern needs. Track both the size
of the Matchless tree and the work in the generated code. A smaller tree
that hides a second scan or allocates a suffix is a regression.

On C, target a median cost within a few percent of a good hand-written
function **for each workload**. Compare on the same inputs and runtime
representation, including the same returned captures. Inspect the linked
machine code for repeat scans, extra branches and allocations. A large
speedup over the old lowering alone does not establish that we hit the goal.

The [cursor benchmark](matchless-cursor-spike.md) exercises this design on eleven
compiled fixtures. It includes the generated code checks, benchmark driver
and the limits of the current coverage.

### 2.1 Share the search algorithm

- [x] Replace the separate segment planners in `StringMatcher` and
  `PatternCompiler` with a shared planner parameterized by the operations for
  each sequence. Keep literal runs intact for native string search. Let list
  items use the full pattern compiler, including nested patterns and unions.
- [x] Consume the anchored prefix first, then plan the remainder. Divide it
  into fixed-width runs separated by globs (`${...}` or `*...`). A run consumes
  a known number of code points or list elements, even when the encoded byte
  length varies. Anchor the final run at the end unless a trailing glob can
  absorb the rest. A lone remaining glob takes the entire suffix. For
  strings with literal runs, check the final literal before searching the
  interior. Bound earlier searches by its start so the runs cannot overlap.
  After a mixed run, test the suffix against the remaining input. For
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
`searchFixedListWindowEarlyStop`. String lowering always uses cursors.
`StringMatcher` and `PatternCompiler` use `SequencePlan` after the prefix.
When a continuation can reject a split, the search retries from the
innermost glob outward. Otherwise it commits to each complete run once.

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
| Start and save | Start at `CursorZero` and save cursors | Start at the list and save tails |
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

Use one constant and three string operations in [Expr.scala](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala).
The subject and input cursors are `CheapExpr` operands. Modes and literal
needles are compile-time constants. A missing upper boundary denotes the
end of the subject. The output cells are optional.

| Node | Kind | Result | Outputs, in order |
|---|---|---|---|
| `CursorZero` | `StaticAtom` | Initial cursor of any string | — |
| `StringFind(mode, s, start, limit, literal, at, end)` | `BoolExpr` | A literal matches within `[start, limit)` | Start and end of match |
| `StringNext(mode, s, start, char, end)` | `BoolExpr` | One code point matches at `start` | Character and following boundary |
| `StringSlice(s, start, end)` | `Expr` | String spanning `[start, end)` | — |

`StringFindMode.Prefix` anchors at `start`, `Suffix` anchors at `limit`,
and `Anywhere` selects the first occurrence. All modes reject a reversed
range and require the whole literal to fit. For an empty literal, `Prefix`
and `Anywhere` match at `start` and `Suffix` matches at `limit`.
Skip empty runs in the planner so every retry advances.

`StringNextMode.Advance` requires at least one remaining code point.
`RequireEnd` requires exactly one. Both fail at the end. The latter checks
the decoded character's width against the remaining input **before**
publishing either output. For example, `"$.{c}"` lowers to one
`(str/next? :require-end s str/zero !0 nil)`. This removes the temporary cursor,
end lookup and comparison. Calling a typed `String -> Option[Char]`
external here would require eliminating a `Some` allocation on success.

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
  (and (str/find? :anywhere s str/zero nil "=" !2 !3)
       (set! !0 (str/slice s str/zero !2))
       (set! !1 (str/slice s !3 nil))))
```

The [EDN syntax](matchless-edn.md#predicates) uses `nil` for an omitted bound
or destination. A slice may be empty and requires ordered boundaries.
Empty captures remain distinguishable from a failed test.

Cursors are opaque in Matchless. Only `CursorZero` (EDN `str/zero`) and
the position outputs of successful `StringFind` and `StringNext` operations
produce cursors. A cursor may be copied, saved in a cell and used again
on the same subject. Matchless never inspects its bits, compares it or
does arithmetic on it. In particular, integer zero cannot seed a scan.
A loop initializes its cursor with `SetMut(from, CursorZero)`.

Each backend is free to choose any representation that preserves these
boundaries. C currently uses raw UTF-8 byte offsets. A `size_t` fits
directly in a `BValue`, so scanning and slicing need no tagging or decoding.
Value uses UTF-16 indices and Python uses code point indices. Converting
each result to a code point offset by counting from the start could make
a linear traversal quadratic.
No new public externals or compiler-only functions are needed.

- [x] Track destination writes in effect analysis, traversal, binder renaming
  and inlining. Check each node in the EDN round-trip and ordering laws.
- [x] Lower the three instructions in C, Python and Value. Use
  literal widths known to the backend and read and advance in one step.
- [x] Use a single C string view for a prefix, a suffix and at most one
  interior search when cursors are private and the subject is immutable.
  Check the combined minimum length first. Reuse the byte ranges for a
  split and for the tail after a character step. Fall back to individual
  instructions when reads or writes could be observed.
- [x] When a trailing capture must equal a literal to pass the first guard
  test, anchor the delimiter and literal at the end. The only possible
  split is fixed. Keep both captures available to the continuation.
- [ ] In C, keep positions unboxed in the scan, validate signed length
  conversions, check bounds before byte comparisons and handle embedded NULs.
  Keep the owner alive for inline and heap strings. Never retain a pointer
  into a temporary inline value.
- [ ] Track string captures as boundaries. Materialize only the values a
  guard reads, then any remaining live captures on success. Reuse values
  across the guard and body when the binding is unchanged.

#### Using the plans in an external backend

Start with `dev.bosatsu.codegen.CompilationSource.namespace(packages).compiled`
for a typed package map. This runs pattern lowering, local cleanup and global
inlining. The string and list lowerings share
[SequencePlan](../../core/src/main/scala/dev/bosatsu/matchless/SequencePlan.scala).
A backend consuming Matchless receives the resulting control flow. Use
`SequencePlan.build` directly when working with patterns before lowering.

The following APIs are public in `dev.bosatsu.matchless`. The
[external backend tests](../../core/src/test/scala/example/backend/MatchlessPlanningPublicApiTest.scala)
exercise them from a separate Scala package.

- Shared cleanup runs `SplitEnumProjections` after folding known tag tests.
  If all remaining reads project fields of the constructed variant, it
  replaces the box with immutable bindings in constructor order.
- Run `SplitProducts.plan` once per top-level definition and emit its `expr`.
  It first runs `SplitEnumProjections` again because the last cleanup round
  can expose a nested constructor. It then splits products and enums that
  still need tag tests, including loop-carried values.
  Backends that return unboxed fields across calls can also use `result`
  and `directCalls`.
- Match `StringLoop(fold)` on expressions and use `StringLoop.countWhen`
  for counts. `IntLoop.plan` identifies loops with signed 64-bit range proofs.
  Respect its entry guard and share the remaining proof budget across loops.
  `ExprAnalysis.stableLoopCallees` identifies calls whose dispatch can be
  prepared before a loop.
- Match `StringWindow(plan)` on predicates to fuse a bounded literal search.
  `StringWindow.HeadTail` recognizes a character step followed by a tail
  slice. `StringWindow.ExactChar` recognizes an expression that can compare
  the whole string with a literal.
- `CursorBlock.plan` assigns temporary cursors to local slots. Each step
  carries its own mapping from mutable cells to slots. Stop on the first
  failed test and preserve writes from earlier steps.
- Use `ExprTraversal.foldNodes` for structural walks, including mutable
  binders and destinations. Use `existsValue` to look for reads and
  `usedSlots` to identify the closure slots a lambda body needs.
- When a plan is unavailable, emit the original operations. Use `positions`
  on tests and slices for cursor operands, or `inputs` to include the subject.
  Read inputs before writing any `StringTest.outputs`. For example, a
  JavaScript backend can keep UTF-16 indices, advance by two code units
  for a supplementary code point and slice at the saved indices.

### 2.3 Check equivalent patterns with ScalaCheck

[SequencePatternLawsTest](../../core/src/test/scala/dev/bosatsu/matchless/SequencePatternLawsTest.scala)
extends the [exhaustive split tests](../../core/src/test/scala/dev/bosatsu/EvaluationTest.scala).
The coverage job exercises the same cursor lowering in raw and optimized
Matchless and checks both results against an independent oracle. The
[replay instructions](matchless-cursor-spike.md#reproduce) also cover
generated C and Python.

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
  to recognize a cursor step and its matching tail slice in a two-argument fold.
- [ ] Carry the cursor across iterations when the subject is used only for matching and
  updated only to its own suffix. Check a three-argument tokenizer, early
  exit, reassignment, escaping suffixes and the optimized counting loop.
- [ ] Share literal dispatch across arms using existing comparisons. Preserve
  priority, guard fallthrough and the `SwitchVariant` fast path. Decode a
  character once for a C switch or range test. Check that
  `.'0' | .'1' | .'2'` shares its branch and remains recognizable to
  `StringLoop.countWhen`. For exact strings, compare length buckets and
  shared prefix tests with the current linear chain.
- [x] [Benchmark the complete JSON parser](matchless-cursor-spike.md#json-parser)
  against hand-written C before and after introducing cursors. Measure time and GC
  allocation, including escape prefixes and four consecutive hex characters.
  Isolate the cost of `drop_ws` with a separate source copy.
- [x] In [Bosatsu/Json](../../test_workspace/Bosatsu/Json.bosatsu), consume
  only leading JSON whitespace and count the input once for the document
  budget. Use structural recursion on string chunks and escapes. [Remeasure
  the complete parser](matchless-cursor-spike.md#json-parser) and compare
  complete trees against C.
- [x] [Remove JSON transition wrappers](matchless-cursor-spike.md#parser-loop)
  with a single tail-recursive loop. Preserve stack safety and the final
  result's calling convention. The [combined measurements](matchless-cursor-spike.md#effect-of-the-loop-changes)
  also include a separate C optimization that splits nonescaping loop-carried
  enums into tag and payload locals while preserving simultaneous updates.
- [ ] Measure the remaining container frame updates, whitespace and digit
  runs, and escape-heavy strings separately. Preserve arbitrary precision
  and ordered duplicate keys.
- [ ] Measure generated code size, scans, allocations and throughput for short
  and long subjects, hits and misses. Include equivalent list workloads for
  splices, late failures and captures.

## 3. Consistency and a smaller AST

- [x] **Unify comparisons.** [Compare](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
  takes a domain, two cheap operands and a relation. The five source domains cover
  Int, Int64, Float64, String and Char. Lowering and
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
