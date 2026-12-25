# Matchless correctness and optimization tasks

Keep the shared IR small. Put pattern semantics in [StringMatcher](../../core/src/main/scala/dev/bosatsu/matchless/StringMatcher.scala)
and [PatternCompiler](../../core/src/main/scala/dev/bosatsu/matchless/PatternCompiler.scala).
Let backends choose how to scan, slice and dispatch. Preserve the evaluation order of
`And`, the effects of `Always` and `SetMut`, and the current loop exit protocol.
Those already translate to straightforward C. Avoid reintroducing a backend-specific
pattern interpreter or adding boolean nodes without a concrete use.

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

## 2. String pattern matching and dispatch

Today lowering uses `Compare` in the string domain and four Predef calls, `partition_String`,
`rpartition_String`, `uncons_String` and `tail_or_empty_String`. Most searches
represent the current position as a suffix string. The costs below come from
reviewing generated C. Record Matchless and C for each case, then measure runtime
and allocation changes separately.

### 2.1 Simplify common shapes with the existing IR

- [ ] For `"http://${_}"`, skip the unused partition in `withPrefixRest` after
  the two range comparisons. With a cursor, use a length check and a prefix
  comparison. For `"prefix:${rest}"`, slice at the known boundary without
  rechecking the prefix or allocating an option and a tuple.
- [ ] For `"${k}=${v}"`, use the two results of one partition. The search
  loop can partition up to three times to reconstruct captures. For
  `"${_}foo${_}"`, only existence matters.
- [ ] For `"${_}!"`, use one reverse partition and check for an empty right
  side. Avoid visiting every `!`. With a cursor, compare at the end directly.
- [ ] For a terminal literal, use equality on the remaining string. For one
  wildcard character followed by an ignored tail, use a nonempty test.
- [ ] Apply the shortcuts only when the continuation cannot require another split.
  Include repeated and overlapping delimiters and guard failures in regressions.
- [ ] Reconsider `buildStringSearchPlan` after consuming a deterministic prefix.
  For `"p${_}a${_}b"` on `p` followed by many `a`s with no `b`, avoid
  rescanning the same suffix for each candidate. Compare work at doubled lengths.
  Replace tests that require a particular number of loops with checks for the
  intended search behavior.

### 2.2 Represent positions without allocating suffix strings

- [ ] Prototype compiler-private intrinsics using `App(Global(...))`, following
  `Int64Intrinsics`. Keep the subject fixed and use opaque positions. Test
  success with an Int64 `Compare` against zero. A search miss returns `-1`.
  Define the contract for each operation before implementing it.

  | Operation | Result |
  | --- | --- |
  | `len(s)` | End position |
  | `match_lit(s, at, lit)` | End of an anchored match or a miss |
  | `find_lit(s, from, lit)`, `ends_lit(s, from, lit)` | Start of the first or end-anchored match in the remaining range, or a miss |
  | `next_char(s, at)`, `char_at(s, at)` | Next boundary or a miss, and the character at a known valid position |
  | `substring(s, start, end)` | Materialized capture over a half-open range |

- [ ] Keep offsets internal. Use UTF-8 bytes in C, UTF-16 units on the JVM and
  code points in Python. Only intrinsics advance positions. On retry, advance one
  code point from the candidate **start** so overlaps survive. Define empty
  literal behavior and guarantee progress. Materialize only captures needed by
  a guard or a selected branch, as late as possible.
- [ ] In C, check bounds before byte comparisons, handle embedded NULs, and
  keep the owner alive across scans. Verify both inline and heap strings.
  Avoid pointers into temporary inline values. Check conversions between runtime
  lengths and signed positions.
- [ ] If offsets prove too cumbersome, evaluate **one alternative** before
  expanding the IR. A deterministic `StringSplit` predicate could support
  prefix, suffix, find and uncons with optional output cells written only on
  success. With no outputs it is a pure test. Compare allocation, complexity
  and code size against the intrinsic prototype. Keep retry logic in Matchless.
- [ ] Carry a cursor across loop iterations when a variable is used only as
  the subject and updated only to its own suffix. Generalize [StringLoop](../../core/src/main/scala/dev/bosatsu/matchless/StringLoop.scala)
  beyond the two-argument fold. Test a three-argument tokenizer, early exit,
  reassignment, escaping suffixes and the existing optimized counting loop.

### 2.3 Share literal dispatch and measure the result

- [ ] Group keys with a shared destination, preserving source priority and guard
  fallthrough. Try recovering a dispatch table from existing comparisons first.
  Consider a shared `SwitchLit` only if lowering discards information that
  backends need. Keep the existing `SwitchVariant` fast path.
- [ ] Decode a character once for a C switch or range test. Check that
  `.'0' | .'1' | .'2'` shares its branch and remains recognizable to
  `StringLoop.countWhen`. For exact string cases try length buckets and shared
  prefixes before final equality. Compare with the current linear chain.
- [ ] Use the [JSON parser](../../test_workspace/Bosatsu/Json.bosatsu) to exercise
  common escape prefixes and four consecutive hex characters. Compare generated
  size, scans, allocations and throughput for short and long subjects, hits and
  misses. Include ASCII, multibyte, astral and embedded-NUL input. Check results
  across the interpreter, C and Python against the same reference cases.

## 3. Consistency and a smaller AST

- [x] **Unify comparisons.** [Compare](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
  takes a domain, two cheap operands and a relation. The five domains cover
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
