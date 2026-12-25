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
- [ ] **Preserve the first decomposition accepted by a guard.** On `"abc"`,
  `case "${_}$.{_}${rest}" if rest matches "c": rest` must retry after
  `rest = "bc"` fails and select `"c"`. At `c527496a6`, `tool eval` falls
  through to the next branch. Naming the character and returning it with the
  rest succeeds with `(.'b', "c")`. Dropping the leading wildcard preserves
  the set of strings matched without a guard but loses the second binding.
  Audit [StrPart](../../core/src/main/scala/dev/bosatsu/pattern/StrPart.scala),
  `StringMatcher`, `Pattern.compactStrParts` and `ambiguousBindings` together.
  Check how normalization and recursion checking use the ambiguity result.
  Keep a rewrite only where it preserves the observable captures and retry order.
- [ ] **Preserve separated list splices through validation.** At the same
  revision, `case [*_, _, *rest] if rest matches [3]: rest` on `[1, 2, 3]`
  is rejected for multiple splices. The control with `[*_, x, *rest]` and
  result `(x, rest)` returns `(2, [3])`. [SourceConverter.unlistPattern](../../core/src/main/scala/dev/bosatsu/SourceConverter.scala)
  swaps `*_, _` to `_, *_`, bringing the splices together. Check
  `Pattern.ListPat.toPositionalStruct`, `compactAdjacentListGlobs` and
  `TotalityCheck`. Preserve the distinction between originally adjacent
  splices and those created by a rewrite. Verify retry behavior after validation.
- [ ] **Check both matchers against exhaustive search.** Enumerate all splits
  of short inputs in order, apply the guard and compare the resulting bindings
  or fallthrough with optimized and unoptimized evaluation. Cover rejection of
  one, several and all splits, a fixed middle, nested patterns, unions and
  `PatternCompiler.doesMatchK`. Extend the existing [guard tests](../../core/src/test/scala/dev/bosatsu/EvaluationTest.scala).
- [ ] **Keep initializer effects in the interpreter.** Check `ToValue.withScopeI`
  for `Let` and `LetBool` with a static body. Initialize a cell to zero, write
  one in an unused initializer and read the cell afterward. Require the write
  to run exactly once. Compare with compiled execution.
- [ ] **Negate every form of string equality in C.** Test `CompareLit` with
  `Ne` against a long literal containing an embedded NUL, such as `"ab\u0000cde"`.
  Exercise both equal and unequal inputs. Apply negation to the result even when
  [ClangGen](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala)
  emits setup statements for the literal. Check whether the existing escaped
  static literal representation can handle this path directly.
- [ ] **Audit effects before eliminating more bindings.** Check evaluated
  lambda captures in `hasSideEffect`, the final result cell of `WhileExpr` in
  `readsMutable`, and the purity comment on `CheckVariant`. Test a capture
  with a write and a mutable read separated from its use by a write.

## 2. String pattern matching and dispatch

Today lowering uses `CompareLit` and four Predef calls, `partition_String`,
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
  success with `CompareInt64` against zero. A search miss returns `-1`.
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

- [ ] **Unify comparisons.** Evaluate `Compare(domain, left, rel, right)` with
  cheap operands, including `Literal` and `LitInt64`. Replace `CompareLit`,
  `CompareInt`, `CompareInt64` and `CompareFloat64`. Extend
  `BuiltinCompareDomain` and `TestComparisonsDirectly` to `cmp_String` and
  `cmp_Char`. Recognize zero in the IR. Preserve evaluation order, code point
  ordering and the distinction between Float64 runtime equality and literal
  identity for signed zero and NaN payloads.
- [ ] **Normalize enum metadata.** Derive arity from the family and tag where
  possible. A set of tags with different arities has no single size. Consider
  representing `CheckVariant` as a singleton `CheckVariantSet` while retaining
  specialized C output. Account for `MakeEnum`, projections, ordering and raw
  [EDN](matchless-edn.md) round trips, including explicitly supplied sizes.
- [ ] **Clarify what can be duplicated.** Separate purity from stability across
  writes. A read of `LocalAnonMut` can observe a later update. Share this
  analysis between passes. Evaluate making `PrevNat` a cheap projection with
  a cheap input, binding a computed argument exactly once.
- [ ] **Consolidate builtin recognition.** Share typed identifiers and extractors
  for integer operations, comparisons and string operations across lowering,
  `IntLoop`, `StringLoop` and code generators. Keep private intrinsics separate
  from the source-facing Predef API.
- [ ] **Audit variance.** Check whether consistent covariance across immutable
  node types removes the need for narrowed type parameters in code generation.
  Retain the current signatures if changing them would weaken type inference.
- [ ] For any IR change, update the traversal, effect analysis, ordering, EDN
  codecs and generators together. Exercise raw and lowered trees, interpreter
  behavior and generated code before accepting a new primitive.
