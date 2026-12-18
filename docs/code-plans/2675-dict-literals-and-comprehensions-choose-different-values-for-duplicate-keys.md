# Code Plan #2675

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2675` Dict literals and comprehensions choose different values for duplicate keys
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Make dictionary literals retain the last value for duplicate keys, matching comprehensions and repeated `add_key` calls in source order. Add failing regression coverage first, remove the reversal in the existing literal lowering, and document the behavior change.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

The checkout is at the reported commit, `ffc8ff495`, with no tracked changes. Read `coding_style.md`, `pre_pr_review_guidance.md`, and the supplied issue and human-context artifacts; no conflicting ancestor requirements or later scope amendments were supplied.

Reproduced the bug using the current JVM CLI: the literal `{"k": 1, "k": 2}`, comprehension `{"k": n for n in [1, 2]}`, and explicit `empty_Dict(string_Order).add_key("k", 1).add_key("k", 2)` return lookups `(Some(1), Some(2), Some(2))`. A second reproduction with non-adjacent entries and distinct expressions `k` and `concat_String(["", k])`, called with `k = "k"`, also retains `1` in the literal and `2` in both other constructions. A filtered comprehension over `[1, 2, 3]` excluding `3` correctly retains `2`.

`ListLang.genParser` preserves entry order. In `core/src/main/scala/dev/bosatsu/SourceConverter.scala`, the `DictDecl` literal branch reverses entries before traversing and folding with `add_key`. The comprehension branch uses `foldl_List`, with an optional filter that preserves the accumulator for excluded entries. Predef's `add_key` already replaces an existing binding. Existing evaluator dictionary tests cover distinct keys but miss duplicate-key precedence.

## Problem

The same ordered entries produce different dictionaries depending on whether they are written as a literal or comprehension. Reversing literal entries makes the first value win, contrary to comprehension behavior and explicit insertion. Both forms must agree with source-order insertion, including when different key expressions evaluate to the same string. Because correcting literals changes existing programs that use duplicate keys, the rule and compatibility impact must be documented.

## Steps

1. [x] `step_1` Add regressions for source-order dictionary insertion

Add tests before changing production code.

In `core/src/test/scala/dev/bosatsu/EvaluationTest.scala`, add named tests beside the existing dictionary tests using `TestUtils.evalTest` and the existing `Value.Tuple`, `VOption`, and list-value helpers. First evaluate the issue's literal and comprehension together with explicit chained insertion and require all three lookups to be `Some(2)`. Add a case inside a function taking a string parameter `k`: use the ordered entries `(k, 1)`, `("other", 9)`, and `(concat_String(["", k]), 2)`, then call it with `"k"`. Construct the dictionary as a literal, a comprehension over those pairs, and a forward `foldl_List` using `add_key`; require each complete `items()` result to equal `[("k", 2), ("other", 9)]`. This checks expression equality and retention of the unrelated binding, rather than only comparing constructions that might share a bug. Add a filtered case over values `[1, 2, 3]` whose filter excludes `3`: compare the comprehension with the literal containing the two included entries and explicit insertion of those entries, requiring `Some(2)`. Also cover an all-excluded comprehension returning an empty dictionary.

In `core/src/test/scala/dev/bosatsu/SourceConverterTest.scala`, add a bounded ScalaCheck property expressing the insertion contract. Generate lists of zero to eight string/integer pairs using a small fixed key pool and bounded integer values so duplicates occur frequently and source rendering needs no escaping machinery. Render each list as a dictionary literal and as nested explicit `add_key` calls built in list order from `empty_Dict(string_Order)`. Convert both programs and compare their `main` expressions after `eraseTags`. Use a test-local conversion helper with a Predef import constructed from `TestUtils.predefResolvedImport.items`; the existing general helper passes no imports, which would leave explicitly written Predef function names unresolved. Keep existing helpers' behavior unchanged. Include deterministic empty, singleton, and repeated-key examples alongside the property so coverage does not depend on random sampling.

Run `sbt "coreJVM/testOnly dev.bosatsu.SourceConverterTest dev.bosatsu.EvaluationTest"` and confirm the new literal-order checks fail for the reported reason on unchanged production code. Keep the tests expecting the corrected behavior; the next step makes them pass.

#### Invariants

- Literal and comprehension results must each equal explicit insertion and independently specified expected values.
- Duplicate-key precedence depends on evaluated string keys, including non-adjacent equal keys expressed differently.
- Only included comprehension entries contribute insertions; excluding a later duplicate preserves the last included value.
- The generated lowering comparison resolves explicit Predef references consistently and ignores source-location tags.

#### Property Tests

- For bounded generated entry lists, literal lowering equals explicit source-order insertion after erasing tags, including empty lists and repeated keys.

#### Assertion Tests

- The issue's literal, comprehension, and explicit insertion all look up "k" as Some(2).
- Non-adjacent entries using k and concat_String(["", k]) produce identical expected items in all three construction forms.
- A filtered comprehension excluding the final duplicate agrees with a literal and explicit insertion of the included entries.
- An all-excluded comprehension is empty; deterministic empty, singleton, and repeated-key literals satisfy the lowering contract.

#### Completion Notes

Added evaluator regressions for duplicate values, differently expressed equal keys, filtered entries, and an all-excluded comprehension, plus a bounded SourceConverter property with deterministic empty, singleton, and repeated-key cases. The focused `sbt "coreJVM/testOnly dev.bosatsu.SourceConverterTest dev.bosatsu.EvaluationTest"` run compiled and failed on the expected literal-order regressions: the literal returned `Some(1)` while comprehension and explicit insertion returned `Some(2)`, and the converter property showed reversed literal insertions. The filtered comprehension returned `Some(2)` and the all-excluded comprehension was empty.

2. [x] `step_2` Preserve literal insertion order and document duplicate-key semantics

In `core/src/main/scala/dev/bosatsu/SourceConverter.scala`, change only the `DictDecl` / `ListLang.Cons(items)` lowering: traverse `items` in source order instead of `items.reverse`, rename `revDecs` to reflect its new ordering, and retain the existing `foldLeft(empty)` and local `add` helper. Add a short comment explaining that forward insertion makes later duplicate keys replace earlier values. Continue converting and inserting every entry through the existing mechanism; do not deduplicate syntax, introduce a new dictionary constructor, or change `add_key`.

The complete relevant lowering inventory is the literal branch, unfiltered comprehension branch, and filtered comprehension branch under this single `DictDecl` match. Both comprehension variants already implement the desired rule and need no production changes. Dictionary syntax reaches this converter before inference and evaluation/code generation, so fixing this boundary covers the syntax family without backend-specific patches. Parser ordering, dictionary representation and balancing, general dictionary APIs, optimizer behavior, backend implementations, and new duplicate-key diagnostics are outside this change.

In `docs/src/main/paradox/language_guide.md`, add a dictionary literals and comprehensions subsection beside the list syntax documentation. Explain that string-key entries act like repeated `add_key` calls in source or comprehension iteration order; equal evaluated keys retain the last included value. Show the issue's literal and comprehension returning `Some(2)` and an equivalent explicit insertion example. State that literals previously retained the first duplicate value and now retain the last, matching comprehensions.

Compile with `sbt "coreJVM/test:compile"`, rerun the two focused suites from step 1, and require every new regression and existing dictionary test to pass. Validate documentation with `sbt "doc; paradox"`. Follow repository style without running scalafmt. MergeXO owns the supervised `scripts/test_basic.sh` gate after the implementable steps are complete.

#### Invariants

- Every literal entry is inserted in source order through the existing Predef add_key operation, so the last equal key supplies the retained value.
- Unfiltered comprehensions preserve iteration-order insertion; filtered comprehensions insert included entries and preserve the accumulator for excluded entries.
- Empty and singleton literals and dictionaries with distinct keys retain their observable contents and key-sorted items behavior.
- The repair adds no production entry point, representation, deduplication pass, or backend-specific behavior.
- User documentation states the duplicate-key rule and the change affecting existing literals.

#### Property Tests

- None recorded.

#### Assertion Tests

- None recorded.

#### Completion Notes

Changed `DictDecl` literal lowering to traverse and insert entries in source order through the existing `add` helper, and documented last-write-wins behavior with literal, comprehension, and explicit insertion examples. The pre-fix focused suites reproduced the defect (`Some(1)` for the literal versus `Some(2)` for the comprehension and explicit insertion). After the fix, `sbt "coreJVM/Test/compile"`, `sbt "coreJVM/testOnly dev.bosatsu.SourceConverterTest dev.bosatsu.EvaluationTest"`, and `sbt "doc; paradox"` passed. The plan's `coreJVM/test:compile` syntax was rejected by this sbt parser before compilation.
