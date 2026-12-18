# Code Plan #2675

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2675` Dict literals and comprehensions choose different values for duplicate keys
- Pending steps: `1`
- Completed steps: `2`
- Total steps: `3`

## Summary

Retain the implemented source-order dictionary literal repair, duplicate-key documentation, and regression tests. Resolve the reported coverage gate failure through existing Scala test-file discovery, preserving the substantive tests already visible in the candidate diff and respecting the pre-publication configuration boundary.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

At candidate head `2f20fe0bf1a50002ad5c6a87d0c9e3f1bde3f371`, both original steps are completed and the worktree is clean. The candidate removes literal-entry reversal in the existing SourceConverter lowering and documents last-write-wins semantics. Its diff against `main` contains evaluator regressions for the reported example, differently expressed equal keys, unrelated bindings, and filtered comprehensions, plus a bounded converter insertion-order property with deterministic edge cases. Completion notes record the expected pre-fix failures and successful focused tests after the repair; this planning turn did not rerun those suites.

The regression-test gate nevertheless reported missing coverage. No detailed detector report was supplied, so absent semantic coverage is not established. The supplied configuration lists no `repo.test_file_regex` patterns, and `.mergexo.toml` contains none. A locally checked Scala test-path regex recognizes both changed test files while rejecting the changed production and documentation files. The corrective pending step addresses discovery while preserving the existing regression coverage and explicitly handles the default-branch configuration lifecycle.

Read the issue, available human-context history, coding guidelines, and review guidance. No conflicting ancestor requirement or accepted scope amendment was supplied.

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

3. [ ] `step_3` Resolve Scala regression-test discovery

Resolve the reported regression-test coverage gate failure through the existing `repo.test_file_regex` configuration mechanism. Both existing steps are completed, so no pending step can absorb this correction. The candidate already adds substantive regressions in `core/src/test/scala/dev/bosatsu/EvaluationTest.scala` and `core/src/test/scala/dev/bosatsu/SourceConverterTest.scala`; the supplied configuration lists no test-file patterns. Missing test content has not been demonstrated. This step serves the issue's requirement: “Test both forms against explicit insertion, including distinct expressions that evaluate to the same key.”

Check the available gate diagnostics and supported configuration source before changing classification. If candidate-owned `.mergexo.toml` settings are consumed by this pre-PR gate, add a top-level `test_file_regex` array containing the TOML literal string `'(^|/)src/test/scala/.*Test\.scala$'`. This extends existing test discovery; do not add another detector, rename tests to evade classification, broaden matching to production files, or duplicate existing tests.

Preserve the current candidate diff's evaluator assertions for literal/comprehension/explicit-insertion agreement, differently expressed equal keys, unrelated bindings, and filtered comprehensions. Preserve the bounded converter property and deterministic empty, singleton, and repeated-key cases. Keep the source-order lowering repair and duplicate-key documentation.

Validate the TOML with `tomllib`, compile the configured regex with `re`, and apply it to paths from `git diff --name-only main...HEAD`. Both changed Scala test files must match; `SourceConverter.scala`, documentation, and plan artifacts must not. These repository-local checks establish classification before publication. The completed steps record focused red/green test runs; rerun the focused suites only if their test code changes. MergeXO owns the supervised required-tests run.

Respect the configuration lifecycle: `.mergexo.toml` says policy is refreshed from the default branch. Do not assume a candidate-only setting changes the active gate. If this gate requires default-branch or service policy that the candidate cannot supply before publication, preserve this step as pending and return a human-required `replan_request` identifying the independent configuration prerequisite and the existing test evidence. Never require this candidate's own merge, mark that prerequisite satisfied without evidence, or weaken the coverage gate.

#### Invariants

- The current candidate retains executable regressions for the reported duplicate-key behavior and differently expressed equal keys.
- Test discovery classifies Scala test sources without treating production code or documentation as regression coverage.
- The correction extends existing test discovery without changing dictionary semantics or adding duplicate test machinery.
- Completion does not depend on this candidate merging before publication.

#### Property Tests

- Preserve the existing bounded property that literal lowering equals explicit insertion in source order after erasing tags.

#### Assertion Tests

- The configured regex matches EvaluationTest.scala and SourceConverterTest.scala in the candidate diff.
- The regex rejects the changed production Scala file, language guide, and code-plan artifacts.
- Preserve the existing assertions that literal, comprehension, and explicit insertion retain Some(2), including differently expressed equal keys.
- Any claim that configuration repairs the active gate identifies a supported pre-publication configuration source.
