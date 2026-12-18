# Code Plan #2680

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2680` Dict.add_key increments cached ancestor sizes when replacing an existing binding
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Preserve cached subtree sizes when `Dict.add_key` replaces an existing binding. First add regressions and insertion-history properties against the real Predef implementation, then rebuild both recursive insertion branches with the existing `branch_s` helper.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

Initial authoring inspected main at `ffc8ff495` and read `coding_style.md`, `pre_pr_review_guidance.md`, the issue context, and retained human context. No additional ancestor requirements or accepted scope amendments were present.

The JVM reproduction was confirmed after `sbt -batch 'cli/assembly'`, using a scratch package extracted from the current AVL and Dict definitions. Inserting `(2, 20)` and `(1, 10)`, then replacing key 1 with 11, returned cached size versus item count `[3, 2]`. Mirroring the overwrite to key 3 under root 2 also returned `[3, 2]`; writing the same existing pair twice returned `[4, 2]`. Replacing the root itself returned `[2, 2]`. A deeper overwrite after inserting keys `[4, 2, 6, 1]` returned `[5, 4]`.

`add_key` delegates to private `add_item`. Its matched-node branch preserves metadata, while both recursive return branches call `branch(s.add(1), ...)`. Existing `branch_s` computes size from cached child sizes and is already used by rotations. Existing dictionary evaluation tests and workspace properties check public contents rather than cached sizes. Scala evaluation can inspect the private `Value` representation without changing Bosatsu exports. Predef snapshots are generated automatically by the existing sbt source generator, and `PrecompiledPredefTest` checks their agreement with source compilation. No tracked files were changed during planning.

## Problem

Replacing an existing dictionary binding below the root leaves the number of keys unchanged, but every returning `LT` or `GT` branch in `add_item` assumes insertion grew its child and increments the old cached size. The public `items` traversal still returns the correct bindings, so content-only tests miss the corrupted metadata. The repair must maintain exact cached counts throughout insertion and replacement, including overwrites on either side of the root and repeated writes of the same value.

The production boundary is the insertion-only family reached through `add_key` and `add_item`. Its complete construction-site inventory is the empty-tree case, matched-node case, recursive `LT` and `GT` returns, and existing balancing rotations. The two recursive returns require repair; rotations already use `branch_s`. Removal, host-side dictionary construction, compiler and backend internals, representation changes, and new public cache accessors are outside this fix.

## Technical Debt Notes

Separate follow-up proposal: repair cached sizes when removing an absent key. `remove_item` decrements ancestor sizes unconditionally on recursive LT/GT returns even when no node was removed. During planning, removing missing key 3 from the dictionary built with keys [2, 1] reproduced cached size versus binding count [1, 2]. This is pre-existing removal behavior outside the issue's add_key operation family. A follow-up should reuse child-derived reconstruction for removal paths and add focused absent-key and removal-history cache properties. Estimated total production and test churn: 80–160 lines.

## Steps

1. [x] `step_1` Add failing cache regressions and insertion-history properties

Add `core/src/test/scala/dev/bosatsu/DictTest.scala` as a focused `munit.ScalaCheckSuite` using `ParTest`. Exercise the actual bundled Predef through `LibraryEvaluation.fromPackageMap(PackageMap.empty + PackageMap.predefCompiled, Predef.jvmExternals)`. Resolve `empty_Dict`, `add_key`, `get_key`, and `items` with `evaluateNameValue`, and invoke the resulting functions with `Value.applyAll` and `NonEmptyList`. Supply the integer `Order` as its existing single-field function representation, using a `Value.FnValue` that delegates comparison to `PredefImpl.cmp_Int`. Initialize evaluated functions lazily after the suite's execution context is available and reuse them across generated examples.

Keep representation inspection local to this suite. Following the representation already documented in `Value.VDict`, extract the dictionary's tree from its two-field `ProductValue`; inspect `SumValue` variant 0 as empty and variant 1 as a branch containing size, height, item, left, and right. Use ordinary `Value` patterns and `VInt` extraction, with useful failures for unexpected shapes. Recursively calculate actual node counts independently of cached sizes and assert each branch's cached count equals its actual count. Do not copy the Bosatsu AVL implementation or expose private constructors.

Add explicit cases for the reported left overwrite, its right-side mirror, repeated writes of an identical existing pair, a root overwrite, and a deeper overwrite using insertion order `[4, 2, 6, 1]`. Check the original dictionary remains unchanged and the resulting public bindings contain the latest value. Include empty and fresh-insertion controls, plus insertion orders `[3, 2, 1]`, `[1, 2, 3]`, `[3, 1, 2]`, and `[1, 3, 2]` to cover cache maintenance through existing rotations.

Add a bounded ScalaCheck property over insertion histories, for example at most 64 integer pairs with keys drawn from a small range. Deliberately include overwriting an existing key and repeating that exact pair. Starting from an evaluated empty dictionary, apply each operation and check every prefix against an immutable `SortedMap[Int, Int]` reference. Validate every subtree's cache, root cardinality, ordered `items`, and lookup of the written key. Keep the oracle and tree inspection independent of the production size calculation.

Run `sbt 'coreJVM/testOnly dev.bosatsu.DictTest'` before changing production code. Confirm the overwrite cases fail on cached counts while content assertions and insertion-only controls pass. Record the observed failure details in this step's completion notes; the committed test suite is the artifact consumed by step 2 and remains in the PR.

#### Invariants

- For dictionaries built from empty using only add_key, every cached subtree size equals the independently counted number of nodes.
- Replacing an existing key, including writing the same value again, preserves cardinality at every ancestor.
- Adding a previously absent key increases dictionary cardinality by exactly one.
- Public contents use the most recently written value, retain other bindings, and leave earlier immutable dictionaries unchanged.
- Regression coverage executes the repository's Predef implementation without changing its exports or maintaining a duplicate AVL implementation.

#### Property Tests

- For every prefix of a bounded insertion history containing fresh keys, overwrites, and identical repeated writes, recursively validate all cached subtree sizes and compare root cardinality and ordered items with a SortedMap[Int, Int] reference.
- After each generated write, get_key returns the newly written value and the independently counted binding total equals the reference cardinality.

#### Assertion Tests

- Insert (2, 20), then (1, 10), then overwrite key 1 with 11: cached size and actual binding count must both be 2, and lookup must return 11.
- Mirror the regression with key 3 below root 2, and repeat an identical existing pair twice; cardinality must remain 2.
- Overwrite the root and a deeper descendant after inserting keys [4, 2, 6, 1]; validate every subtree and preserve the original dictionaries.
- Validate empty dictionaries, fresh insertions, and all four three-key rotation orders with independent subtree counts and expected public bindings.

#### Completion Notes

Added the Predef-backed `DictTest` with independent subtree counts, overwrite and rotation cases, and a bounded insertion-history property. Before any production edit, ran `sbt 'coreJVM/testOnly dev.bosatsu.DictTest'`: public bindings and lookups passed before metadata assertions; left/right and deeper overwrites reported cached size 3 versus actual 2, and repeating the same pair reported 4 versus 2. The property shrank to `(-1,0), (0,0), (0,0)` and reproduced 3 versus 2. Empty/fresh insertion, root overwrite, and all four rotation controls had no failures. The suite exits failed on the intended regressions; `git diff --check` passed.

2. [x] `step_2` Recompute insertion ancestor sizes with branch_s

In `core/src/main/resources/bosatsu/predef.bosatsu`, change both recursive return branches of `add_item`: after updating the left or right child, construct the ancestor with `branch_s(item0, left, right).balance()` instead of `branch(s.add(1), item0, left, right).balance()`. Preserve the empty case, the matched-node replacement case, comparator behavior, and balancing algorithm. This extends the existing child-derived metadata construction used by rotations and fixes both manifestations at their shared insertion boundary. It requires no preliminary membership lookup, growth flag, recursive size traversal, public API change, or snapshot-generation change.

Use the committed `DictTest.scala` from step 1 as the acceptance artifact. Compile with `sbt 'coreJVM/test:compile'`, then run `sbt 'coreJVM/testOnly dev.bosatsu.DictTest dev.bosatsu.EvaluationTest dev.bosatsu.PrecompiledPredefTest'`. The new regressions and properties must pass, existing dictionary evaluation behavior must remain correct, and generated Predef snapshots must still match source compilation. Let the existing sbt source generator rebuild managed snapshots; do not hand-edit or commit generated output. Follow the surrounding style and do not run scalafmt.

The family should remain a small production change plus one focused test suite, well below the cumulative 1000-line guideline. MergeXO owns the subsequent required `scripts/test_basic.sh` gate with its configured 2400-second timeout; this step needs no separate full-gate execution or waiting step.

#### Invariants

- Every recursive insertion return derives the ancestor's cached size from its updated children, covering both LT and GT paths.
- Given valid input metadata, replacement preserves counts and fresh insertion propagates exactly one additional node through all ancestors.
- The existing EQ case replaces the stored pair while preserving subtree size and height.
- Size maintenance remains constant work per rebuilt node, preserving the existing AVL insertion complexity and balancing behavior.
- Public Dict APIs, private representation, key ordering, and latest-value semantics remain compatible.

#### Property Tests

- Run the insertion-history properties from step 1 against the repaired, automatically regenerated Predef.

#### Assertion Tests

- Run all explicit cache regressions and rotation controls from DictTest; the original counterexample must now have cached size 2 and actual binding count 2.
- Run EvaluationTest to preserve existing public dictionary operations.
- Run PrecompiledPredefTest to verify generated snapshots still agree with independently source-compiled Predef packages.

#### Completion Notes

Changed both recursive `LT` and `GT` returns in `add_item` to rebuild ancestors with `branch_s(...).balance()`, retaining the matched-node case. Before the edit, `DictTest` reproduced cached sizes 3 vs. 2 for overwrites and 4 vs. 2 for repeated writes. The planned `coreJVM/test:compile` syntax was rejected by sbt; `sbt 'coreJVM/Test/compile'` passed. The focused `DictTest`, `EvaluationTest`, and `PrecompiledPredefTest` suites passed, and `git diff --check` passed. The generator rebuilt managed Predef snapshots; no generated files were tracked.
