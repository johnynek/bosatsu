# Code Plan #2801

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2801` Recommend loop for tail calls in the invalid recursion hint
- Pending steps: `0`
- Completed steps: `1`
- Total steps: `1`

## Summary

Update the shared invalid-recursion diagnostic to explain `loop` for tail calls and `recur` when work remains after a recursive call, while stating that termination must still be checked. Use the issue's explicitly permitted two-choice explanation because this diagnostic currently receives no tail-position classification. Cover both requested examples without changing recursion acceptance or lint behavior.

Plan trajectory: initial steps 1; review revisions 0; review-origin steps 0.

## Current State

`RecursionCheck.InvalidRecursion` in `core/src/main/scala/dev/bosatsu/RecursionCheck.scala` stores only a function name and source region. Its message unconditionally recommends replacing `match` with `recur`. The complete production construction-site inventory is `TypedExprRecursionCheck.checkApply`, for unauthorized applications of a def name, and `TypedExprRecursionCheck.checkExpr`, for unauthorized references to a def name. Both use the shared message, which `PackageError.RecursionError` renders with source context. Existing whole-function `SelfCallKind` analysis supports loop validation and recursion-form linting separately. `ErrorMessageTest.scala` contains an exact expectation for the current hint and diagnostic coverage for the tail-recursive `recur` lint and non-tail `loop` error. `TypedExprRecursionCheckTest.scala` already covers structural termination and the acceptance distinction between `loop` and `recur`. The supplied issue context contains no additional human decisions or ancestor dependencies.

## Problem

The issue's `last` example uses a tail self-call under `match`. Following the current hint produces a tail-recursive `recur`, which strict checking rejects with a second recommendation to use `loop`. The diagnostic needs to explain the appropriate recursion forms, including the non-tail case exemplified by `len(rest).add(1)`, without implying that a keyword replacement establishes decreasing recursion. The issue explicitly permits explaining both choices when this diagnostic cannot distinguish them and requires preserving termination checks and the existing tail-call lint.

## Steps

1. [x] `step_1` Clarify the shared recursion hint and cover both call forms

In `core/src/main/scala/dev/bosatsu/RecursionCheck.scala`, replace the unconditional advice in `InvalidRecursion.message` with a two-choice explanation. Retain the `invalid recursion on NAME.` prefix and use wording equivalent to: "Consider replacing `match` with `loop` if all recursive calls are in tail position, or with `recur` if work remains after a recursive call. Both forms must still pass the termination check." This implements the issue's authorized fallback through the existing shared diagnostic; keep its case-class fields, region, construction sites, and rendering path unchanged.

In `core/src/test/scala/dev/bosatsu/ErrorMessageTest.scala`, update the existing exact invalid-recursion expectation to the new wording while preserving its function name and region assertions. Add separately named diagnostic regressions using the existing `compileErrors` helper and `Colorize.None`: the issue's complete `Demo/Last` source with `last(rest)` under `match`, and an annotated list-length function whose recursive branch is `len(rest).add(1)` under `match`. Select `PackageError.RecursionError` containing `RecursionCheck.InvalidRecursion` so unrelated compilation failures cannot satisfy either test. Assert that each rendered diagnostic explains both keywords with their tail/non-tail conditions and explicitly preserves the termination obligation. Use the concrete example-based tests requested by the issue; no generated property suite is needed for this wording change.

Run `sbt "coreJVM/test:compile"` and focused tests with `sbt "coreJVM/testOnly dev.bosatsu.ErrorMessageTest dev.bosatsu.TypedExprRecursionCheckTest"`. Existing tests for tail-recursive `recur` linting, non-tail `loop` rejection, non-tail `recur` acceptance, and non-decreasing recursion provide the semantic guard coverage. Follow `coding_style.md`, including its instruction not to run scalafmt. MergeXO owns the separate supervised `scripts/test_basic.sh` gate.

The production boundary is the shared `InvalidRecursion.message`, with its two existing construction sites enumerated above. Tail-call classification, termination algorithms, lowering, CLI/cache policy, the test-only legacy checker, and documentation are outside this change.

#### Invariants

- Every production InvalidRecursion diagnostic explains `loop` for all-tail self-calls and `recur` when work remains after a self-call, as permitted by the issue's fallback.
- The hint explicitly states that either recursion form must still pass termination checking; changing a keyword does not establish decreasing recursion.
- InvalidRecursion remains a hard error with the same function name and source region.
- Existing termination checks, non-tail loop rejection, and the tail-recursive recur lint retain their current behavior.

#### Property Tests

- None recorded.

#### Assertion Tests

- Update the existing exact rendered InvalidRecursion expectation, preserving its function-name and source-region checks.
- Compile the issue's Demo/Last match example and assert that its rendered InvalidRecursion diagnostic explains loop for tail calls, recur for non-tail calls, and the continuing termination obligation.
- Compile a list-length match example containing len(rest).add(1) and assert the same conditional guidance, without presenting loop as appropriate for its non-tail call.
- Run the existing focused recursion tests covering the tail-recursive recur lint, non-tail loop rejection, non-tail recur acceptance, and rejection of non-decreasing recursive calls.

#### Completion Notes

Updated the shared `InvalidRecursion` hint, updated its exact rendered expectation, and added filtered diagnostic regressions for the `Demo/Last` tail call and `len(rest).add(1)` non-tail call. `sbt "coreJVM / Test / compile"` passed; the focused suites passed all 371 tests with no failures. SBT 2.1.4 rejected the issue-specified legacy task spelling before running, so the equivalent scoped syntax was used.
