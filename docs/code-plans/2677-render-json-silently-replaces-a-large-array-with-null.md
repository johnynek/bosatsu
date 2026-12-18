# Code Plan #2677

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2677` render_Json silently replaces a large array with null
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Extend the existing trusted-callback recursion checking narrowly for canonical list-fold elements, enabling a complete deferred JSON node counter. Use that counter to replace the fixed rendering budget while preserving the public API and existing renderer, then verify exhaustion boundaries and complete large-array output.

Plan trajectory: initial steps 1; review revisions 0; review-origin steps 0.

## Current State

The checkpoint has no retained implementation changes: the attempted visitors and preliminary test scaffold were removed. The issue and retained maintainer comment support computing a sufficient budget before rendering; no ancestor or dependency conflict was found. `coding_style.md` and `pre_pr_review_guidance.md` were reviewed.

`render_Json` still passes 1,000,000 units to `render_tasks_with_budget` and converts None to `"null"`. The worker charges value expansions and emissions and requires another positive unit for its terminal empty-task check.

The implementation context identifies the material blocker correctly: Eval makes descent stack-safe, but callback-bound siblings lack structural descent proofs. A baseline source probe reproduced RecursionNotLexicographic for complete deferred array and object folds. The checker already provides trusted Eval.flat_map callback handling through checkApply, checkAnnotatedLambdaWithProofs, and extendProofWithStrictChildExpr; it has no corresponding canonical list-fold element rule.

An isolated planning prototype extended that existing boundary to canonical foldl_List elements only. It compiled and evaluated a complete deferred visitor over mixed containers, the repeated-row shape, and 4,096 nested singleton arrays. Four adversarial accumulator, unrelated-list, noncanonical-fold, and shadowing cases remained rejected; all 179 existing recursion-checker tests passed against the prototype. These are feasibility results, not a retained implementation or completed renderer validation. The isolated files were removed, the normal coreJVM/Test/compile command passed, and the repository worktree remains clean.

The revised pending work first lands the bounded proof extension and private counter, then wires the proven budget and completes renderer regression coverage. No part of the original pending step is marked completed.

## Problem

The shallow array containing 1,000 rows of 334 nulls exceeds the renderer's fixed work budget. Instead of returning the complete array, `render_Json` silently returns JSON for a different value. Rendering must complete for this input, and budget exhaustion must not remain a reachable outcome that callers confuse with successfully rendering `JNull`. Validation must exercise exhaustion with a small budget and independently check the large output.

## Technical Debt Notes

Necessary scope adjustment: replace the initial plan's checker-neutral traversal restriction with one narrowly justified extension of existing trusted-callback checking for canonical Bosatsu/Predef.foldl_List. Complete array/object sibling counting is rejected without the missing descent evidence; the isolated prototype demonstrates this bounded repair. It serves the requested sufficient first-pass budget, preserves recursion safety, and avoids new external functions or runtime implementations. Both replacement steps are one repair family, with approximately 500–900 changed production and test lines expected; no implementation code from the paused round remains.

Separate follow-up proposal: render_json_items_tasks and render_object_items_tasks currently construct sibling task lists with non-tail recursion. Replacing these builders with accumulator loops and adding focused width tests could improve stack safety for very wide individual containers. Estimated combined production and test churn: 100–200 lines. This is pre-existing behavior and is not needed to repair the reported JVM budget-exhaustion case.

## Steps

1. [x] `step_2_safe_fold_counting` Support complete deferred node counting

Replace the unimplementable sibling-recursion design with a narrowly scoped extension of existing trusted-callback checking, followed by a private deferred counter.

Authorization and defect witness: the maintainer suggests, “Seems like we could walk the JSON value first and in a loop compute a budget that is always >= what is needed.” The base renderer instead uses 1,000,000 units and silently returns `"null"` on exhaustion. A complete deferred visitor using list folds currently fails with `RecursionNotLexicographic` for both array children and object values. An isolated planning prototype demonstrated the repair below without retaining repository edits. The previous exclusion of all compiler changes was a plan design constraint, not an issue or human prohibition; this replacement permits only the proof extension needed by this visitor.

In `core/src/main/scala/dev/bosatsu/TypedExprRecursionCheck.scala`, extend the existing `trustedEvalFlatMapCall`/`checkApply` handling rather than introducing another checker. Recognize a fully applied canonical `Bosatsu/Predef.foldl_List(list, initial, callback)` with an immediate two-argument lambda, using the existing lambda-wrapper handling. Canonical immutable `foldl_List` passes only original list elements to the callback's second parameter. Therefore, when the list expression is equal to or smaller than a recursion target, that element binder is a strict child of that target. Grant no new proof to the accumulator binder: it can contain the original target or values returned by earlier iterations.

Reuse `checkAnnotatedLambdaWithProofs`, `withLambdaBinders`, and `extendProofWithStrictChildExpr`. Check the function, list, and initial accumulator in the outer environment. Classify the list using the outer proofs, then clear shadowed callback binders before adding the element proof, independently for each existing recursion target. Preserve existing lexicographic, Int, scope, and tail-position checks. Other call forms retain existing behavior. The enforcing boundary is the existing `checkApply` traversal of typed applications; granting this proof requires recognizing the canonical global function.

Add regressions in `core/src/test/scala/dev/bosatsu/TypedExprRecursionCheckTest.scala`. Accept nested array/object visitors and correctly scoped element binders, including an element binder shadowing the list's name. Reject recursion justified only by an accumulator, a constructed unrelated list containing the target, a local function named `foldl_List`, or an accumulator binder shadowing the source list. Preserve existing tuple-target ordering checks.

In `test_workspace/Bosatsu/Json.bosatsu`, import the existing Eval functions and add private `json_node_count_eval(value: Json) -> Eval[Int]` and `json_node_count(value: Json) -> Int`. The wrapper evaluates the deferred result. Scalars return `done(1)`. Arrays fold all elements starting with `done(1)`, using this callback shape:

```bosatsu
items.foldl_List(done(1), (acc, child) -> (
  n <- acc.flat_map()
  child_n <- defer(_ -> json_node_count_eval(child)).flat_map()
  done(n.add(child_n))
))
```

Objects use the same fold over entries, destructuring `(_, child) = item` before the deferred recursive call. Count occurrences, not distinct identities. Do not render strings, copy children into RenderTask lists, add counting fuel, or introduce external functions. Every recursive descent must remain deferred. Leave the public renderer's budget unchanged until the next step.

Create `core/src/test/scala/dev/bosatsu/BosatsuJsonTest.scala`. Use `TestUtils` to compile the actual Json module with its Char, Float64, Eval, and Lazy dependencies, caching compilation within the suite. Access private helpers through test-only definitions appended to the loaded source; keep this suite in the PR and export no production internals. Add a bounded ScalaCheck model covering nested arrays, ordered object entries, strings, booleans, nulls, and integers; compare the counter with the model's independent occurrence count. This same suite and generator will be extended by the next step.

Check scalar and empty-container counts of one, a mixed object/array count, and the issue's shared-row value count of 335,001. Construct 4,096 singleton arrays with Bosatsu `range(...).foldl_List(...)`, rather than deeply nested source literals, and require count 4,097 without stack overflow.

Compile with `sbt "coreJVM/Test/compile"` and run `sbt "coreJVM/testOnly dev.bosatsu.TypedExprRecursionCheckTest dev.bosatsu.BosatsuJsonTest"`. Follow `coding_style.md`; do not run scalafmt.

#### Invariants

- The new callback proof applies only to elements supplied by the canonical immutable list fold; it grants no descent proof to evolving accumulators.
- Existing recursion ordering, shadowing, Int-decrease, and tail-position obligations remain enforced.
- The private counter counts every Json occurrence, including every array element, object value, and repeated shared row.
- Counting performs no string rendering and uses deferred Eval descent without stack growth proportional to nesting.
- No public API, runtime implementation, external function, parser behavior, or rendering format changes in this step.

#### Property Tests

- For bounded generated Json values, the actual Bosatsu counter equals an independent model's node-occurrence count.

#### Assertion Tests

- Complete deferred array and object folds compile through TestUtils, including its optimized and unoptimized validation paths.
- Accumulator recursion, unrelated-list recursion, noncanonical folds, and unsafe shadowing remain rejected.
- Scalars and empty containers count as one; mixed containers count every value occurrence.
- The 1,000-by-334 shared-row value counts as 335,001 nodes.
- A value with 4,096 singleton-array wrappers counts as 4,097 without stack overflow.
- The existing TypedExprRecursionCheckTest suite continues to pass.

#### Completion Notes

Extended `checkApply` for fully applied canonical `Bosatsu/Predef.foldl_List` calls, granting strict descent only to the element binder; added acceptance and rejection regressions for nested visitors, accumulator shadowing, unrelated lists, and noncanonical folds. Added the private Eval-deferred JSON node counter and a cached TestUtils ScalaCheck suite against the actual Json module. Verified the 335,001-node shared-row value and 4,096 nested arrays; `sbt "coreJVM/Test/compile"` and `sbt "coreJVM/testOnly dev.bosatsu.TypedExprRecursionCheckTest dev.bosatsu.BosatsuJsonTest"` passed, including existing tuple-target ordering tests.

2. [x] `step_3_sufficient_budget_regressions` Wire sufficient budgets and verify complete rendering

Use the complete private counter from the preceding step to repair `render_Json` in `test_workspace/Bosatsu/Json.bosatsu`. Preserve `RenderTask`, `render_value_tasks`, task builders, scalar formatting, and `render_tasks_with_budget` as the rendering mechanism.

Add a private `render_budget(value: Json) -> Int` computing `json_node_count(value).mul(6).add(1)`, and replace the fixed public rendering budget with it. Document the accounting beside the helper: for N node occurrences there are N value expansions, at most 2*N scalar/delimiter emissions, and at most three additional punctuation/key emissions per parent-child edge. There are N-1 edges, and the worker needs one further positive unit to recognize an empty task list. Thus 6*N+1 is conservative. Keep all arithmetic in arbitrary-precision Bosatsu Int. Preserve the `Json -> String` signature. The existing exhaustion fallback may remain only with a comment explaining why the derived bound makes it unreachable; add no cap, retry, or public failure API.

Safety requires enough budget for every task and the terminal check. Progress requires the existing worker to finish the entire value, so exhaustion cannot substitute JSON for a different value. The production funnel is `render_Json -> render_budget -> json_node_count`; the existing task-expansion functions define the work being bounded. `eq_Json` already uses `render_Json` and needs no separate repair.

Add direct worker assertions to the existing Bosatsu module tests. Inspect the returned Option and reconstruct successful output with `concat_String(rev_parts.reverse())`. An empty task list must fail at budget zero and succeed at one. Starting with one EmitValue task, test failure immediately below and success at each minimum: JNull needs three units; either empty container needs four; a two-null array needs nine; a two-field object with scalar values needs thirteen. Check the complete successful text in each case.

Extend the existing `BosatsuJsonTest.scala` suite and its cached compilation, test-only wrappers, and bounded generator. For each generated value, check that `render_budget` makes the unchanged worker return Some, and that public rendering matches independently specified JSON text or independently parsed contents. Preserve ordered object-entry coverage, using expected text where a parser would discard ordering or duplicate entries. Do not use renderer-based `eq_Json` as the sole oracle. Also check that increasing a successful small worker budget preserves the complete output.

Construct the reported value using Bosatsu `replicate_List`: 1,000 occurrences of a row containing 334 nulls. Independently build expected text in Scala by joining null literals into a row and joining 1,000 rows. Require complete string equality and length 1,672,001. Demonstrate the base failure without branch manipulation: a test-only call to the unchanged worker with the original 1,000,000-unit budget must return None for this value, while the computed budget completes and public rendering equals the expected array.

Extend the preceding step's 4,096-deep singleton-array case to compare the complete rendered string with independently constructed opening brackets, `null`, and closing brackets. Continue evaluating the actual module assertions for escaping, large integers, floats, non-finite float strings, object order, and round trips. Keep JNull rendering distinct from JString("null").

This step completes the existing renderer repair; parser changes, equality redesign, task-builder refactoring, runtime changes, and further compiler proof rules are outside it. Compile with `sbt "coreJVM/Test/compile"` and run `sbt "coreJVM/testOnly dev.bosatsu.BosatsuJsonTest"`. Do not run scalafmt. MergeXO runs the supervised `scripts/test_basic.sh` gate after implementation; do not add a gate-only step.

#### Invariants

- The arbitrary-precision input-derived budget covers every rendering task and the final empty-task check for every finite Json value.
- The existing worker completes the entire value with the computed budget, making exhaustion-based substitution unreachable.
- Public signatures, object-entry order, escaping, numeric rendering, and non-finite float representation remain compatible.
- Tests exercise the actual Bosatsu module and independently validate complete output.
- The first-pass counter preserves successful deep rendering without introducing a nesting-dependent call stack.

#### Property Tests

- For bounded generated Json values, the computed budget makes render_tasks_with_budget return Some.
- Generated public output preserves independently expected JSON contents and ordered entries.
- Increasing a successful small worker budget preserves complete rendered output.

#### Assertion Tests

- Pin zero-budget and terminal-empty-task behavior, and immediately failing/minimally successful budgets of 3, 4, 9, and 13 for the specified values.
- The reported array exhausts the original 1,000,000-unit budget but renders exactly the independently constructed 1,672,001-character string with the computed budget.
- The 4,096-deep singleton-array value renders its complete independently expected string without stack overflow.
- JNull, JString("null"), and all existing module rendering and round-trip assertions retain their established behavior.

#### Completion Notes

Added the private input-derived `6*N+1` render budget and wired it through the existing renderer. Added worker boundary assertions and independent output checks for generated values, the 1,000-row reproduction, and 4,096 nested arrays. Verified the original 1,000,000-unit worker budget returns `None` for the reproduction and the derived budget returns the complete 1,672,001-character output. `sbt "coreJVM/Test/compile"` and `sbt "coreJVM/testOnly dev.bosatsu.BosatsuJsonTest"` passed; the suite report shows 11 tests with no failures or errors.
