# Code Plan #2677

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2677` render_Json silently replaces a large array with null
- Pending steps: `1`
- Completed steps: `0`
- Total steps: `1`

## Summary

Replace the fixed rendering budget with a conservative budget computed from the input JSON value. Preserve the public API and existing output format, and verify both small-budget exhaustion boundaries and the complete output of the reported large array.

Plan trajectory: initial steps 1; review revisions 0; review-origin steps 0.

## Current State

The checkout has no tracked changes. The supplied issue and human history agree on the reported failure and suggest computing a sufficient budget before rendering; no ancestor or dependency conflict was supplied. Read `coding_style.md` and `pre_pr_review_guidance.md`.

In `test_workspace/Bosatsu/Json.bosatsu`, `render_tasks_with_budget` consumes one unit for each `EmitValue` expansion and each `Emit`, and requires another positive unit to recognize an empty task list. It returns `None` on exhaustion. `render_Json` supplies 1,000,000 units and converts `None` to the successful-looking string `"null"`. Existing module tests cover representative rendering and round trips but do not exercise budget boundaries or the reported large value. The repository already provides `Bosatsu/Eval` for stack-safe structural traversals, including examples in `Bosatsu/IO/Error`.

This planning turn inspected source without changing implementation files or running tests.

## Problem

The shallow array containing 1,000 rows of 334 nulls exceeds the renderer's fixed work budget. Instead of returning the complete array, `render_Json` silently returns JSON for a different value. Rendering must complete for this input, and budget exhaustion must not remain a reachable outcome that callers confuse with successfully rendering `JNull`. Validation must exercise exhaustion with a small budget and independently check the large output.

## Technical Debt Notes

Separate follow-up proposal: `render_json_items_tasks` and `render_object_items_tasks` currently construct sibling task lists with non-tail recursion. Replacing these builders with accumulator loops and adding focused width tests could improve stack safety for very wide individual containers. Estimated combined production and test churn: 100–200 lines. This is pre-existing behavior and is not needed to repair the reported JVM budget-exhaustion case.

## Steps

1. [ ] `step_1` Derive a sufficient rendering budget and verify complete output

Extend the existing task-based renderer in `test_workspace/Bosatsu/Json.bosatsu`; retain `RenderTask`, task expansion, scalar formatting, and `render_tasks_with_budget` as the rendering mechanism.

Add a private structural counting pass that counts every occurrence of a `Json` node, including repeated occurrences of a shared row. Ignore object-key text and scalar payload lengths: rendering either produces one text task regardless of its length. Traverse array elements and object values without rendering strings or constructing a second rendering-task list. Use the existing `Bosatsu/Eval` deferred traversal pattern, with structural recursion and sibling loops, so counting does not introduce stack growth proportional to JSON nesting. Check that this helper passes the existing recursion checker before connecting it to the public renderer; reuse the existing trampoline rather than adding an external function or changing compiler recursion rules.

For node count `N`, use the conservative Bosatsu `Int` budget `6 * N + 1`. Document the bound beside the helper: there are `N` value-expansion tasks; scalar text and container delimiters contribute at most `2 * N` emission tasks; each parent-child edge contributes at most three further emissions for an object key, colon, and separator. A finite JSON tree has `N - 1` edges. The additional unit covers the final empty-task check. Bosatsu `Int` arithmetic must remain arbitrary precision. Replace the fixed constant in `render_Json` with this computed budget. Keep the `Json -> String` signature and existing successful output behavior. The existing exhaustion fallback may remain only as an explicitly documented unreachable branch under this bound; do not add another cap, retries, or a new public failure API.

Add direct boundary assertions to the existing module test suite. Check the returned option and reconstruct successful output from the returned reversed parts. In particular, an empty task list fails with budget zero and succeeds with one; `JNull` needs three units; an empty container needs four; a two-null array needs nine; and a two-field object with scalar values needs thirteen. For each value, test the minimum successful budget and the immediately preceding failing budget.

Add `core/src/test/scala/dev/bosatsu/BosatsuJsonTest.scala` using the existing `TestUtils` source-compilation and evaluation helpers. Load the actual JSON module and its Char, Float64, Eval, and Lazy dependencies, and cache compilation within the suite. Access private counting and budget-check behavior through test-only definitions appended to the loaded module source, without exporting production internals. Add a bounded ScalaCheck property over nested arrays, ordered object entries, strings, booleans, nulls, and integers. Require the computed budget to make the existing worker return `Some`, and compare public output with independently specified JSON text or the Scala JSON parser rather than using `eq_Json` as the only oracle.

In the same focused suite, construct the issue's value with Bosatsu `replicate_List`: 1,000 copies of a row containing 334 nulls. Compare the complete rendered string with expected text built independently in Scala by joining null literals, then rows. Require length 1,672,001. Confirm this assertion fails with the original fixed-budget renderer and passes with the computed budget. Add a deeply nested singleton-container case to ensure the new counting pass preserves successful rendering without stack overflow. Continue running the existing module assertions for escaping, integers, floats, non-finite float strings, ordering, and round trips.

The complete production boundary is `render_Json` and its new private budget computation; the existing worker, `render_value_tasks`, and array/object task builders define the accounting being bounded. `eq_Json` already calls `render_Json` and needs no separate repair. Parser behavior, equality redesign, task-builder refactoring, compiler/runtime changes, and public API additions are outside this change.

Compile with `sbt "coreJVM/Test/compile"` and run `sbt "coreJVM/testOnly dev.bosatsu.BosatsuJsonTest"` while iterating. Follow surrounding style without running scalafmt. MergeXO runs the supervised `scripts/test_basic.sh` gate after implementation; this step does not schedule or await that gate.

#### Invariants

- Budget safety: the input-derived budget exceeds all task-processing work, including the final empty-task check, for every finite Json value.
- Rendering progress: the existing worker completes the entire input with the computed budget, so exhaustion cannot substitute another JSON value.
- Every array element and object value occurrence contributes to the count, including repeated shared values; counting performs no string rendering.
- The counting pass preserves stack-safe handling of deeply nested values through the existing Eval mechanism.
- Public signatures, object-entry order, escaping, numeric rendering, and the established representation of non-finite floats remain compatible.
- Tests exercise the actual Bosatsu renderer and use independent expected output rather than relying exclusively on renderer-based equality.

#### Property Tests

- For bounded generated JSON values, rendering with the computed budget returns Some through render_tasks_with_budget.
- For generated values with unambiguous scalar encodings, public rendering preserves the independently expected JSON contents and ordered container entries.
- Increasing a successful small worker budget preserves the complete rendered output.

#### Assertion Tests

- Pin zero-budget and terminal-empty-task behavior, plus immediately failing and minimally successful budgets for a scalar, empty containers, a two-element array, and a two-field object.
- The reported 1,000-by-334 null array equals the independently constructed complete output and has exactly 1,672,001 characters.
- A deeply nested singleton-container value renders completely without the new counting pass overflowing the stack.
- JNull still renders as null, while JString("null") renders as a quoted string; existing scalar, escaping, object-order, and round-trip assertions continue to pass.
