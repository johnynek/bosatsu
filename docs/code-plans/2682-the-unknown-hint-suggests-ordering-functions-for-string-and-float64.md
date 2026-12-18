# Code Plan #2682

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2682` The unknown == hint suggests ordering functions for String and Float64
- Pending steps: `0`
- Completed steps: `1`
- Total steps: `1`

## Summary

Correct unknown `operator ==` diagnostics to suggest `eq_Int`, `eq_Float64`, and `eq_String` according to the existing operand evidence. Preserve useful suggestions when only one operand supplies evidence, explain how to define equality when neither does, and keep relational operator hints separate.

Plan trajectory: initial steps 1; review revisions 0; review-origin steps 0.

## Current State

`core/src/main/scala/dev/bosatsu/OperatorHints.scala` supplies hints through `PackageError.unknownOperatorHint`. Its region-based traversal locates the operator application and classifies literal operands, including annotation-wrapped literals. `CallSite.has` already considers either operand independently. However, `equalityFns` selects `cmp_Float64` and `cmp_String` in its single-kind and mixed-kind branches; its fallback lists `eq_Int` alongside three comparators. The generic hint only mentions defining the operator locally. Missing-name checking precedes inference of the affected expression, so the existing hint uses source evidence rather than inferred operand types. Predef already exports Bool-returning `eq_String` and `eq_Float64`. `ErrorMessageTest` exercises unknown arithmetic and shift hints, and `OperatorTest` covers working Int equality aliases, but neither covers the reported String/Float64 diagnostics.

## Problem

Without an equality operator import, String and Float64 equality expressions receive advice to use functions returning `Comparison`, although conditional expressions require `Bool`. The same incorrect function family appears in mixed-literal and fallback suggestions. The diagnostic should use the existing equality predicates, remain helpful with evidence from only one operand, and explain Bosatsu's explicit equality-function/operator-alias convention when neither operand supplies recognized evidence.

## Technical Debt Notes

Follow-up proposal: distinguish Char from String in the existing literal classifier. `Lit.Chr` currently shares `StringLikeLit` with `Lit.Str`, causing String-function suggestions for character operands across equality, ordering, and concatenation. This is a pre-existing classification defect outside the requested Int/String/Float64 correction. Estimate 80–160 changed production and test lines to separate the categories and cover affected hints.

## Steps

1. [x] `step_1` Correct equality hints and cover their diagnostic and import behavior

Extend the existing `OperatorHints` mechanism in `core/src/main/scala/dev/bosatsu/OperatorHints.scala`. In `equalityFns`, replace `cmp_Float64` with `eq_Float64` and `cmp_String` with `eq_String` in both the single-kind and mixed-kind branches. Make the no-evidence fallback contain exactly `eq_Int`, `eq_Float64`, and `eq_String`, retaining deterministic ordering and the existing formatter. Preserve `CallSite.has` checking both operands: a recognized literal on either side must suffice even when the other side is an unannotated bound parameter.

For unknown `==` with no recognized operand evidence, extend the existing hint rendering to explain that Bosatsu has no built-in equality operator: use or define an equality function for the relevant type, then import it as `operator ==` or define a local operator alias. Present the fallback Predef predicates as possible choices rather than universal equality. Apply the same guidance when no matching call site is available. Retain the primary unknown-name error. This wording implements the issue's explicit request to explain equality when neither side is known.

The bounded production inventory is `equalityFns` and equality-specific rendering in `hint`, using the existing call-site discovery, operand classifier, operator dispatch, and formatting. Keep `compareFns` and its `<>`, `<`, `<=`, `>`, and `>=` dispatch unchanged. Parser hints, inference, Predef definitions, runtime equality semantics, and additional literal kinds are outside this change.

Add focused diagnostic coverage beside the existing unknown-operator cases in `core/src/test/scala/dev/bosatsu/ErrorMessageTest.scala`, reusing `compileErrors` and rendering with `Colorize.None`. Use bound parameters for unknown operands so fixtures introduce no unrelated missing names. Exercise both operand orders, mixed recognized literal kinds, annotation-wrapped literals, the no-literal fallback, and a direct `OperatorHints.hint` call with empty lets. Add working String and Float64 import-alias examples to `core/src/test/scala/dev/bosatsu/OperatorTest.scala` using the existing Bosatsu test helpers; each example must use equality in a condition so a `Comparison` result cannot pass accidentally. Compile with `sbt "coreJVM/test:compile"` and run `sbt "coreJVM/testOnly dev.bosatsu.ErrorMessageTest dev.bosatsu.OperatorTest"`. MergeXO owns the separate supervised `scripts/test_basic.sh` gate.

#### Invariants

- For the in-scope Int, Float64, and String literal evidence, unknown `==` suggests the corresponding Bool-returning Predef equality predicates and never `cmp_*` functions.
- Evidence from either operand contributes independently; exchanging operands preserves the equality candidate set, including when only one operand is recognized.
- Mixed recognized literal kinds produce their distinct equality candidates without claiming that incompatible operand types become valid.
- When neither operand supplies recognized evidence, or no call site is found, the hint remains helpful and explains equality functions and explicit operator aliases.
- The primary unknown-name diagnostic remains an error; hints neither introduce an implicit operator nor change compilation semantics.
- Relational operators retain their existing comparator suggestions through their separate dispatch.

#### Property Tests

- Use a finite exhaustive table over left/right operand categories Int literal, Float64 literal, String literal, and unannotated bound parameter. Check that recognized categories contribute their equality predicates, swapping operands preserves the candidate set, and no equality hint includes a comparator. When both categories are unknown, expect the three equality examples and general alias guidance.
- Across the existing relational operator dispatch set and representative Int, Float64, and String operands, assert that hints retain comparator names and do not receive equality-specific guidance.

#### Assertion Tests

- Compile the issue's String conditional and its Float64 counterpart without operator imports; assert the unknown `operator ==` error remains and its hint names `eq_String` or `eq_Float64`, respectively, without comparator suggestions.
- Check annotation-wrapped String and Float64 literals retain the same suggestions.
- Compile `def same(left, right): 1 if left == right else 0` without an operator definition; assert the fallback lists only the three equality predicates and explains the absence of built-in equality and the need for an equality function plus operator alias.
- Call `OperatorHints.hint` for `==` with empty lets and assert that the no-call-site fallback supplies the same equality examples and explanatory guidance.
- Run String and Float64 programs importing `eq_String` or `eq_Float64` as `operator ==`; use equal and unequal operands in conditions and verify the resulting values.

#### Completion Notes

Corrected String and Float64 equality suggestions, limited fallback candidates to `eq_Int`, `eq_Float64`, and `eq_String`, and added explicit equality and operator-alias guidance when operand evidence is absent. Added diagnostic coverage for both operand orders, mixed and annotated literals, fallback behavior, and relational-hint separation, plus working String and Float64 import-alias tests. SBT 2.1.3 rejected the plan's `coreJVM/test:compile` syntax; equivalent `sbt "coreJVM / Test / compile"` passed. `sbt "coreJVM / Test / testOnly dev.bosatsu.ErrorMessageTest dev.bosatsu.OperatorTest"` passed all 107 and 4 tests, respectively.
