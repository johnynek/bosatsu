# Code Plan #2800

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2800` Correct the unused-value hint about the package’s final value
- Pending steps: `0`
- Completed steps: `1`
- Total steps: `1`

## Summary

Correct the singular and plural unused-value hints to describe reachability from exports, the selected test, or the final top-level value in source order. Explain that the final value may itself be a test, without implying required binding names. Add focused diagnostic regressions while preserving existing reachability rules.

Plan trajectory: initial steps 1; review revisions 0; review-origin steps 0.

## Current State

`PackageError.UnusedLets.message` builds singular and plural hint lists and renders them through the existing `unusedValueMessage` helper. Both lists recommend `tests` and `main`, describing the latter as the “final non-test value.” `Package.mainValue` actually returns `tp.lets.lastOption`; test selection is handled separately by `Package.testEntry` and `testRootBindables`. `PackageCustoms.noUselessBinds` already uses those roots. `ErrorMessageTest` exercises rendered diagnostics through `unusedLetMessage`, and its singular top-level test explicitly expects the incorrect phrase. The supplied context contains no scope amendment or ancestor conflict.

## Problem

The current hint can direct users to the same unused binding that was rejected: when a test is the final binding, an earlier unused value may already be the last non-test value. Both hint variants must describe the actual reachability roots and avoid suggesting that `main` or `tests` is a required spelling. Diagnostic coverage must include a trailing test and a separate selected test followed by a final value.

## Steps

1. [x] `step_1` Correct both hint variants and cover the two package layouts

In `core/src/main/scala/dev/bosatsu/PackageError.scala`, update the two hint lists inside `UnusedLets.message`. Keep the export and `_ = <expr>` suggestions. Replace the singular test suggestion with `use it from the selected test value (if any)` and the final-value suggestion with `use it from the final top-level value in source order (which may be a test)`; use `them` in the corresponding plural suggestions. Continue using `unusedValueMessage` without changing diagnostic structure or introducing another rendering mechanism.

In `core/src/test/scala/dev/bosatsu/ErrorMessageTest.scala`, update the existing singular hint assertions and add equivalent checks to the existing plural test. Preserve their binding-region, count, and shared-hint-block checks. Add a singular regression using the issue's package body, `quote = 5` followed by `test = Assertion(5.eq_Int(5), "shipping")`. Add a plural regression with `quote = 5`, `spare = 6`, `checks = Assertion(5.eq_Int(5), "shipping")`, and finally `result = 7`, in that source order. Neither fixture needs exports. Use the existing `unusedLetMessage` helper to exercise parsing, inference, unused-value detection, and rendering together.

The complete production edit inventory is the singular and plural hint lists in `UnusedLets.message`. `Package.scala`, `PackageCustoms.scala`, local unused-binding diagnostics, CLI control flow, and other test-discovery cases are outside this change. Compile with `sbt "coreJVM/test:compile"` and run `sbt "coreJVM/testOnly dev.bosatsu.ErrorMessageTest"` while implementing. Follow the surrounding Scala style and do not run scalafmt.

#### Invariants

- Both hint variants identify exports, the selected test value, and the final top-level value in source order as ways to make a binding reachable; the final value may itself be a test.
- The hints do not require bindings named `main` or `tests` and do not describe the final value as non-test.
- Existing root selection and unused-value classification remain unchanged: the trailing-test fixture rejects only `quote`, and the separate-root fixture rejects `quote` and `spare` while retaining `checks` and `result`.
- Existing diagnostic regions, singular/plural grammar, plural counts, export and discard suggestions, and the single shared hint block are preserved.

#### Property Tests

- None recorded.

#### Assertion Tests

- Update the existing singular and plural top-level diagnostic tests to assert the corrected selected-test and final-value suggestions, including source order and the possibility of a test as the final value.
- For the trailing-test reproduction, assert `unused value 'quote'`, no unused diagnostic for `test`, and the corrected singular guidance.
- For the separate test and final-value fixture, assert unused diagnostics for `quote` and `spare`, the count of two, no unused diagnostics for `checks` or `result`, and the corrected plural guidance.
- In the affected hint tests, reject `final non-test value` and the old suggestions directing users to bindings literally named `main` or `tests`; retain existing region and shared-block assertions.

#### Completion Notes

Updated both unused-value hint variants and added diagnostic regressions for a trailing test and separate selected-test/final-value roots. `git diff --check` passed. The step's `coreJVM/test:compile` spelling was rejected by sbt 2.1.4; equivalent slash-scoped test compilation and `ErrorMessageTest` commands passed.
