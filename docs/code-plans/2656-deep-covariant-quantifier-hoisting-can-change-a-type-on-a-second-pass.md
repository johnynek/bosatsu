# Code Plan #2656

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2656` Deep covariant quantifier hoisting can change a type on a second pass
- Pending steps: `1`
- Completed steps: `2`
- Total steps: `3`

## Summary

Make `Type.hoistQuantifiersCovariantDeep` finish processing bodies exposed by existential hoisting so one invocation produces an idempotent result. Extend the existing hoister, preserving its variance, lexical-kind, capture-avoidance, and quantifier-order rules. Add failing regressions before repairing production code, including coverage through proof validation.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

At this gate revision, the checkout is clean at candidate head `cfa3a54f8e429600c676b23fcf5c8ff31d596518`. Both implementation steps are completed and remain immutable history. The supplied context contains no ancestor dependencies or captured human scope amendments.

The candidate diff already includes deterministic closed/open expected-form and idempotence regressions, a generated nested-covariant property, and a `Rebase` validation regression. Main lacks these additions. Step 1 records their pre-repair failures; stored candidate reports show all 125 `TypeTest` cases and 18 `SubtypeProofTest` cases passing, including the new regressions. The original broad idempotence property remains unchanged.

The task reports a missing-regression-coverage gate failure, but supplies no detailed rejection or matcher implementation. No custom `repo.test_file_regex` patterns are configured. Test-file recognition therefore needs verification before adding further coverage or changing production code. There are no existing pending steps to revise. One corrective step preserves the current regression diff and resolves its recognition through the existing gate configuration, with an explicit lifecycle disposition if that configuration cannot take effect before this candidate publishes.

## Problem

Moving an existential can expose a universal inside an application after that application's recursive visit has finished. The hoister inserts the exposed residual body without processing it again, leaving a legal inner hoist for the next invocation. Consequently, the existing idempotence contract fails even for a closed, well-kinded type, and a consumer that compares one-pass hoisted forms can reject equivalent presentations.

The repair must complete these newly enabled inner transformations while retaining the existing existential barrier: a universal may move within the residual argument but must not escape past an existential moved around its enclosing application. Returning the input unchanged or weakening the existing property would not satisfy the transformation's normal-form contract.

## Steps

1. [x] `step_1` Lock in exposed-body failures and their proof-validation consequence

Add regression coverage before changing production code.

In `core/src/test/scala/dev/bosatsu/rankn/TypeTest.scala`, add the issue's closed example `exists f: +* -> *. f[f[exists u. forall a. a]]` with `kindOf = _ => None`. Assert both that one invocation matches `exists f: +* -> *, u. f[forall a. f[a]]` using `sameAs` and that a second invocation is `sameAs` the first. Check the closed input and expected output have kind `Kind.Type` using `Type.kindOfOption`. Add the open counterpart with a kind callback recognizing free `f` as `Kind(Kind.Type.co)`. Include the two reported controls: omit `exists u`, and reduce to one application.

Add a small test-local ScalaCheck generator that builds one to eight nested covariant applications around `exists u. forall a. a`, optionally inserting additional freshly named unused existential wrappers at intermediate levels. Exercise both an enclosing existential binding `f` and a free `f` supplied by the callback. Check idempotence, preservation of free bound variables, and kind preservation for the closed cases. Keep the existing `NTypeGen.genDepth03` idempotence property and its normal random-seed behavior unchanged; do not modify the shared generator to avoid the failing family.

In `core/src/test/scala/dev/bosatsu/rankn/SubtypeProofTest.scala`, construct the closed input and stable expected form and assert that `Derivation.Rebase(expected, Derivation.Same).validate(TypeEnv.empty, input, expected, Map.empty)` returns `Right(())`. This exercises the existing caller rather than introducing a caller-side workaround.

Run `sbt 'coreJVM/testOnly dev.bosatsu.rankn.TypeTest dev.bosatsu.rankn.SubtypeProofTest -- --log=failure'` and confirm the new normal-form and proof regressions fail for the reported reason. Record the observed failures in this step's completion notes. The tests remain committed for the repair step; no separate evidence file is needed.

#### Invariants

- Idempotence is measured with the existing `Type.sameAs` relation.
- The regression also requires the intended hoisted shape, so an implementation that performs no transformation cannot pass.
- The original broad property and shared generators retain their existing coverage.
- The proof regression passes through the existing Rebase validation and prenex-equivalence mechanism.

#### Property Tests

- For the generated nested covariant family, H(H(t)) is sameAs H(t), including intermediate unused existential wrappers.
- Hoisting preserves free bound variables and preserves kind `*` for generated closed inputs.

#### Assertion Tests

- Closed issue example reaches the stable expected form in one invocation and remains unchanged under a second invocation.
- Open issue example reproduces the same contract with callback-provided covariance.
- Removing the unused existential or using one application remains idempotent.
- Rebase validation accepts the closed input against its stable hoisted presentation.

#### Completion Notes

Added closed and open normal-form regressions, the two reported controls, a generated nested covariant family checking idempotence, free-variable preservation and closed kinds, and the `Rebase` validation regression. `git diff --check` is clean. The focused command compiled and ran; the closed and open cases fail with the reported intermediate one-pass forms, the generated and unchanged broad idempotence properties find failures, and `Rebase` returns `NotPrenexEquivalent`. The controls pass. These failures confirm the defect for the residual-processing repair in step 2.

2. [x] `step_2` Process residual arguments after existential extraction

Repair `hoistQuantifiersCovariantDeep` in `core/src/main/scala/dev/bosatsu/rankn/Type.scala`, retaining its public signature and existing binder-selection algorithm. In the successful covariant-argument branch, after selecting movable binders and applying `unshadow` and substitution, process the residual argument again when existential binders were actually removed. Perform that processing under `kindUnder(fas1 ::: exs1, kindOf)` so moved or renamed higher-kinded variables remain available with their lexical kinds. Keep the resulting type in that argument position; do not merge a newly exposed universal into the enclosing application's lifted universal list, because the extracted existential must remain outside it. Arguments without extracted existentials should retain the existing single-visit path.

Use a method-local `Eval[Type]` worker to suspend child descent and residual revisits, following the existing `Eval` traversal idiom in this file. Sequence argument visits and the binder-accumulation fold through `Eval`, and call `.value` only at the public boundary. This confines stack-safe control flow to the changed hoister, satisfying the repository's deep-traversal guidance without refactoring other transformations. Each residual revisit processes a proper argument body after binder extraction; document that structural progress and the reason newly exposed universals remain inside the argument. Do not add repeated whole-type passes, an equality-driven stabilization loop, or an iteration limit.

Preserve the existing `outerExists` barrier, covariance checks, `occursOnlyCovariantly` eligibility test, sibling free-variable avoidance, and binder accumulation order. Add focused cases in `TypeTest.scala` for the changed residual path: multiple existential/universal alternations; a moved higher-kinded existential renamed because its name is free in a sibling; and a conflicting outer kind for that same name. Construct the latter with existing `Type.Tuple`, quantifier constructors, and `Kind` helpers so the test demonstrates that the renamed head keeps its bound covariance and the sibling remains free. Add a large covariant application-chain smoke test, built and inspected iteratively, to exercise the worker's stack behavior without relying on deeply recursive pretty-printing or normalization in the assertion.

The bounded change inventory is this hoister and regression additions in `TypeTest.scala` and `SubtypeProofTest.scala`. Reuse `kindUnder`, `unshadow`, `substituteVar`, and quantifier constructors; change those helpers only if a regression demonstrates a defect necessary to this repair. Other hoisters, general normalization, inference rules, aliases, and runtime/codegen behavior are outside this issue's repair boundary.

Run `sbt 'coreJVM/Test/compile'` and the two focused suites. Replay the original MUnit property with seed `PGN26NjVoHRXy2nTUR4_yfAresjmhsHFXfKKNDEc0WD=` and then restore normal randomized execution before finishing. Completion requires all focused regressions and existing tests in those suites to pass. MergeXO owns the subsequent `scripts/test_basic.sh` required gate with its configured 2400-second timeout.

#### Invariants

- Safety: hoist only through known covariant arguments, retain ineligible existential binders, and never move a universal across an enclosing existential barrier.
- Progress: extracting an existential completes any newly enabled processing within its residual argument before returning; a second public invocation adds no transformation under sameAs.
- Moved and renamed binders retain their lexical kinds; free sibling variables remain free and uncaptured.
- Residual recursion is structurally decreasing and suspended through the local Eval worker.
- The existing public hoister remains the enforcing boundary for its recursive processing and both prenex-equivalence operands; no caller acquires a second-pass workaround.

#### Property Tests

- Pass the targeted generated family and the unchanged broad idempotence property, including replay of the reported MUnit seed.
- Retain free-variable and closed-input kind preservation across the changed residual-processing path.

#### Assertion Tests

- Pass the closed, open, expected-shape, control, and Rebase regressions from step_1.
- Exercise alternating quantifier blocks and renamed higher-kinded heads during residual processing.
- Retain existing capture-avoidance, noncovariant-existential, unknown-kind, contravariant-position, and existential-barrier tests; add narrow missing cases for invariant and phantom argument barriers.
- Process a large iteratively constructed covariant application chain without overflowing the hoister's traversal stack.

#### Completion Notes

Moved child descent and binder accumulation in `hoistQuantifiersCovariantDeep` into a local `Eval[Type]` worker. After existential extraction, the worker revisits the residual argument under the moved or renamed binders' lexical kinds and keeps newly exposed foralls within that argument. Added coverage for multiple quantifier alternations, a renamed higher-kinded existential with a conflicting sibling kind, invariant and phantom barriers, and a deep application chain. `sbt 'coreJVM/Test/compile'` passed. The reported ScalaCheck seed reproduced the pre-fix failure after 162 successful cases and passed after the repair; the temporary seed override was removed. Both `TypeTest` and `SubtypeProofTest` passed with normal randomized execution, and `git diff --check` passed.

3. [ ] `step_3_gate_visibility` Resolve gate recognition of existing Scala regressions

Close the reported missing-regression-coverage gate using MergeXO's existing test-file recognition mechanism. The concrete discrepancy is that the candidate adds passing regressions in `core/src/test/scala/dev/bosatsu/rankn/TypeTest.scala` and `core/src/test/scala/dev/bosatsu/rankn/SubtypeProofTest.scala`, while the gate reports missing coverage. Main lacks these additions, and completed step 1 records their failures before the production repair. No pending step covers this discrepancy.

Verify how the active gate classifies those two paths and whether its supported `repo.test_file_regex` configuration needs an explicit Scala pattern. If recognition is missing, register `(^|/)src/test/scala/.*\.scala$` through the supported configuration surface, preserving existing recognition rules. Confirm the configuration contract before editing `.mergexo.toml`; do not assume a candidate-local setting changes the active gate, because repository settings are refreshed from the default branch. If recognition already succeeds, obtain the specific rejection before proposing another change; the supplied evidence does not justify additional tests by itself.

This step preserves the regression-test coverage already visible in the candidate diff: closed/open expected-form assertions, second-pass idempotence, the nested-covariant property, and the `Rebase` regression. Retain the unchanged broad property and normal randomized execution. Do not duplicate or rename suites to satisfy a heuristic, introduce a parallel test harness or detector, or change the hoister without a demonstrated behavioral failure.

Completion requires evidence from the actual matcher that both changed Scala test paths are recognized, production and plan paths are excluded, and the existing regression additions remain in the candidate diff. Record the configuration source, matching evidence, and any change in completion notes. MergeXO owns the subsequent supervised required-tests run and final regression gate.

If effective recognition requires an external configuration change or a separately merged default-branch update, return a durable human-required `replan_request` identifying that dependency and the proposed pattern. Keep this pre-PR gate requirement pending; do not require this candidate's own future merge or downgrade the requirement to technical debt.

#### Invariants

- Safety: the regression gate remains enabled and recognizes actual test sources without classifying production or plan files as tests.
- Progress: existing committed regressions can satisfy the gate once effective recognition is established; configuration lifecycle blockers are reported explicitly.
- Preserve completed history, the current regression additions, and the unchanged broad idempotence property.

#### Property Tests

- Using the actual gate matcher, verify that the proposed Scala rule recognizes the two changed test paths and excludes the changed production and code-plan paths.

#### Assertion Tests

- Both TypeTest.scala and SubtypeProofTest.scala are recognized in the candidate diff.
- Type.scala and both code-plan artifacts do not qualify as regression-test files.
- The deterministic closed/open regressions, generated idempotence property, and Rebase regression remain present.
