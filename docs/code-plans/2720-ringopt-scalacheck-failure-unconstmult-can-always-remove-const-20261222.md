# Code Plan #2720

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2720` RingOpt scalacheck failure: unConstMult can always remove * const (20261222)
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Restore constant extraction for nested products containing an addition that evaluates to -1. Extend the existing `unConstMult` addition-result filter so constant signs reach the enclosing coefficient, and add deterministic and generated regressions before the repair. Preserve the public extraction laws and operation-count guard.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

At initial authoring, HEAD is `a9543c1409ecbf4eed8a56e7843cb6527e3fbb2c` and the working tree is clean. The issue context contains no retained human scope amendments or ancestor dependencies. Read `coding_style.md` and `pre_pr_review_guidance.md`.

Reproduced against the checkout's compiled JVM code through `coreJVM/console`, without source edits: both multiplication orders for `x * (y * (0 + -1))` and constant 2 return `None`, and an assertion requiring extraction fails. Also checked the reported bounded family: four constant-sum spellings, four product placements, and every pair of `Symbol(0)`/`Symbol(1)` produce 64 expressions; all 512 extraction attempts fail across constants 2, -2, 3, -3 and both outer multiplication orders. All six nearby passing examples from the issue still pass.

The original minimized product has `OpCounts(3,1,0)`. The intermediate candidate containing a nested negation has `OpCounts(2,0,1)` and is correctly rejected; the desired negative-coefficient candidate has `OpCounts(2,0,0)`.

## Problem

The existing law requires `(e * Integer(c)).unConstMult` and `(Integer(c) * e).unConstMult` to be defined whenever c is neither 0, 1 nor -1. A nested product containing a constant addition equal to -1 violates that law. The local `Add` filter discards the computed sign inside multiplication even when its residual is `One`. Subsequent `checkMult` simplification introduces a nested `Neg`, which the existing top-level fixing pass does not absorb. The final componentwise cost check then rejects extraction. The repair must preserve that sign without weakening cost validation or exposing unit coefficients through the public API.

## Steps

1. [x] `step_1` Lock in the constant-sum sign regression

Change only `core/src/test/scala/dev/bosatsu/RingOptLaws.scala` in this step. Add the issue's exact minimized tuple `(Mult(Symbol(BigInt(0)), Mult(Symbol(BigInt(1)), Add(Zero, Integer(BigInt(-1))))), BigInt(2))` to the existing `unConstMult can always remove * const` regression list.

Add a nearby focused property for constant-sum signs inside products. Use a small local checking function taking two symbolic expressions, a raw constant sum equal to -1, and an outer coefficient c with absolute value at least 2. Construct all four products `x * (y * k)`, `x * (k * y)`, `(x * k) * y`, and `(k * x) * y`, then multiply each by c on both sides. Require exactly `Some((-c, Mult(x, y)))`; also check BigInt evaluation, componentwise operation-count nonincrease, and that the returned residual has no further extraction. Keep expressions raw rather than normalizing them before calling `unConstMult`.

Before the generated checks, exercise the checking function deterministically for sums `0 + -1`, `-1 + 0`, `1 + -2`, and `-2 + 1`, both symbolic leaves chosen independently from `Symbol(0)` and `Symbol(1)`, and coefficients 2, -2, 3, -3. This covers the 512 reproduced failures without implementing an exhaustive expression enumerator. Then generate arbitrary BigInt symbol values, sums `Integer(a) + Integer(-1-a)`, and positive or negative coefficients whose magnitude is constructed as `abs(n) + 2`.

Add small boundary assertions for constant sums equal to +1 and 0 inside the same product shape: extraction with coefficient 2 should return `(2, x * y)` and canonical `(0, Zero)` respectively. Assert that standalone constant sums equal to either unit still return `None`. Compile with `sbt "coreJVM/test:compile"` and run `sbt 'coreJVM/testOnly dev.bosatsu.RingOptLaws -- *unConstMult*'`. Confirm the new negative-sum regressions fail on the unchanged production code, and record the observed failure in this step's completion notes. The test source remains in the PR and supplies the regression coverage consumed by step 2.

#### Invariants

- The exact reported counterexample fails deterministically before production changes.
- Both outer multiplication orders, all four reported inner product placements, and repeated symbols are covered.
- Successful extraction preserves value, does not increase any operation count, and extracts the negative sign into the coefficient.
- Public results exclude coefficients 1 and -1 and retain canonical zero behavior.

#### Property Tests

- Generate raw constant sums equal to -1, arbitrary BigInt symbolic values, and coefficients with absolute value at least 2; check all four placements and both multiplication orders for exact extraction, semantic equality, componentwise cost nonincrease, and residual extraction completeness.
- Retain the existing unrestricted `unConstMult can always remove * const` property and its prior regressions.

#### Assertion Tests

- Add the exact minimized issue tuple to the existing regression list.
- Exercise all 512 cases in the reproduced bounded family through the focused property's local checker.
- Check constant-sum +1 and zero product controls, and rejection of standalone unit-valued constant sums.

#### Completion Notes

Added the minimized issue tuple and focused raw-AST checks for the 512 deterministic cases, generated BigInt cases, exact extraction, evaluation, componentwise operation counts, residual extraction, and +1/0 and standalone-unit boundaries. `sbt "coreJVM/Test/compile"` succeeded; the requested legacy `coreJVM/test:compile` form was rejected by SBT 2.1.4 before compilation. The focused test run passed the boundary controls, then reproduced the defect on unchanged production code: the first negative-sum case returned `None` instead of `Some((-2, Mult(Symbol(0), Symbol(0))))`. The exact minimized regression also failed. Generated checks are present but await the repair before they can run.

2. [x] `step_2` Preserve constant signs in the existing addition filter

In `core/src/main/scala/dev/bosatsu/RingOpt.scala`, change the final filter in the local `Add` branch of `Expr.unConstMult.loop`. Inspect both the coefficient and residual. Continue allowing the existing cases, and additionally retain unit coefficients inside multiplication when the already computed residual is provably one using the existing `isOne` predicate. This lets a constant addition contribute its sign just as `Integer(-1)` already does, so the enclosing `Mult` combines it with the outer nonunit coefficient before rebuilding the residual.

Update the filter's comment to explain why constant residuals are safe while extracting unit coefficients from nonconstant additions remains restricted. Keep the public signature and type parameter, `Mult` accumulation, tail-recursive `fix`, and final `noOpCostIncrease` check. Do not add another normalization traversal, fallback extraction path, or cost model.

The complete production site inventory for this repair is this addition-result filter and its explanatory comment. Adjacent `checkMult`, `bestEffortConstMult`, `maybeDivInt`, `flattenMult`, and `GroupSum` continue using the existing extraction mechanism. Reworking their algorithms, generalizing sign extraction from nonconstant additions, exhaustive expression search, and deep-tree traversal refactors are outside this issue's scope.

Compile with `sbt "coreJVM/test:compile"`, rerun the focused extraction tests, and run `sbt 'coreJVM/testOnly dev.bosatsu.RingOptLaws'`. The step is complete when the deterministic failures from step 1 pass and the full suite's existing extraction, division, normalization, and cost properties pass. MergeXO supplies the configured `scripts/test_basic.sh` publication gate after implementation.

#### Invariants

- Progress: a constant addition equal to -1 contributes its sign to an enclosing nonunit coefficient, allowing extraction for the reported product family on either side.
- Safety: unit extraction from nonconstant addition residuals remains subject to the existing restriction.
- Every public extraction still passes through `fix` and the final componentwise operation-count guard.
- The documented public laws remain intact: semantic reconstruction, cost nonincrease with existing constant exceptions, extraction completeness, canonical zero, nonunit coefficients, and residual shape restrictions.
- The repair preserves the existing parametric API and adds no recursive traversal or retry mechanism.

#### Property Tests

- Run the generated constant-sum property and the existing `check the unConstMult laws` and `unConstMult can always remove * const` properties.
- Run the complete `RingOptLaws` suite to exercise existing callers and their semantic and cost contracts.

#### Assertion Tests

- Verify all 512 previously failing bounded cases now return the expected negative coefficient and symbol product.
- Verify the minimized expression extracts `Some((-2, Mult(Symbol(0), Symbol(1))))` in both multiplication orders.
- Verify the unit and zero boundary assertions from step 1 pass.

#### Completion Notes

Updated the existing `Add` filter in `RingOpt.scala` to retain unit coefficients when the residual is `One`, and clarified why unit extraction from nonconstant additions remains restricted. The focused tests reproduced the regression before the change and passed afterward. `sbt "coreJVM/Test/compile"`, `sbt 'coreJVM/testOnly dev.bosatsu.RingOptLaws -- *unConstMult*'`, `sbt 'coreJVM/testOnly dev.bosatsu.RingOptLaws'`, and `git diff --check` passed.
