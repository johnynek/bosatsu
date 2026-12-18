# Code Plan #2683

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2683` absolute_path can fail on an absolute input when the working directory is gone
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Make `absolute_path` return an absolute input unchanged without evaluating `working_dir`, while preserving relative-path error propagation and lexical joining. Reuse the existing `Bosatsu/IO/Path.is_absolute` predicate rather than introducing another classifier.

The bounded production scope is `Path.bosatsu`'s export list and `System.bosatsu`'s imports and `absolute_path` implementation. `path_join` continues using the same predicate. Runtime bindings, path parsing rules, filesystem canonicalization, and unrelated system-information behavior are outside scope.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

The checkout is at `ffc8ff495` on the supplied base, with no repository edits made during planning. The issue context contains no additional human decisions or ancestor dependencies. `coding_style.md` and `pre_pr_review_guidance.md` have been reviewed.

`test_workspace/Bosatsu/IO/System.bosatsu` implements `absolute_path` as `working_dir.map(cwd -> path_join(cwd, path))`. `test_workspace/Bosatsu/IO/Path.bosatsu` already defines a private, byte-aware `is_absolute` predicate that `path_join` uses, including Windows drive-path handling. Exporting that existing predicate makes it available to `System` without duplicating classification.

Planning reproduced the defect through freshly transpiled workspace packages and the checked-in Python external bindings. Injecting `ENOENT` from `os.getcwdb` made both `/` and `/link/../child` return `NotFound("working_dir")`, with one cwd read each. Relative inputs `child` and `../child` propagated the same failure. Running from an actually removed empty directory also made `absolute_path("/")` return `NotFound`. With a healthy mocked cwd, absolute inputs retained their bytes and `link/../child` became `/base/link/../child` without normalization.

`test_python.sh` already tests removed-directory failure for `working_dir`, but does not exercise `absolute_path` there. `core/src/test/scala/dev/bosatsu/EvaluationTest.scala` already loads real IO workspace sources and evaluates them through `TestUtils.testInferred`, `LibraryEvaluation`, and configurable `Externals`; its IO source inventory currently omits `System.bosatsu`.

## Problem

`absolute_path` promises to return an absolute input unchanged, but its unconditional cwd effect can fail before `path_join` recognizes that input. Removing the current directory therefore breaks operations that need no working directory at all.

The required safety behavior is that an absolute input succeeds unchanged without reading cwd or resolving filesystem objects. The corresponding relative-path behavior must remain intact: evaluate the existing cwd effect, propagate its failure unchanged, or return the existing lexical join when it succeeds. Both branches must preserve path bytes, separators, and `..`; canonicalization would change symlink semantics.

## Steps

1. [x] `step_1` Add failing regressions for cwd-independent absolute paths

Extend `core/src/test/scala/dev/bosatsu/EvaluationTest.scala` using its existing IO evaluation mechanism. Add the real `test_workspace/Bosatsu/IO/System.bosatsu` source to the test fixture's package inventory. Use `munit.ScalaCheckSuite` in place of `munit.FunSuite` so this suite can express generated-path contracts alongside its existing example tests. Compile the fixture once and reuse evaluated functions across generated inputs rather than recompiling Bosatsu per trial.

Use `Predef.jvmExternals.add` with `ReservedPackage.IoSystem.external("working_dir")` to supply a deferred effect that records executions and either raises a recognizable `NotFound` or returns a fixed absolute cwd. Override `ReservedPackage.IoPath.external("path_sep")` where needed to exercise POSIX and Windows classification independently of the host. Keep overrides local to each fixture. Parse inputs through the actual Bosatsu path constructors, call the actual `absolute_path`, and compare returned path bytes or the original error value through the existing evaluator and Prog runner. Do not duplicate `absolute_path` in the fixture.

Add focused Python integration assertions beside the existing system-information checks in `test_python.sh`. Import the transpiled `Bosatsu.IO.System` and `Bosatsu.IO.Path` modules. On POSIX, patch `os.getcwdb` to raise `OSError(errno.ENOENT, ...)`, then assert that `/` succeeds unchanged without invoking the mock and that a relative input propagates `NotFound` after invoking it. Use the existing runtime result helpers and byte inspection conventions.

Run the new focused JVM regressions and the Python checks against the unchanged production implementation. Confirm that absolute-input assertions fail for the reported reason while relative-error and healthy-cwd controls pass. Keep the tests enabled and retain them in the PR; step 2 repairs the implementation and reruns these committed test surfaces.

#### Invariants

- Regression coverage executes the real workspace implementation through existing evaluation and transpilation mechanisms.
- Absolute inputs must return their stored bytes unchanged and execute the cwd effect zero times, including when that effect would fail.
- Relative inputs must retain the existing deferred cwd effect, failure propagation, and lexical success behavior.
- Failure injection must be local and deterministic; tests must not change the test runner's working directory.

#### Property Tests

- Generate bounded non-NUL POSIX byte tails, including non-UTF-8 bytes. Prefix each with `/` and assert that absolute_path succeeds with identical bytes under a failing cwd effect, with zero effect executions.
- Prefix generated non-NUL tails with `relative/`. Under a failing cwd effect, assert propagation of the original NotFound value; under fixed cwd values with and without a trailing slash, assert the exact lexical concatenation and preservation of the input bytes.

#### Assertion Tests

- Pin the concrete `/` regression with injected NotFound in the JVM evaluator and injected ENOENT in the transpiled Python runtime.
- Check absolute `/link/../child` and relative `link/../child` without collapsing `..`, including healthy-cwd absolute behavior.
- With a mocked Windows separator, cover drive-absolute `C:/child`, UNC `//server/share/child`, and an ordinary relative input; with a POSIX separator, verify that `C:/child` retains its existing relative classification.
- Verify that constructing a relative-path Prog does not execute cwd, and running it executes the existing cwd effect once.

#### Completion Notes

Added JVM evaluator regressions using the real Path and System workspace sources, plus Python ENOENT checks. `sbt "coreJVM / Test / compile"` passed. Against unchanged production, JVM absolute-input checks failed as expected: `/` and Windows absolute paths received injected `NotFound`, and the healthy-cwd absolute case read cwd once. Relative error, deferred-effect, lexical-join, and POSIX/Windows relative controls passed. `./test_python.sh` reached the expected `(0, 'working_dir')` failure for `/` after its relative-error and healthy-cwd controls passed.

2. [x] `step_2` Short-circuit absolute inputs using the existing path predicate

In `test_workspace/Bosatsu/IO/Path.bosatsu`, export the existing `is_absolute` function without changing its implementation or `path_join`. In `test_workspace/Bosatsu/IO/System.bosatsu`, import that predicate and `Bosatsu/Prog.pure`. Change `absolute_path` to return `pure(path)` when `is_absolute(path)` is true; retain `working_dir.map(cwd -> path_join(cwd, path))` as the relative branch. Clarify the function comment that absolute inputs do not read the working directory.

This extends the existing path-classification mechanism across the package boundary. The authorizing issue instruction is: "Check whether the input is absolute before reading the working directory." The base implementation reads cwd for every input and fails for `/` under the reproduced NotFound condition. Exporting the existing classifier avoids a competing string-based classifier and preserves Windows and raw POSIX-byte behavior.

Rerun the step 1 regressions and properties, first with `sbt "coreJVM/testOnly dev.bosatsu.EvaluationTest"`. Build the CLI assembly and run `./test_python.sh` to validate the transpiled production function and runtime failure injection. Follow `coding_style.md`'s existing CI-matrix validation for runtime-path changes, including Scala.js/Node and emitted-C workspace execution through the targets in `.github/workflows/ci.yml`; use the existing jobs and harnesses. Keep all regression coverage from step 1. MergeXO separately owns the configured `scripts/test_basic.sh` gate, so this step does not schedule or await that gate.

#### Invariants

- The classification check occurs before any cwd effect is selected or run.
- Both absolute_path and path_join use the same existing is_absolute definition; no in-scope classification path bypasses it.
- Absolute inputs return the original Path through pure, independent of cwd availability.
- Relative inputs preserve the existing working_dir error and path_join behavior.
- No filesystem lookup, symlink resolution, dot-segment normalization, runtime binding, or new external operation is introduced.

#### Property Tests

- All generated absolute-path independence and relative-path preservation properties from step 1 pass through the repaired implementation.

#### Assertion Tests

- All concrete regressions from step 1 pass, including the transpiled Python ENOENT test and simulated Windows cases.
- Existing Path and System workspace tests continue passing across the repository's backend validation targets.

#### Completion Notes

Exported and reused `Path.is_absolute` so absolute paths return `pure(path)` before `working_dir`; relative paths retain the existing effect and lexical join. A pre-fix JVM run reproduced the absolute-path failures. After a clean rebuild refreshed the compile-time embedded workspace sources, `sbt "clean; coreJVM/testOnly dev.bosatsu.EvaluationTest"` passed, covering POSIX bytes, lexical `..`, simulated Windows paths, and relative controls. CLI assembly, `./test_python.sh`, the Node IO workspace suite (7,259 tests), the emitted-C workspace suite (7,322 tests), and `git diff --check` passed.
