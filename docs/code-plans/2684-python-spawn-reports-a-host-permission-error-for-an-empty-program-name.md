# Code Plan #2684

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2684` Python spawn reports a host permission error for an empty program name
- Pending steps: `0`
- Completed steps: `3`
- Total steps: `3`

## Summary

Make Python reject an empty program name or embedded NULs in program names and arguments as `InvalidArgument` before attempting launch. Extend the existing shared `_spawn` boundary so the short and prepared spawn bindings use one validation rule, matching `spawn_command`'s existing Bosatsu validation.

Scope is the two public spawn APIs and their Python launch bindings. Preserve valid argument values, effect laziness, host-error mapping, and successful-launch resource ownership. Capture, environment validation, other runtimes, and public API changes are outside this repair.

Focused validation uses `./test_python.sh`, retaining Python 3.9 compatibility and the full existing CI matrix required by `coding_style.md` for runtime changes. MergeXO separately owns the `scripts/test_basic.sh` gate.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

Gate revision inspected candidate `1446463e828bf56da40cf015e853d9af1c5cb138` against `main`. The issue-tree manifest lists no ancestor or dependency requirements, and the supplied human-context history contains no amendments. Repository coding and pre-PR review guidance have been read.

Both original steps are completed and remain immutable history. The candidate adds validation in the existing `_spawn` boundary after argument conversion and before stdio preparation. Its complete native caller inventory remains `spawn_process` and `spawn_prepared`; public `spawn_command` retains its earlier Bosatsu validation.

A read-only comparison loaded the base and candidate runtimes separately and exercised empty-program, NUL-program, and NUL-argument cases through both native bindings with a `PermissionError` launcher sentinel. Every base case returned `AccessDenied` (tag 1) after one launcher call. Every candidate case returned `InvalidArgument` (tag 12) with zero launcher calls.

The supplied regression-test gate failed. The candidate already contains explicit and generated regression assertions, but all added coverage is embedded in `test_python.sh`; its changed files contain no Python test source, and no test-file regex is configured. There are no pending steps covering this gap. One corrective step will relocate the existing coverage into `scripts/test_python_spawn.py` and invoke it through the existing Python harness, preserving the current assertions without duplicating them or changing production behavior. This planning revision did not run the full Python harness or supervised required-tests command.

## Problem

The short Python spawn API lets the host interpret an empty program name, producing a platform-dependent host error instead of the `InvalidArgument` returned by an equivalent inherited-settings `spawn_command`. Embedded NULs currently receive the right constructor only because `Popen` rejects them. The required contract is to reject an empty program or any NUL in the program or arguments before attempting launch, consistently across both APIs.

## Steps

1. [x] `step_1` Add regression coverage for validation before launch

Extend the existing Python assertion block in `test_python.sh`; keep all coverage in that existing harness. Import the transpiled `Bosatsu.IO.Process` module alongside `ProgExt`. Exercise the short API through its shipped external binding, `ProgExt.spawn_process`, and the configured API through the generated `spawn_command`, constructing `Command` with inherited cwd and environment. Also exercise `ProgExt.spawn_prepared` directly to cover the other caller of the shared runtime boundary. Use the existing tuple and Bosatsu-list encodings, inherited streams `((0,), (0,), (0,))`, and `_run_prog_value` to evaluate each action.

Add explicit empty-program, NUL-program, and NUL-argument cases. Patch `ProgExt.subprocess.Popen` with a `PermissionError` sentinel, assert evaluation fails with `_IOERR_INVALID_ARGUMENT`, and assert the mock was never called. This distinguishes explicit validation from catching the host's `ValueError`. Check that merely constructing an action does not call the launcher. Add deterministic generated cases inserting NUL at every position in representative strings and at different argument-list positions; use standard-library loops rather than adding a property-testing dependency.

Add valid-input controls with a nonempty NUL-free program and arguments containing empty strings, spaces, and Unicode. Have the mocked launcher raise `FileNotFoundError`; assert one launch attempt with the exact argument vector and a `NotFound` result. Do not assert diagnostic wording.

Build the existing CLI assembly with `sbt "cli/assembly"` if needed, then run `./test_python.sh` to confirm the new invalid-input checks fail on the unrepaired runtime. Keep the tests enabled for the next step.

#### Invariants

- For typed spawn inputs, an empty program or a NUL anywhere in the program or argument list yields the InvalidArgument constructor without calling Popen.
- Both public API paths obey the same invalid-input contract; the two native spawn bindings cannot bypass the covered shared boundary.
- Constructing a spawn action remains lazy.
- Nonempty NUL-free programs and NUL-free arguments, including empty arguments, remain eligible for launch with their values and ordering preserved.

#### Property Tests

- Generate NUL-containing strings by insertion at every position in representative empty, ASCII, spaced, and Unicode strings. Place them in the program and at different argument-list positions; every launch path must return InvalidArgument and leave the launcher uncalled.
- Across representative valid argument vectors, including empty arguments, each launch path must pass the exact vector to the launcher once and retain NotFound mapping for a simulated missing executable.

#### Assertion Tests

- Empty program with no arguments and inherited streams returns InvalidArgument before Popen is called.
- A program containing an embedded NUL returns InvalidArgument before Popen is called.
- An otherwise valid program with an embedded NUL in an argument returns InvalidArgument before Popen is called.
- Action construction makes no launch attempt.

#### Completion Notes

Added regression coverage in `test_python.sh` for empty and NUL-containing inputs across `spawn_process`, `spawn_command`, and `spawn_prepared`, plus launch laziness and valid argv/NotFound controls. Built `sbt "cli/assembly"`. `./test_python.sh` reached the fail-first regression and showed unrepaired empty `spawn_process` returned AccessDenied (tag 1), confirming the mocked launcher was reached instead of returning InvalidArgument. `git diff --check` and `sh -n test_python.sh` passed.

2. [x] `step_2` Validate command strings in the shared Python spawn boundary

Update `_spawn` in `test_workspace/ProgExt.py`. Immediately after its existing Bosatsu argument-list conversion and before `_stdio_to_popen_arg` or `subprocess.Popen`, reject an empty `cmd`, a NUL in `cmd`, or a NUL in any converted argument. Return the existing `raise_error(_invalid_argument("invalid command"))` representation. Convert the argument list once and reuse it for validation and launch. Do not reject empty arguments, trim strings, preflight executable existence, or change executable lookup.

Keep `spawn_process` and `spawn_prepared` delegating to `_spawn`; this existing funnel is the enforcing structure for the complete bounded caller inventory. The Bosatsu `prepare_command` validation remains the earlier boundary for public `spawn_command`. No parallel validator or new public API is needed.

Preserve the current effect wrappers, stdio preparation, host-exception handlers, child registration, pipe registration, and borrowed-handle ownership. Invalid input must finish through the existing error channel before launch resources are acquired; valid input must continue through the existing launch and cleanup lifecycle.

Run `./test_python.sh` and confirm the preceding regressions and existing successful-launch, wait, borrowed-handle, and owned-resource tests pass. Keep the normal CI matrix intact. Completion requires the focused checks to pass; no implementation step runs or waits for MergeXO's supervised required-tests gate.

#### Invariants

- Safety: invalid program or argument strings return InvalidArgument before stdio preparation or a launch attempt.
- Progress: invalid actions terminate through the existing Prog error channel without acquiring launch resources.
- Valid launches retain their existing argument vector, host-error mapping, effect timing, and child/pipe ownership and cleanup guarantees.
- Both existing native spawn callers pass through the single validation site in _spawn.

#### Property Tests

- Run the generated invalid-input and valid-vector contract checks added in step_1 against the repaired runtime.

#### Assertion Tests

- Run all explicit regressions from step_1 and verify zero Popen calls for every invalid case.
- Run the existing real-process and resource-lifecycle coverage in test_python.sh to detect changes to successful launch, waiting, borrowed streams, or cleanup.

#### Completion Notes

Added empty-program and embedded-NUL validation in `_spawn` after the single argv conversion and before stdio preparation or launch. Extended regression coverage to check `InvalidArgument` and verify invalid calls skip stdio preparation and `Popen`. The pre-fix run reproduced the empty-program `AccessDenied`; after the fix, `./test_python.sh` passed, as did `git diff --check` and `sh -n test_python.sh`.

3. [x] `step_3` Expose spawn regressions in a Python test file

Preserve the candidate's regression coverage while making it visible in a Python test source file in the final diff against `main`. The regression gate failed with changes limited to `test_python.sh` and the runtime; no test-file regex is configured. Both existing steps are completed, so there is no pending step to revise. This corrective step serves the issue's requirement: “Cover the empty name and embedded NULs in program names and arguments, checking the error constructor before any attempt to launch.”

Move the spawn-specific helpers, generated cases, assertions, and imports currently added near the beginning of the Python assertion block in `test_python.sh` into `scripts/test_python_spawn.py`. Use standard-library `unittest.TestCase` methods and `subTest` for cases and launch paths, with `unittest.main()` for execution. Retain coverage through `ProgExt.spawn_process`, generated `Bosatsu.IO.Process.spawn_command` with inherited settings, and `ProgExt.spawn_prepared`. Preserve the explicit invalid cases, generated NUL insertion cases, error-constructor assertions, uncalled launcher and stdio checks, action-construction laziness, exact valid argv checks, and simulated missing-executable mapping. The committed test file remains in the PR.

Invoke the test file from `test_python.sh` after the existing process-module transpilation, using the same generated-module and runtime `PYTHONPATH` as the adjacent assertions: `PYTHONPATH="$tmp_dir:$PWD/test_workspace" python3 scripts/test_python_spawn.py`. Remove the relocated shell-embedded coverage and imports that become unused; retain the remaining harness tests. Extend the existing Python CI entry point without adding dependencies, changing gate configuration, duplicating assertions, or changing production behavior.

Run the relocated tests against `main`'s runtime with the same generated modules to confirm the native empty-name and NUL cases fail, then run `./test_python.sh` against the candidate and require success. The demonstrated baseline is that all three invalid categories reach a mocked `Popen` and return `AccessDenied` through both native bindings on `main`, while the candidate returns `InvalidArgument` without calling it. Also run `sh -n test_python.sh` and `git diff --check`. Keep Python 3.9 compatibility and existing CI coverage intact. MergeXO owns the supervised required-tests run; this step does not schedule or wait for it.

#### Invariants

- The final candidate diff contains executable regression assertions in scripts/test_python_spawn.py, and the existing test_python.sh entry point runs them.
- Safety: invalid command strings return InvalidArgument without attempting launch; existing checks that stdio preparation is skipped remain covered.
- Progress: evaluating invalid actions terminates through the existing Prog error channel.
- All three currently covered launch paths retain their invalid-input, laziness, valid-argv, and NotFound checks.
- The relocation preserves existing runtime behavior and unrelated Python harness coverage.

#### Property Tests

- Insert NUL at every position in the existing representative strings and at each covered argument-list position; every launch path returns InvalidArgument without calling Popen or preparing stdio.

#### Assertion Tests

- Explicit empty-program, embedded-NUL program, and embedded-NUL argument cases assert the InvalidArgument constructor across all three launch paths.
- Constructing spawn actions does not call Popen.
- Valid empty, spaced, and Unicode arguments reach Popen unchanged exactly once, and FileNotFoundError remains NotFound.
- The relocated native regressions fail against main's runtime and pass against the candidate.
- ./test_python.sh, sh -n test_python.sh, and git diff --check pass.

#### Completion Notes

Moved the spawn helpers, explicit and generated NUL cases, assertions, and launch controls into `scripts/test_python_spawn.py`; `test_python.sh` invokes it after Process transpilation. Against `main`'s runtime with the same transpiled modules, empty and NUL inputs returned `AccessDenied` and called `Popen` through `spawn_process` and `spawn_prepared`; `spawn_command` returned `InvalidArgument`. Candidate `./test_python.sh` passed, including the four spawn tests and 102 generated-module tests. `sh -n test_python.sh`, AST and whitespace checks, and `git diff --check` passed.
