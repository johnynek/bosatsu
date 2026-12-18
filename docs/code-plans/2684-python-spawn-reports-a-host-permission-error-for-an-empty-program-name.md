# Code Plan #2684

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `bugfix`
- Issue: `#2684` Python spawn reports a host permission error for an empty program name
- Pending steps: `0`
- Completed steps: `2`
- Total steps: `2`

## Summary

Make Python reject an empty program name or embedded NULs in program names and arguments as `InvalidArgument` before attempting launch. Extend the existing shared `_spawn` boundary so the short and prepared spawn bindings use one validation rule, matching `spawn_command`'s existing Bosatsu validation.

Scope is the two public spawn APIs and their Python launch bindings. Preserve valid argument values, effect laziness, host-error mapping, and successful-launch resource ownership. Capture, environment validation, other runtimes, and public API changes are outside this repair.

Focused validation uses `./test_python.sh`, retaining Python 3.9 compatibility and the full existing CI matrix required by `coding_style.md` for runtime changes. MergeXO separately owns the `scripts/test_basic.sh` gate.

Plan trajectory: initial steps 2; review revisions 0; review-origin steps 0.

## Current State

Initial authoring inspected clean HEAD `ffc8ff495b012a59f303ba48df608a2a7a5810a5`, the commit reported in the issue. The issue context contains no later human amendments or ancestor requirements. Repository coding and pre-PR review guidance have been read.

`test_workspace/Prog.bosatsu_externals` maps short `spawn` to `ProgExt.spawn_process` and prepared launch to `ProgExt.spawn_prepared`. These are the complete two callers of `_spawn` in `test_workspace/ProgExt.py`. `_spawn` converts arguments, prepares stdio, and calls `subprocess.Popen` without checking for an empty program or embedded NULs. `prepare_command` in `test_workspace/Bosatsu/IO/Process.bosatsu` already rejects these inputs before `spawn_command` invokes its native binding. `JvmCommands.command` also validates them.

Reproduction with Python 3.11.2 on Linux, using `_run_prog_value`, an empty Bosatsu argument list, and inherited streams, returned `(False, (1, 'spawning process: '))`: `AccessDenied`, rather than constructor tag 12 (`InvalidArgument`). Embedded-NUL program and argument examples returned tag 12 through Python's `Popen` exception handling. Replacing `Popen` with a `PermissionError` sentinel showed that all three invalid cases reached it once and returned `AccessDenied`; the same occurred through `spawn_prepared`. A valid control preserved empty, spaced, and Unicode arguments and mapped a simulated missing executable to `NotFound`.

`test_python.sh` already transpiles the process package, runs Python assertions with `unittest.mock.patch`, and exercises real process launches and resource cleanup. It provides the regression harness without adding a test framework or entry point.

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
