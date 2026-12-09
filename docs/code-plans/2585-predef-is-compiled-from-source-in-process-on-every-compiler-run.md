# Code Plan #2585

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `implementation`
- Issue: `#2585` Predef is compiled from source in-process on every compiler run
- Source design doc: `docs/design/2585-predef-is-compiled-from-source-in-process-on-every-compiler-run.md`
- Pending steps: `0`
- Completed steps: `5`
- Total steps: `5`

## Summary

Load both compiler-provided Predef variants from automatically generated bundled snapshots through the existing `PackageMap` compiled lazy handles. Preserve implicit imports, mode separation, explicit Predef overrides, and the independent source-unit compile cache.

The issue authorizes the persistence mechanism: “Persist the compiled Predef: either in the compile cache, keyed on the Predef source and compiler identity, or as a serialized package built with the compiler and shipped as a resource in the jar.” The captured human requirement adds: “We should generate new data automatically, in a bit-for-bit identical form I think any time the predef.bosatsu changes, or compiler changes.” Main currently supplies neither persisted global compiled packages nor snapshot generation. Extend the existing managed-source mechanism and protobuf converter to deliver those requirements using the merged design's private JVM bootstrap project.

Required risk families are snapshot fidelity and mode selection; automatic build freshness and bootstrap independence; initialization completion and failure diagnostics; import/override compatibility; and source-cache preservation. Safety means loading the correct faithful package and compiling production code only after successful current generation. Progress means clean builds need no seed snapshot, valid lazy initialization completes and is reused, invalid data or generation terminates with a diagnostic, and ordinary cache misses still compile successfully.

The bounded production consumer inventory is `PackageMap` import derivation, `PackageSignatures`, `ProtoConverter`, library `LibConfig` and `Command`, tool `CompilerApi`, `MixedCompilationSource`, `LocalRuntime`, and `tool_command/RuntimeCommandSupport`. Their existing compiled-handle boundary is the enforcing structure; audit this complete inventory for inferred-API bypasses. Explicit source inference and cache-managed `SourceUnit.predef` compilation remain separate supported operations.

The intended handwritten implementation surfaces are `build.sbt`, `PackageMap.scala`, the production decoder, the bootstrap generator and helper, `PrecompiledPredefTest.scala`, and `CompileCacheTest.scala`, plus a retained validation report. No caller-context migration, parsed-export import shortcut, cache/schema/identity redesign, runtime source fallback, or new workflow state machine is required. Expected cumulative production/test/build churn is approximately 700–950 lines for this single root-cause family.

Plan trajectory: initial steps 5; review revisions 0; review-origin steps 0.

## Current State

Initial planning inspected main at `b8e8556706f59633368d64cc737ea5fcb55efd16`, which contains the merged design from PR #2621. The issue, materialized context, and captured human feedback align with that design; no ancestor dependency or scope conflict was found. The checkout has no implementation edits.

`PackageMap.predefCompiledEmit` and `predefCompiledTypeCheckOnly` currently call `Package.toCompiled` on source-inferred lazy values. Source inference parses Predef, infers and assembles it, and calls `InferPhases.default.finishPackage` under `Par.noParallelism`. Production callers use the compiled family; explicit inferred accessors remain available for tests and source inference. Imports are derived from expanded compiled exports. `effectivePredefSources` separately inserts the actual Predef source unit unless an explicit Predef interface is supplied.

The build uses sbt 2.1.2 with JVM and Scala.js core projects. `coreMacroInputDigest` already hashes the embedded Predef source into compilation options; `Def.uncached` already protects file-writing tasks from task-result caching. There is no bootstrap project or generated compiled-Predef payload. `ProtoConverter` already serializes compiled packages and resolves supplied local packages and explicit dependency interfaces before its compiler-Predef fallback.

Existing tests cover mode-specific `todo`, explicit-interface source suppression, compile-option cache keys, warm decoded entries, corrupt links, and missing CAS entries. `CompileCacheTest` uses the real filesystem-cache implementation over `MemoryMain`, but lacks the required complete cold/warm source-compilation test with finishing counts. Repository guidelines require strict warnings, immutable public APIs, focused tests, platform-appropriate integration checks, and no scalafmt.

## Problem

Every compiler process can independently parse, infer, and finish the built-in Predef through the global compiled handles, even when its source build has a fully warm compile cache. The issue measured roughly 1.2 seconds of thread CPU in that path. Fixing only implicit import-name discovery would leave other compiled-handle consumers able to perform the same uncached compilation. The change must remove that independent runtime compilation while preserving both Predef modes, overrides, source-cache behavior, and supported distributions. Bundled data must be generated automatically from the current source and compiler so the optimization cannot introduce stale built-ins.

## Steps

1. [x] `step_1` Generate both snapshots through an acyclic bootstrap build

Before implementation edits, build the unchanged revision and record a performance/distribution baseline in `docs/2585-predef-snapshot-validation.md`. Retain this report in the PR; steps 4 and 5 will consume and extend it. Include the revision, environment, complete self-contained fixture source, exact commands, repeated fresh-process warm-cache wall/user/system times, and assembly and linked JavaScript sizes. Populate a dedicated baseline cache before timing; each measured compiler invocation must be a separate process. Put commands, output, and code in fenced blocks.

In `build.sbt`, introduce private unpublished JVM project `predefBootstrap` rooted at `predef_bootstrap`, depending directly on `baseJVM`, `protoJVM`, and `intdecideJVM`. Select the shared and JVM core unmanaged main Scala sources by repository paths, excluding `core/src/main/scala/dev/bosatsu/PrecompiledPredef.scala`, and include the bootstrap project's own sources and relevant core resources. Share only the relevant core compiler settings and main library dependencies, including strict warnings, explicit nulls, and `coreMacroInputOption -> coreMacroInputDigest`. Factor those existing settings narrowly if needed to avoid maintaining divergent copies. Bootstrap must not depend on core products, tests, managed-source tasks, or snapshots, and must not enter production dependency classpaths or publication.

Add `predef_bootstrap/src/main/scala/dev/bosatsu/PrecompiledPredef.scala` with package-private `load(mode: CompileOptions.Mode): Package.Compiled`, implemented as `Package.toCompiled(PackageMap.predefInferredForMode(mode))`. This matches the production helper introduced in step 2 while keeping bootstrap source-backed.

Add `predef_bootstrap/src/main/scala/dev/bosatsu/GeneratePredef.scala`. In fixed Emit then TypeCheckOnly order, obtain source inference directly through `predefInferredForMode`, convert with `Package.toCompiled`, and serialize with `ProtoConverter.packageToProto`. Render both payloads into one package-private `PrecompiledPredefData` Scala object containing immutable lists of separate lowercase hexadecimal literals, each at most 16,000 ASCII characters. Reuse `Bytes` hexadecimal rendering. Use fixed chunk boundaries, UTF-8 and LF, with no timestamps, absolute paths, or revision labels. Include `sbt "predefBootstrap/generatePredef"` in its generated-file comment. Compute both payloads and complete output before replacing a file; compare complete bytes and leave identical output untouched.

Define `predefBootstrap / generatePredef` to obtain its current `Compile / fullClasspath`, run the generator in a fresh JVM, fail on any generator error, and return the generated file beneath that project's `target / "predef-snapshot"`. Register the same task through both platforms' `Compile / sourceGenerators`, marking generation and the wrappers `Def.uncached`. Use normal bootstrap incremental compilation rather than another compiler-input fingerprint or an output-existence shortcut. A combined dependency graph must share one generation task. Keep the generated file outside bootstrap sources and out of git. This slice retains the current runtime backing expressions until step 2 and must compile independently.

#### Invariants

- Generation is authorized by the issue's bundled-package direction and the human requirement for automatic regeneration after Predef or compiler changes.
- The dependency graph is base/proto/intdecide JVM products -> bootstrap compilation -> generation -> core JVM/JS compilation; no edge returns to core products or generated data.
- Both global variants are independently compiled using their existing mode options; generation never uses the production compiled handles.
- Every source-generation evaluation runs a fresh generator process using current bootstrap classes; the existing macro-input digest covers Predef-only edits.
- Both payloads succeed before output replacement; failures fail dependent builds, while identical complete output preserves its modification time.
- Generated data is portable managed Scala source, and bootstrap code is private build tooling.

#### Property Tests

- None recorded.

#### Assertion Tests

- Run bootstrap compilation and `sbt "predefBootstrap/generatePredef"` without an existing snapshot; verify the output contains both modes and separate literals within the 16,000-character limit.
- Run two independent generator invocations and compare complete output bytes; repeat unchanged generation and verify the output modification time is preserved.
- Compile ordinary core main and test sources with `sbt "coreJVM/test:compile"`; verify generated source compiles under the repository's strict settings.
- Inspect bootstrap sources and classpath to confirm they contain the source-backed helper and exclude core products and the production decoder.

#### Completion Notes

Added the private 230-source `predefBootstrap` project, source-backed helper, deterministic fresh-JVM generator, and uncached source-generator wiring for both core platforms. Recorded the unchanged-source performance and distribution baseline in `docs/2585-predef-snapshot-validation.md`. Verified `sbt "predefBootstrap/compile"`, two independent `sbt "predefBootstrap/generatePredef"` runs (identical SHA-256 and unchanged modification time; 48,027-byte Emit and 54,036-byte TypeCheckOnly payloads in 14 literals capped at 16,000 characters), `sbt "coreJVM/Test/compile"`, `sbt "coreJS/compile"`, and `git diff --check`. Inspected classpaths: bootstrap depends on base, proto, and intdecide without a core project dependency, and the core classpath excludes bootstrap.

2. [x] `step_2` Decode bundled data through the existing compiled handles

Add `core/src/main/scala/dev/bosatsu/PrecompiledPredef.scala` with the package-private `load(mode: CompileOptions.Mode): Package.Compiled` entry point used by the bootstrap helper. Select the generated mode-specific chunks, decode their concatenated hexadecimal content, parse the existing protobuf package, and pass that package as the local package node to `ProtoConverter.packagesFromProto`, supplying dependency arguments explicitly. Reuse `Bytes` for an immutable byte boundary and existing protobuf name helpers where appropriate. Keep only small package-private decoding helpers needed by the shared tests.

Validate hexadecimal structure, protobuf parsing, the `Bosatsu/Predef` package identity, absence of imports, and the expected single decoded package. A malformed bundle must produce a compiler-internal diagnostic identifying the selected mode. Do not compile source as an error fallback. Local Predef definitions must resolve self references without recursively forcing the compiled handle.

Change the backing expressions of `PackageMap.predefCompiledEmit` and `predefCompiledTypeCheckOnly` to call this helper. Preserve both lazy values, `predefCompiledForMode`, the emit-compatible `predefCompiled`, and the independent inferred accessors. Leave import derivation, source-unit creation, and callers on their current paths. Audit the complete production consumer inventory stated above and the decoder's reachable initialization path: no compiler-provided compiled access may reach source inference or `finishPackage`.

Create shared `core/src/test/scala/dev/bosatsu/PrecompiledPredefTest.scala` using the existing munit/ScalaCheck conventions. Compare each generated payload with serialization of `Package.toCompiled(PackageMap.predefInferredForMode(mode))` through the production compiler on the platform running the test. Also compare decoded/re-encoded bytes and interfaces. These source-backed expectations must be independent of the bundled decoder. Run the focused suite on JVM and Scala.js and compile frequently with `sbt "coreJVM/test:compile"`.

#### Invariants

- Both production compiled lazy handles reach bundled decoding rather than parsing, source inference, or finishing.
- For each mode, bundled bytes equal independent current source compilation, and decoding/re-encoding preserves exact bytes and interface.
- Emit and TypeCheckOnly remain distinct; only TypeCheckOnly exports `todo`, and the compatibility handle remains Emit.
- A valid snapshot completes existing lazy initialization and benefits from its existing reuse; malformed data terminates diagnostically without a fallback or retry loop.
- The production and bootstrap helper definitions are mutually exclusive by source selection; source inference remains independently usable.

#### Property Tests

- For bounded generated byte arrays, including empty arrays and signed-byte values, decode hexadecimal rendered through `Bytes` and recover identical byte contents.
- For the same valid hexadecimal stream, changing chunk boundaries, including splits between a byte's two digits and empty chunks, does not change decoded bytes.

#### Assertion Tests

- For each compile mode, compare generated payload bytes with independent source compilation; compare decoded interfaces and exact re-encoded bytes.
- Check both mode exports and the emit-compatible handle, including `todo` exclusion/inclusion.
- Reject odd-length/non-hexadecimal input, malformed protobuf, unexpected package identity, and imported packages with a mode-identifying diagnostic.
- Run `sbt "coreJVM/testOnly dev.bosatsu.PrecompiledPredefTest"` and `sbt "coreJS/testOnly dev.bosatsu.PrecompiledPredefTest"`.
- Review the bounded production call sites and reachable decoder initialization to establish the absence of an inferred-API bypass or recursive compiled-handle initialization.

#### Completion Notes

Changed the existing `PackageMap` compiled lazy handles to load the generated snapshots through a package-private decoder, leaving the inferred accessors intact. The decoder validates hexadecimal and protobuf data, Predef identity, absence of imports, and a single decoded local package; failures report an internal error naming the mode and never fall back to source compilation. Audited the design’s production consumer inventory: consumers use the compiled handles, with no direct inferred-Predef access. Added shared ScalaCheck and case tests for bounded byte round trips, chunk boundaries, snapshot fidelity against independent source compilation, re-encoded bytes and interfaces, mode exports, emit-handle compatibility, and malformed data. Verified `sbt "coreJVM/Test/compile"`, both focused JVM and Scala.js suites (8 tests passed on each), and `git diff --check`. The documented lowercase `coreJVM/test:compile` spelling was rejected by the sbt 2.1.2 parser; used the slash-scoped `coreJVM/Test/compile` equivalent.

3. [x] `step_3` Verify source-cache progress and Predef compatibility

Extend `core/src/test/scala/dev/bosatsu/tool/CompileCacheTest.scala` to compile a self-contained source fixture through `PackageMap.typeCheckSources` with `CompileCache.filesystem` over its existing `MemoryMain` platform. Use a test-local `InferPhases` wrapper that delegates to the default phases, preserves their identity, and counts finishing calls by package while recording the supplied compile options. Carry only filesystem state between cold and warm runs and use fresh cache instances so in-process cache objects cannot account for success.

Exercise Default Emit, TypeCheckOnly, and NoOptimize with isolated cold states and matching warm states. Cold compilation must actually finish the Predef source unit and fixture; the fully warm run must finish neither and must return equivalent packages, regions, and diagnostics. Verify the requested options reach source finishing, including unoptimized compilation, rather than substituting the bundled normalized Emit package into the source compiler. Use the existing cache/path helpers to corrupt a populated link and remove a CAS entry, then verify ordinary source compilation recovers and a subsequent warm run again avoids finishing. Preserve existing key/profile and cache-recovery tests.

Extend `PrecompiledPredefTest.scala` with focused compatibility cases through existing APIs. Compare injected implicit import names with source-compiled expanded exports for both modes, including constructors, generated function types, sorting, deduplication, and `todo`. Construct an explicit Predef interface with a recognizable additional exported binding; verify `effectivePredefSources` uses its import surface and suppresses the internal source. Compile/serialize a consumer against that interface and decode with it supplied as a dependency, demonstrating that the explicit interface takes precedence over the bundled fallback. Keep these tests within the existing APIs rather than adding production instrumentation.

Run the new focused suites together with existing `PackageTest`, `PackageSignaturesTest`, `ProtoConverterTest`, `library.LibConfigTest`, `LocalRuntimeScopeTest`, and `ToolAndLibCommandTest`. The counting wrapper proves the source-cache contract; the initialization-path audit from step 2 separately proves removal of the independent global source compile.

#### Invariants

- A fully warm source build bypasses source inference/finishing while returning the same packages and diagnostics as its successful cold build.
- Cold and unusable-cache builds still finish the actual Predef source unit using the requested options and complete successfully.
- Existing mode, pass-profile, dependency, source, phase, and compiler cache identities and recovery semantics remain unchanged.
- Implicit imports retain the complete expanded export surface, including constructors and generated function types.
- Explicit Predef interfaces govern imports and decoder dependencies wherever the existing APIs permit overrides.

#### Property Tests

- For generated chunk partitions of each real mode payload, decoding preserves its complete import-relevant export surface.
- Express cold/warm equivalence as one table-driven contract over Default, TypeCheckOnly, and NoOptimize: equivalent results and diagnostics, positive cold finishing counts including Predef, and zero fully warm finishing counts.

#### Assertion Tests

- Corrupt a populated cache link and separately remove its CAS entry; compilation recovers through source finishing, and the repaired warm run performs no finishing.
- Assert the source finishing wrapper observes each requested option profile, including NoOptimize.
- Check expanded constructor/function imports, ordering, uniqueness, and mode-specific `todo` through `effectivePredefSources`.
- Check a distinguishable explicit Predef export is imported and decoded through the supplied interface, with no inserted internal Predef source.
- Run the focused cache, compatibility, signature, library, protobuf, runtime, and command suites through `coreJVM/testOnly`.

#### Completion Notes

Added cold/warm filesystem-cache tests through `PackageMap.typeCheckSources` for Default, TypeCheckOnly, and NoOptimize, including requested finish options, package and region equivalence, diagnostics, and recovery from corrupt links and missing Predef CAS data. Added both-mode import-surface and randomized snapshot-chunk tests, plus explicit Predef interface compilation and protobuf decoding coverage. Verified `sbt "coreJVM/Test/compile"`, the combined focused `coreJVM/testOnly` run (all eight requested suites passed), and `git diff --check`.

4. [x] `step_4` Validate automatic generation across build lifecycle changes

Validate the actual sbt dependency graph with sbt 2 caching enabled and without invoking a manual generation command for ordinary-build checks. Append exact commands, temporary patches, generated-byte comparisons, modification-time observations, exit results, and artifact/classpath inspection results to the retained `docs/2585-predef-snapshot-validation.md` created in step 1. Step 5 consumes this report. Keep commands, output, and patch/code excerpts fenced.

From cleaned production outputs with no generated snapshot, run `coreJVM/compile`; separately repeat for a Scala.js-only `coreJS/compile` build that has no coreJVM products. Delete only the generated output and verify ordinary compilation recreates it. Repeat unchanged builds and compare the complete generated source and its modification time. Evaluate both platform compilations in a combined task graph and confirm the shared generation task runs once.

Temporarily add a valid exported constant to `predef.bosatsu` so serialized output necessarily changes. Verify ordinary compilation regenerates both payloads. Restore the source and require restoration of the original bytes. Separately make a valid compiler-only serialization change, such as reversing external-definition traversal in `ProtoConverter.packageToProto`, verify automatic changed output, and restore it. Repeat these edit/build/revert checks within one running sbt session to exercise macro-input invalidation and fresh generator processes. None of these probe edits belongs in the final implementation.

With a previous valid output present, temporarily make the generator fail during the second mode and verify dependent JVM and Scala.js packaging commands fail rather than accept the old file. Restore the generator and verify recovery. Demonstrate standalone generation remains independent of production decoding by invoking it with no output while the production decoder is temporarily unusable, then restore that probe too.

Inspect production classpaths and packaged artifacts: the production decoder and generated data must be present, while `GeneratePredef`, bootstrap products, and the source-backed bootstrap helper must not be included. Confirm the selected production helper by its compiled behavior/source selection rather than merely its class name, which intentionally matches bootstrap. Fix any defect exposed in the existing generation wiring and rerun the affected check; finish with all temporary edits reverted and focused freshness tests passing.

#### Invariants

- Ordinary compilation and packaging depend on successfully generated current snapshots even when tests are skipped or older output exists.
- Predef-only and compiler-only changes are observed across separate invocations and within one sbt session.
- Clean builds and missing-output recovery require no checked-in seed, production decoder, or coreJVM products.
- Unchanged generation is byte reproducible and leaves the output modification time unchanged.
- Generation failure stops dependent builds, and restoring valid inputs allows completion without a repair subsystem.
- Production distributions contain only the production implementation and portable generated data.

#### Property Tests

- None recorded.

#### Assertion Tests

- Execute clean JVM, clean Scala.js-only, missing-output, unchanged rebuild, and combined-platform task-graph checks with caching enabled.
- Execute output-changing Predef/compiler edit-and-revert checks, including repetition within one sbt session; restored inputs restore exact original output.
- Force second-mode generation failure with old output present; both dependent packaging paths must fail and succeed again after restoration.
- Run standalone generation independently of the production decoder.
- Inspect package entries and production dependency classpaths for correct helper selection and bootstrap isolation; rerun JVM/JS freshness suites after restoring all probes.

#### Completion Notes

Recorded the lifecycle results in `docs/2585-predef-snapshot-validation.md`. Clean JVM and Scala.js-only builds generated snapshots from absent outputs; unchanged, missing-output, Predef-edit, compiler-edit, and same-session checks preserved or restored the expected bytes. A combined platform task graph ran generation once. Second-mode failure stopped both packaging paths without replacing the prior snapshot, and builds recovered after restoration. Standalone generation recreated output with the production decoder disabled. Artifact and classpath inspection confirmed production decoder/data inclusion and bootstrap isolation. Both platform freshness tests and `git diff --check` passed.

5. [x] `step_5` Validate supported distributions and record startup results

Complete the accepted design's integration and performance assessment and append results to `docs/2585-predef-snapshot-validation.md`, which remains in the PR. Consume its baseline from step 1 and build-lifecycle evidence from step 4. Identify the tested implementation revision and environment and distinguish measured results from structural conclusions.

Follow the repository's validation commands: `sbt "intdecideJVM/test; coreJVM/test; cli/test"`, `./test_cli.sh`, and the existing coverage entry point `sbt "coverage; clean; intdecideJVM/test; coreJVM/test; cli/test; coverageReport"`. Exercise shared freshness and runtime behavior with `sbt "intdecideJS/test; coreJS/test; jsapiJS/test"`, `sbt "jsuiJS/test"`, and `sbt "jsuiJS/fullLinkJS"`. Use the applicable existing native and backend checks from `.github/workflows/ci.yml`: Python transpilation/unittest, Node CLI linking and runtime test/build, GraalVM `cli/nativeImage` and its workspace tests, and C emitted-package/workspace runtime integration with their documented toolchain prerequisites. Use existing checks rather than adding a new validation framework. Record the commands and actual results for each applicable path; do not treat a JVM-only pass as distribution coverage.

Build the implementation distribution, populate a separate dedicated cache, and repeat the same self-contained baseline fixture in separate compiler processes. Report repeated wall startup times and user/system CPU work under matching settings, both raw mode payload sizes, generated source size, and assembly/linked JavaScript size changes. Compare `test_workspace` when its ordinary dependencies are available. A CPU profile may corroborate removal of the former hotspot; the reviewed compiled-handle initialization path is the correctness evidence that source compilation is unreachable. No fixed speedup threshold is required.

Review the final diff for accidental probe edits, tracked generated payloads, caller migrations, or cache changes. Do not run scalafmt. MergeXO independently runs `scripts/test_basic.sh` after implementable steps and after repairs, with its configured 2400-second timeout; this step does not schedule or wait for that supervised gate. All planned evidence is obtainable before publication of the candidate PR and requires no future default-branch merge.

#### Invariants

- The same generated package data compiles, links, and supports existing behavior across JVM, Scala.js/browser/Node, native, and backend consumers.
- Performance comparisons use separately warmed revision-specific caches and fresh compiler processes so lazy initialization cannot mask startup work.
- The report records actual revisions, commands, environment, CPU/startup results, and bundle sizes without claiming an unmeasured performance percentage.
- The final change retains all required generation, decoding, override, and source-cache guarantees and contains no validation probe edits or checked-in snapshot.

#### Property Tests

- None recorded.

#### Assertion Tests

- Run the repository JVM/CLI and coverage commands, shared Scala.js tests, and browser linking.
- Run applicable existing Python, Node, native-image, and C emitted-package/runtime integration checks using the current CI recipes.
- Repeat fresh-process warm-cache measurements against the baseline fixture and record startup, CPU, and distribution-size comparisons.
- Confirm the validation report includes the complete build-lifecycle matrix, platform results, initialization-path audit, and before/after measurements.

#### Completion Notes

Recorded distribution, startup, and size results in `docs/2585-predef-snapshot-validation.md`. Both snapshot payloads measured 48,027 and 54,036 bytes; the generated source is 204,458 bytes. The JVM assembly grew 82,231 bytes and optimized Scala.js CLI output 205,827 bytes against baseline. Three fresh-process warm-cache fixture runs measured 2.460–2.533s wall, 6.174–6.450s user, and 0.316–0.360s system time. JVM suites and full coverage passed on rerun; Scala.js, browser linking, Python, Node, GraalVM native image, and C integration checks passed. Added coverage reporting support for the generated source in `build.sbt`; `git diff --check` passed. Earlier randomized property failures and successful reruns are documented.
