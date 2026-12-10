---
issue: 2585
priority: 3
touch_paths:
  - docs/design/2585-predef-is-compiled-from-source-in-process-on-every-compiler-run.md
  - build.sbt
  - core/src/main/scala/dev/bosatsu/PackageMap.scala
  - core/src/main/scala/dev/bosatsu/PrecompiledPredef.scala
  - predef_bootstrap/src/main/scala/dev/bosatsu/GeneratePredef.scala
  - predef_bootstrap/src/main/scala/dev/bosatsu/PrecompiledPredef.scala
  - core/src/test/scala/dev/bosatsu/PrecompiledPredefTest.scala
  - core/src/test/scala/dev/bosatsu/tool/CompileCacheTest.scala
depends_on: []
estimated_size: M
generated_at: 2026-12-09T06:09:57Z
---

# Bundle compiled Predef snapshots for compiler startup

_Issue: #2585 (https://github.com/johnynek/bosatsu/issues/2585)_

## Summary

Replace the source-compiling Predef handles with generated, bundled snapshots for both compile modes. Reuse the existing protobuf converter and generate fresh data automatically through sbt before compiling core, preserving implicit imports, explicit Predef overrides, and source-cache behavior.

## Outcome and guardrails

Compiler startup obtains the built-in Predef package, imports, interface, and type environment from bundled compiled data, eliminating the independent, uncached source compilation identified in #2585. A fully warm source build continues to use the existing compile cache for its actual Predef source unit.

Applicable repository guardrails are unchanged language and runtime behavior, distinct emit/type-check Predef variants, explicit Predef override semantics, existing cache recovery behavior, JVM/Scala.js support, and the immutable API and testing expectations in `coding_style.md`. The issue's three possible directions are alternatives, rather than three required implementations. The simplest complete solution is to extend the existing compiled-Predef lazy handles to decode generated snapshots through `ProtoConverter`; deriving imports separately and threading a new context through callers are unnecessary.

## Scope decisions requiring ratification

There are no scope amendments requiring ratification. This design selects the issue's bundled serialized-package direction and preserves the requested outcome.

Approval or merge of this design PR ratifies only explicitly enumerated scope amendments; none are proposed here. The merged design document is this lane's `planned` milestone. Implementation follows separately.

## Existing behavior and investigation

`PackageMap.predefCompiledEmit` and `predefCompiledTypeCheckOnly` currently call `Package.toCompiled` on inferred lazy values. Those inferred values parse the embedded source, infer and assemble the package, and run `InferPhases.default.finishPackage` under `Par.noParallelism`. They do not consult `CompileCache`.

This family serves more than implicit imports. Current production consumers include `PackageSignatures`, `ProtoConverter`, `LibConfig`, `CompilerApi`, library `Command`, `RuntimeCommandSupport`, `LocalRuntime`, and `MixedCompilationSource`. Changing the two compiled lazy values therefore fixes the recurring cause at its existing common boundary.

The actual source build separately inserts `SourceUnit.predef` through `effectivePredefSources` and runs it through the normal inference/cache pipeline. Its cache identity already includes compiler identity, source, options, phase identity, and dependency information. That mechanism remains responsible for cold compilation and requested pass profiles.

Two details constrain the design:

- Emit uses `CompileOptions.Default`; the type-check-only global variant uses `CompileOptions.TypeCheckOnly`, includes `todo`, and has different pass settings. Store both results rather than deriving one from the other.
- Parsed exports are not the complete implicit import surface. `ExportedName.buildExports` expands constructor groups, while `Package.predefPackageForMode` also injects function types. Reading only parsed export names would omit constructor imports.

A disposable JVM spike against checkout `0b6e8897c` compiled both variants and exercised the existing package encoder and decoder:

| Variant | Serialized bytes | Exported names | Additional names after export expansion |
| --- | ---: | ---: | ---: |
| Emit | 48,027 | 153 | 11 |
| TypeCheckOnly | 54,036 | 154 | 11 |

For both variants, decoding preserved the interface, re-encoding produced identical bytes, and two independent source compilations produced identical serialized bytes. This supports deterministic build-generated snapshots. The experiment and its build output were removed; the working checkout remains unchanged. These results establish serialization feasibility, not a promised wall-time improvement.

The existing sbt build already accounts for Predef's compile-time embedding: `coreMacroInputDigest` hashes `core/src/main/resources/bosatsu/predef.bosatsu`, and `coreMacroInputOption` passes that digest through `Compile / extraIncOptions`. This invalidates both sbt 2's compile cache and Zinc when the macro input changes. Automatic snapshot generation must preserve that dependency in its bootstrap compiler as well as ordinary core compilation.

## Minimal alternative considered

The smallest partial change would compute implicit imports from the existing parsed Predef, correctly expanding constructor groups. It fails the issue's warm-run outcome because signature planning, decoding, library validation, and runtime loading can still force the compiled lazy values and perform the uncached compilation.

The selected smallest complete change keeps import derivation and callers intact and changes the compiled handles' backing data. A filesystem-cache approach could also work, but would require effectful preparation before synchronous callers such as signature planning, followed by context plumbing through the other consumers. Bundling avoids that additional lifecycle and migration.

## Detailed design

### Generate ordinary compiled-package data

The issue authorizes this mechanism with: “Persist the compiled Predef: either in the compile cache, keyed on the Predef source and compiler identity, or as a serialized package built with the compiler and shipped as a resource in the jar.” The base branch persists no result for the global compiled handles.

Add a JVM build-tool entry point, `GeneratePredef`. For each mode it obtains the existing source-inferred representation, applies `Package.toCompiled`, and serializes it with `ProtoConverter.packageToProto`. It must call the source-inference entry point directly, never the compiled handle whose data it generates.

Write both payloads into one generated, package-private Scala object, `PrecompiledPredefData`. It is a managed build output, not a checked-in source file. Use immutable lists of hexadecimal string chunks, with at most 16,000 ASCII characters per literal. The measured payloads require seven chunks each, approximately 204 KB of hexadecimal text in total. Keep chunks as separate literals instead of constant-folded string concatenations, since each whole payload exceeds the JVM string-constant limit.

Generated Scala data is the transport for the bundled serialized package. It follows the repository's existing practice of embedding data into compiled code and works for JVM, native image, Node, and browser builds without runtime resource discovery. sbt tracks this output as an ordinary managed Scala source.

Generation uses fixed mode order, lowercase hexadecimal, fixed chunk boundaries, UTF-8, and LF line endings. It contains no timestamps, absolute paths, or compiler commit labels. Identical compiler behavior and Predef source must produce bit-for-bit identical payloads and generated Scala text. Compare complete output bytes and leave the file untouched when identical, avoiding needless recompilation. Record the diagnostic generation command in the generated-file comment:

```sh
sbt "predefBootstrap/generatePredef"
```

Normal builds invoke this task automatically; developers do not need to remember a regeneration command or commit generated data.

### Integrate generation into the sbt dependency graph

The review adds this explicit requirement: “We should generate new data automatically, in a bit-for-bit identical form I think any time the predef.bosatsu changes, or compiler changes.” The base build embeds the source and compiles Predef at runtime; it generates no compiled snapshot. Extend sbt's existing managed-source mechanism to produce the snapshot before either platform compiles core.

Generating from `coreJVM/Test/runMain` cannot be a prerequisite of core compilation: compiling the generator's classpath would first require the data it generates. Use one private, unpublished JVM project, `predefBootstrap`, in `predef_bootstrap`, with this acyclic dependency graph:

```mermaid
flowchart TD
  deps["baseJVM + protoJVM + intdecideJVM"] --> bootstrap["predefBootstrap / Compile / compile"]
  bootstrap --> generate["predefBootstrap / generatePredef"]
  generate --> jvm["coreJVM / Compile / sourceGenerators"]
  generate --> js["coreJS / Compile / sourceGenerators"]
  jvm --> products["core compilation and downstream builds"]
  js --> products
```

The build wiring in `build.sbt` has these responsibilities:

1. Compile the current shared and JVM core **unmanaged** main sources in `predefBootstrap`, taking the list from `coreJVM / Compile / unmanagedSources` and excluding the production `PrecompiledPredef.scala` by its repository path. Add the bootstrap project's own generator and a build-only `PrecompiledPredef.scala` with the same internal entry-point signature. That implementation returns `Package.toCompiled(PackageMap.predefInferredForMode(mode))`, preserving the base branch's source-backed behavior inside the build tool. It needs no snapshot or decoder. Only one helper definition is present in each compilation.
2. Share core's relevant compiler settings and main library dependencies, and depend directly on `baseJVM`, `protoJVM`, and `intdecideJVM`. In particular, apply the existing `coreMacroInputOption -> coreMacroInputDigest` setting to bootstrap compilation too. Do not depend on core's products, tests, managed-source tasks, or generated data; do not place bootstrap classes on a production classpath or publish them.
3. Define `predefBootstrap / generatePredef` to obtain the bootstrap `Compile / fullClasspath`, ensuring current compiler classes and resources have been built, then run `GeneratePredef` through `Compile / runner`. sbt's runner isolates each invocation's compiler classes, so inferred lazy values do not survive compiler or source edits in an sbt session; a separate JVM is unnecessary. Write the single output beneath the bootstrap project's `target / "predef-snapshot"` directory, outside its source directories. Both modes must finish successfully before replacing the output; propagate the runner's failure so the dependent build fails rather than reusing an earlier file.
4. Copy that task's returned file into each platform's `Compile / sourceManaged` directory and register the copies through `Compile / sourceGenerators`. Preserve the generated file's modification time when copying. Both platforms use the same generation task and identical source contents, so a combined task graph generates once. The copies use ordinary managed-source roots, including for coverage reporting. Compilation and packaging depend on this source even when tests are skipped. A Scala.js-only build also runs the JVM bootstrap tool, then embeds the same portable Scala data.
5. Mark generation and its source-generator wrappers `Def.uncached`, following the existing sbt 2 pattern for tasks that write files. Run generation whenever the source-generation task is evaluated; rely on ordinary incremental compilation for the bootstrap compiler, and compare before writing the output. This deliberately avoids a second hand-maintained compiler-input fingerprint. Bootstrap sources, dependency products, protobuf changes, and compiler settings already participate in the compiler's cache key; the Predef macro digest covers its otherwise hidden file input. Bootstrap compilation remains cached; running the generator cannot be skipped on the strength of an old task result or an output file's existence.

Thus every ordinary core build computes snapshots with the current source and compiler, including after an edit in an already-running sbt session. A compiler change that leaves serialized output unchanged regenerates identical bytes without touching the output file. `clean` or a missing generated file needs no seed snapshot: the bootstrap compiler is source-backed and recreates it. This adds build-time compilation of core's JVM sources, kept incremental, in exchange for removing the runtime work and manual freshness maintenance. Tests below verify this build graph as well as serialization fidelity.

### Decode through the existing compiled handles

Add a small package-private `PrecompiledPredef` helper that selects the mode's chunks, decodes hexadecimal bytes, parses the existing protobuf package, and invokes `ProtoConverter.packagesFromProto` with that package supplied as a local node.

Check that the payload names `Bosatsu/Predef`, declares no imports, and decodes to the expected single package. Self references are reconstructed from the supplied package's own definitions, as confirmed by the spike. No new protobuf schema or artifact envelope is needed.

Change only the backing expressions of `predefCompiledEmit` and `predefCompiledTypeCheckOnly` to use this decoder. Preserve their lazy initialization, `predefCompiledForMode`, and the backward-compatible emit handle `predefCompiled`.

Retain `predefInferredForMode` and `predefInferred` for explicit source inference, existing tests, and generation. Their initialization must be independent of the compiled handles. Normal production consumers currently call the compiled family; no caller migration is required.

Malformed bundled data produces a compiler-internal error identifying the mode. Do not silently compile source as a fallback: doing so would conceal a broken distribution and restore the reported startup cost. The existing filesystem cache retains its independent miss, corruption, and write-failure behavior.

### Keep source compilation and imports on their current paths

Continue deriving implicit imports from compiled exports. This preserves constructor expansion, generated function types, sorting, deduplication, and the mode-specific `todo` surface.

Continue honoring explicit Predef interfaces in `effectivePredefSources` and explicit dependency interfaces during protobuf decoding. The bundle replaces only the existing compiler-Predef fallback.

Do not substitute the bundled normalized emit package into the source compiler's cache. Source compilation can request different pass profiles, including unoptimized emit, and must retain its existing cache identity and diagnostics.

A warm source build may still parse Predef while constructing its current source unit and hash. This design removes the expensive independent inference and finishing pass; the issue does not require zero parsing, and its parsed-import alternative also permits parsing.

## Behavioral properties

1. **No independent source compilation through production compiled handles.** Obtaining compiler-provided imports, interfaces, type environments, or implementations through the existing compiled family reaches bundled decoding rather than `compilePredefInferredForMode`.
2. **Snapshot fidelity and freshness.** For each mode, bundled bytes equal serialization of the current compiler's freshly source-compiled global Predef variant. This includes bodies, regions, types, constructor ordering, externals, and exports. The sbt managed-source dependency generates these bytes before production compilation; freshness does not depend on running tests or a manual command.
3. **Mode separation.** Emit retains its current runtime package and excludes `todo`; type-check-only retains its current package and includes `todo`.
4. **Override preservation.** An explicit Predef continues to determine imports and decoding dependencies wherever the existing APIs permit it.
5. **Cache preservation.** Source-unit compilation retains its options, keys, diagnostics, and recovery behavior. A warm cache bypasses inference/finishing; missing or unusable entries can still compile normally.
6. **Initialization progress.** A valid selected snapshot completes the existing lazy initialization and is reused. Invalid data terminates with a diagnostic rather than entering a fallback or retry loop.

The existing compiled lazy values enforce the first property across the bounded production caller inventory above. Review the call sites during implementation to confirm that none of those paths calls the explicit inferred APIs. Source-unit compilation is intentionally separate cache-managed work.

Safety is fidelity of the selected package and preservation of mode/override rules. Progress is successful lazy initialization for valid data and continued completion through the ordinary source compiler on cache misses. At build time, safety means production compilation consumes successfully generated current data; progress means a clean build can generate it without an existing snapshot, while generation failure terminates the build. No new workflow state machine is introduced, so a formal model is unnecessary.

## Validation and acceptance criteria

The implementation is accepted when:

- Both production compiled handles load bundled data, and their reachable initialization code does not invoke source inference or `finishPackage`.
- For both modes, fresh source compilation serializes byte-for-byte to the generated payload, and decoding/re-encoding preserves those bytes and the interface.
- Existing import, constructor, generated function-type, `todo`, explicit-Predef, signature, library, decoding, and runtime behavior remains correct.
- A cold then warm compilation of a self-contained fixture returns equivalent packages and diagnostics; an `InferPhases` counting wrapper records no finishing work on the fully warm pass. Existing corrupt-cache and missing-entry recovery tests still pass.
- The generated data compiles and loads on JVM and Scala.js and passes the existing native and backend integration checks.
- Normal sbt builds automatically generate both snapshots before compilation, including clean builds, Predef-only edits, compiler edits, and Scala.js-only builds. Generation is reproducible and remains usable independently of snapshot decoding.

Use property-check tests in `PrecompiledPredefTest` for hexadecimal byte round trips and invariance under different chunk boundaries. Reuse the existing `Bytes` hexadecimal rendering for expected encodings, with bounded generated byte arrays covering signed-byte values and empty input. Keep exact snapshot freshness, the two compile modes, malformed hexadecimal/protobuf, and unexpected package identity as focused case tests. Exercise warm/cold source behavior through the real filesystem-cache implementation backed by the existing `MemoryMain` test platform in `CompileCacheTest`.

Freshness tests compare the generated payload with independent source compilation through the production compiler on each platform. They detect incorrect bootstrap source selection or build wiring as well as serialization drift, and run in the normal core suite through the existing CI gate. The managed-source task, rather than a test failure followed by manual regeneration, enforces freshness in ordinary builds.

Validate the build dependency itself during implementation: start with no generated output and run `coreJVM/compile` and a Scala.js-only `coreJS/compile`; repeat without edits and compare the complete generated file bytes and modification time. Run two independent bootstrap generator invocations and require identical output. Temporarily make a valid Predef-only edit that changes serialized output, then a compiler edit that changes that output, and verify that ordinary compilation regenerates it without an explicit generation command; repeat the edit/rebuild checks within one sbt session. Reverting the edits must restore the original bytes. Also verify generation failure prevents packaging despite a previous output, deleting the output recreates it, and the bootstrap helper and classes are absent from production artifacts. Run these build checks with sbt 2 caching enabled so a cached task cannot hide missing dependencies.

Follow `coding_style.md`: compile frequently with `sbt "coreJVM/test:compile"`, run focused suites, then run `sbt "intdecideJVM/test; coreJVM/test; cli/test"` and `./test_cli.sh`. Run the shared freshness suite on `coreJS` and the applicable full CI matrix because decoded Predef implementations feed the runtime and backend paths. Use the existing coverage entry point and do not run scalafmt.

For performance assessment, populate a dedicated cache, then run separate compiler processes against that warm cache so process-local lazy initialization cannot mask the original defect. Use a self-contained fixture for required regression checks and `test_workspace` for comparison with the issue's measurement when its ordinary dependencies are available. Report startup time, CPU work, and bundle size; a CPU profile can corroborate removal of the former hotspot, while the accessor call graph establishes why that source-compilation path is unreachable. No fixed wall-time percentage is required.

Record the commands, compiler revisions, environment, and before/after results in the issue #2585 implementation code plan, or in a companion document whose filename starts with `2585-`. This design establishes the assessment procedure; the implementation records the measurements.

All blocking correctness evidence is produced by repository tests, build artifacts, and code review during implementation CI. Comparative performance measurements are produced locally by the implementation worker and require no external approval or service contract.

## Risks and rollout

- **Stale generated data:** the managed-source dependency runs generation with the current bootstrap compiler before core compilation. Reuse the Predef macro-input digest and bypass task-result caching for the writing tasks; exact-output tests and edit/rebuild checks verify this wiring. There is no checked-in payload to forget to update.
- **Bootstrap cycles and build cost:** the private bootstrap project uses current unmanaged sources and a source-backed helper, with no dependency on core or snapshots. Clean builds compile the JVM compiler sources twice; incremental compilation and writing only changed output limit repeat work. Do not replace this acyclic graph with a generator that depends on production core.
- **Decode cost and distribution size:** decoding replaces compilation but still allocates and consumes startup CPU. The spike bounds the raw payload near 100 KB; measure actual startup and linked artifact sizes during implementation.
- **Serialization differences:** typed packages cross the same supported conversion boundary as the compile cache. Exact-output, interface, and existing runtime/backend tests cover this change's use of that boundary.
- **Platform differences:** chunked ASCII data avoids filesystem and platform-specific decoding APIs. JVM/Scala.js tests and existing distribution checks cover packaging and linking.

Ship the build wiring and accessor change together, so all distributions contain both generated snapshots. There is no user-cache migration or cache-schema change. Rollback restores the original source-backed compiled handles and removes the generation dependency; existing cache contents remain usable under their current keys.

## Scope and size

Estimated size: **M**. Expect seven handwritten implementation paths: `build.sbt`, the existing `PackageMap`, a small production decoder, a JVM-only generator, a build-only source-backed helper, a shared freshness/property suite, and the existing compile-cache test suite. Including this managed design artifact gives eight concrete touch paths; the generated data lives under `target` and is not committed.

The handwritten change is modest, but generating two faithful compiler-produced artifacts and validating their build dependencies and shared runtime use warrants medium size. The spike resolved the main serialization, determinism, and payload-size uncertainties. Remaining uncertainty is startup cost and build/platform integration behavior, covered by implementation tests and measurements. No caller-wide context plumbing, compiler identity metadata changes, protobuf changes, or cache redesign is planned.
