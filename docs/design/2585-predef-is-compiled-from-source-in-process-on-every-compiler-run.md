---
issue: 2585
priority: 3
touch_paths:
  - docs/design/2585-predef-is-compiled-from-source-in-process-on-every-compiler-run.md
  - core/src/main/scala/dev/bosatsu/PackageMap.scala
  - core/src/main/scala/dev/bosatsu/PrecompiledPredef.scala
  - core/src/main/scala/dev/bosatsu/PrecompiledPredefData.scala
  - core/.jvm/src/test/scala/dev/bosatsu/GeneratePredef.scala
  - core/src/test/scala/dev/bosatsu/PrecompiledPredefTest.scala
  - core/src/test/scala/dev/bosatsu/tool/CompileCacheTest.scala
depends_on: []
estimated_size: M
generated_at: 2026-12-09T06:09:57Z
---

# Bundle compiled Predef snapshots for compiler startup

_Issue: #2585 (https://github.com/johnynek/bosatsu/issues/2585)_

## Summary

Replace the source-compiling Predef handles with generated, bundled snapshots for both compile modes. Reuse the existing protobuf converter and enforce freshness through tests, preserving implicit imports, explicit Predef overrides, and source-cache behavior.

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

For both variants, decoding preserved the interface, re-encoding produced identical bytes, and two independent source compilations produced identical serialized bytes. This supports a deterministic checked-in snapshot. The experiment and its build output were removed; the working checkout remains unchanged. These results establish serialization feasibility, not a promised wall-time improvement.

## Minimal alternative considered

The smallest partial change would compute implicit imports from the existing parsed Predef, correctly expanding constructor groups. It fails the issue's warm-run outcome because signature planning, decoding, library validation, and runtime loading can still force the compiled lazy values and perform the uncached compilation.

The selected smallest complete change keeps import derivation and callers intact and changes the compiled handles' backing data. A filesystem-cache approach could also work, but would require effectful preparation before synchronous callers such as signature planning, followed by context plumbing through the other consumers. Bundling avoids that additional lifecycle and migration.

## Detailed design

### Generate ordinary compiled-package data

The issue authorizes this mechanism with: “Persist the compiled Predef: either in the compile cache, keyed on the Predef source and compiler identity, or as a serialized package built with the compiler and shipped as a resource in the jar.” The base branch persists no result for the global compiled handles.

Add a JVM test-scope generator, `GeneratePredef`. For each mode it obtains the existing source-inferred representation, applies `Package.toCompiled`, and serializes it with `ProtoConverter.packageToProto`. It must call the source-inference entry point directly, never the compiled handle whose data it generates.

Write both payloads into one generated, package-private Scala object, `PrecompiledPredefData`. Use immutable lists of hexadecimal string chunks, with at most 16,000 ASCII characters per literal. The measured payloads require seven chunks each, approximately 204 KB of hexadecimal text in total. Keep chunks as separate literals instead of constant-folded string concatenations, since each whole payload exceeds the JVM string-constant limit.

Generated Scala data is the transport for the bundled serialized package. It follows the repository's existing practice of embedding data into compiled code and works for JVM, native image, Node, and browser builds without runtime resource discovery. Ordinary Scala source tracking also avoids adding macro inputs or a new build dependency cycle.

Generation contains no timestamps, absolute paths, or compiler commit labels. Record the regeneration command in the generated-file comment and in freshness-test failures:

```sh
sbt "coreJVM/Test/runMain dev.bosatsu.GeneratePredef core/src/main/scala/dev/bosatsu/PrecompiledPredefData.scala"
```

The generator belongs in test scope because it is a developer/build maintenance tool. Its source-inference path must remain usable when the existing snapshot cannot be decoded, allowing source, compiler, or protobuf changes to regenerate the data.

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

1. **No independent source compilation through compiled handles.** Obtaining compiler-provided imports, interfaces, type environments, or implementations through the existing compiled family reaches bundled decoding rather than `compilePredefInferredForMode`.
2. **Snapshot fidelity.** For each mode, bundled bytes equal serialization of the current compiler's freshly source-compiled global Predef variant. This includes bodies, regions, types, constructor ordering, externals, and exports.
3. **Mode separation.** Emit retains its current runtime package and excludes `todo`; type-check-only retains its current package and includes `todo`.
4. **Override preservation.** An explicit Predef continues to determine imports and decoding dependencies wherever the existing APIs permit it.
5. **Cache preservation.** Source-unit compilation retains its options, keys, diagnostics, and recovery behavior. A warm cache bypasses inference/finishing; missing or unusable entries can still compile normally.
6. **Initialization progress.** A valid selected snapshot completes the existing lazy initialization and is reused. Invalid data terminates with a diagnostic rather than entering a fallback or retry loop.

The existing compiled lazy values enforce the first property across the bounded production caller inventory above. Review the call sites during implementation to confirm that none of those paths calls the explicit inferred APIs. Source-unit compilation is intentionally separate cache-managed work.

Safety is fidelity of the selected package and preservation of mode/override rules. Progress is successful lazy initialization for valid data and continued completion through the ordinary source compiler on cache misses. No new workflow state machine is introduced, so a formal model is unnecessary.

## Validation and acceptance criteria

The implementation is accepted when:

- Both compiled handles load bundled data, and their reachable initialization code does not invoke source inference or `finishPackage`.
- For both modes, fresh source compilation serializes byte-for-byte to the committed payload, and decoding/re-encoding preserves those bytes and the interface.
- Existing import, constructor, generated function-type, `todo`, explicit-Predef, signature, library, decoding, and runtime behavior remains correct.
- A cold then warm compilation of a self-contained fixture returns equivalent packages and diagnostics; an `InferPhases` counting wrapper records no finishing work on the fully warm pass. Existing corrupt-cache and missing-entry recovery tests still pass.
- The generated data compiles and loads on JVM and Scala.js and passes the existing native and backend integration checks.
- Regeneration is reproducible and remains usable independently of snapshot decoding.

Use property-check tests in `PrecompiledPredefTest` for hexadecimal byte round trips and invariance under different chunk boundaries. Reuse the existing `Bytes` hexadecimal rendering for expected encodings, with bounded generated byte arrays covering signed-byte values and empty input. Keep exact snapshot freshness, the two compile modes, malformed hexadecimal/protobuf, and unexpected package identity as focused case tests. Exercise warm/cold source behavior through the real filesystem-cache implementation backed by the existing `MemoryMain` test platform in `CompileCacheTest`.

Freshness tests are the revision-binding mechanism for the bundled data: a compiler or source change that changes Predef output requires regeneration. They run in the normal core suite and therefore use the existing CI gate; no separate build task or workflow is necessary.

Follow `coding_style.md`: compile frequently with `sbt "coreJVM/test:compile"`, run focused suites, then run `sbt "intdecideJVM/test; coreJVM/test; cli/test"` and `./test_cli.sh`. Run the shared freshness suite on `coreJS` and the applicable full CI matrix because decoded Predef implementations feed the runtime and backend paths. Use the existing coverage entry point and do not run scalafmt.

For performance assessment, populate a dedicated cache, then run separate compiler processes against that warm cache so process-local lazy initialization cannot mask the original defect. Use a self-contained fixture for required regression checks and `test_workspace` for comparison with the issue's measurement when its ordinary dependencies are available. Report startup time, CPU work, and bundle size; a CPU profile can corroborate removal of the former hotspot, while the accessor call graph establishes why that source-compilation path is unreachable. No fixed wall-time percentage is required.

All blocking correctness evidence is produced by repository tests, build artifacts, and code review during implementation CI. Comparative performance measurements are produced locally by the implementation worker and require no external approval or service contract.

## Risks and rollout

- **Stale generated data:** exact-output freshness tests catch source or compiler changes that alter Predef. Regenerate and commit the data with those changes; unrelated compiler changes need no payload churn.
- **Bootstrap cycles:** keep generation tied directly to source inference and out of normal build-time code generation. A checked-in data object permits an ordinary clean build.
- **Decode cost and distribution size:** decoding replaces compilation but still allocates and consumes startup CPU. The spike bounds the raw payload near 100 KB; measure actual startup and linked artifact sizes during implementation.
- **Serialization differences:** typed packages cross the same supported conversion boundary as the compile cache. Exact-output, interface, and existing runtime/backend tests cover this change's use of that boundary.
- **Platform differences:** chunked ASCII data avoids filesystem and platform-specific decoding APIs. JVM/Scala.js tests and existing distribution checks cover packaging and linking.

Ship both snapshots and the accessor change together. There is no user-cache migration or cache-schema change. Rollback restores the original source-backed compiled handles; existing cache contents remain usable under their current keys.

## Scope and size

Estimated size: **M**. Expect six implementation paths: the existing `PackageMap`, a small decoder, one generated data file, a JVM-only generator, a shared freshness/property suite, and the existing compile-cache test suite. Including this managed design artifact gives seven concrete touch paths.

The handwritten change is modest, but maintaining two faithful compiler-produced artifacts and validating their shared runtime use warrants medium size. The spike resolved the main serialization, determinism, and payload-size uncertainties. Remaining uncertainty is startup cost and platform integration behavior, covered by implementation tests and measurements. No caller-wide context plumbing, build metadata changes, protobuf changes, or cache redesign is planned.
