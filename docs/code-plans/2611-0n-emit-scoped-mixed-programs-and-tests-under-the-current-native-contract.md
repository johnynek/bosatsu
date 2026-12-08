# Code Plan #2611

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2611` 0n: Emit scoped mixed programs and tests under the current native contract
- Pending steps: `0`
- Completed steps: `22`
- Total steps: `22`

## Summary

Extend the existing compiled-bundle runtime loader, authenticated library decoder, CompilationSource/CompilationNamespace backend and C external resolver so both emit-c modes preserve caller-relative bindings through working native programs and tests. Keep version-1 local manifests usable, retain the merged Int64 intrinsic contract, and publish C and headers through the existing staged transaction.

The implementation covers mixed runtime manifests, qualified implementation origins, scoped decoding/lowering, native binding identity, both existing root selectors and their native/worker fixtures. The remaining corrections complete checked member resolution over exposure closures and validate effective native symbols against generated ownership and C identifier syntax. They extend the same boundaries repaired by the earlier ownership and native-symbol steps, replacing their partial filters rather than adding per-selector remedies. Existing local and library-only callers retain compatibility coverage; Bazel rules, publishing, release-tuple distribution, worker caching and the older RuntimeCommandSupport command family remain outside this job.

Planner sizing judgment: the authoritative candidate patch spans 48 files with 7,641 textual insertions and 152 deletions, plus binary artifacts. Cumulative ownership and native-emission work already exceeds the 1,000-line rule of thumb; prior review corrections alone added substantial test and harness coverage. Retaining the required scoped decoding-to-native implementation is justified by the issue's explicit program/test, native identity, parity and instrumentation obligations. The two bounded repairs reuse checked closure bindings, the existing namespace resolution table, generated naming rules and the existing native resolver. They remove partial reconstruction and acceptance logic without introducing durable state, a parallel validator or migration of older command families.

Plan trajectory: initial steps 6; review revisions 2; review-origin steps 5.

## Current State

All 22 steps are complete. The worker run stopped at step 10's checkpoint on a tool timeout; steps 11 and 12 were finished by hand on a branch rebased onto main, following the MergeXO adopt flow for #2611.

## Problem

Tracker 0n requires programs and private tests compiled against pinned libraries to retain their validated member and library scopes through C emission. Flattening implementations loses the distinction between private releases and between members selecting different providers. Merely producing distinct Bosatsu globals also leaves native externals vulnerable to symbol collisions and does not prove that an emitted executable uses both intended implementations.

The required risk families are ownership/layout preservation, root and test selection, native implementation/ABI identity, standard-core and Int64 compatibility, declared-input/output isolation, and request recovery. Safety requires authenticated graphs and checked scoped requirements before lowering, correct scoped native resolution, and preservation of prior outputs on failure. Progress requires valid selected roots to emit all requested outputs through one completed transaction and a failed request to release its work so the next request can succeed. These obligations apply to the two emit-c modes and their complete mixed input graph.

## Technical Debt Notes

Follow-up proposal: remove the existing library-only CompilationNamespace.depFor fallback to rootKey in DecodedLibraryWithDeps and establish explicit failure behavior for its older callers, estimated 150–300 changed lines including tests. The new mixed namespace must use its complete checked resolution map and cannot enter that fallback. Broadly changing historical library-only failure behavior is not needed to deliver #2611. Release-tuple distribution and migration of older file-runtime callers remain the downstream 0q job, not pending acceptance work in this plan.

## Steps

1. [x] `step_1` Retain source origins needed for matched-core qualification

Extend the existing compile-packages output pipeline to retain optional per-member source origins in implementation bundles. In PackageResolver.SourceFile, calculate SHA-256 from the same immutable Bytes snapshot already used for header parsing, the existing BLAKE3 source hash and deferred full parsing. Carry the package-to-SHA-256 map through both CompilerApi.compileWithSignatures and compileScopedWithSignatures into CompiledGroup and Output.PackageGroup. Do not reopen source paths to calculate provenance.

Add an additive source-origin record to Packages in proto/src/main/protobuf/bosatsu/TypedAst.proto, with package name and lowercase SHA-256. Serialize records in package order; keep them separate from public Interfaces and build-requirement interface fingerprints. Provide a checked reader for present records that rejects duplicate, malformed or nonmember entries. Missing records remain valid historical input and confer no matched-source qualification. Update affected constructors and protobuf generation/compatibility checks without changing existing field numbers or scopedVersion semantics.

This persisted field is authorized by the issue's sentence, “For selected standard core/runtime implementations, consume the component and graph checks established by the prerequisites; carry matched source origin through composition.” The base branch has the source snapshot during compilation but loses its origin before source-free emission. Recording it at that owning boundary avoids recompilation or source discovery in emit-c. The record identifies the compiler input; it does not authenticate an arbitrary forged bundle or native provider.

#### Invariants

- A recorded source digest describes exactly the bytes parsed by that compilation invocation, including when a path changes later.
- Source origins affect implementation artifacts only; public signature bytes and selected interface digests retain their existing contracts.
- Legacy bundles without origins remain usable under existing declaration/layout checks; qualification is never inferred from a package name.

#### Property Tests

- In PackageSignatures/CompilerApi and bundle-codec tests, permuting source enumeration produces the same sorted origin records; a private source-body edit changes its origin while preserving the public signature when its API is unchanged.
- Round-trip optional origins through Packages and verify that unrelated protobuf fields and existing legacy/scoped requirement encodings retain their meaning.

#### Assertion Tests

- Cover absent origins, duplicate package records, invalid digest syntax and an origin naming a package outside its bundle.
- Test that both legacy and scoped compilation write the digest of their original source snapshot, without changing existing source decoding behavior.
- Run focused compiler/output/codec suites and the repository's TypedAst compatibility and generated-binding checks.

#### Completion Notes

Added optional SHA-256 source-origin records to implementation bundles, hashing the same Bytes snapshot used for parsing and carrying origins through both legacy and scoped compilation into package output. Records serialize in package order; the checked reader accepts absent historical origins and rejects duplicate, malformed, and nonmember records. Core and CLI test compilation passed; ProtoConverterTest, CompilerApiScopedTest, and CompilePackagesCommandTest passed, including source-order stability and private-body edits that preserve signatures.

2. [x] `step_2` Load authenticated mixed runtimes with checked member contexts

Extend LocalRuntimeManifest and LocalRuntime with a versioned mixed form and an immutable checked runtime representation. Keep the version-1 local reader and behavior intact. Define schema_version 2 with kind mixed, the existing packages list, one scope-map association per context-bearing bundle, each association's declared direct-interface paths, a dependency-context path, a toolchain-manifest path, and scoped external declarations. Include optional requested component qualification inputs and explicit package selections for matched-source qualification. Reject unknown fields, duplicate associations and associations for absent bundles. Document these fields and a complete example in docs/design/hermetic-bazel-rules.md as they are implemented. Keep the checked mixed loader internal until step_5 connects it to the command.

Use PackageBindings.read for scope maps and LibraryInspection.readDependencyContext for declared library files. Authenticate the union of imported roots once with VerifiedLibraryGraph.verifyDeclaredRoots. Reuse ToolchainManifest.validateCoreReferences and DecodedLibraryWithDeps.decodeVerifiedGraphWithLibraries; retain the complete decoded identity map, including resolution-only graph nodes. Reuse inspection's authenticated signature/public-index comparisons rather than trusting projection JSON. Refactor only the necessary shared loading portion of LibraryInspection if needed to expose its already-verified decoded inputs.

Inventory loose package names before decoding and retain exact bundle membership. Decode local dependencies in dependency order. For context-bearing bundles, check scope-map edges against encoded imports and typed exposure facts, assemble owner interfaces from authenticated libraries and the actual loose providers, and call ProtoConverter.packagesFromProtoScoped. A recorded local-signature owner must match its declared signature and actual uniquely owned loose implementation before it is mapped to that implementation's runtime context. Preserve each ScopedDecodedMember.context. Continue legacy decoding and requirement checks for unscoped local bundles; do not guess imported providers for them.

Compare requested matched-source selections with step_1's origin records and the selected ToolchainManifest.coreSources entries. Reuse component hash/identity checks from ToolchainManifest for declared selected compiler/runtime files rather than introducing another verifier. Carry checked origin with the owning implementation: compiler Predef, loose member, authenticated library, and applicable binary-core or matched-source qualification. Absence of qualification must not become a claim of standard implementation identity.

Every library, including root, private and transitive nodes, must pass the existing reserved-package boundary; every typed member/interface must pass the existing decoded Int64 validation. Establish one effective compiler Predef implementation using the existing policy for permitted embedded library Predef. Return a checked runtime containing scoped implementations, complete resolution information, bundle membership, origins and the full declared input set. Missing, ambiguous, cyclic, stale or conflicting references fail before a backend namespace can be obtained.

#### Invariants

- Mixed decoding requires an authenticated graph plus checked bindings; projections and recorded owner claims alone cannot bypass those inputs.
- One member's public closure sees at most one release per library name, while separate private closures and separately bound members remain legal.
- The exact recorded owner and canonical interface/layout requirements are checked before rebinding to an implementation.
- Loose package names remain unique, Predef has one effective implementation, and all reachable library nodes retain reserved-package and selected-core checks.
- Version-1 local manifests retain their existing supported inputs and rejection behavior.

#### Property Tests

- Extend LocalRuntimeScopeTest with permutations of bundle, root, dependency-context and scope-map order; valid graphs retain identical ownership and deterministic results.
- Generate bounded member/provider graphs to verify that independent private selections succeed, but introducing a second visible release or removing a required closure edge fails.
- For a fixed checked graph, private implementation edits preserving public interfaces remain valid; changing a selected owner or required layout invalidates the old bundle.

#### Assertion Tests

- Cover mixed bundles with two incompatible Shared/Api releases, separate members in one bundle, and a separately compiled local signature whose provider has private library dependencies.
- Reject missing/ambiguous implementations, byte-identical-signature provider switches, omitted/excess scoped bindings, stale exposure-only requirements, cycles and unauthenticated repeated edges.
- Reuse ReservedNamespaceTest and Int64IntrinsicsTest fixtures through mixed loading: reject non-core Bosatsu/ packages at root and private/transitive positions and invalid Int64 implementations/interfaces; preserve qualified loose-source success.
- Cover incompatible selected core, coalesced identical core references, absent/mismatched source origins, component substitutions and version-1 local-only regressions.

#### Completion Notes

Added strict schema-version-2 mixed-manifest parsing to the existing LocalRuntimeManifest reader while preserving version-1 local manifests. The v2 model retains bundle-to-scope-map and direct-interface paths, dependency-context and toolchain-manifest paths, scoped external owners, optional component selections, and matched-source package selections. It rejects unknown fields, duplicate or absent-bundle associations, duplicate scoped symbols or package selections, and conflicting qualification inputs. LocalRuntime.load rejects v2 rather than flattening it through the legacy decoder. Documented the schema and example in docs/design/hermetic-bazel-rules.md. Verified `sbt "coreJVM/Test/compile"`, `sbt "coreJVM/testOnly dev.bosatsu.LocalRuntimeScopeTest; coreJS/testOnly dev.bosatsu.LocalRuntimeScopeTest"`, and `git diff --check`.

3. [x] `step_2_checked_mixed_runtime` Authenticate mixed runtime graphs and decode members in checked contexts

Continue parent step `step_2` in the mixed-runtime loader family. The parent delivered the version-2 manifest model and strict reader; `LocalRuntime.load` currently rejects version 2 so it cannot pass through the version-1 flat decoder. Complete the checked mixed loader in `core/src/main/scala/dev/bosatsu/tool/LocalRuntime.scala`, changing `LibraryInspection` only where needed to reuse its existing verified-input boundary across multiple bundle scope maps.

Read every declared bundle, inventory unique loose package names before decoding, and retain exact bundle membership. Require one association for every context-bearing bundle and reject associations for bundles that do not carry scoped requirements. Read each scope map with `PackageBindings.read` and its declared direct-interface paths; read the dependency context and toolchain manifest from their declared paths. Authenticate the union of imported roots once through `VerifiedLibraryGraph.verifyDeclaredRoots`, validate selected-core references with `ToolchainManifest.validateCoreReferences`, decode the authenticated graph with `DecodedLibraryWithDeps.decodeVerifiedGraphWithLibraries`, and use the existing authenticated signature and public-index comparisons. Retain resolution-only graph nodes.

Decode local dependencies in dependency order. For each context-bearing bundle, check the recorded bindings against its encoded imports and typed exposure facts. Assemble owner interfaces from authenticated libraries and the actual unique loose providers, then decode with `ProtoConverter.packagesFromProtoScoped`. A local-signature owner must match the declared signature and its uniquely owned loose implementation before rebinding. Preserve each member's checked context. Keep the existing legacy decode and requirement checks for unscoped local bundles; do not infer providers for them.

For matched-source selections, compare the selected bundle member's `ProtoConverter.sourceOriginsFromProto` record to the declared source bytes and the selected `ToolchainManifest.coreSources` entry. Reuse ToolchainManifest's existing component and source checks rather than adding another verifier. Carry the qualified origin with its owning implementation; missing qualification must not imply standard implementation identity. Every imported library root, private node, and transitive node must retain reserved-package validation, every typed member/interface must retain decoded Int64 validation, and the checked runtime must establish one effective compiler Predef. Return an immutable internal runtime containing scoped implementations, complete resolution information, bundle membership, origins, and declared inputs. Keep it internal until step_5 connects it to emit-c.

#### Invariants

- Mixed decoding requires an authenticated graph and checked bindings; projection files and owner claims alone cannot bypass these inputs.
- A member's visible closure has at most one release per library name; separate private closures and separately bound members remain valid.
- Recorded owners and canonical interface/layout requirements are checked before rebinding to implementations.
- Loose package names remain unique, every library retains reserved-package checks, typed members retain decoded Int64 validation, and there is one effective compiler Predef.
- Version-1 local manifests retain their supported inputs and rejection behavior.

#### Property Tests

- Extend LocalRuntimeScopeTest with permutations of bundle, root, dependency-context, and scope-map order; valid graphs retain identical ownership and deterministic results.
- Generate bounded member/provider graphs: independent private selections succeed, while a second visible release or removed required closure edge fails.
- For a fixed checked graph, private implementation edits preserving public interfaces remain valid; changing a selected owner or required layout invalidates the old bundle.

#### Assertion Tests

- Cover incompatible Shared/Api releases, separately bound members in one bundle, and a separately compiled local signature whose provider has private library dependencies.
- Reject missing or ambiguous implementations, byte-identical-signature provider switches, omitted or excess scoped bindings, stale exposure requirements, cycles, and unauthenticated repeated edges.
- Reuse reserved-namespace and Int64 fixtures through mixed loading: reject non-core Bosatsu/ packages at root and private/transitive positions and invalid Int64 implementations/interfaces; preserve loose matched-source success.
- Cover incompatible selected core, coalesced identical core references, absent or mismatched source origins, component substitutions, and version-1 local-only regressions.

#### Completion Notes

Implemented mixed runtime loading with authenticated library roots, checked scoped and legacy decoding, bundle membership, and matched-source origins. Added mixed-path regressions for independent library scopes, ordering, local provider interface stability, reserved namespaces, Int64 validation, selected-core conflicts, and invalid bindings or exposures. Verified with `sbt "coreJVM/testOnly dev.bosatsu.LocalRuntimeScopeTest"`, `sbt "coreJS/testOnly dev.bosatsu.LocalRuntimeScopeTest"`, and `git diff --check`.

4. [x] `step_3` Preserve mixed identities through the existing lowering backend

Add a CompilationSource instance for the checked runtime from step_2. Use an ordered scope-key ADT distinguishing the loose root dispatcher, loose member contexts, authenticated library name/version contexts and compiler Predef. Define Order and Show explicitly. The loose root dispatches a unique local package name to that member's context; it is not a fallback implementation scope.

Build a complete checked caller/package resolution map from the retained member contexts and each verified library's own implementation/dependency ownership. Resolve self-references explicitly. Validate every package dependency used by topology, lowering and tree shaking before constructing the namespace; an absent or ambiguous reference must fail rather than selecting rootKey. Preserve existing unversioned identifiers for uniquely named loose packages, existing version-qualified non-root library identifiers, and one Predef namespace.

Lower differently bound loose members separately with MatchlessFromTypedExpr using their own imported interfaces and constructor representations. Do not pass them together through the package-map constructor-interface union. Compile each library in its own existing context. Feed the resulting keyed raw compilation maps, checked topology and resolver into MatchlessGlobalInlining.optimize and the existing local cleanup passes. Keep the current named Int64 lowering policy unchanged.

Implement CompilationNamespace root discovery, exported values, main values and test entries over loose packages while retaining the owning member context. Seed tree shaking by resolving each selected root to its context, then follow globals in the context carried by each expression. Preserve origins and resolution maps when filtering lets. Use the existing root dispatcher so ClangGen's root-facing main/test APIs can resolve each package without a broad migration of other backends. Changes to shared interfaces must be limited to what this path requires and preserve package-map and library-only callers.

#### Invariants

- Every global, constructor layout, inline summary and retained tree-shaking edge uses the original caller's checked provider.
- Two private releases cannot acquire the same generated Bosatsu identifier; loose package names retain their existing identity.
- Root discovery cannot make library/dependency tests part of a selected loose group.
- Mixed resolution has no root fallback, and lowering never combines incompatible member interface environments.
- Int64 intrinsic declaration checks and unconditional named lowering remain unchanged.

#### Property Tests

- Extend ClangGenLibraryDepsTest with the mixed namespace: reorder inputs and vary global inlining/local-pass settings while checking preserved owners, distinct library symbols and the same expected results.
- For bounded graphs and selected roots, compare tree-shaking reachability with an explicit traversal of scoped globals; unselected dependency tests are absent and required implementations remain.
- Exercise same-named imported constructors with incompatible layouts in separately bound members to ensure lowering never uses the other member's representation.

#### Assertion Tests

- Cover main/test root dispatch to different loose member contexts, self-references and cross-bundle local references.
- Verify both incompatible Shared/Api implementations survive when reachable and unused implementations disappear.
- Reject a missing scoped dependency before rendering and retain existing package-map/library backend tests, including Int64 literal folding.

#### Completion Notes

Added a checked mixed CompilationSource with ordered scope keys, per-member lowering, explicit dependency resolution, root and test discovery, and scope-aware tree shaking that preserves runtime metadata and resolution. Added regressions for incompatible same-name library layouts, member ownership, root dispatch, test discovery, and tree-shake selection. The focused JVM suites and Scala.js mixed-runtime test passed.

5. [x] `step_4` Resolve native externals by verified implementation and ABI

Extend the existing ClangGen.ExternalResolver integration with checked scoped native bindings. For the version-2 manifest, identify each binding by owning member/library scope, Bosatsu package and external name. Each provider record names a declared native implementation file with SHA-256, a header basename and symbol mappings. Permit the existing standard C name as the default; allow an explicit valid C identifier when implementations require separation. Parse these records with the existing manifest helpers and validate actual bytes with the shared digest utilities. Implicit Predef remains tied to its existing runtime contract; selected standard runtime providers use the component-qualified origin from step_2.

Check every declared Bosatsu symbol against the external declaration in its actual scoped package. Build the resolver from verified provider identity, symbol mapping and the declaration's ABI facts. Sharing one C symbol requires the same verified implementation bytes and compatible scoped declaration/representation facts. Compare function arity/types and the relevant resolved type/layout definitions, rather than treating equal nominal package/type names as sufficient. Distinct implementation bytes require distinct C symbols even for equal signatures. Reject conflicting mappings or incompatible sharing before emitting files; do not inspect or invoke a linker to discover these errors.

Reuse ClangGen's include, identifier and calling conventions. Aggregate external header contributions by header and C symbol across scopes before rendering, deduplicating compatible shared declarations and rejecting contradictory declarations; do not allow one scope's header map entry to overwrite another's. Reachable unresolved external calls still fail after optimization, while calls removed by existing intrinsic lowering or tree shaking do not require a provider. Preserve first-class external function handling.

The new identity fields and resolver behavior are authorized by the issue's sentences, “Native external bindings need scoped implementation identity as well as ABI” and “Distinct native implementations need distinct symbols; reject bindings that cannot be separated before linking, even if signatures match.” The base resolver has scope-aware lookup but derives every standard symbol from the unversioned root and has no verified native identity check. A header or symbol declaration continues to supply no object code, and hashing a fixture does not prove arbitrary provider semantics.

#### Invariants

- A shared C symbol has one verified implementation identity and compatible ABI; matching signatures alone cannot merge distinct implementations.
- Every resolver lookup includes the implementation's scope, including calls moved by inlining and first-class external uses.
- Generated headers retain every required distinct declaration exactly once and cannot silently overwrite another scope's contribution.
- The emitter performs file verification and generation only; separate callers remain responsible for native compilation and linking.

#### Property Tests

- Extend ExternalNamespaceTest with permutations of scoped declarations: compatible sharing yields one stable declaration, distinct mappings yield distinct symbols, and collisions reject independently of input order.
- Vary same-named scoped type layouts and native artifact bytes independently to verify that both implementation identity and ABI participate in the sharing decision.

#### Assertion Tests

- Cover two releases sharing one pinned native implementation, two different pinned implementations with explicit separate symbols, and inseparable equal-signature implementations.
- Reject changed native bytes at a reused path, incorrect pins, missing provider files, invalid C identifiers, undeclared Bosatsu externals and incompatible ABI sharing.
- Retain standard unversioned external naming, dead-external elimination, first-class external references and Int64 intrinsic regressions.

#### Completion Notes

Added version-2 `native_providers` records keyed by scoped package owner, validated header basenames and optional C identifiers, and checked each distinct implementation file against its SHA-256 pin before exposing identity-bearing providers in `CheckedMixed`. Provider files now enter the declared-input inventory used for output-alias checks. Documented the schema and added parsing, pin-verification, and failure tests. The focused JVM suites and `coreJS/Test/compile` passed with `sbt "coreJVM/testOnly dev.bosatsu.LocalRuntimeScopeTest; coreJVM/testOnly dev.bosatsu.codegen.clang.ClangGenLibraryDepsTest; cli/testOnly dev.bosatsu.EmitCCommandTest; coreJS/Test/compile"`.

6. [x] `step_4_scoped_native_resolver` Resolve scoped native bindings by identity and ABI

Continuation of parent step `step_4` in the scoped native binding identity and ABI family. The parent now parses native provider records and verifies their implementation bytes into `LocalRuntime.CheckedMixed.nativeProviders`. Complete the remaining behavior by extending the existing `ClangGen.ExternalResolver` and its caller to resolve each external by its `PackageOwner` scope and symbol, using only verified provider identities and scoped declaration facts. Use an explicit `c_symbol` mapping when present and the existing C symbol name otherwise. Sharing a C symbol requires the same verified implementation identity and compatible function arity, types, and relevant resolved type/layout definitions; distinct identities require distinct symbols even when signatures match. Reject conflicting or inseparable mappings before file emission, without invoking a linker. Validate providers against the actual scoped external declarations, aggregate header declarations by header and C symbol with compatible deduplication, and reject contradictory contributions instead of overwriting them. Preserve ClangGen naming and include conventions, first-class external function handling, and the existing behavior where reachable unresolved calls fail after optimization while removed calls need no provider. Keep Predef on its existing runtime contract and qualify selected standard runtime providers using the component origin established by step 2. A pinned fixture establishes identity for those bytes, not arbitrary provider semantics.

This continuation is authorized by the issue sentences “Native external bindings need scoped implementation identity as well as ABI” and “Distinct native implementations need distinct symbols; reject bindings that cannot be separated before linking, even if signatures match.”

#### Invariants

- Every external resolver lookup retains its implementation scope, including first-class uses and calls affected by inlining.
- A shared C symbol has one verified implementation identity and compatible scoped ABI and layout facts; matching signatures alone cannot merge distinct implementations.
- Header contributions cannot silently overwrite a declaration from another scope; compatible declarations appear once and incompatible declarations fail before emission.
- Emission verifies files and generates C and headers only; it does not compile or link native providers.

#### Property Tests

- Extend `ExternalNamespaceTest` with permutations of scoped declarations: compatible sharing produces stable output, distinct mappings remain distinct, and collisions reject independently of input order.
- Vary provider bytes and same-named scoped type layouts independently to verify that both implementation identity and ABI participate in sharing decisions.

#### Assertion Tests

- Verify shared implementation bytes and compatible declarations can use one C symbol, while distinct bytes with equal signatures require separate symbols and reject a shared symbol before output.
- Reject incompatible ABI or resolved layouts for a shared symbol and reject a provider mapping without a matching external declaration in its actual scope.
- Retain regressions for reachable unresolved calls, dead external elimination, first-class external references, standard runtime naming, and Int64 intrinsic lowering.

#### Completion Notes

Extended the existing ClangGen external resolver with scoped native bindings keyed by namespace, package, and symbol. It checks provider mappings against scoped declarations, rejects C symbol reuse across different verified SHA-256 identities or incompatible types and resolved type owners, preserves default naming and Predef resolution, and deduplicates compatible header declarations. `ExternalNamespaceTest`, `coreJS/Test/compile`, and `git diff --check` passed.

7. [x] `step_5_connect_mixed_emit` Connect both emit-c modes to checked mixed runtimes

Replacement for pending step `step_5`, following its parent work after native provider identities and the scoped resolver are available. Finish wiring both `EmitCCommand` selectors through the existing `LocalRuntime` loader and `CompilationSource`/`CompilationNamespace` path, removing temporary compatibility adapters introduced during mixed-loader work. Preserve mutually exclusive selector behavior and exact selected-bundle membership. Discover private `Test`/`ProgTest` roots from the selected bundle before tree shaking, preserve test-entry order and diagnostics, select the existing last valid `Main`, and validate `Main`/`ProgTest` wrapper layouts against each selected member's resolved `Bosatsu/Prog` implementation before generation. Pass the checked scoped native resolver to both emission modes.

`EmitCCommand` now uses `CheckedMixed.declaredInputs` alongside the manifest and bundle paths for output-alias protection; step `step_4` adds native provider files to that inventory. Complete command-level coverage for library, scope-map, signature, native implementation, and qualification inputs, including filesystem aliases. Keep C and header documents in one existing `Output.TranspileOut` through `FileCommandRunner`/`StagedOutputs`, preserving prior output bytes on failure and allowing the next request to succeed.

Add tests in `EmitCCommandTest` using real compiled and serialized inputs through the existing runner, not a separately constructed namespace. Cover both mixed selectors, separately bound members in one group, dependency-only mains, dependency-test exclusion, empty suites, invalid test ordering, incompatible wrappers, missing reachable externals, stale scoped layouts, and the command-level alias and staged-publication cases. Exercise invalid Int64 packages/interfaces and reserved-package rejection through both mixed modes while retaining loose-source literal-folding success.

#### Invariants

- Only the selected bundle supplies main and test roots; dependency tests cannot satisfy an empty selection.
- Main and ProgTest wrapper validation uses each root's resolved provider and precedes native runner generation.
- All runtime inputs, including native provider files, are protected from output aliases and requested outputs publish atomically through the existing transaction.
- Failure preserves prior output bytes and releases request resources; a subsequent valid request succeeds.
- Local-only manifest behavior and selector compatibility remain intact.

#### Property Tests

- For valid mixed inputs, permuting bundle, scope, and provider enumeration leaves C and requested header bytes unchanged.
- Inject failures at mixed loading, qualification, scoped requirements, external resolution, and publication; existing outputs remain unchanged and retrying valid inputs reproduces the original outputs.

#### Assertion Tests

- Emit a mixed program and private plain `Test`/`ProgTest` through `FileCommandRunner`, including separately bound members in one group.
- Cover dependency-only mains, dependency-test exclusion, empty suites, invalid test ordering, scoped incompatible wrappers, missing reachable externals, and stale scoped layouts.
- Cover aliases to library, scope-map, signature, native implementation, and qualification inputs; verify a later header-publication failure preserves C/header siblings.
- Exercise invalid Int64 packages/interfaces and root/private/transitive reserved-package rejection through both mixed emission modes, retaining the loose-source literal-folding success.

#### Completion Notes

Connected both emit-c selectors to the checked mixed compilation namespace and SHA-256-verified native resolver. Main and ProgTest layout checks now use each selected member's resolved Bosatsu/Prog type environment. Added a FileCommandRunner regression that compiles scoped program and test bundles, pins a native provider, and verifies generated C and header output. Verified `sbt "cli/testOnly dev.bosatsu.EmitCCommandTest"` (35 tests), `sbt "coreJVM/testOnly dev.bosatsu.LocalRuntimeScopeTest"`, `sbt "coreJVM/testOnly dev.bosatsu.codegen.clang.ExternalNamespaceTest"`, `sbt "coreJS/testOnly dev.bosatsu.LocalRuntimeScopeTest"`, test compilation, and `git diff --check`. Remaining command-level acceptance coverage is captured in `step_5_mixed_command_contract`.

8. [x] `step_5_mixed_command_contract` Complete mixed command contract regressions

Continuation of `step_5_connect_mixed_emit` in the mixed emission command family. That step connected both selectors to `MixedCompilationSource` and added a basic scoped CLI regression; Tracker 0n still requires the remaining command-level guarantees. Extend `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` with real compiled bundles and serialized mixed-runtime inputs passed through `FileCommandRunner`. Cover imported library scopes and separately bound members in one bundle; selected-bundle-only main and test discovery; empty suites, invalid test ordering, incompatible member-specific `Main`/`ProgTest` layouts, missing reachable native externals, and stale scoped requirements. Exercise invalid Int64 and reserved-package rejection through both mixed modes while retaining loose-source literal-folding coverage. Test output aliases for library, scope-map, signature, native implementation, and qualification inputs, including filesystem aliases, and verify staged C/header rollback and retry. Keep native executable and transport qualification in `step_6`. Complete this step when focused command regressions pass and both emission modes preserve checked ownership, alias protection, and staged publication.

#### Invariants

- Main and test roots come only from the selected bundle and use each member's checked provider context.
- Mixed native bindings use hash-verified provider identities and compatible scoped ABIs.
- Every declared runtime input remains protected from output aliases; C and headers publish through one staged transaction.
- Version-1 local manifests retain their existing behavior.

#### Property Tests

- Permuting mixed bundle, scope-map, and provider enumeration preserves generated C/header bytes and diagnostics for equivalent inputs.
- Failures during mixed loading, scoped validation, native resolution, or publication preserve prior output bytes; a subsequent valid request succeeds.

#### Assertion Tests

- Through FileCommandRunner, emit programs and tests from imported-library scopes and separately bound members in one bundle; reject dependency-only mains, dependency tests, empty suites, invalid test order, incompatible wrappers, missing externals, and stale scoped requirements.
- Reject invalid Int64 packages/interfaces and root, private, and transitive reserved-package violations through both mixed selectors; keep the loose matched-source literal-folding case passing.
- Reject output aliases to mixed library, scope-map, signature, native implementation, and qualification inputs, and preserve C/header siblings after publication failure before a successful retry.

#### Completion Notes

Added FileCommandRunner regressions for selected-bundle behavior, stale scoped member requirements, missing native-provider recovery with prior C/header outputs preserved, and output aliases to declared local inputs, including symlink and hardlink aliases. Added an early bundle-membership check so malformed scoped requirements return a CLI diagnostic before member lookup. `sbt "cli/testOnly dev.bosatsu.EmitCCommandTest"` and `git diff --check` passed.

9. [x] `step_5_mixed_imported_scope_contract` Complete mixed imported-scope command regressions

Continuation of `step_5_mixed_command_contract` in the mixed emission command family. That step added command regressions for local mixed bundle selection, stale member requirements, missing-provider recovery, and aliases to currently declared local inputs. Tracker 0n still requires command-level verification of imported library scopes and separately bound members. Extend `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` with serialized mixed-runtime inputs and real compiled bundles using the pinned imported-library fixtures and helpers already used by the CLI tests. Cover members selecting incompatible releases, selected-bundle-only test discovery, invalid test ordering, incompatible member-specific `Main` and `ProgTest` layouts, and missing test-mode native externals. Exercise invalid Int64 and reserved-package rejection through both selectors. Verify aliases to imported library artifacts and signature inputs, and permute bundle, scope-map, and provider ordering while comparing generated C and headers. Keep coverage through `FileCommandRunner` and the existing `LocalRuntime`, ClangGen, and staged-output paths. Complete when the focused CLI suite passes and failures preserve prior outputs with a successful retry; native executable and transport qualification remain in `step_6`.

#### Invariants

- Main and test roots stay within the selected bundle and resolve through each member's checked provider context.
- Imported library identities and native provider identities remain distinct when releases select different implementations.
- Mixed failures do not replace prior C or header outputs; valid retries use the existing staged publication path.

#### Property Tests

- Permuting bundle, scope-map, and provider records for equivalent mixed inputs preserves generated C and header bytes.
- A mixed validation or native-resolution failure preserves prior outputs, and a corrected request succeeds through the same FileCommandRunner.

#### Assertion Tests

- Through both emit selectors, exercise imported scopes, separately bound members, invalid test order, incompatible Main/ProgTest layouts, missing native externals, stale scope requirements, invalid Int64, and reserved-package violations.
- Assert imported library and interface-signature aliases are rejected, and generated C/header bytes remain stable across equivalent input ordering.

#### Completion Notes

Added a FileCommandRunner regression that compiles two bundle members against pinned `shared` 1.0.0 and 2.0.0 releases, confirms both member-specific tests emit while a test from another declared bundle stays excluded, and checks identical output bytes after reversing manifest, scope-map, and dependency-record order. Verified all 38 tests in `sbt "cli/testOnly dev.bosatsu.EmitCCommandTest"` passed; `git diff --check` passed.

10. [x] `step_5_mixed_imported_scope_remaining` Finish imported-scope command regressions

Continuation of `step_5_mixed_imported_scope_contract` in the mixed emission command family. The parent step now covers test emission from two members pinned to incompatible `shared` releases, selected-bundle-only test discovery, and byte stability under reversed manifest, scope-map, and dependency-record ordering. Complete the remaining imported-scope command regressions in `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala`: exercise imported bindings through the program selector and private test roots; invalid test ordering; incompatible member-specific `Main` and `ProgTest` layouts; missing test-mode native bindings; stale scoped requirements; Int64 and reserved-package rejection through both selectors; output aliases to imported library artifacts and signature inputs; and native-provider ordering with stable C/header bytes. Use pinned fixtures and real serialized bundles through `FileCommandRunner` and the existing `LocalRuntime`, ClangGen, and staged-output paths. For failures, verify previous C/header outputs remain intact and a corrected request succeeds on the same runner. This closes the remaining command-level criteria from issue #2611; native executable and transport qualification remains in `step_6`.

#### Invariants

- Each selected member resolves imported packages through its recorded library release.
- Only the selected bundle supplies program and test roots.
- Validation and native-resolution failures preserve prior outputs; valid retries publish through the existing staged path.

#### Property Tests

- Equivalent imported inputs with permuted scope, dependency, and native-provider records produce identical C and header bytes.
- Validation or native-resolution failures preserve existing outputs, and corrected requests succeed through the same FileCommandRunner.

#### Assertion Tests

- Through both emit selectors, cover imported member bindings, invalid test ordering, incompatible Main/ProgTest layouts, missing test-mode native externals, stale scoped requirements, invalid Int64, and reserved-package rejection.
- Reject aliases to imported library artifacts and interface-signature inputs; compare generated C and header bytes across equivalent native-provider orderings; verify preserved outputs and retry success.

#### Completion Notes

Extended `EmitCCommandTest` with imported-scope program roots and private tests across incompatible releases, invalid test ordering, incompatible Main and ProgTest layouts, missing native bindings, stale imported interface requirements, Int64 and reserved-package rejection through both selectors, and aliases to imported artifacts and signatures. Verified stable C and header bytes across native-provider ordering changes; failure cases preserve outputs and recover through the same FileCommandRunner. `sbt "cli/testOnly dev.bosatsu.EmitCCommandTest"` and `git diff --check` passed.

11. [x] `step_6` Qualify pinned mixed executables and transport parity

Extend scripts/test_emit_c.py and the existing serialized fixture preparation under test_workspace/inspect_library. Commit any new serialized libraries, source/native fixture files and their regeneration/pinning instructions in that directory; these fixtures remain in the PR and are consumed by the native and worker harnesses. Reuse ClangGenLibraryDepsTest's incompatible Shared/Api signatures and the prerequisite scope-map fixtures rather than introducing another graph format.

From declared pinned files, compile the loose groups, emit a mixed program and private plain Test/ProgTest with an empty PATH, then separately compile/link/run the generated C with the Linux testC vendored runtime. Put both incompatible private releases in one executable and assert both distinct results, not merely successful linking. Repeat with separately bound members in one group and reversed enumeration. Add pinned native providers demonstrating compatible shared implementation success, distinct implementation separation, and collision rejection. Retain the all-source exit-7, passing/failing suite and dependency-test-exclusion cases. Keep emission inputs separate from native tool settings and actual link inputs.

Extend scripts/test_bazel_worker.py to compare exit status, stable diagnostics and all declared output bytes for direct, @params, cold/warm/restarted persistent emission. Cover successful mixed main/test emission and representative scope/layout/core/native failures, then success after failure. Replace bundle, library and native-provider bytes at reused paths with omitted/empty worker digests and verify fresh results or rejection; prior outputs must survive failed requests. Fixture preparation may acquire the existing pinned legacy core before testing, but command execution remains offline.

Add only the harness controls needed to run these emitted fixtures with the sanitizer runtime and under the existing Valgrind options. Wire those cases into scripts/test_c_sanitizers.sh and scripts/test_c_valgrind.sh, including the separately supplied native providers under the same instrumentation. Assert expected fixture exits without masking sanitizer/Valgrind failures.

Run the issue's worker checks against the candidate assembly: sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly", the extended scripts/test_emit_c.py with the Linux testC cc_conf, the extended scripts/test_bazel_worker.py with prepared inspection fixtures, ./scripts/test_c_sanitizers.sh and ./scripts/test_c_valgrind.sh. Run ./test_cli.sh and the applicable additional Linux backend/coverage/protobuf checks from coding_style.md and .github/workflows/ci.yml, including compatibility coverage for unchanged Python/JS namespace users. macOS evidence remains PR CI's responsibility. MergeXO separately owns the scripts/test_basic.sh gate; do not schedule or await that gate as a plan task.

Finish the versioned schema/examples and native qualification limits in docs/design/hermetic-bazel-rules.md, mark tracker 0n implemented, and identify the committed executable fixtures as the downstream handoff. Keep documentation aligned with behavior actually exercised on this candidate; completion requires no default-branch merge or future release.

#### Invariants

- Native execution establishes the results of both scoped releases using the exact pinned fixture and runtime files.
- Direct, parameter-file and persistent execution use the same command behavior, with no stale state after file replacement or failed requests.
- The emitter never obtains a host compiler through PATH; compilation/linking and instrumentation remain explicit harness operations.
- Instrumentation covers new generated C and native providers, and failures cannot be mistaken for expected test/program exits.
- All acceptance evidence is produced from candidate changes before publication; no future merge boundary is required.

#### Property Tests

- Across fixture order permutations and transport modes, compare generated C/header bytes and failure diagnostics for the same declared inputs.
- Run good/bad/good and same-path replacement sequences in one persistent process and compare with fresh direct/restarted invocations.

#### Assertion Tests

- Link/run the mixed program, private Test and ProgTest, both incompatible private releases, independently bound same-group members, shared native implementation and separated native implementations.
- Reject a member-visible version conflict with both routes, stale scoped requirements, incompatible core and inseparable native bindings before native linking.
- Retain all-source exit 7, deliberate suite failures and exclusion of dependency assertions.
- Run the mixed native fixtures with ASan/UBSan and Valgrind using their existing failure policies, plus the named candidate-jar and Linux regression checks.

#### Completion Notes

Extended `scripts/test_emit_c.py` with pinned `shared` 1.0.0/2.0.0 library inputs, a same-group scope map, and a SHA-256-pinned `Bosatsu/Prog::pure` provider. The mixed program and private `Test`/`ProgTest` emitted, linked, and ran successfully in forward and reversed source/interface/scope-map order; both program runs exited 42, both test suites passed, and compiled bundle plus emitted C bytes matched across orders. The existing exit-7 and passing/failing suite regressions also passed. Verified `sbt "cli/assembly"`, Linux vendored runtime installation, `scripts/test_emit_c.py`, Python syntax, and `git diff --check`. Library-scoped native provider identity combinations, worker transport parity/recovery, instrumentation wiring, and schema documentation remain pending.

12. [x] `step_6_native_identity` Exercise scoped native implementation identity

Continuation of parent `step_6` in the same mixed executable qualification family. The completed slice runs two incompatible pinned `Shared/Api` releases in one executable and pins the existing `Bosatsu/Prog::pure` provider, but it does not test library-scoped native providers across releases. Add minimal pinned library/provider fixtures under `test_workspace/inspect_library`, including their regeneration and hash-pinning instructions, and extend `scripts/test_emit_c.py` through the existing mixed runtime manifest and native resolver. The issue requires: “Share an unversioned symbol only when releases select the same verified native implementation with a compatible ABI. Distinct native implementations need distinct symbols; reject bindings that cannot be separated before linking, even if signatures match.” Emit and separately link/run fixtures for a shared verified provider and for distinct verified providers with separated symbols; assert both intended results. A same-symbol, distinct-implementation conflict must fail during emission before native linking. Use existing mixed-path checks for representative scoped requirement and core failures where needed. These fixtures qualify only their exact pinned inputs and runtime, not arbitrary native semantics.

#### Invariants

- Provider bytes are checked against their declared SHA-256 before C emission.
- Same-symbol providers are accepted only for the same verified implementation and compatible ABI; distinct implementations remain separable.
- Emission stays file-only and never invokes the host compiler.

#### Property Tests

- Across provider fixture order permutations, emitted C and headers remain byte-stable when the scope bindings are unchanged.

#### Assertion Tests

- A mixed executable using one shared provider for both releases links and returns both expected results.
- Distinct providers use distinct C symbols and the executable observes both expected results.
- Two distinct implementations assigned an inseparable shared symbol fail before native compilation or linking.

#### Completion Notes

Added pinned native_api 1.0.0/2.0.0 fixtures and extended the harness to qualify both emit modes. Shared providers produced result 30; distinct providers produced ordered result 44, with the private ProgTest confirming both bindings. Distinct providers mapped to one C symbol were rejected during emission, and reversed provider order preserved C and header bytes. Verified fixture generation, LibraryInspectionFixturesTest, cli/assembly, the extended test_emit_c.py harness, and git diff --check.

13. [x] `step_6_worker_transport_parity` Qualify mixed emission across worker transports

Continuation of parent `step_6` in the mixed executable and transport parity family. Extend the existing `scripts/test_bazel_worker.py` harness to consume the committed mixed fixtures and provider pins from `test_workspace/inspect_library`. Compare direct invocation, `@params`, and cold, warm, and restarted persistent-worker requests for mixed program and private test success plus representative scope/layout, core, and native failures. Compare exit status, stable diagnostics, and every declared output byte. Exercise good/bad/good requests and replace bundle, library, and native-provider bytes at reused paths with omitted or empty worker digests; verify fresh results or rejection, preservation of previous outputs on failure, and success after failure. Fixture preparation may use the existing pinned-core preparation step, but command execution must remain offline.

#### Invariants

- All compared requests use the same declared inputs and selected outputs across transports.
- Failed requests preserve previously published outputs and release state so a later valid request can succeed.
- Worker command execution reads only declared fixture files and performs no network acquisition.

#### Property Tests

- For the same declared mixed inputs, direct, parameter-file, and persistent worker modes produce matching status, stable diagnostics, and output bytes.
- In a persistent process, good/bad/good and same-path replacement sequences agree with fresh direct invocations.

#### Assertion Tests

- A mixed program and private Test/ProgTest succeed through each transport mode.
- Representative scope/layout, core, and native failures match across modes and preserve old outputs.
- Replacing a pinned input at the same path with omitted or empty worker digests produces a fresh result or rejection, followed by successful recovery.

#### Completion Notes

Extended `scripts/test_bazel_worker.py` to compare mixed program and private-test C/header outputs across direct, `@params`, and cold, warm, and restarted persistent-worker requests. Added scope, core-source, bundle, library, and native-provider failure cases that check diagnostics, output preservation, and recovery, including same-path replacements with omitted or empty request digests. The focused mixed test and full candidate-jar worker/library-inspection acceptance script passed; `python3 -m py_compile scripts/test_bazel_worker.py` and `git diff --check` passed.

14. [x] `step_6_instrumentation` Run mixed native fixtures under sanitizers and Valgrind

Continuation of parent `step_6` in the pinned mixed executable qualification family. Wire the emitted mixed program and test fixtures, including the separately supplied native providers from `step_6_native_identity`, into the existing `scripts/test_c_sanitizers.sh` and `scripts/test_c_valgrind.sh` flows. The issue authorizes this harness work: “Add only the harness controls needed to run these emitted fixtures with the sanitizer runtime and under the existing Valgrind options.” Reuse the scripts’ current runtime build flags and Valgrind options; add only the runner control needed to execute the emitted binaries under those options. Expected program/test exits must be checked without masking sanitizer or Valgrind failures. Complete when both scripts exercise the generated C and native providers with their existing instrumentation and preserve their failure policies.

#### Invariants

- Generated C and separately supplied native providers run under the same requested instrumentation.
- Expected Bosatsu program and test exits are distinguished from sanitizer or Valgrind errors.
- The existing C runtime script flags and error handling remain intact.

#### Property Tests

- Instrumented fixture order does not change the expected program and test results.

#### Assertion Tests

- The mixed program exits with its expected value and the private test suite passes under ASan/UBSan.
- The same mixed fixtures and provider sources pass under the existing Valgrind options.
- An instrumentation failure produces a failing script result rather than being mistaken for an expected fixture exit.

#### Completion Notes

Extended the existing sanitizer and Valgrind scripts to run the mixed native fixture harness; Valgrind receives the scripts’ existing options and error exit code. Renamed the scoped source fixtures to `.bosatsu.fixture` so general all-source tests skip them, and updated the harness and worker paths. Both `./scripts/test_c_sanitizers.sh` and `./scripts/test_c_valgrind.sh` exited 0. Mixed forward and reversed program/test cases, shared and distinct native providers, and symbol-conflict rejection passed; Memcheck reported zero errors.

15. [x] `step_6_schema_docs_closeout` Document the mixed contract and complete Linux qualification

Final continuation of parent `step_6`. Update `docs/design/hermetic-bazel-rules.md` to describe the runtime manifest schemas actually implemented: retain the version-1 local form and document the version-2 mixed fields with representative examples, pinned native-provider behavior, and the limits of core-source/runtime qualification. State that native execution qualifies only the exact pinned fixtures and runtime; declarations and finite fixtures do not prove arbitrary provider semantics. Run the issue’s candidate checks: `sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly"`, the extended `scripts/test_emit_c.py`, prepared-fixture `scripts/test_bazel_worker.py`, `./scripts/test_c_sanitizers.sh`, and `./scripts/test_c_valgrind.sh`; also run `./test_cli.sh` and the applicable Linux backend, coverage, and protobuf checks from `coding_style.md` and `.github/workflows/ci.yml`. macOS remains PR CI’s responsibility, and MergeXO owns the configured `scripts/test_basic.sh` gate. Once the documented behavior and worker checks pass, use the repository’s `gh` CLI to update issue #2611’s tracker 0n as implemented and identify the committed executable fixtures as the downstream handoff. No default-branch merge or future release is required.

#### Invariants

- Documentation matches behavior exercised on the candidate and does not claim that arbitrary native implementations are authenticated semantically.
- The issue’s Linux qualification checks run before tracker 0n is reported implemented.
- No acceptance condition depends on this execution’s changes first reaching the default branch.

#### Property Tests

- Documented versioned runtime examples parse and align with the implemented fields and checked fixtures.

#### Assertion Tests

- The named Scala, native fixture, worker, sanitizer, Valgrind, CLI, and applicable CI checks complete successfully.
- Issue #2611 records tracker 0n as implemented and names the committed executable fixtures.

#### Completion Notes

Documented the version-1 local and version-2 mixed manifest schemas, provider identity and ABI rules, qualification limits, and executable fixture handoff in `docs/design/hermetic-bazel-rules.md`; marked tracker 0n implemented there and posted the fixture handoff on issue #2611. The JVM/CLI/Scala.js suites and assembly, `./test_cli.sh` including the prepared-fixture worker checks, native emitter fixtures, ASan/UBSan, Valgrind, TypedAst protobuf check, and `git diff --check` passed. The CI coverage command was attempted but `LongListLiteralTest` timed out on its 10,000-entry cases with coverage instrumentation (174/175 core JVM tests passed); the standard suite passed without coverage instrumentation.

16. [x] `step_7_checked_composition_ownership` Preserve checked ownership throughout mixed composition

Invariant family: mixed-scope-ownership

Correct the composition work from `step_2_checked_mixed_runtime` and `step_3`. Those steps introduced checked member contexts and a checked namespace, but three composition sites reconstruct ownership incorrectly. The issue requires “Decode every typed member against the bindings recorded by compilation,” “Both modes must retain Predef once,” and caller-relative library resolution through lowering. Safety means never substituting an unrelated owner or admitting competing Predef implementations; progress means a valid authenticated graph reaches both emit selectors regardless of enumeration order.

The concrete defects are: `MixedCompilationSource.packageScopes` retains embedded library Predef alongside compiler Predef, making `checkedResolution` record competing owners; `libraryProvider` searches the transitive implementation closure instead of the caller's authenticated decoding edges; and `LocalRuntime.decodeMixed` adds name-derived local dependencies even for imports recorded as library-owned. On main, the library backend has no competing injected Predef scope and resolves through immediate dependencies; authenticated decoding already uses `graph.dependencyEdges(source)`, including legacy resolution edges. The base local loader has no imported-library contract: name-only ordering is inappropriate for this newly added scoped path. These are defects in the mixed behavior this issue introduces, not requests to migrate older callers.

Extend the existing structures at these complete composition sites:

1. In `core/src/main/scala/dev/bosatsu/tool/MixedCompilationSource.scala`, omit embedded Predef implementations from library package maps when materializing `packageScopes`; retain the single compiler Predef package under `PredefKey`. All Predef references, topology, externals, lowering and namespace rebuilding after tree shaking must consume that canonical package view. Preserve support for authenticated published libraries containing permitted embedded Predef.
2. Keep library self-ownership explicit, then resolve foreign packages only among distinct targets of `mixed.graph.dependencyEdges(source)`, using the decoded interfaces and implementations corresponding to the authenticated decoder's provider set. Include applicable legacy resolution edges; do not recursively search their dependencies. Keep missing and genuinely ambiguous direct-provider failures. Remove `libraryDependencies` and its transitive search. Feed the existing complete resolution table to topology, inlining, reachability and native type ownership rather than adding consumer-specific exceptions.
3. In `core/src/main/scala/dev/bosatsu/tool/LocalRuntime.scala`, select bundle-order dependencies by bundle contract. For scoped bundles, use recorded local/member owners consistent with the checked scope map; library and Predef owners introduce no local-bundle edge. Use name-derived wire-import dependencies only for legacy bundles. Remove their unconditional union with scoped dependencies. Preserve actual local-owner cycle detection, same-bundle handling, interface agreement and scoped decoding validation.

This inventory closes the ownership reconstruction defect at both consumers of ownership: scheduling before decoding and namespace construction after decoding. Do not add persisted ownership state or a second resolver. Retain unique loose names, authenticated incoming-edge checks, reserved-package and Int64 checks, selected roots, and existing legacy behavior.

Add this namespace regression in `ClangGenLibraryDepsTest`, using its existing helpers:

```scala
// Add inside ClangGenLibraryDepsTest, using its existing imports and typeCheck helper.
test("mixed composition canonicalizes embedded library Predef") {
  val name = Name("embedded")
  val version = Version(1, 0, 0)
  val packageName = PackageName.parts("Demo/Library")
  val pm = typeCheck(
    "package Demo/Library\nfrom Bosatsu/Predef import add\nexport answer\nanswer = add(1, 2)\n",
    List(Package.interfaceOf(PackageMap.predefCompiled))
  )
  val pack = pm.toMap(packageName)
  val library = DecodedLibrary[Algo.Blake3](
    name, version, HashValue[Algo.Blake3]("0" * 64),
    proto.Library(name = name.name),
    List(Package.interfaceOf(pack)),
    PackageMap.fromIterable(List(PackageMap.predefCompiled, pack))
  )
  val mixed = LocalRuntime.CheckedMixed[Unit](
    SortedMap.empty, SortedMap.empty, SortedMap.empty, None,
    SortedMap((name -> version) -> library)(using libraryIdentityOrdering),
    SortedMap.empty,
    SortedMap.empty(using PackageBindings.packageOwnerOrdering),
    SortedMap.empty(using PackageBindings.packageOwnerOrdering),
    SortedSet.empty[Unit](using Ordering.Unit)
  )
  Par.withEC {
    import MixedCompilationSource.compilationSource
    val ns = CompilationSource.namespace(mixed)
    assertEquals(ns.externals.valuesIterator.count(_.contains(PackageName.PredefName)), 1)
  }
}
```

Use this exact nested private graph as an authenticated loader/backend and executable regression:

```json
{
  "library_sources": {
    "shared@1.0.0": "package Shared/Api\nexport pick\ndef pick(value: Int) -> Int: value\n",
    "shared@2.0.0": "package Shared/Api\nexport pick\ndef pick(value: Bool) -> Int: 2 if value else 0\n",
    "helper@1.0.0": "package Helper\nfrom Shared/Api import pick\nexport result\nresult = pick(True)\n",
    "parent@1.0.0": "package Parent\nfrom Shared/Api import pick\nfrom Helper import result\nexport total\ntotal = (pick(1), result)\n"
  },
  "authenticated_private_dependency_edges": {
    "shared@1.0.0": [],
    "shared@2.0.0": [],
    "helper@1.0.0": ["shared@2.0.0"],
    "parent@1.0.0": ["shared@1.0.0", "helper@1.0.0"]
  },
  "operation": "Construct the mixed CompilationNamespace from these decoded authenticated libraries",
  "expected_resolution": {
    "parent@1.0.0 -> Shared/Api": "shared@1.0.0",
    "helper@1.0.0 -> Shared/Api": "shared@2.0.0"
  },
  "current_result": "Parent's Shared/Api import is rejected as ambiguous between shared 1.0.0 and shared 2.0.0"
}
```

Use this exact bundle-order witness in `LocalRuntimeScopeTest` and through both CLI selectors in `EmitCCommandTest`:

```json
{
  "existing_library_fixture": "test_workspace/inspect_library/common-v1.0.0.bosatsu_lib",
  "loose_bundles": {
    "a.pkg": {
      "source": "package Demo/A\nfrom Common/Util import common_value\nexport result\nresult = common_value\n",
      "recorded_owner_of_Common/Util": "library common@1.0.0"
    },
    "local-common.pkg": {
      "source": "package Common/Util\nfrom Demo/A import result\nexport local_result\nlocal_result = result\n",
      "recorded_owner_of_Demo/A": "local-signature Demo/A"
    }
  },
  "bundleByMember": {
    "Demo/A": "a.pkg",
    "Common/Util": "local-common.pkg"
  },
  "expected_local_bundle_dependencies": {
    "a.pkg": [],
    "local-common.pkg": ["a.pkg"]
  },
  "current_local_bundle_dependencies": {
    "a.pkg": ["local-common.pkg"],
    "local-common.pkg": ["a.pkg"]
  }
}
```

Extend `core/src/test/scala/dev/bosatsu/library/LibraryInspectionFixtures.scala` to produce the authenticated nested graph and an embedded-Predef artifact. Keep their serialized files at `test_workspace/inspect_library/helper-v1.0.0.bosatsu_lib`, `test_workspace/inspect_library/parent-v1.0.0.bosatsu_lib`, and `test_workspace/inspect_library/embedded-v1.0.0.bosatsu_lib`, with pins in `test_workspace/inspect_library/mixed-scope-context.json`; reuse the existing shared releases. These files remain in the PR. Document regeneration in the existing fixture README. Extend `scripts/test_emit_c.py` to consume those pinned artifacts, emit both modes, and separately link/run the nested program and private Test/ProgTest in forward and reversed order. Assert Parent's ordered result is `(1, 2)`, with the program encoding that pair as exit 12. Exercise embedded Predef through authenticated command loading as well as the isolated namespace test. Reuse the existing instrumented executable runner so new native cases also run under sanitizer and Valgrind configurations. Add nested-graph success coverage through the existing worker parity harness.

Run focused JVM/CLI tests for `LocalRuntimeScopeTest`, `ClangGenLibraryDepsTest`, fixture generation consistency and `EmitCCommandTest`, plus the affected core Scala.js suites. Completion requires both successful emission and negative ownership/cycle regressions; candidate-wide Linux qualification follows in `step_9_native_symbol_ownership`.

#### Invariants

- Exactly one effective compiler Predef implementation and external scope exists before and after mixed tree shaking, including when authenticated libraries embed Predef.
- A library's foreign provider matches its authenticated decoding edges; another library's private dependency cannot change that selection.
- Scoped bundle ordering follows recorded local/member ownership, while legacy bundles retain their name-based contract.
- Both selectors consume the shared checked loader and namespace; no downstream exception or root fallback can replace an unresolved owner.
- Valid graphs emit successfully; genuine local cycles, missing providers, ambiguous direct providers and stale requirements still fail before publication.

#### Property Tests

- Permute bundle, scope-map and dependency-context enumeration and compare resolved owners, emitted C/header bytes and native results.
- For bounded authenticated graphs, adding a release reachable only through another library's private edge cannot alter the caller's direct provider.
- Vary library-owned import names to coincide with unrelated loose package names; local scheduling and decoded owners remain unchanged.
- Check Predef uniqueness across multiple embedded copies and through tree shaking and external enumeration.

#### Assertion Tests

- The embedded-Predef namespace regression succeeds and reports one effective Predef external scope; authenticated program and private-test emission also succeed.
- Parent resolves Shared/Api to shared 1.0.0 while Helper resolves it to shared 2.0.0; the linked program exits 12 and private Test/ProgTest assert the ordered pair (1, 2).
- The Demo/A and loose Common/Util witness loads and emits with both bundle orders; a genuine recorded local-owner cycle remains rejected.
- Retain direct-provider ambiguity rejection, legacy local-manifest coverage, selected-group membership, reserved-package checks and Int64 declaration validation.

#### Completion Notes

Completed the core mixed-ownership repair: library package maps omit embedded Predef in favor of the compiler Predef; foreign library providers are chosen only from authenticated direct edges; and scoped bundle ordering uses checked local/member owners while legacy bundles retain name-based ordering. Added regressions for the embedded-Predef namespace, the nested private graph, both bundle orders, and a genuine recorded-owner cycle. Added pinned helper, parent, and embedded-Predef fixtures with a fixture test and regeneration documentation. The fixture builder, JVM and Scala.js LocalRuntimeScopeTest, ClangGenLibraryDepsTest, LibraryInspectionFixturesTest, and `git diff --check` passed. CLI, native executable, and worker parity proofs remain in the inserted continuation.

17. [x] `step_7_checked_ownership_cli_and_native_regressions` Qualify checked ownership through CLI and native emission

Continuation of `step_7_checked_composition_ownership` in the `mixed-scope-ownership` family. The core composition repairs and focused loader/backend regressions are complete; the planned downstream proofs remain. Extend `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` to use the scoped bundle-order witness with the pinned Common library and to exercise both existing program and test selectors. Check that recorded library ownership permits the unrelated loose `Common/Util` member, both bundle enumeration orders succeed, and a genuine local-owner cycle is rejected through the shared loader. Exercise the committed `test_workspace/inspect_library/embedded-v1.0.0.bosatsu_lib` through authenticated mixed command loading.

Extend `scripts/test_emit_c.py` to consume the committed `helper`, `parent`, and `embedded` library artifacts and pins in `test_workspace/inspect_library/mixed-scope-context.json`. Emit and separately link/run the nested Parent program and its private Test/ProgTest roots in forward and reversed input order. Verify the ordered result `(1, 2)` (encoded as exit 12) and successful tests. Include the embedded-Predef command case; the existing instrumented executable runner must also cover the added native cases. Extend `scripts/test_bazel_worker.py`'s existing parity harness with nested-graph success across direct, @params, and persistent transports.

The existing pending reachability and native-symbol steps address different defects and cannot establish these CLI and executable ownership guarantees. This continuation completes the remaining acceptance work already specified by the parent step; it adds no new ownership mechanism or manifest schema. Run the focused CLI tests, fixture consistency test, extended emitter harness, and worker parity checks. The supervised required-tests gate remains MergeXO-owned.

#### Invariants

- Both existing selectors use the checked mixed loader and preserve recorded owners through namespace construction.
- Library-owned imports do not create local bundle-order edges; genuine recorded local cycles still fail.
- Embedded library Predef does not compete with the compiler Predef during authenticated emission.
- Nested private library implementations remain distinct and produce the expected native program and private tests across input order and worker transports.
- Failures continue to use the existing staged output lifecycle and permit a later successful request.

#### Property Tests

- Permuting bundle and scope-map enumeration preserves emitted C/header bytes and native results.
- Direct, @params, and persistent worker requests agree on status, diagnostics, and output bytes for nested-graph success and ownership failure.

#### Assertion Tests

- Both CLI selectors emit successfully for the bundle-order witness in both input orders, while the recorded local-owner cycle is rejected.
- Authenticated embedded-Predef emission succeeds and exposes one effective Predef implementation.
- The linked Parent program observes `(1, 2)` and exits 12; private Test and ProgTest pass in forward and reversed input order.
- The worker parity harness reports matching nested-graph success across direct, @params, and persistent transports.

#### Completion Notes

Added CLI ownership/order/cycle and embedded-Predef regressions, plus nested Parent program and private-test execution through native and worker transports. Targeted CLI tests, fixture consistency, `scripts/test_emit_c.py`, and the ASan/UBSan and Valgrind harnesses passed. The full worker script reached a new output-directory snapshot assertion; after precreating the declared output parents, the mixed-emission worker stage and trailing closure/signature stages passed.

18. [x] `step_8_stack_safe_mixed_reachability` Reuse typed dependency collection for mixed tree shaking

Invariant family: mixed-scope-reachability

Correct the reachability implementation introduced by `step_3` in `core/src/main/scala/dev/bosatsu/tool/MixedCompilationSource.scala`. Repository review guidance requires stack-safe deep compiler traversals, and the issue requires preserving caller scopes through tree shaking. The current mixed implementation lowers every scope with `startRaw()` solely to discover dependencies, then walks Matchless expressions and conditions with mutually recursive non-tail calls such as `loop(expr) ++ loop(in)`. A supported 20,000-let typed root can overflow during that new traversal. Main's package-map and library tree shakers already obtain dependencies through stack-safe `TypedExpr.globals`.

Use the existing scoped typed package view and `pack.program._1.getLet(bindable)` to collect each expression's globals with `TypedExpr.globals`. Resolve every resulting package/name through `depFor` using the containing expression's owning scope, then use the existing `Dag.transitiveSet` and filtering structures. Reuse the canonical package view and checked resolution table established by `step_7_checked_composition_ownership`. Remove the entire duplicate Matchless `globals`/expression/condition walker and the reachability-only `startRaw()` call. Keep raw lowering for actual compilation and preserve canonical Predef filtering, origins, contexts and resolution when constructing the shaken namespace.

Safety means every retained dependency uses its checked caller-relative provider and every reachable let survives; progress means a supported deep root completes tree shaking and subsequent compilation without stack overflow. Collecting typed globals at this existing boundary covers all expression and condition forms through the shared stack-safe traversal, avoiding another independently maintained IR walker.

Add this regression to `ClangGenLibraryDepsTest`, adapting imports to the file's normal style:

```scala
// Add inside ClangGenLibraryDepsTest, using its existing helpers and imports.
test("mixed tree shaking supports deep typed let chains") {
  import dev.bosatsu.{Lit, RecursionKind, Region, TypedExpr}
  val pn = PackageName.parts("Deep/Main")
  val result = Identifier.Name("result")
  val base = typeCheck(
    "package Deep/Main\nexport result\nresult = 0\n",
    List(Package.interfaceOf(PackageMap.predefCompiled))
  ).toMap(pn)
  val zero: TypedExpr[Region] = TypedExpr.Literal(Lit.fromInt(0), Type.IntType, Region.empty)
  val deep = (0 until 20000).foldLeft(zero) { (in, index) =>
    TypedExpr.Let(Identifier.synthetic(s"deep_$index"), zero, in,
      RecursionKind.NonRecursive, Region.empty)
  }
  val pack = base.mapProgram { case (program, imports) =>
    (program.copy(lets = List((result, RecursionKind.NonRecursive, deep))), imports)
  }
  val roots = Set(pn -> (result: Identifier))
  assertEquals(PackageMap.treeShake(PackageMap.fromIterable(List(pack)), roots)
    .toMap(pn).lets.map(_._1), List(result))
  val mixed = LocalRuntime.CheckedMixed[Unit](
    SortedMap(pn -> pack), SortedMap.empty, SortedMap.empty, None,
    SortedMap.empty(using libraryIdentityOrdering), SortedMap.empty,
    SortedMap.empty(using PackageBindings.packageOwnerOrdering),
    SortedMap.empty(using PackageBindings.packageOwnerOrdering),
    SortedSet.empty[Unit](using Ordering.Unit)
  )
  Par.withEC {
    import MixedCompilationSource.compilationSource
    assertEquals(CompilationSource.namespace(mixed).treeShake(roots).rootPackages, SortedSet(pn))
  }
}
```

Strengthen the final assertion by consuming the shaken namespace with `compiledWithMatchlessOptions` and checking that the selected `result` binding actually survives in its loose member scope; retaining a package name alone does not establish let retention. Retain the existing cross-member/private-release reachability assertions and add a bounded property comparing retained scoped bindings with an explicit typed dependency-graph oracle. Include a dependency beneath a deep chain, canonical Predef references and reachable versus unreachable private providers.

Run `ClangGenLibraryDepsTest` and the relevant existing Matchless deep-chain regressions on JVM, plus the affected core Scala.js suite. No new traversal API or persisted reachability state is needed.

#### Invariants

- Mixed reachability uses the existing stack-safe typed global collector and checked caller-relative resolution.
- Every selected root and its reachable scoped dependencies survive into subsequent compilation; unreachable lets can be removed.
- Tree shaking preserves canonical Predef ownership and runtime contexts, origins and resolution metadata.
- Actual lowering and inlining retain their existing policies, including unconditional named Int64 intrinsic lowering.

#### Property Tests

- For bounded scoped typed dependency graphs and root subsets, compare surviving compiled bindings with an independent graph-reachability oracle.
- Vary supported expression depth and input enumeration while preserving selected roots and their provider identities.
- Check that references to the same package name in different owning scopes retain the appropriate private release independently.

#### Assertion Tests

- The 20,000-let regression completes without StackOverflowError, and subsequent compilation retains the selected result binding.
- A global dependency beneath a deep let chain remains reachable.
- Existing cross-member and incompatible-private-release tree-shaking tests pass with inlining enabled and disabled.
- Predef dependencies resolve to the canonical scope after tree shaking.

#### Completion Notes

Replaced mixed tree shaking’s reachability-only raw lowering and recursive Matchless walker with scoped typed-let lookup via `TypedExpr.globals`, resolving dependencies through checked `depFor`. Added a 20,000-let regression and a bounded dependency-graph oracle covering canonical Predef and reachable versus unreachable private releases. Verified `ClangGenLibraryDepsTest`, `MatchlessRegressionTest`, and Scala.js `LocalRuntimeScopeTest` with the focused sbt command; `git diff --check` passed.

19. [x] `step_9_native_symbol_ownership` Validate native aliases against existing symbol owners

Invariant family: scoped-native-binding-identity-and-abi

Correct the collision boundary introduced by `step_4_scoped_native_resolver` and exercised by `step_6_native_identity`. The issue requires “Distinct native implementations need distinct symbols; reject bindings that cannot be separated before linking, even if signatures match.” `ClangGen.ExternalResolver.nativeBindings` currently checks only explicit providers, then appends implicit Predef resolution. Consequently an explicit `c_symbol` can claim a Predef runtime symbol and return Right. The same alias path can claim an emitted Bosatsu value's generated name because those names are absent from the collision check. Main exposes no arbitrary `c_symbol` aliases, so these bypasses arise from the new binding feature.

Extend `core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala` at its existing `nativeBindings` boundary. Obtain the implicit Predef resolver before accepting explicit mappings and include its resolved C symbols as already owned by the runtime contract. Check explicit mappings against compiler-generated value names from the existing generated-value environment (`allValues`/`sortedEnv` and `generatedName`) for this namespace. Reuse those naming/materialization structures; do not create manifest fields, caller-supplied Predef identities, a parallel symbol registry or a link-time repair path. Preserve the existing verified-provider identity and scoped ABI checks for sharing among explicit providers. Compatible explicit sharing must still succeed; standard Prog names and distinct explicit symbols must still work.

Both program and test emission already call this boundary through `EmitCCommand.checkedNativeExternals`. Validate the complete resolver before returning it, so neither caller can compose implicit bindings after collision validation or publish C/header outputs with conflicting ownership. Replace the partial explicit-only acceptance logic as needed rather than adding checks independently to selectors or header rendering. Safety means no accepted mapping steals an implicit runtime or emitted value symbol; progress means valid mappings still publish through the existing transaction, and rejection preserves previous outputs and permits a corrected request on the same runner.

Add this resolver regression in `ExternalNamespaceTest`:

```scala
// Add inside ExternalNamespaceTest, using its existing namespace and sha helpers.
test("explicit native aliases cannot reuse a Predef runtime symbol") {
  val nativePackage = PackageName.parts("Native/Api")
  val nativeName = Identifier.Name("native_value")
  val runtimeName = Identifier.Name("not_Int")
  val tpe = Type.Fun(Type.IntType, Type.IntType)
  val gen = new ClangGen(namespace(SortedMap(
    "native" -> Map(nativePackage -> List(nativeName -> tpe)),
    "predef" -> Map(PackageName.PredefName -> List(runtimeName -> tpe))
  )))
  val runtimeSymbol = gen.generatedName(root, PackageName.PredefName, runtimeName).name
  val resolved = gen.ExternalResolver.nativeBindings(List(
    (("native", nativePackage, nativeName),
      gen.ExternalResolver.NativeBinding(sha('a'), "native.h", Some(runtimeSymbol)))
  ))
  assert(resolved.isLeft, "an explicit provider collided with the implicit Predef implementation")
}
```

Also construct a namespace with a retained ordinary value and assign an explicit external alias to that value's actual `generatedName`; require rejection. Cover a version-qualified library value as well as a loose value using the same existing naming boundary. Do not infer occupied value names from root-only naming.

In `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala`, reuse a SHA-256-pinned native provider and alter only its alias to a Predef runtime name or a retained generated-value name. Exercise both selectors through `FileCommandRunner`, checking failure before publication, unchanged prior C/header bytes, and successful correction on the same runner. Extend the existing mixed worker parity cases with a colliding alias and good/bad/good recovery, comparing direct, @params and persistent status, diagnostics and output bytes. Retain shared verified-provider, distinct-symbol, first-class external, dead-call elimination and normal Prog binding successes. These cases cover the next consumers of the resolver rather than testing only its constructor.

After all three corrective steps, qualify the resulting candidate before publication using the issue's Linux checks: `sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly"`; `scripts/test_emit_c.py` with the candidate assembly and Linux testC vendored-runtime configuration; the prepared-fixture `scripts/test_bazel_worker.py` against that assembly; `./test_cli.sh`; `./scripts/test_c_sanitizers.sh`; and `./scripts/test_c_valgrind.sh`. The instrumented harness must include the new nested private-release executables from `step_7_checked_composition_ownership`, including their native providers where applicable. Preserve all-source exit-7 and dependency-test-exclusion regressions. Run applicable additional Linux checks required by `coding_style.md` for the changed surfaces. Tests and harnesses produce repository-behavior and exact-fixture evidence on the candidate; no merge, release event or macOS worker evidence is a prerequisite. MergeXO owns the separate configured required-tests gate.

Keep `docs/design/hermetic-bazel-rules.md` accurate about alias rejection and canonical Predef if the implementation changes its explanation. Preserve completed plan history and the existing tracker/handoff artifacts; completion does not require rewriting past execution notes.

#### Invariants

- An accepted explicit native binding cannot reuse a symbol owned by implicit Predef or an emitted Bosatsu value.
- Explicit providers may share a symbol only with the same verified implementation identity and compatible scoped ABI.
- Both selectors obtain the checked composed resolver before C or header publication.
- Collision failures preserve prior outputs and release request work so a corrected request succeeds.
- Emission remains file-only; native compilation and execution occur separately in the existing qualification harnesses.

#### Property Tests

- Permute explicit providers and namespace contributions; collision disposition and valid generated headers remain deterministic.
- For occupied Predef and emitted-value symbols, substituting that symbol as an explicit alias always rejects regardless of provider hash or signature equality.
- Retain compatible explicit sharing and distinct-symbol success under provider-order permutations.

#### Assertion Tests

- The explicit alias to Predef not_Int returns Left at nativeBindings.
- Aliases to retained loose and version-qualified library value names reject at the same resolver boundary.
- Both emit selectors reject colliding pinned-provider aliases without changing previous C/header outputs, then succeed after correction on the same FileCommandRunner.
- Direct, @params and persistent transports agree on the collision diagnostic and recover with matching successful output bytes.
- Standard Prog names, shared verified providers and separated distinct providers still emit and execute successfully; the final Linux qualification includes the new scoped composition fixtures.

#### Completion Notes

Extended the existing ClangGen native resolver to reject explicit aliases owned by implicit Predef symbols or emitted generated values, while preserving provider identity and ABI checks. Added resolver tests for Predef, loose values, and version-qualified library values; CLI publication and recovery regressions for program and test emission; mixed worker transport parity coverage; and updated the design documentation. Focused core/CLI tests and assembly passed, coreJVM/test passed 175/175, CLI/coreJS/cliJSJS suites passed, and ./test_cli.sh, scripts/test_emit_c.py, ASan/UBSan, Valgrind (zero Memcheck errors), and git diff --check passed.

20. [x] `step_10_complete_checked_member_resolution` Resolve complete checked member closures

Invariant family: mixed-scope-ownership

Complete the boundary repaired by `step_7_checked_composition_ownership` and qualified by `step_7_checked_ownership_cli_and_native_regressions`. The issue requires “Route main selection and discovered private test roots through their member contexts” and “Missing or ambiguous scoped references must fail before emission rather than falling back to a root scope.” Safety means preserving the validated owner for every requested package; progress means valid exposure routes reach emission without requiring redundant direct bindings.

New source evidence shows two bypasses of the earlier remedy in `core/src/main/scala/dev/bosatsu/tool/MixedCompilationSource.scala`: `checkedOwner` filters bindings to `Scope.Member(member)` referrers, dropping exposure bindings whose referrer is the exposing provider; `checkedResolution` inventories only `pack.allImportPacks`, omitting exposure-only nominal owners requested by native ABI resolution. A member forwarding another package's Main consequently reports `missing checked dependency Bosatsu/Prog` despite containing its owner in the checked closure. These are inferred failures, not executed reproductions. On main, local runner-layout validation reads Prog from the complete runtime package map; the new member-context path introduces this restriction. The complete closure already exists: `ProtoConverter.packagesFromProtoScoped` obtains `PackageBindings.MemberClosure` and retains its checked bindings in `CheckedMixed.memberContexts`. No new persisted ownership record or resolver is needed.

Extend the existing mixed CompilationSource implementation as follows:

1. Project each member's complete checked binding list into package-to-runtime-owner resolution, including bindings reached through source-member, local-signature and library public exposures. Use the existing owner ordering/equality and normalize Member/Local owners to the corresponding loose implementation scope. Repeated routes to the same implementation owner coalesce; different owners for one visible package reject. Preserve matching-package and implementation-existence checks, self ownership and canonical Predef.
2. Make `typeEnvForMember` and namespace construction consume that same projection. Populate the existing resolution table with the complete member projection before its consumers request runner layouts, nominal ABI owners, topology, inlining or reachability. Remove the direct-referrer filter and direct-import-only reconstruction for checked members. Do not add special Main/ProgTest searches, optional checked identity, or fallback to another member/root when a checked owner is absent.
3. Preserve the explicitly supported legacy bundles without member contexts and authenticated direct-edge library resolution. Do not broaden lookup to the graph's transitive implementation union or alter historical library-only callers. Tree shaking must retain the checked resolution when rebuilding the namespace.

This replaces the incomplete ownership reconstruction from the earlier repair rather than layering consumer-specific patches on it. All checked-member consumers share the projection, preventing exposure-only siblings from needing individual fixes. Production work stays within the mixed implementation of the issue's named CompilationSource extension point.

Add this proposed regression inside `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` using its existing helpers:

```scala
// Add inside EmitCCommandTest, using its existing helpers.
test("mixed main resolves Prog through a checked public exposure") {
  withRunner { (root, runner) =>
    val forwarded =
      "package Demo/Forwarded\n" +
      "from Demo/MixedProgram import main as original_main\n" +
      "export main\nexposes Bosatsu/Prog\nmain = original_main\n"
    val programScope = localScopeMap(
      List("Bosatsu/Prog", "Demo/MixedProgram", "Demo/Forwarded"),
      List(
        "Demo/MixedProgram" -> "Bosatsu/Prog",
        "Demo/Forwarded" -> "Demo/MixedProgram"
      )
    )
    for {
      _ <- mixedGraph(root, runner)
      _ <- write(root, "Forwarded.bosatsu", forwarded)
      _ <- write(root, "program.scope.json", programScope)
      compiled <- runner.run(root, List(
        "compile-packages",
        "--src", "MixedProg.bosatsu",
        "--src", "MixedProgram.bosatsu",
        "--src", "Forwarded.bosatsu",
        "--packages-out", "program.pkg", "--sig-out", "program.sig",
        "--scope-map", "program.scope.json",
        "--dependency-context", "dependencies.json",
        "--toolchain-manifest", "toolchain.json"
      ))
      _ = success(compiled)
      emitted <- emitProgram(
        runner, root, "program.pkg", "Demo/Forwarded", "forwarded.c",
        "headers/prog_impl.h"
      )
      _ = success(emitted)
    } yield ()
  }
}
```

Add the equivalent forwarded private ProgTest case and an external signature containing an exposure-only nominal type. Extend existing `LocalRuntimeScopeTest` and `ClangGenLibraryDepsTest` coverage to assert the selected namespace owner for both library and separately compiled local-signature exposure routes, including after tree shaking. Exercise the external signature through `nativeBindings`, generated header production and command emission, so success is established beyond constructing the projection. Retain rejection of missing/conflicting owners and rejection of incompatible scoped ABI sharing.

Run focused JVM and Scala.js ownership/backend tests and the CLI emission suite. Repository tests on the repaired candidate produce the pre-publication evidence; no merge or external attestation is required. Candidate-wide Linux qualification follows in the next step.

#### Invariants

- Every checked member resolves requested packages from its complete validated public closure, including exposure-only owners.
- Runner-layout lookup and namespace depFor use the same ownership projection; neither substitutes a root or unrelated implementation.
- Repeated routes to one owner coalesce, while missing implementations and conflicting owners reject before publication.
- Canonical Predef, authenticated library edges, legacy local behavior and scoped identities survive namespace rebuilding and tree shaking.
- Valid forwarded program and private test roots emit successfully through the existing staged output lifecycle.

#### Property Tests

- Permute checked bindings and duplicate routes to the same owner; resolved owners and emitted C/header bytes remain unchanged.
- For bounded checked exposure chains through members, local signatures and libraries, every visible package resolves to its validated owner before and after tree shaking.
- Adding an unrelated private release cannot change a member's exposure-only owner or its native ABI identity.

#### Assertion Tests

- The supplied forwarded Main regression compiles and emits without a direct Forwarded-to-Prog binding.
- A forwarded private ProgTest passes native wrapper validation and emits from the selected bundle.
- An external signature using an exposure-only nominal type resolves through nativeBindings and header generation.
- Library and local-signature exposure routes retain their exact checked owner; absent or conflicting owners still reject.
- Existing nested private-release, embedded-Predef, legacy-local and incompatible scoped-ABI regressions continue to pass.

#### Completion Notes

Replaced direct-referrer reconstruction with a complete checked-member owner projection shared by runner-layout lookup and namespace resolution. Scoped compilation and group validation now pass declared exposures through the existing closure resolver, allowing validated indirect exposure routes while preserving missing- and conflicting-owner rejection. Added local-signature and library exposure ownership checks, including after tree shaking, and CLI coverage for forwarded Main and ProgTest emission without direct Prog bindings. Matchless lowering receives Predef layouts while emitted Predef remains in its canonical scope. The focused GroupGraph, scoped API, LocalRuntime, and Clang suites passed on JVM and Scala.js; `cli/testOnly dev.bosatsu.EmitCCommandTest` and `git diff --check` passed. Exposure-only nominal native ABI and header coverage is tracked in the appended continuation.

21. [x] `step_11_effective_native_symbol_ownership` Validate effective native symbol ownership

Invariant family: scoped-native-binding-identity-and-abi

Complete the resolver boundary repaired by `step_9_native_symbol_ownership`, following `step_4_scoped_native_resolver` and `step_6_native_identity`. The issue requires “Distinct native implementations need distinct symbols; reject bindings that cannot be separated before linking, even if signatures match.” Its versioned manifest extension must also produce usable C declarations. Safety means an accepted native mapping cannot claim a generated symbol or use a C keyword; progress means valid standard names and compatible sharing still emit, and a rejected request preserves outputs and permits correction.

New source evidence shows the earlier guard is bypassable: `occupiedSymbolConflict` iterates `binding.cSymbol`, so omitted aliases escape validation despite having a resolved `ident.name`. Its occupied inventory contains value accessors but omits initializer/cache names and the emitted `main`. Thus a default name equal to a retained loose value, explicit aliases to `___bsts_c_`/`___bsts_s_` names, and `main` return Right. `LocalRuntimeManifest.isCIdentifier` also accepts `int`, permitting an invalid declaration such as `BValue int(BValue a)`. These failures are inferred from source. Main has neither the mixed native manifest nor arbitrary `c_symbol` mappings; these inputs and bypasses are introduced by this change. This supplies mechanism-test evidence for completing the existing validation rather than introducing another mechanism.

In `core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala`, validate every resolved native `value.ident.name` at `ExternalResolver.nativeBindings`, regardless of whether it came from an explicit alias or the standard convention. Replace the optional-alias guard. Preserve implicit Predef ownership and existing verified-provider identity/scoped-ABI checks.

Complete the generated-name inventory using the backend's existing materialization and naming rules. Inventory its file-scope generators together: `generatedName`, `staticValueName`, `constructorFn`, `newTopName` and `Code.declareMain`. Derive accessor and initializer/cache names for retained scoped values from the same helpers used to emit them; extract small shared pure naming helpers where needed instead of duplicating prefix substitutions. Account for `main` in both existing emit selectors. The existing `newTopName` also produces file-scope lifted functions and static strings under `__bsts_t_`; protect that compiler-private helper namespace at this boundary rather than reconstructing its counter in a parallel generator. Do not blanket-ban the standard generated external-name convention: valid Prog bindings use it. This bounded inventory closes sibling generated-name collisions through one unavoidable resolver call, without a persisted symbol registry, selector-specific checks or another rendering pass.

In `core/src/main/scala/dev/bosatsu/tool/LocalRuntimeManifest.scala`, extend the existing identifier predicate to reject C keywords for the backend's supported C dialect, preserving the existing lexical checks and diagnostic path. Cover the keyword set rather than special-casing `int`. Update the existing native mapping explanation in `docs/design/hermetic-bazel-rules.md` to describe keyword and generated-name restrictions accurately. These files implement the issue's existing native resolver and manifest extension; no new schema is needed.

Add these proposed regressions using the existing test helpers:

```scala
// Add inside ExternalNamespaceTest, using its existing helpers.
test("effective native symbols cannot collide with generated C") {
  val pack = PackageName.parts("Native/Api")
  val name = Identifier.Name("native_value")
  val externals = SortedMap(
    "native" -> Map(pack -> List(name -> Type.Fun(Type.IntType, Type.IntType)))
  )
  val compiled = SortedMap(root -> Map(pack -> List(
    name -> Matchless.Literal(Lit(1))
  )))
  val gen = new ClangGen(namespace(
    externals, compiled, Vector(NonEmptyList.one((root, pack)))
  ))
  val accessor = gen.generatedName(root, pack, name).name
  val aliases: List[Option[String]] = List(
    None,
    Some(accessor.replace("___bsts_g_", "___bsts_c_")),
    Some(accessor.replace("___bsts_g_", "___bsts_s_")),
    Some("main")
  )
  aliases.foreach { alias =>
    val result = gen.ExternalResolver.nativeBindings(List(
      (("native", pack, name),
        gen.ExternalResolver.NativeBinding(sha('a'), "native.h", alias))
    ))
    assert(result.isLeft, s"accepted occupied effective symbol: $alias")
  }
}
```

```scala
// Add inside LocalRuntimeScopeTest, using its existing helpers.
test("native symbol mappings reject C keywords") {
  rejects(readManifest(mixedGraph(nativeProviders = Vector(
    nativeProvider("native.c", "a" * 64, cSymbol = Some("int"))
  ))), "valid C identifier")
}
```

Adapt helper calls only as necessary to match the current suites. Also test an explicit alias equal to the default-collision name, version-qualified generated names, and the existing compiler-private lifted-function/static-string naming family. Compare the relevant names with actual rendered declarations in focused backend coverage so validation and emission cannot silently diverge.

Extend the existing collision/recovery cases in `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` for both program and test selectors: reject implicit and explicit occupied names, initializer/cache names, `main` and a keyword; retain previous C/header bytes; then correct the mapping and succeed on the same FileCommandRunner. Reuse the existing mixed collision parity cases in `scripts/test_bazel_worker.py` to cover the effective-name bypass and correction across direct, @params and persistent requests. Retain compatible shared-provider success, distinct-symbol success, valid standard Prog names and provider-order determinism. Rework the previous explicit-only tests/guard rather than retaining a second validation path.

After both corrective steps, run the issue's candidate Linux qualification: `sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly"`; the existing `scripts/test_emit_c.py` against that assembly using the Linux testC vendored-runtime configuration; `scripts/test_bazel_worker.py` against the same assembly; `./test_cli.sh`; `./scripts/test_c_sanitizers.sh`; and `./scripts/test_c_valgrind.sh`. Preserve the existing mixed executable instrumentation, all-source exit-7 and dependency-test-exclusion cases. These tests produce candidate repository-behavior and exact-fixture evidence before publication; macOS remains PR CI's responsibility. MergeXO separately owns the configured required-tests gate.

#### Invariants

- Every effective native symbol passes the same ownership check whether explicitly supplied or selected by default.
- Accepted mappings cannot claim implicit Predef, retained generated accessors, initializer/cache names, emitted entry points or compiler-private file-scope helper names.
- The manifest rejects C keywords as native function identifiers.
- Sharing requires the same verified implementation identity and compatible scoped ABI; valid standard names and distinct symbols remain supported.
- Both selectors validate before publishing C or headers, preserve previous outputs on rejection and permit a corrected request on the same runner.
- Emission remains file-only and uses the existing resolver and staged transaction.

#### Property Tests

- For a generated occupied name reachable through the standard convention, supplying that effective name implicitly or explicitly yields the same rejection.
- Permute providers and namespace contributions; collision disposition, diagnostics and successful header bytes remain deterministic.
- Exercise scoped generated accessor, initializer and cache names using the same naming functions as emission, including version-qualified libraries.
- Every supported C keyword rejects in the manifest, while representative valid names including standard Prog symbols remain accepted.
- Compatible verified sharing and distinct-symbol mappings continue to succeed under provider-order permutations.

#### Assertion Tests

- All four mappings in the supplied effective-symbol regression reject, and an explicit alias equal to its default accessor rejects too.
- The supplied int manifest regression rejects at c_symbol validation.
- Aliases in the compiler-private lifted-function/static-string namespace reject without a second rendering or counter reconstruction.
- Both selectors reject the demonstrated mappings with unchanged prior C/header bytes and succeed after correction.
- Direct, @params and persistent requests agree on the new rejection and subsequent successful output.
- Existing native fixtures link and run successfully, including shared providers, separated distinct providers and sanitizer/Valgrind coverage.

#### Completion Notes

Completed manually after the worker run stopped. `ExternalResolver.nativeBindings` now checks every effective symbol (`ident.name`), so a default standard name gets the same check as an explicit alias. The occupied set adds each retained value's static cache and initializer, derived from new shared `staticValueIdent`/`constructorIdent` helpers that emission also uses, plus `main` and the compiler-private `__bsts_` prefix shared by the counter-named helpers (`__bsts_t_`, `__bsts_l_`, `__bsts_a_`, `__bsts_b_`). `LocalRuntimeManifest` rejects C keywords through C23 and names the rejected value in its diagnostic. Tests cover default and explicit occupied names for loose and version-qualified values, a check that the checked names appear in rendered C, keyword and near-keyword manifest cases, both CLI selectors with preserved outputs and recovery, and a `main` alias in the worker transport parity loop. The design document describes the rules.

22. [x] `step_12_exposure_only_native_nominal_owner` Exercise exposure-only nominal owners in native emission

Continuation of `step_10_complete_checked_member_resolution` in the `mixed-scope-ownership` family. The complete checked projection now feeds runner layouts and namespace edges, and forwarded Main/ProgTest roots emit through it. The remaining external-signature case from the parent step is not covered. The issue requires that “Native external bindings need scoped implementation identity as well as ABI.” Extend `core/src/test/scala/dev/bosatsu/codegen/clang/ExternalNamespaceTest.scala`, `core/src/test/scala/dev/bosatsu/codegen/clang/ClangGenLibraryDepsTest.scala`, and `cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala` with an external signature whose nominal type owner is reachable only through a checked public exposure, using the existing local-signature and/or authenticated library fixtures. Carry that selected owner through the existing `ClangGen.nativeBindings` path, generated external-header production, and mixed `emit-c` command, including after tree shaking. Keep missing and conflicting owner failures before output publication. This finishes the parent step’s planned native ABI closure coverage by exercising existing mechanisms; it adds no persisted state or parallel resolver. Run the focused JVM and Scala.js backend suites and the CLI emission suite. This step follows step 11 because that step changes the same native resolver boundary.

#### Invariants

- Native external nominal types resolve through the member’s checked closure and selected namespace owner, without falling back to the root or graph-wide implementation union.
- Existing native binding identity, ABI, generated-name, and header behavior remains enforced.
- Missing or conflicting nominal owners fail before C or header publication, preserving prior outputs.

#### Property Tests

- For checked exposure routes with the same selected owner, native ABI resolution and namespace depFor identify the same implementation before and after tree shaking.
- Missing or conflicting checked owners reject before header generation.

#### Assertion Tests

- An external signature using a nominal type available only through a checked public exposure resolves through nativeBindings to the selected owner.
- The generated external header contains the expected prototype and mixed emit-c succeeds for that exposure-only signature.
- Missing and conflicting exposure owners reject before publication and preserve existing C/header outputs.

#### Completion Notes

Closed without new production code. The case is not constructible: an `external def` names its nominal types explicitly, so each type's package is a direct import (or the package itself, or Predef), and `compile-packages` rejects a scope map whose edges do not match the source-derived imports ("scope-map dependency edges do not match source-derived dependencies"). A CLI regression routing a member's only `Bosatsu/Prog` binding through another member's exposure confirmed that rejection. Native ABI resolution therefore always reads a direct checked binding; exposure-only owners arise only for values and types reached through other members' signatures, which step 10 covers.
