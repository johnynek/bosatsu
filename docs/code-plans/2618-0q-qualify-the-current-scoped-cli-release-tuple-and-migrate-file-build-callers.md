# Code Plan #2618

> Generated from code plan JSON.
> Edit the `.json` file, not this `.md` file.

## Metadata

- Flow: `small_job`
- Issue: `#2618` 0q: Qualify the current scoped CLI release tuple and migrate file-build callers
- Pending steps: `5`
- Completed steps: `0`
- Total steps: `5`

## Summary

Produce and locally qualify one exact staged compiler/core/runtime tuple through the existing release flow, publish its detached manifest and external SHA-256 pin, and migrate superseded Linux C artifact-generation callers to compile-packages and emit-c. Extend the existing publisher, ToolchainManifest verifier, candidate-worker harness, native harness and staged-output lifecycle. Preserve compiler-only operation, matched-source native operation, recovery, instrumentation and the merged native policy.

The bounded migration covers the two C transpilation sites in Linux testC and the three sites in each sanitizer/Valgrind script. Existing native build/test smoke calls remain because they exercise supported command behavior. Python transpilation, Node smoke coverage, hosted macOS jobs, Bazel/Gazelle implementation and optional producer/history features remain outside the migration. Necessary production, harness and workflow changes may cumulatively exceed 1,000 lines; this is justified by the explicitly requested release production, qualification and three Linux caller integrations, not permission for a general producer or build subsystem.

Plan trajectory: initial steps 5; review revisions 0; review-origin steps 0.

## Current State

Initial planning inspected main at 3215ce0c7a746c7c5bc8fb21455bbccc14a98182, coding_style.md, pre_pr_review_guidance.md, the root issue and roadmap context, all supplied human-history pages, and all six direct dependency handoffs. The handoffs are implemented, including mixed emission in #2617. The design tracker marks 0i–0p complete, including 0j, while 0q remains incomplete. Retained human context confirms that 0n must remain completed and must not be folded into this job; history coverage gaps supply no additional scope amendments.

release.yml already archives c_runtime in prepare and embeds its BLAKE3 through BOSATSU_C_RUNTIME_HASH when building the jar. Its release job downloads that jar but assembles another jar for scripts/publish_bosatsu_libs.sh, which invokes the newest local assembly through bosatsuj. No detached manifest is produced. The existing publish --dry-run writes libraries without changing library configs or CAS; preparation still needs the existing fetch step for prior-library validation. bosatsu_libs.json selects core_alpha in test_workspace.

ToolchainManifest and verify-toolchain already implement the version-1 schema, exact requested-component verification, embedded core identity checks, matched source checks and runtime stamp checks. FileCommandRunner/StagedOutputs and BazelWorker.Operation already provide shared execution and recovery. test_bazel_worker.py has comparison and persistent-process helpers, inspection fixtures and verifier cases. test_emit_c.py has separately compiled local and mixed native fixtures, including exit 7, and accepts an explicit jar and cc_conf. Its launch helper empties PATH but inherits home; the worker harness inherits the environment. Linux testC and the sanitizer/Valgrind scripts still use tool transpile for C generation alongside their compiled-bundle cases and supported build/test smoke scenarios.

## Problem

Stage-0 command implementations are available, but the repository does not yet produce and qualify the exact release tuple described by tracker 0q. Rebuilding or rediscovering the compiler during core production can qualify different bytes from the distributed jar, and there is no detached compatibility manifest or independently handed-off manifest pin. Existing native fixtures do not establish qualification of the final staged core and compressed archive with that jar. Qualification also needs the requested restricted launch environment, changed-output rebuilds and parity/recovery coverage through all three transports. Superseded Linux C generation callers still bypass the compiled-bundle flow. These gaps must be closed while preserving existing native scenarios, compiler-only use and the established native contract.

## Steps

1. [ ] `step_1` Produce manifests and core artifacts from explicitly selected candidate files

Extend scripts/publish_bosatsu_libs.sh with an explicit candidate-jar input and explicit JVM selection. When supplied, use that same absolute jar for both preparation fetches and publish, without invoking bosatsuj or searching assembly directories. Preserve existing defaults for unrelated callers and preserve PUBLISH_DRY_RUN behavior.

Add a small release-only JVM entry point at cli/src/main/scala/dev/bosatsu/ReleaseToolchainManifest.scala, invoked with java -cp on the staged candidate jar. Give it explicit compiler-jar, full core-library, compressed runtime-archive, artifact URI, repeatable core-source and manifest-output arguments. Reuse Bytes, Algo, Json, the package-header parser, ScalaPB Library decoding and Library/Version identity handling. Extend ToolchainManifest with serialization if needed rather than introducing another schema. Derive core name/version from the produced library bytes, including prerelease/build identity; never take them solely from a filename, compiler version or next_version config. Hash full core bytes and compressed archive bytes. Hash each supported replacement source and associate it with its parsed package name. Initially advertise test_workspace/Prog.bosatsu, the replacement exercised by qualification. Reject duplicate source package providers and malformed identity/source inputs before writing a manifest. Use the existing atomic document/output checks for manifest publication and protect input files from output aliases.

Compute the jar pin before launching the candidate and compute the completed manifest's SHA-256 in the caller, outside the manifest. The helper only writes the existing version-1 manifest; it does not fetch, assemble, install a runtime, qualify native code or publish anything. Add focused tests in cli/src/test/scala/dev/bosatsu/ReleaseToolchainManifestTest.scala and existing manifest tests as appropriate.

Mechanism authorization: the issue says, “Extend the existing release/CI flow to archive the runtime once, stamp and stage the candidate jar, build core with that exact staged jar, then generate the detached manifest from the final jar, full core bytes, compressed runtime archive and supported source-replacement snapshots.” The base branch has the publisher and verifier but no manifest writer. This thin release helper supplies only that missing generation operation.

#### Invariants

- Explicit candidate selection is authoritative for every publisher JVM invocation; no newer assembly can replace it.
- Manifest component digests describe the supplied final files, and core identity comes from the supplied full library artifact.
- Source names and hashes come from the same read snapshots; duplicate package providers are rejected.
- Manifest generation failure preserves existing outputs and all input bytes.
- The manifest contains no self-digest; caller-held jar and manifest pins precede their respective uses.

#### Property Tests

- Round-trip generated manifests through ToolchainManifest.read, including generated valid core versions with prerelease/build fields and reordered source inputs.
- Changing an artifact or source snapshot changes its corresponding digest; source argument order does not change manifest bytes.
- For invalid generation inputs or output aliases, input files and an existing manifest remain unchanged.

#### Assertion Tests

- Use a core artifact whose embedded version differs from its filename/config expectation and assert that the manifest records the embedded identity.
- Cover missing core version, malformed library bytes, invalid source headers, duplicate source packages and nonempty URI validation.
- Run the publisher in dry-run mode with an explicit staged jar while another assembly is present; verify candidate selection and unchanged library configs/CAS during publish.

2. [ ] `step_2` Qualify the staged tuple through restricted file-command and native execution

Extend scripts/test_bazel_worker.py and scripts/test_emit_c.py rather than building a second dispatcher or native qualification engine. Add explicit full-tuple inputs to the existing harnesses: manifest and trusted SHA-256, candidate jar and trusted SHA-256, full core file, compressed runtime archive and supported replacement source. Authenticate the manifest and jar with host-side hashing before launching the candidate; verify-toolchain then checks the requested components through the existing operation. Keep the current synthetic and pinned legacy fixtures as regression coverage.

Extend the shared invoke, PersistentWorker and native tool-launch helpers so qualification launches use an absolute JVM executable, a clean action directory, empty PATH, an actually read-only home and a writable private JNA directory passed with -Djna.tmpdir before -jar. Preserve existing extra JVM arguments and process cleanup. Make home unwritability effective for the JVM identity; when running as root, use an unprivileged fixture process with access to its owned action directory. Acquisition, core production, runtime extraction/construction and native compiler discovery happen in preparation, outside restricted file-command execution.

Add exact-tuple cases using the generated manifest and the supplied core: inspect/project the pinned core, compile a loose consumer against its verified interface with explicit scope/dependency inputs, and emit both a Bosatsu/Prog native program and a private ProgTest that actually calls a core external. Use the schema-2 mixed runtime manifest and existing native bindings. Build the separate native link inputs from the supplied archive, not a fresh checkout archive or an unrelated cc_conf. Keep the matched-source all-local exit-7 fixture and bind its Prog source to the generated core_sources pin.

Use compare_command for standalone, @params and persistent results, covering inspection modes and verification as well as compile, graph validation and emission. Exercise first publication and a successful rebuild with different bytes at existing output paths, so JNA replacement is used. Include good/bad/good requests, changed files at reused paths, failed publication preserving old outputs, clean worker termination and restart. Retain the shared registry and request-owned cleanup as the enforcing structures; do not add another operation list, inference cache or recovery loop. Fix only defects exposed in these changed integration paths, through their existing owning boundaries.

Mechanism authorization: the issue requires “Exercise the exact staged tuple with a native program using Bosatsu/Prog and a ProgTest calling a core external,” and explicitly requires restricted launches, changed-existing-output rebuilds and three-transport comparison. Base harnesses use constructed tuples and do not enforce the full requested launch environment.

#### Invariants

- No candidate JVM starts before host-side authentication of its selected jar and manifest pins.
- Qualification consumes the exact supplied jar, full core bytes and compressed archive; native linking uses runtime inputs prepared from that archive.
- Restricted verification/emission reads only declared files and performs no acquisition, runtime installation or native compilation.
- Safety: failure cannot publish partial declared outputs or overwrite prior successful outputs. Progress: successful requests publish completed outputs and release request resources before returning; ordinary failure leaves the worker usable.
- Equivalent requests produce equal output bytes, status and diagnostic content across standalone, one-shot and persistent execution.
- The merged Int64 rewrites, declaration checks, reserved library namespace and native-provider semantic obligations remain intact; native evidence qualifies only the tested bytes.

#### Property Tests

- Replay successful, failing and repaired requests over all three transports and compare output bytes, status, diagnostics and undeclared filesystem changes.
- Substitute each component while retaining the selected manifest, including independently hashed substitutes, and assert rejection before any native link is attempted.
- After failures and changed files at reused paths, warm and restarted workers agree with fresh standalone execution and leave no request scratch behind.

#### Assertion Tests

- Run the exact binary-core program and core-external ProgTest; separately run the manifest-matched all-local program and observe exit 7.
- Reject altered manifest pins before launch, substituted jars before execution, same-name/version altered core, substituted archive and tampered or unlisted replacement sources.
- Verify compiler-only operation and compile a Predef-only group with core/runtime files absent.
- Under empty PATH and read-only home, publish initial outputs and then replace changed existing outputs with private JNA extraction; confirm failure recovery through inspection and verification too.

3. [ ] `step_3` Migrate the bounded Linux C generation family without losing scenarios

Replace the eight superseded C tool transpile sites: Linux testC's full-workspace generation and single-assertion reproduction in .github/workflows/ci.yml, plus full-workspace generation, the single-assertion reproduction and ProgAssoc generation in each of scripts/test_c_sanitizers.sh and scripts/test_c_valgrind.sh.

Implement their shared compile-packages/emit-c preparation inside the existing scripts/test_emit_c.py harness, with a small explicit scenario selection if needed. Enumerate source inputs during preparation, compile named bundles/signatures, write declared runtime manifests and external bindings, emit C from those bundles, then separately compile/link using the supplied cc_conf and each caller's existing flags. Preserve the original full-workspace tests and explicit IO/Array sources, single Foo assertion output checks, and ProgAssoc/Loops/Prog filtered-root scenario. Keep source discovery and native tool configuration outside emission. Reuse one harness path across the three callers instead of copying manifest construction into every shell script.

Retain native runtime make/test/boehm/benchmark checks, vendored dependency validation, BSTS_CI/GC flags, sanitizer settings and all existing top-level build/test smoke scenarios, including explicit/default output destinations and FibBench. Those smoke calls test supported command behavior and are not merely superseded C generation. Keep Python transpilation and interactive tool check/transpile commands available.

Route every migrated or newly added native executable through the harness's existing execution helper, extending --run-prefix application where necessary so Valgrind actually instruments these scenarios. Sanitizer executables must inherit the instrumented cc_conf flags and runtime libraries. Consolidate the old generation/output checks only after equivalent scenario assertions live in the harness.

Mechanism authorization: the issue says, “Cut over build-only artifact-generation callers to compile-packages and emit-c where they are superseded,” naming these three files, and requires preservation of their runtime, assertion-output, ProgTest, native build/test and instrumentation scenarios. The base branch repeats C transpilation at these eight sites; the shared harness extension removes that repeated integration gap.

#### Invariants

- The bounded eight generation sites use compiled bundles and emit-c; native compile/link remains an explicit caller operation.
- The migrated suite preserves the original source selections, test-root exclusions, assertion report checks and native scenarios.
- Sanitizer and Valgrind configurations reach both runtime construction and generated native executions, including new compiled-bundle cases.
- Supported native build/test smoke calls, Python generation and unrelated workflow jobs remain functional.

#### Property Tests

- For each shared scenario, normal and instrumented runs retain the same expected native result and test-selection assertions.
- Changing only the execution prefix or native instrumentation does not change the Bosatsu fixture's declared source and root selection.

#### Assertion Tests

- Run the migrated full-workspace native tests, require Foo's timing line and one passed assertion, and run the ProgAssoc filtered suite.
- Retain passing/failing Test and ProgTest cases and dependency-test exclusion checks in the compiled-bundle harness.
- Run scripts/test_c_sanitizers.sh and scripts/test_c_valgrind.sh, confirming that migrated and exact-tuple cases execute with their respective instrumentation.
- Run retained explicit/default-output native build/test and FibBench smoke scenarios.

4. [ ] `step_4` Wire exact-file production and qualification into release and Linux CI

Extend .github/workflows/release.yml's current prepare/build_cli/release sequence. Keep prepare as the single runtime archive producer. Build the candidate with that archive's BLAKE3 stamp, copy the resolved assembly once to a named staged jar and produce its SHA-256. Preserve an independently available jar-only artifact with its pin. In release, authenticate and use the downloaded staged jar explicitly for library production through the step-1 publisher input; remove the separate assembly used for library publication. Generate the detached manifest only after the final full core and archive are staged, and compute its external SHA-256.

Before publishing the full toolchain handoff or creating release assets, prepare the native runtime from the downloaded archive and run the step-2 exact-tuple qualification against those files. Keep the qualification gate before external publication. Include the final manifest and its pin in the existing SHA256SUMS/B3SUMS and release asset flow. Do not regenerate core or archive, replace the staged jar, or overwrite the manifest after qualification. Unrelated Sonatype compilation may remain, but its build outputs must never replace any qualified staged component. Keep the existing library-config update behavior associated with library production.

In .github/workflows/ci.yml, use the Linux testC preparation to exercise the same archive-before-stamped-assembly, staged-jar, dry-run-core, manifest-generation and qualification commands without publishing credentials. Move runtime archiving ahead of the candidate assembly and reuse that archive for runtime preparation. Invoke the expanded native and worker harnesses with explicit staged paths and pins. Share the actual scripts and helper from earlier steps; avoid a replacement release producer or a broad workflow rewrite.

Update test_cli.sh to accept an explicitly supplied candidate jar for qualification without rebuilding it; keep its current build-by-default convenience behavior. Pass that selected jar to the worker harness and retain launcher, interactive test, fetch and library-eval smoke coverage. Update release/CI invocations to use the explicit candidate path wherever exact identity is being claimed.

Mechanism authorization: the issue requires keeping jar-only and full handoffs and states, “Publish no full toolchain tuple until its qualification step has passed.” The existing release job has no such gate, no manifest and a second library-publication assembly. Workflow dependency/step ordering and explicit artifact paths enforce this requirement for the bounded release and Linux CI producers.

#### Invariants

- Production order is archive once, stamp and stage jar, build core with that jar, generate manifest/pin, qualify, then expose the full tuple.
- Jar-only handoff remains independent of core/runtime availability and full qualification.
- Every full-tuple publication path passes through successful qualification of the same staged files.
- Release checksum/assets generation includes the final manifest and external pin.
- Local and PR qualification require no release event, publishing credentials, future default-branch merge or hosted macOS result.

#### Property Tests

- Run the composed local production/qualification path with staged files and verify that every manifest digest and embedded identity round-trips against the final assets.
- Inject qualification failures for each substituted artifact and assert that the full-handoff publication portion is not reached while the jar-only handoff remains usable.

#### Assertion Tests

- Exercise dry-run core generation with the stamped staged jar and an unrelated assembly present; compare staged component hashes before and after qualification.
- Run test_cli.sh with an explicit candidate and confirm it neither assembles nor selects another jar.
- Inspect the release dependency/step ordering and locally execute its credential-free preparation, manifest, qualification and checksum commands; confirm qualified files are exactly the checksum inputs.

5. [ ] `step_5` Complete Linux acceptance evidence and document stage-0 handoffs

Run the issue's Linux acceptance checks against the completed integration: sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly; cliJSJS/fullOptJS", ./test_cli.sh, the expanded scripts/test_bazel_worker.py with prepared inspection fixtures, and scripts/test_emit_c.py with the staged tuple and explicit native configuration. Run the migrated Linux testC runtime/generated-C commands, ./scripts/test_c_sanitizers.sh and ./scripts/test_c_valgrind.sh. Run testPY's existing Python transpilation command and PYTHONPATH-based unittest discovery, and testWithNode's CLI test, local runtime preparation, fetch/eval, explicit/default-output test and FibBench build smoke commands. These are Linux worker checks; hosted macOS remains PR CI's responsibility.

Run the repository coverage entry point, sbt "coverage; clean; intdecideJVM/test; coreJVM/test; cli/test; coverageReport", inspect changed executable behavior and add focused cases for uncovered relevant branches, targeting 100% without adding a repository-wide threshold. Coverage builds must not replace an already qualified candidate. After coverage, use a fresh normal staged build for the final tuple qualification if build outputs were changed.

Create docs/2618-cli-release-qualification.md and keep it in the PR. Record reproducible repository-relative commands, the tested revision and runtime stamp, the final generated manifest and independently calculated pins, candidate-jar transcripts, native expected/actual results, transport/recovery results and the named Linux check outcomes. Keep commands, output and manifest/code in fenced blocks. Avoid machine-specific scratch paths and secrets; identify generated files by repository-relative staging names and content digests. This committed report is the durable evidence artifact, not a dependency on files left on the worker.

Update docs/design/hermetic-bazel-rules.md to describe actual manifest production, supported Prog source replacement, external trust pins, compiler-only/full local handoffs, preparation versus file actions, private JNA extraction and the release qualification gate. Mark 0q implemented by this change, reference #2618 and its implementing PR in the tracker using the execution's publication metadata, and confirm that every originally requested incomplete 0-prefixed item is now complete while leaving completed 0j intact. State the limits of native evidence and preserve the current Int64/provider policy. Neither documentation nor evidence may claim that this branch has already merged or that a future hosted release succeeded.

MergeXO owns the separate scripts/test_basic.sh gate and its 2,400-second timeout; this step does not schedule that gate or wait for its report.

#### Invariants

- Acceptance evidence names exact tested files and never substitutes earlier default-branch or reconstructed artifacts for this execution's candidate.
- Every named Linux validation obligation is completed or truthfully reported as an unresolved execution failure; none is silently downgraded.
- The durable report remains on the branch and contains no transient execution-path dependencies.
- Tracker completion covers the requested stage-0 items without changing optional or later-stage scope.
- Publication of this child's PR does not depend on its own future merge, a live release or hosted macOS checks.

#### Property Tests

- None recorded.

#### Assertion Tests

- Complete the named JVM, Scala.js, CLI, candidate-worker, native, sanitizer, Valgrind, Python and Node checks and record their results.
- Reproduce final manifest/pin round-trips, binary-core and matched-source native results, artifact/source rejection and compiler-only operation with unused components absent.
- Inspect coverage reports for changed executable paths and close relevant behavioral gaps with focused tests.
