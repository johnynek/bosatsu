# Native Windows support for Bosatsu

[Tracking issue #1583](https://github.com/johnynek/bosatsu/issues/1583) · Proposed design for Windows x86-64

A Windows developer should be able to download the compiler, test a library
with `bosatsu test` and run a Bazel-built program from PowerShell. A clean
GitHub-hosted Windows runner must demonstrate all three workflows. The first
useful deliverable is a downloadable CI build of the compiler. Release
publication waits for the package manager to install a working runtime.

[Implementation issues](#implementation-issues) · [Acceptance checks](#acceptance-checks)

## Three ways to run Bosatsu

| Invocation | What executes on Windows | Native dependencies |
| --- | --- | --- |
| `java -jar bosatsu.jar` or `bosatsu.exe` with `fetch`, `check`, `eval` or `tool test` | The compiler and its evaluator | The JAR needs Java 17. The EXE is a GraalVM Native Image. Neither needs an installed Bosatsu C runtime for these commands. |
| `bosatsu test` or `bosatsu build` | The compiler emits C and invokes the configured C toolchain. The test command also runs the resulting EXE. | Installed runtime, BDWGC, libuv and a target C compiler |
| `bazel build`, `bazel run` or `bazel test` | Repository verification and compiler actions use the pinned JDK and JAR. Native targets additionally compile and link the emitted C with Bazel. | Package actions need only the JVM toolchain. Native actions build the runtime and dependencies from declared sources. |

[Tool test](../../core/src/main/scala/dev/bosatsu/tool_command/TestCommand.scala)
discovers tests in its input packages and uses `LibraryEvaluation`.
[Library test](../../core/src/main/scala/dev/bosatsu/library/Command.scala)
checks the C configuration before compiling. Its unfiltered run over
[core_alpha](../../bosatsu_libs.json) is the package manager acceptance test.
The [Bazel actions](../../rules_bosatsu/private/actions.bzl) invoke
`java -jar bosatsu.jar tool bazel-worker`. Each path needs its own Windows
acceptance check.

Start with native x64 Windows processes. WSL exercises the Linux backend.
Windows ARM64, cross-compiling the compiler itself, a second supported C ABI
and a Windows matrix for the browser and other transpilers are separate work.

## Windows CI and the compiler

Start on [`windows-2022`](https://github.com/actions/runner-images/blob/main/images/windows/Windows2022-Readme.md)
with Java 17, sbt and PowerShell. Use short work and cache roots, plus an
explicit fixture under a path with spaces and non-ASCII characters. Call the
candidate by its resolved path with an argument array. Fail on each unexpected
exit code and check a known negative case. Running Bash wrappers or picking up
a previous install from `PATH` can hide failures.

Keep the [workflow definitions](../../test_workspace/Bosatsu/Example/Json/Github/Workflows)
and [YAML](../../.github/workflows) in sync.
[GithubWorkflowJsonParityTest](../../cli/src/test/scala/dev/bosatsu/GithubWorkflowJsonParityTest.scala)
compares their parsed contents. Reuse the existing sbt setup with Windows
cache paths. Publish logs of the selected tools and test summaries on failure.
Keep the existing Linux and macOS checks. Add passing Windows checks as each
slice lands, with explicit fixture lists until the unfiltered checks take over.

Build `cli/assembly` first. In a separate job run `cli/nativeImage` using
the [existing GraalVM pin](../../build.sbt) with
[MSVC and the Windows SDK](https://www.graalvm.org/dev/getting-started/windows/).
The pin resolves to a [Windows x64 build](https://github.com/graalvm/graalvm-ce-builds/releases/tag/jdk-23.0.2).
Leave static musl options off. Start with the Linux CI thread limit and measure
peak memory before tuning the builder heap. Exercise the actual image with
an empty dependency cache, HTTPS redirects, process creation and a write to
an existing output. Check that platform filtering excludes unreachable Unix
native calls, particularly in [PosixSymlinks](../../core/.jvm/src/main/java/dev/bosatsu/PosixSymlinks.java).
Capture required DLLs and verify startup on a fresh runner without the build
directories on `PATH`.

### Files and fixtures

* Keep tracked sources and digest fixtures LF-stable on checkout.
  [The parser](../../core/src/main/scala/dev/bosatsu/Parser.scala) has explicit
  LF boundaries. Exercise user-created CRLF source separately. Treat CRLF as
  one source line ending while preserving literal contents, original diagnostic
  offsets and the exact bytes hashed by the [manifest writer](../../scripts/write_toolchain_manifest.py).
  Never apply global text conversion to a library, archive or worker request.
* Retain [Windows path handling](../../test_workspace/Bosatsu/IO/Path.bosatsu)
  and convert to host paths at the filesystem boundary. Test drive roots, UNC
  parsing, relative paths, Unicode and case aliases. Keep package identifiers
  slash-separated. A case alias must never silently replace a distinct output.
* [JVM private creation](../../core/src/main/scala/dev/bosatsu/Predef.scala)
  currently supplies POSIX attributes. Apply a restrictive ACL at creation on
  Windows. Treat unsupported guarantees as `Unsupported` before mutating the
  filesystem where the [file API](../../test_workspace/Bosatsu/IO/File.bosatsu)
  permits it. Never substitute host defaults for requested privacy. Test access
  explicitly even when `posix_mode` is absent. Exercise open-handle rename,
  hard-link backups and rollback in [StagedOutputs](../../cli/src/main/scala/dev/bosatsu/StagedOutputs.scala).
* Give [process capture](../../test_workspace/ProcessCaptureTest.bosatsu),
  [working directory](../../test_workspace/SystemInfoTest.bosatsu) and
  [terminal](../../test_workspace/TerminalTest.bosatsu) tests a shared portable
  child fixture. A Python helper using binary streams is sufficient. Resolve
  its interpreter and script before changing directory or replacing the
  environment. Exercise actual argument boundaries and bytes. Retain tests
  for POSIX signals on Unix and assert the specified stop outcome on Windows.
  A missing helper is a test failure.

## C runtime and package manager

### Two builds from the same source

Use one Windows GNU target ABI for emitted programs. Start with a pinned
LLVM-MinGW distribution, CMake and Ninja for the standalone path. This keeps
the GCC-style argument interface used by [CcConf](../../core/src/main/scala/dev/bosatsu/codegen/clang/CcConf.scala).
Bazel can target Windows GNU with its existing
[hermetic Zig toolchain](https://github.com/uber/hermetic_cc_toolchain/blob/v4.3.0/toolchain/private/defs.bzl#L95-L123).
Each build compiles all its own objects. MSVC builds the GraalVM compiler.
Do not mix static archives or C runtimes across these builds.

C1 is the feasibility check. Compile and run a threaded GC and libuv probe
before committing to the standalone toolchain. Record target, versions,
headers, compile definitions, linked system libraries and runtime DLLs.
If either dependency cannot meet the thread or linking requirements, keep
the probe failing until a reproducible combination is demonstrated and update
the toolchain choice here. Toolchain availability alone does not prove the
runtime works.

* Keep [deps.json](../../c_runtime/deps.json) authoritative. Reuse
  [VendoredDeps](../../core/src/main/scala/dev/bosatsu/cruntime/VendoredDeps.scala)
  verification and build caching. The current pins are BDWGC 8.2.8 and
  libuv 1.52.1. Match [Win32 thread selection](https://github.com/bdwgc/bdwgc/blob/v8.2.8/CMakeLists.txt#L199-L250)
  and [libuv's Windows sources and link libraries](https://github.com/libuv/libuv/blob/v1.52.1/CMakeLists.txt#L189-L227).
  Preserve `GC_THREADS` for consumers and recipe 2's `DONT_ADD_BYTE_AT_END`
  for the collector. Pin any additional source dependency in both builds.
* Include target, compiler and archiver identity, profile, recipe and effective
  flags in cache identity. Resolve tools through native paths. Use filesystem
  operations for directory creation, removal and moves. Supply compiler
  arguments individually so paths survive spaces and backslashes. Validate
  actual installed headers and archive names before publishing cache entries.
* Add a CMake build for the Windows runtime. Retain the Unix Makefile path.
  Keep the Windows core test target internal while the IO backend is incomplete.
  [Installation](../../core/src/main/scala/dev/bosatsu/cruntime/Command.scala)
  must select a complete build, publish its headers, libraries and
  `.bosatsuc/<compiler-sha>/cc_conf.json` only after success, and leave a
  failed install retryable. Use the same resolved executable path for linking,
  execution and cleanup. Add `.exe` at most once, including for the implicit
  test runner and a user-supplied `--exe_out`.

### Runtime boundaries and ownership

Isolate the POSIX code in [IO Core](../../c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Core.c)
behind the existing external symbols. Keep shared value layouts, error tags
and the [Prog suspension and teardown protocol](../../c_runtime/bosatsu_ext_Bosatsu_l_Prog_internal.h).
Select exactly one implementation per platform in both builds. Avoid
unconditional source globs that compile both on Unix. Use libuv where its
semantics match the Bosatsu operation, and Windows APIs for stronger file,
handle and process guarantees.

1. **Workers.** [Prog](../../c_runtime/bosatsu_ext_Bosatsu_l_Prog.c) currently
   returns `UV_ENOSYS` for Windows IO submission and computes cooperatively.
   Preserve separate IO and compute capacity. Use Windows-capable synchronization
   and loop notifications. Keep outstanding requests rooted in GC-scanned
   memory. Every worker that touches Bosatsu values must be known to BDWGC
   before access and release any registration it owns on exit. Only the loop
   resumes a fiber, exactly once, even when cancellation races completion.
   Stop submissions, settle pending callbacks and join workers before freeing
   state. Stress collection and shutdown under load.
2. **Handles.** Track owned and borrowed resources separately. Distinguish
   console, file and pipe handles. Preserve raw bytes including NUL and CRLF,
   decode UTF-8 across partial reads and convert Unicode argv without relying
   on the active code page. Repeated runs must leave inherited handles usable.
3. **Files.** Implement private and exclusive creation, metadata and temporary
   objects first. Then qualify directory traversal, typed removal, links and
   replacement. Treat reparse points explicitly. Preserve directory-relative
   identity and no-follow guarantees or return the documented capability
   error. A check followed by an overwriting move cannot implement `NoReplace`.
4. **Processes.** Launch prepared argument vectors without a shell. Inherit
   only the intended handles and apply cwd and environment to the child alone.
   Cache direct-child status across polls, waits and stop races. For capture,
   service stdin and drain both outputs concurrently. Enforce the combined
   byte limit, total deadline and idle deadline even when a descendant holds
   a pipe after child exit. Preserve partial output and cleanup errors. Check
   [the process contract](../../test_workspace/Bosatsu/IO/Process.bosatsu)
   against both interpreter and C fixtures.

## Bazel on Windows

Start the compiler-only checks as soon as the JAR is available. Extend
[MODULE.bazel](../../rules_bosatsu/MODULE.bazel), the
[execution JDK selection](../../rules_bosatsu/private/BUILD.bazel) and the
[repository host lookup](../../rules_bosatsu/private/repositories.bzl).
Both stages need the [pinned Windows JDK 17](https://github.com/bazelbuild/rules_java/blob/10.0.0/java/repositories.bzl#L244-L251).
Use `java.exe` for repository tools. Validate drive and UNC roots in
[the module extension](../../rules_bosatsu/extensions.bzl). Preserve logical
exec paths in manifests and convert to native paths only for filesystem access.

* Split [the harness](../../scripts/test_bazel_rules.py) into independently
  runnable compiler and native cases. Use the repository's `.bazelversion`
  and verify the Windows Bazelisk download. Use short `--work-dir` and output
  bases, respecting [Bazel's Windows guidance](https://bazel.build/configure/windows).
  Replace [pipe polling](../../scripts/test_bazel_worker.py) with portable
  readers and bounded waits. Test good, bad and corrected requests through
  both a persistent worker and one-shot execution.
* Use a local one-shot comparison on Windows when the optional Windows
  sandbox is unavailable. Keep separate Unix sandbox coverage. Check
  offline builds after prefetch and inspect declared inputs. Report which
  strategy actually ran. A cache hit cannot establish action isolation.
* Compare cold package and signature bytes using the same compiler JAR,
  source bytes and dependencies across all three systems. Keep Windows
  outside the [JDK cache scrubber](../../rules_bosatsu/bosatsu-jdk17.textproto)
  until equivalence has been demonstrated. Diagnose differences in path
  encoding, newlines and environment before widening shared cache policy.
* Replace the directory-only `/bin/sh` assumption in
  [the lock launcher](../../rules_bosatsu/private/lock.bzl). Resolve runfiles
  by manifest as well as tree, preserve `BUILD_WORKSPACE_DIRECTORY` and
  exercise data dependencies from a native test. Avoid requiring users to
  enable symlink privileges for routine builds.
* Extend the [C overlays](../../rules_bosatsu/private/c_runtime) for Win32
  sources, definitions and libraries. Keep [native linking](../../rules_bosatsu/private/native.bzl)
  under the target toolchain. Test a matched checkout JAR, published local
  core and runtime archive using a temporary copy and a local manifest.
  The [0.0.71 catalog entry](../../rules_bosatsu/private/catalog.bzl) pins
  historical runtime bytes. Retain its compiler checks and use the checkout
  tuple for Windows native tests. Add a real release pin only after publication.

## Installation and release

Provide a PowerShell launcher alongside the existing Bash launcher. Read
the same Git root, `.bosatsu_version` and `.bosatsu_platform` files and use
`.bosatsuc/cli/<version>`. For native x64, select
`bosatsu-windows-x86_64.exe`. Accept a local `--artifact` for acceptance
tests. Stage downloads before replacing an installed file. Forward all
arguments and the exit code. Bare `--fetch` bootstraps the compiler and
installs its C runtime. Plain `fetch` retrieves library dependencies.

Follow [the release workflow](../../.github/workflows/release.yml). Build
the EXE with the commit and `BOSATSU_C_RUNTIME_HASH` from the same `prepare`
archive used for the JAR. Add the EXE and launcher to required assets,
`SHA256SUMS` and `B3SUMS`. Keep the JAR as the compiler in the Bazel
manifest. Stage and check the exact Windows assets before the tag-only
publish step. Manual and PR rehearsals use a local mirror and a disposable
repository. They need no release credentials or changes to tracked library
history. A failed Windows qualification must prevent publishing an incomplete
release. Users can still pin the prior version.

## Acceptance checks

Run these against the staged EXE from the repository root. Repeat with
`java -jar` and the candidate assembly in an independent workspace.
Use the locally staged matching archive on PRs. The clean-install rehearsal
also exercises the launcher's normal download path.

```powershell
& $cli fetch --name core_alpha
& $cli check --name core_alpha
& $cli eval --name core_alpha --run --main Bosatsu/LsExample
& $cli tool test --input_all_subdir test_workspace

& $cli c-runtime install --repo_root . --archive $archive --profile release
New-Item -ItemType Directory -Path native-tests -ErrorAction Stop
& $cli test --name core_alpha --outdir native-tests
& $cli test --name core_alpha
& $cli build --name core_alpha --main_pack Bosatsu/FibBench --exe_out fib_bench.exe
.\fib_bench.exe 10
```

The harness must assert each exit status and expected result. Check for
a directory listing from `LsExample` and the line `fib(10) = 89` from
[FibBench](../../test_workspace/FibBench.bosatsu). Compare suite discovery
across entry points. Include a failing assertion and ensure
it fails the job when unexpected. Check that file, process and parallel
tests executed. Only a documented unavailable capability can skip a specific
operation. Keep the default temporary output path and run again with a warm
cache. Exercise bad download pins, missing compilers and interrupted installs.

Run Bazel in the generated fixture workspaces, using the actual candidate
toolchain. Require successful package and import builds, lock regeneration
and `--check`, reproducible Gazelle output, runtime and private tests,
`ProgTest`, file data and parallel work. Verify the known failing test,
the demo's exit code of 7, and the [shop](../examples/delivery/shop)
consumer's receipt and checkout test. Run without a preinstalled Bosatsu
runtime. Record distinct failures for compiler, installation, runtime and
Bazel stages.

## Implementation issues

Each row represents one PR. The last column lists only direct prerequisites.
Work can begin on W1 and C1 independently. After C4, file and process work
can proceed in parallel. P1 and B5 share the runtime port but use different
build systems. R2 qualifies the standalone distribution independently of B6.
Keep [#1583](https://github.com/johnynek/bosatsu/issues/1583) open until
**both** the release and Bazel paths are complete.

| ID | GitHub issue | Depends on |
| --- | --- | --- |
| W1 | [#2771 Run the JVM compiler and package checks on Windows x64](https://github.com/johnynek/bosatsu/issues/2771) | — |
| W2 | [#2772 Honor private file creation and replacement on Windows in the JVM runtime](https://github.com/johnynek/bosatsu/issues/2772) | W1 |
| W3 | [#2773 Replace Unix-only child fixtures in the workspace process tests](https://github.com/johnynek/bosatsu/issues/2773) | W1 |
| W4 | [#2774 Build and smoke-test a Windows GraalVM CLI artifact](https://github.com/johnynek/bosatsu/issues/2774) | W1 |
| W5 | [#2775 Run the full interpreted test_workspace suite with the Windows JAR and EXE](https://github.com/johnynek/bosatsu/issues/2775) | W2, W3, W4 |
| C1 | [#2776 Build and verify the pinned Windows C dependencies](https://github.com/johnynek/bosatsu/issues/2776) | — |
| C2 | [#2777 Separate POSIX IO from the portable C runtime build](https://github.com/johnynek/bosatsu/issues/2777) | C1 |
| C3 | [#2778 Run GC-safe Prog compute and IO workers on Windows](https://github.com/johnynek/bosatsu/issues/2778) | C2 |
| C4 | [#2779 Implement Windows stream handles, terminal and host IO externals](https://github.com/johnynek/bosatsu/issues/2779) | C3 |
| C5 | [#2780 Implement Windows file handles, metadata and private temporary files in C](https://github.com/johnynek/bosatsu/issues/2780) | C4 |
| C6 | [#2781 Implement Windows directory operations, links and atomic file replacement in C](https://github.com/johnynek/bosatsu/issues/2781) | C5 |
| C7 | [#2782 Support Windows child processes, pipes and status in the C runtime](https://github.com/johnynek/bosatsu/issues/2782) | C4, W3 |
| C8 | [#2783 Preserve bounded capture and process cleanup on Windows in C](https://github.com/johnynek/bosatsu/issues/2783) | C7 |
| P1 | [#2784 Install the Windows C runtime and generate a usable cc_conf.json](https://github.com/johnynek/bosatsu/issues/2784) | W1, C6, C8 |
| P2 | [#2785 Test the Windows package manager end to end on core_alpha](https://github.com/johnynek/bosatsu/issues/2785) | P1, W5 |
| B1 | [#2786 Resolve the pinned Windows JDK and run a Bosatsu Bazel package action](https://github.com/johnynek/bosatsu/issues/2786) | W1 |
| B2 | [#2787 Qualify Windows Bazel workers and compiler outputs](https://github.com/johnynek/bosatsu/issues/2787) | B1 |
| B3 | [#2788 Make Bazel lock pinning and library imports work on Windows](https://github.com/johnynek/bosatsu/issues/2788) | B1 |
| B4 | [#2789 Build libuv and BDWGC from source for Windows Bazel targets](https://github.com/johnynek/bosatsu/issues/2789) | C1, B1 |
| B5 | [#2790 Build and execute bosatsu_binary and bosatsu_test on Windows](https://github.com/johnynek/bosatsu/issues/2790) | B2, B4, C6, C8 |
| B6 | [#2791 Qualify Windows Bazel consumers from imports through Gazelle](https://github.com/johnynek/bosatsu/issues/2791) | B3, B5 |
| R1 | [#2792 Provide a Windows launcher for a versioned Bosatsu executable](https://github.com/johnynek/bosatsu/issues/2792) | W4 |
| R2 | [#2793 Stage, test and publish the Windows x64 release assets](https://github.com/johnynek/bosatsu/issues/2793) | P2, R1 |
