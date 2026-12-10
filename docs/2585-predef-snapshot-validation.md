# Issue #2585 snapshot validation

This report records the unchanged-source baseline and the post-change build, freshness, distribution, and startup results for issue #2585.

## Baseline environment and revision

The baseline was built at `92fa69f223200287b45fcb6ffb74d264012d06a9`. At that point the compiler and build files matched `origin/main` at `b8e8556706f59633368d64cc737ea5fcb55efd16`; the branch contained only the canonical JSON and rendered Markdown implementation plan files.

```text
OS: Debian GNU/Linux 12 (bookworm), Linux x86_64
JDK: OpenJDK 17.0.21, Temurin 17.0.21+9
sbt: 2.1.2 (runner 1.13.1)
Scala: 3.8.2
Processors visible: 10
Memory visible: 31 GiB
```

## Warm-cache startup fixture

The fixture is independent of repository packages and exercises the normal file-based compiler entry point, which inserts the compiler Predef. A dedicated cache was populated once before collecting measurements. Each measured `./bosatsuj` invocation starts a separate Java process and uses that same warm cache.

```bosatsu
package Baseline

def identity(value): value
```

Commands used to create the fixture and populate the dedicated cache:

```sh
mkdir -p /tmp/2585-predef-baseline
python3 -c 'from pathlib import Path; Path("/tmp/2585-predef-baseline/Fixture.bosatsu").write_text("package Baseline\n\ndef identity(value): value\n", encoding="utf-8")'
./bosatsuj tool check --input /tmp/2585-predef-baseline/Fixture.bosatsu --cache_dir /tmp/2585-predef-baseline/cache --color none
```

The cache-population command exited successfully with no output. Each of the following three measured runs used the same exact command in a fresh process:

```sh
TIMEFORMAT='wall=%3R user=%3U sys=%3S'; time ./bosatsuj tool check --input /tmp/2585-predef-baseline/Fixture.bosatsu --cache_dir /tmp/2585-predef-baseline/cache --color none
```

Measured shell `time` output:

```text
run 1: wall=4.460 user=13.011 sys=0.543
run 2: wall=4.326 user=12.895 sys=0.495
run 3: wall=4.394 user=13.257 sys=0.488
```

These are whole-process times, including JVM startup. They are a local fixture baseline and are not directly comparable to the issue's `test_workspace` profile samples.

## Distribution sizes

Both artifacts were produced from the unchanged source tree using the normal sbt tasks:

```sh
sbt "cli/assembly"
sbt "cliJSJS/fullOptJS"
```

Artifact sizes:

```text
JVM assembly: 60,509,017 bytes
  target/out/jvm/scala-3.8.2/compiler-cli/bosatsu-cli-assembly-0.0.69+128-92fa69f2-SNAPSHOT.jar

Scala.js full optimization output: 23,372,600 bytes
  target/out/sjs1/scala-3.8.2/compiler-clijs/compiler-clijs-opt/main.js
Scala.js output directory total: 23,372,660 bytes
```

## Bootstrap generation smoke check

The step-1 bootstrap project compiled 230 sources with strict warnings and explicit nulls, then generated the snapshot with the requested task. The generated managed source is outside the bootstrap source roots and is not tracked by Git.

```sh
sbt "predefBootstrap/compile"
sbt "predefBootstrap/generatePredef"
sbt "coreJVM/Test/compile"
sbt "coreJS/compile"
```

All four commands succeeded. Both core platforms compiled the generated source; the bootstrap full classpath contained the bootstrap product and its direct `baseJVM`, `protoJVM`, and `intdecideJVM` dependencies, with no core product. The production core classpath contained no bootstrap product.

The generated source uses Emit followed by TypeCheckOnly, with seven separate hex literals for each mode:

```text
Emit payload: 48,027 bytes; 96,054 hex characters; 7 chunks
TypeCheckOnly payload: 54,036 bytes; 108,072 hex characters; 7 chunks
Maximum literal length: 16,000 ASCII characters
Generated Scala source: 204,458 bytes
SHA-256: c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454
```

A second independent `sbt "predefBootstrap/generatePredef"` invocation produced the same complete-file SHA-256 and left the file's nanosecond modification time unchanged (`1796843168468611175`). These checks establish deterministic generation and unchanged-output preservation for this source/compiler revision. Step 4's lifecycle results are recorded below; the remaining distribution and startup assessment is carried by step 5.

## Automatic build-lifecycle validation (step 4)

The lifecycle checks were run against implementation revision `7c82b3c0c97358122399f7ed88aaffd3998bbc60`, with sbt 2.1.2's normal task caching enabled. The environment remained Debian 12, Temurin OpenJDK 17.0.21+9, and Scala 3.8.2. No ordinary compilation command below invoked `predefBootstrap/generatePredef` manually.

### Clean JVM and Scala.js-only builds

The clean JVM check removed both production platform outputs and bootstrap outputs before requesting only the ordinary JVM compile. It generated the managed source and compiled 230 bootstrap sources followed by 230 core JVM sources:

```sh
sbt "coreJVM/clean; coreJS/clean; predefBootstrap/clean; coreJVM/compile"
```

```text
[info] [predefBootstrap] compiling 230 Scala sources
[info] [predefBootstrap] done compiling
[info] [coreJVM] compiling 230 Scala sources
[info] [coreJVM] done compiling
[success] elapsed time: 212 s (0:03:32.0), cache 71%, 19 remote cache hits, 4 disk cache hits, 9 onsite tasks
```

The separate Scala.js-only check again removed both production platform outputs and bootstrap outputs, then requested only `coreJS/compile`:

```sh
sbt "coreJVM/clean; coreJS/clean; predefBootstrap/clean; coreJS/compile"
```

```text
[info] [predefBootstrap] compiling 230 Scala sources
[info] [predefBootstrap] done compiling
[info] [coreJS] compiling 230 Scala sources
[info] [coreJS] done compiling
[success] elapsed time: 224 s (0:03:44.0), cache 83%, 12 disk cache hits, 33 remote cache hits, 9 onsite tasks
```

After the JS-only build, `target/out/jvm/scala-3.8.2/compiler-core/classes` was absent, while the Scala.js core classes and the shared snapshot were present. The classpath inspection commands were:

```text
sbt shell> show coreJVM / Compile / fullClasspath
sbt "show coreJS / Compile / fullClasspath"
```

The JVM classpath contained the core, base, proto, and intdecide products plus libraries, but no `predef-bootstrap` entry. The JS-only classpath contained the corresponding Scala.js products and libraries, with no `predef-bootstrap` entry.

### Unchanged and missing-output builds

The generated file was 204,458 bytes with SHA-256 `c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454` and `mtime_ns=1796845287130587686`. An unchanged ordinary compile left both the complete file hash and modification time unchanged:

```sh
sbt "coreJS/compile"
```

```text
[success] elapsed time: 7 s, cache 100%, 22 disk cache hits, 32 remote cache hits
before: bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796845287130587686
after:  bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796845287130587686
```

Then only the generated source was removed, leaving all other build outputs in place. Ordinary compilation recreated the exact file even though the core compile products were served from sbt's cache:

```sh
rm target/out/jvm/scala-3.8.2/predef-bootstrap/predef-snapshot/PrecompiledPredefData.scala
sbt "coreJS/compile"
```

```text
snapshot deleted
[success] elapsed time: 7 s, cache 100%, 22 disk cache hits, 32 remote cache hits
recreated=True; bytes=204458; sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454; mtime_ns=1796845434946590808
```

### Predef and compiler edit/revert freshness

For the Predef-only probe, the temporary source edit added one exported constant. The export and definition were both restored after the ordinary builds:

```diff
  xor,
+ snapshot_probe_2585,
)
...
+def snapshot_probe_2585() -> Int:
+  2585
```

The separate-invocation edit and restore each used `sbt "coreJS/compile"`. The first build completed in 227 seconds (cache 92%, 18 disk hits, 32 remote hits, 4 onsite tasks); after restoring the source, the build completed in 11 seconds (cache 100%, 22 disk hits, 32 remote hits). The generated output changed and then returned to its original bytes:

```text
baseline:          bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796845434946590808
Predef edit:       bytes=205010 sha256=25732c2b969d6272b6a4dea23fe9b31995615e619a6f14d4ca3df120c7911bc9 mtime_ns=1796845718394092444
Predef restored:   bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796845831754094838
restored source:   bytes=27826 sha256=678732b7842a98d2f868bd7daa8f70773cd545e7bd88fb6230224bd596c34315
```

The compiler-only probe changed serialization order in `ProtoConverter.packageToProto`; it reversed external-definition traversal. The exact temporary source change was:

```diff
-        exdefs <- cpack.externalDefs.traverse { nm =>
+        exdefs <- cpack.externalDefs.reverse.traverse { nm =>
```

The edited ordinary compile recompiled one bootstrap source and two Scala.js core sources, then succeeded in 51 seconds (cache 94%, 19 disk hits, 32 remote hits, 3 onsite tasks). After restoring `ProtoConverter.scala`, `coreJS/compile` succeeded in 11 seconds (cache 100%, 22 disk hits, 32 remote hits). The compiler-only output changed despite retaining the same source length, and restoration recovered the original serialization:

```text
baseline:                  bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454
externalDefs reversed:     bytes=204458 sha256=c450a4941fa7ccec2bc88a659bf2daf73b0c68b2428d12f47fde7bab98945f41 mtime_ns=1796845886178095988
ProtoConverter restored:   bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796845919286096687
```

Both edit/revert sequences were then repeated while one interactive sbt 2.1.2 process remained open. Each edit and each restoration was followed by ordinary `coreJS/compile`; cached compiler products were reused, while the generated source reflected the changed inputs and returned to the exact baseline after restoration:

```text
same-session Predef edit:      bytes=205010 sha256=25732c2b969d6272b6a4dea23fe9b31995615e619a6f14d4ca3df120c7911bc9 mtime_ns=1796846003062098456
same-session Predef restored:  bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796846040918099256
same-session compiler edit:    bytes=204458 sha256=c450a4941fa7ccec2bc88a659bf2daf73b0c68b2428d12f47fde7bab98945f41 mtime_ns=1796846077594100030
same-session compiler restore: bytes=204458 sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454 mtime_ns=1796846116422100850
```

### Combined task graph and generation failure

To count generator processes without changing final code, a temporary `println("2585_GENERATOR_INVOCATION")` was added at the beginning of `GeneratePredef.main`. In one sbt shell, the combined task command was:

```text
all coreJVM/compile coreJS/compile
```

The command succeeded in 11 seconds (cache 96%, 24 disk hits, 34 remote hits, 2 onsite tasks), and printed `2585_GENERATOR_INVOCATION` exactly once. The marker was removed immediately afterward.

For the failure probe, `snapshotHex` was temporarily changed to throw on TypeCheckOnly. Since `main` obtains Emit first and writes only after both snapshots return, this forces the second mode to fail while a prior valid output exists:

```scala
if (mode == CompileOptions.Mode.TypeCheckOnly)
  throw new IllegalStateException("step-4 probe second-mode failure")
```

In the same sbt shell, both dependent packaging commands failed at `predefBootstrap / generatePredef` with exit code 1 and the probe exception:

```text
coreJVM/packageBin -> failed: step-4 probe second-mode failure
coreJS/packageBin  -> failed: step-4 probe second-mode failure
[error] (predefBootstrap / generatePredef) Predef snapshot generation failed with exit code 1
```

After both failures, the previous output still existed with its original 204,458 bytes, SHA-256 `c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454`, and unchanged `mtime_ns=1796846116422100850`. Restoring the generator source made both `coreJVM/packageBin` and `coreJS/packageBin` succeed (10 and 9 seconds respectively).

### Standalone generation without production decoding

The production decoder was temporarily changed so `PrecompiledPredef.load` throws before reading the bundled data. With the generated source removed, the standalone bootstrap task succeeded and recreated it without compiling or invoking the production decoder:

```sh
rm target/out/jvm/scala-3.8.2/predef-bootstrap/predef-snapshot/PrecompiledPredefData.scala
# temporary probe: PrecompiledPredef.load throws "production decoder disabled for no-output probe"
sbt> predefBootstrap/generatePredef
```

```text
[success] elapsed time: 6 s, cache 100%, 12 disk cache hits, 14 remote cache hits
recreated=True; bytes=204458; sha256=c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454; mtime_ns=1796846555589584180
```

The production decoder probe was restored before running tests.

### Classpaths, packages, and selected helper implementation

After recovery, `coreJVM/packageBin` and `coreJS/packageBin` both succeeded. The packaged artifacts were:

```text
JVM: target/out/jvm/scala-3.8.2/compiler-core/compiler-core_3-0.0.69+131-7c82b3c0-SNAPSHOT.jar
     SHA-256 03878e637f0aaf29414c6b9593e5a54f7a4ea67e0f663a3461ab1a1f22ad5921; 15,122,625 bytes
JS:  target/out/sjs1/scala-3.8.2/compiler-core/compiler-core_sjs1_3-0.0.69+131-7c82b3c0-SNAPSHOT.jar
     SHA-256 08104dc9401c79ba31340c288634a401de41d0bff9f5782135c82ca06a78de33; 24,205,055 bytes
```

These commands inspected the packaged entries:

```sh
jar tf target/out/jvm/scala-3.8.2/compiler-core/compiler-core_3-0.0.69+131-7c82b3c0-SNAPSHOT.jar | rg 'PrecompiledPredef|GeneratePredef'
jar tf target/out/sjs1/scala-3.8.2/compiler-core/compiler-core_sjs1_3-0.0.69+131-7c82b3c0-SNAPSHOT.jar | rg 'PrecompiledPredef|GeneratePredef'
```

They showed the production decoder and generated data in both packages. Neither package contained `GeneratePredef`:

```text
JVM entries: dev/bosatsu/PrecompiledPredef$.class, PrecompiledPredef.class,
             PrecompiledPredefData$.class, PrecompiledPredefData.class
JS entries:  PrecompiledPredef$.class/.sjsir, PrecompiledPredef.class/.sjsir,
             PrecompiledPredefData$.class/.sjsir, PrecompiledPredefData.class/.sjsir
```

`show coreJVM / Compile / fullClasspath` contained the JVM core, base, proto, and intdecide products plus libraries, but no `predef-bootstrap` entry. The earlier JS-only classpath inspection had the same result for Scala.js products.

Because the bootstrap helper intentionally has the same class name as the production helper, bytecode was inspected as well:

```sh
javap -classpath target/out/jvm/scala-3.8.2/compiler-core/compiler-core_3-0.0.69+131-7c82b3c0-SNAPSHOT.jar -c -p 'dev.bosatsu.PrecompiledPredef$' | rg -n 'load|PrecompiledPredefData|predefInferredForMode|ProtoConverter'
javap -classpath target/out/jvm/scala-3.8.2/predef-bootstrap/classes -c -p 'dev.bosatsu.PrecompiledPredef$' | rg -n 'load|predefInferredForMode|PackageMap|toCompiled'
```

The packaged production helper selects `PrecompiledPredefData.emit` / `typeCheckOnly`, calls `decode`, and reaches `ProtoConverter`; it has no call to `PackageMap.predefInferredForMode`. The build-only helper calls `PackageMap.predefInferredForMode` and `Package.toCompiled`. This confirms the packaged class is the snapshot decoder, while the source-backed helper remains isolated to the bootstrap project.

### Focused freshness tests and final probe state

With the Predef, compiler, decoder, and generator probe edits all restored, both platform freshness suites passed:

```text
coreJVM/testOnly dev.bosatsu.PrecompiledPredefTest
passed: total 1, failed 0, errors 0, passed 1, cached 0
[success] elapsed time: 88 s (0:01:28.0), cache 90%, 17 disk cache hits, 19 remote cache hits, 4 onsite tasks

coreJS/testOnly dev.bosatsu.PrecompiledPredefTest
passed: total 1, failed 0, errors 0, passed 1, cached 0
[success] elapsed time: 110 s (0:01:50.0), cache 93%, 23 disk cache hits, 35 remote cache hits, 4 onsite tasks
```

The final generated source again matched the baseline 204,458-byte SHA-256 `c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454`. No temporary probe source changes or generated sources are tracked; the generated Scala remains under `target`.

## Supported distributions and startup assessment (step 5)

### Revision and environment

Implementation and distribution checks used Git HEAD `6f467b6c43b8d7ef8872cd981cd827f8e99ec0b3`. The production sources were unchanged from that revision during these checks; this step added the coverage-reporting settings described below. The generated snapshot source remained under `target` and was not tracked.

```text
OS: Debian GNU/Linux 12 (bookworm), Linux x86_64
JDK for sbt and JVM CLI: Temurin OpenJDK 17.0.21+9
sbt: 2.1.2
Scala: 3.8.2
Node: v24.22.3
Python: 3.11.2
GCC: 12.2.0
CMake and pkg-config: available
Native Image: GraalVM CE 23.0.2+7, provisioned by the sbt task
```

### JVM suites and coverage

The JVM suite command passed on retry: 3 intdecide tests, 177 core tests, and 21 CLI tests. An earlier invocation stopped at randomized `RingOptLaws.unConstMult` after 325 cases (seed `0z9X21evBtwPa2tOkpVlAg2Dz6scQgFlxo5kBdrzHaA=`); `RingOptLaws.scala` and `RingOpt.scala` were unchanged from the pre-step checkout. A later full run of the same command passed all suites.

```sh
sbt "intdecideJVM/test; coreJVM/test; cli/test"
```

The exact coverage entry point then passed all three suites and produced reports:

```sh
sbt "coverage; clean; intdecideJVM/test; coreJVM/test; cli/test; coverageReport"
```

```text
intdecideJVM: 3/3 tests passed
coreJVM: 177/177 tests passed
cli: 21/21 tests passed
core coverage: 88.13% statements, 84.45% branches
command exit: 0
```

An earlier coverage run failed in randomized `TypeTest.hoistQuantifiersCovariantDeep` (seed `hliBW707we3-6AeZZnjYbtF_ZWhd0I3yLbNIU-jwCpI=`); `TypeTest.scala` was unchanged. Re-running the exact coverage command passed. The initial coverage report also exposed that scoverage could not resolve the generated source beneath `predefBootstrap/target`. `build.sbt` now disables duplicate coverage instrumentation for the private bootstrap project and adds the generated snapshot directory to `coreJVM / Compile / sourceDirectories`, which gives the reporter the needed source root. The final full coverage sequence above passed with those settings.

The configured `scripts/test_basic.sh` gate is run separately by MergeXO after the plan's implementable steps; this validation step did not run or wait for that gate.

### JVM CLI and Python backend

The existing CLI acceptance script passed, including its worker/library acceptance check and 7,023 workspace tests:

```sh
./test_cli.sh
```

The Python transpilation and unit test commands from CI passed; unittest reported 80 tests:

```sh
./bosatsuj tool transpile --input_dir test_workspace/ --input test_workspace/Bosatsu/IO/Error.bosatsu --input test_workspace/Bosatsu/Collection/Array.bosatsu --input test_workspace/Bosatsu/IO/Core.bosatsu --input test_workspace/Bosatsu/IO/Bytes.bosatsu --input test_workspace/Bosatsu/IO/Std.bosatsu python --outdir pyout --externals test_workspace/Prog.bosatsu_externals --evaluators test_workspace/Prog.bosatsu_eval
PYTHONPATH=$PYTHONPATH:$(pwd)/test_workspace:$(pwd)/pyout python3 -m unittest discover pyout -v --pattern "*.py"
```

```text
Ran 80 tests in 0.016s
OK
```

### Scala.js, browser link, and Node CLI

The shared Scala.js freshness and runtime suites passed. `coreJS` passed 166 tests and `jsapiJS` passed 1; the `intdecideJS` test task also passed. The UI suite passed 2 tests, and its full browser link completed successfully. The optimized Node CLI link also succeeded:

```sh
sbt "intdecideJS/test; coreJS/test; jsapiJS/test"
sbt "jsuiJS/test"
sbt "jsuiJS/fullLinkJS"
sbt "cliJSJS/fullOptJS"
```

Node runtime and build checks used the linked CLI and the CI workspace inputs:

```sh
./bosatsu_node tool test --input_dir test_workspace/ --input test_workspace/Bosatsu/IO/Error.bosatsu --input test_workspace/Bosatsu/Collection/Array.bosatsu --input test_workspace/Bosatsu/IO/Core.bosatsu --input test_workspace/Bosatsu/IO/Bytes.bosatsu --input test_workspace/Bosatsu/IO/Std.bosatsu
./bosatsu_node fetch
./bosatsu_node eval --repo_root . --name core_alpha --main Bosatsu/IO/CreateModeMain --run
./bosatsu_node tool eval --run --main Bosatsu/IO/CreateModeMain --input_all_subdir test_workspace
./bosatsu_node test --outdir node_out_lib
./bosatsu_node test
./bosatsu_node build --main_pack Bosatsu/FibBench --exe_out fib_bench_node --cc_flag=-O0 --cc_lib=-lm
./fib_bench_node 10
```

The explicit workspace test passed 7,023 tests; `fetch` reported zero objects. Both library and tool `CreateModeMain` evaluations printed `create_mode_test:ok`. After installing the C runtime required by `test`, each Node test command passed 7,064 tests. The Node build succeeded and `fib_bench_node 10` printed `fib(10) = 89`.

### GraalVM native image

The configured native image command downloaded and used the repository-pinned GraalVM CE 23.0.2 toolchain with two native-image threads. It completed successfully in 337 seconds and created the 127 MB executable at `target/out/jvm/scala-3.8.2/compiler-cli/native-image/bosatsu-cli`. Running the CI workspace command with that binary passed all 7,023 tests:

```sh
BOSATSU_NATIVE_IMAGE_THREADS=2 sbt "cli/nativeImage"
cp target/out/jvm/scala-3.8.2/compiler-cli/native-image/bosatsu-cli bosatsu
./bosatsu tool test --input_dir test_workspace/ --input test_workspace/Bosatsu/IO/Error.bosatsu --input test_workspace/Bosatsu/Collection/Array.bosatsu --input test_workspace/Bosatsu/IO/Core.bosatsu --input test_workspace/Bosatsu/IO/Bytes.bosatsu --input test_workspace/Bosatsu/IO/Std.bosatsu
```

The temporary native executable copy was removed after the check; the repository's tracked `bosatsu` launcher was restored.

### C emitted-package and workspace integration

The C compiler, CMake, pkg-config, and Node prerequisites were available. The CI C runtime archive was built from `c_runtime`, hashed as `98299ded0a4502e188e88c17bb4c23c5742277f7475a12ce4fc99069521d5fdf`, and used to stamp the JVM assembly. The vendored runtime installed successfully with CI flags `CFLAGS="-O1 -g"` and `CPPFLAGS="-DBSTS_CI=1"`; the CI environment validator passed.

```sh
C_RUNTIME_ARCHIVE=/tmp/mergexo-worker-scratch/tmp/2585-bosatsu-c-runtime-6f467b6c.tar.gz
tar -czf "$C_RUNTIME_ARCHIVE" c_runtime
sha256sum "$C_RUNTIME_ARCHIVE"
BOSATSU_C_RUNTIME_HASH=sha256:98299ded0a4502e188e88c17bb4c23c5742277f7475a12ce4fc99069521d5fdf sbt "cli/assembly"
CFLAGS="-O1 -g" CPPFLAGS="-DBSTS_CI=1" ./bosatsuj c-runtime install --repo_root . --archive "$C_RUNTIME_ARCHIVE" --git_sha 6f467b6c43b8d7ef8872cd981cd827f8e99ec0b3 --profile release
python3 scripts/c_runtime_ci_env.py --sha 6f467b6c43b8d7ef8872cd981cd827f8e99ec0b3 --validate-vendored-libuv --require-cflag=-DBSTS_CI=1
```

The C emitted-package checks and workspace tests passed:

```sh
python3 scripts/test_emit_c.py --jar target/out/jvm/scala-3.8.2/compiler-cli/bosatsu-cli-assembly-0.0.69+132-6f467b6c+20261209-2155-SNAPSHOT.jar --cc-conf .bosatsuc/6f467b6c43b8d7ef8872cd981cd827f8e99ec0b3/cc_conf.json
python3 scripts/emit_c_tests.py --jar target/out/jvm/scala-3.8.2/compiler-cli/bosatsu-cli-assembly-0.0.69+132-6f467b6c+20261209-2155-SNAPSHOT.jar --cc-conf .bosatsuc/6f467b6c43b8d7ef8872cd981cd827f8e99ec0b3/cc_conf.json --out-dir c_out --src-dir test_workspace --src test_workspace/Bosatsu/IO/Error.bosatsu --src test_workspace/Bosatsu/Collection/Array.bosatsu --src test_workspace/Bosatsu/IO/Core.bosatsu --src test_workspace/Bosatsu/IO/Bytes.bosatsu --src test_workspace/Bosatsu/IO/Std.bosatsu --cc-flag=-O0 --cc-lib=-lm
```

`test_emit_c.py` exited successfully, including the authenticated embedded-Predef native test. `emit_c_tests.py` passed all 7,023 workspace tests. The JVM CLI's C backend also passed 7,064 tests with and without an explicit output directory. Both C build forms succeeded; each produced `fib(10) = 89`:

```sh
./bosatsuj fetch
./bosatsuj test --outdir c_out_lib --cc_flag=-O0 --cc_lib=-lm
./bosatsuj test --cc_flag=-O0 --cc_lib=-lm
./bosatsuj build --outdir c_out_build --main_pack Bosatsu/FibBench --exe_out fib_bench --cc_flag=-O0 --cc_lib=-lm
./c_out_build/fib_bench 10
./bosatsuj build --main_pack Bosatsu/FibBench --exe_out fib_bench_no_outdir --cc_flag=-O0 --cc_lib=-lm
./fib_bench_no_outdir 10
```

The archive itself was generated in the worker's temporary directory. The C runtime build and emitted-package outputs were validation artifacts and are not part of the PR.

### Snapshot and distribution sizes

The generated source was byte-identical to the lifecycle result recorded above. It contains seven chunks per mode; the JVM and optimized Node CLI distributions embed the generated strings without runtime resource lookup:

```text
Emit raw payload:                    48,027 bytes
TypeCheckOnly raw payload:           54,036 bytes
Generated PrecompiledPredefData.scala: 204,458 bytes
Generated source SHA-256:            c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454
```

The artifacts were built on the implementation tree and compared with the unchanged-source baseline sizes above:

| Artifact | Baseline | Implementation | Change |
|---|---:|---:|---:|
| JVM CLI assembly | 60,509,017 bytes | 60,591,248 bytes | +82,231 bytes (+0.14%) |
| Optimized Scala.js CLI `main.js` | 23,372,600 bytes | 23,578,427 bytes | +205,827 bytes (+0.88%) |

The implementation JVM assembly was `bosatsu-cli-assembly-0.0.69+132-6f467b6c+20261209-2155-SNAPSHOT.jar`, SHA-256 `75ee460d42cb7c0ec9d644cce1a3520c0460ff5dd8719d97079812f21175b915`. The linked JavaScript was `target/out/sjs1/scala-3.8.2/compiler-clijs/compiler-clijs-opt/main.js`, SHA-256 `faeee784a3ac2e8dea9b23c14c75692a1ebc67c150b00bb7f4d579e2067e2a57`. Baseline and implementation artifact builds have different source revisions and build metadata, so the size deltas include all intervening build changes as well as the Predef snapshot.

### Fresh-process warm-cache startup

The same self-contained fixture and command as the baseline section were used. A dedicated post-change cache was populated once, then the command was measured in three separate `bosatsuj` processes with the same JDK and shell `time` format:

```sh
mkdir -p /tmp/2585-predef-after
python3 -c 'from pathlib import Path; Path("/tmp/2585-predef-after/Fixture.bosatsu").write_text("package Baseline\n\ndef identity(value): value\n", encoding="utf-8")'
./bosatsuj tool check --input /tmp/2585-predef-after/Fixture.bosatsu --cache_dir /tmp/2585-predef-after/cache --color none
TIMEFORMAT='wall=%3R user=%3U sys=%3S'; time ./bosatsuj tool check --input /tmp/2585-predef-after/Fixture.bosatsu --cache_dir /tmp/2585-predef-after/cache --color none
```

```text
Post-change run 1: wall=2.533 user=6.450 sys=0.360
Post-change run 2: wall=2.474 user=6.257 sys=0.316
Post-change run 3: wall=2.460 user=6.174 sys=0.359
```

The baseline in this report was wall `4.460 / 4.326 / 4.394` seconds, user `13.011 / 12.895 / 13.257` seconds, and system `0.543 / 0.495 / 0.488` seconds. Means are wall `4.393 -> 2.489` seconds, user `13.054 -> 6.294` seconds, and system `0.509 -> 0.345` seconds. This is a local whole-process comparison, including JVM startup; it is not a fixed speedup claim.

With ordinary workspace dependencies available, this check passed after one cache-population run:

```sh
./bosatsuj tool check --input_all_subdir test_workspace --cache_dir /tmp/2585-predef-after/test-workspace-cache --color none
TIMEFORMAT='wall=%3R user=%3U sys=%3S'; time ./bosatsuj tool check --input_all_subdir test_workspace --cache_dir /tmp/2585-predef-after/test-workspace-cache --color none
```

Three fresh processes measured wall `3.209 / 3.153 / 3.148` seconds, user `12.143 / 12.023 / 12.116` seconds, and system `0.515 / 0.537 / 0.477` seconds. The issue reports approximately 3.8 seconds for a warm `check test_workspace`, but did not record equivalent per-process CPU data; this measurement is a scale comparison, not a controlled before/after result.

No post-change CPU profile was collected. The source-compilation conclusion is established structurally by the existing compiled-handle path: the packaged `PrecompiledPredef` selects generated mode data and calls the protobuf decoder, with no call to `PackageMap.predefInferredForMode`; the bytecode and classpath inspection are recorded in the preceding section. The explicit source-inference helper remains in the private bootstrap and the normal source-unit cache path remains separate.

## PR build review follow-up

These checks use candidate `3db981a7e9ff5c563110d75f0fa3b566a8362583` plus the build changes in this section, with the same Temurin 17.0.21, sbt 2.1.2, and Scala 3.8.2 toolchain. They supersede the original fresh-JVM requirement and the coverage source-directory workaround described above.

`generatePredef` now uses `Compile / runner` with the bootstrap's current full classpath. Bootstrap main sources extend its ordinary unmanaged sources with `coreJVM / Compile / unmanagedSources`, excluding only the production decoder by repository path. Each core source-generator wrapper copies the successful shared output into its own `Compile / sourceManaged / "predef"` directory, preserving its modification time. The extra `coreJVM / Compile / sourceDirectories` entry is removed. Generation and copying remain uncached; reliable task-result caching remains a follow-up, as suggested in the review. The accepted duplicate bootstrap compilation remains.

Before editing `build.sbt`, `sbt -batch "predefBootstrap/generatePredef"` produced a 204,458-byte source file with SHA-256 `c39ae52e38f6a0682e975c0ead87b0c560c3bc3dad0c320fd885f03f7ccd6454`. The in-process runner and both platform-local copies produced exactly the same bytes.

The focused JVM and Scala.js freshness suites both passed:

```sh
sbt -batch "all coreJVM/compile coreJS/compile" \
  "coreJVM/testOnly dev.bosatsu.PrecompiledPredefTest" \
  "coreJS/testOnly dev.bosatsu.PrecompiledPredefTest"
```

With normal sbt 2 caching enabled, one further sbt invocation ran these ordinary builds with the same temporary edits described in the lifecycle section above:

| Same-session check | Result |
|---|---|
| No-edit combined JVM/JS compilation | One generator invocation; all three files retained their bytes and nanosecond modification times |
| Add exported `snapshot_probe_2585`, then `coreJS/compile` | Snapshot and JS copy changed to SHA-256 `25732c2b969d6272b6a4dea23fe9b31995615e619a6f14d4ca3df120c7911bc9` |
| Restore Predef, then `coreJS/compile` | Both returned to the original SHA-256 |
| Reverse external traversal in `ProtoConverter`, then `coreJS/compile` | Snapshot and JS copy changed to SHA-256 `c450a4941fa7ccec2bc88a659bf2daf73b0c68b2428d12f47fde7bab98945f41` |
| Restore compiler, then `coreJS/compile` | Both returned to the original SHA-256 |
| Delete the shared output and both managed copies, then combined JVM/JS compilation | All three were recreated with the original bytes; one generator invocation |

`show coreJVM/Compile/unmanagedSources` and `show predefBootstrap/Compile/unmanagedSources` returned 229 and 230 files respectively. Set comparison confirmed that bootstrap takes exactly core's list minus its production decoder, plus the two bootstrap-local sources. `show coreJVM/Compile/managedSources` and its Scala.js equivalent each returned only that platform's `compiler-core/src_managed/main/predef/PrecompiledPredefData.scala`. `show coreJVM/Compile/sourceDirectories` contained the ordinary managed root and no bootstrap snapshot directory.

A temporary TypeCheckOnly exception (`2585 feedback second-mode failure`) made both `sbt -batch "coreJVM/packageBin"` and `sbt -batch "coreJS/packageBin"` exit unsuccessfully through `predefBootstrap / generatePredef`. The earlier shared output and both platform copies retained their bytes and timestamps. Restoring the generator made `sbt -batch "all coreJVM/packageBin coreJS/packageBin"` succeed. Both resulting jars contain `PrecompiledPredefData` and omit `GeneratePredef`. All temporary source edits were restored before running the required tests.

The configured required command, `scripts/test_basic.sh`, exited 0: all 21 CLI suites and all 177 core suites passed, with no cached suite results. The core phase took 695 seconds with the script's serialized-suite setting.

The full coverage entry point also exited 0, with the same serialized core-suite setting used by the required gate:

```sh
sbt -batch "set coreJVM / Test / parallelExecution := false" \
  "coverage; clean; intdecideJVM/testOnly * -- --log=failure; coreJVM/testOnly * -- --log=failure; cli/testOnly * -- --log=failure; coverageReport"
```

All 3 intdecide, 177 core, and 21 CLI suites passed. The core Cobertura, XML, and HTML reports completed using the ordinary managed-source directory, without the bootstrap source-directory workaround. Core coverage was 88.09% statements and 84.38% branches. The clean coverage build's generated source still matched the saved forked-generator output byte-for-byte. `git diff --check` passed.
