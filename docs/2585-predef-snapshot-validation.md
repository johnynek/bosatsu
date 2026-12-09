# Issue #2585 snapshot validation

This report records the unchanged-source baseline before introducing snapshot generation. Later implementation steps can append post-change build, freshness, distribution, and startup results here.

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
