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

A second independent `sbt "predefBootstrap/generatePredef"` invocation produced the same complete-file SHA-256 and left the file's nanosecond modification time unchanged (`1796843168468611175`). These checks establish deterministic generation and unchanged-output preservation for this source/compiler revision. The later build-validation step should extend this report with Predef/compiler edit freshness checks, and the distribution step should add post-change artifact and startup measurements.
