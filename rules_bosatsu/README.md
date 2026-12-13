# rules_bosatsu

Hermetic Bazel rules for Bosatsu. This module is being built in stages; see
the [design and tracker](../docs/design/hermetic-bazel-rules.md). Stage 1, the
JVM compiler toolchain, is in place. `bosatsu_packages`, the C runtime,
`bosatsu_test`, `bosatsu_binary` and `bosatsu_import` come next.

## Selecting the compiler

```starlark
# MODULE.bazel
bazel_dep(name = "rules_bosatsu", version = "<rules release>")

bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
bosatsu.toolchain(version = "0.0.71")
use_repo(bosatsu, "bosatsu_toolchains")
register_toolchains("@bosatsu_toolchains//:compiler")
```

`version` selects a release from [the catalog](private/catalog.bzl). The
catalog pins the release's `bosatsu-toolchain.json` by SHA-256, and the
verified manifest pins `bosatsu.jar`. The core library and C runtime that the
manifest also lists are not fetched for compiler-only builds.

A jar from an earlier CI step, with no release manifest:

```starlark
bosatsu.toolchain(
    compiler_jar = "//ci/artifacts:bosatsu.jar",  # or compiler_jar_path = "/abs/path"
    compiler_sha256 = "<64 hex digits>",
)
```

An unreleased toolchain handed off with its manifest:

```starlark
bosatsu.toolchain(
    release_manifest = "//ci/artifacts:bosatsu-toolchain.json",
    manifest_sha256 = "<64 hex digits>",
    compiler_jar = "//ci/artifacts:bosatsu.jar",
)
```

`version` can also be combined with `release_manifest` and `compiler_jar` (or
their `_path` forms) to supply pre-provisioned copies of a catalog release.
Every explicit pin must agree with the catalog and the manifest. Only the root
module's tag is used.

## Verification

Downloads go through Bazel's downloader with the expected SHA-256. Local files
are watched and then copied and hashed in a single read by
[`HashCopy.java`](private/HashCopy.java), which runs on the rules_java JDK 17
pinned for the host. Local files never pass through the downloader or the
repository cache, so a missing or replaced file fails resolution and names the
file, the expected digest and the actual digest.

With a release manifest, Starlark reads only its schema version and the
compiler pin. Once the jar matches that pin, the repository rule runs the jar's
own `tool verify-toolchain` on the manifest, so the whole manifest is checked
by the compiler's reader at fetch time. This costs one JVM start per fetch.

The compiler runs on a pinned JDK 17 for the execution platform (Linux or
macOS, x86_64 or aarch64), not on the JDK chosen by
`--tool_java_runtime_version`. Bazel 9.2.0 defaults that flag to
`remotejdk_11`, and the jar needs Java 17.

## Running the compiler from a rule

Rules declare `@rules_bosatsu//:compiler_toolchain_type` and use
[`private/actions.bzl`](private/actions.bzl). `run_bosatsu_tool` runs
`java -jar bosatsu.jar tool bazel-worker @params` with the operation and its
arguments in a multiline params file, so the action works both one-shot and
as a persistent JSON worker.

## Testing

```sh
sbt "cli/assembly"
python3 scripts/test_bazel_rules.py --jar "$(ls -1t target/out/jvm/scala-*/compiler-cli/bosatsu-cli-assembly-*.jar | head -n 1)"
```

The script builds throwaway workspaces with `bazel --ignore_all_rc_files`.
It needs network access for its first build and runs every later build with
`--repository_disable_download`.
