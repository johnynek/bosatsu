# rules_bosatsu

Hermetic Bazel rules for Bosatsu. This module is being built in stages; see
the [design and tracker](../docs/design/hermetic-bazel-rules.md). The JVM
compiler toolchain (stage 1), package compilation with `bosatsu_packages`
(stages 2a and 2b), the C runtime (stage 3), `bosatsu_test` (stage 4),
`bosatsu_binary` (stage 5) and published libraries with `bosatsu_import`
(stage 6a) are in place. Gazelle can write the BUILD files for local groups
(stage 2c) with the separate
[rules_bosatsu_gazelle](../rules_bosatsu_gazelle/README.md) module. Graph-wide
checks, such as one package supplied by two groups, happen when a test,
binary, JSON target or Matchless bundle composes its inputs.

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

`version` can also be combined with `release_manifest`, `compiler_jar`,
`core_library` and `c_runtime_archive` (or their `_path` forms) to supply
pre-provisioned copies of a catalog release. Every explicit pin must agree with the catalog and the
manifest. Only the root module's tag is used.

## Compiling packages

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_packages")

bosatsu_packages(name = "types", srcs = ["Types.bosatsu"])

bosatsu_packages(
    name = "api",
    srcs = ["Api.bosatsu"],  # imports and exposes Demo/Types
    exports = [":types"],
    deps = [":types"],
)

bosatsu_packages(
    name = "main",
    srcs = ["Main.bosatsu"],  # imports Demo/Api and Bosatsu/Prog
    deps = [":api", "@bosatsu_toolchains//:core"],
)
```

Each group compiles to `<name>.bosatsu_package` (typed implementations) and
`<name>.bosatsig` (public interfaces). Dependent groups read the signatures of their
direct dependencies and their public closures. An edit that leaves a group's signature bytes unchanged, such as
a body edit that keeps every exported type, recompiles only that group. The
harness checks this with execution logs.

- Put the providers of all external source imports in `deps`.
- Put the providers named in the group's own `exposes` declarations in
  `exports`. A provider can appear in both lists.
- Omit group-local packages and implicit `Bosatsu/Predef` from both lists.

Here `:main` inherits the signature of `:types` through `:api`. It can use
values of inferred types from `Demo/Types`. Importing a name directly from
`Demo/Types` requires adding `:types` to `deps`. If `:main` exports a value
whose inferred type exposes `Demo/Types`, declare `exposes Demo/Types` and
add `:types` to `exports`. The compiler checks both sets exactly.

Use a candidate compiler with `--check-exports` support for this example.
The pinned 0.0.71 compiler supports the older convention only. With that
compiler omit `exports` and include all signatures required by exposures
in consumer `deps`. When upgrading, run Gazelle to migrate both lists.

`@bosatsu_toolchains//:core` is the release manifest's core library. Its
compile view is the library's exported interface, projected by
`tool inspect-library` after the library's name, version and SHA-256 are
checked. The catalog downloads core; `core_library` or `core_library_path`
supplies a local copy, which a local release manifest requires. Core is
fetched only when a group depends on it, and the C runtime is never needed to
compile. A toolchain selected by a jar alone has no core.

## Generating Bosatsu from proto3

Use a compiler with `tool generate-protobuf` and a matching core library.
Add `bazel_dep(name = "protobuf", version = "33.4")` to `MODULE.bazel`.
In `demo/v1/BUILD.bazel`, wrap an ordinary `proto_library` once.

```starlark
load("@protobuf//bazel:proto_library.bzl", "proto_library")
load("@rules_bosatsu//:defs.bzl", "bosatsu_packages", "bosatsu_protobuf")

proto_library(
    name = "entity_proto",
    srcs = ["entity.proto"],
)

bosatsu_protobuf(
    name = "entity_bosatsu_proto",
    deps = [":entity_proto"],
)

bosatsu_packages(
    name = "app",
    srcs = ["App.bosatsu"],
    deps = [":entity_bosatsu_proto", "@bosatsu_toolchains//:core"],
)
```

For `message Entity { string name = 1; int32 id = 2; }`, the app can
construct and match the generated value.

```bosatsu
package Demo/App

from Bosatsu/Num/Int64 import int_low_bits_to_Int64
from Proto/Demo/V1/Entity import Entity, decode_Entity, encode_Entity

export result

result = match decode_Entity(encode_Entity(Entity("Ada", int_low_bits_to_Int64(7)))):
  case Some(Entity(name, _)): name
  case None: "invalid"
```

Each file becomes a package under `Proto`. Take the logical import path
after `strip_import_prefix` and `import_prefix`, drop `.proto`, and convert
each component to PascalCase. For example, `demo/v1/user_profile.proto`
becomes `Proto/Demo/V1/UserProfile`. The protobuf `package` declaration
still controls schema type resolution. Paths that produce the same Bosatsu
package in a descriptor closure fail generation with both names.
The [generator](../docs/src/main/paradox/generating_protobuf.md) supports
proto3. As with the standalone plugin, references within recursive message
cycles use wire-format `Bytes` for those fields.

One wrapper takes one `proto_library` and supplies all its direct files as
a group. Its dependencies are generated by an aspect. Add a wrapper for
a dependency when handwritten code imports or exposes one of its packages.
The usual `deps` and `exports` rules apply. Use
`bazel build //demo/v1:entity_bosatsu_proto --output_groups=bosatsu_sources`
to inspect the generated sources. See the [round-trip fixture](tests/gazelle/roundtrip)
and [Gazelle setup](../rules_bosatsu_gazelle/README.md#protobuf).

## Sharing compiler outputs between Linux and macOS

Start with the same pinned `bosatsu.jar` and a shared cache. Package
compilation, protobuf generation, library inspection, JSON rendering and
C emission support [Bazel path mapping](https://github.com/bazelbuild/bazel/discussions/22658).
Enable it in the consumer's `.bazelrc` on both machines. No changes to
`BUILD.bazel` or the Bosatsu toolchain registration are needed.

```text
build:bosatsu-mapped --experimental_output_paths=strip
build:bosatsu-mapped --worker_sandboxing
```

Run `bazel build --config=bosatsu-mapped //app:main` with your existing
cache settings. Bazel normalizes configuration directories in the compiler
arguments and generated JSON inputs. It still puts each target's outputs
in its own directory. Use sandboxed actions, sandboxed workers or remote
execution. The path mapping flag also affects other rules that opt in.

### Remote execution on BuildBuddy

With [BuildBuddy remote execution](https://www.buildbuddy.io/docs/rbe-setup/),
select the **same Linux execution platform** for the Bosatsu compiler on
both clients. This selects the same pinned Linux JDK. Keep execution
properties such as the container image consistent. For example, with an
existing `rbe` configuration that selects that platform, run
`bazel build --config=rbe --config=bosatsu-mapped //app:main`.

The execution platform determines where the compiler runs. Keep the
desired target platform for the native executable. C compilation and
linking still need a suitable C toolchain for that target.

### Local execution with a shared disk or remote cache

When each machine runs its own JDK, path mapping alone leaves different
Java launchers and JDK files in the cache keys. If you have verified that
the pinned JDKs produce byte-identical packages and signatures, you can
opt into [cache key scrubbing](https://bazel.build/versions/9.2.0/reference/command-line-reference#flag--experimental_remote_scrubbing_config).
Copy [bosatsu-jdk17.textproto](bosatsu-jdk17.textproto) to
`tools/bazel/bosatsu-jdk17.textproto` in the consumer workspace and add
these lines to its `.bazelrc`.

```text
build:bosatsu-local --config=bosatsu-mapped
build:bosatsu-local --experimental_remote_scrubbing_config=tools/bazel/bosatsu-jdk17.textproto
build:bosatsu-local --strategy=Bosatsu=worker,sandboxed
```

From the workspace root, run `bazel build --config=bosatsu-local //app:main`
with the same cache and scrubbing settings on both machines. The example
only matches `bosatsu_packages` compiles in the target configuration. It
normalizes the launcher path and omits the four supported JDK 17 file sets
from the cache key. The full JDK still runs the action. The compiler JAR,
source files, interface signatures, arguments and environment still count.
The rules use `LC_CTYPE=C.UTF-8` for compiler actions on both systems.

**Bazel runs scrubbed actions locally on a cache miss.** Use the remote
execution configuration above when you want Linux workers to build misses.
Scrubbed builds have their own cache entries. Bump the example's `salt`
when changing which JDKs you trust, and use a fresh output base when
testing changes to the policy. Check the launcher and JDK paths in
`--execution_log_json_file` after upgrading Bazel or `rules_java`, since
the example matches their canonical repository names.

## Generating JSON

Use a compiler jar that supports `tool render-json` and the normal compiler
toolchain registration. A group or a verified import can supply the selected
binding. Each target writes `<name>.json` in its Bazel package's output
directory and can be used as a file dependency.

For a compiled group, `main` names an exported value, the selected test or
the final top-level value in the package. For a verified import, select
an exported binding. Use `tool show --summary --json --include FILE` on
a compiled group to discover its entry points and signatures.

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_json")

bosatsu_json(
    name = "settings",
    deps = [":config"],
    main = "Demo/Config::settings",
)

bosatsu_json(
    name = "merged",
    deps = [":config"],
    main = "Demo/Config::merge",
    json_args = [":settings", "overrides.json"],
)
```

`json_args` supplies one file per argument, in order. For a batch, use
`traverse_input` with an array or object of argument arrays. Select
`--strategy=Bosatsu=worker,sandboxed` to reuse the compiler JVM across package
compilation, library inspection, JSON rendering, Matchless bundling and C emission with
compatible launch configurations. Use `--worker_max_instances=Bosatsu=1`
to cap each compatible worker pool at one JVM.

## Building a Matchless bundle

Use `bosatsu_bundle` to give a host program or test one file containing the
selected Bosatsu entry points and the implementations they reach. Register
the compiler toolchain with a jar that supports `tool bundle emit`.
The rule supplies the graph, roots and output path through the worker's
`emit-bundle` operation. Only graphs that use the toolchain core need
its release manifest. The host supplies the external functions and test
runners. The rule needs no C toolchain or runtime.

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_bundle")

bosatsu_bundle(
    name = "jobs_bundle",
    deps = [":jobs", ":checks", "@settings//:lib"],
    mains = ["Demo/Jobs::nightly", "Settings::defaults"],
)
```

Build `//:jobs_bundle` to get `bazel-bin/jobs_bundle.bundle.edn`, or put
`:jobs_bundle` in the host's `data`. Set `json = True` for
`jobs_bundle.bundle.json`, the same JSON projection as `tool show --json`.

- Each group in `deps` contributes its own tests and mains. Transitive
  groups supply implementations only. A library in `deps` contributes
  only exports explicitly named in `mains`.
- Use `Package::binding` in `mains`. In a group, choose an export, the
  final value or a selected test. Export a custom entry if it might
  otherwise be discarded during separate compilation.
- By default the rule discovers `Test` and `ProgTest`. Set `test_types = []`
  to omit tests, or list all of the runner types the host accepts.
- Set `main_types`, for example `["exists a. Demo/Jobs::Work[a]"]`, to
  discover the last matching value of each root package and require
  named mains to match too. The default empty list leaves named mains
  unrestricted and disables main discovery.

For a named main that fits `Bosatsu/Prog::Main`, the default behavior
records that runner. You can use the compiler directly on the artifact.
For example, `bosatsu tool bundle list --input bazel-bin/jobs_bundle.bundle.edn`
shows the available entries. Use [`tool bundle run` or `tool bundle test`](../docs/src/main/paradox/cli.md#run-a-matchless-bundle)
for standard runners and externals supported by the interpreter.

Both type lists use fully qualified types in priority order. A value
qualifies when its type is a subtype of the runner type. Each configured
type must resolve in at least one root. A group member sees types exposed
by its imports, including the return types of imported functions. Private
dependencies of those imports stay hidden.
The [bundle format](../docs/design/matchless-bundle-for-embedding.md#a-bazel-rule)
records the package or library origin of each entry, so two groups can
use distinct releases of the same dependency.

See [Matchless execution semantics](../docs/design/matchless-semantics.md)
for the linking rules and the conformance files to run in a new host.

## The C runtime

`@bosatsu_toolchains//:runtime` is a `cc_library` holding the release
manifest's C runtime: `bosatsu_runtime.c` and every external implementation in
the runtime archive, with BDWGC and libuv built from source. The archive's
`c_runtime/deps.json` selects those sources by BLAKE3 digest, and
[the catalog](private/catalog.bzl) gives the SHA-256 of the same bytes for
Bazel's downloader. The archive and both sources land in one repository,
verified and cached. The catalog downloads the archive; `c_runtime_archive` or
`c_runtime_archive_path` supplies a local copy, which a local release manifest
requires. Nothing is fetched until a target depends on the runtime, so
compiling Bosatsu never needs the archive or a C toolchain.

```starlark
load("@rules_cc//cc:cc_test.bzl", "cc_test")

cc_test(
    name = "smoke",
    srcs = ["smoke.c"],
    deps = ["@bosatsu_toolchains//:runtime"],
)
```

`bazel test @bosatsu_toolchains//:runtime_test` runs the archive's own
`test.c` against the runtime, which qualifies a C toolchain.

The rules use whatever C toolchain the build registers. For a hermetic build,
register [hermetic_cc_toolchain](https://github.com/uber/hermetic_cc_toolchain),
whose zig compiler brings its own libc headers for Linux and macOS and needs
no host compiler or SDK, and turn off Bazel's detection of a host toolchain:

```starlark
# MODULE.bazel
bazel_dep(name = "hermetic_cc_toolchain", version = "4.3.0")

zig = use_extension("@hermetic_cc_toolchain//toolchain:ext.bzl", "toolchains")
use_repo(zig, "zig_sdk")

register_toolchains("@zig_sdk//toolchain/...")
```

```sh
# .bazelrc
common --repo_env=BAZEL_DO_NOT_DETECT_CPP_TOOLCHAIN=1
# zig writes a cache that sandboxed compiles must be able to reach.
common --repo_env=HERMETIC_CC_TOOLCHAIN_CACHE_PREFIX=/var/tmp/zig-cache
common --sandbox_writable_path=/var/tmp/zig-cache
```

The test harness uses exactly these settings, with the cache in its work
directory. With these toolchains, `--platforms=@zig_sdk//platform:linux_amd64`
cross-builds from any supported host.

The runtime, BDWGC and libuv are static libraries, so programs link them
statically. BDWGC builds as one translation unit, `extra/gc.c`, with the
definitions its CMake build uses for the recipe `deps.json` names: threads,
parallel marking and thread-local allocation. Consumers get `GC_THREADS`.
zig's macOS headers lack `<mach-o/getsect.h>` and the Mach exception headers,
so BDWGC gets a declaration-only `getsect.h` and builds without incremental
collection, which the runtime never enables. The libuv BUILD file is derived
from the Bazel Central Registry's libuv 1.48.0 overlay (Apache License 2.0),
updated for 1.52.1. All three live in [`private/c_runtime`](private/c_runtime).

From recipe version 2 of `deps.json`, BDWGC is built with
`DONT_ADD_BYTE_AT_END`: it does not pad each object by a byte, which would
round a two word cell, such as a list node, up to four words. The runtime
asks for the byte itself for the buffers that need it (`BSTS_BUFFER_BYTES` in
`bosatsu_runtime.h`). A runtime archive at recipe version 1 keeps the padding.

### Link-time optimization

The runtime's headers define what generated code calls most (arithmetic,
comparisons, field access, calls of function values) inline, so a program
gets those without link-time optimization. To let the C compiler also
optimize a program together with the rest of the runtime, BDWGC and libuv,
pass the usual options: `--copt` reaches the generated C and the three
libraries, and `--linkopt` reaches the link of a `bosatsu_binary` or a
`bosatsu_test`.

```sh
# .bazelrc
build:lto --compilation_mode=opt --copt=-flto --linkopt=-flto
```

The rules do not turn this on themselves, because it needs a linker that can
read the compiler's LTO objects, and not every C toolchain has one. With the
zig toolchain above it works for Linux targets and fails for macOS ones
(`error: LTO requires using LLD`), and Bazel's own `thin_lto` feature is
defined by only some toolchains.

## Testing Bosatsu code

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_packages", "bosatsu_test")

bosatsu_packages(name = "math", srcs = ["Math.bosatsu"])

bosatsu_test(
    name = "math_test",
    data = ["golden.txt"],
    packages = ":math",
)
```

`bosatsu_test` runs the tests in one group, so assertions can live beside the
private functions they check. In each package of the group, `tool emit-c
--test-packages` selects the last test entry: the last `ProgTest` if there is
one, otherwise the last `Test`. A plain `Test` after a `ProgTest` is an error.
Packages without an entry are skipped, but a group with no entries at all
fails to build. Tests in a dependency group run under that group's own
`bosatsu_test`. The target C toolchain compiles the emitted runner and links
it with `@bosatsu_toolchains//:runtime`, so the toolchain needs a release
manifest. A test runs in its runfiles directory, where `data` files sit at
their workspace paths. Bazel stages them as symlinks, which `open_file`
rejects, so read them with `open_file_follow` or `with_file_follow`.

The test's emission action is where its groups meet. It reads the
implementation of every group the test reaches, one file per group and no
signatures, and fails if two groups supply the same package, naming both
labels. A group build never checks the graph. When the reached groups use
core, emission links core from the release manifest's verified library and
binds its externals to the matched runtime. Editing a private assertion
recompiles only its group and the test's C; editing `data` reruns only the
test.

`bosatsu_test` needs a compiler newer than 0.0.71: its emission reads a
label map with `--implementation-labels` and links groups compiled against
core's interface. Until the catalog has such a release, select an unreleased
toolchain with its manifest, as the harness does.

## Building programs

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_binary")

bosatsu_binary(
    name = "demo",
    packages = ":main",  # the group from "Compiling packages"
    main_package = "Demo/Main",
)
```

`bosatsu_binary` builds the program whose entry point is the
`Bosatsu/Prog::Main` value in `main_package`, which must belong to the
`packages` group. `bazel run //app:demo` runs it, and the program exits with
the `Int` its `Main` returns. `Main` receives the program's path followed by
its arguments: the target's `args`, which Bazel splits like a shell command
line, then any given after `--`, as in `bazel run //app:demo -- a "b c"`.

As for a test, `tool emit-c` reads the implementation of every group the
program reaches and fails if two supply the same package, and the target C
toolchain links the C with `@bosatsu_toolchains//:runtime`. `data` files
reach the program's runfiles.
A program and a `bosatsu_test` of the same group share its one compile.
Like `bosatsu_test`, it needs a compiler newer than 0.0.71.

`Bosatsu/Prog` can also come from source. The release manifest's
`core_sources` lists the digest of each core source a release supports
building, which today is `Prog.bosatsu`:

```starlark
bosatsu_packages(name = "prog", srcs = ["Prog.bosatsu"])

bosatsu_packages(
    name = "source_main",
    srcs = ["Main.bosatsu"],
    deps = [":api", ":prog"],  # :prog in place of core
)
```

Each compiled bundle records the SHA-256 of its sources. When emission finds
a group supplying a listed package, it checks that digest against the
manifest and then binds the package's externals to the runtime, as it does
core's. A modified copy fails the build with both digests. The runtime's C
was built with the release's own packages, so everything a replacement
imports must be Predef or another verified replacement. A package the
manifest does not list is ordinary code, and its externals have no runtime
implementation. A program cannot use both: a group supplying `Bosatsu/Prog`
beside a group that reaches `@bosatsu_toolchains//:core` fails emission.

## Inspecting generated C

Each `bosatsu_binary` and `bosatsu_test` generates one C file containing
the entry point and the code it reaches. To inspect the program above
without compiling or linking the C, request the `bosatsu_c` output group
from the workspace root.

```sh
bazel build --output_groups=bosatsu_c //app:demo
less bazel-bin/app/demo.c
```

Search for `int main(` to find the C entry point or `Demo_l_Main` to find
symbols from the Bosatsu package `Demo/Main`.

For `//pkg:name`, the file is `bazel-bin/pkg/name.c`. For example, the
test runner for `//suites:math_test` is in `bazel-bin/suites/math_test.c`.
Use the binary or test label in the build command. The generated file has
no separate label such as `//app:demo.c`.

To build the default executable along with its C source, use
`bazel build --output_groups=+bosatsu_c //app:demo`.

## Using published libraries

Declare each published `.bosatsu_lib` release in `MODULE.bazel`, with its pin
and the releases behind its dependency edges:

```starlark
imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")
imports.library(
    name = "common",
    version = "1.2.0",
    uris = ["https://releases.example.org/common-v1.2.0.bosatsu_lib"],
    sha256 = "<64 hex digits>",
)
imports.library(
    name = "parser",
    version = "3.0.1",
    uris = ["https://releases.example.org/parser-v3.0.1.bosatsu_lib"],
    sha256 = "<64 hex digits>",
    exports = ["common"],
    deps = ["@bosatsu_toolchains//:core"],
)
use_repo(imports, "common", "parser")
```

Each tag creates the repository `name`, which downloads the file against
`sha256` and defines one `bosatsu_import`, `@name//:lib`. `name` defaults the
expected Bosatsu library name; set `library_name` when it differs, as for two
releases of one library declared as `shared_v1` and `shared_v2`. `exports`
names the releases behind the library's public dependency edges, including
legacy unused-transitive-public ones, and `deps` those behind its private
edges. Each entry is another tag's name or `@bosatsu_toolchains//:core`. A
group importing Parser lists `"@parser//:lib"` in its `deps` and inherits
Common's interface. Add `"@common//:lib"` to that group's `deps` only when
it imports Common directly.

The extension reads no library and adds nothing to `MODULE.bazel.lock`: the
pins already live in `MODULE.bazel`. Only the root module's tags are used, and
every repository is the root module's direct dependency, so `bazel mod tidy`
keeps `use_repo` complete. `bazel fetch` downloads them all into the
repository cache, after which builds need no network.

A vendored file uses the rule directly:

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_import")

bosatsu_import(
    name = "parser",
    library = "parser-v3.0.1.bosatsu_lib",
    library_name = "parser",
    version = "3.0.1",
    sha256 = "<64 hex digits>",
    exports = ["//third_party/common"],
    deps = ["@bosatsu_toolchains//:core"],
)
```

Every check runs in the import's `tool inspect-library` action, which reads
the library and the files of every release its `exports` and `deps` reach.
It checks the file's SHA-256, its embedded name and version, and that the
library's own edges are exactly `exports` and `deps`: a missing edge, an
unused entry, or a public edge given in `deps`, fails naming the edge. It
authenticates every edge in that closure against the pin its parent
recorded, so a dependency whose bytes differ from what its parent was built
against fails. Two different files claiming one name and version fail
wherever they meet: in an import's action, or in the emission of a program
whose groups reach both.
Then it projects the library's exported interface, which groups compile
against like core's. Native emission and JSON evaluation validate a group's
interface digests against its imported libraries and their public closures.
Private dependencies keep their own scopes. Parser's private `Left` and
`Right` can use two releases of `Shared/Api` in one program without adding
either release to the group's public namespace.

### Locking a dependency closure

Instead of writing a tag for every release, list the libraries you import and
let the compiler work out the rest into a lock file:

```starlark
imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")
imports.lock(file = "//:bosatsu_lock.json")
imports.dep(
    name = "parser",
    version = "3.0.1",
    uris = ["https://releases.example.org/parser-v3.0.1.bosatsu_lib"],
)
use_repo(imports, "bosatsu_deps")
```

```bash
bazel run @bosatsu_deps//:pin
```

The pin runs the toolchain's `tool lock`. It downloads each wanted library,
follows the dependency edges every release records, and writes
`bosatsu_lock.json`: one release for each library name and major version it
reached, with its URIs, SHA-256 and BLAKE3, and its public and private edges.
Commit the file. A group then depends on `@bosatsu_deps//:parser_3`, the
library's name and major version. Only wanted libraries have a target; add a
`dep` tag to import from one that is only a dependency.

- **One release per major version.** When releases in the closure recorded
  `common` 1.0.0, 1.1.3 and 1.2.0, the lock selects 1.2.0 for all of them.
  Two major versions are two libraries, `common_1` and `common_2`, and both
  can be in one build behind private edges. The lock is refused if two major
  versions of one library would be visible to the same library through
  public edges.
- **You name the newest of what you want.** If something in the closure needs
  a newer release than a `dep` tag asks for, the pin fails and says which
  version to ask for. It does not raise your version for you.
- **A newer release must descend from the older.** The lock selects 1.2.0 in
  place of 1.0.0 only after following 1.2.0's recorded history back to the
  exact bytes of 1.0.0. Publishing a release checks it against the release
  before it, so that chain is the proof that it keeps the older API. A
  release without that history is not substituted, and the pin fails.
- **Hashes are optional on a `dep` tag.** `sha256` or `blake3` on the tag is
  checked. Without one, the first pin records the hash of the file it got,
  and every later pin requires that hash, so a file that changed at its URI
  fails the pin.
- **The toolchain supplies the core library.** The pin gives the toolchain's
  core library to the tool, the lock records it, and a build never downloads
  a core library: releases that depend on core get `@bosatsu_deps//:core`,
  which is the toolchain's, and which fails if it is no longer the one the
  lock recorded. A release built against an older core is accepted when the
  toolchain core's history leads back to it; the pin downloads the older
  core to check that. Change the toolchain and pin again.

`bazel run @bosatsu_deps//:pin -- --check` writes nothing and fails unless the
file is already the lock, which suits CI. `-- --cas_dir DIR` keeps the
downloaded files in `DIR` for the next pin. While the lock is missing, or was
made for other `dep` tags, the wanted targets fail with the command to run.

The pin replaces a lock only after reading it, because the lock is what
says which bytes were trusted. A file that is not a lock is left alone:
delete it and pin again. When the pin reports that a release is no longer
the one the lock holds, and it was replaced on purpose, delete the lock and
pin again; every library without a hash on its `dep` tag is then trusted as
it is found.

A build never runs the selection again. It downloads each release it reaches
against the lock's SHA-256, and each release's `tool inspect-library` action
checks its edges against the lock's, as for a hand-written tag. `lock` and
`library` tags can be used together.

## Generating BUILD files

[rules_bosatsu_gazelle](../rules_bosatsu_gazelle/README.md) is a Gazelle
extension that groups each directory's sources into a `bosatsu_packages`
target, keeps hand-chosen groups, and writes each group's `deps` from
imports and `exports` from `exposes` in its own source headers. Tests and programs come from
`# gazelle:bosatsu_test` and `# gazelle:bosatsu_binary` directives. It is a
separate module, so using these rules does not bring in rules_go or Gazelle.

## Verification

Downloads go through Bazel's downloader with the expected SHA-256. Local files
are watched and then copied and hashed in a single read by
[`HashCopy.java`](private/HashCopy.java), which runs on the rules_java JDK 17
pinned for the host. Local files never pass through the downloader or the
repository cache, so a missing or replaced file fails resolution and names the
file, the expected digest and the actual digest.

With a release manifest, Starlark reads only its schema version, the compiler
pin and, when a group uses core, the core library's name, version and pin.
Once the jar matches its pin, the repository rule runs the jar's own
`tool verify-toolchain` on the manifest, so the whole manifest is checked by
the compiler's reader at fetch time. This costs one JVM start per fetch. Every
core action runs that compiler, so none can run before the check passes. The C
runtime archive goes through the same command with `--runtime-archive`. Besides
the manifest's SHA-256, a release jar embeds the BLAKE3 digest of the archive
it was built with and rejects any other.

The compiler runs on a pinned JDK 17 for the execution platform (Linux or
macOS, x86_64 or aarch64), not on the JDK chosen by
`--tool_java_runtime_version`. Bazel 9.2.0 defaults that flag to
`remotejdk_11`, and the jar needs Java 17.

## Running the compiler from a rule

Rules declare `@rules_bosatsu//:compiler_toolchain_type` and use
[`private/actions.bzl`](private/actions.bzl). `run_bosatsu_tool` runs
`java <flags> -jar bosatsu.jar tool bazel-worker @params` with the operation
and its arguments in a multiline params file, so the action works both
one-shot and as a persistent JSON worker. A worker's standard output carries
only protocol responses, and the JVM would otherwise print its own warnings
and start-up errors there. The flags send them to standard error:
`-Xlog:disable`, `-Xlog:all=warning:stderr:uptime,level,tags` and
`-XX:+DisplayVMOutputToStderr`. Bazel keeps a worker's standard error in
`bazel-workers/worker-<n>-Bosatsu.log` under its output base.
[`private/native.bzl`](private/native.bzl) emits
C for a composition root and links it with the runtime for `bosatsu_test` and
`bosatsu_binary`. [`private/library.bzl`](private/library.bzl) verifies the
core and every `bosatsu_import`.

If a custom rule reads `BosatsuPackagesInfo.transitive_library_context` or
`BosatsuLibraryInfo.transitive_library_context`, its entries are now structs
with `library` (a Bazel `File`), `name`, `version` and `sha256` fields.
The previous JSON strings embedded paths before Bazel could map them.
Pass the depset to [`write_dependency_context`](private/providers.bzl) to
write the compiler's JSON format with mapped paths. Similarly, entries in
`exported_interfaces.labels` are now `(signature_file, display_label)` pairs.

## Testing

```sh
sbt "cli/assembly"
python3 scripts/test_bazel_rules.py --jar "$(ls -1t target/out/jvm/scala-*/compiler-cli/bosatsu-cli-assembly-*.jar | head -n 1)"
```

Pass `--cache-report report.json` to the script to record the action and
output digests of a cold package build with the catalog JAR and the
example scrubber. CI compares these reports from Linux and macOS. Before
sharing entries for your own compiler, compare the `.bosatsu_package` and
`.bosatsig` bytes from independent clean builds of your packages too.

The script builds throwaway workspaces with `bazel --ignore_all_rc_files`.
It needs network access for its first build, its first core build and its
first native build, which also downloads the zig toolchain, and runs every
other build with `--repository_disable_download`. Its fixtures live in
[`tests/`](tests). The catalog compiler checks its own core. When a local
manifest pairs the candidate compiler and runtime with `core_alpha` 9.0.2,
a Predef-only test still passes. A test and a program importing
`Bosatsu/Prog` must reject that core's obsolete `Int64` shift signatures.
Both run with the matching toolchain built by the release workflow from
this checkout, using the candidate jar, the core library it publishes from
`test_workspace` and an archive of `c_runtime`. The import
cases serve the Parser fixture graph from `test_workspace/inspect_library`
through a local `file://` mirror. The Gazelle cases download rules_go,
Gazelle and the Go SDK, check
[rules_bosatsu_gazelle](../rules_bosatsu_gazelle/README.md)'s header reader
against the candidate jar, and build what Gazelle writes. A breaking
change to core or the runtime therefore needs only the fixtures that use it
to follow it, and the catalog check keeps the rules working with a published
release.
