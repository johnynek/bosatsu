# Hermetic Bazel rules for Bosatsu

Ship the monorepo consumer path first. A repository can build a native executable entirely from `bosatsu_packages` targets or mix those groups with pinned OSS `bosatsu_import` targets. Its local packages need no library name, version, release history or publishing destination.

## Delivery boundary

| Initial monorepo rules | Optional producer phase |
| --- | --- |
| `bosatsu_packages`, `bosatsu_binary`, `bosatsu_test` and `bosatsu_import`. Include compiler/JRE and native toolchains, strict interface checking, worker support, and Gazelle for groups, imports, mains and test labels. | Add source `bosatsu_library` to aggregate groups, choose exports and optionally publish versioned artifacts. Preserve the release/history design below as a separate phase. |
| Source groups provide signatures, typed implementations and external symbol requirements. Imported libraries provide exported signatures, a verified implementation graph, scoped identities and native bindings. | A future source library provides the same downstream interface as an import. Only the producer needs full-library assembly, the local library version marker, predecessor checks and upload support. |

`bosatsu_json` generates build artifacts from compiled groups and verified imports. [JSON generation and transformation](#generating-and-transforming-json-with-bosatsu_json)

The native build must succeed after prefetch with an empty home, network-disabled actions and only declared inputs. A group using implicit Predef needs the pinned deploy jar and an execution-platform JRE. Groups importing standard packages use the matched core interface. Native targets add the matched C runtime and target toolchain. A monorepo can build from source groups with zero third-party imports. The module examples use placeholders for release pins. [Local toolchain inputs](#local-toolchain-inputs) · [Delivery plan](#delivery-order-and-acceptance-tests)

## Building a monorepo binary

```starlark
# MODULE.bazel
bazel_dep(name = "rules_bosatsu", version = "<rules release>")
bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
bosatsu.toolchain(version = "<compiler release>")
use_repo(bosatsu, "bosatsu_toolchains")
register_toolchains("@bosatsu_toolchains//:compiler")
```

This registration suffices for `bazel build //app:api`. For `//app:demo`, also register `@bosatsu_toolchains//:runtime` and the pinned target C toolchain/sysroot. `Demo/Api` imports and exposes `Demo/Types`. `Demo/Main` imports `Demo/Api` and `Bosatsu/Prog`. The toolchain exports the matched core library as a normal dependency label.

```starlark
# app/BUILD.bazel
load("@rules_bosatsu//:defs.bzl", "bosatsu_binary", "bosatsu_packages")

bosatsu_packages(name = "types", srcs = ["Types.bosatsu"])

bosatsu_packages(
    name = "api",
    srcs = ["Api.bosatsu"],
    exports = [":types"],
    deps = [":types"],
)

bosatsu_packages(
    name = "main",
    srcs = ["Main.bosatsu"],
    deps = [":api", "@bosatsu_toolchains//:core"],
)

bosatsu_binary(
    name = "demo",
    packages = ":main",
    main_package = "Demo/Main",
)
```

Run `bazel build //app:demo` to build the executable and `bazel run //app:demo` to run it. Each group can hold several sources. `:api` imports and exposes `Demo/Types`, so it lists `:types` in both attributes. `:main` imports only `Demo/Api` and `Bosatsu/Prog`. Its compile action inherits the Types signature from `:api`.

For the all-source fixture, declare `bosatsu_packages(name = "prog", srcs = ["Prog.bosatsu"])` and replace the core edge on `:main` with `:prog`. Use the exact `Bosatsu/Prog` source identified by the toolchain manifest. This exercises native emission from loose bundles with an empty library graph and preserves the same compiler/runtime compatibility check. [Toolchain manifest](#compiler-core-and-runtime-manifest)

### Adding a third-party import

Suppose `Demo/Main` also imports `Parser/Text` from a third-party Parser release whose public API exposes types from a Common release. Declare each release in `MODULE.bazel` with its pin and its dependency edges. The URLs and digests below are illustrative. For acceptance, serve the serialized fixtures at a local mirror and compute their pins from those bytes.

```starlark
imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")
imports.library(
    name = "common",
    version = "1.2.0",
    uris = ["https://releases.example.org/common-v1.2.0.bosatsu_lib"],
    sha256 = "<SHA-256 of Common 1.2.0>",
)
imports.library(
    name = "parser",
    version = "3.0.1",
    uris = ["https://releases.example.org/parser-v3.0.1.bosatsu_lib"],
    sha256 = "<SHA-256 of Parser 3.0.1>",
    exports = ["common"],
    deps = ["@bosatsu_toolchains//:core"],
)
use_repo(imports, "common", "parser")
```

Each `library` tag names one release. `name` sets the Bazel repository name and defaults the expected Bosatsu library name. An optional `library_name` handles aliases, such as two releases of one library under `shared_v1` and `shared_v2`. `exports` lists the releases behind the library's public dependency edges, including legacy unused-transitive-public edges, whose packages its API can expose to consumers. `deps` lists the releases behind its private edges, which only its implementation uses. Each entry names another `library` tag, or the toolchain core as `@bosatsu_toolchains//:core`. Add `"@parser//:lib"` to the `deps` of `//app:main`, retaining its existing edges. Parser supplies exposed Common interfaces through its public edges. List `"@common//:lib"` in the group’s `deps` only for a direct import and in `exports` only for an exposure in the group’s own headers. See [Strict deps and exposes](#strict-deps-and-exposes). Change the version, URI, pin and edges in the same tag to upgrade.

The extension reads no artifact. For each tag it creates a repository that downloads the file against its SHA-256 and writes a BUILD file with one `bosatsu_import` target, `:lib`, whose `exports` and `deps` are the named repositories' `:lib` targets. Starlark checks only that names are unique, that every edge names a declared tag, and that each pin is 64 lowercase hex digits. Only the root module's tags count, as for the toolchain tag. The extension reports every repository it creates as a direct dependency of the root module, so `bazel mod tidy` keeps `use_repo` complete and Gazelle can emit any import's label. The pins live in `MODULE.bazel` and the repositories follow from the tags alone, so the extension declares itself reproducible and adds nothing to `MODULE.bazel.lock`. Network access belongs to fetching: `bazel fetch` fills the repository cache, and builds then run offline. [Bazel module extensions](https://bazel.build/external/extension)

`bosatsu_import` is an ordinary BUILD rule, and a vendored or separately downloaded file uses it directly:

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_import")

bosatsu_import(
    name = "parser",
    library = "parser-v3.0.1.bosatsu_lib",
    library_name = "parser",
    version = "3.0.1",
    sha256 = "<SHA-256 of Parser 3.0.1>",
    exports = ["//third_party/common"],
    deps = ["@bosatsu_toolchains//:core"],
)
```

All checking happens in the rule's build action. It runs the pinned compiler's full `tool inspect-library` over the library and the transitive closure that its `exports` and `deps` supply; see [Library inspection dependency context](#library-inspection-dependency-context).
- **The file itself.** The action authenticates it against `sha256` and checks the embedded name and version.
- **Every descriptor edge.** Each edge is checked against the supplied file of that identity, and every pin the edge records must match those bytes, including a legacy BLAKE3-only pin.
- **The declared edges.** They must match the descriptor exactly (0s): each public or legacy unused-transitive-public edge is supplied through `exports`, each private edge through `deps`, and every direct entry satisfies some edge.

Different bytes claiming one name and version fail with both labels. Every failure names the import's label and the edge. These are cached build actions, so each release is checked once and the check can run remotely. Nothing reads a library during module resolution.

This is the split the JVM rules use. rules_java's `http_jar` and rules_scala's `jvm_import_external` download against a pin and write `java_import` or `scala_import` targets with explicit `deps` and `exports`. rules_jvm_external runs its resolver only to repin, and its pinned path generates `jvm_import` targets from a committed lock. Writing the tags by hand suits small graphs. For larger ones the `lock` and `dep` tags generate them from a committed lock; see [Locking a dependency closure](#locking-a-dependency-closure). [rules_java http_jar](https://github.com/bazelbuild/rules_java/blob/master/java/bazel/http_jar.bzl) · [rules_scala import](https://github.com/bazelbuild/rules_scala/blob/master/scala/scala_maven_import_external.bzl) · [rules_jvm_external pinning](https://github.com/bazel-contrib/rules_jvm_external/blob/master/private/rules/coursier.bzl)

### Locking a dependency closure

Hand-written `library` tags need one tag for every release in a closure, each with its pin and its edges. The `lock` and `dep` tags replace them with a list of the libraries the root module imports and a lock file that the compiler writes (6c).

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

`bazel run @bosatsu_deps//:pin` runs the toolchain's `tool lock --deps wanted.json --lock <workspace>/bosatsu_lock.json --core-library <core>`. The wanted list is the `dep` tags, written by the hub repository. Arguments after `--` reach the tool: `--check` writes nothing and fails unless the file's bytes are already the lock, and `--cas_dir DIR` keeps downloads for the next run. [`tool lock`](../../core/src/main/scala/dev/bosatsu/tool_command/LockCommand.scala) · [Locker](../../core/src/main/scala/dev/bosatsu/library/LibraryLocker.scala) · [Selection](../../core/src/main/scala/dev/bosatsu/library/LockResolver.scala) · [Lock file](../../core/src/main/scala/dev/bosatsu/library/LibraryLock.scala)

**Selection.** Bosatsu enforces semantic versioning when a release is published, so a library is identified here by its name and major version, written `parser_3`.

- The tool reads each wanted library, then every release that any release it has read records as a dependency, including releases that end up replaced. It reads a release from its store by a recorded hash, or else from the URIs recorded for it, and checks the bytes against every hash recorded for it. A `file:` URI is read from the local filesystem.
- For each name and major version it keeps the newest version seen. It then drops whatever the wanted libraries no longer reach through the kept releases.
- A wanted version that is older than a version something else needs is an error naming the version to ask for. The tool does not raise it.
- Two major versions of one library are two entries, and both can be in a build behind private edges. If one library could see both through its own edges and the public edges below them, the lock is refused.
- The toolchain's core library comes from `--core-library` and is never downloaded or selected. A release that needs a newer core, or another major version of it, is an error, as is wanting the core as a `dep`.
- A cycle among the kept releases is refused and named. One can only arise through a replaced edge, since an ordinary edge pins bytes that existed first.

**Proof of each substitution.** Where a kept release replaces a version some release recorded, the tool walks the kept release's `history` links back to the recorded version, at each step taking the oldest link that is not older than it and reading that release by the link's hashes. It must arrive at a release with the recorded version whose bytes match the hashes of the edge that recorded it. Publishing checks each release against the one before it, so the chain shows the kept release keeps the older API, short of a compiler fault. A history that does not reach the recorded version, reaches other bytes, or has a link with no hash fails the lock: nothing is substituted on a version number alone. An API comparison for releases without such a history is not implemented. This is the only place the proof is made. The lock records each substitution with its evidence, and builds trust the lock ([stand-in releases](#stand-in-releases)).

Before writing, the tool also runs the build's own graph verification and decoding over the selected files with their stand-in claims, so a lock that the build would refuse, such as one where two selected releases supply the same package to a library, is refused when it is made.

**Hashes.** A `dep` tag may give `sha256` or `blake3`. Without one, the first lock records the hashes of the file it downloaded. A later lock reads the existing file first and requires those hashes, so a file that changed at its URI fails instead of being trusted again. Trusting it again is explicit: delete the lock. For the same reason an existing file that cannot be read as a lock is an error and is not replaced. Every lock entry carries both hashes. Bazel downloads against the SHA-256.

**The file.** `schema_version` 1. `wanted` copies the `dep` tags by key. `core` is present when a core library was given. `libraries` holds every selected release by key, with the keys of its public (`exports`) and private (`deps`) edges and the versions it stands in for:

```json
{
  "schema_version": 1,
  "wanted": {"parser_3": {"name": "parser", "version": "3.0.1", "uris": ["https://…"], "hashes": []}},
  "core": {"key": "core_alpha_10", "name": "core_alpha", "version": "10.1.0", "sha256": "…", "blake3": "…", "stands_in_for": []},
  "libraries": {
    "common_1": {"name": "common", "version": "1.2.0", "sha256": "…", "blake3": "…", "uris": ["https://…"],
                 "exports": [], "deps": [], "stands_in_for": [{"version": "1.0.0", "evidence": "history"}]},
    "parser_3": {"name": "parser", "version": "3.0.1", "sha256": "…", "blake3": "…", "uris": ["https://…"],
                 "exports": ["common_1"], "deps": ["core_alpha_10"], "stands_in_for": []}
  }
}
```

Fields are written in a fixed order, entries by key and lists sorted, with no time, host or path of the machine that made it, so the same inputs give the same bytes and `--check` is a byte comparison. A wanted library's own URIs come first in its entry, in the order the tag gave them.

**In the build.** The extension reads only the lock file, which it watches, and compares its `wanted` with the `dep` tags.

- When they agree, each entry becomes a repository holding one `bosatsu_import`, downloaded against the entry's SHA-256 only when a target reaches it. Its `exports` and `deps` are the entries' edges, and its `stands_in_for` is the entry's. The lock's edges are therefore Bazel edges: Bazel keeps them acyclic, and no build step re-reads the closure to check its shape.
- `@bosatsu_deps//:<key>` aliases each wanted library. Other entries have no target there, so a group can import only from libraries the root module declared. The root module's `use_repo` names the hub alone.
- An edge to the core's key becomes `@bosatsu_deps//:core`. That target forwards `@bosatsu_toolchains//:core` with the versions the lock found it standing in for, and fails if the toolchain's core is not the one in the lock. It runs no action.
- While the file is missing, or was made for other `dep` tags or for a toolchain with or without a core library, every wanted target fails with the reason and the pin command. `:pin` does not depend on them, so it still runs. A file that is not a lock fails them too, and has to be deleted before the pin will write one.
- Each import's `tool inspect-library` action still checks the file's SHA-256, name and version, and that its own edges, resolved through the stand-in claims in its dependency context, are exactly the lock's. The context file lists `stands_in_for` only for an entry that has any, in sorted order, so builds without stand-ins write the bytes they did before and a context is a function of the lock alone.

Pin again after changing a `dep` tag or the toolchain's core library. When no locked release depends on the core, a changed core is caught by `--check` and not by the build, which learns the toolchain's core only by fetching it.

**Limits.** A local file is wanted through an absolute `file:` URI, which does not travel between machines; a vendored file still uses `bosatsu_import` directly. A replaced release must be readable when the lock is made, from its URIs or the store, to make its proof. Library names in a lock must be usable in a repository name.

| Target | Contract |
| --- | --- |
| `bosatsu_protobuf` | Wrap one `proto_library` as a package group. An aspect compiles its proto3 dependencies once and exports public models and codecs. [Usage](../../rules_bosatsu/README.md#generating-bosatsu-from-proto3) |
| `bosatsu_packages` | Compile a nonempty `srcs` list into one `.bosatsu_package` and one `.bosatsig`. Headers supply package names. List providers of external imports in `deps` and providers of external `exposes` in `exports`. Bazel checks both lists exactly. Predef is implicit. The rule requires only the JVM compiler toolchain. |
| `bosatsu_binary` | `packages` names a root group. `main_package` selects a Bosatsu package in that group with a valid `Bosatsu/Prog::Main`. Link local implementations and, if present, verified imported library implementations. |
| `bosatsu_test` | Required `packages` is a single label providing `BosatsuPackagesInfo`. Run the suites in that group's compiled implementation. If none of its packages contains a test entry, building the runner fails. |
| `bosatsu_import` | A BUILD rule over one full `.bosatsu_lib` with its expected name, version and SHA-256. `exports` and `deps` supply exactly the releases behind its public and private dependency edges, and `stands_in_for` lists the older versions whose recorded edges it answers. Verify the file and every edge, index the exported packages and their exposures, and produce compile and codegen views of the same artifact. The `bosatsu_imports` extension writes one per `library` tag and one per release of a lock, each downloaded against its pin. |
| `bosatsu_json` | `deps` names one compiled group or verified library and `main` selects a `Package::binding` from it. Evaluate it with the JVM compiler toolchain and write `<name>.json` under the target's package path. File inputs can supply positional arguments or a batch of calls. [JSON generation and transformation](#generating-and-transforming-json-with-bosatsu_json) |
| `bosatsu_library` (later) | `packages` lists root groups. Follow group edges up to library boundaries. `exports` selects package names. Optional `version`, `uris` and `previous` configure the same target for release and publication. |

### Native binary action graph

1. Compile each reachable group from sources and the precise interface inputs below. Emit the typed implementations and signatures. All local groups belong to one binary root scope. Use the existing `CompilationSource` for a typed `PackageMap` in the all-local case. Resolve the selected root main, materialize the effective Predef implementation once, and tree-shake reachable values. [Package-map backend](../../core/src/main/scala/dev/bosatsu/codegen/CompilationSource.scala#L44) · [Main selection](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangTranspiler.scala#L756) · [Prog source](../../test_workspace/Prog.bosatsu)
2. For a mixed graph, keep the loose local scope and add verified library scopes keyed by name/version. Preserve private dependencies and library-specific name resolution when generating C. The current file-based runtime helper flattens library implementations into a package map. The new emitter needs a local root plus imported scopes; it must not flatten two private versions into the same namespace. Represent the root in memory and retain its member-specific bindings as described in [Private releases and package visibility](#private-releases-and-package-visibility). [Current file path](../../core/src/main/scala/dev/bosatsu/tool_command/RuntimeCommandSupport.scala) · [Library namespace](../../core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala)
3. Have the pinned jar emit C on the execution platform. Have Bazel's target C toolchain compile/link that C with the Bosatsu runtime, source-built GC and libuv, and any declared native extern providers. No C compiler discovery, network access or `.bosatsuc` install is part of these actions. The native inputs and acceptance gates apply equally when the imported library graph is empty.

**Compiler evidence.** A temporary fixture used the current JVM CLI to compile `Bosatsu/Prog`, `Demo/Types`, `Demo/Api` and `Demo/Main` separately with `tool check`. Main imported values from Api and compiled with the Prog, Api and Types signature files. Passing just the four resulting implementation bundles to today's C transpiler failed during topological sorting. Supplying the compiler's built-in compiled Predef alongside them produced C that linked and exited with the expected code, 7. Transpiling the four sources together also produced an executable with exit code 7. Neither path used a `.bosatsu_lib`. The smoke test used host Clang and installed static GC/uv archives. The planned Bazel path must materialize Predef automatically and repeat the test with pinned tools and source-built archives.

## Testing private functions in the same package

Declare the group and its test as two ordinary Bazel targets. `bosatsu_packages` compiles the sources. `bosatsu_test` takes one group label and builds a native runner from the group's typed values. Only the test rule needs a test executable, test data and attributes such as `size` and `timeout`. [Bazel executable and test rules](https://bazel.build/extending/rules#executable_rules_and_test_rules)

```starlark
# math/BUILD.bazel
load("@rules_bosatsu//:defs.bzl", "bosatsu_packages", "bosatsu_test")

bosatsu_packages(
    name = "math",
    srcs = ["Math.bosatsu"],
)

bosatsu_test(
    name = "math_test",
    packages = ":math",
)
```

```bosatsu
package Demo/Math

export answer

answer = 42

def twice(n: Int) -> Int:
  add(n, n)

checks = Assertion(eq_Int(twice(3), 6), "twice a private value")
```

Consumers depend on `//math:math`. Run `bazel test //math:math_test` for the suite, or `bazel test //...` to select it along with other tests. The assertion lives inside `Demo/Math`, where it can call `twice`. Only `answer` appears in the exported interface. The test rule runs the compiled `checks` binding.

1. **Compile once per configuration.** The group action type-checks all sources and writes the implementation bundle and public signature. Both binary and test C emission read that same bundle. Preserve private test entries, their discovery order and reachable helpers through serialization and optimization. Other groups depend on the signature. Starting from the program main lets binary C emission drop unreachable test code.
2. **Select suites from the direct group.** Proposed `tool emit-c --test-packages math.bosatsu_package --runtime-manifest graph.json --out runner.c` uses the named bundle to identify the exact local packages to inspect. The manifest supplies Predef, reachable implementations, scoped imports and native binding information just as for a binary. Discover at most one entry per package using `Package.testEntry`. With plain `Test` values, select the last one, which can be a `TestSuite`. If there are `ProgTest` values, select the last one and report a plain `Test` that follows it. Skip individual packages without entries. If none of the selected packages has an entry, fail C emission with a diagnostic listing the searched packages. A test in a dependency cannot satisfy that check. Dependencies and imported libraries supply implementation code. Tests defined in a dependency group run under that group’s own test label. [Package discovery](../../core/src/main/scala/dev/bosatsu/Package.scala#L224) · [Native test selection and tree shaking](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangTranspiler.scala#L830)
3. **Let Bazel run the native harness.** Root C emission at the discovered test bindings, including private ones. The existing CLI's by-value selector requires an export. Use package discovery here. Compile and link the generated C with the same pinned target toolchain, runtime and externs as a binary. Return the executable and declared data runfiles from a Starlark test rule. `bazel build //math:math_test` builds the runner. `bazel test //math:math_test` executes it on a compatible test platform and reports assertion failures through its exit status. [C selection modes](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangTranspiler.scala#L105) · [Bazel test execution contract](https://bazel.build/reference/test-encyclopedia)

**Dependency boundary.** An import used solely by an in-package assertion is still a direct dependency of the group being type-checked. It satisfies strict deps and belongs in the group's `deps`. A production group therefore cannot import a Bazel `testonly` helper target through this path. Runtime test data belongs on the test rule’s `data` attribute. A separate test-only Bosatsu group is useful for black-box suites that import the public API. It can depend on test-only helpers. No language visibility change or second compilation is needed for the in-package case.

**Checked against the compiler.** A temporary fixture compiled the source above with today's `tool check`. Native test C was generated using only the implementation bundle and compiled Predef. With host Clang and installed static GC/libuv, the executable found the private suite and passed with exit 0. Changing the expectation to 5 reported the assertion and exited 1. The implementation bytes changed while the signatures were byte-identical and exported only `answer`. Stage 4 implements the Bazel test rule on the stage 3 toolchain, and the harness runs this example as `//suites:math_test`.

## Dependencies and composition

A group may depend on another group or an imported library. The interface inputs are a package-level graph over Bosatsu names, projected to real Bazel label edges after resolution. Grouping files or putting several packages in one imported library never makes all of that provider's private dependencies compile inputs. Runtime code generation gets the full reachable implementation graph separately. The later source-library rule can use the same edges. [Bazel aspects](https://bazel.build/extending/aspects)

### Strict deps and exposes

A group declares two independent sets of provider labels. Take the union over its source headers, omit group-local packages and implicit Predef, then deduplicate each set by signature file. One provider may supply several packages.

| Source relationship to an external package Y | `deps` | `exports` |
|---|---|---|
| Imports Y for internal use | Y | |
| Imports Y and declares `exposes Y` | Y | Y |
| Exports an inferred value and declares `exposes Y` without importing Y | | Y |
| Uses an inferred type from Y only internally | | |

Suppose `Demo/Api` imports `Box` from `Demo/Types`, exports `make_box: Int -> Box` and declares `exposes Demo/Types`. A consumer can write

```bosatsu
package Demo/App

from Demo/Api import make_box

result = make_box(42)
```

Only `:api` belongs in the consumer's `deps`. The compiler obtains the Types signature through Api's `exports`. Writing `result: Box` requires importing `Box` and adding `:types` to `deps`. Publishing the inferred value with `export result` requires `exposes Demo/Types` and `exports = [":types"]`, even without a Box import. Bosatsu checks each source's `exposes` against its typed public API. [Source checks](../../core/src/main/scala/dev/bosatsu/PackageCustoms.scala) · [Typed exposure calculation](../../core/src/main/scala/dev/bosatsu/Package.scala)

**Compilation.** Each direct dependency supplies its own signature and the signatures reached recursively through its `exports`. The latter are implicit candidates. An imported library contributes only its public edges, including legacy unused public edges. The group's own `exports` asserts which of those inputs it exposes downstream. An export alone cannot supply a missing input or authorize an import.

1. Index signature roots by package name. For each source member, start from imports and declared exposures, then follow the checked exposures of each selected package to a fixed point. Retain the supplying file and label for each owner. In a scoped compilation, resolve in the member's own scope before combining file sets.
2. Check every source import against the direct set even if the same package was reached earlier through an exposure. Check each declared exposure against the exported set. Reject missing, ambiguous and redundant direct or exported providers. An inferred type alone never counts as an explicit import.
3. Decode only reachable entries. A wide group holding X and Sibling can export Y for X alone. A consumer importing Sibling gets Y as an unused candidate. Making Y direct would fail the unused-dependency check. If X also privately imports P, P's signature stays out of the consumer action. Runtime composition still receives P's implementation.

**File command.** `tool compile-packages` takes repeated `--direct-interface` and `--implicit-interface` paths. A path in both sets is direct and read once. Each `--exported-interface` must name one of those paths. Supplying that flag checks the entire exported set. Bazel always sets `--check-exports` so the empty set is checked too, and `--error-unused-interfaces` so every direct file must supply an actual import. Unused implicit candidates are allowed. The flags work identically in standalone, one-shot and persistent worker requests.

**Migration.** Remove exposure-only dependencies from consumer `deps`. Add the providers named by the group's own `exposes` to `exports`. Gazelle performs both edits. File-command callers using none of the three new options keep the legacy check, which counts all selected files including exposure-only ones. The pinned 0.0.71 toolchain supports legacy groups only. Use a compiler built with the new flags for `exports`.

A signature may expose a package supplied as source in the same invocation. Compile that source before decoding the re-export against its public types. Keep source-to-source dependencies in the same batch. The compiler uses the resulting public interfaces for inference and cache lookup. It stores a package in the compiler cache only after inference succeeds without diagnostics.

### Composition checks

**Check the graph being composed.** In the initial rules, check duplicate local names, ambiguity among visible imports, and collisions between local implementations and imported ones. Distinct private library versions keep their own namespaces. The future producer must additionally reject two distinct libraries embedding the same source when they become reachable together. A predecessor and its old dependencies form a separate comparison graph.

| Paths from one root | Result |
| --- | --- |
| `app → A → Common` and `app → B → Common` | Valid when both paths resolve to the same library. Visit `Common` once. |
| `app → A → //shared:json` and `app → B → //shared:json`, where both libraries package that group | Reject at `app`. Name the source package and print one path through each supplying library. |
| `app → //shared:json` as a loose group and `app → A` where `A` embeds that source | Reject at `app`. The local root and `A` would each supply an implementation. |

Use the source file identity to detect the same package wrapped by two different groups, including private members. Use Bosatsu package names to detect duplicate definitions in a library and ambiguous imports wherever both names are visible. Independent private helpers with the same name remain valid in separate library scopes. Compare shared-source claims across different library names. Two published versions of the same named library may contain successive revisions of that source when Bosatsu permits the versions in separate private scopes. Implicit Predef is supplied by the compiler. [Library validation](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala) · [Existing path diagnostic test](../../core/src/test/scala/dev/bosatsu/library/LibConfigTest.scala) · [Library namespaces](../../core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala)

### Private releases and package visibility

A program can link two verified releases of the same Bosatsu library. For example, Left privately imports `shared@1` and Right privately imports `shared@2`. Both releases define `Shared/Api`. If Left and Right each expose only an `Int`, App can import both wrappers. If their public APIs expose their respective versions of `shared`, App sees two versions and compilation must fail. Check the library identity even if the two APIs happen to expose *different* Bosatsu package names from the two versions. The existing `LibConfig.validatePacks` collision check groups its public closure by package name. The import validator also needs a per-consumer check keyed by library name. [Library validation](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala)

- **Import verification (0o, 0s, 0t, 6a).** Key verified artifacts by Bosatsu name and exact version, check the full digest on every edge, and preserve the referring artifact and the edge’s visibility. The one exception is an edge answered by a declared [stand-in release](#stand-in-releases) (0t), whose bytes are checked against its own declaration. Check an incoming descriptor against the verified bytes even on a cache hit. The current library decoder can reuse a name/version without invoking its loader for the second edge. Verify the descriptors before passing a graph to that decoder. Coalesce equal identities with equal verified bytes. Reject different bytes claiming the same name/version. Two `library` tags can use distinct repository names such as `shared_v1` and `shared_v2` with the same `library_name`, and other imports can name either one in their `deps`. The toolchain’s pinned core retains its existing single-identity check. [Library decoder](../../core/src/main/scala/dev/bosatsu/library/DecodedLibrary.scala)
- **Compilation and Gazelle (0l, 0m, 6b).** Expose each imported package’s owning library identity and bind each imported or exposed package relative to its referring package. For each source member, follow its direct imports and their public exposures and maintain a map from Bosatsu library name to the selected release. Keep a witness path for each selection. Inspect public, private and legacy unused-transitive-public descriptor edges for artifact verification. Only the exposures of the selected package bring further interfaces into a member’s type environment. Two distinct releases in one member’s visible closure are an error, including when their projected signature bytes match. Private implementation edges stay in the implementation graph. Gazelle needs a caller-relative package index and an explicit binding when a direct source import has multiple possible providers. Emit real Bazel dependency labels after resolving names.
- **Batches and caches.** Two source members of one group can have disjoint private selections. The action’s declared files are the union of the members’ required files. The per-member binding map must survive selection, inference, cache lookup and package decoding. Carry it beside each local bundle to mixed C emission so that decoding a typed member binds its foreign names in the same context as compilation. In 0m add a declared `--scope-map FILE` to `compile-packages` and the optional projection. Each entry binds a referring member or imported scope and package name to a provider scope and one declared interface file. Derive these bindings from real dependency edges and the verified import index. Partition inference environments when members select different providers for the same package name. The existing nominal type representation identifies a type by package and name, so a single unqualified environment cannot distinguish the two definitions. Today’s v1 file/label map gives diagnostics, and the local resolver indexes providers by package name across the batch. Passing every version’s interface through that unscoped lookup would reject valid private versions. Fingerprint the selected public facts and the bindings needed to interpret them. Keep full implementation digests in artifact verification and linking. Changes behind a wrapper’s private boundary can relink the binary while leaving App’s type check cached. A provider switch visible to the member must revalidate its binding even when the public signatures have identical bytes.
- **Native emission (0n).** Carry both library scopes to C generation. Resolve each imported package in its caller’s scope. Give loose members with different bindings distinct resolution contexts while retaining unique loose package names. Route main and test entries through their member contexts. The library backend already keys compiled code by `(Name, Version)` and includes it in generated non-root global identifiers. The mixed emitter must diagnose missing/ambiguous bindings before emission and must preserve these keys through inlining and tree shaking. Standard native externs use unversioned C symbols. Share one symbol only when both releases select the same verified native implementation with a compatible ABI. Distinct implementations need distinct symbols even if their function signatures match. A native symbol, whether an explicit alias or the standard name, cannot claim a name the generated C defines: an implicit Predef runtime symbol, a retained value's accessor, static cache or initializer, `main`, or a compiler-private `bsts_c_` helper. Diagnose a collision before linking if native bindings cannot be separated. [Library codegen scope](../../core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala) · [Existing external convention](../../core/src/test/scala/dev/bosatsu/codegen/clang/ExternalNamespaceTest.scala)

The compiler-level fixture type-checks two incompatible `Shared/Api.pick` signatures, round-trips the release protos against each wrapper’s own dependencies, and renders both version-qualified symbols in one C translation unit. A host-native smoke test of that translation unit returned the pair `(1, 2)`. The mixed Bazel acceptance fixture must **link and run** the two implementations from pinned files, then expose both versions to one source and reject it with both dependency paths. Repeat with independently bound members in the same group and swap the argument/label order. Warm the worker with a successful binding, switch one visible edge to a conflicting release with byte-identical signatures, and require the same error as a cold compile. A private body edit should still let the outer consumer reuse its signature inputs. [C backend fixture](../../core/src/test/scala/dev/bosatsu/codegen/clang/ClangGenLibraryDepsTest.scala)

### Transitive sets

- Both package and library providers carry `exported_interfaces`, a pair of shared depsets for public signature files and their diagnostic labels. Only `exports` contributes to these sets. `BosatsuPackagesInfo` carries group and source labels, signatures and implementations, groups reachable without crossing a library edge, and the external libraries consumed along those edges.
- An imported `BosatsuLibraryInfo` carries exported signatures, their per-package exposure index, verified implementation files, scoped dependency metadata, native `CcInfo`, and depsets of the releases its `exports` and `deps` supply. A local `BosatsuPackagesInfo` records the same name/exposure data per package and its loose implementation closure. The `bosatsu_binary` consumer accepts either provider in the dependency graph. The optional source library will produce the library provider and record source membership claims.
- Carry structurally shared `depset`s of each group's implementation and of the libraries consumed along its edges. Flatten them only in a composition action: test or binary C emission, or full library assembly. That action checks the graph it composes. Each package needs exactly one supplier, so one source file compiled by two groups, or two files declaring the same package, fails there with the package name and both suppliers' labels. Visit each distinct library once, deduplicate aliases and diamonds by library identity, and verify the full artifact hash before reusing a library. Different bytes claiming the same name/version fail. One root costs O(nodes + edges + memberships) without enumerating every path. Avoid flattening the entire closure in Starlark at each group. [Bazel depsets](https://bazel.build/extending/depsets)
- Run no graph validation per group. Each type check selects interfaces from its direct dependencies and their public closures, so a package supplied by two groups that no single compile sees together cannot produce a wrong build before composition. The case is also rare, because Gazelle assigns each source to one group. Checking at the composition root needs no per-group manifests or validation actions, adds nothing to type-check inputs, and reuses inputs the emission action already reads. The cost is that a duplicate surfaces when something composes the groups, not when one group builds. Keep full-byte identity and release checks at full assembly, import verification and binary composition. `tool validate-graph` remains for build tools without such a composition step; see [File contracts for steps 0e and 0f](#file-contracts-for-steps-0e-and-0f).
- Published libraries identify exported names and dependency descriptors. To read old releases, compute each exported interface’s exposed packages from its typed exports after loading its verified dependency context. Each import's inspection action writes the per-package index from the verified artifacts, and Gazelle reads those outputs. A private package origin may be unavailable in an old release. Portable source-origin metadata on new releases belongs to the deferred producer. [Library format](../../proto/src/main/protobuf/bosatsu/TypedAst.proto) · [Interface derivation](../../core/src/main/scala/dev/bosatsu/Package.scala#L382)

## Interface artifacts and rebuilds

| Artifact | Contents | Consumed by |
| --- | --- | --- |
| `api.bosatsu_package` | Typed implementations of all packages in the local group, including discovered private tests. | Binary and test C emission and optional future library assembly. |
| `api.bosatsig` | Local group package interfaces; each root advertises its checked exposed package names. | Other groups and optional library-interface projection. |
| Imported `.bosatsu_ifacelib` | Exactly the exported package interfaces of the verified library and their exposure index. | Groups requiring those roots by import or exposure. |
| Imported full `.bosatsu_lib` | Published implementations, full descriptors and history. | Import verification and extraction of scoped runtime inputs. |

Keep `Packages` and the repeated root interfaces in `Interfaces`. Emit a deterministic exposure index readable per root before semantic decoding, in the interface encoding or a companion metadata file. References to foreign types, constructors or aliases are resolved against the explicitly supplied interface for their package. A file for X cannot satisfy the required Y provider merely by embedding facts about Y. Preserve required local type/ABI information and canonical ordering. Audit opaque types so decoding an exported interface does not demand an implementation-only package omitted by the checked `exposes`. Handle representation details used only by the native backend in the implementation view. [Wire formats](../../proto/src/main/protobuf/bosatsu/TypedAst.proto) · [JVM reader](../../cli/src/main/scala/dev/bosatsu/IOPlatformIO.scala#L259) · [Interface serialization](../../core/src/main/scala/dev/bosatsu/ProtoConverter.scala#L1765)

In the group signature, each `Interface` carries a present `signatureDependencies` message, including an empty message for a leaf. Its `exposes` names come from the typed exports and are checked again when that root is decoded. Package roots and export declarations have canonical order. A type exported without constructors retains its type parameters and kinds. An exported constructor family retains declaration order, field and default-helper types, and existential parameters. The implementation bundle retains the full definitions. Its imports record whether to reconstruct the canonical public interface. Older implementations omit that field and keep their full import view.

`tool compile-packages` also reads unindexed signatures written by `tool check`. For a selected legacy root, it derives dependencies from locally owned exports and the identities of re-exported definitions. It follows those owners before decoding the complete root. Legacy local-table pointers to foreign definitions bind to the explicitly supplied owner. Both formats require an explicit provider for each external package in that closure. For library inputs, `tool check` validates the dependency descriptors and passes the raw exported interfaces to the same selection step. The compiler checks public type schemes against the resolved owners’ kinds before consulting the consumer cache. Names written in source still follow the ordinary import rules. The [strict checks](#strict-deps-and-exposes) apply to the original providers before projection. The optional label map annotates the original files.

The import projection reads verified dependency files when necessary to decode legacy libraries. Derive the exposure index from typed exported referants; the compiler drops the source-only `exposes` declaration when creating an interface. The existing `tool extract-iface` clears only implementations and retains VCS identity, private dependency descriptors and history. Project just the exported signatures and exposure names for consumers. A future source-library writer can produce byte-identical interfaces with the same encoder. [Typed interface](../../core/src/main/scala/dev/bosatsu/Package.scala#L382) · [Current extractor](../../core/src/main/scala/dev/bosatsu/tool_command/ExtractIfaceCommand.scala)

A compile action takes direct signatures and their public signature closures. A change to an unused implicit candidate can invalidate the action even though the compiler skips its entries. A private body change in P can change the final binary without rechecking A. A public type change in exposed Y legitimately invalidates A even if X's own signature bytes are unchanged. An unrelated export in a wide Y interface can be filtered by the projection below. No runtime bundles, release hashes or predecessor metadata enter the compile key. [Bazel action inputs and caching](https://bazel.build/remote/caching)

## Bazel rule usability and providers

| Issue exposed by the review | Rule contract |
| --- | --- |
| Language exports and Bazel visibility serve different consumers. | Give each cross-directory library a Bazel `visibility` declaration, as in the Common example. `exports` controls the Bosatsu names visible through that library. Generate public `@name//:lib` targets for intentionally exposed imported libraries. Forward standard Bazel attributes, including `visibility`, `tags` and platform constraints, through macros. [Bazel visibility](https://bazel.build/concepts/visibility) |
| A binary is runnable; an imported library exposes several artifacts. | Return the target executable and its runfiles for the binary. Consumers choose signature/implementation fields from the providers. Offer explicit interface and full output groups for imports. Only a future publishable source library needs a publish launcher and deployment runfiles. [DefaultInfo](https://bazel.build/rules/lib/providers/DefaultInfo) · [Runfiles](https://bazel.build/concepts/runfiles) |
| Graph checks can force the full closure to build or leak into type-check keys. | Register no per-group validation actions. At each test, executable or full library root, the emission or assembly action checks the graph it composes, as described in [Transitive sets](#transitive-sets). Keep implementation digests outside package type-check inputs. Import verification and full assembly still check byte identity. |
| The source of an input and the machine a tool runs on can differ. | Accept group and imported-library providers on `deps`. Use the pinned JVM compiler on the execution platform and the registered C toolchain/sysroot on the target platform. Propagate native requirements as wrapped `CcInfo`. [Toolchains](https://bazel.build/extending/toolchains) · [C++ integration](https://bazel.build/configure/integrate-cpp) |
| A first-party library and an imported library must expose identical downstream APIs. | Project imports to the same compile and C-generation artifacts as source libraries. Carry native bindings explicitly when an import needs user-provided externals. Report missing bindings at binary assembly with the originating package and symbol. The consumer example in CI must register the pinned native toolchains and build without a host compiler fallback. |
| Tests live beside the functions they exercise. | Ship the explicit `bosatsu_test` rule in the initial suite. Use the package label for dependencies and the test label or a wildcard for `bazel test`. [In-package testing](#testing-private-functions-in-the-same-package) |

Expose `library_name` with the Bazel target name as its default so a version-specific label can keep a stable Bosatsu identity. Report both labels when two releases of a logical library are visible to the same package, or two artifacts claim one name/version with different bytes. Pin `.bazelversion` and the module/toolchain versions in the external consumer fixture. Start CI with the fixture's Bazel 9.2.0 and qualify other versions explicitly.

Use real label edges for dependencies. Package names come from source headers and verified imported interfaces. Starlark cannot discover them by opening generated files during analysis. Use each group’s own `srcs`; Gazelle generates labels across BUILD directories. In the producer phase, `previous` is a separate edge outside the current dependency graph. [Bazel rules and phases](https://bazel.build/extending/rules) · [Depsets](https://bazel.build/extending/depsets)

## Action inputs and cache invalidation

A Bazel target dependency makes another target's providers available. Each action chooses the particular files its result needs. Passing a library's entire `DefaultInfo.files`, executable runfiles or descriptor to a type-check action defeats interface caching. Use `FilesToRunProvider` for executable tools and distinct fields for Bosatsu data. Pin the compiler jar, JRE and options; changing a tool is a legitimate invalidation. Use deterministic argument ordering, execroot-relative paths and a fixed environment. Keep wall clocks, inferred Git revisions, credentials, host home directories and global infer caches out of build actions. Disable volatile stamping by default. If a release embeds an explicit VCS ID, confine that input to assembly. Use stable output names for interface files independent of release version. Changes to labels, toolchains, configurations and repository paths can still change the action key. [Bazel remote caching](https://bazel.build/remote/caching)

| Action | Inputs that should affect its key | Outputs and expected invalidation |
| --- | --- | --- |
| Header scan and interface selection | Sources for the scan. For selection, stable header imports/exposures and one interface per declared provider. | Validate the required closure before projecting. Emit one narrowed interface per used label; a body edit can leave header data unchanged. |
| Group compilation | Sources, direct and inherited signatures or their narrowed projections, the declared export paths, their label map, caller-relative scope bindings for mixed graphs, compiler and semantic options. | Typed package bundle and group signature with exposure metadata. Byte-identical inputs preserve dependent cache hits. |
| Imported interface projection | The pinned full library and necessary verified dependency data for decoding. Later the source-library projection takes member signatures and export names. | Stable exported interfaces and per-root exposures. Metadata-only changes may rerun projection while leaving its output identical. |
| Full library assembly (producer phase only) | Member implementations, dependency descriptors/required full artifacts, release attributes and predecessor/comparison inputs. | Full `.bosatsu_lib` and descriptor. Absent from the local monorepo binary path. |
| Binary C emission | Root and reachable group implementations with their group labels, library-scoped implementation bundles, symbol-resolution graph, scope identities, selected main, and codegen options. | Deterministic C, or a diagnostic naming a package supplied by two groups and both labels. Source-built libraries can expose their existing implementation bundles. For imports, extract the equivalent runtime view from the verified full file. Serialize only the membership, resolution, version and code that affect C emission. Keep history, mirror URIs, docs URLs and predecessor descriptors out of this action. A version change can legitimately change generated identifiers. [Library namespaces](../../core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala) |
| Native compile and link | Generated C, actual headers, runtime/extern implementations and archives, target C toolchain and link options. | Native binary. With the jar, JRE, signature inputs and Bosatsu configuration fixed, changing an isolated native flag or runtime build input preserves group compile hits. Changing the jar bytes legitimately invalidates those actions, including when the only changed jar field is the embedded runtime digest. |
| Test C emission and execution | Emission uses the selected root bundle and binary implementation graph. Bazel's test action uses the linked harness, runfiles and test configuration. | A private assertion edit recompiles its group and can regenerate C. Identical signatures keep downstream type checks cached. A production emitter reading the changed bundle can rerun. Identical generated production C preserves downstream native cache hits when all other inputs match. Test data alone can invalidate the test result without recompiling the group. |
| JSON rendering | Selected root and binding, reachable implementations and scope metadata, optional JSON input files in argument order, compiler jar and execution JRE. | One JSON file. An implementation-only edit can rerun rendering while dependent type checks use their cached signatures. Changing an input JSON file reruns rendering independently of Bosatsu compilation. |

**Optional cache narrowing.** The compiler always selects required roots before semantic decoding. For large groups or imports, `tool select-interfaces --error-unused-interfaces` resolves the same import/exposure closure against the declared files and checks it before filtering. Emit one projection per required label, preserving attributed package names and the type facts needed along exposure paths. An exposed-only provider counts as used. Keep all its required API facts whenever finer slicing cannot be proved sound. Skip the extra action for small groups when it costs more than it saves.

**How to verify it.** Use `aquery` to inspect the declared actions/inputs and `--execution_log_json_file=<path>` or the compact log to check which spawns actually ran. Use a clean output base with a populated disk or remote cache to test cache portability separately from incremental builds in the same output base. Test a no-op; a private body edit; an unrelated export edit; an imported type change; a URI/history-only edit; a native flag edit with a byte-identical compiler jar; and a rebuilt compiler jar that embeds a different runtime digest. Compare generated bytes and execute the resulting binary when behavior should change. [Bazel action query](https://bazel.build/query/aquery) · [Execution logging](https://bazel.build/reference/command-line-reference#flag--execution_log_json_file)

A temporary **Bazel 9.2.0** two-action fixture used an actual sandboxed JSON worker, a producer with separate signature/implementation outputs, and a consumer that read the signature alone. The cold build executed both worker actions; a body edit executed only the producer; a signature edit executed both; a no-op executed neither. A second sandboxed fixture exercised the Bosatsu jar’s strict compiler and graph validator. A no-op executed zero of four actions. Editing a private body and a direct child’s outgoing edges executed only the producer compile and full graph check. Editing the public type and group membership also executed the consumer compile and local check. The release toolchain, mixed-version import actions and remote cache still need the end-to-end tests below.

## Downloads and the C runtime

1. **Select the release toolchain.** The release workflow produces `bosatsu.jar`, core library bytes, the runtime source archive, the compatibility manifest specified below and checksums. Launch the verified jar with the pinned execution-platform JRE. The release builds the jar with Java 17; the recursion check decides its Int obligations in Scala, so the jar carries no solver. Include a recursion-checking fixture on both execution OSes. [Release workflow](../../.github/workflows/release.yml) · [Compiler dependencies](../../project/Dependencies.scala)
2. **Build the C dependencies from their pinned sources.** The archive’s `c_runtime/deps.json` already selects thread-safe BDWGC 8.2.8 and libuv 1.52.1 and gives BLAKE3 hashes. In the rules' catalog, index each upstream SHA-256 by dependency name and the manifest's BLAKE3 content hash. Both digests describe the same upstream file: CI's `c-runtime install` checks the BLAKE3 digest and the Bazel harness downloads the same URL against the SHA-256. This lookup works with an unreleased local compiler/runtime pair. When a local runtime selects new upstream bytes, add the corresponding checksum entry before building it. Use Bazel repository downloads with hash verification, then target-configured build actions for the static archives. Build both with plain `cc_library` targets instead of their CMake builds, so no CMake, Ninja or configure step runs: BDWGC as its single translation unit `extra/gc.c` with the definitions its CMake configuration produces, and libuv from a BUILD file derived from the Bazel Central Registry's overlay. Carry through the BDWGC thread settings, consumer `GC_THREADS` define, macOS `NO_DESC_CATCH_EXCEPTION_RAISE`, libuv static build, and target-specific system link inputs. [Dependency manifest](../../c_runtime/deps.json) · [Current recipes](../../core/src/main/scala/dev/bosatsu/cruntime/VendoredDeps.scala) · [Bazel download rules](https://bazel.build/rules/lib/repo/http) · [C runtime BUILD files](../../rules_bosatsu/private/c_runtime)
3. **Build the Bosatsu runtime as a target `cc_library`.** Take the runtime, external implementations, public and internal headers from the matching archive: `bosatsu_runtime.c` and every `bosatsu_ext_*.c`, the archive Makefile's `bosatsu_platform.a`, by glob within the pinned archive, with `*_internal.h` kept private. Both generated headers are tracked and can be consumed directly. Propagate includes and link requirements via `CcInfo`. A source group can type-check external declarations before their native implementations are configured. At the native milestone, groups or libraries supplying external implementations can opt into `native_deps` and propagate their `CcInfo` to the final link. Explicitly adding a C target can require native toolchain analysis. Its files stay outside the Bosatsu compile action. The existing Makefile and installer discover host tools, paths, and platform state. Port their flags and source membership into Bazel targets. [Runtime Makefile](../../c_runtime/Makefile) · [C backend external symbols](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala)
4. **Pin everything that executes or supplies headers.** Register the exec JRE, C compiler, assembler, archiver, linker and target sysroot. Drive platform selection from Bazel constraints. Disable host discovery and configure-time execution of target programs when cross-compiling. Verify in a network-disabled execution environment with no ambient Homebrew, pkg-config, `.bosatsuc`, Git, or system GC/uv. The rules consume whichever C toolchain the build registers. The qualification registers hermetic_cc_toolchain, whose zig compiler supplies libc headers and link stubs for Linux and macOS targets, so macOS needs no Xcode SDK, and it checks that every header a C compile reads comes from that toolchain or the pinned sources. Static GC and libuv still link against the target OS's declared system ABI. [Bazel toolchains](https://bazel.build/extending/toolchains) · [hermetic_cc_toolchain](https://github.com/uber/hermetic_cc_toolchain)

Third-party imports use the download repositories and `bosatsu_import` rule above. Materialize per-import metadata and semantic interfaces separately so download locations stay outside compile keys. Preserve private version scopes during native linking. [Library format](../../proto/src/main/protobuf/bosatsu/TypedAst.proto) · [Dependency decoder](../../core/src/main/scala/dev/bosatsu/library/DecodedLibrary.scala)

### Compiler, core and runtime manifest

A toolchain release names **one tested combination** of the deploy jar, the core `.bosatsu_lib` and the compressed C runtime source archive. The proposed release pipeline writes a detached manifest after producing all three. The rules catalog maps the release to the manifest URI and its reviewed SHA-256. An unreleased CI build can supply a local manifest and its trusted SHA-256. Verify the manifest first and verify each artifact against its entry before use. An individual local pin must agree with the selected manifest. The core version is its own library version and can differ from the compiler release. This release manifest describes distributable bytes. The per-target `--runtime-manifest` passed to C emission describes the resolved program or test graph.

```json
{
  "schema_version": 1,
  "compiler": {"uri": "<deploy jar URI>", "sha256": "<jar digest>"},
  "core": {
    "library_name": "core_alpha",
    "version": "<core library version>",
    "uri": "<core .bosatsu_lib URI>",
    "sha256": "<full core library digest>"
  },
  "c_runtime": {"uri": "<runtime archive URI>", "sha256": "<compressed archive digest>"},
  "core_sources": {"Bosatsu/Prog": "<SHA-256 of the exact Prog.bosatsu release source>"}
}
```

Version 1 requires the listed top-level fields; `core_sources` may be omitted or set to `null`. Each `sha256` value, including every source entry, is a bare 64-character hexadecimal digest; do not include a `sha256:` prefix. The `uri` fields are required nonempty descriptive values and are not fetched by `tool verify-toolchain`.

`core_sources` is optional. When the release supports building standard packages from source, list the digest of every supported replacement under its Bosatsu package name. Check the source bytes and declared name using the same snapshot the compiler reads. Propagate the verified origin to native composition. Reject unlisted or modified replacements and two providers of the same core package in one linked scope. This keeps the all-source mode available for matched sources.

Reserve the selected core library identity for the toolchain. Diagnose a third-party root tag claiming that identity and point the user to the core label. The stable label `@bosatsu_toolchains//:core` provides the verified core library's exported interfaces and scoped implementations. A group importing a core package gets the interface through its direct `deps`. A third-party dependency referring to core must resolve to this manifest’s library identity and full digest, including on private paths. Coalesce identical references at link time and reject a conflicting core with a dependency path. A core version string or an independently valid replacement SHA-256 alone cannot establish compatibility. The compiler recognizes `Bosatsu/Prog::Main` and `ProgTest`, and the C runtime implements that package’s external declarations. [Prog source](../../test_workspace/Prog.bosatsu) · [C runtime implementations](../../c_runtime/Makefile) · [Compiler main selection](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangTranspiler.scala#L756)

Fetch and validate only the parts a target consumes. A Predef-only group can use a jar and JRE alone. A core consumer verifies the jar and core, and type-checks against the projected signature without fetching the C runtime. Native composition verifies the jar, runtime and any core artifact or matched core sources it uses before linking. Keep the complete release manifest and full core digest outside ordinary package compile keys. Identical projected signature bytes preserve downstream cache hits when the jar and other compiler inputs are fixed.

**`tool verify-toolchain` policy.** Run `tool verify-toolchain --manifest FILE --compiler-jar FILE --out STAMP`, adding either one `--core-library FILE` or one or more `--core-source FILE` options, and adding `--runtime-archive FILE` for native actions. Binary and source core modes are mutually exclusive. The compiler jar is always checked. The command reads and checks only the requested core and runtime files, so compiler-only verification succeeds when unused files are absent. Binary core verification checks its full SHA-256 and embedded library name/version. Source verification reads each file once, checks that its declared package name appears in `core_sources`, then checks that same byte snapshot against the listed SHA-256; unlisted packages, changed source bytes, and duplicate package providers fail. Runtime verification checks the compressed archive against the manifest. If the running jar advertises `BuildInfo.cRuntimeArchiveHash`, its existing `blake3:<hex>` or `sha256:<hex>` digest must also be valid and match the archive. An empty development stamp is accepted only with the explicitly selected, caller-trusted manifest; a malformed or conflicting nonempty stamp fails when a runtime archive is requested.

The launcher must authenticate the selected manifest pin and candidate jar before executing the candidate. The verifier cannot use successful self-inspection to authenticate an untrusted manifest or the jar that is already running. The operation is offline: it never fetches manifest URIs, invokes a compiler, installs a runtime, or resolves dependencies. It emits the success stamp only after every requested check succeeds; failure leaves an existing stamp unchanged and creates no new one. Keep the full manifest and implementation digests out of ordinary signature-only compile inputs.

The success stamp path must not alias the manifest, compiler jar, or any requested core or runtime input. The command rejects identical paths and filesystem aliases before publishing the stamp, preserving all declared inputs.

Verification returns an `Output.AtomicDoc`, reported through `PlatformIO.writeDocAtomic`. On Scala.js this path stages complete content in an owned directory beside the resolved destination and cleans the whole staging directory on success or failure. Node's filesystem API cannot copy ACLs: an existing identical `ok` stamp stays in place, while an existing stamp with different contents causes publication to fail before replacement with `cannot preserve output access controls`. The stamp and its access controls remain unchanged. This limitation is confined to atomic publication; ordinary Node `writeDoc` callers, including show/deps, transpilation and library builds, retain their existing in-place overwrites, inode and access controls. JVM atomic documents use the existing `StagedOutputs` mechanism and join the file runner's request transaction when one is present.

### Local toolchain inputs

A compiler-only workspace can select an unreleased jar with this MODULE declaration. The pinned JRE comes from the compiler toolchain: rules_java's JDK 17 for the execution platform, selected by the toolchain itself rather than by `--tool_java_runtime_version`, which Bazel 9.2.0 defaults to `remotejdk_11`. The release jar needs Java 17. [Toolchain rule](../../rules_bosatsu/private/toolchain.bzl) · [JRE selection](../../rules_bosatsu/private/BUILD.bazel)

```starlark
bosatsu.toolchain(
    compiler_jar = "//ci/artifacts:bosatsu.jar",
    compiler_sha256 = "<64 hex digits from the jar build>",
)
use_repo(bosatsu, "bosatsu_toolchains")
register_toolchains("@bosatsu_toolchains//:compiler")
```

For a full local toolchain, add the manifest and local artifact overrides to the same tag. Supply the files from a previous CI step. Their paths can differ across machines.

```starlark
bosatsu.toolchain(
    release_manifest = "//ci/artifacts:bosatsu-toolchain.json",
    manifest_sha256 = "<SHA-256 from the producing job>",
    compiler_jar = "//ci/artifacts:bosatsu.jar",
    core_library = "//ci/artifacts:core_alpha.bosatsu_lib",
    c_runtime_archive = "//ci/artifacts:bosatsu-c-runtime.tar.gz",
)
```

The full declaration replaces the jar-only tag. The pinned manifest supplies all three expected artifact digests. Register `@bosatsu_toolchains//:runtime` and the target C toolchain when building native targets. For a catalog release, `version` selects the manifest and supplies default download locations. `version` can be combined with local manifest and jar inputs to supply pre-provisioned copies of a catalog release. Any explicit artifact pin must equal the manifest entry. The standalone jar-only form remains sufficient for groups using implicit Predef. A request for core or native code with that form must identify the missing release manifest. Stage 1 accepts the `version`, manifest and jar attributes, stage 2a adds `core_library` and `core_library_path`, and stage 3 adds `c_runtime_archive` and `c_runtime_archive_path`. Only the root module's tag is used, and it must declare exactly one. [Extension](../../rules_bosatsu/extensions.bzl) · [Catalog](../../rules_bosatsu/private/catalog.bzl)

Labels identify individual source files declared, for example, with `exports_files`. For provisioned files outside the workspace use `release_manifest_path`, `compiler_jar_path`, `core_library_path` or `c_runtime_archive_path` with an absolute path. For each input choose a label or a path. Preserve the same digest checks for both forms. The files must exist when repository resolution starts.

Give the manifest, jar, core and runtime separate repository inputs with stable labels. Compiler-only registration can read the manifest when supplied and select the jar entry without fetching core, runtime, GC, libuv or target C tools. Materialize the core projection only when requested. This separation also applies to local paths.

**Verification.** For remote artifacts use the repository downloader with the expected SHA-256. For a local label or path, resolve and `watch` the selected source file in a repository rule. Invoke an independently pinned repository-host helper through `repository_ctx.execute`. Ship that helper with the rules for each supported host so it is available before analysis, including on a provisioned offline machine. The rules ship [`HashCopy.java`](../../rules_bosatsu/private/HashCopy.java) and run it as a single-file program on the rules_java JDK 17 pinned for the host (Linux or macOS, x86_64 or aarch64); after prefetch that JDK comes from the repository cache. The helper streams the file once, copies and hashes the same bytes into a temporary file in the generated repository, compares the expected SHA-256, and renames the verified snapshot into place only on success. A missing file or mismatch aborts resolution, reports the path and, on mismatch, both digests. Extract only the verified snapshot. This path uses neither a downloader nor a cached copy of the artifact, even with a warm repository cache. When a manifest is selected, Starlark reads only its schema version, its compiler pin and, when a group uses core, the core library's name, version and pin. After the jar matches its pin, the compiler repository runs the jar's `tool verify-toolchain --manifest … --compiler-jar …`, so the compiler's own reader checks the whole manifest before any build uses it. Every core action runs that compiler, so none can run before the check passes. [Local file watching and execution](https://bazel.build/rules/lib/builtins/repository_ctx#execute) · [Bazel 9.2.0 download-disable check](https://github.com/bazelbuild/bazel/blob/9.2.0/src/main/java/com/google/devtools/build/lib/bazel/repository/downloader/DownloadManager.java#L303)

The runtime input is the release-format tarball containing `c_runtime/`, including headers, sources and `deps.json`. Hash the compressed file, then unpack the verified snapshot. Build the runtime, GC and libuv for the target with the same rules in both modes. Give the jar, core library and runtime separate canonical labels and stable exec paths. The compiler action uses the verified jar, exec JRE and required interface files. Native actions use the verified runtime sources and target toolchain. Absolute host paths and the method of acquisition stay out of action arguments and generated manifests, including worker startup flags. Remote executors receive declared inputs from Bazel.

**Offline fixture.** With Bazel 9.2.0, a disposable repository rule watched an external binary file and invoked a pre-provisioned copy-and-hash helper under `--repository_disable_download`. The first query succeeded with a fresh output base and an empty cache for the selected artifact. Changing the file at the same path made the next query fail with the expected and actual SHA-256 digests. The toolchain acceptance tests repeat this for the manifest, jar, core library and runtime tarball.

**Native compatibility.** Consume a success stamp from `tool verify-toolchain` before producing a native executable. Verify the jar and selected core/runtime inputs against one trusted manifest. For binary core, also check the library’s internal name and version. Compare every reachable reference to core with the manifest, even if a transitive library declares it private. For matched source mode, verify the manifest’s source entries in place of the core binary. When the jar advertises `BuildInfo.cRuntimeArchiveHash`, verify that additional digest against the compressed archive and reject a malformed or conflicting value. An unstamped development jar can use its explicitly pinned CI manifest. Identify the artifact, expected and actual identity or digest, and dependency path on failure. Jar-only builds do not depend on the native stamp. [Existing runtime hash reader](../../core/src/main/scala/dev/bosatsu/cruntime/Command.scala#L107)

**GitHub CI handoff.** The compile-only job can stage just the deploy jar and its SHA-256. For a complete toolchain, archive `c_runtime/` once, embed its BLAKE3 with `BOSATSU_C_RUNTIME_HASH` when assembling the jar, and compile the core library with that jar. Generate the detached manifest from the finished files and the matching source snapshot. Exercise the exact combination with a native test and program that call core externs, then publish the manifest with the qualified artifacts or pass its SHA-256 and local files to the Bazel CI job. The compiler build can finish before the core digest exists. [Release workflow](../../.github/workflows/release.yml) · [Embedded runtime hash](../../build.sbt#L261)

**Release production and qualification (0q).** The release and the Linux `testC` CI job produce the tuple in the same order:

1. `prepare` archives `c_runtime/` once and records its BLAKE3; `testC` records a `sha256:` stamp, which the jar also accepts.
2. `build_cli` assembles the jar with that stamp, copies it once to `bosatsu.jar` and writes `bosatsu.jar.sha256`. These two files are the compiler-only handoff: they never wait for core or the runtime.
3. `scripts/publish_bosatsu_libs.sh` builds core with that exact jar: `BOSATSU_JAR` selects it for every fetch and publish, so no newer assembly can replace it. The release job no longer assembles a second jar.
4. `scripts/write_toolchain_manifest.py` writes the version-1 manifest from the final jar, full core bytes, compressed archive and `test_workspace/Prog.bosatsu`, the one supported source replacement. It reads the core's name and version from the library bytes and prints the manifest's SHA-256, which the job stores beside it as `bosatsu-toolchain.json.sha256`. The manifest holds no digest of itself.
5. Preparation installs the native runtime from the same archive. `scripts/qualify_toolchain.py` then checks the manifest and jar against their pins before launching the jar, and runs every file command in a fresh action directory holding only declared inputs, with an absolute JVM path, an empty `PATH`, a read-only home and `-Djna.tmpdir` pointing at a private writable directory. Replacing an existing output loads JNA to carry over the output's access controls; without that property JNA would try to extract its library under the read-only home.
6. Each command runs standalone, through `bazel-worker @params` and through a persistent worker, and must give the same status, diagnostics and output bytes. The script verifies compiler-only and compiles a Predef-only group with core and runtime absent. It inspects the core, compiles `Qual/Main` (a `Bosatsu/Prog` program) and `Qual/Test` (a `ProgTest` calling core's Prog externals) against the verified core interface, emits C for both, and links and runs them with the runtime built from the archive. It repeats this from the matched Prog source. In both modes the program exits 7, a rebuild with changed bytes replaces the existing outputs and exits 8, and a failed request between the builds leaves earlier outputs untouched. A substituted jar, core with the same name and version, runtime archive, tampered source and unlisted source are each rejected by `verify-toolchain` or `emit-c`, so nothing is linked.
7. Only after qualification passes does the release stage the manifest and its pin with the other assets, include them in `SHA256SUMS` and `B3SUMS`, and create the GitHub release.

A full local handoff is the manifest with its SHA-256 and the three files it names; a compiler-only handoff is `bosatsu.jar` with `bosatsu.jar.sha256`. Qualification shows only that these exact files work together. It does not show that an arbitrary native implementation behaves like the standard one: the Int64 rewrites, declaration checks, reserved `Bosatsu/` packages and provider obligations above still govern that. [Manifest writer](../../scripts/write_toolchain_manifest.py) · [Qualification](../../scripts/qualify_toolchain.py)

CI generates test executables the same way. `scripts/emit_c_tests.py` compiles sources with `compile-packages`, emits C with `emit-c --test-packages` from the bundles alone, then compiles, links and runs it as a separate step, optionally under a run prefix such as Valgrind. It replaces `tool transpile ... c` in Linux `testC`, `scripts/test_c_sanitizers.sh` and `scripts/test_c_valgrind.sh`. The interactive `tool check`/`tool transpile` commands, Python transpilation and the `bosatsuj test`/`build` smoke checks stay. [Compiled-bundle test runner](../../scripts/emit_c_tests.py)

## Compiler implementation checklist

Make `bosatsu tool` the file-oriented interface to the released jar used by Bazel and Make. These commands and flags are proposed. Preserve the existing engine and migrate its repository callers and tests when replacing low-level verbs. Build actions take named files, write only declared outputs, and run offline. Import pinning and deployment run outside the worker. [Current tool dispatch](../../core/src/main/scala/dev/bosatsu/tool_command/ToolCommand.scala) · [CI callers](../../.github/workflows/ci.yml)

### Commands and files

The consumer milestone needs `headers` (the reference for Gazelle's Go header reader), `compile-packages`, `inspect-library`, `verify-toolchain`, `emit-c` and the worker dispatcher. Bazel checks graphs at composition, so it does not call `validate-graph`; that command and the proposed `graph-node` serve other build tools. `select-interfaces` is a cache optimization. Source library projection/assembly, history lookup and deployment can ship later.

| Command or entry point | Required behavior |
| --- | --- |
| `tool headers --src FILE ... --out FILE` | Batch-read source headers using Bosatsu's parser. Emit a versioned, sorted list of path, declared name, imports and `exposes` for interface selection. Gazelle parses headers in Go and is checked against this output; see [Keeping the Go header reader in sync](#keeping-the-go-header-reader-in-sync). Explicit files support sources generated by other Bazel rules. [DepsCommand](../../core/src/main/scala/dev/bosatsu/tool_command/DepsCommand.scala) · [PackageResolver](../../core/src/main/scala/dev/bosatsu/tool/PackageResolver.scala) |
| `tool select-interfaces` | Take `--headers`, the same interface roles as `compile-packages`, a declared `--projection-map` of file/label/output, and `--error-unused-interfaces`. Follow per-package exposures to closure before projecting. Emit one narrowed file per required label. Report extra providers and missing exposure paths. |
| `tool generate-protobuf` | Read one `--descriptor-set` and repeated `--dependency-descriptor-set` files. Write one explicit `--out` per direct file in sorted logical import path order. |
| `tool compile-packages` | Take repeated `--src` files, [direct, implicit and exported interface declarations](#strict-deps-and-exposes) and optional `--interface-labels FILE`. Mixed graphs add `--scope-map FILE` with the dependency context and toolchain manifest in 0m. Index names/exposures in raw bundles and decode only reachable entries. Attribute each selected package to its declared file and label. Compile in emit mode and write `--packages-out` and `--sig-out`. Predef is implicit. [CompilePackagesCommand](../../core/src/main/scala/dev/bosatsu/tool_command/CompilePackagesCommand.scala) · [PackageBindings](../../core/src/main/scala/dev/bosatsu/tool/PackageBindings.scala) |
| `tool library-interface` (producer phase) | Project selected exported package names from local member signatures to the canonical interface format used by imports. |
| `tool inspect-library` | Verify the pinned release and derive exported signatures, the per-root exposure index, a scoped implementation view, membership and the descriptor. Compute exposure metadata from decoded typed exports for existing OSS artifacts. Check the caller's declared direct edges against the descriptor (0s). Keep projections independently requestable. |
| `tool validate-graph` | Take `--root`, repeated `--node` manifests, and `--out`. Distinguish direct visibility, loose membership, library boundaries and the separate history graph. Report the two actual paths for a conflict. Support a small declared validation output. Share this validator with full assembly and binary composition where byte identity matters. Bazel runs no separate validation action: its composition actions apply these checks. Other build tools call the command directly. |
| `tool graph-node` (proposed) | The dual of `validate-graph`. Take a group `--label`, its `--src` files and repeated `--dep LABEL=MANIFEST` edges, read the source headers, and write the group's node manifest (`--node-out`) and membership file (`--members-out`). A build tool without Bazel's providers can then validate a group graph with the jar alone, instead of reading package names with another tool. Bazel does not need it. |
| `tool assemble-library` (producer phase) | Use `--manifest`, `--out` and `--descriptor-out`. Read group implementations, expected public interface, direct public/private dependencies, resolution-only inputs, metadata and optional predecessor via an explicitly declared assembly manifest. Validate local/explicit versions, stamped dependency hashes, URI closure and SemVer rules; compute history using `nextHistory`. Emit the full artifact and its external descriptor. [AssembleCommand](../../core/src/main/scala/dev/bosatsu/tool_command/AssembleCommand.scala) · [LibConfig](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala) |
| `tool verify-toolchain` | Take `--manifest FILE --compiler-jar FILE --out STAMP` and the inputs requested by the target: `--core-library FILE` or checked `--core-source FILE` entries, and `--runtime-archive FILE` for native builds. Verify component SHA-256, core name/version or source identity, and any advertised jar/runtime digest. Write the stamp only on success. The caller must verify the manifest pin and jar bytes before launching this tool. |
| `tool emit-c` | Require `--runtime-manifest`, `--out` and exactly one complete root selector: `--test-packages FILE`, or `--main-packages FILE --main-package NAME`. The test bundle selects private or public entries from that bundle. The program pair selects a package that must belong to its named bundle. Reuse decoded packages, preserving scope and entry order; validate the native Main layout. Supply effective Predef, declared external bindings and generated headers. Emit C and leave native compilation, linking and test execution to Bazel. The emitter invokes no host C compiler and installs no runtime. [RuntimeCommandSupport](../../core/src/main/scala/dev/bosatsu/tool_command/RuntimeCommandSupport.scala) · [EmitCCommand](../../core/src/main/scala/dev/bosatsu/tool_command/EmitCCommand.scala) · [ClangTranspiler](../../core/src/main/scala/dev/bosatsu/codegen/clang/ClangTranspiler.scala) |
| `tool render-json` | Take `--manifest FILE --main PACKAGE::BINDING --out FILE` and optional JSON argument files or a traverse file. Evaluate the binding in its checked scope and publish a single JSON file. [Stage 7](#generating-and-transforming-json-with-bosatsu_json) |
| `tool history` (producer/history phase) | Start at a verified artifact and resolve a requested version over authenticated links. Provide a declared-file resolver for hermetic use and separate it from interactive URI fetching. Distinguish unavailable bytes, a bad digest and a version outside the lineage. |
| `tool bazel-worker` | Add one-shot param-file and persistent JSON modes as specified below. Dispatch the allowed file operations in process. Supply a request-local diagnostic sink, file context, exit code and scratch lifetime. |
| `tool inspect-library --descriptors-only` | Read a verified file and return its identity and dependency descriptors, including hashes, mirror URIs and visibility, for the optional import pinning tool. The full inspection mode, which the `bosatsu_import` action runs, derives exported interfaces and exposures after the verified dependency context is available. Both operations take files. Bazel handles acquisition. |
| `tool publish-artifacts` (producer phase) | `--manifest FILE` verifies the prepared closure and deploys in dependency order outside the worker. |

### Caller-relative scope maps (0m)

Mixed `compile-packages` and `validate-graph` calls take `--scope-map`,
`--dependency-context`, and `--toolchain-manifest` together. The scope map is a
version-1 declaration of local members, their direct package edges, imported
library interfaces, and the provider chosen for each caller/package pair. For
example:

```json
{
  "schema_version": 1,
  "members": ["App"],
  "dependencies": [
    {
      "from": {"kind": "member", "package": "App"},
      "package": "Left",
      "to": {"kind": "library", "identity": {"name": "left", "version": "1.0.0"}}
    }
  ],
  "imports": [
    {
      "identity": {"name": "left", "version": "1.0.0"},
      "signature_path": "imports/left.sig",
      "exposures_path": "imports/left-exposures.json"
    },
    {
      "identity": {"name": "shared", "version": "1.0.0"},
      "signature_path": "imports/shared.sig",
      "exposures_path": "imports/shared-exposures.json"
    }
  ],
  "bindings": [
    {
      "referrer": {"kind": "member", "package": "App"},
      "package": "Left",
      "provider": {"kind": "library", "identity": {"name": "left", "version": "1.0.0"}},
      "interface_path": "imports/left.sig"
    },
    {
      "referrer": {"kind": "library", "identity": {"name": "left", "version": "1.0.0"}},
      "package": "Shared/Api",
      "provider": {"kind": "library", "identity": {"name": "shared", "version": "1.0.0"}},
      "interface_path": "imports/shared.sig"
    }
  ]
}
```

`members` must match the source packages. `dependencies` contains only local
member edges; the compiler derives those edges from source imports and
`exposes` declarations and compares them with the map. `imports` names each
library scope, its declared signature file, and the exposure projection that
`inspect-library --exposures-out` wrote for it. Labels for these signatures,
like every other direct or implicit interface file, come only from
`--interface-labels`. `bindings` records caller-relative providers for both
local imports and imported exposures. A scope is `member` or
`local-signature` (each with its `package`), `library` (with exact name and
version), or compiler `predef`. Library and local-signature bindings require
an `interface_path` present in the direct or implicit inputs; source-member and Predef
bindings name their package owner directly. Every scope-map object rejects
unknown fields, as do group manifests.

A `local-signature` scope is a package compiled separately from the current
batch, such as an earlier `compile-packages` output. Its binding names the one
declared signature file containing the package. That file is an `Interfaces`
protobuf, as written by `compile-packages --sig-out`. Each `Interface` entry
identifies its package through a 1-based index into its own string table.
A selected local-signature package must appear in exactly one declared file
and must be compiled outside the current batch. The file can contain unused
entries, including old signatures for current source members. Only the
selected package and its recorded `exposes` enter the closure. Each exposure
requires a binding with the `local-signature` scope as referrer. The binding
selects its provider and can refer to a current-batch source member.

```json
{
  "referrer": {"kind": "local-signature", "package": "Local/Facade"},
  "package": "Local/Types",
  "provider": {"kind": "local-signature", "package": "Local/Types"},
  "interface_path": "local/types.sig"
}
```

Every consumer resolves its closure from its own roots, not from the binding
list. Compilation starts from each source's imports. Graph validation starts
from the declared `dependencies` and also rejects cycles among source members
and their selected signature roots. Scoped decoding starts from each encoded
member's imports and public exports. All three then resolve the member's own
`exposes` in the same closure, after its imports: an exposed package already
reached through an imported provider's public exposures needs no row of its
own, a row that is present must select that same owner, and any other exposed
package needs a binding. The resolver follows each
selected provider's public exposures only. Library providers use the
authenticated public index, local signatures use their recorded exposures, and
source providers use their header `exposes`. Every non-Predef package it
reaches needs a binding. An omitted binding fails with its route, for example
`missing interface binding for Names/Two: member Candidate/Names`. Private
imports of a source or signature provider never enter a consumer's closure.

The JSON map is input data, not an authentication statement. The command reads
only declared paths, authenticates the complete reachable library graph
against the pinned dependency context before using descriptors, regenerates
the public index from those verified bytes, compares the declared index and
signature projections, and checks source-derived local edges. Public typed
exposures extend the type-visible closure; private implementation edges are
still authenticated and composed but do not make unrelated packages visible.
For each member, at most one release per library name may appear in that
closure. The rule applies even when signatures are byte-identical or the
releases export different package names. Members in one batch may select
different private releases when their closures are disjoint. Scopes can share
a signature path if the file matches each scope's authenticated projection.
The scope map covers the union of direct and implicit files. Validate the
[interface roles](#strict-deps-and-exposes) against the selected owner for
each member before taking the union of used direct and exported files.

A conflict names both owners and their full routes from the consuming member.
Each route follows declared edges and public exposures and ends at its
provider. When `Candidate/Equal` imports `Equal/Left` from `equal_left@1.0.0`
and `Equal/Right` from `equal_right@2.0.0`, and each wrapper exposes its own
byte-identical `equal_api` release, compilation reports:

```text
conflicting visible releases for equal_api: member Candidate/Equal sees two releases of library equal_api:
library equal_api@1.0.0:Equal/Api via member Candidate/Equal -> library equal_left@1.0.0 -> library equal_api@1.0.0 and
library equal_api@2.0.0:Equal/Api via member Candidate/Equal -> library equal_right@2.0.0 -> library equal_api@2.0.0
```

(Line breaks added; the diagnostic is one line.) Ambiguous and same-package
owner diagnostics use the same `owner via route` form.

`validate-graph` keeps local group membership checks and authenticates all
imported descriptor edges, including private and legacy edges. It also checks
each reachable reference to a recognized core library or the manifest's named
core against the manifest's exact identity and SHA-256. A mismatch diagnostic
includes the dependency path.
Repeated identical core references coalesce. This composition check is
independent of which imported packages are exposed to a source member.

Graph validation has no source headers. A full-topology group member may add
an optional `exposes` list beside `package` and `source`:

```json
{"package": "Candidate/Wrapper", "source": "Wrapper.bosatsu", "exposes": ["Names/One"]}
```

An absent list means the exposures are unknown. That is an error only when a
member's closure passes through this source provider
(`missing public exposure metadata for source provider P`). `[]` is a known
empty public API. In this example `Candidate/App` imports `Candidate/Wrapper`
and `Names/Two` from `named_api@2.0.0`, and the wrapper imports `Names/One`
from `named_api@1.0.0`. With `"exposes": []` validation succeeds, because the
wrapper uses the first release privately. With `"exposes": ["Names/One"]` it
fails with
`... library named_api@1.0.0:Names/One via member Candidate/App -> member Candidate/Wrapper -> library named_api@1.0.0`
and the direct route to `named_api@2.0.0`. Member `source` strings are
identities, never paths to read. Old group and group-members files without
`exposes` still parse.

Scoped compilation writes `Packages.buildRequirements` with
`scopedVersion = 1`, one record per member, each selected caller/package
binding and owner scope, and a BLAKE3 requirement for each selected imported
interface, including exposure-only owners. `BuildRequirements.strings` is shared
by all records in the message, including version-0 interface requirements.
Package names, library names, and lowercase hex interface digests are 1-based
indices into this table. The digest covers the canonical public `Interface`
message bytes. A binding always refers to the package its owner provides. A
`BuildScope` is a protobuf `oneof` (`member`, `localSignature`, `library` with a `LibIdentity`,
or an empty `predef`), so a record cannot carry fields for two kinds of
scope. `localSignature` identifies a package by name in the separately supplied
`Interfaces` file. Full implementation hashes remain
in artifact verification and composition, outside ordinary consumer signature
inputs. A provider identity change therefore remains visible to decoding even
when the new provider has identical signature bytes. Selected local signature
owners are recorded the same way: a `localSignature` owner scope and the
BLAKE3 digest of its canonical public interface. A bundle's own source owners
stay `member` scopes, and a `member` owner must be a bundle member; a library
or local signature cannot own a bundle member's package. Each member record
must read as that member's resolved closure. Every binding's referrer must be
reachable from the member through owners that the record's other bindings
select, and the record may name at most one release of each library. The
scoped decoder recomputes the closure from the encoded imports and exports,
using the supplied interfaces, before it trusts the recorded bindings. Existing
local compilation without mixed inputs keeps the version-0 package-wide
requirements format. Readers without the needed owner context keep legacy
behavior. They reject a scoped bundle that names a library binding with
`scoped package bundle requires unavailable imported provider context`, and one
that names an external local signature with
`scoped package bundle requires unavailable local signature context`.
Callers that have checked the imports, and supply each selected owner's
interface, use
[`PlatformIO.readPackagesScoped`](../../core/src/main/scala/dev/bosatsu/PlatformIO.scala)
and [`ProtoConverter.packagesFromProtoScoped`](../../core/src/main/scala/dev/bosatsu/ProtoConverter.scala).
These checked bindings and decoded member contexts are the boundary handed to
0n's mixed C emitter; this milestone does not claim mixed C emission.

The serialized regression graphs are in
[`test_workspace/inspect_library`](../../test_workspace/inspect_library/README.md).
After assembling the candidate jar, run the offline candidate checks with
`python3 scripts/prepare_inspect_library_fixtures.py --out-dir build/inspection-fixtures`
and `python3 scripts/test_bazel_worker.py --jar <candidate-assembly-jar> --inspection-fixtures build/inspection-fixtures`.
The harness compares standalone, `@params`, warm, cold, and restarted-worker
compilation and validation, including same-path provider changes and failure
recovery. It also covers these cases:

- the equal-signature conflict, which must name both wrapper routes;
- a consumer of a separately compiled local signature plus a pinned library,
  under `--error-unused-interfaces`;
- graph validation with empty and partial bindings;
- the source-wrapper conflict above: warm success, an in-place change to
  failure, reordered inputs, a restarted worker, then recovery.

Every failure must leave the previous outputs or stamp in place.
`select-interfaces` remains an optional narrowing optimization; whole direct
signatures work without it.

### Library inspection dependency context

Full `tool inspect-library` accepts a UTF-8 version 1 JSON dependency context.
Each `libraries` entry declares one local file, its exact library identity, and
the caller-recorded digest pins:

```json
{"schema_version":1,"libraries":[{"name":"parser","version":"1.0.0","path":"deps/parser.bosatsu_lib","hashes":["blake3:…","sha256:…"]}]}
```

`name` is nonempty and `version` uses the library SemVer syntax. `path` is
parsed by the platform's command-line path argument parser and is relative to
the command's declared input context; it is never treated as a URI. `hashes`
must contain at least one nonempty pin. Each entry represents one file, so
multiple entries may name the same library and version at different paths.
Inspection preserves those aliases so the verifier can authenticate each edge
and reject conflicting bytes. Callers acquire all files before the action;
inspection does not fetch descriptors' URIs. Descriptor-only inspection takes
only the pinned root and does not read this dependency context. Step 0s lets
the caller also declare the root's direct edges, each marked `public` or
`private`, so that inspection requires them to match the descriptor exactly,
as `bosatsu_import`'s `exports` and `deps` must.

#### Stand-in releases

An entry may carry `stands_in_for`, a list of older versions of the same major
version of its library:

```json
{"name":"common","version":"1.2.0","path":"deps/common.bosatsu_lib","hashes":["sha256:…"],"stands_in_for":["1.0.0","1.1.3"]}
```

The entry then answers the dependency edges that record one of those versions,
as well as the edges that record its own. This is how one release of a major
version serves every library in a build that was published against an earlier
one. The field is optional and an older compiler rejects it as an unknown
field.

- **Which releases.** A release stands in only for older releases of its own
  major version, by the existing `Version.versionCompatiblePartialOrder`. Any
  other listed version is rejected when the context is read. Versions below
  1.0.0 follow the same rule, as they do when a release is published.
- **One answer per edge.** An edge resolves to the release it records when the
  context declares that release, and otherwise to the one entry standing in
  for it. Declaring a recorded release together with a stand-in for it, or two
  stand-ins for it, fails at the edge. Adding entries to a context can
  therefore turn an edge's answer into an error, but never silently into a
  different release. Two actions still agree on an edge only if their contexts
  declare the same answer for it, which is for the caller to arrange. An edge
  that nothing answers fails as before, and the message names any newer
  release of that major version that is declared without the claim.
- **Pins.** The pins on an edge are those of the release it records, so they
  are not compared with a stand-in's bytes. The stand-in is authenticated
  against the pins of its own entry. An edge that records the stand-in's own
  version is still checked against that edge's pins.
- **Compatibility is not checked here.** Inspection trusts the declaration.
  Showing that the newer release may replace the older one, through its
  hash-linked history or an API comparison, belongs to whatever writes the
  context, when it writes it. `tool lock` does so from the history before it
  records a stand-in ([Locking a dependency closure](#locking-a-dependency-closure)),
  and the rules copy the lock's claims into the context. A hand-written
  `stands_in_for` on a `bosatsu_import` is an unchecked claim. A false claim is not
  detected: verification and decoding succeed, and the dependent links
  whatever the stand-in exports under the names it uses. A name the stand-in
  lacks fails only when it is looked up, and a name whose type changed is
  linked as it is, so the program is no longer well typed
  (`VerifiedLibraryGraphTest` pins both).
- **Cycles.** An edge that pins its target cannot be part of a cycle, because
  the pin is the hash of bytes that existed first. A stand-in is not pinned by
  the edge it answers, so a stand-in that depends on its own dependent closes
  one. The graph is then refused with the dependency-cycle error.
- **Everything downstream uses the answering release.** The verified graph,
  decoding, the exposure projection, scoped compilation and C emission see the
  stand-in as the edge's target, and emitted C names carry its version.
  Several entries for one release combine what they stand in for, so C
  emission's own entry for the toolchain core can sit beside one in the
  context file.
- **Declared edges.** With `--exact-dependencies` the caller declares the
  release that answers each edge, not the one the root recorded. Inspection
  reads the context before this check, since the context says which release
  answers; it still reads no dependency file first.

The compiler accepts the field. `bosatsu_import` and the `library` tag do not
write it yet, so the rules still require exact versions.

Inspection outputs use UTF-8 JSON with `schema_version: 1`, except the signature
projection, which is the existing canonical `TypedAst.Interfaces` protobuf
encoding produced by `PackageSignatures.encode`. Each output is independently
requestable. Signature bytes include only the root's exported interfaces; they
do not include artifact paths or digests, mirror URIs, private scopes, or
implementation metadata.

Descriptor-only output is available after authenticating the root, even while
all children are absent. The shape is:

```json
{
  "schema_version": 1,
  "identity": {"name": "parser", "version": "1.0.0"},
  "digests": {"sha256": "…", "blake3": "…"},
  "descriptor": {"version": "1.0.0", "hashes": [], "uris": []},
  "dependencies": [
    {
      "identity": {"name": "common", "version": "1.0.0"},
      "visibility": "public",
      "hashes": ["blake3:…"],
      "uris": ["https://example.invalid/common.bosatsu_lib"]
    }
  ]
}
```

The root descriptor is the metadata embedded in the artifact; `digests` are
computed from the authenticated bytes. Dependency entries retain the descriptor
pins and URIs and use `public`, `private`, or `unused_transitive_public`
visibility. Entries are ordered by visibility and exact target identity, then
by pins and URIs. Full inspection first authenticates the complete declared
graph against those edges.

The exposure projection has one record for each exported package in every
verified scope. `owner` is the library identity that owns that package; each
`exposes` item names a typed foreign package, its provider identity, and the
library-identity witness path from the referring scope. Provider lookup follows
public and legacy unused-transitive-public edges. Private implementation edges
remain in the implementation projection and cannot introduce unrelated public
exposures. A compiler-provided `Predef` reference is represented with
`{"kind":"compiler","name":"Predef"}` and an empty witness path, never as a
downloaded library. For example:

```json
{
  "schema_version": 1,
  "packages": [
    {
      "library": {"name": "public_child", "version": "1.0.0"},
      "package": "Public/Child",
      "owner": {"name": "public_child", "version": "1.0.0"},
      "exposes": [
        {
          "package": "Common/Util",
          "provider": {"name": "common", "version": "1.0.0"},
          "witness_path": [
            {"name": "public_child", "version": "1.0.0"},
            {"name": "common", "version": "1.0.0"}
          ]
        }
      ]
    }
  ]
}
```

The membership projection lists each graph identity with sorted
`internal_packages` and `exported_packages`. The implementation projection
lists the root identity, each authenticated artifact's SHA-256, BLAKE3 and
declared paths, plus every scoped edge with visibility, pins, URIs and witness
path. An edge that a stand-in answers also carries `recorded`, the identity the
referring library recorded; `to` is the stand-in, and the pins and URIs are
those recorded for the older release. These artifact references point to the
original library files; inspection
does not define another implementation codec. Identities sort by library name
and exact version, package names sort lexically, and edge lists sort by referring
identity, visibility and target identity. Thus equivalent declaration/context
ordering yields identical metadata while implementation-only changes affect
artifact metadata without changing signature bytes.

All requested inspection files are serialized before publication and are
reported through one complete-file-set operation. A failure while staging or
publishing preserves the prior set, including when the signature bundle is
requested with JSON projections. JVM file commands join this operation to the
request's existing staged-output transaction. On Scala.js, identical existing
files remain in place; changed existing files are rejected before installation
because Node cannot preserve their access controls. If installing a later new
file fails, files already installed by that attempt are removed.

#### Walking a dependency closure

No build step walks descriptors: `bosatsu_import` receives its closure through
declared edges. `tool lock` (6c) walks a closure when it writes a lock, reading
the libraries itself. Descriptor-only inspection remains for looking at one
release by hand, starting with one pinned root. Descriptor-only mode checks the root
identity and every supplied digest before returning child descriptors; it does
not read any child files. For example, the committed Parser fixture can be
inspected from the repository root before its dependencies are placed in a
workspace:

```sh
sbt "cli/assembly"
candidate_jar="$(find cli/target/scala-3.8.2 -maxdepth 1 -name 'bosatsu-cli-assembly-*.jar' -print -quit)"
mkdir -p build
java -jar "$candidate_jar" tool inspect-library \
  --input test_workspace/inspect_library/parser-v1.0.0.bosatsu_lib \
  --expected-name parser --expected-version 1.0.0 \
  --expected-hash blake3:37ce913c3ccf6b2d09c3a19439afd7ec7cd661c0083f9ae5f8d1201aca9b8777 \
  --expected-hash sha256:09f017b006d11225508cbdbc703d726f898788bb5853ef80a67b48e308dbdf7c \
  --descriptors-only --descriptor-out build/parser-descriptor.json
```

For each `dependencies` entry, the tool acquires that one selected child,
passes only its path, exact name/version, and the entry's `hashes` to another
descriptor-only invocation, and follows the child's descriptors only after
that invocation succeeds. The committed fixture descriptors use BLAKE3-only
pins to exercise older releases. The tool computes SHA-256 from the
authenticated bytes for the child's `library` tag. That derived pin does not
replace or weaken the parent's recorded edge pin: the import action checks both
against the same bytes. Repeat this for every incoming edge, including a second
edge to an identity already seen through a diamond. The `bosatsu_import` action
passes the complete closure as a version-1 dependency context for full
inspection:

```sh
candidate_jar="$(find cli/target/scala-3.8.2 -maxdepth 1 -name 'bosatsu-cli-assembly-*.jar' -print -quit)"
mkdir -p build
java -jar "$candidate_jar" tool inspect-library \
  --input test_workspace/inspect_library/parser-v1.0.0.bosatsu_lib \
  --expected-name parser --expected-version 1.0.0 \
  --expected-hash blake3:37ce913c3ccf6b2d09c3a19439afd7ec7cd661c0083f9ae5f8d1201aca9b8777 \
  --expected-hash sha256:09f017b006d11225508cbdbc703d726f898788bb5853ef80a67b48e308dbdf7c \
  --dependency-context test_workspace/inspect_library/parser-context.json \
  --sig-out build/parser.sig \
  --exposures-out build/parser-exposures.json \
  --membership-out build/parser-membership.json \
  --implementation-out build/parser-implementation.json \
  --descriptor-out build/parser-full-descriptor.json
```

Every `blake3:` and `sha256:` value in the root or a dependency descriptor is
checked against the same file bytes that are parsed; every supplied supported
pin must match. At least one supported pin is required. A mismatch fails even
if another pin matches. Unknown digest algorithms do not authenticate a file.
Aliases for the same name/version may coalesce only when their authenticated
bytes are equal. Different bytes claiming one identity fail with both paths;
different versions remain separate scopes. Public and legacy
unused-transitive-public edges can provide exposed packages. Private edges
remain implementation references and do not provide another library's public
exposures. Each exported package is owned by its exact library identity, and
each typed exposure names the provider identity and witness path used to reach
it.

The JSON outputs all use `schema_version: 1`. The membership and implementation
projections have these shapes (the arrays contain the complete deterministically
sorted graph):

```json
{
  "schema_version": 1,
  "libraries": [
    {
      "identity": {"name": "parser", "version": "1.0.0"},
      "internal_packages": ["Parser"],
      "exported_packages": ["Parser"]
    }
  ]
}
```

```json
{
  "schema_version": 1,
  "root": {"name": "parser", "version": "1.0.0"},
  "artifacts": [
    {
      "identity": {"name": "parser", "version": "1.0.0"},
      "sha256": "<authenticated digest>",
      "blake3": "<authenticated digest>",
      "paths": ["test_workspace/inspect_library/parser-v1.0.0.bosatsu_lib"]
    }
  ],
  "edges": [
    {
      "from": {"name": "parser", "version": "1.0.0"},
      "to": {"name": "public_child", "version": "1.0.0"},
      "visibility": "public",
      "hashes": ["blake3:<parent-recorded digest>"],
      "uris": ["<mirror URI from the parent descriptor>"],
      "witness_path": [
        {"name": "parser", "version": "1.0.0"},
        {"name": "public_child", "version": "1.0.0"}
      ]
    }
  ]
}
```

For candidate-jar checks, stage all offline inputs before invoking the worker.
The preparation script copies the serialized graph fixtures and downloads the
real `core_alpha` 7.0.1 release from
`https://github.com/johnynek/bosatsu/releases/download/v0.0.64/core_alpha-v7.0.1.bosatsu_lib`.
It verifies the 799196-byte file against SHA-256
`57b9336aede5f6f53ae2e4dc8199b311c98575bd365d93b4250b19c74e42cfb2`; inspection
also checks its legacy BLAKE3
`a6b1ec711d8411013f6859556acf28e8f41072f7a1f162c74b9f0f4c3d6cccfe`.
Preparation is the only networked step. The worker suite runs against local
prepared files:

```sh
python3 scripts/prepare_inspect_library_fixtures.py --out-dir build/inspection-fixtures
sbt "cli/assembly"
candidate_jar="$(find cli/target/scala-3.8.2 -maxdepth 1 -name 'bosatsu-cli-assembly-*.jar' -print -quit)"
python3 scripts/test_bazel_worker.py \
  --jar "$candidate_jar" \
  --inspection-fixtures build/inspection-fixtures
```

The candidate harness fails when the prepared directory or legacy artifact is
missing or has changed; it never downloads fixtures during a command test.

### File contracts for steps 0e and 0f

All manifests in this section use UTF-8 JSON. Invalid byte sequences fail validation before paths or labels are compared.

`tool compile-packages --interface-labels FILE` reads a version 1 JSON manifest mapping signature paths to Bazel labels.

```json
{"schema_version":1,"interfaces":[{"path":"gen/types.bosatsig","label":"//types:api"}]}
```

When present, the map must contain exactly one entry for each distinct direct or implicit signature path. Repeated paths denote the same file. Two files with the same display label are still distinct. The map adds diagnostic provenance only. Neither the roles nor labels change serialized package or signature formats.

Bazel does not produce these manifests: its composition actions check the graph directly (see [Transitive sets](#transitive-sets)). The format serves other build tools. No command writes these files yet, so such a tool must read each source's package name itself. The proposed `tool graph-node` (step 0r) will write the node and membership manifests from a group's sources and declared edges, so validating needs only the jar.

For local groups, `tool validate-graph --root ROOT.json --node DEP.json ... --out STAMP` reads version 1 node manifests. The root argument is a node file. A leaf has an empty `deps` list. This root declares one member and one dependency.

```json
{
  "schema_version": 1,
  "kind": "group",
  "label": "//app:main",
  "members": [{"package": "Demo/Main", "source": "app/Main.bosatsu"}],
  "deps": [{"label": "//lib:api", "manifest": "gen/lib/api.node.json"}]
}
```

Use one canonical label per group, so every alias of a group names the same identity. Use one stable source artifact identity per member throughout the graph (for example, a path relative to the build root, including any generated-output prefix). The CLI compares identities without opening sources. Dependency manifest paths are execroot/request-relative in the same way as the command-line paths, including when the parent manifest lives in a subdirectory. Supply each dependency manifest explicitly with `--node`. The validator checks the expected group label at each edge. A repeated file in a diamond is read once. Distinct files claiming the same group identity are an error.

For local validation, add `--local`. Generate a local root whose edges point to direct groups’ membership files and pass only those files with `--node`. A membership file carries the group’s canonical label and its source/package pairs.

```json
{"schema_version":1,"kind":"group-members","label":"//lib:api","members":[{"package":"Demo/Api","source":"lib/Api.bosatsu"}]}
```

Write the local root, full root and membership file from the same parsed source facts and declared edges. Each root lists the same direct labels. The local root points to their membership files and the full root points to their topology files. A direct group’s outgoing-edge edit can now leave every input to its parent’s local check byte-identical. Local checks also accept full direct nodes for callers using a single manifest per group. A membership file can only be a direct input of a local scan. The root of either scan and every node in a full scan require topology. Imported libraries have their own scope and cannot supply loose membership projections.

Node, member and dependency objects reject unknown fields, and a `group-members` file has no `deps`. A misspelled field therefore fails instead of being ignored.

For a full scan pass all reachable topology files and omit `--local`. Missing edges, undeclared or surplus manifests, membership collisions and full-graph cycles fail with diagnostics. A successful run writes the same small `ok` stamp for every valid topology. The JVM file runner publishes the stamp only on success. Neither operation reads implementations, and library nodes get a separate scoped contract in 0m.

### Local C emission (steps 0g–0i)

The per-action runtime manifest describes the compiled inputs to one C emission. Use one request-relative path per reachable loose group and include the selected root bundle itself. The version 1 local scope has the following form.

```json
{
  "schema_version": 1,
  "kind": "local",
  "packages": ["gen/shared.bosatsu_package", "gen/math.bosatsu_package"],
  "externals": [{"package": "Demo/Native", "symbols": ["native_id"]}]
}
```

```sh
bosatsu tool emit-c --runtime-manifest gen/runtime.json \
  --test-packages gen/math.bosatsu_package --out gen/runner.c \
  --extern-header-out gen/headers/bosatsu_ext_Demo_l_Native.h
```

Program and test emission use mutually exclusive root selectors. A program supplies both the exact compiled root bundle and a package in that bundle; a dependency bundle cannot satisfy the main selection.

```sh
bosatsu tool emit-c --runtime-manifest gen/runtime.json \
  --main-packages gen/main.bosatsu_package --main-package Demo/Main \
  --out gen/program.c \
  --extern-header-out gen/headers/bosatsu_ext_Bosatsu_l_Prog.h
```

- **Implementations.** The compiler decodes the bundles together so references can cross file boundaries. It reads each distinct declared path once and adds the pinned jar’s compiled Predef. The implementation bundle from `compile-packages` records the BLAKE3 of each selected external package’s canonical public interface, including exposure-only owners. The emitter verifies those requirements against the supplied implementations before generating C. Adding an enum case can invalidate an old exhaustive match even if every imported value keeps the same nominal type. A body edit, opaque field edit or edit to an unselected sibling can preserve the requirements. Paths, labels, implicit Predef and implementation hashes stay out of this metadata. The public signature format stays the same. Empty bundles, duplicate package owners, a bundled Predef and missing implementations are errors. A shared group reached through a diamond has one implementation. Pass an empty `externals` array for a graph needing only built-in Predef bindings.
- **Historical bundles.** When the bundle predates interface digests, the emitter checks recorded value types and the exported identities of constructors, types and aliases. A legacy bundle can still use values whose types are built from Predef or its own packages. If the caller uses a nominal type from a separately supplied bundle, recompile it with `compile-packages` so the emitter can verify the layout against which its patterns and constructors were compiled. Older public signature files are valid inputs to that rebuild.
- **Root selection.** Select exactly one mode: `--test-packages FILE` or the complete pair `--main-packages FILE --main-package NAME`. The selected path must be present in the runtime manifest. For tests, discover private and public test entries only in that bundle before tree shaking. A package without a suite is skipped. An empty selection reports the bundle and the searched package names. An invalid test order in a selected package fails emission. Other bundles supply implementations and cannot contribute tests to the runner. For a selected `ProgTest`, the native harness needs an unboxed one-field wrapper around a callback from `List[String]` to the runtime’s external `Prog[err, Test]`; emission checks those definitions in the supplied implementation.
- **Labels.** `--implementation-labels FILE` reads `{"schema_version":1,"implementations":[{"path":"gen/math.bosatsu_package","label":"//math:math"}]}`. Like `--interface-labels`, the map must name exactly the manifest's bundles, adds provenance to diagnostics and adds no files. A duplicate package owner, an empty test selection and other bundle diagnostics then print each bundle as `path (label)`, so a package that two groups supply names both labels. `bosatsu_test` writes the map from each implementation's owning target.
- **Program main.** The package named by `--main-package` must belong to the bundle named by `--main-packages`; a valid main found only in a dependency is rejected. In that package, selection follows the existing `CompilationNamespace.mainValues` behavior and chooses the last binding whose type is `Bosatsu/Prog::Main`. Before rendering the native runner, emission checks the supplied `Bosatsu/Prog` definitions for the one-field `Main` wrapper, its `List[String] -> forall err. Prog[err, Int]` callback, and the external, opaque two-parameter `Prog` representation required by `c_runtime/bosatsu_ext_Bosatsu_l_Prog.c`.
- **Native bindings.** For both modes, a provider lists the Bosatsu package and external binding names it supplies under the existing C naming and calling convention. The compiler checks that each symbol has an external declaration in the actual bundle. A reference which still needs an external C symbol after tree shaking and optimization requires a binding. Predef uses the runtime paired with the jar. Other packages, including a source-built `Bosatsu/Prog`, declare the symbols they supply. The `Bosatsu/` namespace is reserved for the compiler and the core library, and the compiler gives some of its bindings built-in meaning by name. Matchless lowering and C generation always apply the `Bosatsu/Num/Int64` intrinsics: `eq_Int64` and `cmp_Int64` become the builtin compare, and `int_to_Int64` and `int_low_bits_to_Int64` applied to a literal become constants. Those calls never reach a native binding, but other uses of the same externals do. So a provider that binds `Bosatsu/Num/Int64` symbols must keep the core runtime's representation and semantics. Every `Bosatsu/Num/Int64` entering a compilation, whether type-checked from source or decoded from a bundle, must declare `external type Int64` and give each intrinsic it defines the core library's external declaration and type. Compilation and emission reject one that does not. They check these declarations, not the native code behind them. Library builds go further and reject every `Bosatsu/` package outside the core library. The release compatibility and core-source identity checks belong to toolchain qualification.
- **Headers and link inputs.** Repeat `--extern-header-out` to generate particular declaration headers. Their basenames must match the C backend’s package header names. The C and header destinations must name distinct files on the action filesystem, including when symlinks or case folding give two paths the same destination. They must also be distinct from the runtime inputs. A provider can supply its own matching header. The emitter reads the symbol list. Both modes return C and requested headers through the existing staged publication transaction, preserving previous outputs if publication fails. Bazel passes the corresponding headers, C objects, runtime, GC and libuv to its target compile and link actions. A manifest declaration by itself supplies no native implementation. The emitter invokes no host C compiler and installs no runtime.
- **Action keys.** Declare the runtime manifest, compiler and every listed implementation bundle as C emission inputs. `bosatsu_test` writes the manifest and label map from the transitive implementation depset with lazily expanded `Args`, so analysis never flattens the graph; the depset order is deterministic, and equivalent bundle enumeration orders generate identical C. An implementation-only edit can change C with a byte-identical group signature. Host compiler flags, installation paths and archive locations belong to the native compile/link actions. A sandboxed Bazel fixture ran zero actions on a no-op. A helper body edit reran its package compile and C emission while the consuming test group hit its compile cache. A private test edit reran the test group compile and C emission. Local emission accepts the version-1 local schema and the version-2 mixed schema below.

### Mixed runtime manifest (version 2)

The mixed form extends the existing runtime-manifest reader. It lists the loose
implementation bundles and associates each bundle with its own scope map and
the signature files named by that map. The existing `direct_interfaces` field
contains the full input list, including inherited signatures. The dependency context and
toolchain manifest are declared inputs; their paths never trigger discovery or
fetching. Context-bearing bundles have exactly one association, and every
association names a bundle in `packages`.

```json
{
  "schema_version": 2,
  "kind": "mixed",
  "packages": ["gen/main.bosatsu_package", "gen/prog.bosatsu_package"],
  "scope_maps": [
    {
      "bundle": "gen/main.bosatsu_package",
      "scope_map": "gen/main.scope-map.json",
      "direct_interfaces": ["gen/api.bosatsig"]
    },
    {
      "bundle": "gen/prog.bosatsu_package",
      "scope_map": "gen/prog.scope-map.json",
      "direct_interfaces": []
    }
  ],
  "dependency_context": "gen/dependencies.json",
  "toolchain_manifest": "gen/toolchain.json",
  "externals": [
    {
      "scope": {"kind": "member", "package": "Bosatsu/Prog"},
      "package": "Bosatsu/Prog",
      "symbols": ["run_main"]
    },
    {
      "scope": {"kind": "member", "package": "Demo/Native"},
      "package": "Demo/Native",
      "symbols": ["native_id"]
    },
    {
      "scope": {
        "kind": "library",
        "identity": {"name": "native_api", "version": "1.0.0"}
      },
      "package": "Native/Api",
      "symbols": ["native_value"]
    },
    {
      "scope": {
        "kind": "library",
        "identity": {"name": "native_api", "version": "2.0.0"}
      },
      "package": "Native/Api",
      "symbols": ["native_value"]
    }
  ],
  "native_providers": [
    {
      "scope": {"kind": "member", "package": "Demo/Native"},
      "package": "Demo/Native",
      "implementation": "native/native.c",
      "sha256": "<sha256 of native/native.c>",
      "header": "native.h",
      "symbols": [{"name": "native_id", "c_symbol": "native_id_impl"}]
    },
    {
      "scope": {
        "kind": "library",
        "identity": {"name": "native_api", "version": "1.0.0"}
      },
      "package": "Native/Api",
      "implementation": "native/native_api_v1.c",
      "sha256": "<sha256 of native/native_api_v1.c>",
      "header": "native_api.h",
      "symbols": [{"name": "native_value", "c_symbol": "native_api_v1_value"}]
    },
    {
      "scope": {
        "kind": "library",
        "identity": {"name": "native_api", "version": "2.0.0"}
      },
      "package": "Native/Api",
      "implementation": "native/native_api_v2.c",
      "sha256": "<sha256 of native/native_api_v2.c>",
      "header": "native_api.h",
      "symbols": [{"name": "native_value", "c_symbol": "native_api_v2_value"}]
    }
  ],
  "matched_sources": [
    {
      "bundle": "gen/prog.bosatsu_package",
      "package": "Bosatsu/Prog",
      "source": "test_workspace/Prog.bosatsu"
    }
  ],
  "runtime_archive": "c_runtime/bosatsu-c-runtime.tar.gz",
  "advertised_runtime_hash": "sha256:<sha256 of c_runtime/bosatsu-c-runtime.tar.gz>"
}
```

Each scoped external names the implementation owner scope, package, and
declared external symbols. `core_library` optionally selects a pinned binary
core library. `matched_sources` instead selects exact package/source pairs
from loose bundles; those source bytes are checked against the recorded bundle
origin and the selected toolchain manifest's `core_sources` entry. The two core
qualification modes are mutually exclusive. `runtime_archive` optionally
selects the declared C runtime bytes, and `advertised_runtime_hash` is valid
only with that selection. These component selections are optional for
compiler-only emission. Unknown fields and duplicate scope-map associations
are errors. The version-1 local schema remains available without library
files.

The version-2 reader requires `kind`, `packages`, `scope_maps`,
`dependency_context`, `toolchain_manifest` and `externals`. `native_providers`,
`core_library`, `library_roots`, `matched_sources`, `runtime_archive` and
`advertised_runtime_hash` are optional. A scope is a member or local-signature
package, a library name/version identity, or compiler Predef. Bundle scope-map
associations must match the bundles carrying scoped requirements, so
`scope_maps` is empty when no bundle carries one. Groups compiled with
`compile-packages` against the core's projected interface alone, as
`bosatsu_packages` compiles them, are such bundles. With `core_library`
selected, emission binds their imports of core packages to the selected core:
it checks their recorded interface requirements against core's exported
interfaces, rejects a loose bundle that supplies a package core exports, and
binds core's externals to the matched runtime's standard symbols and
`bosatsu_ext_*.h` headers. Without `core_library`, a loose member whose
package the toolchain manifest lists in `core_sources` replaces that core
package. Emission requires the source origin its bundle recorded to equal the
listed SHA-256, rejects a missing or different origin before emitting
anything, and binds the member's externals to the runtime's standard symbols
and headers in the same way. Because the runtime's C was built with the
release's own packages, every package a bound replacement reaches through
its imports must be Predef or another verified replacement. Explicit
`native_providers` still win, as they
do for core. A loose package that `core_sources` does not list gets no
runtime binding.

For unscoped bundles, `library_roots` lists the `{"name", "version"}` identities
of direct library imports and their public closures, once each. Core has a
separate field. A bundle records interface digests for inherited types too,
so both C emission and JSON evaluation need their owners to check those
digests. The dependency context supplies every file and authenticates the
whole graph, including private dependencies.

Unscoped bundles share one namespace containing the exported packages of
core and every root. If two roots, or a root and a loose bundle, supply
the same package, emission reports both providers. Private dependencies
keep their scopes, so a program can link two releases of a library behind
private edges without putting both releases in that shared namespace. Paths are
declared inputs; the reader does not search for missing files or fetch URIs.
The toolchain manifest's URIs are descriptive, and the local runtime manifest
does not authenticate the manifest or running compiler jar by itself.

`native_providers` pins explicit native implementation files by SHA-256 and
maps each provided Bosatsu external to a header basename. Omit `c_symbol` to
use the existing standard C symbol name; otherwise it must be a valid C
identifier that is not a C keyword (through C23, since the generated C sets no
`-std`). Either way, emission rejects an effective symbol that the generated C
already defines: an implicit Predef runtime symbol, the accessor, static cache
or initializer of a value retained after tree shaking, `main`, or any name
with the compiler-private `bsts_c_` prefix used by counter-named helpers.
Provider files are declared inputs and their current bytes must
match the pin before emission. The scope and package identify the native
provider alongside the external declaration. Releases can share an unversioned
C symbol only when they select the same verified implementation bytes and a
compatible ABI; different implementations need distinct C symbols or emission
fails before linking. A symbol declaration or generated header does not supply
object code, and emission never compiles or links the provider. Predef remains
tied to the compiler's existing runtime contract.

Core and runtime pins establish byte and identity checks, not general semantic
proofs. A selected `core_library` is checked against the toolchain manifest's
core SHA-256, library name and version, then included in the authenticated
dependency graph. A selected `matched_sources` entry must name a package in a
declared bundle; its source bytes must match the toolchain manifest's
`core_sources` SHA-256 and the source origin recorded during compilation. Only
those selected files are read; every other listed replacement is checked by
its recorded origin alone. A selected `runtime_archive` is checked
against the toolchain manifest's C-runtime SHA-256 and, when supplied, its
advertised algorithm-qualified hash. The runtime is only checked when selected.
These checks do not prove the semantics of arbitrary native code. Native
execution qualifies only the exact pinned fixtures and runtime used by the
test; neither declarations nor finite fixtures authenticate every provider.
The target C toolchain links the provider and emitted code separately from
file-only C emission.

The native integration fixture compiles `Bosatsu/Prog`, `Demo/Types`, `Demo/Api` and `Demo/Main` in separate compiler invocations, with Api exposing Types and Main depending on Api. It gives local emission only the implementation bundles and manifest in a fresh directory with an empty PATH, then compiles and links the emitted program separately with the CI runtime and verifies exit 7. It also retains the private plain `Test` and `ProgTest` cases, passing and failing assertions, and a dependency group with a deliberately failing suite that must not run. [Native fixture](../../scripts/test_emit_c.py) · [CLI tests](../../cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala)

The mixed native qualification uses the pinned `shared` 1.0.0 and 2.0.0
libraries in `test_workspace/inspect_library/`. `scripts/test_emit_c.py`
emits, separately links and runs a mixed program and its private `Test` and
`ProgTest` roots in both source orders; the program exits 42 and both suites
pass. It repeats program and `ProgTest` execution with `native_api` 1.0.0 and
2.0.0. A shared provider produces result 30; distinct pinned providers with
separate C names produce 44; distinct implementations assigned one C name are
rejected during emission. C and header bytes are stable when provider records
are reversed. The fixture pins its C providers in
`test_workspace/inspect_library/native-provider-pins.json`. These results
qualify those exact serialized libraries, provider bytes and the Linux
testC-vendored runtime. They do not establish that another native provider is
semantically correct. [Mixed fixture inputs](../../test_workspace/inspect_library/README.md)

### Changes beneath the CLI

1. **Package and import interfaces.** Implement deterministic signatures and per-package exposure metadata, including a projection for legacy imported libraries. Decode required foreign definitions from the declared providers. Preserve semantic constructor order, aliases, kinds and ABI facts. Avoid embedding unrelated transitive API or release data. [ProtoConverter](../../core/src/main/scala/dev/bosatsu/ProtoConverter.scala)
2. **Resolution and namespaces.** Preserve file paths/labels when following source imports and interface exposure chains. Check import and exposure roles before flattening the type environment. Check ownership of loose package names together, include Predef, and retain caller-relative import bindings and versioned library scopes. Resolve implementations for native program and test emission. [JVM file reader](../../cli/src/main/scala/dev/bosatsu/IOPlatformIO.scala) · [Dependency decoder](../../core/src/main/scala/dev/bosatsu/library/DecodedLibrary.scala)
3. **Phase boundary.** Import verification, declared-file decoding, native externs and the mixed-root C emitter are consumer requirements. Local version sentinels, producer SemVer/URI checks, new historical checkpoints, portable origin metadata on newly published artifacts and upload coordination belong to the optional producer phase.
4. **Process and IO.** Refactor `Main`/`PathModule` command execution so a request returns an exit status and diagnostics rather than writing directly to the process streams. Share a bounded parallel service and immutable compiler resources across worker requests. Keep paths, errors, temporary files and partial outputs request-local. Stage failed one-shot/worker outputs consistently. Under Make, replace interface outputs only when their bytes change. [JVM entry point](../../cli/src/main/scala/dev/bosatsu/Main.scala) · [IOPlatformIO](../../cli/src/main/scala/dev/bosatsu/IOPlatformIO.scala)
5. **Independent integration tests.** Exercise the released jar through its actual file CLI and worker entry point from an external Bazel workspace, including sandboxed one-shot and worker strategies. Exercise the same successful file invocation without Bazel from a clean directory for Make. Verify old published libraries as inputs. Migrate affected CI, sanitizer and Valgrind scripts when changing `tool check` and `tool transpile`. [Current CI](../../.github/workflows/ci.yml) · [Valgrind caller](../../scripts/test_c_valgrind.sh)

## Persistent JVM worker

### Commands and action registration

The compiler toolchain runs the pinned JRE's `java` directly as the action executable, with the JVM flags of `bosatsu_jvm_flags` and then `-jar bosatsu.jar` as its first arguments and argv forwarded intact. No shell launcher is involved, so actions need no shell or `PATH`, and Bazel starts a worker with exactly that command: the last one below, with those flags ahead of `-jar`. Both the JDK and the jar are declared as action tools, so a changed jar restarts the worker. Implement these three invocations in the same released jar:

```sh
# Standalone or Make: explicit file command, ordinary diagnostics and exit status.
java -jar bosatsu.jar tool compile-packages --error-unused-interfaces --src app/Types.bosatsu \
  --packages-out out/types.bosatsu_package --sig-out out/types.bosatsig

# One-shot action: expand one UTF-8 multiline params file, then call that command.
java -jar bosatsu.jar tool bazel-worker @compile.params

# Worker startup: Bazel appends this switch; read WorkRequests until EOF.
java -jar bosatsu.jar tool bazel-worker --persistent_worker
```

For this invocation the contents of `compile.params` are as follows.

```text
compile-packages
--error-unused-interfaces
--src
app/Types.bosatsu
--packages-out
out/types.bosatsu_package
--sig-out
out/types.bosatsig
```

The first entry is the operation and the remaining entries are its file/option arguments, one per line. Keep spaces within an argument, handle line endings without shell splitting, and ensure the JVM launcher passes the `@file` through to Bosatsu. In worker mode Bazel expands the final flagfile and places those **arguments** in each request. Dispatch the received vector directly. Action-specific paths and flags go in the params file and stay out of startup arguments. The worker supports only file-oriented operations; a request cannot invoke publishing, arbitrary process execution, or an online resolver.

The one-shot dispatcher reads exactly one `@file` argument as strict UTF-8. It splits on LF and CRLF; a CR immediately before LF is part of the delimiter, while other characters remain in the argument. A terminal line ending ends the last line and does not add another argument. An empty argument is an empty line between line endings, including an empty final argument encoded by a blank line followed by the terminal line ending. No shell quoting or tokenization is applied, and an argument beginning with `@` is not expanded recursively. Unreadable files and malformed UTF-8 use the ordinary CLI diagnostic and nonzero status path.

`BazelWorker.Operation` is the shared registry for one-shot and persistent worker dispatch. It registers `headers`, `generate-protobuf`, `compile-packages`, `validate-graph`, `verify-toolchain`, `inspect-library`, `emit-c` and `render-json`. The dispatcher rejects legacy, publishing, fetching, and process-executing operations, and it does not expose filesystem inference cache options. The ordinary interactive CLI retains its existing commands.

For example, the Starlark action below receives a source list and a list of interface files from the group's direct `deps` (or one narrowed file for each such dep). `label_map` names the declaring Bazel labels for these files. [`run_bosatsu_tool`](../../rules_bosatsu/private/actions.bzl) reads `BosatsuCompilerInfo` from the resolved toolchain and registers the action below.

```starlark
args = bosatsu_tool_args(ctx, "compile-packages")
args.add("--error-unused-interfaces")
args.add("--interface-labels", label_map)
args.add_all(srcs, before_each = "--src")
args.add_all(direct_ifaces, before_each = "--direct-interface")
args.add_all(implicit_ifaces, before_each = "--implicit-interface")
args.add_all(exported_ifaces, before_each = "--exported-interface")
args.add("--check-exports")
args.add("--packages-out", impl)
args.add("--sig-out", sig)
run_bosatsu_tool(
    ctx,
    args = args,
    inputs = depset(srcs + direct_ifaces + [label_map], transitive = [implicit_ifaces]),
    outputs = [impl, sig],
    progress_message = "Compiling Bosatsu group %{label}",
)

# Inside run_bosatsu_tool, with compiler = ctx.toolchains[...].bosatsu_compiler:
launch = ctx.actions.args()
launch.add_all(bosatsu_jvm_flags(compiler))
launch.add("-jar", compiler.compiler_jar)
launch.add_all(["tool", "bazel-worker"])
args.set_param_file_format("multiline")
args.use_param_file("@%s", use_always = True)
ctx.actions.run(
    executable = compiler.java_executable,
    arguments = [launch, args],
    inputs = inputs,
    tools = compiler.tools,
    outputs = outputs,
    env = compiler.env,
    mnemonic = "Bosatsu",
    progress_message = progress_message,
    execution_requirements = {
        "requires-worker-protocol": "json",
        "supports-path-mapping": "1",
        "supports-workers": "1",
    },
    toolchain = "@rules_bosatsu//:compiler_toolchain_type",
    use_default_shell_env = False,
)
```

The operation and its arguments must share the one `Args` object that uses the params file: Bazel writes only that object's arguments to the file, and a worker needs the flagfile to be the final argument. `compiler.env` sets `LC_CTYPE=C.UTF-8` on both Linux and macOS so Java decodes non-ASCII file names and the action environment stays the same. Declare that toolchain type on the rule. Package compilation, library inspection, C emission and JSON rendering use the same `Bosatsu` action mnemonic. With the same launch configuration, these singleplex actions share a worker pool and use one Bazel strategy setting. Bound worker count, heap and compiler parallelism together against the execution machine. The ordinary action still works on a remote executor that starts a fresh process. [Creating workers](https://bazel.build/remote/creating) · [Persistent worker keys and sandboxing](https://bazel.build/remote/persistent) · [Args](https://bazel.build/rules/lib/builtins/Args#use_param_file) · [Action toolchains](https://bazel.build/rules/lib/builtins/actions#run)

The JVM file runner loads the jar’s bundled JNA bridge when replacing a changed, existing POSIX output. Point `-Djna.tmpdir` at a writable, private directory under the worker’s scratch root when launching the JVM. Use the action scratch directory for a one-shot invocation. This keeps native library extraction local to that process. Building into an empty output directory and retaining byte-identical outputs both bypass the bridge. Exercise a local rebuild with an empty `PATH` and a read-only home during toolchain qualification. Bazel deletes an action's declared outputs before running it, so the stage 1 toolchain passes no `-Djna.tmpdir`; add one through `jvm_flags` if a rule action ever writes over an existing file.

### Wire protocol

Use UTF-8 **newline-delimited JSON** on stdin/stdout. Each physical line contains one JSON object, with no length prefix. Request strings follow JSON escaping: standard escapes are accepted, while non-JSON escapes and literal control characters are rejected before dispatch, including inside ignored fields. Decode protobuf JSON field names, tolerate unknown input fields and supply protobuf defaults when missing or `null`. The decoder accepts `requestId`/`request_id` and `sandboxDir`/`sandbox_dir`; integer fields accept int32 JSON numbers or quoted integer strings, and input digests accept standard or URL-safe base64 with or without padding. Stdout is exclusively for protocol responses. Capture each action's diagnostics into its response and flush the newline immediately. Stderr is available for worker-lifetime logging. The JVM prints its own warnings and initialization errors on stdout unless told otherwise, so `bosatsu_jvm_flags` puts `-Xlog:disable -Xlog:all=warning:stderr:uptime,level,tags -XX:+DisplayVMOutputToStderr` ahead of the toolchain's `jvm_flags` on every launch. [Worker protocol definitions](https://github.com/bazelbuild/bazel/blob/9.2.0/src/main/protobuf/worker_protocol.proto) · [Bazel's JSON requirements](https://bazel.build/remote/creating) · [Protobuf JSON encoding](https://protobuf.dev/programming-guides/json/)

| Incoming `WorkRequest` field | Handling |
| --- | --- |
| `arguments` | Ordered string array, default `[]`. The first argument names the operation in `BazelWorker.Operation`; dispatch the received vector directly without expanding another `@params` file. An empty or unregistered operation is an action failure. |
| `inputs` | Array, default `[]`, of objects with `path` and optional `digest`; each defaults to empty. V1 decodes this metadata but does not use it for path authorization or result reuse; commands read the files named by their arguments on every request. `digest` is a protobuf bytes field encoded in base64 and is treated as an opaque token. Missing or empty digests do not change execution. Unknown fields in the request and its input objects are ignored. |
| `requestId` | Integer, default `0`. Zero is singleplex. Match the incoming ID in every action response. An ID is independent of the action cache key. |
| `verbosity` | Integer, default `0`. V1 accepts the value and ignores it. It does not emit worker debug logging; captured action diagnostics are returned at every level. |
| `cancel` | Boolean, default `false`. A request with `cancel: true` is an unsupported control and is ignored without a response. V1 does not advertise or implement cancellation. |
| `sandboxDir` | String, default empty for singleplex. A nonempty value returns an action failure. Action paths remain relative to the process's startup working directory; the worker never changes the process-wide working directory. |

Example request and response, shown on their respective streams. The request's omitted ID defaults to zero. The short digest illustrates an opaque byte token.

```json
{"arguments":["compile-packages","--error-unused-interfaces","--src","app/Types.bosatsu","--packages-out","out/types.bosatsu_package","--sig-out","out/types.bosatsig"],"inputs":[{"path":"app/Types.bosatsu","digest":"AQID"}]}
```

```json
{"requestId":0,"exitCode":0,"output":"","wasCancelled":false}
```

If type checking fails, return one response for the same request. The newline in this diagnostic is escaped on the wire. The JVM remains available for the next build action.

```json
{"requestId":0,"exitCode":1,"output":"app/Types.bosatsu:4: unknown name 'token'\n","wasCancelled":false}
```

A `WorkResponse` has integer `exitCode`, string `output`, integer `requestId` and boolean `wasCancelled`; v1 always returns `wasCancelled: false`. The worker starts only with `java -jar bosatsu.jar tool bazel-worker --persistent_worker`. It reads one UTF-8 JSON object per physical line, accepts LF and CRLF line endings, and handles requests sequentially. Each non-cancellation request gets one complete JSON response line, flushed immediately. The response's `output` is captured action stdout followed by captured action stderr, preserving their order within each stream.

On success return only after declared outputs are published and closed, captured streams are closed, supervised request work has finished, and request scratch has been cleaned. On an ordinary command or publication failure, discard partial staged results, finish the request cleanup, and return a nonzero response; the next request can still run. Handle an invalid command inside a decoded request as an action failure. A clean EOF ends successfully. EOF partway through a line, invalid UTF-8, invalid JSON, or an invalid known field has no trustworthy request to answer: write a transport diagnostic to stderr and exit nonzero so Bazel can retire the broken process. Stdout contains only response lines.

Cancellation and multiplexing are later capabilities. Only when implemented and tested should the rule advertise their execution requirements. A later cancel message such as `{"requestId":7,"cancel":true}` may end the original request with `{"requestId":7,"wasCancelled":true}`. Exactly one response belongs to each original non-cancel request. A cancel control message gets no second response; a late cancellation for completed work is ignored. Do not leave asynchronous writes running after any response.

### Cache safety and acceptance

Reuse the JIT, classloader, immutable Predef and bounded executor first. Disable the filesystem inference cache for Bazel requests. A future bounded in-memory cache must include compiler/codec identity, compilation and lint options, file contents, and the dependency-interface context used to decode them. Keying by path, library name/version, or a request ID alone yields stale results after an edit. With a missing input digest, recompute from the declared file or bypass the cache. Use a request-local scratch directory under the action working directory and clean it before responding. Keep diagnostics and action outputs identical in fresh, warm and restarted processes. [Bosatsu compile cache keys](../../core/src/main/scala/dev/bosatsu/cache/CompileCache.scala)

```sh
bazel build --strategy=Bosatsu=worker,sandboxed --worker_sandboxing //app:demo
bazel build --strategy=Bosatsu=sandboxed //app:demo
bazel aquery 'mnemonic("Bosatsu", deps(//app:demo))'
```

The reusable candidate-jar harness exercises direct, one-shot, and persistent parity, including the strict-interface matrix, recovery, framing, publication, and restart cases:

```sh
python3 scripts/test_bazel_worker.py --jar <resolved-candidate-assembly>
```

This Linux-local harness drives the assembled candidate JVM and qualifies its transport and command behavior. It does not establish Bazel server integration. Later Bazel rule qualification must still compare worker and sandboxed `SpawnExec` records, output digests, and the program result. For that integration, use separate output bases with no prepopulated action cache or force fresh inputs so both strategies execute; Bazel action-cache hits dispatch no work request. Measure worker speed only on action misses. The transport fixture above confirmed that Bazel 9.2.0 expanded the param file into `arguments` and omitted the singleplex zero ID.

## Gazelle

Ship a Go extension in a custom `gazelle_binary`, in a separate `rules_bosatsu_gazelle` module so that rules_bosatsu users who do not run Gazelle never take rules_go or Gazelle as dependencies. It reads source headers with its own Go parser, so running Gazelle starts no JVM and needs neither the compiler jar nor a JRE. Index local package names, imports and exposures from those headers. Default to grouping by Bazel directory, in a group named after the directory, preserve hand-chosen groups and allow singletons. The toolchain index maps standard packages to `@bosatsu_toolchains//:core` or their verified source replacements; until 6b, a `# gazelle:resolve_regexp bosatsu ^Bosatsu/ @bosatsu_toolchains//:core` directive does. Each `bosatsu_import` writes its package/exposure index in its inspection action. The `bosatsu_imports` extension also writes a hub repository whose `:index` target collects every declared import's index. The `gazelle` target takes it as `data`, so `bazel run //:gazelle` builds the index from the same verified artifacts before Gazelle reads it. Every import is a direct dependency of the root module, so an exposed foreign package has a usable label even when another import reached it. [Extending Gazelle](https://github.com/bazel-contrib/bazel-gazelle/blob/master/extend.md) · [Keeping the Go header reader in sync](#keeping-the-go-header-reader-in-sync)

Resolve each group's imports to `deps` and its own declared exposures to `exports`. Remove local names and Predef, deduplicate labels within each attribute and sort them. The compiler follows transitive public signatures. Gazelle never needs to run a source generator to infer its dependencies. A generated package can be indexed by name or mapped with a resolve directive.

Report the source import or exposure behind a missing or ambiguous provider, with an explicit override available. Detect group cycles across both attributes. Preserve both attributes for unreadable or generated sources and partial indexes. A complete run removes stale edges and respects `# keep`. Build the result and verify a second run is stable.

Preserve hand-authored `bosatsu_test` targets. A package-local directive such as `# gazelle:bosatsu_test math` can generate `bosatsu_test(name = "math_test", packages = ":math")` for an explicitly selected group. Recognize an existing test for the group before generating another one, and diagnose a conflicting target at the chosen label. Test bindings can have arbitrary names and inferred types. The typed compiler discovers them when building the runner.

Programs are declared too, never inferred from types. A directive such as `# gazelle:bosatsu_binary demo Demo/Main` generates `bosatsu_binary(name = "demo", packages = ":main", main_package = "Demo/Main")`, where `:main` is the group holding `Demo/Main`. Preserve hand-authored `bosatsu_binary` targets in the same way, and diagnose a declared package that no local group holds.

When a source library producer is added, extend this same index with its exported packages. Generate membership and library visibility from explicit policy and typed exposures. No group owner field or library root declaration is needed for packages-only generation.

### Protobuf package groups

[`bosatsu_protobuf`](../../rules_bosatsu/private/protobuf.bzl) takes one `proto_library` in `deps`. Its aspect follows `deps` and forwards groups through source-less aliases. Each source-bearing target has one generation action and one group compilation, shared across diamonds and wrappers. A wrapper supplies one group through `BosatsuPackagesInfo` and offers `bosatsu_sources` for inspection. Wrap each contributing library separately when an alias spans several groups.

Generation reads `ProtoInfo.direct_descriptor_set` and the transitive descriptor sets. The compiler deduplicates paths, resolves references using the full schema, and writes only the direct files. Each logical import path determines one package, so two files in protobuf package `demo` can become `Proto/Demo/V1/Entity` and `Proto/Demo/V1/Payload`. Keep local names stable across actions and alias conflicting imported types and their codecs together. Export constructors for messages, enum values and oneof cases. Expose the foreign packages in those public signatures, including the core types.

Protoc checks schema dependencies. At analysis time the aspect knows the available descriptor groups and core, while the exact generated imports and exposures depend on the descriptors. It passes their public signature closure as candidates to `compile-packages` and forwards those interfaces for inferred types. The generated signatures record the actual exposures. Handwritten consumers still require exact direct `deps` and `exports`. An inherited signature never grants a handwritten import.

The [Gazelle extension](../../rules_bosatsu_gazelle/README.md#protobuf) indexes wrappers from the local proto rule's source names and import prefixes. The directory directive `# gazelle:bosatsu_protobuf payload_proto` requests a wrapper for that target. Go needs only the path-to-package convention. Gazelle runs before protoc and knows nothing about fields, type references or codecs. Use `gazelle:resolve` when the mapping is unavailable statically.

### Keeping the Go header reader in sync

The Go reader parses only what `tool headers` reports: the package name, each import's package with its original and local names, and `exposes`. Like the compiler, it stops at the first body line and rejects a header keyword there unless the line starts a binding such as `from = 1`. It checks only how that binding starts (`=`, `:`, `as`, or `|` after the keyword), so it accepts a few lines the compiler's binding parser rejects, such as `from: = 1`. The compiler's full parse rejects those files too, so the difference never reaches a build. It writes the same JSON as `tool headers`, so the two outputs can be compared directly. [Header grammar](../../core/src/main/scala/dev/bosatsu/Package.scala) · [Body boundary](../../core/src/main/scala/dev/bosatsu/tool/PackageResolver.scala) · [`tool headers`](../../core/src/main/scala/dev/bosatsu/tool_command/HeadersCommand.scala)

The compiler is the reference. The `bazelRules` CI job, which already builds the jar and runs Bazel, runs both readers over every tracked `.bosatsu` file and a directory of header fixtures:

- For a file the jar accepts, both must write the same JSON, with imported names spelled as `tool headers` spells them.
- For a file the jar rejects, the Go reader must reject it too, apart from the binding lines above. The messages are not compared.

The fixtures cover forms the repository's own sources rarely or never use:

- comments on and between header lines, blank lines and tabs;
- CRLF line endings, a byte-order mark and malformed UTF-8, which the harness writes rather than commits, since an editor or git setting could rewrite them;
- operator and backticked names, and renames in multi-line parenthesized lists with trailing commas;
- an empty `exposes ()`;
- bodies that begin with bindings such as `from = 1`, `fromage = 1` or `export: Int = 1`;
- the rejected headers of the [headers command tests](../../cli/src/test/scala/dev/bosatsu/HeadersCommandTest.scala), such as a misplaced import and incomplete clauses.

A change to header syntax adds a fixture in the new form, so the check fails until the Go reader handles it.

Nothing couples the two readers at runtime, and a mismatch cannot produce a wrong build. Each group built with the new compiler uses `--check-exports` and `--error-unused-interfaces`, so a dependency the Go side misses, adds or misresolves fails that compile with the compiler's diagnostic, and Gazelle reports a file the Go reader cannot parse, leaves its directory's targets unchanged and keeps both dependency lists until it parses. The check exists so that Gazelle writes BUILD files that build, not to protect the build. Randomly generated sources can join the corpus if the fixtures miss a mismatch.

## Delivery order and acceptance tests

Merge the consumer-facing `tool` changes first. The subsequent Bazel milestones are independently usable in the order **compiler jar and JRE → packages → C runtime and target C toolchain → test → binary → import**. Package compilation can ship as soon as its file commands and compiler toolchain work. Gazelle can grow alongside each rule.

### Implementation tracker

Stage 0 lands the compiler and release-workflow changes as isolated PRs. Each has a check that can run without a Bosatsu Bazel rule. Stages 1–7 use the acceptance tests detailed below. [Command contracts](#commands-and-files) · [Worker protocol](#persistent-jvm-worker)

Change **Complete?** to **Yes** when the implementation has landed and its acceptance check passes. Link the implementing PR in the row. If the design changes, update the row and the corresponding design section in the same PR.

| Step | Complete? | Change and prerequisites | Acceptance check |
| --- | --- | --- | --- |
| 0a. Request-scoped execution | Yes | Factor a file-command runner out of JVM `Main` and `PathModule`. Return status and diagnostics to the caller, isolate paths and scratch files, and stage declared outputs on success. | Run good, invalid and good requests in the same JVM and verify diagnostics, outputs and exit statuses. Check a dangling output link on first build and rebuild, rollback of a write-only output, preservation of group access, and a bad output path followed by a successful request. [PR #2463](https://github.com/johnynek/bosatsu/pull/2463) · [Runner tests](../../cli/src/test/scala/dev/bosatsu/FileCommandRunnerTest.scala) · [Output publication tests](../../cli/src/test/scala/dev/bosatsu/StagedOutputsTest.scala) |
| 0b. Source headers | Yes | Add `tool headers` over explicit source files using the language parser. Emit stable package names, imports and `exposes`. | Reorder input files and change a private body. The header bytes stay identical. Capture malformed or misplaced declarations with file-level diagnostics and preserve the last valid index. [PR #2463](https://github.com/johnynek/bosatsu/pull/2463) · [Header command tests](../../cli/src/test/scala/dev/bosatsu/HeadersCommandTest.scala) |
| 0c. Canonical package interfaces | Yes | Define the deterministic per-package signature and exposure encoding and decoder. Resolve foreign definitions from explicitly supplied interfaces. Preserve required type and ABI information, including opaque types. | Round-trip multi-package signatures, foreign types, constructors and aliases. With narrowing disabled, index X and Sibling and resolve only the selected root’s foreign references. Private-body edits preserve signature bytes and required export edits change them. Check warm/cold agreement with stale embedded legacy aliases and read a 3,000-package re-export chain through both readers. [PR #2464](https://github.com/johnynek/bosatsu/pull/2464) · [Signature tests](../../core/src/test/scala/dev/bosatsu/PackageSignaturesTest.scala) |
| 0d. Batched file compilation | Yes | On 0a and 0c, add `tool compile-packages` with explicit sources/interfaces and named bundle and signature outputs. Preserve private bindings needed for test discovery and ordering. | Compile two groups from files, using only the first group's signature to type-check the second. Decode both outputs, check private tests survive and ensure implicit Predef is handled once per compilation. Supply an exposed owner as source and as a signature, then remove its required type and check that both builds fail. [PR #2464](https://github.com/johnynek/bosatsu/pull/2464) · [Group command tests](../../cli/src/test/scala/dev/bosatsu/CompilePackagesCommandTest.scala) |
| 0e. Strict direct interfaces | Yes | On 0b–0d, add the shared import/exposure resolver, per-file label provenance and `--error-unused-interfaces`. Apply the check before combining or narrowing files. | Inherit Y when X exposes Y, reject private P and cover recursive exposures. With X and Sibling in one raw signature and only Sibling exposing Y: A importing X succeeds without Y, accepts an unused implicit Y, rejects a direct Y, and importing Sibling diagnoses missing Y until it is supplied. Exercise fresh and reused file-command requests. Repeat the matrix over the worker transport in 0j–0k. [Strict interface fixtures](../../cli/src/test/scala/dev/bosatsu/StrictInterfacesCommandTest.scala) |
| 0f. Structural graph checks | Yes | Add `tool validate-graph` for explicit root and node manifests. Track group identities, reachable names and parent edges. Start with local group graphs. | Verify local checks read only direct memberships and stay cached when only a direct child’s outgoing edges change. Reject a membership-only file in a full scan. For chains of N and 2N groups, count manifests visited across validators for one requested root and require linear growth. Visit a shared diamond node once and report both paths for a collision. |
| 0g. Local native compilation scope | Yes | On 0d, decode the runtime manifest and compiled local bundles, supply effective Predef exactly once, and resolve native extern requirements. Feed the existing C backend a reusable compilation scope. | Decode separately compiled groups with an empty library graph in a clean directory. Resolve ordinary and Predef references. Reject duplicate or missing implementations, stale imports and changed exposed-owner layouts. Check that private edits preserve caller bytes. [Scope tests](../../core/src/test/scala/dev/bosatsu/LocalRuntimeScopeTest.scala) |
| 0h. Test C emission | Yes | On 0g, add `tool emit-c --test-packages`. Discover test roots in the one selected bundle, tree-shake from those bindings and emit declared C outputs. | Generate C from compiled inputs only. Run a native fixture for private `Test` and `ProgTest`, passing and failing assertions, an empty selection and a dependency whose suite must be excluded. Reject incompatible `ProgTest` layouts, missing reachable native bindings and a mismatched `Bosatsu/Num/Int64`. Fold literal Int64 conversions from the core source and protect declared inputs from aliased outputs. [Native fixture](../../scripts/test_emit_c.py) |
| 0i. Program C emission | Yes | On 0g, add `tool emit-c --main-packages FILE --main-package NAME` as the program selector, validate the selected root group and main type, and emit declared C outputs. | From the separately compiled Prog/Types/Api/Main bundles, generate C and link a program that exits 7. Reject a main outside the selected group or with an invalid type. Neither emission mode invokes a host C compiler. [Implementation](../../core/src/main/scala/dev/bosatsu/tool_command/EmitCCommand.scala) · [CLI checks](../../cli/src/test/scala/dev/bosatsu/EmitCCommandTest.scala) · [Native fixture](../../scripts/test_emit_c.py) |
| 0j. One-shot worker arguments | Yes | On 0a and 0d, add the `tool bazel-worker @params` dispatcher for file operations. Keep filenames and multiline parameter-file semantics consistent with the standalone CLI. | Run the candidate jar on a params file containing paths with spaces and non-ASCII characters. Compare output bytes, diagnostics and status with the direct invocation. [Issue #2475](https://github.com/johnynek/bosatsu/issues/2475) · [Candidate-jar harness](../../scripts/test_bazel_worker.py) · [Launcher passthrough test](../../scripts/test_launcher_passthrough.sh) · [Worker unit tests](../../cli/src/test/scala/dev/bosatsu/BazelWorkerTest.scala) |
| 0k. Persistent JSON worker | Yes — [#2484](https://github.com/johnynek/bosatsu/issues/2484) | On 0j, add the `--persistent_worker` entry point over the shared `BazelWorker.Operation` registry and request-scoped runner. Use sequential UTF-8 physical-line framing, immediate response flushes, request-local diagnostics and cleanup, cache-free recomputation, and clean EOF handling. V1 ignores cancellation controls and verbosity, rejects nonempty `sandboxDir`, and does not advertise cancellation or multiplexing. Future inspection and verification operations join the same registry after implementation. | Pass `sbt "cli/test; cli/assembly"`, `python3 scripts/test_bazel_worker.py --jar <resolved-candidate-assembly>`, `./scripts/test_launcher_passthrough.sh` and `./test_cli.sh` on Linux. The harness drives the assembled candidate through direct, @params, warm-worker and restarted-worker paths, including changed bytes, failures, framing and strict interfaces. This local candidate evidence does not replace later Bazel integration qualification. |
| 0l. Inspect verified imports | Yes | On 0c, add `tool inspect-library` over declared files. Verify artifact digests and name/version. Project each exported interface with its owner and provider identities for its exposure edges. Emit the scoped implementation view and descriptor. [InspectLibraryCommand](../../core/src/main/scala/dev/bosatsu/tool_command/InspectLibraryCommand.scala) · [LibraryInspection](../../core/src/main/scala/dev/bosatsu/tool/LibraryInspection.scala) | Read an existing released library with verified dependencies. Recover scoped exposure edges for an unindexed interface. Check the interface projection is stable across implementation-only changes. Reject a bad hash or incomplete declared dependency context, including a second diamond edge claiming another digest for an already verified name/version. [Projection tests](../../core/src/test/scala/dev/bosatsu/tool/LibraryInspectionProjectionTest.scala) · [Graph tests](../../core/src/test/scala/dev/bosatsu/library/VerifiedLibraryGraphTest.scala) · [Command tests](../../core/src/test/scala/dev/bosatsu/InspectLibraryCommandTest.scala) |
| 0m. Validate imported scopes | Yes — [#2495](https://github.com/johnynek/bosatsu/issues/2495) · [PR #2540](https://github.com/johnynek/bosatsu/pull/2540) | On 0f and 0l, extend structural validation, signature selection and batched compilation to per-member import bindings and the selected toolchain core. Resolve each member's complete public closure from its roots through one shared resolver, including separately compiled local signatures and source-wrapper exposures. Persist the checked bindings in scoped bundle requirements. 0n receives `ProtoConverter.packagesFromProtoScoped` and `PlatformIO.readPackagesScoped` as its decoder boundary. | Accept the Parser diamond and legal private versions, including disjoint member closures in one batch. Reject two visible releases with both complete routes even when signatures match or package names differ, including through a source wrapper's exposures. Reject omitted bindings in compilation and graph validation. Compile against a local signature under strict unused checking. Coalesce identical core references; reject a conflicting core on a private path. Run `sbt "coreJVM/test; cli/test; coreJS/test; cliJSJS/test; cli/assembly"`, `./test_cli.sh`, and the scoped candidate cases in `scripts/test_bazel_worker.py`. [PackageBindings](../../core/src/main/scala/dev/bosatsu/tool/PackageBindings.scala) · [Binding tests](../../core/src/test/scala/dev/bosatsu/tool/PackageBindingsTest.scala) · [PackageSignatures tests](../../core/src/test/scala/dev/bosatsu/PackageSignaturesTest.scala) · [Scoped compiler tests](../../core/src/test/scala/dev/bosatsu/tool/CompilerApiScopedTest.scala) · [Decoder tests](../../core/src/test/scala/dev/bosatsu/ProtoConverterTest.scala) · [Graph tests](../../core/src/test/scala/dev/bosatsu/GroupGraphTest.scala) · [Compile tests](../../cli/src/test/scala/dev/bosatsu/CompilePackagesCommandTest.scala) · [Validation tests](../../cli/src/test/scala/dev/bosatsu/ValidateGraphCommandTest.scala) · [Scoped fixtures](../../test_workspace/inspect_library/README.md) · [Candidate worker tests](../../scripts/test_bazel_worker.py) |
| 0n. Emit C for mixed graphs | Yes — [#2611](https://github.com/johnynek/bosatsu/issues/2611) · [PR #2617](https://github.com/johnynek/bosatsu/pull/2617) | On 0h, 0i, 0l and 0m, teach both C emission modes to resolve imported implementations and native bindings within their library scopes. | Generate a working program and test using a pinned library. Link and run two private releases exporting the same package and symbol with different signatures. Check both results and diagnose incompatible native bindings. |
| 0o. Inspect import descriptors | Yes | On 0l, expose file-only descriptor inspection for walking a release's dependency closure, including legacy hashes and scoped edges. No build step uses it, and the lock tool (6c) reads libraries itself. [InspectLibraryCommand](../../core/src/main/scala/dev/bosatsu/tool_command/InspectLibraryCommand.scala) · [Candidate-worker resolver checks](../../scripts/test_bazel_worker.py) | Enumerate both versions in a private-release fixture with their referring edges. From a pinned Parser artifact enumerate its closure, verify child hashes before trusting child descriptors, derive SHA-256 for a BLAKE3-only edge, and reject a tampered child. Repeated inspection yields the same repository inputs and package index. [Serialized graph fixtures](../../test_workspace/inspect_library/README.md) · [Fixture preparation](../../scripts/prepare_inspect_library_fixtures.py) · [Candidate jar checks](../../scripts/test_bazel_worker.py) |
| 0p. Compiler/core/runtime compatibility | Yes | Add `tool verify-toolchain` against a detached manifest. Verify only requested components, with an additional archive check for jars advertising a runtime hash. | The command and JVM/Scala.js suites cover the manifest schema, exact requested-component reads, core identity/source checks, runtime stamp states and failure-safe stamp publication. `scripts/test_bazel_worker.py` exercises the exact candidate jar for matched compiler-only, binary core, source core and native requests, plus independently mismatched compiler/core/runtime bytes and invalid core/source replacements; each case compares direct and one-shot worker results. |
| 0q. CLI cutover and artifact qualification | Yes — [#2618](https://github.com/johnynek/bosatsu/issues/2618) · [PR #2619](https://github.com/johnynek/bosatsu/pull/2619) | Exercise the candidate deploy jar through its file CLI and worker entry points. Migrate CI, sanitizer and Valgrind callers when retiring superseded commands. Have release/CI generate and pin the manifest after building the jar, core and runtime archive. | Round-trip the manifest against the staged files. Run the same native program using `Bosatsu/Prog` and a `ProgTest` using a core external against the exact tuple that will be distributed. Hand off the jar alone for compiler-only CI or the manifest and three local files for full CI. |
| 0r. Graph manifest writer | No | Add `tool graph-node`, the dual of `validate-graph`: write a group's node manifest and membership file from its source headers and declared edges, so a build tool other than Bazel can validate group graphs with the jar alone. Bazel checks graphs at composition and does not need it. | Write manifests for a chain, a diamond and a package claimed by two groups. Require `validate-graph` to accept and reject them exactly as it does equivalent hand-written manifests, in one-shot and worker modes. |
| 0s. Declared import edges | Yes | On 0l, let full `inspect-library` take the root's declared direct edges, each `public` or `private`, and require them to match its descriptor exactly: every public and legacy unused-transitive-public edge declared public, every private edge declared private, and every declared entry used by some edge. `bosatsu_import` passes its `exports` and `deps` this way. [InspectLibraryCommand](../../core/src/main/scala/dev/bosatsu/tool_command/InspectLibraryCommand.scala) · [LibraryInspection](../../core/src/main/scala/dev/bosatsu/tool/LibraryInspection.scala) · [Tests](../../core/src/test/scala/dev/bosatsu/InspectLibraryCommandTest.scala) | Inspect the Parser fixture with matching edges, a missing edge, an unused entry and a public edge declared private. Require the last three to fail naming the edge, in one-shot and worker modes. The command tests check signature bytes are the same with and without the check and in any declaration order; the Bazel harness runs the three failures in a worker and sandboxed. [Stage 6](#6-consume-external-code-with-bosatsu_import) |
| 0t. Stand-in releases | Yes | On 0o and 0s, let a dependency-context entry list the older releases of its major version that it stands in for, and resolve each recorded edge to the one declared release that answers it. Verification, decoding, projections, scoped compilation and C emission then use the answering release. Compatibility is not checked: that belongs to whatever writes the context. The rules write the field from a lock (6c). [VerifiedLibraryGraph](../../core/src/main/scala/dev/bosatsu/library/VerifiedLibraryGraph.scala) · [LibraryInspection](../../core/src/main/scala/dev/bosatsu/tool/LibraryInspection.scala) · [Tests](../../core/src/test/scala/dev/bosatsu/library/VerifiedLibraryGraphTest.scala) | Verify, decode and evaluate a library through a 1.1.0 release standing in for the 1.0.0 it recorded, and emit C that links the 1.1.0 code. Refuse an unclaimed newer release, a recorded release declared beside its stand-in, two stand-ins for one release, and a claim on a newer release or another major version. [Stand-in releases](#stand-in-releases) |
| Optional after 0e. Narrow interfaces | No | Add `tool select-interfaces` as a separate cache optimization. The packages rule can ship with whole direct and inherited signatures. | Compare raw and narrowed builds on the X/Sibling/Y fixture. Both enforce the same strict deps on the original declarations. Measure action misses after unrelated edits to a wide provider. |
| 1. JVM compiler toolchain | Yes | Register the pinned jar and exec JRE. Support release-manifest selection and the local jar-only form. [rules_bosatsu](../../rules_bosatsu/README.md) · [Extension](../../rules_bosatsu/extensions.bzl) · [Repository rules](../../rules_bosatsu/private/repositories.bzl) · [Toolchain](../../rules_bosatsu/private/toolchain.bzl) | Resolve a valid local jar with downloads disabled and an empty artifact cache. Reject an altered manifest or substituted jar. Run the compiler directly on a Predef-only group with core and runtime files absent. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>` (the `bazelRules` CI job). [Stage 1](#1-register-the-jvm-compiler-toolchain) · [Bazel harness](../../scripts/test_bazel_rules.py) · [Fixture](../../rules_bosatsu/tests/compiler_toolchain/BUILD.bazel) · [PR #2635](https://github.com/johnynek/bosatsu/pull/2635) |
| 2a. Package compilation | Yes | Build `bosatsu_packages` and expose `@bosatsu_toolchains//:core` through the standard library provider. [defs.bzl](../../rules_bosatsu/defs.bzl) · [bosatsu_packages](../../rules_bosatsu/private/packages.bzl) · [Core projection](../../rules_bosatsu/private/library.bzl) · [Providers](../../rules_bosatsu/private/providers.bzl) | Produce both artifacts with the compiler alone. Compile a group importing `Bosatsu/Prog` against the matched core interface with the runtime unavailable. Reject a same-version core with the wrong digest and an unused core dep. Exercise the wide-signature checks. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>` (the `bazelRules` CI job). [Stage 2](#2-compile-with-bosatsu_packages) · [Fixtures](../../rules_bosatsu/tests/packages) · [PR #2637](https://github.com/johnynek/bosatsu/pull/2637) |
| 2b. Package caching | Yes | Verify that a group's dependents recompile only when its signature bytes change. [Cache fixture](../../rules_bosatsu/tests/packages/cache) · [Bazel harness](../../scripts/test_bazel_rules.py) | Read execution logs after a cold build, a no-op, a body edit, a body edit to a package imported within its group, an exposed-type edit and an unused new export, after reverting each edit, and in a fresh output base sharing the disk cache. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>` (the `bazelRules` CI job). [Stage 2](#2-compile-with-bosatsu_packages) · [PR #2638](https://github.com/johnynek/bosatsu/pull/2638) |
| 2c. Gazelle for local groups | Yes | Generate `bosatsu_packages` rules from headers read in Go: local grouping, the header index and exposure resolution. Generate explicitly selected `bosatsu_test` targets and declared `bosatsu_binary` mains, and preserve hand-written ones. [rules_bosatsu_gazelle](../../rules_bosatsu_gazelle/README.md) · [Extension](../../rules_bosatsu_gazelle/bosatsu) · [Header reader](../../rules_bosatsu_gazelle/headers) · [Fixtures](../../rules_bosatsu/tests/gazelle) · [Bazel harness](../../scripts/test_bazel_rules.py) | Check the Go header reader against `tool headers` over every tracked `.bosatsu` file and the header fixtures. Generate exactly X and Y as A's deps when A imports X, X exposes Y and X privately uses P, and build what Gazelle writes for the packages fixtures. Generate a test for a group a directive selects and a binary for a declared main, keep an existing test or binary, and diagnose a conflicting target at the chosen label. Regenerate twice and compare BUILD files. [Stage 2](#2-compile-with-bosatsu_packages) · [Test targets](#gazelle) · [Header parity](#keeping-the-go-header-reader-in-sync) |
| 3. Native runtime and toolchain | Yes | Build the runtime, GC and libuv with pinned target tools as `@bosatsu_toolchains//:runtime`, verified against the manifest and the jar before any target can read them. [C runtime BUILD files](../../rules_bosatsu/private/c_runtime) · [Repository rules](../../rules_bosatsu/private/repositories.bzl) · [Native fixture](../../rules_bosatsu/tests/native) · [PR #2641](https://github.com/johnynek/bosatsu/pull/2641) · [Bazel harness](../../scripts/test_bazel_rules.py) | With the zig toolchain and host detection off, build a C test on the catalog runtime and run it and the archive's own test; every header comes from the toolchain or the pinned sources. Resolve local and catalog inputs offline after prefetch. Fail before any C compile for a swapped, missing or unsupplied archive, a jar/runtime BLAKE3 disagreement or an unpinned C source. A C define edit keeps group compiles cached, another jar misses them, and a cross-build produces a binary for its target. CI runs this on Linux x86_64 and macOS arm64. [Stage 3](#3-add-the-c-runtime-and-target-c-toolchain) |
| 4. In-package tests | Yes | Add `bosatsu_test`: emit C for one group's tests from the reachable implementations, then compile and link it with the target C toolchain and `@bosatsu_toolchains//:runtime`. `emit-c` links groups compiled against core's interface and names bundles by label. [bosatsu_test](../../rules_bosatsu/private/test.bzl) · [Native actions](../../rules_bosatsu/private/native.bzl) · [Fixtures](../../rules_bosatsu/tests/suites) · [Bazel harness](../../scripts/test_bazel_rules.py) | Run a private suite and diagnose a group with no test entries. Reject a package supplied by two groups at C emission, naming both labels. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>`. Gazelle test generation moved to 2c. [Stage 4](#4-run-tests-with-bosatsu_test) |
| 5. Native programs | Yes | Add `bosatsu_binary`: emit C for one group's `Bosatsu/Prog::Main` and link it as a test is linked. `emit-c` checks a core source replacement by its recorded source digest and binds its externals to the runtime. [bosatsu_binary](../../rules_bosatsu/private/binary.bzl) · [Native actions](../../rules_bosatsu/private/native.bzl) · [Fixtures](../../rules_bosatsu/tests/programs) · [Bazel harness](../../scripts/test_bazel_rules.py) | Run the demo with core and with the verified `Prog.bosatsu` source; both exit 7. Pass a program the target's `args` and those after `--`. Confirm a binary and test sharing a group compile that group once. Reject a modified replacement, a replacement beside core and a package two groups supply at C emission, naming the labels. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>`. Gazelle main declarations moved to 2c. [Stage 5](#5-build-programs-with-bosatsu_binary) |
| 6a. Verified imports | Yes | On 0s, add the `bosatsu_import` rule with explicit `exports` and `deps`, and the `bosatsu_imports` extension, which downloads each `library` tag against its pin and writes that rule. Wire imports into compilation and native emission. Preserve separately pinned releases under distinct labels. [bosatsu_import](../../rules_bosatsu/private/library.bzl) · [bosatsu_imports](../../rules_bosatsu/extensions.bzl) · [Native actions](../../rules_bosatsu/private/native.bzl) · [Fixtures](../../rules_bosatsu/tests/imports) · [Bazel harness](../../scripts/test_bazel_rules.py) | Build and run a program importing a mirrored Parser that exposes Common. Reject a bad pin, a wrong name or version, a missing, unused or misclassified edge, a child whose bytes miss its parent's pin, and conflicting bytes at one name/version. Resolve a private diamond with two versions of one library. Build a vendored import. Rebuild offline after `bazel fetch`. Run `sbt "cli/assembly"`, then `python3 scripts/test_bazel_rules.py --jar <candidate-assembly-jar>`. [Stage 6](#6-consume-external-code-with-bosatsu_import) |
| 6b. Mixed consumer and Gazelle | No | Connect third-party libraries to source groups, the toolchain core and Gazelle through the import index. | Build and test a local group importing Parser and the matched core. Reject an incompatible core reached through Parser. Generate the same BUILD deps twice. Link and run both private releases, reject a visible version conflict, and preserve downstream type-check hits for an implementation-only edit. [Stage 6](#6-consume-external-code-with-bosatsu_import) |
| 6c. Dependency lock | Yes | On 0t and 6a, add `tool lock`: select one release for each library name and major version the wanted libraries reach, prove each substitution from the newer release's history, and write a lock of URIs, hashes and edges. Add the `lock` and `dep` tags, which turn the lock into `bosatsu_import` repositories behind `@bosatsu_deps`, and `@bosatsu_deps//:pin`, which writes it. [`tool lock`](../../core/src/main/scala/dev/bosatsu/tool_command/LockCommand.scala) · [Locker](../../core/src/main/scala/dev/bosatsu/library/LibraryLocker.scala) · [Selection](../../core/src/main/scala/dev/bosatsu/library/LockResolver.scala) · [Hub rules](../../rules_bosatsu/private/lock.bzl) · [bosatsu_imports](../../rules_bosatsu/extensions.bzl) · [Fixture](../../rules_bosatsu/tests/locked) · [Tests](../../core/src/test/scala/dev/bosatsu/library/LibraryLockerTest.scala) · [Bazel harness](../../scripts/test_bazel_rules.py) | Lock Parser from one `dep` tag and build it from the lock's URIs and SHA-256s, with both releases of `shared`. Select a 1.1.0 release where a dependent recorded 1.0.0 and evaluate the dependent against it. Write the same bytes twice and accept them with `--check`. Fail the wanted targets, naming the pin command, for a missing lock and a changed `dep` tag, and fail `@bosatsu_deps//:core` the same way for another core library. Refuse a substitution with no history path, a forged or unpinned link, a wanted version older than one needed, and a file that changed under a lock. [Locking a dependency closure](#locking-a-dependency-closure) |
| 7a. JSON generation | Yes | On 2a and 6a, add scoped evaluation of compiled artifacts to the persistent worker dispatcher and call it from `bosatsu_json`. | Compare group, imported and mixed outputs with `json write`. Verify two render actions reuse one worker JVM and agree with sandboxed execution. Check visibility, unsupported types and externals, and compiler-only execution. [Stage 7](#generating-and-transforming-json-with-bosatsu_json) |
| 7b. JSON transformation | Yes | On 7a, add ordered JSON argument files and a batch input using the existing apply and traverse codecs. | Compare with `json apply` and `json traverse`. Feed in another target's generated JSON and check input-change invalidation, worker parity and offline rebuilds. [Stage 7](#generating-and-transforming-json-with-bosatsu_json) |

The producer-only commands `library-interface`, `assemble-library`, `history` and `publish-artifacts` belong to the optional producer phase below. Existing published libraries remain inputs to the consumer qualification.

### 1. Register the JVM compiler toolchain

Pin the release manifest in the catalog and register its verified compiler jar, exec JRE and worker-capable launcher. Accept local label/path overrides and a jar-only declaration. Exercise missing files, manifest tampering, in-place replacement with a warm cache and a separately SHA-valid jar from a different release. CI must build a Predef-only group without resolving core, the runtime or target tools. Equivalent verified compiler bytes at stable paths yield the same declared inputs.

**Implemented.** The `rules_bosatsu` module lives in [`rules_bosatsu/`](../../rules_bosatsu/README.md). Its catalog pins v0.0.71 by the SHA-256 of `bosatsu-toolchain.json` (`d3db48e6…`, as published in `bosatsu-toolchain.json.sha256`); the verified manifest pins the jar. The `bosatsu` extension creates `bosatsu_toolchain_manifest` (only when a manifest is selected), `bosatsu_compiler` and the `bosatsu_toolchains` hub. The jar always lands at `bosatsu.jar` in the same repository, so catalog downloads and staged copies give the same action key. `@bosatsu_toolchains//:compiler` pairs that jar with rules_java's JDK 17 for the execution platform, selected through an exec-configured `select()`. The toolchain cannot rely on `--tool_java_runtime_version`, which defaults to `remotejdk_11` in Bazel 9.2.0. Compiler-only resolution creates no core or runtime repository and configures no C toolchain.

[`scripts/test_bazel_rules.py`](../../scripts/test_bazel_rules.py) runs with Bazel 9.2.0 and `--ignore_all_rc_files`, and shares one repository cache across its cases. The first build fetches the Bazel modules, the JDK and the catalog release; every later build uses a fresh output base with `--repository_disable_download`, except the first build that uses core, which downloads it (see 2a below). The harness checks that:

- the catalog jar compiles the Predef-only fixture; neither the core library nor the runtime archive enters the repository cache, and no C toolchain is configured;
- `MODULE.bazel.lock` records the manifest pin, `--lockfile_mode=error` accepts it unchanged and rejects a changed tag;
- the candidate jar, by path and by label, compiles offline without entering the repository cache, with identical bytes from a persistent worker and a sandboxed one-shot action;
- a type error comes back as a Bazel diagnostic, and the same worker process then compiles an edited source;
- replacing a watched jar in place fails with both digests, and restoring it recovers;
- a missing jar, by label or by path, fails; by path, it fails even though the repository cache holds bytes with its expected digest;
- staged copies of the release, by label, by path and alongside `version`, give the catalog build's outputs and action key, and hit its disk cache entry;
- a tampered manifest (with and without `version`), manifests that the jar's `tool verify-toolchain` rejects (an unknown field, an invalid core version, an invalid source package) or that lack a version 1 compiler pin, and the candidate jar paired with the release manifest (with or without its own pin) are rejected;
- invalid tag combinations fail with specific messages.

CI runs the harness on Linux x86_64 and, since stage 3, on macOS arm64.

### 2. Compile with bosatsu_packages

- **2a. Group providers and actions.** Add the batched compile, strict direct interface edges and deterministic provider/output groups. Build `//app:api` in a fixture whose BUILD file loads only `bosatsu_packages` and whose MODULE registers only the compiler. Verify the `.bosatsig` and `.bosatsu_package` outputs, then compile a consumer using only the signature. Inspect repository fetches and `aquery` to confirm the runtime archive, GC, libuv and C toolchain were unnecessary. Include a group with an external declaration. On the X/Sibling/Y fixture, build once with whole direct signatures and once with optional projections when available. Assert the same pass/fail matrix from 0e. Build a second group against the declared toolchain core using `Bosatsu/Prog`. Supply only the verified core interface to its compile action. Confirm the runtime is never fetched, substituting another core with the same name/version is rejected before use, and an unused core edge is an error. Use a worker and a sandboxed one-shot action from clean output bases and compare outputs.

  **Implemented.** [`bosatsu_packages`](../../rules_bosatsu/private/packages.bzl) runs one `compile-packages` action per group with `--check-exports`, `--error-unused-interfaces` and an `--interface-labels` map, so a missing provider is reported with its import route and an extra one with its file and label. It returns `BosatsuPackagesInfo` (signature, implementation, sources and the transitive implementation and library sets) plus `bosatsu_signature` and `bosatsu_implementation` output groups. With a release manifest, `@bosatsu_toolchains//:core` provides `BosatsuLibraryInfo`. Its `inspect-library` action checks the core artifact's name, version and SHA-256, then projects its exported interface, using an empty dependency context because core has no dependencies. The `bosatsu_core` repository is created and fetched only when a group depends on core, from the catalog URL or from `core_library`/`core_library_path` through the same verified copy as the jar; a jar-only toolchain's `:core` fails analysis with a message naming the missing manifest. The harness's packages cases build the fixture whose `app` package loads only `bosatsu_packages` under a jar-only MODULE, compare worker and sandboxed bytes, check with `aquery` that consumers read signatures and never implementations or the core artifact, run the 0e matrix with labeled diagnostics, compile `Bosatsu/Prog` against core with the runtime archive never downloaded, and reject an unused core edge, a core with the right name and version but other bytes, and a local manifest with no core supplied. Optional projections are not tested because `select-interfaces` does not exist yet.
- **2b. Cache.** Verify cold, no-op, private-body and exposed-type edits with execution logs. For A importing X that exposes Y and privately uses P, accept exactly X and Y as A's compile providers. Exercise intra-group imports and a provider with multiple packages. Confirm that group builds run only compile actions, with no graph validation.

  **Implemented.** The harness's cache cases build the [cache fixture](../../rules_bosatsu/tests/packages/cache) under a jar-only MODULE with a dedicated disk cache and read Bazel's execution log after each build. A cold build runs the four group compiles and a no-op runs none. A body edit to `Cache/Base`, or to `Cache/MidUtil`, which `Cache/Mid` imports inside the two-package `:mid` group, reruns only that group's compile: its `.bosatsig` keeps its bytes while its `.bosatsu_package` changes. An edit to the exposed `Box` type and an unused new export each rerun every group that reads `:base`'s signature, including `:top`, which reaches `Cache/Base` only through `Cache/Mid`'s `exposes`. Whole signatures are compile inputs, so the unused export recompiles readers until the optional `select-interfaces` narrowing exists. Reverting each edit, and building in a fresh output base, are served entirely from the disk cache with the cold build's bytes. Every logged spawn is a `Bosatsu`. The X/Y/P provider rules are the 0e matrix from 2a. Making compiles read their dependencies' implementations fails the body-edit case.
- **2c. Gazelle.** Land Gazelle's Go header reader, local grouping and exposure resolution as its own PR. Check the reader against `tool headers` as in [Keeping the Go header reader in sync](#keeping-the-go-header-reader-in-sync). For A importing X that exposes Y and privately uses P, generate only X in A’s deps. Give X both deps and export only Y. Build what Gazelle writes for the packages fixtures, then regenerate twice and compare BUILD files.

  **Implemented.** The [rules_bosatsu_gazelle](../../rules_bosatsu_gazelle/README.md) module holds the [Go header reader](../../rules_bosatsu_gazelle/headers), a [`headers` command](../../rules_bosatsu_gazelle/cmd/headers) that writes `tool headers` JSON, and the [Gazelle extension](../../rules_bosatsu_gazelle/bosatsu). It pins `apple_support` 2.13.0, because the 2.11.0 that rules_go brings defines a C toolchain feature that rules_cc 0.2.30 also defines. The extension names each directory's group after the directory (`root` at the repository root) and makes new groups public. It keeps hand-chosen groups, deletes groups left empty, and keeps the srcs it cannot read (labels, target names and sources generated in the same BUILD file) along with that group's deps and exports. It leaves a directory with an unparsable source unchanged and, since that source's package is missing from the index, keeps every group's deps until it parses. A test or binary cannot take a name a group already has, including one generated in the same run. Deps come from Gazelle's index, which covers every directory by default; when Gazelle indexes only some directories, the extension keeps both existing lists and writes neither for new groups. It reports a missing or ambiguous provider with the import route that needs it, and a cycle between groups with the route behind each edge. The [harness](../../scripts/test_bazel_rules.py)'s Gazelle cases run the Go unit tests and check the reader against the candidate jar's `tool headers` over 148 sources and 22 rejects, including CRLF, byte-order-mark and malformed-UTF-8 cases it writes itself. Gazelle writes the expected BUILD file and diagnostics for each directory of the [Gazelle fixture](../../rules_bosatsu/tests/gazelle). It writes back the hand-written deps and exports of the packages fixtures from an empty start, repairs the groups written to fail, and every group builds, including one with a generated source. With an imported source broken, a run changes no BUILD file. A lazily indexed run keeps deps, and a second run changes nothing. The toolchain's core resolves through a `resolve_regexp` directive until 6b indexes it.

**Compiler evidence.** In a temporary directory with an empty `PATH`, a locally built deploy jar run by an explicit JVM produced both artifacts with today's `tool check`. A second package compiled using the first package's signature as its only dependency input. This exercises the JVM file path. The Bazel acceptance check above is still to be implemented. [Compiler output handling](../../core/src/main/scala/dev/bosatsu/tool/Output.scala#L88)

### 3. Add the C runtime and target C toolchain

Register the runtime, compile source-built static GC and libuv, and link with the target C toolchain/sysroot. Exercise local and catalog manifest inputs with downloads disabled after prefetch. Substitute each of the three components with a different independently pinned file. The expected manifest digest for that component must win. Also test a malformed or mismatched jar-advertised archive hash and a core source file with a changed digest. Verify the wrong core or runtime is rejected before link and that a Predef-only package build still works when those unused files are unavailable. Exercise GC allocation and libuv in a native fixture with an empty home. Change only a native define and verify group compiles stay cached. Then rebuild the jar with a new embedded archive digest and its matching manifest and verify a compiler action miss. Qualify Linux first and macOS separately. Cross-builds must not execute target programs during compilation.

**Implemented.** One repository holds the verified archive and the BDWGC and libuv sources its `deps.json` selects, each pinned through the catalog's BLAKE3-to-SHA-256 table and built by a `cc_library` BUILD file from [`private/c_runtime`](../../rules_bosatsu/private/c_runtime). The repository rule checks the archive against the manifest's SHA-256 and runs the jar's `tool verify-toolchain --runtime-archive` before extracting it, so no C action can read an archive the manifest and jar did not both accept; stage 2a already verifies core the same way. The rules use whatever C toolchain the build registers. The harness registers hermetic_cc_toolchain 4.3.0 with `BAZEL_DO_NOT_DETECT_CPP_TOOLCHAIN=1` and runs in CI on Linux x86_64 (`bazelRules`) and macOS arm64 (`bazelRulesMacOS`). zig's macOS headers lack `<mach-o/getsect.h>` and the Mach exception headers, so BDWGC gets a declaration-only `getsect.h` and builds without incremental collection, which the runtime never enables. A malformed jar-advertised hash needs a jar built for it, so `ToolchainManifestTest` covers that case instead. Checks that need C emission, such as a modified core source replacement or a conflicting core reached through an import, are in stages 5 and 6b. [Native fixture](../../rules_bosatsu/tests/native) · [Bazel harness](../../scripts/test_bazel_rules.py)

### 4. Run tests with bosatsu_test

Add the explicit test rule taking one group label. Generate the harness from that compiled bundle, compile/link with the stage 3 runtime and C toolchain and let Bazel run it. Run targeted and wildcard tests for private helpers, plain `Test` and `ProgTest`, invalid ordering and an entirely testless selected group whose dependency has tests. Run a private `ProgTest` calling `Bosatsu/Prog` externals from the matched core and runtime. Check assertion failures and runfiles. C emission for a test root checks the graph it composes. Reject a package supplied by two groups, both as one source file in two groups and as two files declaring the same package, and name the package and both labels. On N- and 2N-group chains, the emission action's inputs grow linearly and no group build runs a validation action. A private assertion edit keeps downstream group type checks cached. A data-only edit reruns the test without compiling Bosatsu. Gazelle's explicit test-target generation and preservation checks belong with the rest of Gazelle in 2c.

**Implemented.** [`bosatsu_test`](../../rules_bosatsu/private/test.bzl) takes one `packages` group and `data`. Its [native actions](../../rules_bosatsu/private/native.bzl) write the runtime manifest and an implementation label map from the group's `transitive_implementations` depset with lazily expanded `Args`, run `emit-c --test-packages` as a worker-capable action, then compile the C with `cc_common.compile` and link it with `cc_common.link` against the runtime's `CcInfo`. The test returns the executable with its `data` runfiles and a `bosatsu_c` output group. Every graph gets a version-2 manifest with no scope maps and the release manifest (stage 4 wrote version 1 for a graph using only Predef; stage 5 changed that). A graph that reaches the toolchain core also names the core library; `emit-c` then checks the core against its pin, binds unscoped bundles' core imports to it, and binds core externals to the runtime. That compiler change is part of this stage: before it, `emit-c` required a scope map and could not link groups compiled against `@bosatsu_toolchains//:core`. `rules_bosatsu` imports `@bosatsu_toolchains` itself so the test can default to its runtime, and a jar-only toolchain fails analysis of a test with the missing-manifest message. Because the emission flags are new, `bosatsu_test` needs a compiler newer than 0.0.71. The harness pairs the candidate jar and its runtime with the catalog's core_alpha 9.0.2 to check the boundary of core verification. The Predef-only test passes. The Prog test must fail during inspection because that core declares `Int` shift counts where the compiler requires `Int64`. For the matching toolchain, the candidate jar publishes core_alpha from `test_workspace`, `c_runtime` is archived and `scripts/write_toolchain_manifest.py` pins the three, as the release workflow does. Breaking core or runtime changes, such as core_alpha 10's file API, then need only the fixtures that use them to follow. These cases run targeted and wildcard tests over a private plain `Test`, over one group whose packages hold a private `ProgTest` using `Bosatsu/Prog` externals, a plain `TestSuite` and no test, which the runner skips, and over a `ProgTest` reading its `data` file through `Bosatsu/IO/File`. Bazel stages test inputs as symlinks, which `open_file` rejects, so the test reads with `with_file_follow`, core_alpha 10's open for trusted paths that follows a final symlink. They check a failing assertion's log, the runfiles manifest, the testless, invalid-order and both duplicate-package diagnostics, worker and sandboxed C bytes, the execution logs of an assertion edit and a data edit, and on 5- and 10-group chains that emission reads one implementation per group while group builds run only compiles.

**Paths and cache keys.** Actions receive relative exec paths. Repository rules use absolute paths only to verify local files. Bundles record source SHA-256 digests and omit file names. The harness checks that relocating a workspace preserves every Bosatsu and C action's disk cache entry.

The compiler actions and [JSON writer](../../rules_bosatsu/private/actions.bzl) opt into [Bazel path mapping](https://github.com/bazelbuild/bazel/discussions/22658). With `--experimental_output_paths=strip`, Bazel maps configuration prefixes in both the worker request and the JSON inputs. Keep each `File` until `Args` expansion. Encoding `file.path` during analysis would leave an unmapped name in a label map, runtime manifest or library dependency context. The harness changes `--platform_suffix` and checks for hits on compilation, inspection, C emission and JSON rendering.

For [cross-platform caching](../../rules_bosatsu/README.md#sharing-compiler-outputs-between-linux-and-macos), a common execution platform keeps the pinned JDK in the key. Consumers running locally can opt into the [JDK 17 example](../../rules_bosatsu/bosatsu-jdk17.textproto) for package compilation. This assumes the JDKs produce identical bytes. CI compares independent cold builds on Linux and macOS with the same catalog jar and checks that changing the jar still invalidates the package actions.

### 5. Build programs with bosatsu_binary

Add the binary rule with one root group and one main package. Build and run `//app:demo` with the toolchain core, then with its manifest-verified `Bosatsu/Prog` source replacement and an empty library graph. Both executables must exit 7. Reject a duplicate provider or modified replacement before linking. Build a program and test sharing a group in the same target configuration and confirm one `Bosatsu` action for that group with `aquery`. Inspect C emission and target compile/link actions, and verify that binary emission rejects a package supplied by two groups as test emission does. Compare output hashes across clean roots and check remote cache reuse, including equivalent locally staged and catalog artifacts. Add Gazelle's explicit main declarations.

**Implemented.** [`bosatsu_binary`](../../rules_bosatsu/private/binary.bzl) takes one `packages` group, a `main_package` and `data`. It shares the [native actions](../../rules_bosatsu/private/native.bzl) with `bosatsu_test` and selects its root with `emit-c --main-packages FILE --main-package NAME`. Every emission now writes a version-2 runtime manifest that names the release manifest, so `emit-c` can check source replacements even when no group reaches core. A loose member whose package the release manifest lists in `core_sources` replaces that core package. Without `core_library`, `emit-c` requires the source SHA-256 its bundle recorded at compile time to equal the listed digest. It rejects a missing or different digest, naming the bundle's label, and binds the member's externals to the runtime's standard symbols and headers, as it does core's. The runtime's C was built with the release's own packages, so emission also requires every package a bound replacement reaches through its imports to be Predef or another verified replacement; `core_sources` lists only `Bosatsu/Prog` today, which imports nothing else. A loose package the manifest does not list gets no runtime binding, so reaching one of its externals fails emission. With `core_library` selected, a loose core package is a second provider and still fails. That compiler change is part of this stage: before it, a replacement needed an explicit `matched_sources` entry and explicit native providers, which the rules cannot write because analysis never learns a group's package names. The [programs fixture](../../rules_bosatsu/tests/programs) builds this section's demo as `//programs:demo` with core and as `//programs:source_demo` with the release's `Prog.bosatsu` compiled as a group. The harness copies that file from `test_workspace`, and the source program's emission reads no library. Both exit 7 under `bazel run`. `//programs:echo_demo` prints the arguments its `Main` receives after the program's path: the target's `args`, split like a shell command line, then those after `--`, with empty arguments and spaces intact. `bazel test //programs/...` builds the program and `main_test`, which share `:main`; its execution log shows one `Bosatsu` for the group, and `aquery` over both targets shows one action. A modified `Prog.bosatsu`, a loose `Bosatsu/Prog` beside a group that reaches core, and `Demo/Types` supplied by two groups each fail C emission before the program compiles, naming the labels. The relocation cases also build both programs: at another path every action is a disk cache hit, and the C and executables are byte-identical. The mixed toolchain case checks that `//programs:demo` rejects core_alpha 9.0.2 during inspection, just as the Prog test does. Comparing a catalog-built program with a locally staged one waits for a catalog release whose jar has these emission flags; stage 3 already shows that staged and catalog runtime archives share cache entries. Gazelle's main declarations moved to 2c with test generation.

### 6. Consume external code with bosatsu_import

- **6a. Verified imports.** Implement the `bosatsu_import` rule, the `bosatsu_imports` extension and, on 0s, the exact edge check. Compile groups against each import's projected interface, as against core's, and pass each emission the import closure in its dependency context. Serve fixture Parser and Common releases from a local mirror, declare their tags in MODULE, and `bazel run` a program whose `Demo/Main` imports `Parser/Text`. Check the generated BUILD files and that `MODULE.bazel.lock` records no extension entry. Reject, each with the import's label:
  - a bad SHA-256 at download;
  - a wrong declared name or version;
  - a descriptor edge with no declared entry, and a declared entry that no edge uses;
  - a public edge declared in `deps`;
  - a child whose bytes do not match its parent's recorded pin, including a BLAKE3-only edge;
  - different bytes at one name and version.

  Build the vendored form from a checked-in file. Resolve a private diamond with two versions of one library. Run `bazel fetch`, then rebuild with the network disabled.
- **6b. Mixed consumer and Gazelle.** Make `Demo/Main` import `Parser/Text` as well as the toolchain’s `Bosatsu/Prog`. Exercise source-to-import and import-to-import exposures and the import index Gazelle reads. Verify that Parser’s reference to the matched core coalesces with the explicit core edge, then replace that reference with another core release on a private path and require a diagnostic before native linking. Run the two-private-version fixture and its visible-conflict variant from [Private releases and package visibility](#private-releases-and-package-visibility). Run tests and the program, regenerate BUILD files twice, and check cache behavior on implementation-only and public-API edits.
- **6c. Dependency lock.** Ship `tool lock` and the `lock` and `dep` tags of [Locking a dependency closure](#locking-a-dependency-closure). Want Parser alone and require the lock to hold its eight dependencies with their edges and both major versions of `shared`. Want `lock_user` 1.0.0, which recorded `lock_dep` 1.0.0, with `lock_dep` 1.1.0, whose history names 1.0.0, and require the lock to select 1.1.0 for it and the build to evaluate `lock_user` against 1.1.0. Check that only wanted libraries have a hub target, that a second pin writes the same bytes, and that a missing lock and a changed tag fail the wanted targets, and a changed core fails `@bosatsu_deps//:core`, each with the pin command.

**0s and 6a implemented.** Full `inspect-library` takes `--exact-dependencies`, with a `--public-dependency NAME@VERSION` for each public or legacy unused-transitive-public edge and a `--private-dependency NAME@VERSION` for each private one. It reads the dependency context, which says which release answers each edge (see [Stand-in releases](#stand-in-releases)). Then, before it reads any dependency file, it compares them with the root's descriptor and reports every missing, unused or misclassified edge, in identity order. [`bosatsu_import`](../../rules_bosatsu/private/library.bzl) runs that inspection over its library and every file its `exports` and `deps` reach, which arrive as `BosatsuLibraryInfo` depsets, and projects the exported interface and exposures. Inspection is also a validation action, so a library reached only through private edges is still verified. The [`bosatsu_imports`](../../rules_bosatsu/extensions.bzl) extension writes one per `library` tag, in a repository that downloads the file against its pin. It declares itself reproducible and reports every repository as a direct dependency of the root module. The toolchain core goes through the same action without the exact-edge flags, which the catalog's compilers predate; its context is empty, so an edge would still fail.

Groups compile against an import's projected interface with no scope map, as against core's, so no compile reads a library or a dependency context. `bosatsu_packages` carries the import closure, a dependency-context entry for each file, and the identities its groups import from directly or inherit through public library edges. Emission writes the entries as its dependency context and the identities as the version-2 runtime manifest's new `library_roots`. `emit-c` authenticates core and those roots as one graph, binds each group import to the one root or core that exports the package, and rejects a package two of them export or a loose bundle duplicates. Each root's private dependencies keep their scopes. When an import reaches the toolchain core, emission selects `core_library` even if no group depends on core directly, so core's externals still bind to the runtime.

The [imports fixture](../../rules_bosatsu/tests/imports) uses the Parser graph from `test_workspace/inspect_library`, whose root package is `Parser` rather than this section's illustrative `Parser/Text`. The harness serves the graph from a `file://` mirror and declares it with nine tags, `shared_v1` and `shared_v2` among them. `Demo/Score` sums `parse_score` and exits 83 under `bazel run`: Parser's private `Left` and `Right` link `Shared/Api` 1.0.0 and 2.0.0, whose `pick`s take different types, into one program. Emission reads all nine files and core; the group compiles against Parser and core with Parser's public signature closure available for resolution. `Demo/Child` imports `Public/Child`, which exposes `Common/Util`. It inherits Common through Public/Child’s exports and exits 40 with the downloaded Public/Child and with a vendored one, whose interface bytes are the same. The harness compares Parser's generated BUILD file with the expected text, and checks that `MODULE.bazel.lock` records no `bosatsu_imports` entry. It rejects, each naming the import:

- a pin the download misses;
- a wrong `library_name` or `version`;
- a missing private edge, an unused entry and a public edge in `deps`, in a worker and sandboxed;
- a Common whose bytes miss Public/Child's BLAKE3-only pin.

It also rejects duplicate tag names, an edge naming no tag, and a malformed pin. Two files claiming Common 1.0.0, each valid alone, meet first where a program's groups import both. That program's emission fails, naming both files, whose paths name their repositories. After `bazel fetch` the program builds and runs with the mirror deleted and downloads disabled.

**6c implemented.** The [locked fixture](../../rules_bosatsu/tests/locked) wants Parser, `lock_user` 1.0.0 and `lock_dep` 1.1.0 from the same mirror with three `dep` tags. With no lock its targets fail and name the pin command. `bazel run @bosatsu_deps//:pin` writes eleven releases, with Parser's edges and both major versions of `shared`, and `lock_dep` 1.1.0 standing in for the 1.0.0 that `lock_user` recorded. The build downloads them against the lock's SHA-256s and evaluates `lock_user` against 1.1.0; only the three wanted libraries have a hub target. A second pin writes the same bytes and `--check` accepts them.

The harness then publishes `lock_app` with the candidate jar against the checkout's core library. Its lock entry's one edge is the lock's core, it evaluates against the toolchain's core through `@bosatsu_deps//:core`, and its tag pins it by BLAKE3. The harness also checks that:

- a changed `dep` tag, and a toolchain that lost its core library, make the lock stale until the next pin;
- another core library in the lock fails `@bosatsu_deps//:core` and the release that reaches it;
- a file that is not a lock is left alone until it is deleted;
- a file that misses its tag's hash is not locked;
- a second `lock` tag, a `library` tag that takes the hub's name, and malformed `dep` tags are rejected.

The cases that need no build are in the [locker tests](../../core/src/test/scala/dev/bosatsu/library/LibraryLockerTest.scala): a substitution with no history path, a forged or unpinned link, a wanted version older than one needed, and a release that changed under a lock.

**Consumer code complete** when the stage 6 mixed fixture and the stages 1–5 all-source fixtures pass with the pinned toolchains, workers, cache checks and Gazelle. The user-facing rules now cover compiling, testing, running and consuming published code. Publishing a local `bosatsu_library` can be a separate project.

## Generating and transforming JSON with bosatsu_json

`bazel build //config:defaults` evaluates a named Bosatsu value and produces `bazel-bin/config/defaults.json`. The output follows the target's Bazel package path and appends `.json` to its name. The rule returns the file in `DefaultInfo.files`, so consumers depend on `//config:defaults`. Reuse the type-directed encoding and rendering of `json write`, including `Bosatsu/Json::Json`. [JSON command guide](../src/main/paradox/generating_json.md) · [ValueToJson](../../core/src/main/scala/dev/bosatsu/ValueToJson.scala)

```starlark
load("@rules_bosatsu//:defs.bzl", "bosatsu_json", "bosatsu_packages")

bosatsu_packages(
    name = "config",
    srcs = ["Config.bosatsu"],
    deps = ["@config_schema//:lib"],
)

bosatsu_json(
    name = "defaults",
    deps = [":config"],
    main = "Demo/Config::defaults",
)

bosatsu_json(
    name = "merged_config",
    deps = [":config"],
    main = "Demo/Config::merge",
    json_args = [":defaults", "overrides.json"],
)
```

### BUILD contract

- Require `deps` and `main`. `deps` accepts exactly one label providing `BosatsuPackagesInfo` or `BosatsuLibraryInfo`. Aspects that propagate along `deps` can follow this edge. A source group supplies its own `deps` as usual, including any `bosatsu_import` and toolchain core dependencies. To evaluate an imported value directly, set `deps = ["@config_schema//:lib"]` and select one of that library's exported bindings.
- Parse `main` as an explicit `Package::binding` using the CLI's identifier grammar. A group root can select an exported binding, the selected test or the final top-level value from its own bundle. Use `tool show --include FILE --summary --json` to discover these stable names. A library root can select a value exported by a package it owns. Check ownership and visibility in the file command. Transitive implementations are available to the selected code through their existing scopes.
- With neither input attribute set, render the selected value as in `json write`. A nonempty `json_args` list selects apply mode. Read one complete JSON value from each file in label order and pass the resulting array to the same arity and type checks as `json apply`. A JSON array in one file remains one positional argument. In the example, the call is `merge(defaults, overrides)`.
- `traverse_input` takes a single JSON file containing an array of argument arrays or an object whose values are argument arrays. Apply the binding to each argument array and preserve the outer array order or object keys, as in `json traverse`. `json_args` and `traverse_input` are mutually exclusive. Each input label must produce exactly one file and may point to a checked-in file or a generated output. Include the input label or path and the argument index, batch index or key where applicable in diagnostics.

### Evaluator and action inputs

Add a file-only `tool render-json` operation with `--manifest FILE --main PACKAGE::BINDING --out FILE`. Select exactly one root with `--root-bundle FILE` or `--root-library NAME@VERSION`. It carries the reachable bundles, their label attribution, the declared library dependency context and roots, and any needed scope maps or matched core selection. Allow zero loose bundles for a library root and an empty library graph for a source-only root. Reuse the mixed loader's bundle, import and interface checks by extracting the backend-independent part of `LocalRuntime.load`. Supply effective Predef once. Verify core against the compiler's release manifest when the closure includes it. A Predef-only source graph works with a local jar and execution JRE alone. [Mixed loader](../../core/src/main/scala/dev/bosatsu/tool/LocalRuntime.scala) · [Scope bindings](#caller-relative-scope-maps-0m)

Adapt `LibraryEvaluation` to evaluate in the checked member or library scope selected by the root. Use the same owner bindings for global lookups and for resolving codec types, including nested imported types. Require an unambiguous owner when resolving a type. A private diamond can contain two implementations of the same package name, so both evaluation and codec lookup must retain the resolved library identities. Share the JSON parsing, conversion and output code with the existing commands. [LibraryEvaluation](../../core/src/main/scala/dev/bosatsu/library/LibraryEvaluation.scala) · [Source JSON command](../../core/src/main/scala/dev/bosatsu/tool_command/JsonCommand.scala) · [Library JSON command](../../core/src/main/scala/dev/bosatsu/library/Command.scala)

Evaluate values and functions with serializable results. Use the pure JVM built-in registry for compiler Predef and the selected, verified toolchain core. Check external bindings when reached and fail with the package, symbol and owner label for an unsupported external. The action runs on the execution JRE with declared files, including when a consumer cross-builds. Use the staged-output runner to publish the same UTF-8 bytes as the CLI's JSON file output after successful evaluation and encoding.

### Persistent worker reuse

Register `render-json` in `BazelWorker.Operation` and launch `Bosatsu` through `bosatsu_tool_args` and `run_bosatsu_tool`. The helper advertises the JSON worker protocol and supports the ordinary one-shot strategy. Put the operation, manifest, selected binding, JSON input paths in argument order and output path in the per-action params file. Use one action mnemonic and the same JVM startup arguments and environment for render actions using the same execution toolchain. With the worker strategy, Bazel can send successive targets to a warm singleplex JVM and reuse its JIT, loaded compiler classes and immutable Predef. Keep decoded implementations, evaluator caches, diagnostics and staged outputs request-local. [Compiler action helper](../../rules_bosatsu/private/actions.bzl) · [Worker registry](../../cli/src/main/scala/dev/bosatsu/BazelWorker.scala) · [Request lifecycle](#persistent-jvm-worker)

### Implementation and acceptance

1. **7a, compiler path.** Factor the checked implementation loader and scoped evaluator adapter out of the native and library paths. Register `render-json` for direct, `@params` and persistent worker invocations. From compiled files alone, compare with `json write` for a private local value, an exported library value, a mixed graph and a large JSON value. Exercise a private-version diamond and reject stale or conflicting implementations, a binding outside the selected root, an unsupported type and a reachable unsupported external. Check that failure publishes no partial JSON and that a subsequent request in the same worker succeeds.
2. **7a, Bazel rule.** Export `bosatsu_json` from `defs.bzl`. Build the manifest and input depsets from the root provider's implementation closure, library context and core selection. Declare the output with `ctx.actions.declare_file(ctx.label.name + ".json")` and pass its path to `tool render-json --out` in the `Bosatsu` action. Check the derived output path and its availability through the rule label. Add all-source, direct-import and mixed targets to the Bazel harness. Qualify the candidate compiler jar and pin a release supporting `render-json` when shipping the rule. Inspect `aquery` for implementation inputs and check that rendering builds with only the compiler toolchain registered. Build in a clean output base with an empty home and downloads disabled after prefetch. Verify that a body edit can rerun JSON rendering while a dependent package compile still hits on the unchanged signature. Keep the targets hand-authored and verify that a Gazelle update preserves them. [Rules harness](../../scripts/test_bazel_rules.py)
3. **7a, worker reuse.** In the Bazel harness, build at least two distinct JSON targets with the same toolchain on cold action caches using `--strategy=Bosatsu=worker`. Limit this mnemonic to one worker instance for the test. Check the execution log for both package compiles and render actions, and the worker log for a single JVM launch serving them. Build the same targets with `--strategy=Bosatsu=sandboxed` in a separate clean output base and compare output bytes. In the candidate-jar worker harness, send a valid render, a failing render, then a valid render with edited input through the same worker. Compare with fresh-process results and check request-local diagnostics and output publication. [Bazel harness](../../scripts/test_bazel_rules.py) · [Candidate-jar worker harness](../../scripts/test_bazel_worker.py)
4. **7b, transforms.** Add repeated `--json-arg FILE` and single `--traverse-input FILE` to the operation and wire the matching attributes through Bazel. Compare the output with `json apply` on the equivalent argument array and `json traverse` on both supported batch shapes. Cover a unary array argument, reordered heterogeneous positional arguments, an empty batch, malformed JSON, wrong arity and wrong types. Chain two targets as in the example. Change only an input JSON file and check that evaluation reruns while Bosatsu compiles are reused. Run apply and traverse in the warm worker as well as in the one-shot action, compare output bytes, and check for a cache hit from a relocated clean output base.

**Implemented.** The rule and native emitter share the checked implementation graph writer. The JVM command evaluates in that graph, keeps type owners distinct through JSON conversion and publishes through the file runner. A compiler jar with `render-json` support qualifies both stages. [Bazel rule](../../rules_bosatsu/private/json.bzl) · [File command](../../core/src/main/scala/dev/bosatsu/tool_command/RenderJsonCommand.scala) · [Worker fixtures](../../scripts/test_bazel_worker.py)

## Optional producer phase for bosatsu_library and publishing

This phase can be deferred in its entirety. A default build of `//orders:orders` requests its interface and full library. Consumer compilation selects only interface provider fields. The same `public_deps` and `private_deps` edges drive validation, release assembly and publication. A pinned `bosatsu_import` counts as versioned when its verified artifact has a real version.

| Library declaration | Behavior |
| --- | --- |
| No `version` | Use the reserved local version `0.0.0-bosatsu.local`, with empty history. The target can build, link, and depend on local or versioned libraries. It cannot publish. Reject release URIs or a predecessor supplied without a version. |
| Explicit `version` | Require a real version on **every library in the current transitive dependency graph**, including all private branches and recorded transitive public dependencies. Fail the versioned build at the first local marker, showing the dependency path. Versioned builds without distribution URIs are allowed for local use. |
| Explicit `version` and nonempty `uris` | Build the publishable bytes. Require a pinned `previous` release of this library, or `initial = True` for the first release. Each dependency descriptor must also have verified full-file hashes and immutable retrieval URIs throughout the closure. `bazel run` on this target publishes the built bytes. |

`uris` lists canonical download locations for the full artifact. A versioned build can use `previous` to validate a successor before choosing distribution URIs. `initial` and `previous` are mutually exclusive. The old dependency graph is a separate input for comparing APIs, and its libraries do not become current dependencies. Gazelle preserves hand-authored version, predecessor and URI fields. Propagate declared version/URI eligibility and a path to a failing descendant in providers so analysis can reject invalid configurations early. Verify imported declarations against the bytes in their import actions. Neither check requires adding dependency descriptors to the group compile command.

Write the local marker explicitly in the library version field. An edge to a local library records that version plus the digest of its full bytes. For a given name the entire current graph may contain one distinct local artifact, including a diamond that reaches it twice. Reject competing local contents or a local and released instance of the same name. For entirely versioned graphs use the existing Bosatsu public/private version rules. `DecodedLibrary.versionOf` requires a version, C namespaces use `(Name, Version)`, and `versionOrZero` already maps missing data to ordinary `0.0.0` in some paths. A reserved prerelease keeps that normal release number available. Reject the reserved spelling and its build-metadata variants as explicit versions or predecessors. Check historical release usage before finalizing the spelling. [Decoder](../../core/src/main/scala/dev/bosatsu/library/DecodedLibrary.scala) · [Version fallbacks](../../core/src/main/scala/dev/bosatsu/library/Library.scala) · [Version type](../../core/src/main/scala/dev/bosatsu/library/Version.scala)

### Releasing Orders with Common

Use the same `bosatsu_imports` extension and tags as in the third-party example. Add the two predecessors directly in `MODULE.bazel`, each with the edges its own descriptor records. Their repository names distinguish them from the source libraries under development.

```starlark
imports.library(
    name = "common_prev",
    library_name = "common",
    version = "2.0.0",
    uris = ["https://releases.example.org/common-v2.0.0.bosatsu_lib"],
    sha256 = "<SHA-256 of Common 2.0.0>",
)
imports.library(
    name = "orders_prev",
    library_name = "orders",
    version = "1.3.0",
    uris = ["https://releases.example.org/orders-v1.3.0.bosatsu_lib"],
    sha256 = "<SHA-256 of Orders 1.3.0>",
    exports = ["common_prev"],
    deps = ["parser"],
)
use_repo(imports, "common_prev", "orders_prev")
```

To prepare a release, edit the existing library declarations. In this example Common and Orders have distinct versions and pinned predecessors. Parser is already a versioned import. The following declarations illustrate a future publishing repository with local Common and Orders groups.

```starlark
# common/BUILD.bazel
load("@rules_bosatsu//:defs.bzl", "bosatsu_library")

bosatsu_library(
    name = "common",
    packages = [":common_sources"],
    exports = ["Common/Types"],
    visibility = ["//orders:__pkg__"],
    version = "2.1.0",
    previous = "@common_prev//:lib",
    uris = ["https://releases.example.org/common-v2.1.0.bosatsu_lib"],
)
```

```starlark
# orders/BUILD.bazel
load("@rules_bosatsu//:defs.bzl", "bosatsu_library")

bosatsu_library(
    name = "orders",
    packages = [":domain"],
    exports = ["Orders/Model"],
    public_deps = ["//common:common"],
    private_deps = ["@parser//:lib"],
    version = "1.4.0",
    previous = "@orders_prev//:lib",
    uris = ["https://releases.example.org/orders-v1.4.0.bosatsu_lib"],
)
```

`bazel build //orders:orders` first finalizes Common 2.1.0, including its own history and dependency descriptors. It hashes the final bytes and emits an external descriptor with the library name, version, SHA-256, BLAKE3 and URIs. Orders reads that descriptor, verifies it against Common's bytes, embeds it in the public dependency list, and does the same for Parser in the private dependency list. If `Orders → Common → Codec` reaches an unversioned Codec, the versioned build fails even when Codec is private. If Common 2.1.0 is already published, Orders can depend directly on its pinned import. Assembly happens offline after repository fetching. [Bazel action inputs](https://bazel.build/remote/caching)

### Contents of the released protobuf

| Reference in Orders 1.4.0 | Data embedded |
| --- | --- |
| Own release | Name, version and canonical distribution URIs. Compute the hash of the final bytes afterward and put it in the external release descriptor and consuming libraries. |
| Orders history | Authenticated links to selected earlier Orders releases. The immediate predecessor is always a link. Each link records version, full-file SHA-256 and BLAKE3, and retrieval URIs for newly written releases. Traversing those links reaches earlier releases. |
| Public, private and recorded unused transitive public dependencies | Each dependency entry contains library name, selected version, SHA-256, BLAKE3 and URIs of the **full released dependency**. Preserve visibility and the existing resolution semantics for multiple private versions. Each verified child in turn describes its own dependencies. |

### History construction and lookup

The current writer already computes `thisHistory = prevHistory.nextHistory(prevDesc, nextVersion)`. It reads `prevHistory` from the verified predecessor, or starts from empty history for the first release. It constructs `prevDesc` afresh with the predecessor's version and the BLAKE3 and SHA-256 of its bytes, and attaches the URIs the config declares for that release so a consumer can fetch the next hop. `tool assemble` has no config and takes them from `--previous_uri`. Preserve that recurrence. Links carried forward from older releases keep the hashes they were written with. The named major, minor, patch and prerelease fields are links into prior artifacts. `others` is documented as additional navigation links. [Assembly](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala#L672) · [Transition](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala#L1276) · [History wire format](../../proto/src/main/protobuf/bosatsu/TypedAst.proto#L422)

**Verified behavior.** Every branch places the immediate predecessor in a named slot, so induction gives a path to every published ancestor on the same lineage. Some transitions carry older SemVer-level links across later releases. For instance, on the sequence `1.0.0, 1.0.1, 1.0.2, 1.1.0, 1.1.1, 1.1.2`, version `1.1.2` can jump directly to `1.0.2`. `others` adds a link only in a run of prereleases, to the prerelease before the previous one. Releases written before that rule also repeat the minor and major links in `others`, and a later release does not carry those repeats forward. In a probe of the existing JVM method on 65 consecutive patches from `1.0.0` to `1.0.64`, all earlier releases were reachable and the oldest took 64 links from the newest. For 65 consecutive major releases the maximum was also 64, and for 65 consecutive prereleases it was 32. SemVer links can skip entire runs, but the current worst case is linear. No historical-version lookup routine was found in the current compiler. The CAS fetch traversal follows library dependencies. [CAS traversal](../../core/src/main/scala/dev/bosatsu/library/Command.scala#L3358)

Add a lookup helper that uses Bosatsu's version ordering. At each step choose the oldest linked version at or above the requested version and strictly below the current one. Verify the fetched bytes against the link and check library name and version. Report an unpublished version if a valid chain passes the requested version or ends. Report a missing artifact or hash mismatch separately. A pinned resolver can supply locations for older links with missing URIs. Reuse verified cached bytes.

**Proposed bound for new histories.** Keep the immediate predecessor and named SemVer links. Use `others` for an ordered set of release-depth checkpoints. At depth `d` relative to the start of the new layout, repeatedly clear the lowest set bit and keep the descriptor at each resulting depth. For depth 13 the checkpoints are 12, 8 and 0. These descriptors can all be selected from the prior release's checkpoints plus the verified predecessor. Pass the already-known release depth to the transition. Mark the new layout and its base depth explicitly so legacy `others` entries keep their original meaning. On migration, seed the checkpoints at the verified legacy tip and retain ordinary traversal before that tip.

This uses O(log N) checkpoint descriptors and O(log N) historical artifact hops for releases within the new layout. If the current and target depths first differ at bit `k`, a checkpoint can take the reader to the start of the current half, and the immediate predecessor crosses into the target half. At most two hops resolve that bit. A separate in-memory model checked all 131,328 earlier-version pairs over depths 0 through 512, verified that each next checkpoint was available from the predecessor, and observed at most 17 hops. These are proposed lookup guarantees. The existing writer has the linear cases above.

Versioned assembly still checks predecessor identity, legal version adjacency, exported API compatibility and changes to public dependencies. Preserve full hashes and URIs for every newly recorded dependency or history edge, coalesce matching links during lookup, and reject conflicting digests for the same version and algorithm. A complete list of historical releases in every artifact is unnecessary.

### Verification and publication

- **Verify bytes starting from a trusted pin.** The importing project's MODULE tag pins the root artifact. Verify its downloaded bytes and expected name/version. For each dependency or historical edge followed, obtain the named artifact from a recorded URI, verify its hashes, and check its name and version. A mirror is usable if it returns the same bytes. This authenticates the serialized packages contained in each full library. The root's own digest lives outside the bytes it covers. Bosatsu's descriptor hash reader accepts `blake3:<hex>` and `sha256:<hex>`. A descriptor may pin an artifact by either, and every pin it gives is checked, so existing BLAKE3-only releases stay valid and a new descriptor that gives both is verified against both. The config checks for the previous release and for dependencies follow the same rule. A dependency edge written at assembly gives both hashes of the artifact it was built against, ahead of anything else its config declares. `fetch` downloads such a library once, checks the copy against the other declared hash and files it under that hash too. [Bosatsu hash reader](../../core/src/main/scala/dev/bosatsu/hashing/Algo.scala) · [Bazel download integrity](https://bazel.build/rules/lib/repo/http)
- **Publish in dependency order.** The runnable library or CI consumes the built artifacts and their descriptors. Upload Common, verify its bytes at the advertised URI, then expose Orders. For pre-existing dependencies, verify availability and digest before exposing the parent. Use create-only or conditional operations for immutable coordinates. A retry accepts already published identical bytes and rejects conflicting bytes. If Orders fails after Common is uploaded, reuse Common's verified release. Publish the root descriptor or release index after its closure is available. The existing GitHub release asset workflow is a natural first transport. [Release workflow](../../.github/workflows/release.yml)
- **Run the library target.** With the declarations above, `bazel run //orders:orders` can deploy the prepared closure. It receives the exact versioned build outputs as runfiles. A target lacking publish metadata reports which fields are missing before attempting network access. Consumers can declare the published coordinates in MODULE and use their pinned artifacts as predecessors for the next releases.
