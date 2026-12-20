# rules_bosatsu_gazelle

A [Gazelle](https://github.com/bazel-contrib/bazel-gazelle) extension that
writes [rules_bosatsu](../rules_bosatsu/README.md) BUILD files from Bosatsu
package headers (stage 2c of the
[design](../docs/design/hermetic-bazel-rules.md#gazelle)). It is a separate
module so that rules_bosatsu users who do not run Gazelle never take rules_go
or Gazelle as dependencies.

## Setup

```starlark
# MODULE.bazel
bazel_dep(name = "rules_bosatsu", version = "<rules release>")
bazel_dep(name = "rules_bosatsu_gazelle", version = "<rules release>")
bazel_dep(name = "gazelle", version = "0.55.0")
```

```starlark
# BUILD.bazel at the repository root
load("@gazelle//:def.bzl", "gazelle", "gazelle_binary")

# Packages of the toolchain's core library, until stage 6b indexes them.
# gazelle:resolve_regexp bosatsu ^Bosatsu/ @bosatsu_toolchains//:core

gazelle_binary(
    name = "gazelle_bin",
    languages = ["@rules_bosatsu_gazelle//bosatsu"],
)

gazelle(
    name = "gazelle",
    gazelle = ":gazelle_bin",
)
```

`bazel run //:gazelle` then updates every BUILD file in the repository.
Running Gazelle starts no JVM: the extension reads headers with its own Go
parser, so it needs neither the compiler jar nor a JRE.

## What it writes

**Groups.** Each directory's `.bosatsu` files go into one `bosatsu_packages`
target named after the directory, public so other directories can depend on
it. Hand-chosen groups keep their files: an existing `bosatsu_packages`
target keeps the listed files that still exist, and only files no target
lists go to the directory's group. A target left with no files is deleted.
Entries in `srcs` that Gazelle cannot read are kept as they are: labels,
target names, and sources that a rule in the same BUILD file generates in
its `out` or `outs`. Gazelle cannot know what such a group needs, so it
keeps the group's `deps` and `exports` too, and a group that imports one of its packages
needs a `resolve` directive for it.

**Deps and exports.** Gazelle resolves a group's own imports into `deps`
and its `exposes` declarations into `exports`. It skips local packages and
`Bosatsu/Predef`, deduplicates labels within each list and removes stale
edges. A provider may appear in either list or both. When A imports X
and X exposes Y, A needs only X in `deps`. The compiler follows X's public
signatures for inferred types. A direct import of Y requires Y in `deps`.
If A exposes Y, Gazelle adds Y to A's `exports`.

Gazelle reports missing or ambiguous providers with the source import or
exposure. Use `# gazelle:resolve bosatsu PACKAGE LABEL` or `resolve_regexp`
to select a supplier. Gazelle checks group cycles across both attributes
and reports the edge that caused each dependency. Split or regroup the
packages to break the cycle.

**Tests and programs** are declared, never inferred, with directives that
apply only to the directory whose BUILD file holds them:

```starlark
# gazelle:bosatsu_test math
# gazelle:bosatsu_binary demo Demo/Main
```

The first writes `bosatsu_test(name = "math_test", packages = ":math")`
unless some `bosatsu_test` already tests `:math`. The second writes
`bosatsu_binary(name = "demo", packages = <the group holding Demo/Main>,
main_package = "Demo/Main")` unless a `bosatsu_binary` already runs that
package from that group. Another rule at the chosen name, including a group
Gazelle names after the directory, a missing group and a main package that
no group, or more than one group, holds are reported instead. Hand-written
tests and programs are never changed.

**Errors.** A source whose header does not parse is reported with its line
and column, and Gazelle leaves that directory's targets unchanged. The
package that source declares is then missing from the index, so until it
parses every group keeps both dependency lists to preserve its edges to that
directory. A `bosatsu_packages` target whose `srcs` is not a list of strings,
such as a `glob`, also leaves its directory unchanged.

**Indexing.** A Bosatsu package name does not say which directory supplies
it, so the extension resolves imports from Gazelle's index of every
directory. That is Gazelle 1's default, even when you name directories to
update. With `-index=none`, or with `-index=lazy` when you name directories
or pass `-r=false`, Gazelle indexes too little, so the extension keeps each
group's existing deps and exports, writes neither for new groups, and says so.

## Protobuf

Gazelle indexes existing [`bosatsu_protobuf`](../rules_bosatsu/README.md#generating-bosatsu-from-proto3)
wrappers. To ask it to write one, add a directive next to a `proto_library`
in the same BUILD file.

```starlark
# gazelle:bosatsu_protobuf user_proto
```

This generates a public `user_bosatsu_proto` target with
`deps = [":user_proto"]`. Gazelle keeps a hand-written wrapper under any
name. The directive applies only to its own directory.

The index uses the proto target's literal `srcs`, `strip_import_prefix` and
`import_prefix`. Every file maps to a Bosatsu package through its logical
import path. For example, an import from `Proto/Demo/V1/UserProfile` resolves
to the wrapper for `demo/v1/user_profile.proto`. An `exposes` declaration
resolves to the same label in `exports`. This works before the first build
and reads no descriptors or generated sources. For wrappers in another
directory from their proto target, aliases, macros or computed source lists,
provide the mapping explicitly.

```starlark
# gazelle:resolve bosatsu Proto/Demo/V1/UserProfile //demo/v1:user_bosatsu_proto
```

## The header reader

[`headers`](headers) parses the header grammar of the compiler's
[`tool headers`](../core/src/main/scala/dev/bosatsu/tool_command/HeadersCommand.scala),
and [`cmd/headers`](cmd/headers) writes the same JSON. The Bazel harness runs
both over every tracked `.bosatsu` file and the fixtures in
[`headers/testdata`](headers/testdata), and fails unless they agree; see
[Keeping the Go header reader in sync](../docs/design/hermetic-bazel-rules.md#keeping-the-go-header-reader-in-sync).
A change to header syntax adds a fixture in the new form.

## Testing

```sh
bazel test @rules_bosatsu_gazelle//...
```

runs the unit tests from any workspace that depends on this module.
`scripts/test_bazel_rules.py` (see [rules_bosatsu](../rules_bosatsu/README.md#testing))
runs them too, checks the header reader against the candidate jar, runs
Gazelle on [`rules_bosatsu/tests/gazelle`](../rules_bosatsu/tests/gazelle)
and compares each directory's BUILD file with its `BUILD.out`, regenerates
the deps and exports of the packages fixtures and builds every group, and runs Gazelle
again to check that nothing changes.
