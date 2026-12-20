# Package visibility and independently cacheable graph validation

**Proposal** · [Language rules](#language-rules) · [Examples](#two-layouts-for-the-language-guide) · [Graph validation](#extend-tool-validate-graph) · [Bazel integration](#bazel-integration)

A maintainer of a balanced tree should be able to identify the packages that
can construct an invalid node. Today, if balancing, insertion and deletion
live in separate files and need the node constructors, the representation
package must export them. Hiding that package from downstream libraries
still leaves every package in this library free to import it.

With `package Collection/Tree/Representation visible to Collection/Tree/*`,
only `Collection/Tree` and its descendants can import the constructors.
This keeps one file per package, one interface per package and an acyclic
import graph. An implementation can span small, independently compiled files
while keeping the code that maintains an invariant in one subtree.

**Bosatsu should provide independently cacheable compilation and validation
operations.** Bazel, Make, Buck2 and other build tools should be free to
schedule them. The compiler owns the language rules. A build tool supplies
its dependency choices and ensures that the required checks succeed.

## Language rules

```bosatsu
package Foo/Bar/Baz visible to Foo/Bar/*, Foo/Quux
```

Allow one optional `visible to` clause immediately after the package name,
before imports. Treat the two words contextually here. Accept a nonempty
comma-separated list, including the usual parenthesized multiline form.

```bosatsu
package Collection/Tree/Representation visible to (
    Collection/Tree/*,
    Testing/TreeInvariants,
)
```

| Pattern | Packages it admits |
| --- | --- |
| `*` | Every package |
| `Foo/Bar` | Exactly `Foo/Bar` |
| `Foo/Bar/*` | `Foo/Bar` itself and every descendant at any depth, excluding names such as `Foo/Barley` |

Omission means `visible to *`. A list denotes the union. Use the existing
package-name grammar and compare whole path components. Reject an empty list,
a second clause, interior wildcards, duplicate patterns and patterns covered
by another entry, in either order. For example, `Foo/Bar, Foo/*` is an error.
Point to both entries. Check redundancy before normalizing for the cache.

Patterns do not need to name existing packages. They grant no imports, bring
no names into scope and introduce no dependency edges. Two packages may
name one another in their clauses. Only an actual dependency cycle is illegal.
No enclosing package acquires implicit access.

### Three checks

Let `V(P)` denote the set of package names admitted by P. Resolve each
reference to its owner in the referring package's scope first.

| Relationship | Required condition |
| --- | --- |
| P imports Q | `P ∈ V(Q)` |
| P exposes Q | `V(P) ⊆ V(Q)` |
| A library exports P | `V(P) = *` |

Apply the first two rules independently, even within a single compilation
group. A private implementation dependency only needs to admit its direct
importer. An exposure must admit every potential client of the exposing
package. The condition holds transitively by set inclusion. An empty
`exposes` set places no additional restriction on the caller set.

Check inclusion symbolically over all legal names. Every pattern on the left
must be covered by some pattern on the right. An exact name is covered by a
matching pattern. A subtree requires `*` or a subtree rooted at the same
path or an ancestor. A finite collection of narrower subtrees and exact names
cannot cover all possible children. Only `*` covers `*`. This takes a pairwise
comparison of two short lists and stays valid as new packages are added.

Use the [existing definition of exposure](2254-design-required-exposes-declarations-for-exported-dependency-visibility.md#meaning-of-exposed).
An inferred exported result can expose a package without any direct import.
Transparent aliases and exported constructor fields count. Hidden fields of
an opaque type stay private. A permitted caller may wrap a helper of type
`Int -> Int` in its own public function. The check governs access to names
and the dependencies of the typed API, without tracing the origin of values.

The library's existing rules still apply. Unrestricted visibility alone
does not publish a package or make a private library dependency public.
Internal packages can use ordinary `export` declarations with restricted
visibility. The scope of the restriction is a whole package. There are no
per-symbol permissions, nested modules or changes to local type scoping.

### Diagnostics

For a denied import, point to the import, name the resolved package and show
its allowed patterns. For an exposure, identify the first uncovered pattern,
the dependency's patterns and, when available, the exported names responsible.
Use the same error data in file commands and interactive checks. Source
locations and build labels can enrich the rendering without entering the
semantic graph. For example, changing the visibility of `Foo/Types` in
the first layout below should explain why the public function fails.

```text
Foo exposes Foo/Types through increment.
Foo is visible to *.
Foo/Types is visible to Foo/*, which does not cover *.
```

## Two layouts for the language guide

Update both [Source files and packages](../src/main/paradox/language_guide.md#source-files-and-packages)
and [Packages](../src/main/paradox/language_guide.md#packages) when implementing
this feature. Include the pattern table, a rejected import and both layouts
below. Each code block is a separate file. The two layouts are alternatives.

### Public data in `Foo/Types`, functions in `Foo`

Suppose clients should be able to construct and match a `Count`. The helper
that implements increment also needs the constructor. Defining `Count` in
`Foo` and importing it from the helper would create a cycle when `Foo`
imports that helper. Put the shared type at the bottom of the dependency graph.

```bosatsu
package Foo/Types

export Count()

struct Count(value: Int)
```

```bosatsu
package Foo/Step visible to Foo/*

from Foo/Types import Count
export next_count
exposes Foo/Types

def next_count(Count(n)): Count(add(n, 1))
```

```bosatsu
package Foo

from Foo/Step import next_count
export increment
exposes Foo/Types

def increment(count): next_count(count)
```

The import graph is `Foo → Foo/Step → Foo/Types`. The inferred type of
`increment` is `Count -> Count`, so `Foo` exposes `Foo/Types` without naming
`Count` in its source. Publish `Foo` and `Foo/Types`. Keep `Foo/Step` internal.
A client imports `increment` from `Foo` and `Count` from `Foo/Types` if it
wants to name or match the type. Even inside the same library, an import
of `next_count` from `Other/App` fails.

Restricting `Foo/Types` to `Foo/*` would now fail at `Foo`. Its unrestricted
API exposes `Count`. Moving a previously public nominal type into `Foo/Types`
also changes its owner. This layout is easiest to choose when introducing the
type. Visibility cannot make a cyclic split of an existing API valid.

### Opaque data owned by `Foo`

When clients should only use the operations, keep the public type in `Foo`.
Let the implementation own a separate representation.

```bosatsu
package Foo/Rep visible to Foo/*

export Rep, initial, advance

struct Rep(value: Int)

initial = Rep(0)

def advance(Rep(n)): Rep(add(n, 1))
```

```bosatsu
package Foo

from Foo/Rep import Rep, initial, advance
export Wrapper, zero, increment
exposes ()

struct Wrapper(rep: Rep)

zero = Wrapper(initial)

def increment(Wrapper(rep)): Wrapper(advance(rep))
```

Publish only `Foo`. Its clients see `zero: Wrapper` and
`increment: Wrapper -> Wrapper`. There is no need for a public `Foo/Types`.
Changing the export to `Wrapper()` would expose the field type. Adding
`exposes Foo/Rep` would describe that leak accurately, but the visibility
check would still reject it. A transparent alias for `Rep` would leak it too.

## Resolution and checking

### Preserve the caller's view of a package

Resolve `(referrer, package name)` with the [existing scope and binding rules](hermetic-bazel-rules.md#caller-relative-scope-maps-0m)
before applying a visibility predicate. A pattern cannot select a version,
disambiguate an import or grant access across a library boundary.

- For a source member or separately compiled local package, use the access
  record of that exact provider. Check same-group edges too.
- For a verified library export, visibility is unrestricted. Assembly has
  already discharged the library's internal access checks. A private package
  in that library remains unreachable, even if the caller's name matches
  one of its patterns. Predef is compiler supplied and unrestricted.
- Missing, ambiguous or mismatched local records are errors. Absence of a
  record is never evidence of a published export.

For example, `Left` privately imports `Shared/Api` from `shared@1` and
`Right` privately imports it from `shared@2`. If each exports only an
`Int`, an application can import both. Neither version's private helpers enter
the application's scope. If both wrappers expose their versions, the application
must fail the existing one-release-per-library check, even for identical
signatures or different package names. Keep separate bindings for members
of one batch with disjoint private choices.

This example also explains why header bytes alone cannot key version checks.
Changing only the provider of `Right` to `shared@1` can remove the conflict
without changing a line of source. Keep the selected bindings in the graph
inputs and retain [library verification and composition](hermetic-bazel-rules.md#private-releases-and-package-visibility).

### One implementation for every compiler entry point

For the same sources, roots, bindings, exports and policy, **a successful
`check` must imply that compilation will pass the same graph checks**.
Checking saves work by skipping later compilation stages. It must catch a
forbidden dependency even if the value is unused, optimized away or already
present in a warm compiler cache.

Use one pure validator over resolved package records in compiler core.
Source commands pass in-memory data. File commands decode the same data.
Keep source regions separately for diagnostics. The integration points are
the [package parser](../../core/src/main/scala/dev/bosatsu/Package.scala),
[binding resolver](../../core/src/main/scala/dev/bosatsu/tool/PackageBindings.scala),
[export checks](../../core/src/main/scala/dev/bosatsu/PackageCustoms.scala)
and [library validation](../../core/src/main/scala/dev/bosatsu/library/LibConfig.scala).

1. Parse the clause in the shared header parser. Validate the syntax and
   pattern list before looking up cached results.
2. Resolve providers. Check imports and declared exposures as soon as their
   owners are known. For library operations also check the export selection.
3. Keep the compiler's exact comparison of declared and typed exposures.
   A body edit can change an inferred result without changing the header.
   A successful graph check cannot substitute for that comparison. Check
   the actual API even in a mode that relaxes a header diagnostic.
4. Apply the checks on the shared source paths behind `check`, `lib check`,
   `tool check`, test, evaluation, build and library assembly. Access violations are errors,
   including under `--warn` and `--lax`. Check-only runs and cache hits must
   see current access records. Library assembly must still verify the set
   actually published.

Keep the typed interface, implementation bundle and released library formats
unchanged. A restriction on internal callers has no effect on the public
signature, generated code or version comparison of a valid library.

## Extend `tool validate-graph`

Today the [version 1 graph manifests](hermetic-bazel-rules.md#file-contracts-for-steps-0e-and-0f)
are supplied by the caller. They carry group identities, source paths and
edges. Bazel currently performs structural checks at composition and does
not invoke this command. Keep the command and its scoped validation logic.
Extend [GroupGraph](../../core/src/main/scala/dev/bosatsu/tool/GroupGraph.scala)
and [ValidateGraphCommand](../../core/src/main/scala/dev/bosatsu/tool_command/ValidateGraphCommand.scala)
with a compiler-produced input and a separate access validation action.
The compiler can supply source facts directly, so defer the proposed
`graph-node` command. The schema and flag spellings below are proposals.

### Data and ownership

The following is a proposed version 2 graph file for the public `Foo` above,
compiled separately from both dependencies.

```json
{
  "schema_version": 2,
  "kind": "package-graph",
  "members": [
    {
      "package": "Foo",
      "imports": ["Foo/Step"],
      "exposes": ["Foo/Types"],
      "visible_to": ["*"]
    }
  ],
  "bindings": [
    {"from": "Foo", "package": "Foo/Step", "owner": {"kind": "local"}},
    {"from": "Foo", "package": "Foo/Types", "owner": {"kind": "local"}}
  ]
}
```

- **Members** are normalized header facts. Sort by package name. Sort and
  deduplicate imports by package, sort exposures and validated patterns, and
  spell the default as `["*"]`. Omit Predef from access checks, including
  explicit imports, since it is always available. Use one deterministic
  UTF-8 encoding. Whitespace, comments, paths, name aliases, imported symbol
  lists and declaration order cannot affect these bytes. Reject duplicate
  member definitions before sorting.
- **Bindings** are the compiler's projection of resolved owners for each
  member's union of imports and exposures, sorted by referrer and package.
  Record exposure-only owners too. A local owner refers to the unique package
  of that name in the local assembly, whether in this batch or another.
  A library owner includes its exact identity, for example
  `{"kind":"library","name":"shared","version":"1.0.0"}`. Preserve the
  caller-relative binding context for transitive resolution. Full validation
  still checks the scope map, verified library inputs and selected core.
  An arbitrary JSON claim about a library is insufficient.
- **Build topology** stays with the caller. Supply labels, artifact paths,
  group edges and source identities separately when structural checks or
  diagnostics need them. Keep those out of the portable package records.
  Splitting the same packages into different build groups can create a
  target cycle even when the package DAG is valid.

Add optional `--graph-out FILE` to `tool compile-packages`. Produce the
records from the same parsed headers and selected providers as the compiled
outputs. Publish all requested files together only on success. The build
tool must obtain a provider's graph and signature from the same compilation.

Allow `tool headers --graph-out FILE` to emit the same normalized members
for discovery before compilation, omitting `bindings`. Preserve the existing
header index used by editors and Gazelle. Preflight can diagnose source
cycles and local access errors before scheduling a build. Unresolved header
output alone cannot certify a resolved build. No build tool needs to
implement the Bosatsu parser to generate these records.

### Validation modes

Use positive modes with explicit guarantees. Preserve the behavior of
version 1 invocations, including `--local`. A legacy membership file lacks
access facts and cannot satisfy a request for access validation.

| Mode | Work and required inputs |
| --- | --- |
| `access` | Check every member of the root group against its own members and the selected providers of its imports and exposures. Require complete resolved access facts for those edges. No scan of providers' private dependencies. |
| `local` | Add existing immediate group membership and structural checks. Supply the root's topology and direct membership data alongside the package records. |
| `full` | Validate the reachable graph with topology and scoped inputs. Include provider uniqueness, dependency resolution, cycles, version consistency, and access at every source member. Check unrestricted visibility for any declared library export set. |

For access mode, match each local binding to exactly one member in the root
or declared provider files. Select only the referenced members of a wide
provider. Check a library binding against the selected verified export
context. A build may reuse the compiler's verified selection by consuming
its bound outputs together. Never merge all releases into one package map.
Reject incomplete bindings, duplicate owners, unknown schema fields and
unresolved roots. A mode cannot disable its own prerequisites.

Full validation can reuse the existing topology reader with an explicit
mapping from group identity to package graph file. Check that the member
sets agree. Preserve missing-edge, source-identity, diamond and mixed-version
diagnostics. Avoid rescanning the full closure at every intermediate target.
Write the small success stamp only after all requested checks succeed.

### Separate compilation and the success boundary

By default, check access in process using source records, companion graphs
for separately compiled local interfaces and verified library exports.
Accept repeated `--provider-graph FILE` inputs for those local interfaces.
Producing `--graph-out` alone must never weaken the checks.

For file builds, allow `--access-mode separate` only with `--graph-out`.
This splits one required operation into two actions. Typechecking, provider
resolution and the typed exposure comparison still run during compilation.
The build completes only after access validation succeeds for every group.
Coordinate this change with build tool authors. Bare loose signatures lack
the information to authorize an import, so callers must supply companion
records or rebuild providers from source. A published library's verified
exports already satisfy the rule, including for releases predating the feature.

For example, a build tool could run the following actions for the public
`Foo` after compiling `Foo/Step` and `Foo/Types`. The second command needs
both records, including the one reached only through the inferred public type.

```sh
bosatsu tool compile-packages --src Foo.bosatsu \
  --direct-interface step.bosatsig --implicit-interface types.bosatsig \
  --exported-interface types.bosatsig --check-exports --error-unused-interfaces \
  --packages-out foo.bosatsu_package --sig-out foo.bosatsig \
  --access-mode separate --graph-out foo.bosatsu_graph.json

bosatsu tool validate-graph --mode access \
  --root foo.bosatsu_graph.json \
  --node step.bosatsu_graph.json --node types.bosatsu_graph.json \
  --out foo.access.ok
```

## Bazel integration

Change the [package rules](../../rules_bosatsu/private/packages.bzl) and
[providers](../../rules_bosatsu/private/providers.bzl) to schedule one
additional validation action per source group. Keep structural checks at
composition. This revises the [current rule contract](hermetic-bazel-rules.md#transitive-sets)
that group builds run only compilation.

```text
sources + dependency signatures + bindings
    └─ compile-packages
         ├─ implementation ─────────────────────────▶ composition
         ├─ signature ──────────────────────────────▶ downstream compilation
         └─ package graph + provider access records
              └─ validate-graph --mode access ──────▶ required success stamp
```

1. Select separate access validation in the compile action. Carry the
   resulting file in `BosatsuPackagesInfo`. The action reads its own
   sources and the same signature and resolution inputs as today. It never
   reads dependency graph files, validation stamps or implementation
   bundles just to check types.
2. Register `validate-graph --mode access` with the group's own graph and
   the local graphs supplied by `deps` **and** `exports`. Include the selected
   library export context for imported edges. Match actual package bindings
   before combining inputs by label. For the example above, `Foo` has
   `deps = [":step"]` and `exports = [":types"]`. A restricted package can
   appear in a group's `exports`. Only publication as a library export
   requires `*`.
3. Make validation mandatory even when compilation hits the cache.
   [Bazel validation actions](https://bazel.build/extending/rules#validation_actions)
   can be disabled, so `_validation` alone is insufficient. Carry the
   reachable success stamps in a shared `depset`. Require them in normal
   group builds and checked output groups, and at test, binary, JSON and
   library composition. Consume signatures through their dedicated provider
   field so stamps never become downstream typecheck inputs. Independent
   validations can run in parallel.
4. Apply the same rule to [generated protobuf groups](hermetic-bazel-rules.md#protobuf-package-groups).
   Pass candidate records alongside candidate providers and check only
   the actual selected edges. Preserve current strict import and exposure
   checking for handwritten groups. Keep Bazel target visibility independent
   of Bosatsu package visibility.
5. Teach [Gazelle's Go header reader](../../rules_bosatsu_gazelle/headers/headers.go)
   the new grammar and preserve parity with `tool headers`. No pattern
   creates a BUILD dependency. Do not require Gazelle for enforcement.
   Keep file, one-shot and persistent worker behavior equivalent, including
   sandboxing and path mapping.

Bazel detects target cycles. Bosatsu checks dependencies and cycles among
source packages in a compilation, resolves scoped interfaces and checks
`exposes` against the inferred API. Composition still detects duplicate
suppliers across independent groups, verifies artifacts and enforces release
consistency. These responsibilities explain why an access-only action is
sufficient here. A build tool lacking those guarantees must arrange the
corresponding checks, for example with full validation at a root.

### Cache contract

| Edit | Expected effect |
| --- | --- |
| Body or imported symbol changes, same package edges and public types | Recompile the edited group. Identical graph and signature bytes preserve access and consumer compilation hits. |
| Public type changes with the same exposures | Recheck signature readers. Reuse the graph check if its inputs are identical. |
| Narrow a provider's `visible to` | Regenerate its graph and revalidate readers. Unchanged signatures keep consumer compilation cached. A previously legal build may now fail. |
| Change a selected release with identical public types | Revalidate the affected bindings and version checks. A change behind a private wrapper need not invalidate its consumers. |
| Change library exports or group topology | Invalidate checks that use those inputs, even when all member headers are identical. |

Include the validator version, mode and every fact used by that mode in
the action key. Keep diagnostics deterministic. A full graph file as a
direct input can invalidate a parent's access check after a child's private
import changes. If that cost matters, project just the selected package
names and permissions for local dependency inputs, preserving their binding
context. Start with a single graph output per group.

### Comparing visibility patterns with Bazel

[Bazel target visibility](https://bazel.build/versions/9.2.0/concepts/visibility)
provides a useful check on the pattern semantics. When the package trees
align, `Foo/Bar` corresponds to `//foo/bar:__pkg__` and `Foo/Bar/*` to
`//foo/bar:__subpackages__`. Both subtree forms include the parent itself.
Both systems combine grants by union and can grant unrestricted access.

Generating Bazel `visibility` from these patterns is future work. Bosatsu
names can map to unrelated directories, and a target can contain packages
with different callers. Gazelle could use its index to approximate the
union of those callers while preserving hand-written policies. Bosatsu
must still check each import and exposure, even within a single target.

## Rollout and acceptance

1. Land the shared model, parser and validator with source-level tests.
   Update the language guide as specified above, the [design principles](../src/main/paradox/design.md#explicit-boundaries)
   and syntax tooling. Give `check` and compilation the same negative
   fixtures. Cover exact matches, prefix roots and descendants, boundary
   near misses, redundant lists, undeclared targets and cyclic permissions
   without cyclic imports.
2. Add optional graph production and the validation modes. Update the
   [file command guide](../src/main/paradox/getting_started.md#read-package-headers-for-a-build)
   and the [Bazel command contracts](hermetic-bazel-rules.md#commands-and-files).
   Exercise both layouts together and split across files. Reject a leaked
   constructor, transparent alias, inferred exposure, restricted library
   export, mismatched provider and missing graph. Check the same failure
   on a warm cache. Compare normalized bytes after formatting, renaming
   imports, moving files and reordering inputs.
3. Test the two-release diamond with private and exposed edges, including
   identical signature bytes and a provider switch in a warm worker.
   Preserve the version 1 validator tests. Verify that a preflight header
   scan cannot stand in for typed exposure checking.
4. Update the [rules guide](../../rules_bosatsu/README.md) and
   [Gazelle guide](../../rules_bosatsu_gazelle/README.md). Select a compiler
   supporting the graph contract before enabling the rules. Migrate local
   signature producers and consumers together. Keep existing published
   libraries usable. In the [Bazel harness](../../scripts/test_bazel_rules.py),
   check cold, no-op, body-only and visibility-only builds with execution
   logs. Require the same denied import to fail within a group and across
   groups, even with `--norun_validations`. Cover generated inputs and
   protobuf providers. Exercise a chain and a diamond to rule out
   repeated whole-graph scans. Cover standalone and worker
   calls in the [worker harness](../../scripts/test_bazel_worker.py).

The release criterion is a visibility-only edit that makes a previously
allowed import illegal. With warm caches, both `check` and a normal Bazel
build must reject it. The importing group's typecheck should remain cached.
