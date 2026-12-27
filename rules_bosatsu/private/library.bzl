"""Verifies Bosatsu libraries and projects them to the files a dependent compile reads.

Every library, the toolchain's core included, goes through one
`tool inspect-library` action. It authenticates the file against its pinned
SHA-256 and expected name and version, and authenticates every edge in the
closure that `exports` and `deps` supply against the pins each parent
recorded. For a `bosatsu_import` it also requires the library's own
dependency edges to be exactly `exports` (public edges) and `deps` (private
edges). Only then does it write the exported interface and its exposure
index. Nothing reads a library during analysis or repository resolution.

A release can answer edges that record an older version of its major
version: `stands_in_for` says which. The action checks only that each is
older and of the same major version. That the newer release is compatible
with the older is the claim of whoever wrote the attribute; `tool lock`
proves it from the release's own history before it writes one.
"""

load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":manifest.bzl", "check_sha256")
load(
    ":providers.bzl",
    "BosatsuLibraryInfo",
    "display_label",
    "library_context_entry",
    "library_identity",
    "public_interfaces",
    "write_dependency_context",
)
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _identity_arg(info):
    return "{}@{}".format(info.name, info.version)

def _verified_library(ctx, *, library, library_name, version, sha256, label, exports, deps, stands_in_for,
                      toolchain_core, exact_dependencies):
    """Registers the inspection action and returns the library's providers.

    Args:
      ctx: the rule context; the rule declares the compiler toolchain.
      library: the .bosatsu_lib File.
      library_name: the expected Bosatsu library name.
      version: the expected version.
      sha256: the expected SHA-256 of `library`.
      label: the label diagnostics print for this library.
      exports: the BosatsuLibraryInfo of each library behind a public edge.
      deps: the BosatsuLibraryInfo of each library behind a private edge.
      stands_in_for: the older versions whose recorded edges this release
        answers in the dependents that reach it.
      toolchain_core: whether this is the toolchain's core library.
      exact_dependencies: whether to require the library's own edges to be
        exactly `exports` and `deps`. Compilers up to 0.0.71 lack the check.

    Returns:
      The DefaultInfo, BosatsuLibraryInfo and OutputGroupInfo providers.
    """
    name = ctx.label.name
    edges = exports + deps
    closure = depset(transitive = [info.transitive_libraries for info in edges])
    closure_context = depset(transitive = [info.transitive_library_context for info in edges])
    context = ctx.actions.declare_file(name + ".dependency_context.json")
    write_dependency_context(ctx, context, closure_context)
    signature = ctx.actions.declare_file(name + ".bosatsig")
    exposures = ctx.actions.declare_file(name + ".exposures.json")

    args = bosatsu_tool_args(ctx, "inspect-library")
    args.add("--input", library)
    args.add("--expected-name", library_name)
    args.add("--expected-version", version)
    args.add("--expected-hash", "sha256:" + sha256)
    args.add("--dependency-context", context)
    if exact_dependencies:
        args.add("--exact-dependencies")
        args.add_all(exports, before_each = "--public-dependency", map_each = _identity_arg)
        args.add_all(deps, before_each = "--private-dependency", map_each = _identity_arg)
    args.add("--sig-out", signature)
    args.add("--exposures-out", exposures)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset([library, context], transitive = [closure]),
        outputs = [signature, exposures],
        progress_message = "Verifying Bosatsu library %{label}",
    )
    return [
        DefaultInfo(files = depset([signature])),
        BosatsuLibraryInfo(
            display_label = label,
            exposures = exposures,
            exported_interfaces = public_interfaces(exports),
            library = library,
            name = library_name,
            # Loose bundles record a digest for each exposed package they
            # reach. Runtime validation needs those owners as well as the
            # imported library, with core supplied separately.
            public_library_roots = depset(
                [] if toolchain_core else [library_identity(library_name, version)],
                transitive = [info.public_library_roots for info in exports],
            ),
            sha256 = sha256,
            signature = signature,
            toolchain_core = toolchain_core,
            transitive_cores = depset(
                [library] if toolchain_core else [],
                transitive = [info.transitive_cores for info in edges],
            ),
            transitive_libraries = depset([library], transitive = [closure]),
            transitive_library_context = depset(
                [library_context_entry(library, library_name, version, sha256, stands_in_for)],
                transitive = [closure_context],
            ),
            version = version,
        ),
        OutputGroupInfo(
            # Verifying the library is a validation action: it runs whenever
            # a build reaches this target, even when no compile reads its
            # interface, such as for a library only a private edge reaches.
            _validation = depset([exposures]),
            bosatsu_exposures = depset([exposures]),
            bosatsu_library = depset([library]),
            bosatsu_signature = depset([signature]),
        ),
    ]

def _bosatsu_import_impl(ctx):
    check_sha256(ctx.attr.sha256, "{}: sha256".format(ctx.label))
    if not ctx.attr.version:
        fail("{}: version must be nonempty".format(ctx.label))
    return _verified_library(
        ctx,
        library = ctx.file.library,
        library_name = ctx.attr.library_name or ctx.label.name,
        version = ctx.attr.version,
        sha256 = ctx.attr.sha256,
        label = display_label(ctx.label),
        exports = [dep[BosatsuLibraryInfo] for dep in ctx.attr.exports],
        deps = [dep[BosatsuLibraryInfo] for dep in ctx.attr.deps],
        stands_in_for = ctx.attr.stands_in_for,
        toolchain_core = False,
        exact_dependencies = True,
    )

bosatsu_import = rule(
    implementation = _bosatsu_import_impl,
    doc = """A published Bosatsu library, verified against its pin and its declared dependencies.

`library` is one full `.bosatsu_lib` file. Its action checks the file's
SHA-256, its embedded name and version, and that the library's own dependency
edges are exactly `exports` and `deps`: every public edge, including a legacy
unused-transitive-public one, is supplied through `exports`, every private
edge through `deps`, and every entry is used. It then authenticates each edge
in the closure those supply against the pin its parent recorded, and rejects
two different files claiming one name and version. Groups compile against the
exported interface; programs and tests link the verified implementation.

The `bosatsu_imports` module extension writes one of these, `@name//:lib`,
for each `library` tag, and one for each release of a lock that `tool lock`
wrote. A vendored or separately downloaded file can use the rule directly.

An edge that records an older version of a library is answered by a newer
release of the same major version only if that release lists the older
version in `stands_in_for`. The action checks that each listed version is
older and of the same major version, not that the release is compatible with
it: the lock tool proves that from the release's history, and a hand-written
attribute asserts it.
""",
    attrs = {
        "deps": attr.label_list(
            doc = "The libraries behind the library's private dependency edges.",
            providers = [BosatsuLibraryInfo],
        ),
        "exports": attr.label_list(
            doc = "The libraries behind its public dependency edges, whose packages its API can expose.",
            providers = [BosatsuLibraryInfo],
        ),
        "library": attr.label(
            allow_single_file = [".bosatsu_lib"],
            doc = "The library file.",
            mandatory = True,
        ),
        "library_name": attr.string(doc = "The Bosatsu library name the file must carry. Defaults to the target name."),
        "sha256": attr.string(doc = "The file's SHA-256 as 64 lowercase hex digits.", mandatory = True),
        "stands_in_for": attr.string_list(
            doc = "Older versions of the same major version whose recorded edges this release answers, such as [\"1.1.0\"].",
        ),
        "version": attr.string(doc = "The version the file must carry, such as \"1.2.0\".", mandatory = True),
    },
    provides = [BosatsuLibraryInfo],
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)

def _bosatsu_toolchain_core_impl(ctx):
    # The core library declares no dependencies, so it is verified with none.
    # Its projection skips the exact-edge check, which the published
    # compilers the catalog pins predate; an edge would still fail
    # verification, since the dependency context is empty.
    return _verified_library(
        ctx,
        library = ctx.file.library,
        library_name = ctx.attr.library_name,
        version = ctx.attr.version,
        sha256 = ctx.attr.sha256,
        label = ctx.attr.display_label,
        exports = [],
        deps = [],
        stands_in_for = [],
        toolchain_core = True,
        exact_dependencies = False,
    )

bosatsu_toolchain_core = rule(
    implementation = _bosatsu_toolchain_core_impl,
    doc = "The release manifest's core library, as @bosatsu_toolchains//:core provides it.",
    attrs = {
        "display_label": attr.string(mandatory = True),
        "library": attr.label(allow_single_file = [".bosatsu_lib"], mandatory = True),
        "library_name": attr.string(mandatory = True),
        "sha256": attr.string(mandatory = True),
        "version": attr.string(mandatory = True),
    },
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)

def _bosatsu_missing_core_impl(ctx):
    fail(("{} needs a release manifest: the bosatsu.toolchain tag selects a compiler jar alone. " +
          "Set version, or release_manifest or release_manifest_path with manifest_sha256.").format(
        "@bosatsu_toolchains//:core",
    ))

bosatsu_missing_core = rule(
    implementation = _bosatsu_missing_core_impl,
    doc = "Stands in for :core when the toolchain has no release manifest; depending on it fails.",
    provides = [BosatsuLibraryInfo],
)
