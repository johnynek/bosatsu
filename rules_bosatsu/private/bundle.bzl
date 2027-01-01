"""Builds a portable Matchless bundle from compiled groups and libraries."""

load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":composition.bzl", "write_implementation_graph")
load(":providers.bzl", "BosatsuLibraryInfo", "BosatsuPackagesInfo", "library_identity")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

_STANDARD_TESTS = ["Bosatsu/Predef::Test", "Bosatsu/Prog::ProgTest"]

def _bosatsu_bundle_impl(ctx):
    args = bosatsu_tool_args(ctx, "emit-bundle")
    groups = [dep[BosatsuPackagesInfo] for dep in ctx.attr.deps if BosatsuPackagesInfo in dep]
    libraries = [dep[BosatsuLibraryInfo] for dep in ctx.attr.deps if BosatsuLibraryInfo in dep]
    providers = groups + libraries
    graph = write_implementation_graph(
        ctx,
        implementations = depset(transitive = [group.transitive_implementations for group in groups]),
        libraries = depset(transitive = [info.transitive_libraries for info in providers]),
        library_context = depset(transitive = [info.transitive_library_context for info in providers]),
        library_roots = depset(
            [library_identity(lib.name, lib.version) for lib in libraries if not lib.toolchain_core],
            transitive = [group.transitive_library_roots for group in groups],
        ),
        cores = depset(transitive = [info.transitive_cores for info in providers]),
    )
    args.add("--manifest", graph.manifest)
    args.add("--implementation-labels", graph.labels)
    for group in groups:
        args.add("--root-bundle", group.implementation)
    for lib in libraries:
        args.add("--root-library", "{}@{}".format(lib.name, lib.version))
    args.add_all(ctx.attr.mains, before_each = "--main")
    args.add_all(ctx.attr.main_types, before_each = "--main-type")

    # The compiler's default runners work even without a dependency on Prog.
    # Explicit runner types must be visible in at least one root.
    if not ctx.attr.test_types:
        args.add("--no-tests")
    elif ctx.attr.test_types != _STANDARD_TESTS:
        args.add_all(ctx.attr.test_types, before_each = "--test-type")
    if ctx.attr.json:
        args.add("--json")
    out = ctx.actions.declare_file(ctx.label.name + (".bundle.json" if ctx.attr.json else ".bundle.edn"))
    args.add("--out", out)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = graph.inputs,
        outputs = [out],
        progress_message = "Bundling Matchless for %{label}",
    )
    return [DefaultInfo(files = depset([out]))]

bosatsu_bundle = rule(
    implementation = _bosatsu_bundle_impl,
    doc = "Writes a self-contained Matchless program as <name>.bundle.edn or <name>.bundle.json.",
    attrs = {
        "deps": attr.label_list(
            mandatory = True,
            allow_empty = False,
            providers = [[BosatsuPackagesInfo], [BosatsuLibraryInfo]],
            doc = "Groups to scan and libraries exporting named mains.",
        ),
        "json": attr.bool(doc = "Write the JSON projection instead of EDN."),
        "main_types": attr.string_list(doc = "Discover and constrain mains by these fully qualified types, in order."),
        "mains": attr.string_list(doc = "Named mains in Package::binding form."),
        "test_types": attr.string_list(
            default = _STANDARD_TESTS,
            doc = "Test runner types in priority order. An empty list disables tests.",
        ),
    },
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)
