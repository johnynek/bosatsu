"""Emits C from compiled Bosatsu groups and links it with the C runtime.

A test or binary is the composition root of its groups. Its emission action
is the only place their implementations meet: `tool emit-c` reads every
reachable implementation bundle, rejects a package that two groups supply
(naming both labels), and writes one C translation unit. The target C
toolchain then compiles that file and links it with the runtime, BDWGC and
libuv. Groups never validate the graph themselves, and nothing here flattens
the transitive implementations or libraries in Starlark: the runtime
manifest, the dependency context and the label map expand them when the
action runs.

Imported libraries join the same action. The groups compile against each
import's interface with no scope map. The manifest names imported libraries
and their public closures as `library_roots`. The dependency context pins
every library file those reach. emit-c authenticates that whole graph again,
binds each group import to the one root or core that exports the package,
and keeps each library's private dependencies in its own scope, so two
releases of one library can link into one program.

Emission always names the toolchain's release manifest, which pins the
runtime the executable links. A group that compiles a supported core source,
such as Prog.bosatsu for Bosatsu/Prog, replaces that core package only if
its recorded source digest equals the manifest's `core_sources` entry and
everything it imports is Predef or another such replacement; the runtime
then implements its externals. emit-c rejects a modified replacement, and a
loose package the manifest does not list gets no runtime binding.
"""

load("@rules_cc//cc:find_cc_toolchain.bzl", "CC_TOOLCHAIN_ATTRS", "find_cc_toolchain", "use_cc_toolchain")
load("@rules_cc//cc/common:cc_common.bzl", "cc_common")
load("@rules_cc//cc/common:cc_info.bzl", "CcInfo")
load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":composition.bzl", "write_implementation_graph")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def emit_c(ctx, info, selector):
    """Registers the `tool emit-c` action for one composition root.

    Args:
      ctx: the rule context of a rule with NATIVE_TOOLCHAINS.
      info: the root group's BosatsuPackagesInfo.
      selector: the root arguments, such as ["--test-packages", file].

    Returns:
      The generated C file.
    """
    graph = write_implementation_graph(
        ctx,
        implementations = info.transitive_implementations,
        libraries = info.transitive_libraries,
        library_context = info.transitive_library_context,
        library_roots = info.transitive_library_roots,
        cores = info.transitive_cores,
        require_release_manifest = True,
    )
    generated = ctx.actions.declare_file(ctx.label.name + ".c")

    args = bosatsu_tool_args(ctx, "emit-c")
    args.add("--runtime-manifest", graph.manifest)
    args.add("--implementation-labels", graph.labels)
    args.add_all(selector)
    args.add("--out", generated)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = graph.inputs,
        outputs = [generated],
        progress_message = "Emitting C for %{label}",
    )
    return generated

def native_runfiles(ctx):
    """Returns the runfiles of a native target: its `data` and their runfiles.

    Args:
      ctx: the rule context of a rule with a `data` attribute.

    Returns:
      The runfiles object.
    """
    runfiles = ctx.runfiles(files = ctx.files.data)
    for target in ctx.attr.data:
        runfiles = runfiles.merge(target[DefaultInfo].default_runfiles)
    return runfiles

def link_executable(ctx, generated):
    """Compiles generated C with the target C toolchain and links it with the runtime.

    Args:
      ctx: the rule context of a rule with NATIVE_ATTRS and NATIVE_TOOLCHAINS.
      generated: the C file from emit_c.

    Returns:
      The linked executable.
    """
    cc_toolchain = find_cc_toolchain(ctx)
    features = cc_common.configure_features(
        ctx = ctx,
        cc_toolchain = cc_toolchain,
        requested_features = ctx.features,
        unsupported_features = ctx.disabled_features,
    )
    runtime = ctx.attr._runtime[CcInfo]
    _, compiled = cc_common.compile(
        name = ctx.label.name,
        actions = ctx.actions,
        feature_configuration = features,
        cc_toolchain = cc_toolchain,
        srcs = [generated],
        compilation_contexts = [runtime.compilation_context],
        user_compile_flags = ctx.fragments.cpp.copts + ctx.fragments.cpp.conlyopts,
    )
    linked = cc_common.link(
        name = ctx.label.name,
        actions = ctx.actions,
        feature_configuration = features,
        cc_toolchain = cc_toolchain,
        compilation_outputs = compiled,
        linking_contexts = [runtime.linking_context],
        # --copt reaches the compile above and the runtime's libraries. Pass
        # --linkopt on as cc_binary does, so that an option that needs both
        # halves, such as -flto, works for a Bosatsu program too.
        user_link_flags = ctx.fragments.cpp.linkopts,
        output_type = "executable",
    )
    return linked.executable

# The runtime is the toolchain's: the release manifest pins it with the core
# and the jar, and emit-c binds core externals to it.
NATIVE_ATTRS = {
    "_runtime": attr.label(
        default = "@bosatsu_toolchains//:runtime",
        providers = [CcInfo],
    ),
} | CC_TOOLCHAIN_ATTRS

NATIVE_TOOLCHAINS = [COMPILER_TOOLCHAIN_TYPE] + use_cc_toolchain()
