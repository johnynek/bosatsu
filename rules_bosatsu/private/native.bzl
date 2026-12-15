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
import's interface with no scope map, so the manifest names the libraries
they depend on directly as `library_roots`, and the dependency context pins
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
load(":actions.bzl", "bosatsu_compiler", "bosatsu_tool_args", "run_bosatsu_tool")
load(":providers.bzl", "display_label", "write_dependency_context")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _json_path(file):
    return json.encode(file.path)

def _json_attribution(file):
    # Each implementation is the output of the group that compiled it.
    return json.encode({"label": display_label(file.owner), "path": file.path})

def _write_joined(ctx, output, segments, suffix):
    """Writes each (text, values, map_each) segment's text and its values joined by commas, then suffix.

    The values expand at execution; map_each may be None for strings.
    """
    content = ctx.actions.args()
    content.set_param_file_format("multiline")
    for text, values, map_each in segments:
        content.add(text)
        content.add_joined(values, join_with = ",", map_each = map_each, omit_if_empty = False)
    content.add(suffix)
    ctx.actions.write(output, content)

def _core_library(ctx, info):
    """Returns the toolchain core library the root reaches, or None.

    A group reaches it by depending on @bosatsu_toolchains//:core, or through
    an import that does. emit-c checks the file against the release
    manifest's pin and binds its externals to the runtime.
    """

    # At most one file: the toolchain has one core, and only it is marked.
    reached = info.transitive_cores.to_list()
    if len(reached) > 1:
        fail("{} reaches more than one toolchain core: {}".format(
            ctx.label,
            ", ".join([library.short_path for library in reached]),
        ))
    return reached[0] if reached else None

def emit_c(ctx, info, selector):
    """Registers the `tool emit-c` action for one composition root.

    Args:
      ctx: the rule context of a rule with NATIVE_TOOLCHAINS.
      info: the root group's BosatsuPackagesInfo.
      selector: the root arguments, such as ["--test-packages", file].

    Returns:
      The generated C file.
    """
    name = ctx.label.name
    implementations = info.transitive_implementations

    # The runtime target already fails analysis without a release manifest;
    # this guards a toolchain that would supply one without the other.
    manifest = bosatsu_compiler(ctx).release_manifest
    if manifest == None:
        fail("{} links the Bosatsu C runtime, which needs a toolchain with a release manifest".format(ctx.label))
    runtime = ctx.actions.declare_file(name + ".runtime.json")
    labels = ctx.actions.declare_file(name + ".implementation_labels.json")
    context = ctx.actions.declare_file(name + ".dependency_context.json")
    generated = ctx.actions.declare_file(name + ".c")
    write_dependency_context(ctx, context, info.transitive_library_context)
    inputs = [runtime, labels, context, manifest]

    # Groups compiled against the core or an import's interface carry no
    # scope map, so this manifest names none. emit-c binds their core imports
    # to the core library once it matches the release manifest's pin, binds
    # the core's externals to the matched runtime, and binds their other
    # library imports to the library roots.
    fields = {
        "dependency_context": context.path,
        "externals": [],
        "scope_maps": [],
        "toolchain_manifest": manifest.path,
    }
    core = _core_library(ctx, info)
    if core != None:
        inputs.append(core)
        fields["core_library"] = core.path
    _write_joined(
        ctx,
        runtime,
        [
            ('{"schema_version":2,"kind":"mixed","packages":[', implementations, _json_path),
            ('],"library_roots":[', info.transitive_library_roots, None),
        ],
        "]," + json.encode(fields)[1:],
    )
    _write_joined(
        ctx,
        labels,
        [('{"schema_version":1,"implementations":[', implementations, _json_attribution)],
        "]}",
    )

    args = bosatsu_tool_args(ctx, "emit-c")
    args.add("--runtime-manifest", runtime)
    args.add("--implementation-labels", labels)
    args.add_all(selector)
    args.add("--out", generated)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset(inputs, transitive = [implementations, info.transitive_libraries]),
        outputs = [generated],
        mnemonic = "BosatsuEmitC",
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
