"""Evaluates a compiled Bosatsu binding as a JSON build artifact."""

load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":composition.bzl", "write_implementation_graph")
load(":providers.bzl", "BosatsuLibraryInfo", "BosatsuPackagesInfo", "display_label", "library_identity")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _single_file(ctx, target):
    files = target[DefaultInfo].files.to_list()
    if len(files) != 1:
        fail("{}: JSON argument {} must provide exactly one file, got {}".format(ctx.label, target.label, len(files)))
    return files[0]

def _bosatsu_json_impl(ctx):
    if len(ctx.attr.deps) != 1:
        fail("{}: deps must contain exactly one bosatsu_packages or bosatsu_import target".format(ctx.label))
    dep = ctx.attr.deps[0]
    args = bosatsu_tool_args(ctx, "render-json")
    if BosatsuPackagesInfo in dep:
        info = dep[BosatsuPackagesInfo]
        implementations = info.transitive_implementations
        roots = info.transitive_library_roots
        args.add("--root-bundle", info.implementation)
    else:
        info = dep[BosatsuLibraryInfo]
        implementations = depset()
        roots = depset([] if info.toolchain_core else [library_identity(info.name, info.version)])
        args.add("--root-library", "{}@{}".format(info.name, info.version))

    graph = write_implementation_graph(
        ctx,
        implementations = implementations,
        libraries = info.transitive_libraries,
        library_context = info.transitive_library_context,
        library_roots = roots,
        cores = info.transitive_cores,
    )
    args.add("--manifest", graph.manifest)
    args.add("--implementation-labels", graph.labels)
    args.add("--root-label", display_label(dep.label))
    args.add("--main", ctx.attr.main)
    json_inputs = [_single_file(ctx, target) for target in ctx.attr.json_args]
    batch = ctx.file.traverse_input
    if batch:
        if json_inputs:
            fail("{}: json_args and traverse_input are mutually exclusive".format(ctx.label))
        args.add("--traverse-input", batch)
        json_inputs.append(batch)
    else:
        args.add_all(json_inputs, before_each = "--json-arg")

    out = ctx.actions.declare_file(ctx.label.name + ".json")
    args.add("--out", out)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset(json_inputs, transitive = [graph.inputs]),
        outputs = [out],
        progress_message = "Rendering JSON for %{label}",
    )
    return [DefaultInfo(files = depset([out]))]

bosatsu_json = rule(
    implementation = _bosatsu_json_impl,
    doc = "Evaluates a compiled Bosatsu value or function on the compiler JVM and produces <name>.json.",
    attrs = {
        "json_args": attr.label_list(
            allow_files = True,
            doc = "One JSON file per positional argument, in call order.",
        ),
        "main": attr.string(
            mandatory = True,
            doc = "Package::binding to evaluate from the declared dependency.",
        ),
        "deps": attr.label_list(
            mandatory = True,
            providers = [[BosatsuPackagesInfo], [BosatsuLibraryInfo]],
            doc = "Exactly one compiled group containing the binding or verified Bosatsu library exporting it.",
        ),
        "traverse_input": attr.label(
            allow_single_file = True,
            doc = "An array or object of argument arrays to evaluate as a batch.",
        ),
    },
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)
