"""The bosatsu_packages rule: compile a group of Bosatsu sources."""

load(":actions.bzl", "bosatsu_compiler", "bosatsu_tool_args", "run_bosatsu_tool", "write_bosatsu_json")
load(":providers.bzl", "BosatsuLibraryInfo", "BosatsuPackagesInfo", "display_label", "public_interfaces")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _providers(targets):
    by_path = {}
    for target in targets:
        info = target[BosatsuPackagesInfo] if BosatsuPackagesInfo in target else target[BosatsuLibraryInfo]
        by_path[info.signature.path] = info
    return [by_path[path] for path in sorted(by_path)]

def _json_interface(entry):
    file, label = entry
    return json.encode({"label": label, "path": file.path})

def compile_group(ctx, *, name, srcs, groups, libraries, exports):
    """Compiles a group. Generated sources discover their exports at execution."""
    direct = sorted(groups + libraries, key = lambda info: info.signature.path)
    generated = exports == None
    exported = direct if generated else exports
    implementation = ctx.actions.declare_file(name + ".bosatsu_package")
    signature = ctx.actions.declare_file(name + ".bosatsig")
    interfaces = public_interfaces(direct)

    args = bosatsu_tool_args(ctx, "compile-packages")
    args.add_all(srcs, before_each = "--src")
    inputs = list(srcs)
    if direct:
        labels = ctx.actions.declare_file(name + ".interface_labels.json")
        write_bosatsu_json(
            ctx,
            labels,
            [('{"schema_version":1,"interfaces":[', interfaces.labels, _json_interface)],
            "]}",
        )
        # Protobuf public imports can reference a type in a forwarded
        # descriptor. Only protoc knows which imports the schema uses.
        candidates = interfaces.files if generated else [info.signature for info in direct]
        args.add_all(candidates, before_each = "--direct-interface")
        args.add("--interface-labels", labels)
        inputs.append(labels)
    if bosatsu_compiler(ctx).legacy_interfaces:
        if generated:
            fail("{}: bosatsu_protobuf requires a compiler with tool generate-protobuf".format(ctx.label))
        if exported:
            fail("{}: exports requires a compiler newer than 0.0.71".format(ctx.label))
    elif not generated:
        # Diamond paths can make a file both direct and inherited. The
        # compiler indexes each path once, giving the direct role priority.
        inherited = depset(transitive = [info.exported_interfaces.files for info in direct])
        args.add_all(inherited, before_each = "--implicit-interface")
        args.add_all([info.signature for info in exported], before_each = "--exported-interface")
        args.add("--check-exports")
    if not generated:
        args.add("--error-unused-interfaces")
    args.add("--packages-out", implementation)
    args.add("--sig-out", signature)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset(inputs, transitive = [interfaces.files]),
        outputs = [implementation, signature],
        progress_message = "Compiling Bosatsu group %{label}",
    )

    return BosatsuPackagesInfo(
        display_label = display_label(ctx.label),
        exported_interfaces = interfaces if generated else public_interfaces(exported),
        implementation = implementation,
        signature = signature,
        srcs = srcs,
        transitive_cores = depset(
            transitive = [library.transitive_cores for library in libraries] +
                         [group.transitive_cores for group in groups],
        ),
        transitive_implementations = depset(
            [implementation],
            transitive = [group.transitive_implementations for group in groups],
        ),
        transitive_libraries = depset(
            transitive = [library.transitive_libraries for library in libraries] +
                         [group.transitive_libraries for group in groups],
        ),
        transitive_library_context = depset(
            transitive = [library.transitive_library_context for library in libraries] +
                         [group.transitive_library_context for group in groups],
        ),
        transitive_library_roots = depset(
            transitive = [library.public_library_roots for library in libraries] +
                         [group.transitive_library_roots for group in groups],
        ),
    )

def group_outputs(info):
    """Expose the same package artifacts for handwritten and generated groups."""
    return [
        DefaultInfo(files = depset([info.signature, info.implementation])),
        info,
        OutputGroupInfo(
            bosatsu_implementation = depset([info.implementation]),
            bosatsu_signature = depset([info.signature]),
            bosatsu_sources = depset(info.srcs),
        ),
    ]

def _bosatsu_packages_impl(ctx):
    return group_outputs(compile_group(
        ctx,
        name = ctx.label.name,
        srcs = sorted(ctx.files.srcs, key = lambda f: f.path),
        groups = _providers([dep for dep in ctx.attr.deps if BosatsuPackagesInfo in dep]),
        libraries = _providers([dep for dep in ctx.attr.deps if BosatsuLibraryInfo in dep]),
        exports = _providers(ctx.attr.exports),
    ))

bosatsu_packages = rule(
    implementation = _bosatsu_packages_impl,
    doc = """Compiles a group of Bosatsu sources to one implementation bundle and one signature.

Each external import needs its provider in deps. Each external package in
a source exposes declaration needs its provider in exports, even if the
type was inferred. A provider can occur in both. The compiler follows
public signatures for inferred types without granting import permission.
Group-local packages and Bosatsu/Predef need no label.
""",
    attrs = {
        "deps": attr.label_list(
            doc = "Groups and libraries the sources import directly.",
            providers = [[BosatsuPackagesInfo], [BosatsuLibraryInfo]],
        ),
        "exports": attr.label_list(
            doc = "Groups and libraries named by the sources' exposes declarations.",
            providers = [[BosatsuPackagesInfo], [BosatsuLibraryInfo]],
        ),
        "srcs": attr.label_list(
            allow_empty = False,
            allow_files = [".bosatsu"],
            doc = "The group's Bosatsu sources.",
            mandatory = True,
        ),
    },
    provides = [BosatsuPackagesInfo],
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)
