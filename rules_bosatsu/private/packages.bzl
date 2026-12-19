"""The bosatsu_packages rule: compile a group of Bosatsu sources."""

load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool", "write_bosatsu_json")
load(":providers.bzl", "BosatsuLibraryInfo", "BosatsuPackagesInfo", "display_label", "library_identity")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _direct_interfaces(deps):
    """Returns (signature File, label string) per distinct signature, sorted by path.

    Aliases and repeated labels can reach the same signature; the label map
    must name each file once.
    """
    by_path = {}
    for dep in deps:
        info = dep[BosatsuPackagesInfo] if BosatsuPackagesInfo in dep else dep[BosatsuLibraryInfo]
        if info.signature.path not in by_path:
            by_path[info.signature.path] = (info.signature, info.display_label)
    return [by_path[path] for path in sorted(by_path)]

def _json_interface(entry):
    file, label = entry
    return json.encode({"label": label, "path": file.path})

def _bosatsu_packages_impl(ctx):
    name = ctx.label.name
    srcs = sorted(ctx.files.srcs, key = lambda f: f.path)
    implementation = ctx.actions.declare_file(name + ".bosatsu_package")
    signature = ctx.actions.declare_file(name + ".bosatsig")
    interfaces = _direct_interfaces(ctx.attr.deps)

    args = bosatsu_tool_args(ctx, "compile-packages")
    args.add_all(srcs, before_each = "--src")
    inputs = list(srcs)
    if interfaces:
        # The label map only adds provenance to diagnostics; it names exactly
        # the declared signatures and adds no files to the action.
        labels = ctx.actions.declare_file(name + ".interface_labels.json")
        write_bosatsu_json(
            ctx,
            labels,
            [('{"schema_version":1,"interfaces":[', interfaces, _json_interface)],
            "]}",
        )
        args.add_all([file for file, _ in interfaces], before_each = "--direct-interface")
        args.add("--interface-labels", labels)
        inputs.extend([file for file, _ in interfaces])
        inputs.append(labels)
    args.add("--error-unused-interfaces")
    args.add("--packages-out", implementation)
    args.add("--sig-out", signature)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset(inputs),
        outputs = [implementation, signature],
        progress_message = "Compiling Bosatsu group %{label}",
    )

    groups = [dep[BosatsuPackagesInfo] for dep in ctx.attr.deps if BosatsuPackagesInfo in dep]
    libraries = [dep[BosatsuLibraryInfo] for dep in ctx.attr.deps if BosatsuLibraryInfo in dep]
    return [
        DefaultInfo(files = depset([signature, implementation])),
        BosatsuPackagesInfo(
            display_label = display_label(ctx.label),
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
            # Emission binds the groups' imports to these libraries. The
            # toolchain core is bound through its own manifest field.
            transitive_library_roots = depset(
                [library_identity(library.name, library.version) for library in libraries if not library.toolchain_core],
                transitive = [group.transitive_library_roots for group in groups],
            ),
        ),
        OutputGroupInfo(
            bosatsu_implementation = depset([implementation]),
            bosatsu_signature = depset([signature]),
        ),
    ]

bosatsu_packages = rule(
    implementation = _bosatsu_packages_impl,
    doc = """Compiles a group of Bosatsu sources to one implementation bundle and one signature.

Source headers name the packages; Bosatsu/Predef is implicit. `deps` must
supply exactly the interfaces the group needs: the providers of every package
its sources import, plus every package those providers expose, transitively.
A missing provider fails the build with its import route; an unused one
fails with its file and label.
Dependent groups compile against the signature alone.
""",
    attrs = {
        "deps": attr.label_list(
            doc = "Groups and libraries that provide the packages the sources import or that those packages expose.",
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
