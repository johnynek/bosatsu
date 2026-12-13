"""Projects a verified library to the files a dependent compile reads."""

load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":providers.bzl", "BosatsuLibraryInfo")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _bosatsu_toolchain_core_impl(ctx):
    library = ctx.file.library

    # The core library declares no dependencies, so its dependency context
    # is empty. inspect-library still authenticates the artifact against the
    # expected name, version and digest before projecting anything.
    context = ctx.actions.declare_file(ctx.label.name + ".dependency_context.json")
    ctx.actions.write(context, json.encode({"libraries": [], "schema_version": 1}))
    signature = ctx.actions.declare_file(ctx.label.name + ".bosatsig")
    exposures = ctx.actions.declare_file(ctx.label.name + ".exposures.json")

    args = bosatsu_tool_args(ctx, "inspect-library")
    args.add("--input", library)
    args.add("--expected-name", ctx.attr.library_name)
    args.add("--expected-version", ctx.attr.version)
    args.add("--expected-hash", "sha256:" + ctx.attr.sha256)
    args.add("--dependency-context", context)
    args.add("--sig-out", signature)
    args.add("--exposures-out", exposures)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset([library, context]),
        outputs = [signature, exposures],
        mnemonic = "BosatsuInspectLibrary",
        progress_message = "Projecting the interface of Bosatsu library %{label}",
    )
    return [
        DefaultInfo(files = depset([signature])),
        BosatsuLibraryInfo(
            display_label = ctx.attr.display_label,
            exposures = exposures,
            library = library,
            name = ctx.attr.library_name,
            signature = signature,
            version = ctx.attr.version,
        ),
    ]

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
