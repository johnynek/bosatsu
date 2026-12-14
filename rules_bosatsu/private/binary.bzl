"""The bosatsu_binary rule: build a native program from one compiled group."""

load(":native.bzl", "NATIVE_ATTRS", "NATIVE_TOOLCHAINS", "emit_c", "link_executable", "native_runfiles")
load(":providers.bzl", "BosatsuPackagesInfo")

def _bosatsu_binary_impl(ctx):
    info = ctx.attr.packages[BosatsuPackagesInfo]
    generated = emit_c(ctx, info, [
        "--main-packages",
        info.implementation,
        "--main-package",
        ctx.attr.main_package,
    ])
    executable = link_executable(ctx, generated)
    return [
        DefaultInfo(executable = executable, runfiles = native_runfiles(ctx)),
        OutputGroupInfo(bosatsu_c = depset([generated])),
    ]

bosatsu_binary = rule(
    implementation = _bosatsu_binary_impl,
    doc = """Builds a native program from the main package of one compiled group.

`tool emit-c --main-packages` selects the `Bosatsu/Prog::Main` value of
`main_package`, which must belong to the `packages` group, and emits C for
it and the values it reaches. The target C toolchain links that C with
`@bosatsu_toolchains//:runtime`, so the toolchain needs a release manifest.
`bazel run` runs the program and exits with the Int its Main returns. Main
receives the program's path, then `args`, then the arguments after `--`.

Emitting the program reads the implementations of every group the root
reaches and fails if two of them supply the same package, naming both
labels. Bosatsu/Prog comes from `@bosatsu_toolchains//:core` or from a
group compiling the release's own Prog.bosatsu, which emission checks
against the release manifest; a modified copy fails the build.
""",
    attrs = {
        "data": attr.label_list(
            allow_files = True,
            doc = "Files the program reads at run time, available in its runfiles.",
        ),
        "main_package": attr.string(
            doc = "The package in `packages` whose Bosatsu/Prog::Main value is the program, such as \"Demo/Main\".",
            mandatory = True,
        ),
        "packages": attr.label(
            doc = "The bosatsu_packages group that contains main_package.",
            mandatory = True,
            providers = [BosatsuPackagesInfo],
        ),
    } | NATIVE_ATTRS,
    executable = True,
    fragments = ["cpp"],
    toolchains = NATIVE_TOOLCHAINS,
)
