"""The bosatsu_test rule: run the tests in one compiled group."""

load(":native.bzl", "NATIVE_ATTRS", "NATIVE_TOOLCHAINS", "emit_c", "link_executable", "native_runfiles")
load(":providers.bzl", "BosatsuPackagesInfo")

def _bosatsu_test_impl(ctx):
    info = ctx.attr.packages[BosatsuPackagesInfo]
    generated = emit_c(ctx, info, ["--test-packages", info.implementation])
    executable = link_executable(ctx, generated)
    return [
        DefaultInfo(executable = executable, runfiles = native_runfiles(ctx)),
        OutputGroupInfo(bosatsu_c = depset([generated])),
    ]

bosatsu_test = rule(
    implementation = _bosatsu_test_impl,
    doc = """Runs the tests in one compiled group as a native test.

`tool emit-c --test-packages` selects each package's last test entry in the
group's implementation, including private ones, and emits a C runner. The
target C toolchain links it with `@bosatsu_toolchains//:runtime`, so the
toolchain needs a release manifest. Building the runner fails if no package
in the group has a test entry; tests in dependency groups run under their
own `bosatsu_test` targets. Emitting the runner reads the implementations of
every group the root reaches and fails if two of them supply the same
package, naming both labels.
""",
    attrs = {
        "data": attr.label_list(
            allow_files = True,
            doc = "Files the test reads at run time, available in its runfiles.",
        ),
        "packages": attr.label(
            doc = "The bosatsu_packages group whose tests to run.",
            mandatory = True,
            providers = [BosatsuPackagesInfo],
        ),
    } | NATIVE_ATTRS,
    fragments = ["cpp"],
    test = True,
    toolchains = NATIVE_TOOLCHAINS,
)
