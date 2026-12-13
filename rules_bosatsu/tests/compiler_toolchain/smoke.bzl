"""Runs `compile-packages` through the compiler toolchain.

A stand-in for bosatsu_packages, which stage 2a adds. It exercises the
toolchain's launcher, params file and worker support on one source group.
"""

load("@rules_bosatsu//private:actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load("@rules_bosatsu//private:toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

def _compile_smoke_impl(ctx):
    bundle = ctx.actions.declare_file(ctx.label.name + ".bosatsu_package")
    signature = ctx.actions.declare_file(ctx.label.name + ".bosatsig")
    args = bosatsu_tool_args(ctx, "compile-packages")
    args.add("--error-unused-interfaces")
    args.add_all(ctx.files.srcs, before_each = "--src")
    args.add("--packages-out", bundle)
    args.add("--sig-out", signature)
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = depset(ctx.files.srcs),
        outputs = [bundle, signature],
        mnemonic = "BosatsuCompile",
        progress_message = "Compiling Bosatsu group %{label}",
    )
    return [DefaultInfo(files = depset([bundle, signature]))]

compile_smoke = rule(
    implementation = _compile_smoke_impl,
    attrs = {"srcs": attr.label_list(allow_empty = False, allow_files = [".bosatsu"], mandatory = True)},
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)
