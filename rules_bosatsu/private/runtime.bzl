"""Stands in for @bosatsu_toolchains//:runtime when no release manifest pins it."""

load("@rules_cc//cc/common:cc_info.bzl", "CcInfo")

def _bosatsu_missing_runtime_impl(ctx):
    fail(("{} needs a release manifest: the bosatsu.toolchain tag selects a compiler jar alone. " +
          "Set version, or release_manifest or release_manifest_path with manifest_sha256.").format(
        "@bosatsu_toolchains//:runtime",
    ))

bosatsu_missing_runtime = rule(
    implementation = _bosatsu_missing_runtime_impl,
    doc = "Stands in for :runtime when the toolchain has no release manifest; depending on it fails.",
    provides = [CcInfo],
)
