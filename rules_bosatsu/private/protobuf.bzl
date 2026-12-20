"""Generate and compile one Bosatsu package per logical proto import path."""

load("@protobuf//bazel/common:proto_common.bzl", "proto_common")
load("@protobuf//bazel/common:proto_info.bzl", "ProtoInfo")
load(":actions.bzl", "bosatsu_tool_args", "run_bosatsu_tool")
load(":packages.bzl", "compile_group", "group_outputs")
load(":providers.bzl", "BosatsuLibraryInfo", "BosatsuPackagesInfo")
load(":toolchain.bzl", "COMPILER_TOOLCHAIN_TYPE")

_ProtoGroups = provider(
    fields = {"groups": "Direct Bosatsu groups, forwarded through source-less proto_library aliases."},
)

def _protobuf_aspect_impl(target, ctx):
    proto = target[ProtoInfo]
    by_signature = {}
    for dep in ctx.rule.attr.deps:
        for group in dep[_ProtoGroups].groups:
            by_signature[group.signature] = group
    groups = by_signature.values()
    if not proto.direct_sources:
        return [_ProtoGroups(groups = groups)]

    name = ctx.label.name + ".bosatsu_proto"
    paths = sorted([proto_common.get_import_path(src) for src in proto.direct_sources])
    srcs = [ctx.actions.declare_file(name + "/" + path + ".bosatsu") for path in paths]
    args = bosatsu_tool_args(ctx, "generate-protobuf")
    args.add("--descriptor-set", proto.direct_descriptor_set)
    # Keep the depset intact. The worker ignores a repeated direct path.
    args.add_all(proto.transitive_descriptor_sets, before_each = "--dependency-descriptor-set")
    args.add_all(srcs, before_each = "--out")
    run_bosatsu_tool(
        ctx,
        args = args,
        inputs = proto.transitive_descriptor_sets,
        outputs = srcs,
        progress_message = "Generating Bosatsu from %{label}",
    )
    info = compile_group(
        ctx,
        name = name,
        srcs = srcs,
        groups = groups,
        libraries = [ctx.attr._core[BosatsuLibraryInfo]],
        exports = None,
    )
    return [_ProtoGroups(groups = [info])]

_protobuf_aspect = aspect(
    implementation = _protobuf_aspect_impl,
    attr_aspects = ["deps"],
    attrs = {
        "_core": attr.label(
            default = Label("@bosatsu_toolchains//:core"),
            providers = [BosatsuLibraryInfo],
        ),
    },
    required_providers = [ProtoInfo],
    provides = [_ProtoGroups],
    toolchains = [COMPILER_TOOLCHAIN_TYPE],
)

def _bosatsu_protobuf_impl(ctx):
    if len(ctx.attr.deps) != 1:
        fail("{}: deps must contain exactly one proto_library".format(ctx.label))
    dep = ctx.attr.deps[0]
    # Honor proto_library.allow_exports even though generation uses the
    # descriptor set and needs no additional protoc plugin toolchain.
    proto_common.check_collocated(
        ctx.label,
        dep[ProtoInfo],
        proto_common.ProtoLangToolchainInfo(allowlist_different_package = None),
    )
    groups = dep[_ProtoGroups].groups
    if len(groups) != 1:
        fail("{}: wrap each source-bearing proto_library separately".format(ctx.label))
    return group_outputs(groups[0])

bosatsu_protobuf = rule(
    implementation = _bosatsu_protobuf_impl,
    doc = """Compiles proto3 messages and codecs into a Bosatsu package group.

Use this target in deps and exports like bosatsu_packages. Dependencies of
the proto_library are generated once and shared by all consumers.
""",
    attrs = {
        "deps": attr.label_list(
            mandatory = True,
            providers = [ProtoInfo],
            aspects = [_protobuf_aspect],
            doc = "The single proto_library whose direct files this group supplies.",
        ),
    },
    provides = [BosatsuPackagesInfo],
)
