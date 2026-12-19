"""Declared implementation graphs shared by native emission and JSON evaluation."""

load(":actions.bzl", "bosatsu_compiler", "write_bosatsu_json")
load(":providers.bzl", "display_label", "write_dependency_context")

def _json_path(file):
    return json.encode(file.path)

def _json_attribution(file):
    # Each implementation is the output of the group that compiled it.
    return json.encode({"label": display_label(file.owner), "path": file.path})

def write_implementation_graph(ctx, *, implementations, libraries, library_context, library_roots, cores,
                               require_release_manifest = False):
    """Writes the graph and label map for one composition action."""
    name = ctx.label.name
    core_files = cores.to_list()
    if len(core_files) > 1:
        fail("{} reaches more than one toolchain core: {}".format(ctx.label, core_files))

    release = bosatsu_compiler(ctx).release_manifest
    if release == None and (require_release_manifest or core_files):
        fail("{} needs a compiler toolchain with a release manifest".format(ctx.label))

    manifest = ctx.actions.declare_file(name + ".runtime.json")
    labels = ctx.actions.declare_file(name + ".implementation_labels.json")
    context = ctx.actions.declare_file(name + ".dependency_context.json")
    write_dependency_context(ctx, context, library_context)
    inputs = [manifest, labels, context]
    segments = [
        ('{"schema_version":2,"kind":"mixed","packages":[', implementations, _json_path),
        ('],"library_roots":[', library_roots, None),
        ('],"dependency_context":', [context], _json_path),
    ]
    if release != None:
        segments.append((',"toolchain_manifest":', [release], _json_path))
        inputs.append(release)
    if core_files:
        segments.append((',"core_library":', core_files, _json_path))
        inputs.append(core_files[0])

    write_bosatsu_json(ctx, manifest, segments, ',"externals":[],"scope_maps":[]}')
    write_bosatsu_json(
        ctx,
        labels,
        [('{"schema_version":1,"implementations":[', implementations, _json_attribution)],
        "]}",
    )
    return struct(
        manifest = manifest,
        labels = labels,
        inputs = depset(inputs, transitive = [implementations, libraries]),
    )
