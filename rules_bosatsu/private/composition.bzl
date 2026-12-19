"""Declared implementation graphs shared by native emission and JSON evaluation."""

load(":actions.bzl", "bosatsu_compiler")
load(":providers.bzl", "display_label", "write_dependency_context")

def _json_path(file):
    return json.encode(file.path)

def _json_attribution(file):
    # Each implementation is the output of the group that compiled it.
    return json.encode({"label": display_label(file.owner), "path": file.path})

def _write_joined(ctx, output, segments, suffix):
    """Writes each (text, values, map_each) segment's text and its values joined by commas, then suffix.

    The values expand at execution; map_each may be None for strings.
    """
    content = ctx.actions.args()
    content.set_param_file_format("multiline")
    for text, values, map_each in segments:
        content.add(text)
        content.add_joined(values, join_with = ",", map_each = map_each, omit_if_empty = False)
    content.add(suffix)
    ctx.actions.write(output, content)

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
    fields = {
        "dependency_context": context.path,
        "externals": [],
        "scope_maps": [],
    }
    if release != None:
        fields["toolchain_manifest"] = release.path
        inputs.append(release)
    if core_files:
        fields["core_library"] = core_files[0].path
        inputs.append(core_files[0])

    _write_joined(
        ctx,
        manifest,
        [
            ('{"schema_version":2,"kind":"mixed","packages":[', implementations, _json_path),
            ('],"library_roots":[', library_roots, None),
        ],
        "]," + json.encode(fields)[1:],
    )
    _write_joined(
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
