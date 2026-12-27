"""Providers shared by Bosatsu package groups and libraries."""

load(":actions.bzl", "write_bosatsu_json")

BosatsuPackagesInfo = provider(
    doc = "A compiled group of Bosatsu sources, handwritten or generated.",
    fields = {
        "exported_interfaces": "Public signature files and labels reachable through exports alone, as parallel depsets.",
        "display_label": "string: the group's label as diagnostics print it.",
        "implementation": "File: the typed implementations of the group's packages (.bosatsu_package).",
        "signature": "File: the group's public package interfaces with their exposures (.bosatsig).",
        "srcs": "list of Files: the group's own sources.",
        "transitive_cores": "depset of Files: the toolchain core library, if this group or a library it reaches depends on it.",
        "transitive_implementations": "depset of Files: this group's implementation and those of the groups it reaches without crossing a library edge.",
        "transitive_libraries": "depset of Files: every library those groups depend on, with the libraries those reach through their exports and deps.",
        "transitive_library_context": "depset of structs: one dependency-context entry for each file in transitive_libraries.",
        "transitive_library_roots": "depset of strings: the JSON identities of libraries visible to the groups through imports and public edges, except the toolchain core.",
    },
)

BosatsuLibraryInfo = provider(
    doc = "A verified Bosatsu library: the toolchain's core library or a `bosatsu_import`.",
    fields = {
        "exported_interfaces": "Public signature files and labels reachable through exports alone, as parallel depsets.",
        "display_label": "string: the library's label as diagnostics print it.",
        "exposures": "File: per-package exposure index JSON from `tool inspect-library`.",
        "library": "File: the verified library artifact (.bosatsu_lib).",
        "name": "string: the Bosatsu library name.",
        "public_library_roots": "depset of JSON identities for this library and its public closure, excluding the toolchain core.",
        "sha256": "string: the SHA-256 of `library`, as 64 lowercase hex digits.",
        "signature": "File: the library's exported package interfaces (.bosatsig).",
        "toolchain_core": "bool: whether this is the toolchain's core library, whose externals the C runtime implements.",
        "transitive_cores": "depset of Files: the toolchain core library, if this is it or its closure reaches it.",
        "transitive_libraries": "depset of Files: this library and every library its exports and deps reach.",
        "transitive_library_context": "depset of structs: one dependency-context entry for each file in transitive_libraries.",
        "version": "string: the library version.",
    },
)

def public_interfaces(providers):
    """Collects signatures and diagnostic labels, following only public edges.

    Keep the two depsets shared until execution. A signature reached through
    aliases or a diamond always has its defining provider's display label.
    Retain (File, label) pairs so path mapping can also update the label map.
    """
    return struct(
        files = depset(
            [info.signature for info in providers],
            transitive = [info.exported_interfaces.files for info in providers],
        ),
        labels = depset(
            [(info.signature, info.display_label) for info in providers],
            transitive = [info.exported_interfaces.labels for info in providers],
        ),
    )

def display_label(label):
    """Renders a label the way a user writes it: //pkg:name in the main repository."""
    if label.repo_name:
        return str(label)
    return "//{}:{}".format(label.package, label.name)

def library_context_entry(library, name, version, sha256, stands_in_for):
    """The `tool inspect-library` dependency-context entry for one library file.

    The entry pins the file by its SHA-256. A library reached along several
    paths yields the same struct, so depsets of entries hold it once.

    `stands_in_for` lists the older versions of the same major version whose
    recorded edges this release answers. They are sorted, so the entry and
    the context file written from it do not depend on the order a caller
    listed them in.
    """
    return struct(
        library = library,
        name = name,
        sha256 = sha256,
        stands_in_for = tuple(sorted(stands_in_for)),
        version = version,
    )

def _json_library(entry):
    fields = {
        "hashes": ["sha256:" + entry.sha256],
        "name": entry.name,
        "path": entry.library.path,
        "version": entry.version,
    }

    # Left out when empty, so a build with no stand-ins writes the same bytes
    # as before and a compiler that predates the field still reads them.
    if entry.stands_in_for:
        fields["stands_in_for"] = list(entry.stands_in_for)
    return json.encode(fields)

def library_identity(name, version):
    """The JSON identity of a library, as `tool emit-c` reads `library_roots`."""
    return json.encode({"name": name, "version": version})

def write_dependency_context(ctx, output, entries):
    """Writes a version 1 dependency context holding the entries, expanded at execution.

    Args:
      ctx: the rule context.
      output: the file to write.
      entries: a depset of structs from library_context_entry.
    """
    write_bosatsu_json(
        ctx,
        output,
        [('{"schema_version":1,"libraries":[', entries, _json_library)],
        "]}",
    )
