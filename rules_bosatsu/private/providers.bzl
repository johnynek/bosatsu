"""Providers shared by Bosatsu package groups and libraries."""

BosatsuPackagesInfo = provider(
    doc = "A compiled group of Bosatsu sources, from `bosatsu_packages`.",
    fields = {
        "display_label": "string: the group's label as diagnostics print it.",
        "implementation": "File: the typed implementations of the group's packages (.bosatsu_package).",
        "signature": "File: the group's public package interfaces with their exposures (.bosatsig). Dependent compiles read only this file.",
        "srcs": "list of Files: the group's own sources.",
        "transitive_implementations": "depset of Files: this group's implementation and those of the groups it reaches without crossing a library edge.",
        "transitive_libraries": "depset of Files: the verified library artifacts consumed along those group edges.",
    },
)

BosatsuLibraryInfo = provider(
    doc = "A verified Bosatsu library, such as the toolchain's core library.",
    fields = {
        "display_label": "string: the library's label as diagnostics print it.",
        "exposures": "File: per-package exposure index JSON from `tool inspect-library`.",
        "library": "File: the verified library artifact (.bosatsu_lib).",
        "name": "string: the Bosatsu library name.",
        "signature": "File: the library's exported package interfaces (.bosatsig).",
        "version": "string: the library version.",
    },
)

def display_label(label):
    """Renders a label the way a user writes it: //pkg:name in the main repository."""
    if label.repo_name:
        return str(label)
    return "//{}:{}".format(label.package, label.name)
