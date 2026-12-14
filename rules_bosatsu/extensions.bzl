"""Module extensions that select the Bosatsu compiler and declare published libraries.

## bosatsu


```starlark
bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
bosatsu.toolchain(version = "0.0.71")
use_repo(bosatsu, "bosatsu_toolchains")
register_toolchains("@bosatsu_toolchains//:compiler")
```

The root module declares exactly one `toolchain` tag; tags in other modules
are ignored. The tag selects the compiler in one of three ways:

* `version` picks a release from the rules' catalog. The catalog pins the
  release manifest, and the manifest pins the jar. `release_manifest` and
  `compiler_jar` (or their `_path` forms) may supply pre-provisioned copies of
  those files, which must match the same pins.
* `compiler_jar` or `compiler_jar_path` with `compiler_sha256` selects a jar
  with no release manifest, which is enough for groups that use only Predef.
* `release_manifest` or `release_manifest_path` with `manifest_sha256`, plus a
  local jar, selects an unreleased toolchain handed off by an earlier CI step.

With a release manifest, `@bosatsu_toolchains//:core` provides the manifest's
core library. The catalog supplies its download location; `core_library` or
`core_library_path` supplies a local copy, which a local manifest requires.
The core library is fetched only when a group depends on that target.

Likewise `@bosatsu_toolchains//:runtime` is a `cc_library` holding the
manifest's C runtime archive, built with the BDWGC and libuv sources its
`deps.json` selects; `c_runtime_archive` or `c_runtime_archive_path` supplies
a local copy. The compiler jar checks the archive too, and
`@bosatsu_toolchains//:runtime_test` runs the archive's own test. Neither is
fetched until a target depends on it. The rules use whatever C toolchain the
build registers.

Any explicit `compiler_sha256` must equal the selected manifest's entry. Local
files must exist when repository resolution starts. Labels name files in the
workspace; `_path` attributes take absolute paths.

## bosatsu_imports

```starlark
imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")
imports.library(
    name = "common",
    version = "1.2.0",
    uris = ["https://releases.example.org/common-v1.2.0.bosatsu_lib"],
    sha256 = "<SHA-256 of Common 1.2.0>",
)
imports.library(
    name = "parser",
    version = "3.0.1",
    uris = ["https://releases.example.org/parser-v3.0.1.bosatsu_lib"],
    sha256 = "<SHA-256 of Parser 3.0.1>",
    exports = ["common"],
    deps = ["@bosatsu_toolchains//:core"],
)
use_repo(imports, "common", "parser")
```

Each `library` tag of the root module declares one published release, and
the extension creates the repository `name` for it. The repository downloads
the file from `uris` against `sha256` and defines `bosatsu_import` `:lib`,
whose `exports` and `deps` are the `:lib` targets of the named tags; the
entry `@bosatsu_toolchains//:core` stands for the toolchain's core library.
That target's build action reads the library and checks its name, version
and dependency edges; the extension reads no library. Tags in other modules
are ignored.
"""

load("//private:catalog.bzl", "RELEASES")
load("//private:manifest.bzl", "check_sha256")
load(
    "//private:repositories.bzl",
    "COMPILER_FILE",
    "MANIFEST_FILE",
    "bosatsu_c_runtime_repository",
    "bosatsu_compiler_repository",
    "bosatsu_core_repository",
    "bosatsu_import_repository",
    "bosatsu_manifest_repository",
    "bosatsu_toolchains_hub",
)

_toolchain = tag_class(
    doc = "Selects the Bosatsu compiler. Only the root module's tag is used.",
    attrs = {
        "c_runtime_archive": attr.label(doc = "A workspace file holding the manifest's C runtime archive."),
        "c_runtime_archive_path": attr.string(doc = "An absolute path to the manifest's C runtime archive."),
        "compiler_jar": attr.label(doc = "A workspace file holding the compiler deploy jar."),
        "compiler_jar_path": attr.string(doc = "An absolute path to the compiler deploy jar."),
        "compiler_sha256": attr.string(doc = "The jar's SHA-256 as 64 lowercase hex digits."),
        "core_library": attr.label(doc = "A workspace file holding the manifest's core library."),
        "core_library_path": attr.string(doc = "An absolute path to the manifest's core library."),
        "manifest_sha256": attr.string(doc = "The release manifest's SHA-256 as 64 lowercase hex digits."),
        "release_manifest": attr.label(doc = "A workspace file holding the release manifest."),
        "release_manifest_path": attr.string(doc = "An absolute path to the release manifest."),
        "version": attr.string(doc = "A release in the rules_bosatsu catalog, such as 0.0.71."),
    },
)

def _fail(message):
    fail("bosatsu.toolchain: " + message)

def _local(tag, label_attr, path_attr):
    label = getattr(tag, label_attr)
    path = getattr(tag, path_attr)
    if label and path:
        _fail("set {} or {}, not both".format(label_attr, path_attr))
    if path and not path.startswith("/"):
        _fail("{} must be an absolute path, got {}".format(path_attr, repr(path)))
    return label, path

def _pin(tag, attr_name):
    value = getattr(tag, attr_name)
    if not value:
        return ""
    return check_sha256(value, "bosatsu.toolchain: " + attr_name)

def _root_tag(mctx):
    tags = [tag for mod in mctx.modules if mod.is_root for tag in mod.tags.toolchain]
    if len(tags) != 1:
        _fail("the root module must declare exactly one bosatsu.toolchain tag, found {}".format(len(tags)))
    return tags[0]

def _bosatsu_impl(mctx):
    tag = _root_tag(mctx)
    manifest_label, manifest_path = _local(tag, "release_manifest", "release_manifest_path")
    jar_label, jar_path = _local(tag, "compiler_jar", "compiler_jar_path")
    core_label, core_path = _local(tag, "core_library", "core_library_path")
    runtime_label, runtime_path = _local(tag, "c_runtime_archive", "c_runtime_archive_path")
    local_manifest = manifest_label or manifest_path
    local_jar = jar_label or jar_path
    local_core = core_label or core_path
    local_runtime = runtime_label or runtime_path
    manifest_sha256 = _pin(tag, "manifest_sha256")
    compiler_sha256 = _pin(tag, "compiler_sha256")

    release = None
    if tag.version:
        release = RELEASES.get(tag.version)
        if release == None:
            _fail("unknown version {}; this rules_bosatsu knows {}".format(
                repr(tag.version),
                ", ".join(sorted(RELEASES.keys())),
            ))
        if manifest_sha256 and manifest_sha256 != release["manifest_sha256"]:
            _fail("manifest_sha256 {} disagrees with the catalog, which pins version {} to {}".format(
                manifest_sha256,
                tag.version,
                release["manifest_sha256"],
            ))
        manifest_sha256 = release["manifest_sha256"]
    elif local_manifest:
        if not manifest_sha256:
            _fail("a local release manifest needs manifest_sha256")
        if not local_jar:
            _fail("a local release manifest needs compiler_jar or compiler_jar_path; its URIs are descriptive and are never fetched")
    elif manifest_sha256:
        _fail("manifest_sha256 needs version, release_manifest or release_manifest_path")
    elif not local_jar:
        _fail("set version to use a catalog release, or compiler_jar or compiler_jar_path with compiler_sha256")
    elif not compiler_sha256:
        _fail("compiler_jar needs compiler_sha256 when no release manifest is selected")

    has_manifest = release != None or bool(local_manifest)
    for attr_name, local in (("core_library", local_core), ("c_runtime_archive", local_runtime)):
        if local and not has_manifest:
            _fail("{} needs a release manifest to pin it; set version, release_manifest or release_manifest_path".format(attr_name))
    if has_manifest:
        bosatsu_manifest_repository(
            name = "bosatsu_toolchain_manifest",
            local_label = manifest_label,
            local_path = manifest_path,
            sha256 = manifest_sha256,
            urls = [] if local_manifest else release["manifest_urls"],
        )
    bosatsu_compiler_repository(
        name = "bosatsu_compiler",
        local_label = jar_label,
        local_path = jar_path,
        manifest = "@bosatsu_toolchain_manifest//:" + MANIFEST_FILE if has_manifest else None,
        sha256 = compiler_sha256,
        urls = [] if local_jar else release["compiler_urls"],
    )
    if has_manifest:
        # Report a malformed manifest entry against the file the tag named,
        # not this extension's copy of it.
        manifest_source = manifest_path or (str(manifest_label) if manifest_label else release["manifest_urls"][0])
        bosatsu_core_repository(
            name = "bosatsu_core",
            local_label = core_label,
            local_path = core_path,
            manifest = "@bosatsu_toolchain_manifest//:" + MANIFEST_FILE,
            manifest_source = manifest_source,
            urls = [] if local_core or release == None else release["core_urls"],
        )
        bosatsu_c_runtime_repository(
            name = "bosatsu_c_runtime",
            compiler_jar = "@bosatsu_compiler//:" + COMPILER_FILE,
            local_label = runtime_label,
            local_path = runtime_path,
            manifest = "@bosatsu_toolchain_manifest//:" + MANIFEST_FILE,
            manifest_source = manifest_source,
            urls = [] if local_runtime or release == None else release["c_runtime_urls"],
        )
    bosatsu_toolchains_hub(name = "bosatsu_toolchains", has_manifest = has_manifest)

bosatsu = module_extension(
    implementation = _bosatsu_impl,
    tag_classes = {"toolchain": _toolchain},
    doc = "Selects, downloads and verifies the Bosatsu compiler toolchain.",
)

_library = tag_class(
    doc = "Declares one published Bosatsu library release. Only the root module's tags are used.",
    attrs = {
        "deps": attr.string_list(
            doc = "The releases behind the library's private dependency edges: names of other library tags, or @bosatsu_toolchains//:core.",
        ),
        "exports": attr.string_list(
            doc = "The releases behind its public dependency edges, including legacy unused-transitive-public ones: names of other library tags, or @bosatsu_toolchains//:core.",
        ),
        "library_name": attr.string(doc = "The Bosatsu library name the file carries. Defaults to name."),
        "name": attr.string(doc = "The repository to create, which defines :lib.", mandatory = True),
        "sha256": attr.string(doc = "The file's SHA-256 as 64 lowercase hex digits.", mandatory = True),
        "uris": attr.string_list(doc = "Where to download the file.", mandatory = True),
        "version": attr.string(doc = "The version the file carries, such as 1.2.0.", mandatory = True),
    },
)

# An edge to the toolchain's core library, which no library tag declares.
_CORE = "@bosatsu_toolchains//:core"

def _import_fail(name, message):
    fail("bosatsu_imports.library {}: {}".format(repr(name), message))

def _edge_labels(tag, attr_name, names):
    labels = []
    for entry in getattr(tag, attr_name):
        if entry == _CORE:
            labels.append(_CORE)
        elif entry in names:
            labels.append("@{}//:lib".format(entry))
        else:
            _import_fail(tag.name, "{} entry {} names no library tag and is not {}".format(attr_name, repr(entry), _CORE))
    return labels

def _bosatsu_imports_impl(mctx):
    tags = [tag for mod in mctx.modules if mod.is_root for tag in mod.tags.library]
    names = {}
    for tag in tags:
        if tag.name in names:
            _import_fail(tag.name, "the name is declared twice")
        names[tag.name] = True
    for tag in tags:
        if not tag.version:
            _import_fail(tag.name, "version must be nonempty")
        if not tag.uris:
            _import_fail(tag.name, "uris must be nonempty")
        bosatsu_import_repository(
            name = tag.name,
            deps = _edge_labels(tag, "deps", names),
            exports = _edge_labels(tag, "exports", names),
            library_name = tag.library_name or tag.name,
            sha256 = check_sha256(tag.sha256, "bosatsu_imports.library {}: sha256".format(repr(tag.name))),
            urls = tag.uris,
            version = tag.version,
        )

    # Every repository follows from the tags alone, so the lockfile records
    # nothing, and each is the root module's direct dependency, so
    # `bazel mod tidy` keeps use_repo complete.
    return mctx.extension_metadata(
        reproducible = True,
        root_module_direct_deps = "all",
        root_module_direct_dev_deps = [],
    )

bosatsu_imports = module_extension(
    implementation = _bosatsu_imports_impl,
    tag_classes = {"library": _library},
    doc = "Declares published Bosatsu libraries, each a bosatsu_import over a file downloaded against its pin.",
)
