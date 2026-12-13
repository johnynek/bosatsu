"""Module extension that selects and verifies the Bosatsu compiler.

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

Any explicit `compiler_sha256` must equal the selected manifest's entry. Local
files must exist when repository resolution starts. Labels name files in the
workspace; `_path` attributes take absolute paths.
"""

load("//private:catalog.bzl", "RELEASES")
load("//private:manifest.bzl", "check_sha256")
load(
    "//private:repositories.bzl",
    "MANIFEST_FILE",
    "bosatsu_compiler_repository",
    "bosatsu_core_repository",
    "bosatsu_manifest_repository",
    "bosatsu_toolchains_hub",
)

_toolchain = tag_class(
    doc = "Selects the Bosatsu compiler. Only the root module's tag is used.",
    attrs = {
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
    local_manifest = manifest_label or manifest_path
    local_jar = jar_label or jar_path
    local_core = core_label or core_path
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
    if local_core and not has_manifest:
        _fail("core_library needs a release manifest to pin it; set version, release_manifest or release_manifest_path")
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
        bosatsu_core_repository(
            name = "bosatsu_core",
            local_label = core_label,
            local_path = core_path,
            manifest = "@bosatsu_toolchain_manifest//:" + MANIFEST_FILE,
            # Report a malformed core entry against the file the tag named,
            # not this extension's copy of it.
            manifest_source = manifest_path or (str(manifest_label) if manifest_label else release["manifest_urls"][0]),
            urls = [] if local_core or release == None else release["core_urls"],
        )
    bosatsu_toolchains_hub(name = "bosatsu_toolchains", has_manifest = has_manifest)

bosatsu = module_extension(
    implementation = _bosatsu_impl,
    tag_classes = {"toolchain": _toolchain},
    doc = "Selects, downloads and verifies the Bosatsu compiler toolchain.",
)
