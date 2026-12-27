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

### A lock

```starlark
imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")
imports.lock(file = "//:bosatsu_lock.json")
imports.dep(
    name = "parser",
    version = "3.0.1",
    uris = ["https://releases.example.org/parser-v3.0.1.bosatsu_lib"],
)
imports.dep(
    name = "common",
    version = "1.2.0",
    uris = ["https://releases.example.org/common-v1.2.0.bosatsu_lib"],
    sha256 = "<SHA-256 of Common 1.2.0>",
)
use_repo(imports, "bosatsu_deps")
```

`dep` tags list the libraries the root module wants, without their
dependencies. `bazel run @bosatsu_deps//:pin` runs the toolchain's
`tool lock`, which follows the edges each release records and writes the
`lock` file: one release for every library name and major version reached,
with its download locations, SHA-256, and public and private edges. A hash
on a `dep` tag is optional; without one the first pin records the hash of
the file it downloaded, and later pins require that hash. Arguments after
`--` go to the tool: `--check` writes nothing and fails unless the file is
already the lock, and `--cas_dir DIR` keeps downloads between runs.

Each wanted library is `@bosatsu_deps//:<name>_<major version>`, such as
`@bosatsu_deps//:parser_3`. Only wanted libraries have a target there: to
import from a library that is only a dependency, add a `dep` tag for it. A
build downloads a release only when a target reaches it, against the
SHA-256 in the lock, and each release's build action checks its edges
against the lock's. A release that depends on the core library gets
`@bosatsu_deps//:core`: the toolchain's core library, which the lock records
and a build never downloads. That target fails, and so does every target
that reaches it, when the toolchain supplies another core library than the
one the lock recorded.

While the lock is missing, or was made for other `dep` tags, or the
toolchain gained or lost its core library, the wanted targets fail with the
command to run, and `:pin` still works. A file that is not a lock is never
replaced: delete it first. The extension reads only the lock file.
"""

load("//private:catalog.bzl", "RELEASES")
load("//private:manifest.bzl", "check_sha256", "is_sha256_hex")
load(
    "//private:repositories.bzl",
    "COMPILER_FILE",
    "MANIFEST_FILE",
    "bosatsu_c_runtime_repository",
    "bosatsu_compiler_repository",
    "bosatsu_core_repository",
    "bosatsu_import_repository",
    "bosatsu_lock_hub",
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

_lock = tag_class(
    doc = "Names the lock file that `bazel run @bosatsu_deps//:pin` writes for the dep tags. Only the root module's tag is used.",
    attrs = {
        "file": attr.label(
            doc = "The lock file in the root module, such as //:bosatsu_lock.json. Its package must exist; the file need not.",
            mandatory = True,
        ),
    },
)

_dep = tag_class(
    doc = "Declares one library the root module wants. The lock selects its dependencies. Only the root module's tags are used.",
    attrs = {
        "blake3": attr.string(doc = "The file's BLAKE3 as 64 lowercase hex digits. Optional."),
        "name": attr.string(doc = "The Bosatsu library name.", mandatory = True),
        "sha256": attr.string(doc = "The file's SHA-256 as 64 lowercase hex digits. Optional: without a hash, the lock records the one the first pin found."),
        "uris": attr.string_list(doc = "Where to download the file.", mandatory = True),
        "version": attr.string(doc = "The version wanted, such as 1.2.0.", mandatory = True),
    },
)

_LOCK_HUB = "bosatsu_deps"

# What a missing or out-of-date lock asks for.
_PIN = "bazel run @{}//:pin".format(_LOCK_HUB)
_PIN_WRITES = "run `{}` to write the lock".format(_PIN)

# The characters of a lock key that can be part of a repository name.
_REPOSITORY_CHARACTERS = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_.-"

def _dep_fail(name, message):
    fail("bosatsu_imports.dep {}: {}".format(repr(name), message))

def _locked_repository(key):
    """The repository of one release of the lock, or None if its key cannot name one."""
    for character in key.elems():
        if character not in _REPOSITORY_CHARACTERS:
            return None
    return "{}__{}".format(_LOCK_HUB, key)

def _wanted_libraries(tags):
    """The dep tags by lock key, each as `tool lock` reads and records it."""
    wanted = {}
    for tag in tags:
        major = tag.version.split(".")[0]
        if not major.isdigit():
            _dep_fail(tag.name, "version must start with a major version number, as 1.2.0 does, got {}".format(repr(tag.version)))
        if not tag.uris:
            _dep_fail(tag.name, "uris must be nonempty")
        key = "{}_{}".format(tag.name, major)
        if not tag.name or _locked_repository(key) == None:
            _dep_fail(tag.name, "the name must be nonempty and hold only letters, digits, '.', '-' and '_', so it can name a repository")
        if key in wanted:
            _dep_fail(tag.name, "versions {} and {} are both wanted; one release is selected for each major version, so keep the newer".format(
                wanted[key]["version"],
                tag.version,
            ))
        hashes = []
        for algorithm in ("blake3", "sha256"):
            value = getattr(tag, algorithm)
            if value:
                hashes.append("{}:{}".format(algorithm, check_sha256(value, "bosatsu_imports.dep {}: {}".format(repr(tag.name), algorithm))))
        wanted[key] = {"hashes": hashes, "name": tag.name, "uris": tag.uris, "version": tag.version}
    return wanted

def _is_strings(value):
    return type(value) == "list" and all([type(item) == "string" for item in value])

def _locked_release(key, entry):
    """One release of the lock as bosatsu_import_repository attributes, or None if it is not one."""
    if type(entry) != "dict":
        return None
    stand_ins = entry.get("stands_in_for")
    if type(stand_ins) != "list" or not all([type(item) == "dict" and type(item.get("version")) == "string" for item in stand_ins]):
        return None
    if not all([type(entry.get(field)) == "string" for field in ("name", "version")]) or not is_sha256_hex(entry.get("sha256")):
        return None
    if not all([_is_strings(entry.get(field)) for field in ("uris", "exports", "deps")]) or not entry["uris"]:
        return None
    return struct(
        deps = entry["deps"],
        exports = entry["exports"],
        library_name = entry["name"],
        repository = _locked_repository(key),
        sha256 = entry["sha256"],
        stands_in_for = [item["version"] for item in stand_ins],
        urls = entry["uris"],
        version = entry["version"],
    )

def _keys(keys):
    return ", ".join(sorted(keys))

def _read_lock(content, wanted, lock):
    """Reads the lock file's text against the wanted libraries.

    Returns:
      A struct of `stale`, which says why the lock cannot be used and what
      to do about it, or is empty, and, when it can, `releases`, a dict from
      lock key to the attributes of its repository, and `core`, the lock's
      core library entry or None.
    """
    not_a_lock = struct(stale = "{} is not a lock that `tool lock` wrote: delete it, then run `{}`".format(lock, _PIN))
    if content == None:
        return struct(stale = "{} does not exist; {}".format(lock, _PIN_WRITES))
    decoded = json.decode(content, default = None)
    if type(decoded) != "dict" or decoded.get("schema_version") != 1:
        return not_a_lock
    if type(decoded.get("wanted")) != "dict" or type(decoded.get("libraries")) != "dict":
        return not_a_lock
    if decoded["wanted"] != wanted:
        changes = [
            ("added", [key for key in wanted if key not in decoded["wanted"]]),
            ("removed", [key for key in decoded["wanted"] if key not in wanted]),
            ("changed", [key for key in wanted if key in decoded["wanted"] and decoded["wanted"][key] != wanted[key]]),
        ]
        return struct(stale = "{} was made for other bosatsu_imports.dep tags ({}); {}".format(
            lock,
            "; ".join(["{}: {}".format(what, _keys(keys)) for what, keys in changes if keys]),
            _PIN_WRITES,
        ))
    core = decoded.get("core")
    if core != None:
        stand_ins = core.get("stands_in_for") if type(core) == "dict" else None
        if (type(stand_ins) != "list" or
            not all([type(item) == "dict" and type(item.get("version")) == "string" for item in stand_ins]) or
            not all([type(core.get(field)) == "string" for field in ("key", "name", "version", "sha256")])):
            return not_a_lock
    releases = {}
    for key, entry in decoded["libraries"].items():
        release = _locked_release(key, entry)
        if release == None:
            return not_a_lock
        if release.repository == None:
            return struct(stale = ("{} selects {}, whose name cannot be part of a repository name: " +
                                   "only letters, digits, '.', '-' and '_' can, so these rules cannot " +
                                   "use this lock").format(lock, repr(key)))
        releases[key] = release
    for key, release in releases.items():
        for edge in release.exports + release.deps:
            if edge not in releases and (core == None or edge != core["key"]):
                return not_a_lock
    if [key for key in wanted if key not in releases]:
        return not_a_lock
    return struct(core = core, releases = releases, stale = "")

def _locked_edges(keys, releases):
    """The labels behind a release's edges; a key that is no release is the lock's core library."""
    return [
        "@{}//:lib".format(releases[key].repository) if key in releases else "@{}//:core".format(_LOCK_HUB)
        for key in keys
    ]

def _locked_imports(mctx, names):
    """Declares the repositories of the lock tag; returns whether there is one.

    Args:
      mctx: the module extension context.
      names: the repositories the library tags declare, which the lock's
        cannot reuse.
    """
    locks = [tag for mod in mctx.modules if mod.is_root for tag in mod.tags.lock]
    deps = [tag for mod in mctx.modules if mod.is_root for tag in mod.tags.dep]
    if not locks:
        if deps:
            _dep_fail(deps[0].name, "dep tags need a bosatsu_imports.lock tag that names their lock file")
        return False
    if len(locks) > 1:
        fail("bosatsu_imports.lock: the root module declares {} lock tags; one lock holds every dep tag".format(len(locks)))
    label = locks[0].file
    if label.repo_name:
        fail("bosatsu_imports.lock: file must be in the root module, where `bazel run @{}//:pin` writes it, got {}".format(_LOCK_HUB, label))
    for name in names:
        if name == _LOCK_HUB or name.startswith(_LOCK_HUB + "__"):
            _import_fail(name, "the name belongs to the lock's repositories; pick another")
    lock = "//{}:{}".format(label.package, label.name)
    wanted = _wanted_libraries(deps)

    # Watched whether or not it exists, so the first pin is seen too.
    path = mctx.path(label)
    mctx.watch(path)
    found = _read_lock(mctx.read(path) if path.exists else None, wanted, lock)
    core_json = ""
    if not found.stale:
        for release in found.releases.values():
            bosatsu_import_repository(
                name = release.repository,
                deps = _locked_edges(release.deps, found.releases),
                exports = _locked_edges(release.exports, found.releases),
                library_name = release.library_name,
                sha256 = release.sha256,
                stands_in_for = release.stands_in_for,
                urls = release.urls,
                version = release.version,
            )
        if found.core != None:
            core_json = json.encode({
                "name": found.core["name"],
                "sha256": found.core["sha256"],
                "stands_in_for": [item["version"] for item in found.core["stands_in_for"]],
                "version": found.core["version"],
            })
    bosatsu_lock_hub(
        name = _LOCK_HUB,
        core_json = core_json,
        libraries = {} if found.stale else {key: "@{}//:lib".format(found.releases[key].repository) for key in wanted},
        lock = lock,
        lock_path = "{}/{}".format(label.package, label.name) if label.package else label.name,
        stale = found.stale,
        wanted = sorted(wanted.keys()),
        wanted_json = json.encode({
            "libraries": [wanted[key] for key in sorted(wanted.keys())],
            "schema_version": 1,
        }) + "\n",
    )
    return True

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

    direct = list(names.keys())
    if _locked_imports(mctx, names):
        direct.append(_LOCK_HUB)

    # Every repository follows from the tags and the lock file alone, so
    # MODULE.bazel.lock records nothing. The root module names each library
    # tag's repository and the lock's hub, not the releases behind the hub,
    # so `bazel mod tidy` keeps use_repo to those.
    return mctx.extension_metadata(
        reproducible = True,
        root_module_direct_deps = direct,
        root_module_direct_dev_deps = [],
    )

bosatsu_imports = module_extension(
    implementation = _bosatsu_imports_impl,
    tag_classes = {"dep": _dep, "library": _library, "lock": _lock},
    doc = "Declares published Bosatsu libraries, each a bosatsu_import over a file downloaded against its pin: one per library tag, and one per release of the lock made for the dep tags.",
)
