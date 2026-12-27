"""Repository rules that materialize verified Bosatsu toolchain files.

Remote files go through Bazel's downloader with an expected SHA-256. Local
files, named by label or absolute path, are watched and then copied and
hashed in one pass by `HashCopy.java` running on a pinned JDK. That path uses
neither the downloader nor the repository cache, so a missing or changed file
fails resolution even when the cache holds the expected bytes.

When a release manifest is selected, the compiler jar is checked against the
manifest's pin first, and only then run: its `tool verify-toolchain` checks the
whole manifest with the compiler's own reader. The C runtime archive goes
through the same command, which also checks the runtime digest that a release
jar embeds.

Each verified file lands at the same path in the same repository however it
was acquired, so identical bytes give identical action inputs.
"""

load(":catalog.bzl", "C_DEPENDENCY_SHA256")
load(":manifest.bzl", "manifest_c_runtime_sha256", "manifest_compiler_sha256", "manifest_core")

MANIFEST_FILE = "bosatsu-toolchain.json"
COMPILER_FILE = "bosatsu.jar"
CORE_FILE = "core.bosatsu_lib"
C_RUNTIME_FILE = "bosatsu-c-runtime.tar.gz"

# The JDKs pinned in MODULE.bazel, keyed by the host that runs repository
# rules. Only the selected one is fetched.
_HOST_JDKS = {
    ("linux", "aarch64"): Label("@remotejdk17_linux_aarch64//:BUILD.bazel"),
    ("linux", "x86_64"): Label("@remotejdk17_linux//:BUILD.bazel"),
    ("macos", "aarch64"): Label("@remotejdk17_macos_aarch64//:BUILD.bazel"),
    ("macos", "x86_64"): Label("@remotejdk17_macos//:BUILD.bazel"),
}

_ARCHES = {"aarch64": "aarch64", "amd64": "x86_64", "arm64": "aarch64", "x86_64": "x86_64"}

_HASH_COPY = Label("//private:HashCopy.java")

# Repository verification runs on the host, outside the compiler action cache.
_UTF8_CTYPE = {"linux": "C.UTF-8", "macos": "en_US.UTF-8"}

def _host(rctx):
    os_name = rctx.os.name.lower()
    if os_name.startswith("linux"):
        os_name = "linux"
    elif os_name.startswith("mac os"):
        os_name = "macos"
    return os_name, _ARCHES.get(rctx.os.arch.lower(), rctx.os.arch)

def _host_java(rctx):
    jdk = _HOST_JDKS.get(_host(rctx))
    if jdk == None:
        fail(("rules_bosatsu verifies local toolchain files with a pinned JDK, available for " +
              "Linux and macOS on x86_64 and aarch64; this host is {} {}").format(rctx.os.name, rctx.os.arch))
    return rctx.path(jdk).dirname.get_child("bin").get_child("java")

def _java_env(rctx):
    """The environment for java runs, which otherwise inherit Bazel's client environment.

    Unset (None) rather than empty the JVM option variables: the java launcher
    prints a "Picked up JDK_JAVA_OPTIONS" note even for an empty value, and that
    note would land in diagnostics. CLASSPATH would change the class path. A
    UTF-8 LC_CTYPE, with no LC_ALL to override it, keeps non-ASCII paths intact
    in argv on hosts whose default locale is C.
    """
    return {
        "CLASSPATH": None,
        "JAVA_TOOL_OPTIONS": None,
        "JDK_JAVA_OPTIONS": None,
        "LC_ALL": None,
        "LC_CTYPE": _UTF8_CTYPE.get(_host(rctx)[0], "C.UTF-8"),
        "PATH": "",
        "_JAVA_OPTIONS": None,
    }

def _local_source(rctx):
    """Returns the watched local file the rule should verify, or None."""
    if rctx.attr.local_label:
        path = rctx.path(rctx.attr.local_label)
    elif rctx.attr.local_path:
        path = rctx.path(rctx.attr.local_path)
    else:
        return None
    rctx.watch(path)
    return path

def _fetch_verified(rctx, output, sha256, description):
    """Places the selected file at `output` after checking its SHA-256."""
    source = _local_source(rctx)
    if source == None:
        rctx.download(url = rctx.attr.urls, output = output, sha256 = sha256)
        return rctx.attr.urls[0]
    result = rctx.execute(
        [_host_java(rctx), rctx.path(_HASH_COPY), source, rctx.path(output), sha256, description],
        environment = _java_env(rctx),
    )
    if result.return_code != 0:
        fail((result.stderr or result.stdout).strip())
    return str(source)

def _exports_build(file):
    return 'exports_files(["{}"], visibility = ["//visibility:public"])\n'.format(file)

_COMMON_ATTRS = {
    "local_label": attr.label(doc = "A local file to verify instead of downloading."),
    "local_path": attr.string(doc = "An absolute path to verify instead of downloading."),
    "urls": attr.string_list(doc = "Download locations when no local file is selected."),
}

def _manifest_repository_impl(rctx):
    source = _fetch_verified(rctx, MANIFEST_FILE, rctx.attr.sha256, "release manifest")

    # Read the compiler pin here too, so a manifest without one is reported
    # against the file the user named rather than this repository's copy.
    manifest_compiler_sha256(rctx.read(MANIFEST_FILE), source)
    rctx.file("BUILD.bazel", _exports_build(MANIFEST_FILE))

bosatsu_manifest_repository = repository_rule(
    implementation = _manifest_repository_impl,
    doc = "The detached release manifest, verified against its pin.",
    attrs = dict(_COMMON_ATTRS, sha256 = attr.string(mandatory = True)),
)

_VERIFIED_STAMP = "verify-toolchain.ok"

def _verify_toolchain(rctx, manifest, jar, subject, extra_args):
    """Runs the verified jar's `tool verify-toolchain` on the manifest that pinned it."""
    stamp = rctx.path(_VERIFIED_STAMP)
    result = rctx.execute(
        [
            _host_java(rctx),
            "-jar",
            jar,
            "tool",
            "verify-toolchain",
            "--manifest",
            manifest,
            "--compiler-jar",
            jar,
        ] + extra_args + ["--out", stamp],
        environment = _java_env(rctx),
    )
    if result.return_code != 0:
        fail("the compiler's tool verify-toolchain rejected the {}: {}".format(
            subject,
            (result.stderr or result.stdout).strip(),
        ))
    rctx.delete(stamp)

def _compiler_repository_impl(rctx):
    expected = rctx.attr.sha256
    manifest = None
    if rctx.attr.manifest:
        manifest = rctx.path(rctx.attr.manifest)
        listed = manifest_compiler_sha256(rctx.read(manifest), str(rctx.attr.manifest))
        if expected and expected != listed:
            fail("bosatsu.toolchain: compiler_sha256 {} disagrees with the release manifest, which pins the compiler jar to {}".format(expected, listed))
        expected = listed
    _fetch_verified(rctx, COMPILER_FILE, expected, "compiler jar")
    if manifest != None:
        _verify_toolchain(rctx, manifest, rctx.path(COMPILER_FILE), "release manifest", [])
    # Match the verified compiler, since a local manifest can pin the
    # same 0.0.71 jar with different metadata or formatting.
    legacy = expected == "83184d0b724a9d109fa6164ace372d02103109378b20f82b60d40ab94444dad9"
    rctx.file("features.bzl", "LEGACY_INTERFACES = {}\n".format(legacy))
    rctx.file("BUILD.bazel", _exports_build(COMPILER_FILE))

bosatsu_compiler_repository = repository_rule(
    implementation = _compiler_repository_impl,
    doc = "The compiler deploy jar, verified against its explicit pin or the release manifest.",
    attrs = dict(
        _COMMON_ATTRS,
        manifest = attr.label(doc = "The verified release manifest, when one was selected."),
        sha256 = attr.string(doc = "An explicit pin; it must equal the manifest's entry when both are present."),
    ),
)

_CORE_BUILD = """\
load("@rules_bosatsu//private:library.bzl", "bosatsu_toolchain_core")

bosatsu_toolchain_core(
    name = "core",
    display_label = "@bosatsu_toolchains//:core",
    library = "{file}",
    library_name = {name},
    sha256 = "{sha256}",
    version = {version},
    visibility = ["//visibility:public"],
)
"""

def _core_repository_impl(rctx):
    core = manifest_core(rctx.read(rctx.attr.manifest), rctx.attr.manifest_source)
    if not (rctx.attr.local_label or rctx.attr.local_path or rctx.attr.urls):
        fail(("bosatsu.toolchain: the release manifest selects core {} {}, but neither core_library " +
              "nor core_library_path supplies it; a local manifest's URIs are descriptive and are never fetched").format(
            core["name"],
            core["version"],
        ))
    _fetch_verified(rctx, CORE_FILE, core["sha256"], "core library")
    rctx.file("BUILD.bazel", _CORE_BUILD.format(
        file = CORE_FILE,
        name = json.encode(core["name"]),
        sha256 = core["sha256"],
        version = json.encode(core["version"]),
    ))

bosatsu_core_repository = repository_rule(
    implementation = _core_repository_impl,
    doc = "The core library named by the release manifest, verified against its pin. Fetched only when a group depends on @bosatsu_toolchains//:core.",
    attrs = dict(
        _COMMON_ATTRS,
        manifest = attr.label(mandatory = True, doc = "The verified release manifest."),
        manifest_source = attr.string(
            mandatory = True,
            doc = "Where the manifest came from, as the tag named it, for diagnostics.",
        ),
    ),
)

# The C dependencies a runtime's deps.json must select. Each BUILD template
# reproduces one recipe for one upstream version, so a runtime that moves to
# another version needs its template updated first.
_C_DEPENDENCIES = {
    "bdwgc": struct(build = Label("//private/c_runtime:bdwgc.BUILD.bazel"), recipe = "bdwgc-cmake-static", version = "8.2.8"),
    "libuv": struct(build = Label("//private/c_runtime:libuv.BUILD.bazel"), recipe = "libuv-cmake-static", version = "1.52.1"),
}

# What each recipe_version of a runtime's deps.json adds to the BUILD
# templates. From recipe_version 2 the collector does not pad its objects:
# those runtimes ask for the byte themselves where they need it
# (BSTS_BUFFER_BYTES in bosatsu_runtime.h), and an older runtime does not.
_C_RECIPES = {
    1: struct(bdwgc_local_defines = []),
    2: struct(bdwgc_local_defines = ["DONT_ADD_BYTE_AT_END"]),
}

def _c_recipe(content, source):
    """The entry of _C_RECIPES that c_runtime/deps.json selects."""
    deps = json.decode(content, default = None)
    recipe = _C_RECIPES.get(deps.get("recipe_version")) if type(deps) == "dict" else None
    if recipe == None or deps.get("schema_version") != 1:
        fail(("invalid c_runtime/deps.json in the C runtime archive {}: expected a JSON object with " +
              "schema_version 1 and a recipe_version in {}, which the BUILD files reproduce").format(
            source,
            sorted(_C_RECIPES),
        ))
    return recipe

def _c_dependencies(content, source):
    """Reads c_runtime/deps.json and pins each dependency through the catalog.

    Args:
      content: deps.json from the verified runtime archive.
      source: where the archive came from, for diagnostics.

    Returns:
      A dict from dependency name to its URLs, SHA-256, archive subdirectory
      and BUILD template.
    """

    def invalid(message):
        fail("invalid c_runtime/deps.json in the C runtime archive {}: {}".format(source, message))

    _c_recipe(content, source)
    deps = json.decode(content)
    entries = deps.get("dependencies")
    if type(entries) != "list":
        invalid("dependencies must be a list")
    found = {}
    for entry in entries:
        name = entry.get("name") if type(entry) == "dict" else None
        known = _C_DEPENDENCIES.get(name) if type(name) == "string" else None
        if known == None:
            invalid("unknown dependency {}; rules_bosatsu builds {}".format(repr(name), " and ".join(sorted(_C_DEPENDENCIES))))
        if name in found:
            invalid("{} is listed twice".format(name))
        if entry.get("recipe") != known.recipe or entry.get("version") != known.version:
            invalid("{} is {} {}, but rules_bosatsu's BUILD file builds {} {}".format(
                name,
                repr(entry.get("recipe")),
                repr(entry.get("version")),
                known.recipe,
                known.version,
            ))
        options = entry.get("options", {})
        if type(options) != "dict" or options.get("threadsafe", True) != True:
            invalid("{} options must leave threadsafe true, got {}".format(name, repr(options)))
        urls = entry.get("uris")
        if type(urls) != "list" or not urls or [u for u in urls if type(u) != "string" or not u]:
            invalid("{}.uris must be a nonempty list of strings".format(name))
        subdir = entry.get("source_subdir")
        if type(subdir) != "string" or not subdir:
            invalid("{}.source_subdir must be a nonempty string".format(name))
        digest = entry.get("hash")
        sha256 = C_DEPENDENCY_SHA256[name].get(digest) if type(digest) == "string" else None
        if sha256 == None:
            fail(("the C runtime archive {} selects {} {} by {}, which rules_bosatsu does not pin; " +
                  "add the SHA-256 of the same source archive to C_DEPENDENCY_SHA256 in " +
                  "rules_bosatsu/private/catalog.bzl").format(source, name, entry.get("version"), repr(digest)))
        found[name] = struct(build = known.build, sha256 = sha256, strip_prefix = subdir, urls = urls)
    missing = sorted([name for name in _C_DEPENDENCIES if name not in found])
    if missing:
        invalid("missing {}".format(" and ".join(missing)))
    return found

def _c_runtime_repository_impl(rctx):
    manifest = rctx.path(rctx.attr.manifest)
    expected = manifest_c_runtime_sha256(rctx.read(manifest), rctx.attr.manifest_source)
    if not (rctx.attr.local_label or rctx.attr.local_path or rctx.attr.urls):
        fail(("bosatsu.toolchain: the release manifest selects the C runtime archive {}, but neither " +
              "c_runtime_archive nor c_runtime_archive_path supplies it; a local manifest's URIs are " +
              "descriptive and are never fetched").format(expected))
    source = _fetch_verified(rctx, C_RUNTIME_FILE, expected, "C runtime archive")
    _verify_toolchain(
        rctx,
        manifest,
        rctx.path(rctx.attr.compiler_jar),
        "C runtime archive " + source,
        ["--runtime-archive", rctx.path(C_RUNTIME_FILE)],
    )
    rctx.extract(C_RUNTIME_FILE, strip_prefix = "c_runtime")
    rctx.delete(C_RUNTIME_FILE)
    deps_json = rctx.read("deps.json")
    for name, dep in _c_dependencies(deps_json, source).items():
        rctx.download_and_extract(url = dep.urls, sha256 = dep.sha256, strip_prefix = dep.strip_prefix, output = name)
        rctx.file(name + "/BUILD.bazel", rctx.read(dep.build))
    rctx.file(
        "bdwgc/recipe.bzl",
        "RECIPE_LOCAL_DEFINES = {}\n".format(repr(_c_recipe(deps_json, source).bdwgc_local_defines)),
    )
    rctx.file("bdwgc/darwin/mach-o/getsect.h", rctx.read(Label("//private/c_runtime:getsect.h")))
    rctx.file("BUILD.bazel", rctx.read(Label("//private/c_runtime:runtime.BUILD.bazel")))

bosatsu_c_runtime_repository = repository_rule(
    implementation = _c_runtime_repository_impl,
    doc = ("The C runtime archive named by the release manifest, verified against its pin and the " +
           "compiler, with the BDWGC and libuv sources its deps.json selects. Fetched only when a " +
           "target depends on @bosatsu_toolchains//:runtime."),
    attrs = dict(
        _COMMON_ATTRS,
        compiler_jar = attr.label(mandatory = True, doc = "The verified compiler jar, which checks the archive."),
        manifest = attr.label(mandatory = True, doc = "The verified release manifest."),
        manifest_source = attr.string(
            mandatory = True,
            doc = "Where the manifest came from, as the tag named it, for diagnostics.",
        ),
    ),
)

_HUB_BUILD = """\
{loads}load("@bosatsu_compiler//:features.bzl", "LEGACY_INTERFACES")
load("@rules_bosatsu//private:toolchain.bzl", "bosatsu_compiler_toolchain")

bosatsu_compiler_toolchain(
    name = "compiler_toolchain",
    compiler_jar = "@bosatsu_compiler//:{compiler}",
    legacy_interfaces = LEGACY_INTERFACES,
{manifest}    visibility = ["//visibility:public"],
)

toolchain(
    name = "compiler",
    toolchain = ":compiler_toolchain",
    toolchain_type = "@rules_bosatsu//:compiler_toolchain_type",
    visibility = ["//visibility:public"],
)

{pinned}"""

_MISSING = """\
{rule}(
    name = "{name}",
    visibility = ["//visibility:public"],
)
"""

_ALIAS = """\
alias(
    name = "{name}",
    actual = "{actual}",
    visibility = ["//visibility:public"],
)
"""

def _toolchains_hub_impl(rctx):
    if rctx.attr.has_manifest:
        loads = ""
        manifest = '    release_manifest = "@bosatsu_toolchain_manifest//:{}",\n'.format(MANIFEST_FILE)
        pinned = [
            _ALIAS.format(name = "core", actual = "@bosatsu_core//:core"),
            _ALIAS.format(name = "runtime", actual = "@bosatsu_c_runtime//:runtime"),
            # `bazel test` runs a test_suite's tests but not an alias's.
            'test_suite(\n    name = "runtime_test",\n    tests = ["@bosatsu_c_runtime//:runtime_test"],\n    visibility = ["//visibility:public"],\n)\n',
        ]
    else:
        # Only this form loads the stand-ins, so a manifest build never loads
        # rules_cc until a target reaches the runtime.
        loads = ('load("@rules_bosatsu//private:library.bzl", "bosatsu_missing_core")\n' +
                 'load("@rules_bosatsu//private:runtime.bzl", "bosatsu_missing_runtime")\n')
        manifest = ""
        pinned = [
            _MISSING.format(name = "core", rule = "bosatsu_missing_core"),
            _MISSING.format(name = "runtime", rule = "bosatsu_missing_runtime"),
        ]
    rctx.file("BUILD.bazel", _HUB_BUILD.format(
        compiler = COMPILER_FILE,
        loads = loads,
        manifest = manifest,
        pinned = "\n".join(pinned),
    ))

    # A BUILD file can ask this without fetching the core library.
    rctx.file("features.bzl", "HAS_CORE = {}\n".format(rctx.attr.has_manifest))

bosatsu_toolchains_hub = repository_rule(
    implementation = _toolchains_hub_impl,
    doc = "Defines @bosatsu_toolchains//:compiler, :core, :runtime and :runtime_test from the verified repositories, and features.bzl, whose HAS_CORE says whether :core is a library.",
    attrs = {"has_manifest": attr.bool()},
)

IMPORT_FILE = "lib.bosatsu_lib"

_IMPORT_BUILD = """\
load("@rules_bosatsu//:defs.bzl", "bosatsu_import")

bosatsu_import(
    name = "lib",
    library = "{file}",
    library_name = {name},
    sha256 = "{sha256}",
{stands_in_for}    version = {version},
    exports = {exports},
    deps = {deps},
    visibility = ["//visibility:public"],
)
"""

def _starlark_list(values):
    if not values:
        return "[]"
    return "[\n" + "".join(["        {},\n".format(json.encode(value)) for value in values]) + "    ]"

def _import_repository_impl(rctx):
    # The pin is all this rule checks; the bosatsu_import action reads the
    # file and checks everything else.
    rctx.download(url = rctx.attr.urls, output = IMPORT_FILE, sha256 = rctx.attr.sha256)
    rctx.file("BUILD.bazel", _IMPORT_BUILD.format(
        deps = _starlark_list(rctx.attr.deps),
        exports = _starlark_list(rctx.attr.exports),
        file = IMPORT_FILE,
        name = json.encode(rctx.attr.library_name),
        sha256 = rctx.attr.sha256,
        # Only a release that stands in for another says so, which leaves
        # every other repository's BUILD file as it was.
        stands_in_for = "    stands_in_for = {},\n".format(_starlark_list(rctx.attr.stands_in_for)) if rctx.attr.stands_in_for else "",
        version = json.encode(rctx.attr.version),
    ))

bosatsu_import_repository = repository_rule(
    implementation = _import_repository_impl,
    doc = "One bosatsu_imports.library tag or one release of a lock: the file, downloaded against its SHA-256, and a bosatsu_import :lib.",
    attrs = {
        "deps": attr.string_list(doc = "Labels of the libraries behind its private edges."),
        "exports": attr.string_list(doc = "Labels of the libraries behind its public edges."),
        "library_name": attr.string(mandatory = True),
        "sha256": attr.string(mandatory = True),
        "stands_in_for": attr.string_list(doc = "Older versions whose recorded edges this release answers."),
        "urls": attr.string_list(mandatory = True),
        "version": attr.string(mandatory = True),
    },
)

# The repository of the wanted libraries, the command that writes its lock,
# and the file in it that holds the dep tags as `tool lock --deps` reads them.
LOCK_HUB = "bosatsu_deps"
PIN = "bazel run @{}//:pin".format(LOCK_HUB)
WANTED_FILE = "wanted.json"

_LOCK_HUB_BUILD = """\
load("@bosatsu_toolchains//:features.bzl", "HAS_CORE")
load("@rules_bosatsu//private:lock.bzl", "bosatsu_lock_hub_targets")

bosatsu_lock_hub_targets(
    core = {core},
    has_core = HAS_CORE,
    libraries = {libraries},
    lock = {lock},
    lock_path = {lock_path},
    stale = {stale},
    wanted = {wanted},
)
"""

def _lock_hub_impl(rctx):
    rctx.file(WANTED_FILE, rctx.attr.wanted_json)

    # repr writes each value as the Starlark literal that reads back as it.
    rctx.file("BUILD.bazel", _LOCK_HUB_BUILD.format(
        core = repr(json.decode(rctx.attr.core_json)) if rctx.attr.core_json else "None",
        libraries = repr(rctx.attr.libraries),
        lock = repr(rctx.attr.lock),
        lock_path = repr(rctx.attr.lock_path),
        stale = repr(rctx.attr.stale),
        wanted = repr(rctx.attr.wanted),
    ))

bosatsu_lock_hub = repository_rule(
    implementation = _lock_hub_impl,
    doc = "Defines @bosatsu_deps//:pin, which writes the lock, and one target for each wanted library: the release the lock selected, or a target that fails while the lock is missing or out of date.",
    attrs = {
        "core_json": attr.string(doc = "The lock's core library as a JSON object of name, version, sha256 and stands_in_for, or empty."),
        "libraries": attr.string_dict(doc = "The label of the selected release for each wanted key."),
        "lock": attr.string(doc = "The lock file's label, for diagnostics.", mandatory = True),
        "lock_path": attr.string(doc = "The lock file's path from the workspace root.", mandatory = True),
        "stale": attr.string(doc = "Why the lock cannot be used, or empty."),
        "wanted": attr.string_list(doc = "The wanted libraries' keys."),
        "wanted_json": attr.string(doc = "The wanted libraries, as `tool lock --deps` reads them.", mandatory = True),
    },
)
