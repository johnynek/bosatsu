"""Repository rules that materialize verified Bosatsu toolchain files.

Remote files go through Bazel's downloader with an expected SHA-256. Local
files, named by label or absolute path, are watched and then copied and
hashed in one pass by `HashCopy.java` running on a pinned JDK. That path uses
neither the downloader nor the repository cache, so a missing or changed file
fails resolution even when the cache holds the expected bytes.

When a release manifest is selected, the compiler jar is checked against the
manifest's pin first, and only then run: its `tool verify-toolchain` checks the
whole manifest with the compiler's own reader.

Each verified file lands at the same path in the same repository however it
was acquired, so identical bytes give identical action inputs.
"""

load(":manifest.bzl", "manifest_compiler_sha256", "manifest_core")

MANIFEST_FILE = "bosatsu-toolchain.json"
COMPILER_FILE = "bosatsu.jar"
CORE_FILE = "core.bosatsu_lib"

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

# The UTF-8 locale each host spells reliably; compile actions use the same
# values (see exec_env in BUILD.bazel).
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

def _verify_manifest(rctx, manifest):
    """Runs the verified jar's `tool verify-toolchain` on the manifest that pinned it."""
    jar = rctx.path(COMPILER_FILE)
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
            "--out",
            stamp,
        ],
        environment = _java_env(rctx),
    )
    if result.return_code != 0:
        fail("the compiler's tool verify-toolchain rejected the release manifest: {}".format(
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
        _verify_manifest(rctx, manifest)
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

_HUB_BUILD = """\
load("@rules_bosatsu//private:library.bzl", "bosatsu_missing_core")
load("@rules_bosatsu//private:toolchain.bzl", "bosatsu_compiler_toolchain")

bosatsu_compiler_toolchain(
    name = "compiler_toolchain",
    compiler_jar = "@bosatsu_compiler//:{compiler}",
{manifest}    visibility = ["//visibility:public"],
)

toolchain(
    name = "compiler",
    toolchain = ":compiler_toolchain",
    toolchain_type = "@rules_bosatsu//:compiler_toolchain_type",
    visibility = ["//visibility:public"],
)

{core}
"""

def _toolchains_hub_impl(rctx):
    manifest = ""
    core = 'bosatsu_missing_core(\n    name = "core",\n    visibility = ["//visibility:public"],\n)\n'
    if rctx.attr.has_manifest:
        manifest = '    release_manifest = "@bosatsu_toolchain_manifest//:{}",\n'.format(MANIFEST_FILE)
        core = 'alias(\n    name = "core",\n    actual = "@bosatsu_core//:core",\n    visibility = ["//visibility:public"],\n)\n'
    rctx.file("BUILD.bazel", _HUB_BUILD.format(compiler = COMPILER_FILE, core = core, manifest = manifest))

bosatsu_toolchains_hub = repository_rule(
    implementation = _toolchains_hub_impl,
    doc = "Defines @bosatsu_toolchains//:compiler and :core from the verified repositories.",
    attrs = {"has_manifest": attr.bool()},
)
