#!/usr/bin/env python3
"""Qualify rules_bosatsu and rules_bosatsu_gazelle (stages 1 to 6a) with real Bazel.

Each case writes a throwaway workspace that depends on ./rules_bosatsu through
local_path_override and builds fixtures from rules_bosatsu/tests. Every
command runs as `bazel --ignore_all_rc_files`, so no user or CI bazelrc can
change the result. All cases share one repository cache. Only the first build
downloads the Bazel modules, the pinned JDK and the catalog release, and only
the first core build downloads core, and only the first native build
downloads the C runtime, its BDWGC and libuv sources and the zig C toolchain;
every other build uses a fresh output base and --repository_disable_download,
except the import cases, which fetch from a local mirror, and the Gazelle
workspace, which downloads rules_go, Gazelle and the Go SDK.

1. Catalog: `version = "0.0.71"` fetches the pinned manifest and the jar it
   names and compiles a Predef-only group. The core library and C runtime the
   manifest also lists are never fetched. An offline second workspace records
   MODULE.bazel.lock, which --lockfile_mode=error accepts unchanged and rejects
   once the tag changes.
2. Local jar only: the candidate jar, by absolute path and by label, resolves
   offline and never enters the repository cache. A persistent worker and a
   sandboxed one-shot action produce the same bytes. A failing compile
   reports its diagnostic, and the same worker process then compiles an
   edited source. A worker whose JVM logs a warning as it starts still
   answers Bazel, and the warning is in the worker's log.
3. Replacing a watched jar in place fails the next build with both digests,
   and restoring it recovers. A missing jar fails even though the repository
   cache holds bytes with the expected digest.
4. Local manifest: staged copies of the catalog files, by label, by path and
   alongside `version`, give the catalog's outputs and compile action key and
   hit the disk cache the catalog build filled. A tampered manifest (with and
   without `version`), manifests the compiler's `tool verify-toolchain`
   rejects and a jar from another build are rejected.
5. bosatsu_packages: with the jar alone, groups compile from signatures, the
   same in a worker and in sandboxed actions, and the 0e strict-interface
   matrix passes and fails as specified. With a release manifest a
   Bosatsu/Prog group compiles against core's projected interface without
   fetching the runtime; an unused core edge, a substituted core and a core
   the toolchain cannot supply are rejected.
6. Cache: execution logs show that a body edit recompiles only its own group,
   including an edit to a package another package in the same group imports,
   while an interface edit recompiles every group that reads the interface,
   directly or through `exposes`. Reverted edits and a fresh output base are
   served from the disk cache with the same bytes. Mapped builds reuse the
   same actions across output prefixes. With the example JDK scrubber and
   the same catalog jar, CI compares action and output digests across hosts.
7. Native: with hermetic_cc_toolchain registered and C toolchain detection
   off, the catalog runtime builds and a C test using BDWGC, libuv and the
   runtime passes, as does the archive's own test. Every header comes from
   the zig toolchain or the pinned sources. Changing a C define recompiles C
   but no Bosatsu group, a cross-build for another Linux architecture gives
   a binary for it, and both C tests also pass optimized. Staged archives by path and label hit the catalog
   build's cache. A substituted archive, a manifest pinning an archive the
   jar's embedded digest disagrees with, an archive selecting C sources the
   catalog does not pin, and a missing or unsupplied archive are rejected,
   while a Predef-only group still builds without the archive and recompiles
   under a different jar.
8. bosatsu_test. With the candidate jar and its own runtime, a Predef-only
   test passes even when the manifest selects the catalog's incompatible
   core_alpha 9.0.2. Targets that import it report the obsolete Int64 shift
   signatures during library inspection. Then the candidate
   jar publishes core_alpha from test_workspace, and with that core and an
   archive of c_runtime, as a release of this checkout would pin them:
   targeted and wildcard runs pass a private plain Test, a group whose
   packages hold a private ProgTest calling core's Prog externals, a plain
   TestSuite and no test at all, and a ProgTest reading a data file from
   its runfiles through Bosatsu/IO/File's following open. A ProgTest runs
   eight allocating jobs on the runtime's compute workers through
   Bosatsu/Prog/Concurrent, and the checkout's own c_runtime/test.c
   passes as Bazel builds it, also optimized. A false
   assertion fails its test
   with its message. A testless group, a plain Test after a ProgTest, and a
   package that two groups supply (the same file twice, or two files) fail
   C emission, naming the labels.
   Worker and sandboxed emission give the same C. A private assertion edit
   recompiles only its group, and a data edit reruns only the test. On 5-
   and 10-group chains emission reads exactly one implementation per group,
   and building the groups runs only compiles. A jar-only toolchain cannot
   build a test or a program. A workspace at another path takes every
   Bosatsu and C action from the disk cache for the tests and programs, and
   a build under another output directory name gives the same Bosatsu
   outputs, which record no paths.
9. bosatsu_binary, under the same checkout toolchain. A program and a test
   of one group compile it once, in one action. `bazel run` exits 7 with
   core's Bosatsu/Prog and with the release's Prog.bosatsu compiled as a
   group and no library, whose C uses the runtime's Prog externals. A
   program receives the target's `args` and those after `--`, including
   empty arguments and spaces. A modified Prog.bosatsu, a loose
   Bosatsu/Prog beside the core library and a package two groups supply
   fail C emission, naming the groups.
10. bosatsu_imports, under the same checkout toolchain, declares the Parser
   fixture graph from test_workspace/inspect_library, served from a local
   file:// mirror. `bazel run` exits 83 with Parser, whose private Left and
   Right link two releases of Shared/Api, and 40 with a group importing
   Public/Child, which needs Common's interface too, both downloaded and
   vendored. Each tag writes one bosatsu_import, and MODULE.bazel.lock
   records no extension entry. A bad pin, a wrong name or version, a
   missing, unused or misclassified edge (in a worker and sandboxed), a
   child that misses its parent's pin, two files claiming one release and
   invalid tags are rejected. After `bazel fetch`, the program builds and
   runs without the network or the mirror.
11. Gazelle (stage 2c), under the same checkout toolchain. The Go header
   reader and the extension pass their unit tests. The reader writes the
   candidate jar's `tool headers` JSON for every tracked .bosatsu file and
   accepted fixture, and rejects every file the jar rejects. Gazelle writes
   the BUILD.out file of each directory of rules_bosatsu/tests/gazelle and
   reports its conflicts, unresolved imports and group cycle. With every
   deps and exports attribute stripped from the packages fixtures, Gazelle writes the
   hand-written edges back, gives each group written to fail the edges of the
   group with its sources, and every group builds. While a source does not
   parse, a run changes no BUILD file. Gazelle indexes a hand-written
   protobuf wrapper and creates another before any descriptor is built.
   A consumer constructs and decodes a nested message with both wrappers.
   A lazily indexed run keeps the deps
   it cannot check, and a second run changes nothing.
12. Invalid toolchain tags fail with specific messages.
13. bosatsu_json renders source groups, verified imports and mixed graphs.
    A single worker JVM renders multiple outputs, agrees with sandboxed
    actions and recovers from malformed inputs without stale results.
14. A bosatsu_imports lock, under the same checkout toolchain. Three dep
    tags want Parser, lock_user 1.0.0 and lock_dep 1.1.0 from the mirror.
    With no lock the wanted targets fail and name the pin command.
    `bazel run @bosatsu_deps//:pin` writes one release for each name and
    major version reached, with Parser's edges and both releases of shared,
    and selects lock_dep 1.1.0 where lock_user recorded 1.0.0. The graph
    builds from the lock's URIs and SHA-256s, lock_user evaluates against
    the stand-in, and only wanted libraries have a target. A second pin
    writes the same bytes and `--check` accepts them. A changed dep tag or
    a toolchain without a core library makes the lock stale until the next
    pin; a file that misses its tag's hash is not locked; a file that is
    not a lock is not replaced until it is deleted. The candidate jar then
    publishes lock_app against the checkout's core library: its lock entry
    has an edge to the lock's core, it evaluates against the toolchain's,
    its tag pins it by BLAKE3, and with another core library in the lock
    it and `@bosatsu_deps//:core` fail. Invalid dep, lock and library tags
    are rejected.
    The delivery tutorial publishes a small library on loopback and checks
    that its standalone and Bazel consumers render the same receipt.

Pass the candidate deploy jar with --jar. The candidate must differ from the
catalog jar and embed no runtime archive digest, as a plain `sbt cli/assembly`
does; release builds embed one.
"""

from __future__ import annotations

import argparse
import concurrent.futures
from functools import partial
import hashlib
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import io
import json
import os
from pathlib import Path
import platform
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import threading

REPO = Path(__file__).resolve().parent.parent
RULES = REPO / "rules_bosatsu"
FIXTURE = RULES / "tests" / "compiler_toolchain"
PACKAGES = RULES / "tests" / "packages"
PACKAGES_LAYOUT = {name: PACKAGES / name for name in ("app", "prog", "strict")}
CACHE_LAYOUT = {"cache": PACKAGES / "cache"}
NATIVE_LAYOUT = {"app": FIXTURE, "native": RULES / "tests" / "native"}
NATIVE_TESTS_LAYOUT = {"suites": RULES / "tests" / "suites", "programs": RULES / "tests" / "programs"}
JSON_LAYOUT = {"config": RULES / "tests" / "json"}
IMPORTS_LAYOUT = {"imports": RULES / "tests" / "imports"}
LOCKED_LAYOUT = {"locked": RULES / "tests" / "locked"}
NOISY_JVM_LAYOUT = {"app": FIXTURE, "noisy_jvm": RULES / "tests" / "noisy_jvm"}
# How the JVM's unified logging marks a warning line.
JVM_WARNING = "[warning]"
INSPECT_FIXTURES = REPO / "test_workspace" / "inspect_library"
# The core source a release of this checkout pins in its manifest.
CORE_PROG_SOURCE = REPO / "test_workspace" / "Prog.bosatsu"
CATALOG = RULES / "private" / "catalog.bzl"
BAZEL_VERSION = (REPO / ".bazelversion").read_text().strip()

MANIFEST = "bosatsu-toolchain.json"
JAR = "bosatsu.jar"
OUTPUTS = ("hello.bosatsu_package", "hello.bosatsig")
BOSATSU = "Bosatsu"
COMPILE = "compile-packages"
GENERATE_PROTOBUF = "generate-protobuf"
INSPECT = "inspect-library"
CORE = "core.bosatsu_lib"
C_RUNTIME = "bosatsu-c-runtime.tar.gz"
CPP_COMPILE = "CppCompile"
EMIT = "emit-c"
BUNDLE = "emit-bundle"
RENDER = "render-json"
# The compiler shares one mnemonic across all file commands. Distinguish
# their actions by the declared outputs, including on disk-cache hits.
BOSATSU_OUTPUT_KINDS = (
    (".bosatsu", GENERATE_PROTOBUF), (".bosatsu_package", COMPILE), (".exposures.json", INSPECT),
    (".c", EMIT), (".bundle.edn", BUNDLE), (".bundle.json", BUNDLE), (".json", RENDER),
)
# The shorter of the two chains whose emission inputs are compared.
CHAIN = 5

MODULE_TEMPLATE = """\
module(name = "rules_bosatsu_fixture")

bazel_dep(name = "rules_bosatsu")
local_path_override(module_name = "rules_bosatsu", path = {rules})

bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
{tags}use_repo(bosatsu, "bosatsu_toolchains")

register_toolchains("@bosatsu_toolchains//:compiler")
{c_toolchain}"""

# The pinned C toolchain for native workspaces. It needs no C compiler, SDK or
# sysroot from the host.
C_TOOLCHAIN_MODULE = """
bazel_dep(name = "rules_cc", version = "0.2.30")
bazel_dep(name = "hermetic_cc_toolchain", version = "4.3.0")

zig = use_extension("@hermetic_cc_toolchain//toolchain:ext.bzl", "toolchains")
use_repo(zig, "zig_sdk")

register_toolchains("@zig_sdk//toolchain/...")
"""


class Failure(Exception):
    pass


def check(condition: bool, message: str) -> None:
    if not condition:
        raise Failure(message)


def sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for block in iter(lambda: handle.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def starlark_call(function: str, **attrs: object) -> str:
    """A MODULE.bazel call; json.dumps writes strings and string lists as Starlark does."""
    body = "".join(f"    {key} = {json.dumps(value)},\n" for key, value in attrs.items())
    return f"{function}(\n{body})\n"


def tag(**attrs: str) -> str:
    return starlark_call("bosatsu.toolchain", **attrs)


def catalog_pins() -> dict[str, str]:
    pins = dict(re.findall(r'_release\(\s*"([^"]+)",\s*"([0-9a-f]{64})"', CATALOG.read_text()))
    check(bool(pins), f"no releases found in {CATALOG}")
    return pins


def json_objects(text: str) -> list[dict]:
    """Parses a stream of concatenated JSON objects."""
    decoder, index, objects = json.JSONDecoder(), 0, []
    while True:
        while index < len(text) and text[index].isspace():
            index += 1
        if index == len(text):
            return objects
        value, index = decoder.raw_decode(text, index)
        objects.append(value)


def bosatsu_operation(outputs: list[str]) -> str:
    for suffix, operation in BOSATSU_OUTPUT_KINDS:
        if any(path.endswith(suffix) for path in outputs):
            return operation
    raise Failure(f"unrecognized Bosatsu action outputs: {outputs}")


def action_kind(spawn: dict) -> str:
    mnemonic = spawn.get("mnemonic", "")
    if mnemonic == BOSATSU:
        return bosatsu_operation(spawn.get("listedOutputs", []))
    return mnemonic


class Bazel:
    def __init__(self, executable: str, work: Path) -> None:
        self.executable = executable
        self.work = work
        # Set by checkout_runtime when this run first archives c_runtime.
        self.checkout_runtime_archive: Path | None = None
        self.repository_cache = work / "repository-cache"
        self.disk_cache = work / "disk-cache"
        # Each output base maps to the workspace that started its server, so
        # `bazel shutdown` runs where .bazelversion selects the same Bazel.
        self.output_bases: dict[Path, Path] = {}
        self.online = True

    def workspace(self, name: str, tags: str, staged: dict[str, Path] | None = None,
                  layout: dict[str, Path] | None = None, c_toolchain: bool = False) -> "Workspace":
        """Writes a workspace whose packages copy the fixture directories in `layout`.

        With c_toolchain, the workspace registers the pinned zig C toolchain,
        and its commands turn off Bazel's detection of a host C toolchain.
        """
        root = self.work / name
        if root.exists():
            remove_tree(root)
        ws = root / "ws"
        for package, fixture in (layout or {"app": FIXTURE}).items():
            shutil.copytree(fixture, ws / package)
        (ws / ".bazelversion").write_text(BAZEL_VERSION + "\n")
        workspace = Workspace(self, ws, root / "output-base", c_toolchain)
        workspace.set_tags(tags)
        if staged:
            (ws / "staged").mkdir()
            for name_in_ws, source in staged.items():
                shutil.copy2(source, ws / "staged" / name_in_ws)
            names = ", ".join(json.dumps(name_in_ws) for name_in_ws in sorted(staged))
            (ws / "staged" / "BUILD.bazel").write_text(f"exports_files([{names}])\n")
        return workspace

    def shutdown(self) -> None:
        for output_base, root in self.output_bases.items():
            subprocess.run(
                [self.executable, "--ignore_all_rc_files", f"--output_base={output_base}", "shutdown"],
                cwd=root, capture_output=True,
            )
        self.output_bases.clear()


class Workspace:
    def __init__(self, bazel: Bazel, root: Path, output_base: Path, c_toolchain: bool = False) -> None:
        self.bazel = bazel
        self.root = root
        self.output_base = output_base
        self.c_toolchain = c_toolchain
        self.stdout = ""
        self.returncode = 0

    def set_tags(self, tags: str) -> None:
        (self.root / "MODULE.bazel").write_text(MODULE_TEMPLATE.format(
            rules=json.dumps(str(RULES)),
            tags=tags,
            c_toolchain=C_TOOLCHAIN_MODULE if self.c_toolchain else "",
        ))

    def run(self, command: str, *args: str, ok: bool = True, expect: tuple[str, ...] = ()) -> str:
        self.bazel.output_bases[self.output_base] = self.root
        flags = [
            f"--repository_cache={self.bazel.repository_cache}",
            "--color=no",
            "--curses=no",
            "--noshow_progress",
        ]
        if not self.bazel.online:
            flags.append("--repository_disable_download")
        if self.c_toolchain:
            # zig keeps its own cache, by default under $HOME; keep it in the
            # work directory and let sandboxed compiles write to it.
            zig_cache = self.bazel.work / "zig-cache"
            zig_cache.mkdir(exist_ok=True)
            flags += [
                "--repo_env=BAZEL_DO_NOT_DETECT_CPP_TOOLCHAIN=1",
                f"--repo_env=HERMETIC_CC_TOOLCHAIN_CACHE_PREFIX={zig_cache}",
                f"--sandbox_writable_path={zig_cache}",
            ]
        result = subprocess.run(
            [
                self.bazel.executable,
                "--ignore_all_rc_files",
                f"--output_base={self.output_base}",
                "--max_idle_secs=300",
                command,
                *flags,
                *args,
            ],
            cwd=self.root, capture_output=True, text=True,
        )
        self.stdout = result.stdout
        self.returncode = result.returncode
        output = result.stdout + result.stderr
        if (result.returncode == 0) != ok:
            wanted = "succeed" if ok else "fail"
            # All of it: Bazel prints what a worker wrote in place of a
            # response near the top, above a stack trace longer than any tail.
            raise Failure(f"expected `bazel {command} {' '.join(args)}` to {wanted} in {self.root}:\n{output}")
        for text in expect:
            check(text in output, f"expected {text!r} in the output of `bazel {command} {' '.join(args)}`:\n{output}")
        return output

    def build(self, *args: str, ok: bool = True, expect: tuple[str, ...] = ()) -> str:
        return self.run("build", *args, ok=ok, expect=expect)

    def test(self, *args: str) -> str:
        return self.run("test", "--test_output=errors", *args)

    def outputs(self) -> dict[str, bytes]:
        return {name: (self.root / "bazel-bin" / "app" / name).read_bytes() for name in OUTPUTS}

    def external_file(self, repo: str, name: str) -> Path:
        matches = [p for p in self.output_base.glob(f"external/*+{repo}/{name}")]
        check(len(matches) == 1, f"expected one {repo}/{name} under {self.output_base}, found {matches}")
        return matches[0]

    def action_key(self) -> str:
        _, actions, _ = self.query_bosatsu_actions("//app:hello", COMPILE)
        check(len(actions) == 1, f"expected one {COMPILE} action, found {len(actions)}")
        return actions[0]["actionKey"]

    def compile_spawns(self, log: Path) -> list[dict]:
        return [s for s in json_objects(log.read_text()) if action_kind(s) == COMPILE]

    def group_outputs(self, targets: list[str]) -> dict[str, bytes]:
        """The implementation and signature bytes of each //package:name group."""
        outputs = {}
        for target in targets:
            package, name = target[2:].split(":")
            for suffix in (".bosatsu_package", ".bosatsig"):
                path = self.root / "bazel-bin" / package / (name + suffix)
                outputs[f"{package}/{name}{suffix}"] = path.read_bytes()
        return outputs

    def query_bosatsu_actions(self, query: str, operation: str) -> tuple[dict, list[dict], dict[int, str]]:
        self.run("aquery", f'mnemonic("{BOSATSU}", {query})', "--output=jsonproto")
        data = json.loads(self.stdout)
        fragments = {f["id"]: f for f in data.get("pathFragments", [])}

        def path(fragment: int) -> str:
            parts = []
            while fragment:
                parts.append(fragments[fragment]["label"])
                fragment = fragments[fragment].get("parentId", 0)
            return "/".join(reversed(parts))

        artifacts = {a["id"]: path(a["pathFragmentId"]) for a in data.get("artifacts", [])}
        actions = [a for a in data.get("actions", [])
                   if bosatsu_operation([artifacts[output_id] for output_id in a.get("outputIds", [])]) == operation]
        return data, actions, artifacts

    def action_labels(self, query: str, operation: str) -> list[str]:
        """The target label of each action of the selected kind in the query."""
        data, actions, _ = self.query_bosatsu_actions(query, operation)
        labels = {target["id"]: target["label"] for target in data.get("targets", [])}
        return sorted(labels[action["targetId"]] for action in actions)

    def action_inputs(self, query: str, operation: str) -> list[str]:
        """The exec paths of the inputs of the one action of the selected kind."""
        data, actions, artifacts = self.query_bosatsu_actions(query, operation)
        check(len(actions) == 1, f"expected one {operation} action for {query}, found {len(actions)}")
        depsets = {d["id"]: d for d in data.get("depSetOfFiles", [])}

        found, pending, seen = set(), list(actions[0].get("inputDepSetIds", [])), set()
        while pending:
            depset_id = pending.pop()
            if depset_id in seen:
                continue
            seen.add(depset_id)
            found.update(depsets[depset_id].get("directArtifactIds", []))
            pending.extend(depsets[depset_id].get("transitiveDepSetIds", []))
        return sorted(artifacts[artifact] for artifact in found)

    def rules_bosatsu_repositories(self) -> list[str]:
        """The repositories the bosatsu extension created in this output base."""
        return sorted(path.name.rsplit("+", 1)[1]
                      for path in self.output_base.glob("external/rules_bosatsu++bosatsu+*") if path.is_dir())


def remove_tree(path: Path) -> None:
    """Deletes a tree that includes Bazel output bases, which hold read-only directories."""
    def make_writable(function, failed: str, _info: object) -> None:
        # Never chmod through a symlink: output bases link back into this checkout.
        os.chmod(os.path.dirname(failed), 0o755)
        if os.path.isdir(failed) and not os.path.islink(failed):
            os.chmod(failed, 0o755)
        function(failed)

    shutil.rmtree(path, onerror=make_writable)


def in_repository_cache(bazel: Bazel, digest: str) -> bool:
    return (bazel.repository_cache / "content_addressable" / "sha256" / digest).exists()


def catalog_cases(bazel: Bazel, version: str, manifest_sha256: str) -> dict:
    """Builds from the catalog, then returns the verified release files."""
    ws = bazel.workspace("catalog", tag(version=version))
    ws.build("//app:hello", f"--disk_cache={bazel.disk_cache}")
    manifest_file = ws.external_file("bosatsu_toolchain_manifest", MANIFEST)
    jar_file = ws.external_file("bosatsu_compiler", JAR)
    manifest = json.loads(manifest_file.read_text())
    check(sha256(manifest_file) == manifest_sha256, "the materialized manifest does not match the catalog pin")
    check(sha256(jar_file) == manifest["compiler"]["sha256"], "the materialized jar does not match the manifest")
    for component in ("core", "c_runtime"):
        digest = manifest[component]["sha256"]
        check(not in_repository_cache(bazel, digest), f"the {component} artifact was downloaded for a compiler-only build")
    created = ws.rules_bosatsu_repositories()
    check(created == ["bosatsu_compiler", "bosatsu_toolchain_manifest", "bosatsu_toolchains"],
          f"a compiler-only build created the rules_bosatsu repositories {created}")
    # local_config_cc is the autoconfigured C toolchain; its *_toolchains
    # sibling only declares toolchains and is loaded for any resolution.
    check(not list(ws.output_base.glob("external/*+local_config_cc")),
          "a compiler-only build configured a C toolchain")
    release = bazel.work / "release"
    release.mkdir(exist_ok=True)
    shutil.copy2(manifest_file, release / MANIFEST)
    shutil.copy2(jar_file, release / JAR)
    files = {
        "manifest": release / MANIFEST,
        "jar": release / JAR,
        "manifest_json": manifest,
        "outputs": ws.outputs(),
        "action_key": ws.action_key(),
    }
    print(f"ok: catalog {version} compiles a Predef-only group without core or runtime")

    bazel.online = False
    ws = bazel.workspace("catalog-offline", tag(version=version))
    ws.build("//app:hello")
    check(ws.outputs() == files["outputs"], "offline catalog outputs differ from the online build")
    lock = (ws.root / "MODULE.bazel.lock").read_text()
    check(manifest_sha256 in lock, "MODULE.bazel.lock does not record the manifest pin")
    ws.build("//app:hello", "--lockfile_mode=error")
    check((ws.root / "MODULE.bazel.lock").read_text() == lock, "a second build changed MODULE.bazel.lock")
    ws.set_tags(tag(version=version, manifest_sha256=manifest_sha256))
    ws.build("//app:hello", "--lockfile_mode=error", ok=False, expect=("MODULE.bazel.lock is no longer up-to-date",))
    ws.build("//app:hello")
    updated = (ws.root / "MODULE.bazel.lock").read_text()
    ws.build("//app:hello", "--lockfile_mode=error")
    check((ws.root / "MODULE.bazel.lock").read_text() == updated, "the refreshed lock changed again")
    print("ok: catalog resolves offline after prefetch; locked builds reject a changed tag")
    return files


def json_cases(bazel: Bazel, candidate: Path, candidate_sha256: str) -> None:
    """Checks render inputs, transforms, and JVM reuse with the compiler alone."""
    tags = tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256)
    expected = {
        "defaults": {"count": 2, "name": "base"},
        "private_main": {"count": 1, "name": "private"},
        "merged": {"count": 7, "name": "base"},
        "ordered": ["first", 5],
        "unary_array": 6,
        "array_batch": [["second", 2], ["first", 1]],
        "object_batch": {"z": ["second", 2], "a": ["first", 1]},
    }
    targets = [f"//config:{name}" for name in expected]
    results = {}
    disk_cache = bazel.work / "json-sandboxed" / "disk-cache"
    for strategy in ("worker", "sandboxed"):
        ws = bazel.workspace(f"json-{strategy}", tags, layout=JSON_LAYOUT)
        log = ws.root.parent / "execution.json"
        flags = [f"--strategy={BOSATSU}={strategy}"]
        if strategy == "worker":
            flags += [f"--worker_max_instances={BOSATSU}=1", "--worker_sandboxing"]
        else:
            flags += [f"--disk_cache={disk_cache}", "--experimental_output_paths=strip"]
        ws.build(*targets, *flags, f"--execution_log_json_file={log}")
        output_dir = ws.root / "bazel-bin" / "config"
        results[strategy] = {name: (output_dir / f"{name}.json").read_bytes() for name in expected}
        check({name: json.loads(result) for name, result in results[strategy].items()} == expected,
              f"{strategy} JSON rendering yielded {results[strategy]}")
        spawns = [s for s in json_objects(log.read_text()) if action_kind(s) == RENDER]
        check(len(spawns) == len(targets), f"expected {len(targets)} JSON actions, got {len(spawns)}")
        check(all(("worker" in s.get("runner", "")) == (strategy == "worker") for s in spawns),
              f"wrong runners for {strategy}: {[s.get('runner') for s in spawns]}")
        check(ws.rules_bosatsu_repositories() == ["bosatsu_compiler", "bosatsu_toolchains"],
              "JSON rendering fetched a component besides the compiler")
        if strategy == "worker":
            compiles = ws.compile_spawns(log)
            check(len(compiles) == 2 and all("worker" in spawn.get("runner", "") for spawn in compiles),
                  "initial JSON build did not compile both groups in worker mode")
            failures = {
                "too_many_deps": ("deps must contain exactly one",),
                "no_deps": ("deps must contain exactly one",),
                "not_in_root": ("Fixture/Json/Types", "not in the selected bundle", "//config:render"),
                "private_value": ("Fixture/Json::private_value", "stable value", "Export private_value"),
                "unusable": ("no evaluator external", "Fixture/Json::host_value"),
                "logged": ("no evaluator external", "Bosatsu/Predef::trace"),
                "wrong_mode": ("cannot convert type to JSON",),
                "wrong_arity": ("expected a JSON argument array of size 2",),
                "wrong_type": ("argument 1 (config/number.json)",),
                "both_inputs": ("json_args and traverse_input are mutually exclusive",),
                "not_a_single_file": ("must provide exactly one file",),
            }
            for name, diagnostics in failures.items():
                ws.build(f"//config:{name}", *flags, ok=False, expect=diagnostics)
                check(not (output_dir / f"{name}.json").exists(), f"{name} published on failure")
            number = ws.root / "config" / "number.json"
            number.write_text("{")
            ws.build("//config:merged", *flags, ok=False, expect=("invalid JSON in config/number.json",))
            number.write_text("8\n")
            ws.build("//config:merged", *flags, f"--execution_log_json_file={log}")
            check(json.loads((output_dir / "merged.json").read_bytes()) == {"count": 10, "name": "base"},
                  "a warmed worker reused stale input JSON")
            check(not ws.compile_spawns(log), "changing only JSON reran Bosatsu compilation")
            (ws.root / "config" / "array_batch.json").write_text("[]")
            ws.build("//config:array_batch", *flags)
            check(json.loads((output_dir / "array_batch.json").read_bytes()) == [], "empty batch did not render")
            types = ws.root / "config" / "Types.bosatsu"
            types.write_text(types.read_text().replace('Settings(2, "base")', 'Settings(4, "base")'))
            ws.build("//config:defaults", *flags, f"--execution_log_json_file={log}")
            check(json.loads((output_dir / "defaults.json").read_bytes()) == {"count": 4, "name": "base"},
                  "an implementation-only edit did not affect the JSON result")
            compiles = ws.compile_spawns(log)
            check(len(compiles) == 1 and compiles[0].get("targetLabel") == "//config:types",
                  f"an implementation-only edit reran the dependent compile: {compiles}")
            workers = sorted(ws.output_base.glob(f"bazel-workers/worker-*-{BOSATSU}.log"))
            check(len(workers) == 1, f"expected one JVM across compilation, rendering and failures, found {workers}")
            (ws.root / "BUILD.bazel").touch()
            (ws.root / "deps_probe.bzl").write_text(
                'load("@rules_bosatsu//:defs.bzl", "BosatsuPackagesInfo")\n'
                'def _probe(target, ctx):\n'
                '    if BosatsuPackagesInfo in target:\n'
                '        print("Bosatsu deps aspect reached " + target.label.name)\n'
                '    return []\n'
                'probe = aspect(implementation = _probe, attr_aspects = ["deps"])\n'
            )
            ws.build("//config:defaults", "--nobuild", "--aspects=//:deps_probe.bzl%probe",
                     expect=("Bosatsu deps aspect reached render",))

    check(results["worker"] == results["sandboxed"], "worker and sandboxed JSON bytes differ")
    relocated = bazel.workspace("json-relocated", tags, layout=JSON_LAYOUT)
    log = relocated.root.parent / "execution.json"
    relocated.build(*targets, f"--disk_cache={disk_cache}", f"--execution_log_json_file={log}",
                    "--experimental_output_paths=strip", "--platform_suffix=relocated", "--worker_sandboxing")
    spawns = [s for s in json_objects(log.read_text()) if action_kind(s) == RENDER]
    check(len(spawns) == len(targets) and all(s.get("cacheHit") for s in spawns),
          "relocated JSON build missed the disk cache")
    output_dir = relocated.root / "bazel-bin" / "config"
    check({name: (output_dir / f"{name}.json").read_bytes() for name in expected} == results["sandboxed"],
          "relocated JSON outputs differ from the first build")
    print("ok: compilation and JSON write, apply and traverse share one warm JVM, match sandboxed bytes and reuse the disk cache")


def local_jar_cases(bazel: Bazel, candidate: Path, candidate_sha256: str, catalog_jar_sha256: str) -> None:
    staged = bazel.work / "staged-candidate" / JAR
    staged.parent.mkdir(exist_ok=True)
    shutil.copy2(candidate, staged)

    results = {}
    for strategy in ("worker", "sandboxed"):
        ws = bazel.workspace(
            f"jar-path-{strategy}",
            tag(compiler_jar_path=str(staged), compiler_sha256=candidate_sha256),
        )
        log = ws.root.parent / "execution.json"
        # Changing worker flags between builds starts a new worker, so every
        # worker build below uses exactly these.
        flags = [f"--strategy={BOSATSU}={strategy}"]
        if strategy == "worker":
            flags.append("--worker_sandboxing")
        ws.build("//app:hello", f"--execution_log_json_file={log}", *flags)
        spawns = ws.compile_spawns(log)
        check(len(spawns) == 1, f"expected one {COMPILE} spawn, found {len(spawns)}")
        runner = spawns[0].get("runner", "")
        check(("worker" in runner) == (strategy == "worker"), f"{strategy} build ran with runner {runner!r}")
        results[strategy] = ws.outputs()
        if strategy == "worker":
            ws.build("//app:broken", *flags, ok=False,
                     expect=("type error: expected type Int but found type String",))
            (ws.root / "app" / "Hello.bosatsu").write_text(
                (ws.root / "app" / "Hello.bosatsu").read_text().replace("add(40, 2)", "add(40, 3)")
            )
            ws.build("//app:hello", *flags)
            check(ws.outputs() != results["worker"], "an edited source produced unchanged outputs")
            workers = sorted(path.name for path in ws.output_base.glob(f"bazel-workers/worker-*-{BOSATSU}.log"))
            check(len(workers) == 1, f"expected one {COMPILE} worker across the three builds, found {workers}")
    check(results["worker"] == results["sandboxed"], "worker and sandboxed compiles produced different bytes")
    print("ok: a local jar by path resolves offline; worker and sandboxed compiles agree")

    ws = bazel.workspace(
        "jar-label",
        tag(compiler_jar="//staged:bosatsu.jar", compiler_sha256=candidate_sha256),
        staged={JAR: candidate},
    )
    ws.build("//app:hello")
    in_workspace = ws.root / "staged" / JAR
    original = in_workspace.read_bytes()
    in_workspace.write_bytes(original + b"\0")
    ws.build("//app:hello", ok=False, expect=(
        f"compiler jar SHA-256 mismatch for {in_workspace}", f"expected {candidate_sha256}, found",
    ))
    in_workspace.write_bytes(original)
    ws.build("//app:hello")
    ws.set_tags(tag(compiler_jar="//staged:absent.jar", compiler_sha256=candidate_sha256))
    ws.build("//app:hello", ok=False, expect=(
        f"missing compiler jar: no file at {ws.root / 'staged' / 'absent.jar'}",
    ))
    check(not in_repository_cache(bazel, candidate_sha256), "the local jar entered the repository cache")
    print("ok: a local jar by label resolves; an in-place swap or a missing file fails")

    ws = bazel.workspace(
        "jar-path-swap",
        tag(compiler_jar_path=str(staged), compiler_sha256=candidate_sha256),
    )
    ws.build("//app:hello")
    original = staged.read_bytes()
    staged.write_bytes(original + b"\0")
    try:
        ws.build("//app:hello", ok=False, expect=(
            f"compiler jar SHA-256 mismatch for {staged}", f"expected {candidate_sha256}, found",
        ))
    finally:
        staged.write_bytes(original)
    ws.build("//app:hello")

    missing = bazel.work / "absent" / JAR
    check(in_repository_cache(bazel, catalog_jar_sha256), "the catalog jar should be in the repository cache")
    ws = bazel.workspace("jar-missing", tag(compiler_jar_path=str(missing), compiler_sha256=catalog_jar_sha256))
    ws.build("//app:hello", ok=False, expect=(f"missing compiler jar: no file at {missing}",))
    print("ok: a swapped path jar fails with both digests; a missing jar ignores the repository cache")


def noisy_jvm_cases(bazel: Bazel, candidate: Path, candidate_sha256: str) -> None:
    """Builds through a worker whose JVM logs a warning before its first response."""
    ws = bazel.workspace(
        "noisy-jvm",
        tag(compiler_jar="//staged:" + JAR, compiler_sha256=candidate_sha256),
        staged={JAR: candidate},
        layout=NOISY_JVM_LAYOUT,
    )
    log = ws.root.parent / "execution.json"
    ws.build("//app:hello", "--extra_toolchains=//noisy_jvm:toolchain", f"--strategy={BOSATSU}=worker",
             f"--execution_log_json_file={log}")
    runners = [spawn.get("runner", "") for spawn in ws.compile_spawns(log)]
    check(len(runners) == 1 and "worker" in runners[0], f"expected one worker compile, found runners {runners}")
    # The log is the worker's standard error. Without the warning in it, this
    # JVM no longer warns for these flags and the build above proved nothing.
    logs = [path.read_text() for path in ws.output_base.glob(f"bazel-workers/worker-*-{BOSATSU}.log")]
    check(len(logs) == 1 and JVM_WARNING in logs[0],
          f"expected one worker whose log holds a JVM {JVM_WARNING} line, found {logs}")
    print("ok: a worker whose JVM logs a warning as it starts answers Bazel, with the warning in its log")


def local_manifest_cases(bazel: Bazel, release: dict, version: str, manifest_sha256: str,
                         candidate: Path, candidate_sha256: str) -> None:
    jar_sha256 = release["manifest_json"]["compiler"]["sha256"]
    staged = {MANIFEST: release["manifest"], JAR: release["jar"]}
    # Re-encoding a manifest changes its pin, but the compiler and its
    # supported interface flags must stay the same.
    reformatted = bazel.work / "reformatted" / MANIFEST
    reformatted.parent.mkdir(exist_ok=True)
    reformatted.write_text(json.dumps(release["manifest_json"], sort_keys=True))
    for name, tags, staged_files in [
        ("manifest-label", tag(release_manifest="//staged:" + MANIFEST, manifest_sha256=manifest_sha256,
                               compiler_jar="//staged:" + JAR), staged),
        ("manifest-path", tag(release_manifest_path=str(reformatted),
                              manifest_sha256=sha256(reformatted),
                              compiler_jar_path=str(release["jar"])), None),
        ("catalog-staged", tag(version=version, release_manifest_path=str(release["manifest"]),
                               compiler_jar_path=str(release["jar"]), compiler_sha256=jar_sha256), None),
    ]:
        ws = bazel.workspace(name, tags, staged=staged_files)
        log = ws.root.parent / "execution.json"
        ws.build("//app:hello", f"--disk_cache={bazel.disk_cache}", f"--execution_log_json_file={log}")
        check(ws.outputs() == release["outputs"], f"{name} produced different bytes from the catalog build")
        check(ws.action_key() == release["action_key"], f"{name} and the catalog gave different action keys")
        spawns = ws.compile_spawns(log)
        check(len(spawns) == 1 and spawns[0].get("cacheHit") is True,
              f"expected {name} to hit the catalog build's disk cache, got runners "
              f"{[spawn.get('runner') for spawn in spawns]}")
    print("ok: staged release files match the catalog build, its action key and its cache entry")

    tampered = bazel.work / "tampered" / MANIFEST
    tampered.parent.mkdir(exist_ok=True)
    tampered.write_bytes(release["manifest"].read_bytes() + b"\n")
    for name, tags in [
        ("manifest-tampered", tag(release_manifest_path=str(tampered), manifest_sha256=manifest_sha256,
                                  compiler_jar_path=str(release["jar"]))),
        # With version the local copy replaces the download, so its bytes must
        # still match the catalog pin even though the cache holds the real ones.
        ("catalog-tampered", tag(version=version, release_manifest_path=str(tampered))),
    ]:
        ws = bazel.workspace(name, tags)
        ws.build("//app:hello", ok=False, expect=(
            f"release manifest SHA-256 mismatch for {tampered}: expected {manifest_sha256}, found {sha256(tampered)}",
        ))

    # Starlark reads only the schema version and the compiler pin; the
    # verified jar's own reader rejects everything else.
    verifier = "the compiler's tool verify-toolchain rejected the release manifest: invalid manifest "
    core = release["manifest_json"]["core"]
    for label, edit, expect in [
        ("schema", {"schema_version": 2}, ("invalid toolchain manifest {}: unsupported schema_version 2, expected 1",)),
        ("digest", {"compiler": {"uri": "x", "sha256": "sha256:" + jar_sha256}},
         ("invalid toolchain manifest {}: compiler.sha256 must be 64 lowercase hexadecimal digits",)),
        ("field", {"extra": True}, (verifier, "unknown toolchain manifest fields: extra")),
        ("version", {"core": dict(core, version="alpha")}, (verifier, "couldn't parse semver: alpha")),
        ("sources", {"core_sources": {"not a package": jar_sha256}},
         (verifier, "could not parse not a package into package name")),
    ]:
        invalid = bazel.work / f"invalid-{label}" / MANIFEST
        invalid.parent.mkdir(exist_ok=True)
        invalid.write_text(json.dumps(dict(release["manifest_json"], **edit), indent=2, sort_keys=True))
        ws = bazel.workspace(f"manifest-invalid-{label}", tag(
            release_manifest_path=str(invalid), manifest_sha256=sha256(invalid),
            compiler_jar_path=str(release["jar"]),
        ))
        ws.build("//app:hello", ok=False, expect=tuple(text.format(invalid) for text in expect))

    ws = bazel.workspace("manifest-other-jar-pinned", tag(
        release_manifest_path=str(release["manifest"]), manifest_sha256=manifest_sha256,
        compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256,
    ))
    ws.build("//app:hello", ok=False, expect=(
        f"compiler_sha256 {candidate_sha256} disagrees with the release manifest, which pins the compiler jar to {jar_sha256}",
    ))
    for name, tags in [
        ("manifest-other-jar", tag(release_manifest_path=str(release["manifest"]),
                                   manifest_sha256=manifest_sha256, compiler_jar_path=str(candidate))),
        ("catalog-other-jar", tag(version=version, compiler_jar_path=str(candidate))),
    ]:
        ws = bazel.workspace(name, tags)
        ws.build("//app:hello", ok=False, expect=(
            f"compiler jar SHA-256 mismatch for {candidate}: expected {jar_sha256}, found {candidate_sha256}",
        ))
    print("ok: tampered or invalid manifests and jars from other builds are rejected")


# Non-manual groups in the packages fixture; //app:all and //strict:all build exactly these.
GOOD_GROUPS = [
    "//app:api", "//app:consumer", "//app:ext", "//app:types",
    "//strict:forward", "//strict:leaf", "//strict:private", "//strict:use_sibling", "//strict:use_x", "//strict:wide", "//strict:y",
]

# Manual groups that must fail, with text their diagnostic must contain. The
# matrix is step 0e's, run through bosatsu_packages and its label map.
FAILING_GROUPS = [
    ("//app:consumer_extra_types", ("unused direct interfaces: ", "app/types.bosatsig (//app:types)")),
    ("//strict:use_sibling_extra_y", ("unused direct interfaces: ", "strict/y.bosatsig (//strict:y)")),
    ("//strict:use_x_extra_export", ("unused exported interfaces: ", "strict/y.bosatsig (//strict:y)")),
    ("//strict:forward_missing_export", ("Strict/Forward exposes Strict/Y", "(//strict:y)", "add its provider to exports")),
    ("//strict:named_missing_dep", ("Strict/Named imports Strict/Y", "(//strict:y)", "add its provider to deps")),
    ("//strict:use_x_private", ("unused direct interfaces: ", "strict/private.bosatsig (//strict:private)")),
]


def packages_cases(bazel: Bazel, release: dict, version: str, manifest_sha256: str,
                   candidate: Path, candidate_sha256: str) -> None:
    jar_only = tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256)
    results = {}
    for strategy in ("worker", "sandboxed"):
        ws = bazel.workspace(f"packages-{strategy}", jar_only, layout=PACKAGES_LAYOUT)
        log = ws.root.parent / "execution.json"
        ws.build("//app:all", "//strict:all", f"--strategy={BOSATSU}={strategy}", f"--execution_log_json_file={log}")
        runners = [spawn.get("runner", "") for spawn in ws.compile_spawns(log)]
        check(len(runners) == len(GOOD_GROUPS), f"expected {len(GOOD_GROUPS)} compiles, found {runners}")
        check(all(("worker" in runner) == (strategy == "worker") for runner in runners),
              f"{strategy} builds ran with runners {runners}")
        results[strategy] = ws.group_outputs(GOOD_GROUPS)
    check(results["worker"] == results["sandboxed"], "worker and sandboxed group compiles produced different bytes")
    check(all(results["worker"].values()), "a group produced an empty output")

    # The last workspace selected the jar alone: nothing beyond the compiler
    # was resolved, and dependent compiles read signatures only.
    check(ws.rules_bosatsu_repositories() == ["bosatsu_compiler", "bosatsu_toolchains"],
          f"a jar-only build created {ws.rules_bosatsu_repositories()}")
    check(not list(ws.output_base.glob("external/*+local_config_cc")), "a packages build configured a C toolchain")
    inputs = ws.action_inputs("//app:consumer", COMPILE)
    check(not [path for path in inputs if path.endswith(".bosatsu_package")],
          f"//app:consumer read an implementation bundle: {inputs}")
    for wanted in ("app/Consumer.bosatsu", "app/api.bosatsig", "app/types.bosatsig"):
        check(any(path.endswith(wanted) for path in inputs), f"//app:consumer does not read {wanted}: {inputs}")
    inputs = ws.action_inputs("//strict:use_x", COMPILE)
    signatures = {Path(path).name for path in inputs if path.endswith(".bosatsig")}
    check(signatures == {"wide.bosatsig", "y.bosatsig", "leaf.bosatsig"},
          f"expected the public closure without Private, got {signatures}")
    for target, expect in FAILING_GROUPS:
        for strategy in ("worker", "sandboxed"):
            ws.build(target, f"--strategy={BOSATSU}={strategy}", ok=False, expect=expect)
    ws.build("//prog:main", ok=False, expect=("@bosatsu_toolchains//:core needs a release manifest",))
    print("ok: bosatsu_packages builds groups from signatures alone and enforces the 0e strict-interface matrix")

    # The catalog toolchain supplies core. This is the only build that may
    # download it; the runtime archive must stay unfetched.
    bazel.online = True
    ws = bazel.workspace("packages-catalog", tag(version=version), layout=PACKAGES_LAYOUT)
    ws.build("//prog:main")
    bazel.online = False
    core = release["manifest_json"]["core"]
    runtime = release["manifest_json"]["c_runtime"]
    check(in_repository_cache(bazel, core["sha256"]), "the core library did not come through the downloader")
    check(not in_repository_cache(bazel, runtime["sha256"]), "a packages build downloaded the C runtime")
    inputs = ws.action_inputs("//prog:main", COMPILE)
    check(any(path.endswith("bosatsu_core/core.bosatsig") for path in inputs),
          f"//prog:main does not read the core interface: {inputs}")
    check(not [path for path in inputs if path.endswith(".bosatsu_lib")], f"//prog:main read the core artifact: {inputs}")
    inspect = ws.action_inputs("deps(//prog:main)", INSPECT)
    check(any(path.endswith("bosatsu_core/" + CORE) for path in inspect), f"core projection inputs: {inspect}")
    ws.build("//prog:plain_unused_core", ok=False,
             expect=("unused direct interfaces: ", "core.bosatsig (@bosatsu_toolchains//:core)"))
    expected = ws.group_outputs(["//prog:main"])
    staged_core = release["manifest"].parent / CORE
    shutil.copy2(ws.external_file("bosatsu_core", CORE), staged_core)
    check(sha256(staged_core) == core["sha256"], "the materialized core does not match the manifest")
    print("ok: the catalog core compiles a Bosatsu/Prog group from its interface alone; an unused core edge fails")

    staged = {"release_manifest_path": str(release["manifest"]), "manifest_sha256": manifest_sha256,
              "compiler_jar_path": str(release["jar"])}
    # The catalog build ran its actions as workers; the first staged build
    # runs them sandboxed, so the comparison also covers both strategies.
    for name, tags, flags in [
        ("core-path", tag(version=version, core_library_path=str(staged_core)),
         [f"--strategy={BOSATSU}=sandboxed"]),
        ("core-local-manifest", tag(core_library_path=str(staged_core), **staged), []),
    ]:
        ws = bazel.workspace(name, tags, layout=PACKAGES_LAYOUT)
        ws.build("//prog:main", *flags)
        check(ws.group_outputs(["//prog:main"]) == expected, f"{name} compiled //prog:main to different bytes")

    tampered = bazel.work / "tampered-core" / CORE
    tampered.parent.mkdir(exist_ok=True)
    tampered.write_bytes(staged_core.read_bytes() + b"\0")
    ws = bazel.workspace("core-tampered", tag(version=version, core_library_path=str(tampered)),
                         layout=PACKAGES_LAYOUT)
    ws.build("//prog:main", ok=False, expect=(
        f"core library SHA-256 mismatch for {tampered}: expected {core['sha256']}, found {sha256(tampered)}",
    ))
    ws = bazel.workspace("core-unsupplied", tag(**staged), layout=PACKAGES_LAYOUT)
    ws.build("//app:types")
    if version == "0.0.71":
        ws.build("//app:consumer", ok=False, expect=("exports requires a compiler newer than 0.0.71",))
    ws.build("//prog:main", ok=False, expect=(
        f"the release manifest selects core {core['library_name']} {core['version']}, "
        "but neither core_library nor core_library_path supplies it",
    ))
    print("ok: staged copies of core give the catalog's bytes; a substituted core or a missing one is rejected")


# Groups in the cache fixture. :mid holds two packages, and :top reads :base
# only because Cache/Mid exposes Cache/Base.
CACHE_GROUPS = ("base", "mid", "side", "top")

# Edits to the cache fixture as (file, [(old, new), ...]). Each keeps every
# group well typed.
BODY_EDIT = ("Base.bosatsu", [("  add(i, 1)", "  add(1, i)")])
GROUP_BODY_EDIT = ("MidUtil.bosatsu", [("  add(i, i)", "  add(i, add(i, 0))")])
TYPE_EDIT = ("Base.bosatsu", [
    ("struct Box(v: Int)", "struct Box(v: Int, w: Int)"),
    ("Box(offset(i))", "Box(offset(i), 0)"),
    ("Box(v) = b", "Box(v, _) = b"),
])
EXPORT_EDIT = ("Base.bosatsu", [("export Box(), get, make", "export Box(), extra, get, make\n\nextra = 5")])


def cache_cases(bazel: Bazel, candidate: Path, candidate_sha256: str) -> None:
    jar_only = tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256)
    disk_cache = bazel.work / "cache-cases-disk-cache"
    if disk_cache.exists():
        remove_tree(disk_cache)
    every = {f"//cache:{name}" for name in CACHE_GROUPS}
    groups = sorted(every)

    def build(ws: Workspace) -> tuple[set[str], set[str]]:
        """Builds every group and returns the labels whose compiles ran and those the disk cache served."""
        log = ws.root.parent / "execution.json"
        ws.build("//cache:all", f"--disk_cache={disk_cache}", f"--execution_log_json_file={log}")
        spawns = json_objects(log.read_text())
        mnemonics = {action_kind(spawn) for spawn in spawns}
        check(mnemonics <= {COMPILE}, f"a group build ran {sorted(mnemonics - {COMPILE})} actions")
        return ({s["targetLabel"] for s in spawns if not s.get("cacheHit")},
                {s["targetLabel"] for s in spawns if s.get("cacheHit")})

    def expect(ws: Workspace, what: str, ran: set[str], hit: set[str]) -> None:
        actual = build(ws)
        check(actual == (ran, hit),
              f"{what}: expected compiles {sorted(ran)} to run and {sorted(hit)} to hit the disk cache, "
              f"but {sorted(actual[0])} ran and {sorted(actual[1])} hit")

    def edit(ws: Workspace, change: tuple[str, list[tuple[str, str]]]):
        """Applies an edit and returns a function that restores the file."""
        path = ws.root / "cache" / change[0]
        original = path.read_text()
        text = original
        for old, new in change[1]:
            check(text.count(old) == 1, f"the cache fixture's {change[0]} no longer contains {old!r} once")
            text = text.replace(old, new)
        path.write_text(text)
        return lambda: path.write_text(original)

    ws = bazel.workspace("cache", jar_only, layout=CACHE_LAYOUT)
    expect(ws, "a cold build", every, set())
    cold = ws.group_outputs(groups)
    expect(ws, "a no-op build", set(), set())

    # A body edit recompiles its own group, whose signature bytes stay the
    # same, so no dependent compile runs. Reverting it is a disk cache hit.
    for change, group in [(BODY_EDIT, "base"), (GROUP_BODY_EDIT, "mid")]:
        what = f"a body edit to {change[0]}"
        restore = edit(ws, change)
        expect(ws, what, {f"//cache:{group}"}, set())
        edited = ws.group_outputs(groups)
        check(edited[f"cache/{group}.bosatsig"] == cold[f"cache/{group}.bosatsig"], f"{what} changed {group}.bosatsig")
        check(edited[f"cache/{group}.bosatsu_package"] != cold[f"cache/{group}.bosatsu_package"],
              f"{what} left {group}.bosatsu_package unchanged")
        restore()
        expect(ws, f"reverting {what}", set(), {f"//cache:{group}"})
        check(ws.group_outputs(groups) == cold, f"reverting {what} left outputs that differ from the cold build")

    # An interface edit recompiles every group that reads the interface: :top
    # imports only Cache/Mid, but Cache/Mid exposes Cache/Base. Whole
    # signatures are inputs, so an unused new export does the same until the
    # optional select-interfaces narrowing exists.
    for change, what in [(TYPE_EDIT, "an edit to an exposed type"), (EXPORT_EDIT, "a new unused export")]:
        restore = edit(ws, change)
        expect(ws, what, every, set())
        check(ws.group_outputs(groups)["cache/base.bosatsig"] != cold["cache/base.bosatsig"],
              f"{what} left base.bosatsig unchanged")
        restore()
        expect(ws, f"reverting {what}", set(), every)
        check(ws.group_outputs(groups) == cold, f"reverting {what} left outputs that differ from the cold build")

    # Another output base with the same disk cache compiles nothing.
    fresh = bazel.workspace("cache-fresh", jar_only, layout=CACHE_LAYOUT)
    expect(fresh, "a cold build in a fresh output base", set(), every)
    check(fresh.group_outputs(groups) == cold, "the disk cache served different bytes from the cold build")
    print("ok: body edits recompile only their group; interface edits recompile exactly their readers")
    print("ok: reverted edits and fresh output bases are served from the disk cache")


def mapped_cache_cases(bazel: Bazel, version: str, candidate: Path, candidate_sha256: str,
                       report: Path | None) -> None:
    """Compare cold catalog builds across CI hosts and keep compiler bytes in the key."""
    ws = bazel.workspace("mapped-cache", tag(version=version), layout=CACHE_LAYOUT)
    groups = [f"//cache:{name}" for name in CACHE_GROUPS]
    # Exercise the shared Java UTF-8 locale on both hosts.
    package = ws.root / "cache"
    (package / "Base.bosatsu").rename(package / "Base_水.bosatsu")
    build_file = package / "BUILD.bazel"
    current = build_file.read_text().replace("Base.bosatsu", "Base_水.bosatsu")
    # The old catalog compiler needs every signature as a direct dep.
    # Restore the exports edge for the candidate to exercise inherited paths.
    if version == "0.0.71":
        build_file.write_text(current.replace('    exports = [":base"],\n', '')
                              .replace('deps = [":mid"]', 'deps = [":base", ":mid"]'))
    else:
        build_file.write_text(current)

    def build(suffix: str, hit: bool) -> list[dict]:
        log = ws.root.parent / f"{suffix}.json"
        ws.build("//cache:all", "--experimental_output_paths=strip", f"--platform_suffix={suffix}",
                 "--worker_sandboxing", f"--disk_cache={ws.root.parent}/disk-cache",
                 f"--experimental_remote_scrubbing_config={RULES}/bosatsu-jdk17.textproto",
                 f"--execution_log_json_file={log}")
        spawns = ws.compile_spawns(log)
        actual = [(s["targetLabel"], s["cacheHit"]) for s in spawns]
        check(sorted(actual) == [(label, hit) for label in groups],
              f"{suffix}: expected cacheHit={hit} for every group, got {actual}")
        return spawns

    # The candidate assemblies may differ across CI hosts. Use the identical
    # catalog jar and an empty disk cache on each host for the comparison.
    cold = build("cold", False)
    outputs = ws.group_outputs(groups)
    if report:
        report.write_text(json.dumps({
            "actions": {s["targetLabel"]: s["digest"]["hash"] for s in cold},
            "outputs": {path: hashlib.sha256(data).hexdigest() for path, data in outputs.items()},
        }, sort_keys=True) + "\n")
    build("warm", True)
    check(ws.group_outputs(groups) == outputs, "mapped package cache returned different bytes")
    ws.set_tags(tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256))
    build_file.write_text(current)
    build("changed-jar", False)
    build("candidate-warm", True)
    print("ok: mapped package actions share cached results across output prefixes and miss on a new jar")


def c_dependency_sha256s() -> list[str]:
    """The SHA-256 of each upstream C source archive in the catalog."""
    digests = re.findall(r'"blake3:[0-9a-f]{64}": "([0-9a-f]{64})"', CATALOG.read_text())
    check(len(digests) >= 2, f"no C dependency pins found in {CATALOG}")
    return digests


def cross_target() -> tuple[str, int]:
    """A zig platform this host cannot run, with its ELF e_machine value."""
    if sys.platform.startswith("linux") and platform.machine().lower() in ("x86_64", "amd64"):
        return "linux_arm64", 0xB7
    return "linux_amd64", 0x3E


def rewrite_runtime(source: Path, dest: Path, edit=None) -> Path:
    """Repacks a runtime archive, optionally editing c_runtime/deps.json, so its bytes differ."""
    dest.parent.mkdir(parents=True, exist_ok=True)
    with tarfile.open(source, "r:gz") as old, tarfile.open(dest, "w:gz", compresslevel=1) as new:
        for member in old.getmembers():
            data = old.extractfile(member).read() if member.isfile() else None
            if data is not None and edit and member.name.endswith("c_runtime/deps.json"):
                data = edit(data)
                member.size = len(data)
            new.addfile(member, io.BytesIO(data) if data is not None else None)
    return dest


def write_manifest(path: Path, manifest: dict) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(manifest, indent=2, sort_keys=True))
    return path


def native_cases(bazel: Bazel, release: dict, version: str, manifest_sha256: str,
                 candidate: Path, candidate_sha256: str) -> None:
    runtime = release["manifest_json"]["c_runtime"]
    # A cache of their own, empty at the start, so the first build runs
    # every C compile and leaves its dependency file: Bazel does not restore
    # those from a cache.
    disk_cache = bazel.work / "native-disk-cache"
    if disk_cache.exists():
        remove_tree(disk_cache)

    # The only build that may download the runtime, its C sources and the
    # C toolchain.
    bazel.online = True
    ws = bazel.workspace("native-catalog", tag(version=version), layout=NATIVE_LAYOUT, c_toolchain=True)
    ws.test("//native:smoke", "@bosatsu_toolchains//:runtime_test", "//app:hello", f"--disk_cache={disk_cache}")
    bazel.online = False
    for digest in [runtime["sha256"], *c_dependency_sha256s()]:
        check(in_repository_cache(bazel, digest), f"{digest} did not come through the downloader")
    check(not list(ws.output_base.glob("external/*+local_config_cc")), "a native build configured a host C toolchain")
    # Each compile's dependency file lists every header it read. Run this
    # before any other configuration writes to the same output directory.
    depfiles = sorted(ws.output_base.glob("execroot/_main/bazel-out/*/bin/**/_objs/**/*.d"))
    names = {"/".join(depfile.parts[-3:]) for depfile in depfiles}
    for wanted in ("_objs/gc/gc.d", "_objs/libuv/core.d", "_objs/runtime/bosatsu_runtime.d", "_objs/smoke/smoke.d"):
        check(wanted in names, f"no dependency file {wanted} among {sorted(names)}")
    host_headers = sorted({
        path
        for depfile in depfiles
        for path in depfile.read_text().replace("\\\n", " ").split()
        if path.startswith("/")
    })
    check(not host_headers, f"native compiles read files outside Bazel's inputs: {host_headers[:10]}")
    staged_runtime = release["manifest"].parent / C_RUNTIME
    shutil.copy2(bazel.repository_cache / "content_addressable" / "sha256" / runtime["sha256"] / "file", staged_runtime)
    print("ok: the catalog runtime, BDWGC and libuv build with the pinned zig toolchain; both C tests pass")

    # Keep --disk_cache: dropping it would discard what the last build took
    # from the cache and rerun those actions.
    log = ws.root.parent / "execution-define.json"
    ws.build("//native:smoke", "//app:hello", "--copt=-DRULES_BOSATSU_HARNESS=1",
             f"--disk_cache={disk_cache}", f"--execution_log_json_file={log}")
    ran = {action_kind(spawn) for spawn in json_objects(log.read_text()) if spawn.get("cacheHit") is not True}
    check(CPP_COMPILE in ran and COMPILE not in ran,
          f"changing a C define ran {sorted(m for m in ran if m)}; expected C compiles and no {COMPILE}")
    target, machine = cross_target()
    ws.build("//native:smoke", f"--platforms=@zig_sdk//platform:{target}")
    header = (ws.root / "bazel-bin" / "native" / "smoke").read_bytes()[:20]
    check(header[:4] == b"\x7fELF" and int.from_bytes(header[18:20], "little") == machine,
          f"the {target} cross-build did not produce an ELF binary for it: {header!r}")
    # The release recipe builds optimized; aliasing or timing bugs show there.
    ws.test("--compilation_mode=opt", "//native:smoke", "@bosatsu_toolchains//:runtime_test")
    print(f"ok: a C define change recompiles no Bosatsu group; a {target} cross-build produces its binary; "
          "both C tests pass optimized")

    staged = {"release_manifest_path": str(release["manifest"]), "manifest_sha256": manifest_sha256,
              "compiler_jar_path": str(release["jar"])}
    for name, tags, staged_files in [
        ("runtime-path", tag(version=version, c_runtime_archive_path=str(staged_runtime)), None),
        ("runtime-label", tag(c_runtime_archive="//staged:" + C_RUNTIME, **staged), {C_RUNTIME: staged_runtime}),
    ]:
        ws = bazel.workspace(name, tags, staged=staged_files, layout=NATIVE_LAYOUT, c_toolchain=True)
        log = ws.root.parent / "execution.json"
        ws.test("//native:smoke", f"--disk_cache={disk_cache}", f"--execution_log_json_file={log}")
        compiles = [spawn for spawn in json_objects(log.read_text()) if action_kind(spawn) == CPP_COMPILE]
        missed = sorted({spawn.get("targetLabel", "") for spawn in compiles if spawn.get("cacheHit") is not True})
        check(compiles and not missed, f"{name} recompiled C the catalog build had cached: {missed}")
    print("ok: staged runtime archives, with the catalog or a local manifest, reuse the catalog build's C objects")

    # The rejections share one output base, so the C toolchain is set up once.
    inputs = bazel.work / "runtime-inputs"
    swapped = rewrite_runtime(staged_runtime, inputs / "swapped" / C_RUNTIME)
    unknown = "blake3:" + "0" * 64
    unpinned = rewrite_runtime(staged_runtime, inputs / "unpinned" / C_RUNTIME, edit=lambda data: re.sub(
        rb'"blake3:433979d1[0-9a-f]{56}"', f'"{unknown}"'.encode(), data,
    ))
    # A manifest can pin any archive, but a release jar embeds the BLAKE3 of
    # the archive it was built with and rejects any other.
    disagreeing = write_manifest(inputs / "disagreeing" / MANIFEST, dict(
        release["manifest_json"], c_runtime=dict(runtime, sha256=sha256(swapped)),
    ))
    # The candidate embeds no runtime digest, so it accepts the archive its
    # manifest pins, and deps.json is read next.
    candidate_manifest = write_manifest(inputs / "unpinned" / MANIFEST, dict(
        release["manifest_json"],
        compiler=dict(release["manifest_json"]["compiler"], sha256=candidate_sha256),
        c_runtime=dict(runtime, sha256=sha256(unpinned)),
    ))
    missing = inputs / "absent" / C_RUNTIME
    ws = bazel.workspace("runtime-rejected", tag(version=version, c_runtime_archive_path=str(missing)),
                         layout=NATIVE_LAYOUT, c_toolchain=True)
    ws.build("//app:hello")
    check("bosatsu_c_runtime" not in ws.rules_bosatsu_repositories(), "a Predef-only build fetched the C runtime")
    # A jar built for another runtime, under its own manifest, misses the
    # compile the release jar just ran: every compile reads the jar.
    log = ws.root.parent / "execution-jar.json"
    ws.set_tags(tag(release_manifest_path=str(candidate_manifest), manifest_sha256=sha256(candidate_manifest),
                    compiler_jar_path=str(candidate)))
    ws.build("//app:hello", f"--execution_log_json_file={log}")
    check(len(ws.compile_spawns(log)) == 1, "a different compiler jar reused the release jar's compile")
    for tags, expect in [
        (tag(version=version, c_runtime_archive_path=str(missing)),
         (f"missing C runtime archive: no file at {missing}",)),
        (tag(version=version, c_runtime_archive_path=str(swapped)),
         (f"C runtime archive SHA-256 mismatch for {swapped}: expected {runtime['sha256']}, found {sha256(swapped)}",)),
        (tag(release_manifest_path=str(disagreeing), manifest_sha256=sha256(disagreeing),
             compiler_jar_path=str(release["jar"]), c_runtime_archive_path=str(swapped)),
         (f"the compiler's tool verify-toolchain rejected the C runtime archive {swapped}: ",
          "runtime archive hash mismatch for ", ": advertised blake3:")),
        (tag(release_manifest_path=str(candidate_manifest), manifest_sha256=sha256(candidate_manifest),
             compiler_jar_path=str(candidate), c_runtime_archive_path=str(unpinned)),
         (f'the C runtime archive {unpinned} selects libuv 1.52.1 by "{unknown}", which rules_bosatsu does not pin',)),
        (tag(**staged),
         (f"the release manifest selects the C runtime archive {runtime['sha256']}, "
          "but neither c_runtime_archive nor c_runtime_archive_path supplies it",)),
        (tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256),
         ("@bosatsu_toolchains//:runtime needs a release manifest",)),
    ]:
        ws.set_tags(tags)
        ws.build("//native:smoke", ok=False, expect=expect)
    print("ok: missing, swapped, disagreeing, unpinned and unsupplied runtime archives are rejected; "
          "Predef-only groups never fetch the runtime; another jar recompiles them")

def write_chain(ws: Workspace, length: int) -> None:
    """Writes //chain: groups c0 to c{length-1}, each importing the one before, and a test of the last."""
    package = ws.root / "chain"
    if package.exists():
        shutil.rmtree(package)
    package.mkdir()
    build = ['load("@rules_bosatsu//:defs.bzl", "bosatsu_packages", "bosatsu_test")\n']
    for i in range(length):
        last = i == length - 1
        source = f"package Chain/C{i}\n\n"
        if i:
            source += f"from Chain/C{i - 1} import v{i - 1}\n\n"
        source += f"export v{i}\n\nv{i} = {f'add(v{i - 1}, 1)' if i else '0'}\n"
        if last:
            source += f'\nchecks = Assertion(eq_Int(v{i}, {i}), "the chain has {length} links")\n'
        (package / f"C{i}.bosatsu").write_text(source)
        deps = f'    deps = [":c{i - 1}"],\n' if i else ""
        build.append(f'\nbosatsu_packages(\n    name = "c{i}",\n    srcs = ["C{i}.bosatsu"],\n{deps})\n')
    build.append(f'\nbosatsu_test(\n    name = "chain_test",\n    size = "small",\n    packages = ":c{length - 1}",\n)\n')
    (package / "BUILD.bazel").write_text("".join(build))


# What the relocation cases compare: compile, core projection and C emission
# outputs, by path under bazel-bin.
CORE_OUTPUTS = "external/rules_bosatsu++bosatsu+bosatsu_core/"
RELOCATED_OUTPUTS = (
    "suites/math.bosatsu_package", "suites/math.bosatsig", "suites/prog.bosatsu_package", "suites/prog.bosatsig",
    "suites/math_test.c", "suites/prog_test.c", CORE_OUTPUTS + "core.bosatsig", CORE_OUTPUTS + "core.exposures.json",
    "programs/main.bosatsu_package", "programs/prog.bosatsu_package", "programs/demo.c", "programs/source_demo.c",
)
# The linked executables those cases also compare.
RELOCATED_EXECUTABLES = ("suites/math_test", "suites/prog_test", "programs/demo", "programs/source_demo")


def native_tests_workspace(bazel: Bazel, name: str, tags: str) -> Workspace:
    """Writes a workspace with the suites and programs fixtures and the zig C toolchain.

    //programs:prog compiles the Prog.bosatsu that checkout_toolchain pins as
    a core source, so this copies it rather than keeping a second copy in the
    fixture, and writes ModifiedProg.bosatsu as that source plus a comment.
    """
    ws = bazel.workspace(name, tags, layout=NATIVE_TESTS_LAYOUT, c_toolchain=True)
    source = CORE_PROG_SOURCE.read_bytes()
    (ws.root / "programs" / "Prog.bosatsu").write_bytes(source)
    (ws.root / "programs" / "ModifiedProg.bosatsu").write_bytes(source + b"\n# not the release's source\n")
    return ws


def relocation_cases(bazel: Bazel, tags: str) -> None:
    """Checks that no action depends on where the workspace or its outputs live.

    Remote caches and executors share action results between machines, so an
    action's key and its outputs must not hold an absolute path, and outputs
    should not hold the configuration's output directory either.
    """
    disk_cache = bazel.work / "relocation-disk-cache"
    if disk_cache.exists():
        remove_tree(disk_cache)
    targets = ("//suites:math_test", "//suites:prog_test", "//programs:demo", "//programs:source_demo")
    built = {}
    for name in ("relocation-a", "relocation-b"):
        ws = native_tests_workspace(bazel, name, tags)
        log = ws.root.parent / "execution.json"
        # A cache hit leaves intermediate outputs in the cache unless asked for.
        ws.build(*targets, f"--disk_cache={disk_cache}", "--remote_download_outputs=all",
                 f"--execution_log_json_file={log}")
        spawns = json_objects(log.read_text())
        built[name] = {path: (ws.root / "bazel-bin" / path).read_bytes()
                       for path in RELOCATED_OUTPUTS + RELOCATED_EXECUTABLES}
    # The second workspace has another execution root, output base and
    # sandbox, so any absolute path in a command line, environment or
    # generated input file would miss the cache.
    mnemonics = {action_kind(s) for s in spawns}
    missed = sorted({(action_kind(s), s.get("targetLabel", "")) for s in spawns if not s.get("cacheHit")})
    check({COMPILE, INSPECT, EMIT, CPP_COMPILE, "CppLink"} <= mnemonics,
          f"the relocated build ran only {sorted(m for m in mnemonics if m)}")
    check(not missed, f"a workspace at another path missed the disk cache for {missed}")
    check(built["relocation-a"] == built["relocation-b"], "a workspace at another path built different bytes")

    # Change the output prefix and turn on path mapping. The compiler and
    # every JSON input must agree on mapped paths, including core signatures.
    # Request only generated C so this check is independent of C toolchains.
    log = ws.root.parent / "execution-suffix.json"
    mapped = [*targets, "--output_groups=bosatsu_c", "--experimental_output_paths=strip",
              "--worker_sandboxing", f"--disk_cache={disk_cache}", "--remote_download_outputs=all",
              f"--execution_log_json_file={log}"]
    ws.build(*mapped, "--platform_suffix=relocated")
    ran = {action_kind(s) for s in json_objects(log.read_text()) if not s.get("cacheHit")}
    check({COMPILE, INSPECT, EMIT} <= ran, f"the relocated configuration ran only {sorted(m for m in ran if m)}")
    moved = list((ws.root / "bazel-out").glob("*-relocated/bin"))
    check(len(moved) == 1, f"expected one *-relocated output directory, found {moved}")
    forbidden = [b"bazel-out", str(bazel.work).encode(), str(bazel.work.resolve()).encode()]
    for path in RELOCATED_OUTPUTS:
        data = (moved[0] / path).read_bytes()
        check(data == built["relocation-a"][path], f"{path} depends on the output directory's name")
        found = [text.decode() for text in forbidden if text in data]
        check(not found, f"{path} records {found}")
    ws.build(*mapped, "--platform_suffix=mapped")
    spawns = [s for s in json_objects(log.read_text()) if s.get("mnemonic") == BOSATSU]
    check({action_kind(s) for s in spawns} == {COMPILE, INSPECT, EMIT} and all(s.get("cacheHit") for s in spawns),
          f"mapped build missed the cache: {[(s['targetLabel'], action_kind(s)) for s in spawns if not s.get('cacheHit')]}")
    print("ok: relocation preserves outputs and mapped compiles, core inspection and C emission share cache entries")


UNRELEASED_URI_BASE = "https://example.invalid/unreleased/"


def checkout_files(*paths: str) -> list[str]:
    """Tracked and new files under paths, but not ignored ones such as build outputs."""
    listed = subprocess.run(
        ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard", "--", *paths],
        cwd=REPO, capture_output=True, text=True, check=True,
    ).stdout.split("\0")
    return sorted({name for name in listed if name and (REPO / name).is_file()})


def checkout_runtime(bazel: Bazel) -> Path:
    """Archives c_runtime as it is, as the release workflow does."""
    runtime = bazel.work / "checkout-runtime" / "bosatsu-c-runtime-checkout.tar.gz"
    # Once for each run: a work directory kept from an earlier run may hold
    # the archive of a c_runtime that has changed since.
    if bazel.checkout_runtime_archive is None:
        runtime.parent.mkdir(parents=True, exist_ok=True)
        with tarfile.open(runtime, "w:gz") as archive:
            for name in checkout_files("c_runtime"):
                archive.add(REPO / name, arcname=name, recursive=False)
        bazel.checkout_runtime_archive = runtime
    return bazel.checkout_runtime_archive


def checkout_toolchain(bazel: Bazel, candidate: Path) -> str:
    """Builds the toolchain a release of this checkout would publish.

    As the release workflow does, the candidate jar publishes core_alpha from
    test_workspace, c_runtime is archived as it is, and
    scripts/write_toolchain_manifest.py pins the three. Returns the tag that
    selects them as local files. Publishing fetches the previous core_alpha
    to check its version, and runs on a copy because it advances the
    library's version in its config.
    """
    out = bazel.work / "checkout-toolchain"
    if out.exists():
        remove_tree(out)
    (out / "lib").mkdir(parents=True)
    runtime = checkout_runtime(bazel)
    copy = out / "repo"
    for name in checkout_files("bosatsu_libs.json", "test_workspace"):
        (copy / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(REPO / name, copy / name)
    git_sha = subprocess.run(["git", "rev-parse", "HEAD"], cwd=REPO, capture_output=True, text=True,
                             check=True).stdout.strip()
    env = dict(os.environ, REPO_ROOT=str(copy), OUTDIR=str(out / "lib"), BOSATSU_JAR=str(candidate),
               URI_BASE=UNRELEASED_URI_BASE, GIT_SHA=git_sha)
    published = subprocess.run(["bash", str(REPO / "scripts" / "publish_bosatsu_libs.sh")],
                               cwd=copy, env=env, capture_output=True, text=True)
    check(published.returncode == 0,
          f"the candidate jar could not publish core_alpha:\n{published.stdout}{published.stderr}")
    cores = sorted((out / "lib").glob("core_alpha-*.bosatsu_lib"))
    check(len(cores) == 1, f"expected one core_alpha library, found {cores}")
    manifest = out / MANIFEST
    written = subprocess.run([
        sys.executable, str(REPO / "scripts" / "write_toolchain_manifest.py"),
        "--compiler-jar", str(candidate), "--core-library", str(cores[0]), "--runtime-archive", str(runtime),
        "--core-source", str(CORE_PROG_SOURCE),
        "--uri-base", UNRELEASED_URI_BASE, "--out", str(manifest),
    ], capture_output=True, text=True)
    check(written.returncode == 0, f"could not write the checkout manifest:\n{written.stdout}{written.stderr}")
    print(f"ok: built the checkout's toolchain: {cores[0].name} and its C runtime archive")
    return tag(release_manifest_path=str(manifest), manifest_sha256=sha256(manifest),
               compiler_jar_path=str(candidate), core_library_path=str(cores[0]),
               c_runtime_archive_path=str(runtime))


def published_test_cases(bazel: Bazel, release: dict, version: str, candidate: Path, candidate_sha256: str) -> None:
    """Checks which targets need the catalog release's core.

    bosatsu_test needs a compiler newer than the catalog's, so the candidate
    jar stands in for it. The generated C needs the same checkout's runtime.
    An earlier case staged the core, so this runs offline.
    """
    runtime = checkout_runtime(bazel)
    manifest = write_manifest(bazel.work / "published-test-inputs" / MANIFEST, dict(
        release["manifest_json"],
        compiler=dict(release["manifest_json"]["compiler"], sha256=candidate_sha256),
        c_runtime=dict(release["manifest_json"]["c_runtime"], sha256=sha256(runtime)),
    ))
    tags = tag(release_manifest_path=str(manifest), manifest_sha256=sha256(manifest),
               compiler_jar_path=str(candidate),
               core_library_path=str(release["manifest"].parent / CORE),
               c_runtime_archive_path=str(runtime))
    ws = native_tests_workspace(bazel, "published-tests", tags)
    output = ws.test("//suites:math_test")
    check(re.search(r"^//suites:math_test\s.*PASSED", output, re.M), f"math_test did not pass:\n{output}")
    if release["manifest_json"]["core"]["version"] == "9.0.2":
        # Even a group importing only Prog must verify the whole core before
        # the compiler can assume the current Int64 intrinsic signatures.
        for target in ("//suites:prog_test", "//programs:demo"):
            ws.build(target, ok=False, expect=(
                "cannot decode library core_alpha 9.0.2",
                "shift_left_Int64 must have type (Int64, Int64) -> Int64, found (Int64, Int) -> Int64",
            ))
        print("ok: a Predef-only test passes and core imports reject the obsolete Int64 shift signatures")
        return

    output = ws.test("//suites:prog_test")
    check(re.search(r"^//suites:prog_test\s.*PASSED", output, re.M), f"prog_test did not pass:\n{output}")
    prog_log = (ws.root / "bazel-testlogs" / "suites" / "prog_test" / "test.log").read_text()
    check(all(text in prog_log for text in ("Demo/Counter", "Demo/Parity", "3 tests, ")) and "failure" not in prog_log,
          f"unexpected //suites:prog_test log:\n{prog_log}")
    run_program(ws, "//programs:demo", 7)
    print(f"ok: bosatsu_test runs Test and ProgTest suites, and a bosatsu_binary exits 7, against the published "
          f"{version} core and the checkout's C runtime")


def test_cases(bazel: Bazel, tags: str, candidate: Path, candidate_sha256: str) -> None:
    # The checkout's own compiler, core and C runtime, so tests follow
    # changes that the published core and runtime do not have yet.
    ws = native_tests_workspace(bazel, "tests", tags)

    passing = ("//suites:math_test", "//suites:prog_test", "//suites:files_test", "//suites:parallel_test")
    output = ws.test(f"--strategy={BOSATSU}=worker", "//suites:math_test")
    check("//suites:math_test" in output and "PASSED" in output, f"//suites:math_test did not pass:\n{output}")
    output = ws.test("//suites/...")
    for target in passing:
        check(re.search(rf"^{re.escape(target)}\s.*PASSED", output, re.M), f"{target} did not pass:\n{output}")
    check(not re.search(r"(failing|ordering|use|same_\w+)_test", output), f"`bazel test //suites/...` ran a manual test:\n{output}")
    logs = ws.root / "bazel-testlogs" / "suites"
    math_log = (logs / "math_test" / "test.log").read_text()
    check("Demo/Math" in math_log and "1 test, " in math_log, f"unexpected //suites:math_test log:\n{math_log}")
    # The runner prints each package it runs; Demo/Words has no tests.
    prog_log = (logs / "prog_test" / "test.log").read_text()
    check(all(text in prog_log for text in ("Demo/Counter", "Demo/Parity", "3 tests, "))
          and "Demo/Words" not in prog_log and "failure" not in prog_log,
          f"unexpected //suites:prog_test log:\n{prog_log}")
    files_log = (logs / "files_test" / "test.log").read_text()
    check("Demo/Greeting" in files_log and "1 test, " in files_log and "failure" not in files_log,
          f"unexpected //suites:files_test log:\n{files_log}")
    runfiles = (ws.root / "bazel-bin" / "suites" / "files_test.runfiles_manifest").read_text()
    check("_main/suites/greeting.txt " in runfiles, f"greeting.txt is not in the runfiles:\n{runfiles}")
    parallel_log = (logs / "parallel_test" / "test.log").read_text()
    check("Demo/Parallel" in parallel_log and "1 test, " in parallel_log and "failure" not in parallel_log,
          f"unexpected //suites:parallel_test log:\n{parallel_log}")
    print("ok: targeted and wildcard bazel test run private Test and ProgTest suites, in every package of a "
          "group that has one, including core's Prog and file externals reading a runfile and compute "
          "workers running Bosatsu/Prog/Concurrent jobs")

    # native_cases runs the published archive's test.c. This is the
    # checkout's, which also covers the worker pools and a run's teardown
    # with the flags Bazel gives the runtime, BDWGC and libuv.
    ws.test("@bosatsu_toolchains//:runtime_test")
    ws.test("--compilation_mode=opt", "@bosatsu_toolchains//:runtime_test", "//suites:parallel_test")
    print("ok: the checkout's c_runtime/test.c passes as Bazel builds it, and so does the compute worker "
          "suite, both optimized as well")

    ws.run("test", "--test_output=errors", "//suites:failing_test", ok=False)
    failing_log = (logs / "failing_test" / "test.log").read_text()
    check("failure: private_answer(41) is 43" in failing_log and "1 failed" in failing_log,
          f"unexpected //suites:failing_test log:\n{failing_log}")
    ws.build("//suites:use", "//suites:same_file", "//suites:same_package")
    for target, expect in [
        ("//suites:use_test", ("no tests found in ", "(//suites:use)")),
        ("//suites:ordering_test", ("Demo/Ordering: found top-level Test value(s) after ProgTest first: second",)),
        ("//suites:same_file_test",
         ("duplicate implementation of Demo/Dup in ", "(//suites:dup_a)", "(//suites:dup_b)")),
        ("//suites:same_package_test",
         ("duplicate implementation of Demo/Dup in ", "(//suites:dup_a)", "(//suites:dup_other)")),
    ]:
        ws.build(target, ok=False, expect=expect)
    print("ok: a failing assertion fails its test; a testless group, a plain Test after a ProgTest and a package "
          "two groups supply fail C emission, naming the groups")

    # A worker and a sandboxed action emit the same C. Only the C is built.
    emitted = {}
    for strategy in ("worker", "sandboxed"):
        other = native_tests_workspace(bazel, f"tests-emit-{strategy}", tags)
        log = other.root.parent / "execution.json"
        flags = [f"--strategy={BOSATSU}={strategy}"]
        if strategy == "worker":
            flags.append(f"--worker_max_instances={BOSATSU}=1")
        other.build("--output_groups=bosatsu_c", *flags, *passing, f"--execution_log_json_file={log}")
        spawns = [spawn for spawn in json_objects(log.read_text()) if spawn.get("mnemonic") == BOSATSU]
        runners = [spawn.get("runner", "") for spawn in spawns if action_kind(spawn) == EMIT]
        check(len(runners) == len(passing) and all(("worker" in r) == (strategy == "worker") for r in runners),
              f"{strategy} emission ran with runners {runners}")
        if strategy == "worker":
            check({action_kind(spawn) for spawn in spawns} == {COMPILE, INSPECT, EMIT},
                  "expected compilation and library inspection in the C emission fixture")
            check(all("worker" in spawn.get("runner", "") for spawn in spawns),
                  "a compiler action ran outside the worker")
            workers = list(other.output_base.glob(f"bazel-workers/worker-*-{BOSATSU}.log"))
            check(len(workers) == 1, f"expected one JVM across compilation, inspection and C emission, found {workers}")
        emitted[strategy] = {t: (other.root / "bazel-bin" / "suites" / (t.split(":")[1] + ".c")).read_bytes()
                             for t in passing}
    check(emitted["worker"] == emitted["sandboxed"], "worker and sandboxed emission produced different C")
    print("ok: worker and sandboxed C emission produce the same bytes")

    # A private assertion edit recompiles its own group and re-emits the
    # test, but the signature is unchanged, so no dependent group compiles.
    math = ws.root / "suites" / "Math.bosatsu"
    signature = (ws.root / "bazel-bin" / "suites" / "math.bosatsig").read_bytes()
    original = math.read_text()
    math.write_text(original.replace("eq_Int(twice(3), 6)", "eq_Int(twice(4), 8)"))
    log = ws.root.parent / "execution-assertion.json"
    ws.test("//suites:math_test", "//suites:use", f"--execution_log_json_file={log}")
    spawns = json_objects(log.read_text())
    compiled = sorted(s["targetLabel"] for s in spawns if action_kind(s) == COMPILE)
    emitted_for = sorted(s["targetLabel"] for s in spawns if action_kind(s) == EMIT)
    check(compiled == ["//suites:math"] and emitted_for == ["//suites:math_test"],
          f"a private assertion edit compiled {compiled} and emitted C for {emitted_for}")
    check((ws.root / "bazel-bin" / "suites" / "math.bosatsig").read_bytes() == signature,
          "a private assertion edit changed math.bosatsig")
    math.write_text(original)

    # A data edit reruns the test that reads it and nothing else.
    greeting = ws.root / "suites" / "greeting.txt"
    greeting.write_text("hello again from the runfiles\n")
    log = ws.root.parent / "execution-data.json"
    ws.test("//suites:files_test", f"--execution_log_json_file={log}")
    # Bazel writes test.xml with a second TestRunner spawn when the test
    # itself does not.
    spawns = json_objects(log.read_text())
    ran = sorted({(action_kind(s), s.get("targetLabel", "")) for s in spawns})
    runs = [s for s in spawns if "suites/files_test" in s.get("commandArgs", [])]
    check(ran == [("TestRunner", "//suites:files_test")] and len(runs) == 1,
          f"a data-only edit ran {ran}, running the test {len(runs)} times")
    print("ok: a private assertion edit recompiles only its group; a data edit reruns only the test")

    # Emission reads one implementation per group and no signatures, so its
    # inputs grow by exactly the added groups. Building groups emits nothing.
    counts = {}
    for length in (CHAIN, 2 * CHAIN):
        write_chain(ws, length)
        inputs = ws.action_inputs("//chain:chain_test", EMIT)
        bundles = [path for path in inputs if path.endswith(".bosatsu_package")]
        check(len(bundles) == length, f"the {length}-group test reads {len(bundles)} implementations: {bundles}")
        check(not [path for path in inputs if path.endswith(".bosatsig")], f"emission read signatures: {inputs}")
        counts[length] = len(inputs)
        log = ws.root.parent / f"execution-chain-{length}.json"
        ws.build(f"//chain:c{length - 1}", f"--execution_log_json_file={log}")
        mnemonics = {action_kind(s) for s in json_objects(log.read_text())}
        check(mnemonics == {COMPILE}, f"building the {length}-group chain ran {sorted(mnemonics)}")
        ws.test("//chain:chain_test")
    check(counts[2 * CHAIN] - counts[CHAIN] == CHAIN,
          f"emission inputs grew from {counts[CHAIN]} to {counts[2 * CHAIN]} for {CHAIN} more groups")
    print(f"ok: C emission inputs grow linearly ({counts[CHAIN]} for {CHAIN} groups, {counts[2 * CHAIN]} for "
          f"{2 * CHAIN}); group builds run only compiles")

    relocation_cases(bazel, tags)

    # bosatsu_test links with the runtime, which a jar-only toolchain lacks.
    ws.set_tags(tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256))
    # These two targets reach the runtime without also reaching core. Bazel
    # may surface either missing component first when both are dependencies.
    for target in ("//suites:math_test", "//programs:source_demo"):
        ws.build(target, ok=False, expect=("@bosatsu_toolchains//:runtime needs a release manifest",))
    ws.build("//suites:math")
    print("ok: a jar-only toolchain compiles groups but cannot build a bosatsu_test or bosatsu_binary")


def run_program(ws: Workspace, target: str, code: int, *args: str) -> str:
    """Checks that `bazel run` builds the target and the program exits with code.

    Passes args to the program after `--` and returns its standard output.
    """
    output = ws.run("run", target, "--", *args, ok=code == 0)
    check(ws.returncode == code, f"`bazel run {target}` exited {ws.returncode}, not {code}:\n{output}")
    return ws.stdout


def binary_cases(bazel: Bazel, tags: str) -> None:
    """Builds and runs bosatsu_binary programs under the checkout's toolchain."""
    ws = native_tests_workspace(bazel, "programs", tags)
    # A wildcard test builds every program in the package too. Demo/Main's
    # program and test share :main, which compiles once in one configuration.
    log = ws.root.parent / "execution.json"
    output = ws.test("//programs/...", f"--execution_log_json_file={log}")
    check(re.search(r"^//programs:main_test\s.*PASSED", output, re.M), f"//programs:main_test did not pass:\n{output}")
    compiled = [s["targetLabel"] for s in json_objects(log.read_text()) if action_kind(s) == COMPILE]
    check(compiled.count("//programs:main") == 1, f"building //programs/... compiled //programs:main "
          f"{compiled.count('//programs:main')} times")
    shared = ws.action_labels("deps(//programs:demo) + deps(//programs:main_test)", COMPILE)
    check(shared.count("//programs:main") == 1,
          f"the program and test have {shared.count('//programs:main')} compile actions for //programs:main")
    runfiles = (ws.root / "bazel-bin" / "programs" / "demo.runfiles_manifest").read_text()
    check("_main/programs/Main.bosatsu " in runfiles, f"the program's data is not in its runfiles:\n{runfiles}")
    print("ok: a program and a test of one group compile it once, and the program's data is in its runfiles")

    # The same program, first with core's Bosatsu/Prog, then with the
    # release's Prog.bosatsu compiled as a group and no library at all.
    for target in ("//programs:demo", "//programs:source_demo"):
        run_program(ws, target, 7)
    core_inputs = ws.action_inputs("//programs:demo", EMIT)
    source_inputs = ws.action_inputs("//programs:source_demo", EMIT)
    check(any(path.endswith("/" + CORE) for path in core_inputs), f"//programs:demo emits without core: {core_inputs}")
    check(not [path for path in source_inputs if path.endswith(".bosatsu_lib")],
          f"//programs:source_demo reads a library: {source_inputs}")
    check("programs/prog.bosatsu_package" in [path.split("/bin/", 1)[-1] for path in source_inputs],
          f"//programs:source_demo does not read //programs:prog: {source_inputs}")
    generated = (ws.root / "bazel-bin" / "programs" / "source_demo.c").read_text()
    check('#include "bosatsu_ext_Bosatsu_l_Prog.h"' in generated,
          "the source Bosatsu/Prog does not use the runtime's Prog externals")
    print("ok: bazel run exits 7 with the toolchain core and with the manifest-verified Bosatsu/Prog source")

    # Main's list starts with the program's path, then the target's `args`,
    # which Bazel splits like a shell command line, then those after `--`.
    # Run directly, the executable gets only its own arguments.
    echoed = run_program(ws, "//programs:echo_demo", 5, "three", "", "with space")
    check("args: [from-build][two words][three][][with space]\n" in echoed,
          f"//programs:echo_demo printed:\n{echoed}")
    direct = subprocess.run([str(ws.root / "bazel-bin" / "programs" / "echo_demo"), "direct"],
                            capture_output=True, text=True)
    check(direct.returncode == 1 and direct.stdout == "args: [direct]\n",
          f"echo_demo run directly exited {direct.returncode} and printed:\n{direct.stdout}{direct.stderr}")
    print("ok: bazel run passes the target's args and those after -- to Main, after the program's path")

    listed = sha256(CORE_PROG_SOURCE)
    modified = sha256(ws.root / "programs" / "ModifiedProg.bosatsu")
    for target, expect in [
        ("//programs:modified_demo", (
            "Emitting C for //programs:modified_demo failed",
            "(//programs:modified_prog) is not the toolchain's core source: it was compiled from "
            f"sha256:{modified}, and the toolchain manifest lists sha256:{listed}",
        )),
        ("//programs:both_demo", (
            "Emitting C for //programs:both_demo failed",
            "Bosatsu/Prog is supplied by both ", "(//programs:prog) and the toolchain core core_alpha",
        )),
        ("//programs:spared_demo", (
            "Emitting C for //programs:spared_demo failed",
            "duplicate implementation of Demo/Types in ", "(//programs:types)", "(//programs:types_again)",
        )),
    ]:
        ws.build(target, ok=False, expect=expect)
    print("ok: a modified Bosatsu/Prog source, a loose Bosatsu/Prog beside core and a package two groups supply "
          "fail C emission, before the program compiles, naming the groups")


# The Parser fixture graph from test_workspace/inspect_library, one
# bosatsu_imports tag per release: (tag name, file stem, exports, deps). The
# file stem is the library name and version, so shared_v1 and shared_v2 are
# two releases of `shared`.
IMPORT_GRAPH = [
    ("common", "common-v1.0.0", [], []),
    ("legacy", "legacy-v1.0.0", [], []),
    ("public_child", "public_child-v1.0.0", ["common", "legacy"], []),
    ("private_child", "private_child-v1.0.0", [], ["common"]),
    ("shared_v1", "shared-v1.0.0", [], []),
    ("shared_v2", "shared-v2.0.0", [], []),
    ("left", "left-v1.0.0", [], ["shared_v1"]),
    ("right", "right-v1.0.0", [], ["shared_v2"]),
    ("parser", "parser-v1.0.0", ["public_child", "common", "legacy"], ["private_child", "left", "right"]),
]
# Common 1.0.0 with one more protobuf field (number 1000, varint 1) after
# its message. It decodes as the same library, but its bytes miss the BLAKE3
# pins its parents recorded.
FORKED_COMMON = "common_fork-v1.0.0"
UNKNOWN_FIELD = b"\xc0\x3e\x01"
IMPORT_REPO = "rules_bosatsu++bosatsu_imports+"


def import_mirror(bazel: Bazel) -> Path:
    """Serves the Parser graph's files, and the forked Common, from a local directory."""
    mirror = bazel.work / "import-mirror"
    if mirror.exists():
        shutil.rmtree(mirror)
    mirror.mkdir()
    for _, stem, _, _ in IMPORT_GRAPH:
        shutil.copy2(INSPECT_FIXTURES / f"{stem}.bosatsu_lib", mirror)
    common = (INSPECT_FIXTURES / "common-v1.0.0.bosatsu_lib").read_bytes()
    (mirror / f"{FORKED_COMMON}.bosatsu_lib").write_bytes(common + UNKNOWN_FIELD)
    return mirror


def import_library(mirror: Path, name: str, stem: str, exports: list[str], deps: list[str],
                   library_name: str | None = None) -> dict:
    """The attributes of one bosatsu_imports.library tag over a mirrored file."""
    file = mirror / f"{stem}.bosatsu_lib"
    library, version = stem.rsplit("-v", 1)
    attrs = {"name": name, "version": version, "uris": [file.as_uri()], "sha256": sha256(file)}
    if (library_name or library) != name:
        attrs["library_name"] = library_name or library
    if exports:
        attrs["exports"] = exports
    if deps:
        attrs["deps"] = deps
    return attrs


def import_tags(libraries: list[dict]) -> str:
    calls = "".join(starlark_call("imports.library", **attrs) for attrs in libraries)
    # A repeated tag still names its repository once, so the extension, not
    # use_repo, reports the repetition.
    names = ", ".join(json.dumps(name) for name in dict.fromkeys(attrs["name"] for attrs in libraries))
    return ('imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")\n' + calls +
            f"use_repo(imports, {names})\n")


def replaced(libraries: list[dict], name: str, **changes: object) -> list[dict]:
    """The tags with the named one's attributes changed."""
    found = [attrs for attrs in libraries if attrs["name"] == name]
    check(len(found) == 1, f"no single {name} tag in {libraries}")
    return [{**attrs, **changes} if attrs["name"] == name else attrs for attrs in libraries]


def bundle_cases(bazel: Bazel, candidate: Path, candidate_sha256: str) -> None:
    """Compose groups and an imported library with only the compiler and execution JDK."""
    bazel.online = True
    mirror = import_mirror(bazel)
    tags = tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256)
    tags += import_tags([import_library(mirror, *entry) for entry in IMPORT_GRAPH])
    results = {}
    for strategy in ("worker", "sandboxed"):
        ws = bazel.workspace(f"bundle-{strategy}", tags, layout=IMPORTS_LAYOUT)
        flags = [f"--strategy={BOSATSU}={strategy}", "--experimental_output_paths=strip"]
        if strategy == "worker":
            flags += [f"--worker_max_instances={BOSATSU}=1", "--worker_sandboxing"]
        log = ws.root.parent / "execution.json"
        ws.build("//imports:app_bundle", "//imports:mains_only", "//imports:checks_only",
                 *flags, f"--execution_log_json_file={log}")
        spawns = [s for s in json_objects(log.read_text()) if action_kind(s) == BUNDLE]
        check(len(spawns) == 3 and all(("worker" in s.get("runner", "")) == (strategy == "worker") for s in spawns),
              f"expected three {strategy} bundle actions, got {[s.get('runner') for s in spawns]}")
        check(not list(ws.output_base.glob("external/*+local_config_cc")), "a bundle configured a C toolchain")
        out = ws.root / "bazel-bin" / "imports"
        edn = (out / "app_bundle.bundle.edn").read_bytes()
        projected = (out / "mains_only.bundle.json").read_bytes()
        checks = out / "checks_only.bundle.edn"
        results[strategy] = (edn, projected, checks.read_bytes())

        # Consume the artifacts outside the Bazel workspace. Only the CLI
        # reads these files, with no source, manifest or worker arguments.
        cli = ["java", "-jar", str(candidate), "tool", "bundle"]
        listed = subprocess.run([*cli, "list", "--input", str(out / "mains_only.bundle.json"), "--output-json"],
                                cwd=bazel.work, capture_output=True, text=True)
        check(listed.returncode == 0, f"could not list the {strategy} bundle: {listed.stderr}")
        check([m["value"] for m in json.loads(listed.stdout)["mains"]] == ["Demo/Jobs::boxed", "Demo/Other::nightly"],
              f"unexpected {strategy} bundle entries: {listed.stdout}")
        ran = subprocess.run([*cli, "test", "--input", str(checks), "--quiet", "--color", "none"],
                             cwd=bazel.work, capture_output=True, text=True)
        check(ran.returncode == 0 and "1 test, 1 passed 0 failed" in ran.stdout,
              f"failed to run the {strategy} bundle: {ran.stdout}{ran.stderr}")
        text = " ".join(edn.decode().split())
        for form in ('(test "Demo/Jobs" "Demo/Jobs" checks', '(test "Demo/Other" "Demo/Other" checks',
                     '(main "Demo/Jobs" "Demo/Jobs" job)', '(main ["parser" "1.0.0"] "Parser" parse_score)',
                     '[host 1]'):
            check(form in text, f"missing {form} in {text}")
        check(text.count("(origin :predef ") == 1 and "//imports:" not in text and "bazel-out/" not in text,
              "the bundle should use one compiler Predef and no Bazel labels or paths")
        data = json.loads(projected)
        check(data["tests"]["$vec"] == [] and [m[3] for m in data["mains"]["$vec"]] == ["boxed", "nightly"],
              "empty test_types or per-group main type discovery failed")
        jobs = next(o for o in data["origins"]["$vec"] if o[1] == {"$str": "Demo/Jobs"})
        common = {"$vec": [{"$str": "common"}, {"$str": "1.0.0"}]}
        check([{"$str": "Common/Util"}, common] in jobs[jobs.index({"$kw": "deps"}) + 1]["$map"],
              "the boxed main lost the type provider exposed by Public/Child")
        if strategy == "worker":
            inputs = ws.action_inputs("//imports:app_bundle", BUNDLE)
            for suffix in ("jobs.bosatsu_package", "other.bosatsu_package", ".bosatsu_lib"):
                check(any(path.endswith(suffix) for path in inputs), f"missing {suffix} input: {inputs}")
            ws.build("//imports:unknown_runner", *flags, ok=False, expect=("unknown type Missing::Runner",))
            ws.build("//imports:private_main", *flags, ok=False, expect=("Parser::private_helper is not exported",))
    bazel.online = False
    check(results["worker"] == results["sandboxed"], "bundle bytes differed between output bases")
    print("ok: Matchless bundles preserve group and library roots and match across output bases")


def json_import_cases(bazel: Bazel, tags: str, *, with_core: bool = False) -> None:
    """Builds mixed and direct imported JSON targets without a native toolchain."""
    ws = bazel.workspace("json-imports", tags, layout=IMPORTS_LAYOUT)
    log = ws.root.parent / "execution.json"
    ws.build("//imports:parser_json", "//imports:mixed_json", f"--strategy={BOSATSU}=worker",
             "--experimental_output_paths=strip", "--worker_sandboxing",
             f"--worker_max_instances={BOSATSU}=1", f"--execution_log_json_file={log}")
    spawns = [spawn for spawn in json_objects(log.read_text()) if spawn.get("mnemonic") == BOSATSU]
    check({action_kind(spawn) for spawn in spawns} == {COMPILE, INSPECT, RENDER},
          "expected the import build to compile, inspect libraries and render JSON")
    check(all("worker" in spawn.get("runner", "") for spawn in spawns), "a compiler action ran outside the worker")
    workers = list(ws.output_base.glob(f"bazel-workers/worker-*-{BOSATSU}.log"))
    check(len(workers) == 1, f"expected one JVM across compilation, inspection and rendering, found {workers}")
    out = ws.root / "bazel-bin" / "imports"
    check(json.loads((out / "parser_json.json").read_bytes()) == [40, 40, 1, 2],
          "direct library JSON failed to evaluate Parser's private-version diamond")
    check(json.loads((out / "mixed_json.json").read_bytes()) == 40,
          "mixed JSON failed to evaluate the imported value")
    ws.build("//imports:private_library_json", ok=False, expect=("is not exported by", "Parser::"))
    inputs = ws.action_inputs("//imports:mixed_json", RENDER)
    check(any(path.endswith("/json.bosatsu_package") for path in inputs) and
          any(path.endswith(".bosatsu_lib") for path in inputs),
          f"JSON action does not take both local and imported implementations: {inputs}")
    if with_core:
        ws.build("//imports:core_json")
        check(json.loads((out / "core_json.json").read_bytes()) == {"number": 1.5, "enabled": True},
              "matched core JSON parsing and type-directed rendering disagree")
    print("ok: JSON evaluates direct and mixed imports and respects library visibility")


def import_cases(bazel: Bazel, toolchain_tags: str) -> None:
    """Imports the mirrored Parser graph with bosatsu_imports and bosatsu_import."""
    bazel.online = True
    mirror = import_mirror(bazel)
    graph = [import_library(mirror, *entry) for entry in IMPORT_GRAPH]
    fork = import_library(mirror, "common_fork", FORKED_COMMON, [], [], library_name="common")
    libraries = graph + [fork]
    json_import_cases(bazel, toolchain_tags + import_tags(libraries), with_core=True)
    ws = bazel.workspace("imports", toolchain_tags + import_tags(libraries), layout=IMPORTS_LAYOUT, c_toolchain=True)
    shutil.copy2(INSPECT_FIXTURES / "public_child-v1.0.0.bosatsu_lib", ws.root / "imports")

    # Parser's private Left and Right reach Shared/Api 1.0.0 and 2.0.0,
    # whose `pick`s take different types. Both contribute to the score
    # and disappear from the generated program after inlining.
    run_program(ws, "//imports:score_demo", 83)
    generated = (ws.root / "bazel-bin" / "imports" / "score_demo.c").read_text()
    for version in ("1", "2"):
        symbol = f"bsts_glob___shared_l_{version}_k_0_k_0_l_Shared_l_Api_l_pick"
        check(symbol not in generated, f"score_demo.c retained inlined {symbol}")
    # Loose bundles need the public owners to validate their interface
    # digests. Private dependencies must remain in the library's scope.
    manifest = json.loads((ws.root / "bazel-bin" / "imports" / "score_demo.runtime.json").read_bytes())
    check(sorted(root["name"] for root in manifest["library_roots"]) == ["common", "legacy", "parser", "public_child"],
          f"unexpected library roots for score_demo: {manifest['library_roots']}")
    # Emission reads Parser's whole closure, legacy edge included, and core.
    emitted = ws.action_inputs("//imports:score_demo", EMIT)
    linked = sorted(path.split("/")[1].removeprefix(IMPORT_REPO) for path in emitted
                    if path.endswith(".bosatsu_lib") and f"/{IMPORT_REPO}" in path)
    check(linked == sorted(name for name, _, _, _ in IMPORT_GRAPH),
          f"score_demo's emission reads the imports {linked}")
    check(any(path.endswith("/" + CORE) for path in emitted), f"score_demo's emission does not read core: {emitted}")
    compiled = ws.action_inputs("//imports:score", COMPILE)
    check(not [path for path in compiled if path.endswith(".bosatsu_lib") or "dependency_context" in path],
          f"//imports:score's compile reads a library or dependency context: {compiled}")
    check(any(path.endswith(f"{IMPORT_REPO}parser/lib.bosatsig") for path in compiled),
          f"//imports:score does not compile against Parser's interface: {compiled}")
    check(not any("private_child/lib.bosatsig" in path or "shared_v" in path for path in compiled),
          f"Parser leaked a private dependency into the compile: {compiled}")
    print("ok: the mirrored Parser links its private diamond without leaking private signatures")

    # Public/Child exposes Common/Util, so its importers need Common too.
    run_program(ws, "//imports:child_demo", 40)
    ws.build("//imports:child_extra_common", ok=False, expect=("unused direct interfaces:", "common/lib.bosatsig"))
    child_inputs = ws.action_inputs("//imports:child", COMPILE)
    check(any(path.endswith(f"{IMPORT_REPO}common/lib.bosatsig") for path in child_inputs),
          f"child did not inherit Common: {child_inputs}")
    # The vendored file is the mirrored one, so its interface is too.
    run_program(ws, "//imports:vendored_demo", 40)
    signatures = [ws.root / "bazel-bin" / "imports" / "vendored_child.bosatsig",
                  *ws.root.glob(f"bazel-bin/external/{IMPORT_REPO}public_child/lib.bosatsig")]
    check(len(signatures) == 2 and signatures[0].read_bytes() == signatures[1].read_bytes(),
          f"the vendored and downloaded Public/Child interfaces differ: {signatures}")
    print("ok: a group importing Public/Child needs Common's interface; the vendored Public/Child runs and "
          "projects the downloaded one's interface")

    lock = ws.root / "MODULE.bazel.lock"
    check(lock.exists() and "bosatsu_imports" not in lock.read_text(),
          "MODULE.bazel.lock is missing or records the bosatsu_imports extension")
    parser = next(attrs for attrs in graph if attrs["name"] == "parser")
    expected = (
        'load("@rules_bosatsu//:defs.bzl", "bosatsu_import")\n\n'
        "bosatsu_import(\n"
        '    name = "lib",\n'
        '    library = "lib.bosatsu_lib",\n'
        '    library_name = "parser",\n'
        f'    sha256 = "{parser["sha256"]}",\n'
        '    version = "1.0.0",\n'
        '    exports = [\n'
        '        "@public_child//:lib",\n'
        '        "@common//:lib",\n'
        '        "@legacy//:lib",\n'
        '    ],\n'
        '    deps = [\n'
        '        "@private_child//:lib",\n'
        '        "@left//:lib",\n'
        '        "@right//:lib",\n'
        '    ],\n'
        '    visibility = ["//visibility:public"],\n'
        ")\n"
    )
    written = ws.external_file("bosatsu_imports+parser", "BUILD.bazel").read_text()
    check(written == expected, f"@parser's BUILD.bazel is\n{written}")
    shared = ws.external_file("bosatsu_imports+shared_v2", "BUILD.bazel").read_text()
    check('library_name = "shared"' in shared and "exports = []" in shared,
          f"@shared_v2's BUILD.bazel is\n{shared}")
    print("ok: each tag writes one bosatsu_import, and MODULE.bazel.lock records no bosatsu_imports entry")

    # Each rejection names the import and fails its library inspection
    # action, in a worker and sandboxed, except the pin, which the download
    # checks.
    parser_label = f"@@{IMPORT_REPO}parser//:lib"
    declared = "declared dependencies of parser 1.0.0 do not match its descriptor: "
    for tags, target, strategies, expect in [
        (replaced(libraries, "parser", sha256=hashlib.sha256(b"not parser").hexdigest()), "//imports:score",
         [""], (f"{IMPORT_REPO}parser", "Checksum was ")),
        (replaced(libraries, "parser", library_name="parsers"), "//imports:score", [""],
         (parser_label, "parsers")),
        (replaced(libraries, "parser", version="1.0.1"), "//imports:score", [""], (parser_label, "1.0.1")),
        (replaced(libraries, "parser", deps=["private_child", "left"]), "//imports:score", ["worker", "sandboxed"],
         (parser_label, declared + "private dependency right 1.0.0 is not declared")),
        (replaced(libraries, "parser", deps=["private_child", "left", "right", "shared_v1"]), "//imports:score",
         ["worker", "sandboxed"], (parser_label, declared + "shared 1.0.0 is declared private but is not a dependency")),
        (replaced(libraries, "parser", exports=["common", "legacy"],
                  deps=["public_child", "private_child", "left", "right"]), "//imports:score", ["worker", "sandboxed"],
         (parser_label, declared + "public dependency public_child 1.0.0 is declared private")),
        (replaced(libraries, "common", uris=fork["uris"], sha256=fork["sha256"]), "//imports:child", [""],
         (f"@@{IMPORT_REPO}public_child//:lib", "common 1.0.0")),
    ]:
        ws.set_tags(toolchain_tags + import_tags(tags))
        for strategy in strategies:
            flags = [f"--strategy={BOSATSU}={strategy}"] if strategy else []
            ws.build(target, *flags, ok=False, expect=expect)
    ws.set_tags(toolchain_tags + import_tags(libraries))
    ws.build("//imports:fork_demo", ok=False, expect=(
        "Emitting C for //imports:fork_demo failed", "conflicting files claim common 1.0.0: ",
        f"{IMPORT_REPO}common/lib.bosatsu_lib", f"{IMPORT_REPO}common_fork/lib.bosatsu_lib",
    ))
    print("ok: a bad pin, a wrong name or version, a missing, unused or misclassified edge, a child that misses its "
          "parent's pin and two files claiming one release are rejected, naming the import")

    for tags, message in [
        (libraries + [libraries[0]], '"common": the name is declared twice'),
        (replaced(libraries, "parser", deps=["private_child", "left", "nope"]),
         '"parser": deps entry "nope" names no library tag and is not @bosatsu_toolchains//:core'),
        (replaced(libraries, "parser", sha256="sha256:" + parser["sha256"]),
         '"parser": sha256 must be 64 lowercase hexadecimal digits'),
    ]:
        ws.set_tags(toolchain_tags + import_tags(tags))
        ws.build("--nobuild", "//imports:score", ok=False, expect=("bosatsu_imports.library " + message,))
    print("ok: invalid bosatsu_imports tags are rejected")

    # `bazel fetch` downloads every import; the build then needs neither the
    # network nor the mirror.
    fetched = bazel.workspace("imports-fetch", toolchain_tags + import_tags(libraries), layout=IMPORTS_LAYOUT,
                              c_toolchain=True)
    shutil.copy2(INSPECT_FIXTURES / "public_child-v1.0.0.bosatsu_lib", fetched.root / "imports")
    fetched.run("fetch", "//imports:score_demo")
    check(all(in_repository_cache(bazel, attrs["sha256"]) for attrs in graph),
          "bazel fetch left an import out of the repository cache")
    remove_tree(mirror)
    bazel.online = False
    try:
        run_program(fetched, "//imports:score_demo", 83)
        fetched.build("//imports:parser_json", "//imports:mixed_json")
    finally:
        bazel.online = True
    print("ok: after bazel fetch, the program builds and runs without the network or the mirror")


# The releases a lock adds to the mirror. lock_user recorded lock_dep 1.0.0,
# which the history of lock_dep 1.1.0 names as the release before it.
LOCK_FIXTURES = ("lock_dep-v1.0.0", "lock_dep-v1.1.0", "lock_user-v1.0.0")
LOCK_LABEL = "//locked:bosatsu_lock.json"
PIN = "@bosatsu_deps//:pin"
LOCK_REPO = IMPORT_REPO + "bosatsu_deps"
# Every name and major version the wanted fixtures reach.
LOCKED_KEYS = ["common_1", "left_1", "legacy_1", "lock_dep_1", "lock_user_1", "parser_1", "private_child_1",
               "public_child_1", "right_1", "shared_1", "shared_2"]


def delivery_tutorial(bazel: Bazel, toolchain_tags: str, candidate: Path) -> None:
    """Serve a fresh release only on loopback. Both consumers must agree on its price."""
    example = REPO / "docs" / "examples" / "delivery"
    bazel.online = True
    layout = {part: example / "shop" / part for part in ("src", "app")}
    ws = bazel.workspace("delivery", toolchain_tags, layout=layout, c_toolchain=True)
    shop = ws.root
    shutil.copy2(example / "shop" / "BUILD.bazel", shop)
    library = shop.parent / "library"
    shutil.copytree(example / "library" / "src", library / "src")

    def cli(root: Path, *args: str) -> str:
        return subprocess.run(
            ["java", "-jar", str(candidate), *args, "--repo_root", str(root)],
            cwd=root, stdout=subprocess.PIPE, text=True, check=True,
        ).stdout

    for root, name in [(library, "mylib"), (shop, "shop")]:
        cli(root, "init", "--name", name, "--repo_uri", f"https://example.com/{name}.git",
            "--src_root", "src", "--version", "0.1.0")
    config = library / "src" / "mylib_conf.json"
    contents = json.loads(config.read_text())
    contents["exported_packages"] = ["MyLib/Delivery"]
    config.write_text(json.dumps(contents))
    out = library / "dist"
    publish = ["publish", "--git_sha", "a" * 40, "--uri-base", "https://example.invalid/releases/v0.1.0/"]
    before = config.read_bytes()
    cli(library, *publish, "--dry-run", "--outdir", str(library / "check"))
    check(config.read_bytes() == before, "publish --dry-run advanced the release history")
    cli(library, *publish, "--outdir", str(out))
    previous = json.loads(config.read_text())["previous"]
    asset = "mylib-v0.1.0.bosatsu_lib"
    check((library / "check" / asset).read_bytes() == (out / asset).read_bytes(), "dry-run release differs")
    check(previous["uris"] == [f"https://example.invalid/releases/v0.1.0/{asset}"], "unexpected release URI")

    with ThreadingHTTPServer(("127.0.0.1", 0), partial(SimpleHTTPRequestHandler, directory=str(out))) as server:
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            origin = f"http://127.0.0.1:{server.server_port}"
            cli(shop, "deps", "add", "--dep", "mylib", "--version", "0.1.0",
                "--hash", previous["hashes"][0], "--uri", f"{origin}/{asset}")
            receipt = json.loads(cli(shop, "json", "write", "--main", "Shop/Checkout::receipt"))
            check(receipt == {"shipping": 5}, f"unexpected standalone receipt: {receipt}")

            # Use the harness's checkout and hermetic C toolchain, with the tutorial's actual import tags.
            module = (example / "shop" / "MODULE.bazel").read_text()
            imports = module[module.index("imports = use_extension"):]
            ws.set_tags(toolchain_tags + imports.replace("http://127.0.0.1:8765", origin))
            ws.run("run", PIN)
            ws.run("run", PIN, "--", "--check")
            ws.build("//:receipt")
            check(json.loads((shop / "bazel-bin/receipt.json").read_text()) == receipt, "Bazel receipt differs")
            ws.test("//:checkout_test")
            ws.run("run", "//:shop", expect=("Shipping costs 5",))
        finally:
            server.shutdown()
            thread.join()
    print("ok: standalone and Bazel consumers of the delivery tutorial library agree")


def lock_store(bazel: Bazel) -> Path:
    """A `tool lock` store that holds each fixture release under its BLAKE3, as an earlier pin leaves it.

    The fixtures' edges name https://example.invalid, so the tool can read a
    release that is not wanted only from its store.
    """
    store = bazel.work / "lock-store"
    if store.exists():
        shutil.rmtree(store)
    for context in ("parser-context.json", "lock-context.json"):
        for entry in json.loads((INSPECT_FIXTURES / context).read_text())["libraries"]:
            digest = next(pin.removeprefix("blake3:") for pin in entry["hashes"] if pin.startswith("blake3:"))
            kept = store / "blake3" / digest[:2] / digest[2:]
            kept.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(REPO / entry["path"], kept)
    return store


def wanted_library(mirror: Path, stem: str, **pins: str) -> dict:
    """The attributes of one bosatsu_imports.dep tag over a mirrored file."""
    library, version = stem.rsplit("-v", 1)
    return {"name": library, "version": version, "uris": [(mirror / f"{stem}.bosatsu_lib").as_uri()], **pins}


def lock_tags(deps: list[dict], lock: bool = True) -> str:
    calls = "".join(starlark_call("imports.dep", **attrs) for attrs in deps)
    return ('imports = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu_imports")\n' +
            (starlark_call("imports.lock", file=LOCK_LABEL) if lock else "") + calls +
            'use_repo(imports, "bosatsu_deps")\n')


LOCK_APP_SOURCE = """\
package Lock/App

from Bosatsu/Json import string_to_Json

export fields

fields = match string_to_Json("{\\"number\\":1.5,\\"enabled\\":true}"):
  case Some(_): 2
  case None: 0
"""


def core_dependent(bazel: Bazel, candidate: Path) -> Path:
    """Publishes lock_app 1.0.0, which uses the checkout's core library privately.

    checkout_toolchain published that core from a copy of the checkout: the
    copy's store holds it, and the copy's config records it as the release
    the next one follows. Nothing is fetched.
    """
    toolchain = bazel.work / "checkout-toolchain" / "repo"
    core = json.loads((toolchain / "test_workspace" / "core_alpha_conf.json").read_text())["previous"]
    store = toolchain / ".bosatsuc" / "cas"
    app = bazel.work / "lock-app"
    if app.exists():
        remove_tree(app)
    (app / "src" / "Lock").mkdir(parents=True)

    def bosatsu(*args: str) -> None:
        done = subprocess.run(["java", "-jar", str(candidate), *args], capture_output=True, text=True)
        check(done.returncode == 0, f"bosatsu {' '.join(args)} failed:\n{done.stdout}{done.stderr}")

    bosatsu("init", "--name", "lock_app", "--repo_uri", "https://example.invalid/lock_app.git",
            "--src_root", "src", "--version", "1.0.0", "--repo_root", str(app))
    bosatsu("deps", "add", "--repo_root", str(app), "--cas_dir", str(store), "--dep", "core_alpha",
            "--version", core["version"], *[flag for pin in core["hashes"] for flag in ("--hash", pin)],
            "--uri", core["uris"][0], "--private", "--no-fetch")
    config = app / "src" / "lock_app_conf.json"
    config.write_text(json.dumps(dict(json.loads(config.read_text()), exported_packages=["Lock/App"])))
    (app / "src" / "Lock" / "App.bosatsu").write_text(LOCK_APP_SOURCE)
    bosatsu("publish", "--repo_root", str(app), "--cas_dir", str(store), "--outdir", str(app / "out"),
            "--git_sha", "0" * 40, "--uri-base", "https://example.invalid/", "--no_cache")
    return app / "out" / "lock_app-v1.0.0.bosatsu_lib"


def lock_cases(bazel: Bazel, toolchain_tags: str, candidate: Path, candidate_sha256: str) -> None:
    """Locks the mirrored Parser graph and a stand-in with bosatsu_imports.lock and dep."""
    bazel.online = True
    mirror = import_mirror(bazel)
    for stem in LOCK_FIXTURES:
        shutil.copy2(INSPECT_FIXTURES / f"{stem}.bosatsu_lib", mirror)
    store = lock_store(bazel)
    parser_file = mirror / "parser-v1.0.0.bosatsu_lib"
    deps = [
        wanted_library(mirror, "parser-v1.0.0"),
        wanted_library(mirror, "lock_user-v1.0.0"),
        wanted_library(mirror, "lock_dep-v1.1.0", sha256=sha256(mirror / "lock_dep-v1.1.0.bosatsu_lib")),
    ]
    ws = bazel.workspace("locked", toolchain_tags + lock_tags(deps), layout=LOCKED_LAYOUT)
    lock_file = ws.root / "locked" / "bosatsu_lock.json"
    pin = ("run", PIN, "--", "--cas_dir", str(store))
    targets = ("//locked:parser_json", "//locked:user_json")
    # A release that is not wanted has only its example.invalid URI in the
    # lock, and Bazel finds a file of that name and SHA-256 in the mirror.
    distdir = f"--distdir={mirror}"
    repin = f"run `bazel run {PIN}` to write the lock"

    ws.build(*targets, distdir, ok=False, expect=(f"{LOCK_LABEL} does not exist; {repin}",))
    ws.run(*pin, "--check", ok=False, expect=("is not the lock of the wanted libraries",))
    check(not lock_file.exists(), "pin --check wrote a lock")
    ws.run(*pin)
    written = lock_file.read_bytes()
    lock = json.loads(written)
    libraries = lock["libraries"]
    check(sorted(libraries) == LOCKED_KEYS, f"the lock selects {sorted(libraries)}")
    # A wanted release is where its tag says. Any other is where the edges
    # that record it say.
    asked = {f"{attrs['name']}_{attrs['version'].split('.')[0]}": attrs["uris"] for attrs in deps}
    for key, entry in libraries.items():
        file = f"{entry['name']}-v{entry['version']}.bosatsu_lib"
        check(entry["sha256"] == sha256(mirror / file), f"the lock pins {key} to {entry['sha256']}")
        check(entry["uris"] == asked.get(key, [f"https://example.invalid/{file}"]),
              f"the lock locates {key} at {entry['uris']}")
    parser = libraries["parser_1"]
    check(parser["exports"] == ["common_1", "legacy_1", "public_child_1"] and
          parser["deps"] == ["left_1", "private_child_1", "right_1"],
          f"the lock records Parser as {parser}")
    check(libraries["lock_dep_1"]["version"] == "1.1.0" and
          libraries["lock_dep_1"]["stands_in_for"] == [{"version": "1.0.0", "evidence": "history"}] and
          libraries["lock_user_1"]["deps"] == ["lock_dep_1"],
          f"the lock does not select lock_dep 1.1.0 for lock_user: {libraries['lock_dep_1']}, "
          f"{libraries['lock_user_1']}")
    check(lock["wanted"]["parser_1"]["hashes"] == [] and lock["core"]["name"] == "core_alpha",
          f"the lock records the wanted Parser as {lock['wanted']['parser_1']} and the core as {lock.get('core')}")
    print("ok: with no lock the wanted targets name the pin command; the pin selects one release for each "
          "name and major version Parser reaches, and lock_dep 1.1.0 where lock_user recorded 1.0.0")

    ws.build(*targets, distdir)
    out = ws.root / "bazel-bin" / "locked"
    check(json.loads((out / "parser_json.json").read_bytes()) == [40, 40, 1, 2],
          "the locked Parser failed to evaluate its private-version diamond")
    check(json.loads((out / "user_json.json").read_bytes()) == [10, 2],
          "lock_user did not run against lock_dep 1.1.0")
    contexts = {key: [path.read_text() for path in
                      ws.root.glob(f"bazel-bin/external/{LOCK_REPO}__{key}/lib.dependency_context.json")]
                for key in ("lock_user_1", "parser_1")}
    check(len(contexts["lock_user_1"]) == 1 and '"stands_in_for":["1.0.0"]' in contexts["lock_user_1"][0],
          f"lock_user's dependency context does not say what lock_dep stands in for: {contexts['lock_user_1']}")
    check(len(contexts["parser_1"]) == 1 and "stands_in_for" not in contexts["parser_1"][0],
          f"Parser's dependency context names a stand-in: {contexts['parser_1']}")
    ws.run("query", "kind(alias, @bosatsu_deps//:all)")
    aliases = sorted(label.rsplit(":", 1)[1] for label in ws.stdout.split())
    check(aliases == ["lock_dep_1", "lock_user_1", "parser_1"], f"@bosatsu_deps offers {aliases}")
    ws.build("//locked:core_json")
    check(json.loads((out / "core_json.json").read_bytes()) == {"number": 1.5, "enabled": True},
          "the lock's core library does not parse and render JSON")
    module_lock = ws.root / "MODULE.bazel.lock"
    check(module_lock.exists() and "bosatsu_imports" not in module_lock.read_text(),
          "MODULE.bazel.lock is missing or records the bosatsu_imports extension")
    print("ok: the locked graph builds from the lock's URIs and SHA-256s, lock_user runs against the stand-in, "
          "and only wanted libraries have a target")

    ws.run(*pin)
    check(lock_file.read_bytes() == written, "a second pin wrote other bytes")
    ws.run(*pin, "--check", expect=("is up to date",))
    parser_sha256 = sha256(parser_file)
    pinned = [dict(deps[0], sha256=parser_sha256)] + deps[1:]
    ws.set_tags(toolchain_tags + lock_tags(pinned))
    ws.build(*targets, distdir, ok=False, expect=(
        f"{LOCK_LABEL} was made for other bosatsu_imports.dep tags (changed: parser_1); {repin}",))
    ws.run(*pin, "--check", ok=False, expect=("is not the lock of the wanted libraries",))
    ws.run(*pin)
    repinned = lock_file.read_bytes()
    check(json.loads(repinned)["wanted"]["parser_1"]["hashes"] == [f"sha256:{parser_sha256}"] and
          json.loads(repinned)["libraries"] == libraries,
          "pinning Parser's hash changed more than the lock's copy of the tag")
    ws.build(*targets, distdir)
    ws.set_tags(toolchain_tags + lock_tags([dict(deps[0], sha256=hashlib.sha256(b"not parser").hexdigest())] + deps[1:]))
    ws.run(*pin, ok=False, expect=("parser 1.0.0",))
    check(lock_file.read_bytes() == repinned, "a failed pin changed the lock")
    ws.set_tags(toolchain_tags + lock_tags(pinned))
    print("ok: a second pin writes the same bytes, a changed dep tag makes the lock stale until the next pin, "
          "and a file that misses its tag's hash is not locked")

    lock_file.write_text("<<<<<<< not a lock\n")
    ws.build(*targets, distdir, ok=False, expect=(
        f"{LOCK_LABEL} is not a lock that `tool lock` wrote: delete it, then run `bazel run {PIN}`",))
    ws.run(*pin, ok=False, expect=("is not a lock this command wrote; delete it to lock afresh",))
    lock_file.unlink()
    ws.run(*pin)
    check(lock_file.read_bytes() == repinned, "a pin with no lock to read wrote another lock")
    print("ok: a file that is not a lock is not replaced until it is deleted")

    # A release that depends on the core library: its edge is the lock's
    # core, which the toolchain supplies and nothing downloads.
    shutil.copy2(core_dependent(bazel, candidate), mirror)
    with_app = pinned + [wanted_library(mirror, "lock_app-v1.0.0")]
    ws.set_tags(toolchain_tags + lock_tags(with_app))
    ws.run(*pin)
    app_lock = json.loads(lock_file.read_bytes())
    app_entry = app_lock["libraries"]["lock_app_1"]
    check(app_entry["deps"] == [app_lock["core"]["key"]] and app_entry["exports"] == [] and
          sorted(app_lock["libraries"]) == sorted(LOCKED_KEYS + ["lock_app_1"]),
          f"the lock does not record lock_app's edge to the core {app_lock['core']}: {app_entry}")
    # The lock found the BLAKE3; the tag may pin by it.
    with_app = pinned + [wanted_library(mirror, "lock_app-v1.0.0", blake3=app_entry["blake3"])]
    ws.set_tags(toolchain_tags + lock_tags(with_app))
    ws.build("//locked:app_json", distdir, ok=False, expect=(
        f"{LOCK_LABEL} was made for other bosatsu_imports.dep tags (changed: lock_app_1); {repin}",))
    ws.run(*pin)
    with_core = lock_file.read_bytes()
    check(json.loads(with_core)["wanted"]["lock_app_1"]["hashes"] == [f"blake3:{app_entry['blake3']}"] and
          json.loads(with_core)["libraries"] == app_lock["libraries"],
          "pinning lock_app by BLAKE3 changed more than the lock's copy of the tag")
    ws.build("//locked:app_json", *targets, distdir)
    check(json.loads((out / "app_json.json").read_bytes()) == 2,
          "lock_app did not evaluate against the toolchain's core library")
    app_context = [path.read_text() for path in
                   ws.root.glob(f"bazel-bin/external/{LOCK_REPO}__lock_app_1/lib.dependency_context.json")]
    check(len(app_context) == 1 and f'"name":"{app_lock["core"]["name"]}"' in app_context[0],
          f"lock_app's dependency context does not hold the core library: {app_context}")
    print("ok: a locked release that depends on the core library builds against the toolchain's, "
          "and a dep tag may pin by BLAKE3")

    other_core = json.loads(with_core)
    other_core["core"]["sha256"] = hashlib.sha256(b"another core").hexdigest()
    lock_file.write_text(json.dumps(other_core))
    another = (f"{LOCK_LABEL} was made with the core library core_alpha", f"run `bazel run {PIN}` to lock again")
    ws.build("//locked:core_json", ok=False, expect=another)
    ws.build("//locked:app_json", distdir, ok=False, expect=another)
    ws.run(*pin)
    check(lock_file.read_bytes() == with_core, "the pin did not restore the toolchain's core library")
    ws.set_tags(toolchain_tags + lock_tags(pinned))
    ws.run(*pin)
    check(lock_file.read_bytes() == repinned, "the lock without lock_app is not the lock that was there before it")
    ws.set_tags(tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256) + lock_tags(pinned))
    ws.build(*targets, distdir, ok=False, expect=(
        f"{LOCK_LABEL} was made with a toolchain core library, and the toolchain now has none; {repin}",))
    ws.run(*pin)
    check("core" not in json.loads(lock_file.read_bytes()), "a toolchain with no core library locked one")
    ws.build(*targets, distdir)
    print("ok: a lock made with another core library, or for a toolchain with one, is stale")

    for tags, message in [
        (lock_tags(pinned, lock=False), '"parser": dep tags need a bosatsu_imports.lock tag'),
        (lock_tags(pinned + [wanted_library(mirror, "lock_dep-v1.0.0")]),
         '"lock_dep": versions 1.1.0 and 1.0.0 are both wanted'),
        (lock_tags([dict(pinned[0], sha256="sha256:" + parser_sha256)] + pinned[1:]),
         '"parser": sha256 must be 64 lowercase hexadecimal digits'),
        (lock_tags([dict(pinned[0], name="the parser")] + pinned[1:]),
         '"the parser": the name must be nonempty and hold only letters, digits'),
        (lock_tags([dict(pinned[0], version="one")] + pinned[1:]),
         '"parser": version must start with a major version number'),
    ]:
        ws.set_tags(toolchain_tags + tags)
        ws.build("--nobuild", "//locked:parser_json", ok=False, expect=("bosatsu_imports.dep " + message,))
    second_lock = lock_tags(pinned).replace(
        "use_repo(", starlark_call("imports.lock", file="//locked:other_lock.json") + "use_repo(")
    ws.set_tags(toolchain_tags + second_lock)
    ws.build("--nobuild", "//locked:parser_json", ok=False, expect=(
        "bosatsu_imports.lock: the root module declares 2 lock tags; one lock holds every dep tag",))
    taken = starlark_call("imports.library", name="bosatsu_deps", version="1.0.0", sha256=parser_sha256,
                          uris=[parser_file.as_uri()])
    ws.set_tags(toolchain_tags + lock_tags(pinned).replace("use_repo(", taken + "use_repo("))
    ws.build("--nobuild", "//locked:parser_json", ok=False, expect=(
        "the name belongs to the lock's repositories; pick another",))
    print("ok: invalid bosatsu_imports dep, lock and library tags are rejected")


GAZELLE = REPO / "rules_bosatsu_gazelle"
HEADER_FIXTURES = GAZELLE / "headers" / "testdata"
GAZELLE_FIXTURE = RULES / "tests" / "gazelle"
# Gazelle regenerates the deps of these packages fixtures, then every group
# in them, including those written to fail, must build.
REGENERATED = ("app", "cache", "prog", "strict")
GAZELLE_LAYOUT = {**{name: PACKAGES / name for name in REGENERATED}, "gazelle": GAZELLE_FIXTURE}

GAZELLE_MODULE = """
bazel_dep(name = "protobuf", version = "33.4")
bazel_dep(name = "rules_bosatsu_gazelle")
local_path_override(module_name = "rules_bosatsu_gazelle", path = {path})
bazel_dep(name = "gazelle", version = {version})
"""

GAZELLE_BUILD = """\
load("@gazelle//:def.bzl", "gazelle", "gazelle_binary")

# Until stage 6b indexes the toolchain, core's packages resolve by name.
# gazelle:resolve_regexp bosatsu ^Bosatsu/ @bosatsu_toolchains//:core

gazelle_binary(
    name = "gazelle_bin",
    languages = ["@rules_bosatsu_gazelle//bosatsu"],
)

gazelle(
    name = "gazelle",
    gazelle = ":gazelle_bin",
)
"""

# Header cases that are awkward to commit: line endings, a byte-order mark
# and malformed UTF-8 that an editor or git setting could rewrite. Each maps
# to whether the jar accepts it.
GENERATED_HEADERS = {
    "crlf_body.bosatsu": (True, b"package Gen/CrlfBody\nfrom Gen/A import a\n\nvalue = a\r\n"),
    "crlf_header.bosatsu": (False, b"package Gen/CrlfHeader\r\nfrom Gen/A import a\r\n"),
    "byte_order_mark.bosatsu": (False, b"\xef\xbb\xbfpackage Gen/ByteOrderMark\n"),
    "malformed_utf8_comment.bosatsu": (True, b"package Gen/Malformed\n# \xff\xfe is not UTF-8\nfrom Gen/A import a\n"),
}

# What Gazelle must report for the gazelle fixture's directives and imports.
GAZELLE_DIAGNOSTICS = (
    "//gazelle/conflict: # gazelle:bosatsu_test conflict: conflict_test is already a filegroup that does not test conflict",
    "//gazelle/conflict: # gazelle:bosatsu_test missing: there is no bosatsu_packages target missing here",
    "//gazelle/conflict: # gazelle:bosatsu_binary conflict_test Gz/Conflict: conflict_test is already a filegroup "
    "that does not run Gz/Conflict",
    "//gazelle/conflict: # gazelle:bosatsu_binary main Gz/Missing: no bosatsu_packages target here holds Gz/Missing",
    "//gazelle/conflict: # gazelle:bosatsu_binary conflict Gz/Conflict: conflict is already a bosatsu_packages that "
    "does not run Gz/Conflict",
    "//gazelle/unresolved: no target supplies Gz/Nowhere (Gz/Unresolved imports Gz/Nowhere)",
    "//gazelle/unresolved: Gz/Dup is supplied by //gazelle/dup:first and //gazelle/dup:second "
    "(Gz/Unresolved imports Gz/Dup)",
    "//gazelle/cycle/b: its deps form a cycle: //gazelle/cycle/b needs //gazelle/cycle/a (Gz/CycleB imports "
    "Gz/CycleAUtil), then //gazelle/cycle/a needs //gazelle/cycle/b (Gz/CycleA imports Gz/CycleB)",
)

DEPS_ATTR = re.compile(r"\n    (?:deps|exports) = \[[^\]]*\],")


def read_headers(command: list[str], sources: list[Path], out: Path) -> tuple[bool, str]:
    """Runs a header reader over sources; returns whether it succeeded and its output or error."""
    if out.exists():
        out.unlink()
    result = subprocess.run([*command, *(arg for source in sources for arg in ("--src", str(source))),
                             "--out", str(out)], capture_output=True, text=True)
    if result.returncode != 0:
        return False, result.stdout + result.stderr
    return True, out.read_text()


def header_parity_cases(ws: Workspace, candidate: Path) -> None:
    """Checks Gazelle's Go header reader against the candidate jar's `tool headers`."""
    ws.build("@rules_bosatsu_gazelle//cmd/headers")
    ws.run("cquery", "@rules_bosatsu_gazelle//cmd/headers", "--output=files")
    go_reader = [str(ws.root / ws.stdout.strip())]
    jar_reader = ["java", "-jar", str(candidate), "tool", "headers"]
    cases = ws.root.parent / "headers"
    cases.mkdir()
    rejected_fixtures = f"{(HEADER_FIXTURES / 'reject').relative_to(REPO)}/"
    tracked = checkout_files("*.bosatsu")
    accepted = [REPO / name for name in tracked if not name.startswith(rejected_fixtures)]
    rejected = [REPO / name for name in tracked if name.startswith(rejected_fixtures)]
    for name, (accepts, data) in GENERATED_HEADERS.items():
        (cases / name).write_bytes(data)
        (accepted if accepts else rejected).append(cases / name)

    jar_ok, jar_out = read_headers(jar_reader, accepted, cases / "jar.json")
    check(jar_ok, f"the jar rejected a header expected to parse:\n{jar_out}")
    go_ok, go_out = read_headers(go_reader, accepted, cases / "go.json")
    check(go_ok, f"the Go reader rejected a header the jar reads:\n{go_out}")
    jar_index, go_index = json.loads(jar_out), json.loads(go_out)
    differing = [(want, got) for want, got in zip(jar_index["packages"], go_index["packages"]) if want != got]
    check(jar_index == go_index and not differing,
          "the Go reader's headers differ from the jar's; first difference:\n"
          + ("\n".join(json.dumps(entry, ensure_ascii=False) for entry in differing[0]) if differing
             else f"{len(jar_index['packages'])} and {len(go_index['packages'])} packages"))

    # One file per run, since one rejected file fails the whole batch.
    def both_reject(index_source: tuple[int, Path]) -> str:
        index, source = index_source
        outcomes = [read_headers(reader, [source], cases / f"{kind}-{index}.json")
                    for kind, reader in (("jar", jar_reader), ("go", go_reader))]
        return "" if not outcomes[0][0] and not outcomes[1][0] else (
            f"{source}: the jar {'accepts' if outcomes[0][0] else 'rejects'} it and the Go reader "
            f"{'accepts' if outcomes[1][0] else 'rejects'} it")

    with concurrent.futures.ThreadPoolExecutor(max_workers=os.cpu_count()) as pool:
        mismatches = [message for message in pool.map(both_reject, enumerate(rejected)) if message]
    check(not mismatches, "\n".join(mismatches))
    print(f"ok: the Go header reader writes the jar's headers for {len(accepted)} sources and rejects the "
          f"{len(rejected)} the jar rejects")


def bosatsu_rules(ws: Workspace, expression: str) -> dict[str, dict[str, list[str]]]:
    """The explicitly set srcs, deps, exports and tags of each bosatsu_packages target in expression."""
    ws.run("query", f"kind(bosatsu_packages, {expression})", "--output=streamed_jsonproto")
    rules = {}
    for target in json_objects(ws.stdout):
        rule = target["rule"]
        attrs = {attr["name"]: attr.get("stringListValue", []) for attr in rule.get("attribute", [])
                 if attr.get("explicitlySpecified")}
        rules[rule["name"]] = {name: sorted(attrs.get(name, [])) for name in ("srcs", "deps", "exports", "tags")}
    return rules


def build_files(root: Path) -> dict[str, str]:
    return {str(path.relative_to(root)): path.read_text() for path in sorted(root.rglob("BUILD.bazel"))}


# Use the protobuf module's pinned executable on the CI platforms.
PROTOC_FLAG = "--@protobuf//bazel/toolchains:prefer_prebuilt_protoc"


def protobuf_cases(ws: Workspace) -> None:
    """Build the wrappers Gazelle just indexed, sharing the entity aspect."""
    schema_outputs = ws.root / "bazel-bin/gazelle/schemas"
    check(not list(schema_outputs.glob("*-descriptor-set.proto.bin")), "Gazelle built the proto descriptors")
    log = ws.root.parent / "protobuf.json"
    target = "//gazelle/roundtrip:read"
    # Generated and handwritten groups must see the same mapped signature
    # paths in the compiler arguments and in the interface label JSON.
    ws.build(target, PROTOC_FLAG, "--experimental_output_paths=strip", "--worker_sandboxing",
             f"--execution_log_json_file={log}")
    result = json.loads((ws.root / "bazel-bin/gazelle/roundtrip/read.json").read_bytes())
    check(result == ["Ada", "ok"], f"generated protobuf constructors/codecs failed to round-trip: {result}")
    generated = [s for s in json_objects(log.read_text()) if action_kind(s) == GENERATE_PROTOBUF]
    check(sorted(len(s["listedOutputs"]) for s in generated) == [1, 2],
          f"expected one action per proto_library with one output per direct file: {generated}")
    for spawn in generated:
        inputs = [i["path"] for i in spawn["inputs"]]
        check(any(p.endswith("-descriptor-set.proto.bin") for p in inputs), f"no descriptors: {inputs}")
        check(not any(p.endswith((".proto", ".bosatsu_package")) for p in inputs),
              f"unexpected protobuf generation inputs: {inputs}")
    # Copy can use Entity through Payload's public signature. Roundtrip
    # explicitly imports Entity, so leaving out its wrapper must fail.
    build = ws.root / "gazelle/roundtrip/BUILD.bazel"
    before = build.read_text()
    try:
        build.write_text(before.replace('        "//gazelle/schemas:types",\n', ""))
        ws.build(target, PROTOC_FLAG, ok=False,
                 expect=("Gz/Roundtrip imports Proto/Demo/V1/Entity from implicit interface",))
    finally:
        build.write_text(before)
    print("ok: two proto libraries generate three packages once, round-trip a public message, enum and oneof, "
          "and enforce direct imports")


def gazelle_cases(bazel: Bazel, tags: str, candidate: Path) -> None:
    """Checks the Gazelle extension and its Go header reader (stage 2c).

    The workspace downloads rules_go, Gazelle and the Go SDK, so it runs
    online. Under the checkout toolchain, so groups importing core build.
    """
    bazel.online = True
    ws = bazel.workspace("gazelle", tags, layout=GAZELLE_LAYOUT)
    version = re.search(r'bazel_dep\(name = "gazelle", version = ("[^"]+")\)', (GAZELLE / "MODULE.bazel").read_text())
    check(version is not None, f"no gazelle bazel_dep in {GAZELLE / 'MODULE.bazel'}")
    with (ws.root / "MODULE.bazel").open("a") as module:
        module.write(GAZELLE_MODULE.format(path=json.dumps(str(GAZELLE)), version=version.group(1)))
    (ws.root / "BUILD.bazel").write_text(GAZELLE_BUILD)
    ws.test("@rules_bosatsu_gazelle//...")
    print("ok: the Go header reader and the Gazelle extension pass their unit tests")

    header_parity_cases(ws, candidate)

    # The packages fixtures lose every deps and exports attribute; Gazelle must write
    # them back. The gazelle fixture's BUILD.in files become BUILD files, and
    # its BUILD.out files say what Gazelle writes there.
    regenerated = " + ".join(f"//{package}/..." for package in REGENERATED)
    written = bosatsu_rules(ws, regenerated)
    for package in REGENERATED:
        build = ws.root / package / "BUILD.bazel"
        stripped, count = DEPS_ATTR.subn("", build.read_text())
        check(count > 0, f"{build} has no deps to strip")
        build.write_text(stripped)
    fixture = ws.root / "gazelle"
    expected = {}
    for path in sorted(fixture.rglob("BUILD.*")):
        if path.name == "BUILD.in":
            path.rename(path.with_name("BUILD.bazel"))
        elif path.name == "BUILD.out":
            expected[str(path.with_name("BUILD.bazel").relative_to(fixture))] = path.read_text()
            path.unlink()
    output = ws.run("run", "//:gazelle")
    for text in GAZELLE_DIAGNOSTICS:
        check(text in output, f"expected {text!r} in Gazelle's output:\n{output}")
    generated = build_files(fixture)
    for name in sorted(set(expected) | set(generated)):
        check(generated.get(name) == expected.get(name),
              f"Gazelle wrote {name} as:\n{generated.get(name)}\nexpected:\n{expected.get(name)}")
    print("ok: Gazelle writes the gazelle fixture's groups, deps, exports, tests and binaries, and reports conflicts, "
          "unresolved imports and a cycle between groups")

    # Both attributes come back exactly. Gazelle also repairs the manual
    # groups with missing or redundant labels, so every group builds.
    rewritten = bosatsu_rules(ws, regenerated)
    check(sorted(rewritten) == sorted(written), f"Gazelle changed the groups: {sorted(written)} to {sorted(rewritten)}")
    for label, attrs in written.items():
        for attr in ("deps", "exports"):
            if "manual" not in attrs["tags"]:
                check(rewritten[label][attr] == attrs[attr],
                      f"Gazelle wrote {label}'s {attr} as {rewritten[label][attr]}, expected {attrs[attr]}")
            twins = {tuple(other[attr]) for other in rewritten.values() if other["srcs"] == attrs["srcs"]}
            check(len(twins) == 1, f"groups with {label}'s sources got different {attr}: {twins}")
    buildable = bosatsu_rules(ws, f"{regenerated} + //gazelle/... - //gazelle/cycle/... - //gazelle/unresolved/...")
    protobuf_cases(ws)
    ws.build(*buildable, "//gazelle/kept:config", PROTOC_FLAG)
    check(json.loads((ws.root / "bazel-bin/gazelle/kept/config.json").read_bytes()) == 4,
          "Gazelle changed the handwritten JSON target")
    repaired = sum("manual" in attrs["tags"] for attrs in written.values())
    print(f"ok: Gazelle writes back the packages fixtures' deps and exports, repairing the {repaired} groups written to fail, "
          f"and all {len(buildable)} groups build")

    # With -index=lazy, Gazelle indexes only the directory it updates, so
    # the extension keeps the deps it cannot check. Gazelle 1's default
    # index covers every directory even when one is named.
    # A source that does not parse leaves its directory as it is. Its
    # package drops out of the index, so every group keeps its deps rather
    # than lose its edge to that directory.
    before = build_files(ws.root)
    base = fixture / "base" / "Base.bosatsu"
    base_source = base.read_text()
    base.write_text("package Gz/Base\n\nfrom Gz/Other import\n")
    (fixture / "base" / "Extra.bosatsu").write_text("package Gz/Extra\n")
    output = ws.run("run", "//:gazelle")
    for text in ("gazelle/base/Base.bosatsu:3:21: expected a space and an imported name after import",
                 "//gazelle/base: leaving its Bosatsu targets unchanged until every source parses",
                 "bosatsu: some sources do not parse, so existing deps are kept"):
        check(text in output, f"expected {text!r} in Gazelle's output:\n{output}")
    check(build_files(ws.root) == before, "Gazelle changed BUILD files while a source did not parse")
    base.write_text(base_source)
    (fixture / "base" / "Extra.bosatsu").unlink()
    print("ok: while a source does not parse, Gazelle reports it and changes no BUILD file")

    app = ws.root / "gazelle" / "app" / "BUILD.bazel"
    output = ws.run("run", "//:gazelle", "--", "-index=lazy", "gazelle/app")
    check("pass -index=all to resolve imports" in output, f"a lazy Gazelle run gave no warning:\n{output}")
    check(build_files(ws.root) == before, "a lazily indexed Gazelle run changed BUILD files")
    stripped, count = DEPS_ATTR.subn("", app.read_text())
    check(count == 1, f"{app} has no deps to strip")
    app.write_text(stripped)
    ws.run("run", "//:gazelle", "--", "gazelle/app")
    check(build_files(ws.root) == before, "Gazelle updating only //gazelle/app did not restore its deps")
    ws.run("run", "//:gazelle")
    check(build_files(ws.root) == before, "a second Gazelle run changed BUILD files")
    print("ok: a second Gazelle run leaves every BUILD file unchanged; a lazily indexed run keeps the deps it "
          "cannot check, and one updating a single directory restores them")


def tag_cases(bazel: Bazel, version: str, manifest_sha256: str) -> None:
    hex_a = "a" * 64
    ws = bazel.workspace("tags", tag(version="0.0.0-unknown"))
    for tags, message in [
        (tag(), "set version to use a catalog release, or compiler_jar or compiler_jar_path with compiler_sha256"),
        (tag(version="0.0.0-unknown"), "unknown version \"0.0.0-unknown\"; this rules_bosatsu knows"),
        (tag(version=version, manifest_sha256=hex_a),
         f"manifest_sha256 {hex_a} disagrees with the catalog, which pins version {version} to {manifest_sha256}"),
        (tag(compiler_jar="//staged:bosatsu.jar", compiler_jar_path="/abs/bosatsu.jar", compiler_sha256=hex_a),
         "set compiler_jar or compiler_jar_path, not both"),
        (tag(compiler_jar_path="relative/bosatsu.jar", compiler_sha256=hex_a),
         "compiler_jar_path must be an absolute path, got \"relative/bosatsu.jar\""),
        (tag(compiler_jar_path="/abs/bosatsu.jar"),
         "compiler_jar needs compiler_sha256 when no release manifest is selected"),
        (tag(compiler_jar_path="/abs/bosatsu.jar", compiler_sha256="sha256:" + hex_a),
         "compiler_sha256 must be 64 lowercase hexadecimal digits, got \"sha256:"),
        (tag(compiler_jar_path="/abs/bosatsu.jar", compiler_sha256=hex_a, manifest_sha256=hex_a),
         "manifest_sha256 needs version, release_manifest or release_manifest_path"),
        (tag(release_manifest_path="/abs/" + MANIFEST, compiler_jar_path="/abs/bosatsu.jar"),
         "a local release manifest needs manifest_sha256"),
        (tag(release_manifest_path="/abs/" + MANIFEST, manifest_sha256=hex_a),
         "a local release manifest needs compiler_jar or compiler_jar_path"),
        (tag(compiler_jar_path="/abs/bosatsu.jar", compiler_sha256=hex_a, core_library_path="/abs/" + CORE),
         "core_library needs a release manifest to pin it"),
        (tag(version=version, core_library="//staged:" + CORE, core_library_path="/abs/" + CORE),
         "set core_library or core_library_path, not both"),
        (tag(compiler_jar_path="/abs/bosatsu.jar", compiler_sha256=hex_a, c_runtime_archive_path="/abs/" + C_RUNTIME),
         "c_runtime_archive needs a release manifest to pin it"),
        (tag(version=version, c_runtime_archive="//staged:" + C_RUNTIME, c_runtime_archive_path="/abs/" + C_RUNTIME),
         "set c_runtime_archive or c_runtime_archive_path, not both"),
        (tag(version=version, c_runtime_archive_path="relative/" + C_RUNTIME),
         f"c_runtime_archive_path must be an absolute path, got \"relative/{C_RUNTIME}\""),
        (tag(version=version) + tag(version=version),
         "the root module must declare exactly one bosatsu.toolchain tag, found 2"),
    ]:
        ws.set_tags(tags)
        ws.build("--nobuild", "//app:hello", ok=False, expect=("bosatsu.toolchain: " + message,))
    print("ok: invalid toolchain tags are rejected")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--jar", required=True, type=Path, help="candidate compiler deploy jar")
    parser.add_argument("--bazel", default="bazel", help="bazel or bazelisk executable")
    parser.add_argument("--work-dir", type=Path, help="keep workspaces and caches here instead of a temporary directory")
    parser.add_argument("--version", default="0.0.71", help="catalog release to qualify")
    parser.add_argument("--cache-report", type=Path, help="write cold catalog action and output digests as JSON")
    args = parser.parse_args()
    # A pipe would otherwise buffer every "ok:" line until exit, so a CI log
    # cut off by a timeout could not show which case was running.
    sys.stdout.reconfigure(line_buffering=True)

    candidate = args.jar.resolve()
    candidate_sha256 = sha256(candidate)
    pins = catalog_pins()
    check(args.version in pins, f"{args.version} is not in {CATALOG}")
    manifest_sha256 = pins[args.version]

    # Resolve the directory so expected paths match the canonical paths Bazel
    # reports (macOS temporary directories live behind a /var symlink).
    work = (args.work_dir or Path(tempfile.mkdtemp(prefix="rules-bosatsu-"))).resolve()
    work.mkdir(parents=True, exist_ok=True)
    bazel = Bazel(args.bazel, work)
    try:
        probe = bazel.workspace("probe", tag(version=args.version))
        version = subprocess.run(
            [args.bazel, "--version"], cwd=probe.root, capture_output=True, text=True,
        ).stdout.strip()
        check(version == f"bazel {BAZEL_VERSION}", f"{args.bazel} runs {version!r}; use bazelisk so .bazelversion applies")

        release = catalog_cases(bazel, args.version, manifest_sha256)
        bazel.shutdown()
        jar_sha256 = release["manifest_json"]["compiler"]["sha256"]
        check(candidate_sha256 != jar_sha256, "--jar must differ from the catalog jar")
        local_jar_cases(bazel, candidate, candidate_sha256, jar_sha256)
        noisy_jvm_cases(bazel, candidate, candidate_sha256)
        bazel.shutdown()
        json_cases(bazel, candidate, candidate_sha256)
        bazel.shutdown()
        bundle_cases(bazel, candidate, candidate_sha256)
        bazel.shutdown()
        local_manifest_cases(bazel, release, args.version, manifest_sha256, candidate, candidate_sha256)
        bazel.shutdown()
        packages_cases(bazel, release, args.version, manifest_sha256, candidate, candidate_sha256)
        bazel.shutdown()
        cache_cases(bazel, candidate, candidate_sha256)
        mapped_cache_cases(bazel, args.version, candidate, candidate_sha256, args.cache_report)
        bazel.shutdown()
        native_cases(bazel, release, args.version, manifest_sha256, candidate, candidate_sha256)
        bazel.shutdown()
        published_test_cases(bazel, release, args.version, candidate, candidate_sha256)
        bazel.shutdown()
        checkout = checkout_toolchain(bazel, candidate)
        test_cases(bazel, checkout, candidate, candidate_sha256)
        bazel.shutdown()
        binary_cases(bazel, checkout)
        bazel.shutdown()
        import_cases(bazel, checkout)
        bazel.shutdown()
        lock_cases(bazel, checkout, candidate, candidate_sha256)
        bazel.shutdown()
        delivery_tutorial(bazel, checkout, candidate)
        bazel.shutdown()
        gazelle_cases(bazel, checkout, candidate)
        bazel.shutdown()
        tag_cases(bazel, args.version, manifest_sha256)
    except Failure as failure:
        print(f"FAIL: {failure}", file=sys.stderr)
        print(f"workspaces kept in {work}", file=sys.stderr)
        sys.exit(1)
    finally:
        bazel.shutdown()
    print("all rules_bosatsu checks passed")
    if not args.work_dir:
        remove_tree(work)


if __name__ == "__main__":
    main()
