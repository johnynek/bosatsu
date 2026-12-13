#!/usr/bin/env python3
"""Qualify rules_bosatsu (stages 1, 2a and 2b) with real Bazel.

Each case writes a throwaway workspace that depends on ./rules_bosatsu through
local_path_override and builds fixtures from rules_bosatsu/tests. Every
command runs as `bazel --ignore_all_rc_files`, so no user or CI bazelrc can
change the result. All cases share one repository cache. Only the first build
downloads the Bazel modules, the pinned JDK and the catalog release, and only
the first core build downloads core; every other build uses a fresh output
base and --repository_disable_download.

1. Catalog: `version = "0.0.71"` fetches the pinned manifest and the jar it
   names and compiles a Predef-only group. The core library and C runtime the
   manifest also lists are never fetched. An offline second workspace records
   MODULE.bazel.lock, which --lockfile_mode=error accepts unchanged and rejects
   once the tag changes.
2. Local jar only: the candidate jar, by absolute path and by label, resolves
   offline and never enters the repository cache. A persistent worker and a
   sandboxed one-shot action produce the same bytes. A failing compile
   reports its diagnostic, and the same worker process then compiles an
   edited source.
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
   served from the disk cache with the same bytes.
7. Invalid toolchain tags fail with specific messages.

Pass the candidate deploy jar with --jar. The candidate must differ from the
catalog jar (a local `sbt cli/assembly` does, because the release embeds its
runtime archive digest).
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

REPO = Path(__file__).resolve().parent.parent
RULES = REPO / "rules_bosatsu"
FIXTURE = RULES / "tests" / "compiler_toolchain"
PACKAGES = RULES / "tests" / "packages"
PACKAGES_LAYOUT = {name: PACKAGES / name for name in ("app", "prog", "strict")}
CACHE_LAYOUT = {"cache": PACKAGES / "cache"}
CATALOG = RULES / "private" / "catalog.bzl"
BAZEL_VERSION = (REPO / ".bazelversion").read_text().strip()

MANIFEST = "bosatsu-toolchain.json"
JAR = "bosatsu.jar"
OUTPUTS = ("hello.bosatsu_package", "hello.bosatsig")
COMPILE = "BosatsuCompile"
INSPECT = "BosatsuInspectLibrary"
CORE = "core.bosatsu_lib"

MODULE_TEMPLATE = """\
module(name = "rules_bosatsu_fixture")

bazel_dep(name = "rules_bosatsu")
local_path_override(module_name = "rules_bosatsu", path = {rules})

bosatsu = use_extension("@rules_bosatsu//:extensions.bzl", "bosatsu")
{tags}use_repo(bosatsu, "bosatsu_toolchains")

register_toolchains("@bosatsu_toolchains//:compiler")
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


def tag(**attrs: str) -> str:
    body = "".join(f"    {key} = {json.dumps(value)},\n" for key, value in attrs.items())
    return f"bosatsu.toolchain(\n{body})\n"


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


class Bazel:
    def __init__(self, executable: str, work: Path) -> None:
        self.executable = executable
        self.work = work
        self.repository_cache = work / "repository-cache"
        self.disk_cache = work / "disk-cache"
        # Each output base maps to the workspace that started its server, so
        # `bazel shutdown` runs where .bazelversion selects the same Bazel.
        self.output_bases: dict[Path, Path] = {}
        self.online = True

    def workspace(self, name: str, tags: str, staged: dict[str, Path] | None = None,
                  layout: dict[str, Path] | None = None) -> "Workspace":
        """Writes a workspace whose packages copy the fixture directories in `layout`."""
        root = self.work / name
        if root.exists():
            shutil.rmtree(root)
        ws = root / "ws"
        for package, fixture in (layout or {"app": FIXTURE}).items():
            shutil.copytree(fixture, ws / package)
        (ws / ".bazelversion").write_text(BAZEL_VERSION + "\n")
        workspace = Workspace(self, ws, root / "output-base")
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
    def __init__(self, bazel: Bazel, root: Path, output_base: Path) -> None:
        self.bazel = bazel
        self.root = root
        self.output_base = output_base
        self.stdout = ""

    def set_tags(self, tags: str) -> None:
        (self.root / "MODULE.bazel").write_text(
            MODULE_TEMPLATE.format(rules=json.dumps(str(RULES)), tags=tags)
        )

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
        output = result.stdout + result.stderr
        if (result.returncode == 0) != ok:
            tail = "\n".join(output.splitlines()[-40:])
            wanted = "succeed" if ok else "fail"
            raise Failure(f"expected `bazel {command} {' '.join(args)}` to {wanted} in {self.root}:\n{tail}")
        for text in expect:
            check(text in output, f"expected {text!r} in the output of `bazel {command} {' '.join(args)}`:\n{output}")
        return output

    def build(self, *args: str, ok: bool = True, expect: tuple[str, ...] = ()) -> str:
        return self.run("build", *args, ok=ok, expect=expect)

    def outputs(self) -> dict[str, bytes]:
        return {name: (self.root / "bazel-bin" / "app" / name).read_bytes() for name in OUTPUTS}

    def external_file(self, repo: str, name: str) -> Path:
        matches = [p for p in self.output_base.glob(f"external/*+{repo}/{name}")]
        check(len(matches) == 1, f"expected one {repo}/{name} under {self.output_base}, found {matches}")
        return matches[0]

    def action_key(self) -> str:
        self.run("aquery", f'mnemonic("{COMPILE}", //app:hello)', "--output=jsonproto")
        actions = json.loads(self.stdout).get("actions", [])
        check(len(actions) == 1, f"expected one {COMPILE} action, found {len(actions)}")
        return actions[0]["actionKey"]

    def compile_spawns(self, log: Path) -> list[dict]:
        return [s for s in json_objects(log.read_text()) if s.get("mnemonic") == COMPILE]

    def group_outputs(self, targets: list[str]) -> dict[str, bytes]:
        """The implementation and signature bytes of each //package:name group."""
        outputs = {}
        for target in targets:
            package, name = target[2:].split(":")
            for suffix in (".bosatsu_package", ".bosatsig"):
                path = self.root / "bazel-bin" / package / (name + suffix)
                outputs[f"{package}/{name}{suffix}"] = path.read_bytes()
        return outputs

    def action_inputs(self, query: str, mnemonic: str) -> list[str]:
        """The exec paths of the inputs of the one action that the aquery expression selects."""
        self.run("aquery", f'mnemonic("{mnemonic}", {query})', "--output=jsonproto")
        data = json.loads(self.stdout)
        actions = data.get("actions", [])
        check(len(actions) == 1, f"expected one {mnemonic} action for {query}, found {len(actions)}")
        fragments = {f["id"]: f for f in data.get("pathFragments", [])}
        artifacts = {a["id"]: a["pathFragmentId"] for a in data.get("artifacts", [])}
        depsets = {d["id"]: d for d in data.get("depSetOfFiles", [])}

        def path(fragment: int) -> str:
            parts = []
            while fragment:
                parts.append(fragments[fragment]["label"])
                fragment = fragments[fragment].get("parentId", 0)
            return "/".join(reversed(parts))

        found, pending, seen = set(), list(actions[0].get("inputDepSetIds", [])), set()
        while pending:
            depset_id = pending.pop()
            if depset_id in seen:
                continue
            seen.add(depset_id)
            found.update(depsets[depset_id].get("directArtifactIds", []))
            pending.extend(depsets[depset_id].get("transitiveDepSetIds", []))
        return sorted(path(artifacts[artifact]) for artifact in found)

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
        flags = [f"--strategy={COMPILE}={strategy}"]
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
            workers = sorted(path.name for path in ws.output_base.glob(f"bazel-workers/worker-*-{COMPILE}.log"))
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


def local_manifest_cases(bazel: Bazel, release: dict, version: str, manifest_sha256: str,
                         candidate: Path, candidate_sha256: str) -> None:
    jar_sha256 = release["manifest_json"]["compiler"]["sha256"]
    staged = {MANIFEST: release["manifest"], JAR: release["jar"]}
    for name, tags, staged_files in [
        ("manifest-label", tag(release_manifest="//staged:" + MANIFEST, manifest_sha256=manifest_sha256,
                               compiler_jar="//staged:" + JAR), staged),
        ("manifest-path", tag(release_manifest_path=str(release["manifest"]),
                              manifest_sha256=manifest_sha256,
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
    "//strict:leaf", "//strict:private", "//strict:use_sibling", "//strict:use_x", "//strict:wide", "//strict:y",
]

# Manual groups that must fail, with text their diagnostic must contain. The
# matrix is step 0e's, run through bosatsu_packages and its label map.
FAILING_GROUPS = [
    ("//app:consumer_missing_types", ("missing interface: Demo/Consumer -> Demo/Api -> Demo/Types",)),
    ("//strict:use_sibling_extra_y", ("unused direct interfaces: ", "strict/y.bosatsig (//strict:y)")),
    ("//strict:use_x_missing_y", ("missing interface: Strict/UseX -> Strict/X -> Strict/Y [",)),
    ("//strict:use_x_missing_leaf", ("missing interface: Strict/UseX -> Strict/X -> Strict/Y -> Strict/Leaf",)),
    ("//strict:use_x_private", ("unused direct interfaces: ", "strict/private.bosatsig (//strict:private)")),
]


def packages_cases(bazel: Bazel, release: dict, version: str, manifest_sha256: str,
                   candidate: Path, candidate_sha256: str) -> None:
    jar_only = tag(compiler_jar_path=str(candidate), compiler_sha256=candidate_sha256)
    results = {}
    for strategy in ("worker", "sandboxed"):
        ws = bazel.workspace(f"packages-{strategy}", jar_only, layout=PACKAGES_LAYOUT)
        log = ws.root.parent / "execution.json"
        ws.build("//app:all", "//strict:all", f"--strategy={COMPILE}={strategy}", f"--execution_log_json_file={log}")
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
    for target, expect in FAILING_GROUPS:
        ws.build(target, ok=False, expect=expect)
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
         [f"--strategy={COMPILE}=sandboxed", f"--strategy={INSPECT}=sandboxed"]),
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
    ws.build("//app:consumer")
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
        mnemonics = {spawn.get("mnemonic") for spawn in spawns}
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
    args = parser.parse_args()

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
        bazel.shutdown()
        local_manifest_cases(bazel, release, args.version, manifest_sha256, candidate, candidate_sha256)
        bazel.shutdown()
        packages_cases(bazel, release, args.version, manifest_sha256, candidate, candidate_sha256)
        bazel.shutdown()
        cache_cases(bazel, candidate, candidate_sha256)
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
