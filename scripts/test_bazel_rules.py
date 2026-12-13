#!/usr/bin/env python3
"""Qualify the rules_bosatsu compiler toolchain (stage 1) with real Bazel.

Each case writes a throwaway workspace that depends on ./rules_bosatsu through
local_path_override and builds the fixture in rules_bosatsu/tests. Every
command runs as `bazel --ignore_all_rc_files`, so no user or CI bazelrc can
change the result. All cases share one repository cache. Only the first build
downloads anything (Bazel modules, the pinned JDK and the catalog release);
every later build uses a fresh output base and --repository_disable_download.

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
5. Invalid toolchain tags fail with specific messages.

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
CATALOG = RULES / "private" / "catalog.bzl"
BAZEL_VERSION = (REPO / ".bazelversion").read_text().strip()

MANIFEST = "bosatsu-toolchain.json"
JAR = "bosatsu.jar"
OUTPUTS = ("hello.bosatsu_package", "hello.bosatsig")
COMPILE = "BosatsuCompile"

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
    pins = dict(re.findall(r'_release\("([^"]+)", "([0-9a-f]{64})"\)', CATALOG.read_text()))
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

    def workspace(self, name: str, tags: str, staged: dict[str, Path] | None = None) -> "Workspace":
        root = self.work / name
        if root.exists():
            shutil.rmtree(root)
        ws = root / "ws"
        (ws / "app").mkdir(parents=True)
        for source in FIXTURE.iterdir():
            shutil.copy2(source, ws / "app" / source.name)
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
    created = sorted(path.name.rsplit("+", 1)[1] for path in ws.output_base.glob("external/rules_bosatsu++bosatsu+*")
                     if path.is_dir())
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
        tag_cases(bazel, args.version, manifest_sha256)
    except Failure as failure:
        print(f"FAIL: {failure}", file=sys.stderr)
        print(f"workspaces kept in {work}", file=sys.stderr)
        sys.exit(1)
    finally:
        bazel.shutdown()
    print("all rules_bosatsu compiler toolchain checks passed")
    if not args.work_dir:
        remove_tree(work)


if __name__ == "__main__":
    main()
