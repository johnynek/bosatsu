#!/usr/bin/env python3
"""Qualify one exact compiler/core/runtime tuple before it is handed off.

The inputs are the staged files a release or CI job publishes together: the
detached manifest and the jar, each with a SHA-256 the caller already trusts,
the full core library, the compressed C runtime archive and the supported core
source replacement (test_workspace/Prog.bosatsu). `--cc-conf` must come from a
runtime installed from that same archive; installing it is preparation and
happens before this script runs.

1. The manifest and jar must match their pins before the candidate runs.
2. Every candidate launch runs in a fresh action directory holding only its
   declared inputs, with an empty PATH, a read-only home and a private JNA
   extraction directory (-Djna.tmpdir).
3. Each file command must give the same status, diagnostics and output bytes
   standalone, through `bazel-worker @params` and through a persistent worker.
4. Compiler-only verification and a Predef-only compile succeed with core and
   runtime absent.
5. A Bosatsu/Prog program and a ProgTest calling core externals are compiled
   against the binary core's verified interface, emitted, linked and run. The
   same program is built again from the matched Prog source and exits 7.
6. A rebuild replaces outputs that already exist, a failed request between
   builds leaves them untouched, and substituting the jar, core, runtime or
   source is rejected before anything is linked.

This proves only that these exact files work together; it does not check
arbitrary native implementations.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tarfile
import tempfile

# Reuse the candidate-worker harness's transport comparison without leaving
# bytecode in the source tree.
sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent))
import test_bazel_worker as worker  # noqa: E402

PROG = "Bosatsu/Prog"
QUAL = ["Qual/Main", "Qual/Test"]
TEST_SOURCE = (
    "package Qual/Test\nfrom Bosatsu/Prog import ProgTest, map, pure\n"
    "checks = ProgTest(_ -> map(pure(41), x -> Assertion(x matches 41, \"core Prog externals\")))\n"
)


def main_source(code: int) -> str:
    return (
        "package Qual/Main\nfrom Bosatsu/Prog import Main, Prog, pure\n"
        "export main\nexposes Bosatsu/Prog\n"
        "def run(args: List[String]) -> forall err. Prog[err, Int]:\n"
        f"  _ = args\n  pure({code})\nmain = Main(run)\n"
    )


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def require_pin(path: Path, expected: str, label: str) -> None:
    actual = sha256(path.read_bytes())
    if actual != expected:
        raise SystemExit(
            f"{label} {path} does not match its trusted SHA-256: expected {expected}, found {actual}"
        )


def explicit_java(java: str) -> str:
    """The absolute JVM executable, so launches never consult PATH."""
    settings = subprocess.run(
        [java, "-XshowSettings:properties", "-version"],
        capture_output=True, text=True, check=True,
    ).stderr
    for line in settings.splitlines():
        key, _, value = line.strip().partition(" = ")
        if key == "java.home":
            return str(Path(value) / "bin" / "java")
    raise SystemExit(f"cannot find java.home for {java}")


def restrict_launches(work: Path, jvm_args: list[str]) -> None:
    empty_path, home, jna = work / "empty-path", work / "read-only-home", work / "jna"
    for directory in (empty_path, home, jna):
        directory.mkdir()
    home.chmod(0o555)
    if os.access(home, os.W_OK):
        print(f"warning: {home} stays writable for this user (root?)", file=sys.stderr)
    worker.LAUNCH_ENV = dict(os.environ, PATH=str(empty_path), HOME=str(home))
    worker.LAUNCH_JVM_ARGS = (f"-Duser.home={home}", f"-Djna.tmpdir={jna}", *jvm_args)


class Action:
    """One clean action directory and its persistent worker."""

    def __init__(self, work: Path, name: str, java: str, jar: Path) -> None:
        self.cwd = work / name
        # Outputs go under out/, which exists before any request runs.
        (self.cwd / "out").mkdir(parents=True)
        self.java, self.jar = java, jar

    def __enter__(self) -> "Action":
        self.worker = worker.PersistentWorker(self.java, self.jar, self.cwd)
        return self

    def __exit__(self, kind: object, value: object, traceback: object) -> None:
        try:
            if kind is None:
                status, extra, _ = self.worker.finish()
                if status != 0 or extra:
                    raise AssertionError(f"worker exited with {status} and output {extra!r}")
        finally:
            self.worker.__exit__(kind, value, traceback)

    def write(self, name: str, data: bytes | str) -> str:
        path = self.cwd / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data.encode("utf-8") if isinstance(data, str) else data)
        return name

    def run(self, name: str, command: list[str], outputs: list[str], ok: bool = True) -> None:
        response = worker.compare_command(
            self.java, self.jar, self.cwd, self.worker, name, command, outputs,
            expect_success=ok,
        )
        print(f"{'passed' if ok else 'rejected'}: {name} (direct, @params, persistent agree)")
        if not ok:
            print("    " + str(response["output"]).strip().splitlines()[0])


def link_and_run(cc: dict, action: Action, c_file: str, exe: Path) -> subprocess.CompletedProcess[str]:
    subprocess.run(
        [cc["cc_path"], *cc["flags"], "-Werror=implicit-function-declaration",
         *cc["iflags"], action.cwd / c_file, *cc["libs"], "-o", exe],
        check=True,
    )
    return subprocess.run([exe], capture_output=True, text=True, timeout=60)


def expect_exit(result: subprocess.CompletedProcess[str], code: int, label: str) -> None:
    if result.returncode != code:
        raise AssertionError(
            f"{label}: expected exit {code}, got {result.returncode}\n{result.stdout}{result.stderr}"
        )
    print(f"passed: {label} exited {code}")


def qualify_program(
    action: Action, cc: dict, native: Path, *, binary: bool, core: dict, prog_externals: list[str],
) -> None:
    """Compile, emit, link and run Qual/Main and Qual/Test with Bosatsu/Prog
    taken from the binary core or from the matched Prog source."""
    a = action
    identity = {"name": core["library_name"], "version": core["version"]}
    provider = (
        {"kind": "library", "identity": identity} if binary
        else {"kind": "member", "package": PROG}
    )
    signature = "out/core.sig" if binary else None
    if binary:
        a.write("inputs/deps.json", json.dumps({"schema_version": 1, "libraries": [{
            **identity, "path": "inputs/core.bosatsu_lib", "hashes": [f"sha256:{core['sha256']}"],
        }]}))
        a.run("inspect core library", [
            "inspect-library", "--input", "inputs/core.bosatsu_lib",
            "--expected-name", identity["name"], "--expected-version", identity["version"],
            "--expected-hash", f"sha256:{core['sha256']}",
            "--dependency-context", "inputs/deps.json",
            "--sig-out", "out/core.sig", "--exposures-out", "out/core-index.json",
        ], ["out/core.sig", "out/core-index.json"])
    else:
        a.write("inputs/deps.json", json.dumps({"schema_version": 1, "libraries": []}))

    def binding(member: str) -> dict:
        value = {"referrer": {"kind": "member", "package": member}, "package": PROG, "provider": provider}
        if signature:
            value["interface_path"] = signature
        return value

    a.write("inputs/scope.json", json.dumps({
        "schema_version": 1,
        "members": QUAL if binary else [PROG, *QUAL],
        "dependencies": [
            {"from": {"kind": "member", "package": member}, "package": PROG, "to": provider}
            for member in QUAL
        ],
        "imports": [{
            "identity": identity, "signature_path": "out/core.sig",
            "exposures_path": "out/core-index.json",
        }] if binary else [],
        "bindings": [binding(member) for member in QUAL],
    }, sort_keys=True))
    sources = ["src/Main.bosatsu", "src/Test.bosatsu", *([] if binary else ["inputs/Prog.bosatsu"])]
    compile_command = [
        "compile-packages", "--packages-out", "out/qual.pkg", "--sig-out", "out/qual.sig",
        "--scope-map", "inputs/scope.json", "--dependency-context", "inputs/deps.json",
        "--toolchain-manifest", "toolchain.json", "--error-unused-interfaces",
        *sum((["--src", source] for source in sources), []),
        *(["--direct-interface", signature] if signature else []),
    ]

    def runtime(name: str, field: str | None = None, path: str | None = None) -> str:
        """The mixed runtime manifest, optionally with one input replaced."""
        manifest: dict[str, object] = {
            "schema_version": 2, "kind": "mixed", "packages": ["out/qual.pkg"],
            "scope_maps": [{
                "bundle": "out/qual.pkg", "scope_map": "inputs/scope.json",
                "direct_interfaces": [signature] if signature else [],
            }],
            "dependency_context": "inputs/deps.json", "toolchain_manifest": "toolchain.json",
            "externals": [{"scope": provider, "package": PROG, "symbols": prog_externals}],
            # The runtime's own Prog implementation, read from the archive.
            "native_providers": [{
                "scope": provider, "package": PROG, "implementation": "inputs/native/Prog.c",
                "sha256": sha256((a.cwd / "inputs/native/Prog.c").read_bytes()),
                "header": "bosatsu_ext_Bosatsu_l_Prog.h",
                "symbols": [{"name": name} for name in prog_externals],
            }],
            "runtime_archive": "inputs/runtime.tar.gz",
        }
        source = "inputs/Prog.bosatsu"
        if field == "source":
            source = path
        elif field is not None:
            manifest[field] = path
        if binary:
            manifest.setdefault("core_library", "inputs/core.bosatsu_lib")
        else:
            manifest["matched_sources"] = [{"bundle": "out/qual.pkg", "package": PROG, "source": source}]
        return a.write(f"inputs/{name}.json", json.dumps(manifest, sort_keys=True))

    def emit(label: str, manifest: str, ok: bool = True) -> None:
        a.run(f"emit {label} program", [
            "emit-c", "--main-packages", "out/qual.pkg", "--main-package", "Qual/Main",
            "--runtime-manifest", manifest, "--out", "out/main.c",
        ], ["out/main.c"], ok)

    mode = "binary core" if binary else "matched source"
    a.write("src/Main.bosatsu", main_source(7))
    a.write("src/Test.bosatsu", TEST_SOURCE)
    a.run(f"compile against {mode}", compile_command, ["out/qual.pkg", "out/qual.sig"])
    good = runtime("runtime")
    emit(mode, good)
    a.run(f"emit {mode} tests", [
        "emit-c", "--test-packages", "out/qual.pkg", "--runtime-manifest", good,
        "--out", "out/test.c",
    ], ["out/test.c"])
    expect_exit(link_and_run(cc, a, "out/main.c", native / "main"), 7, f"{mode} Prog program")
    tests = link_and_run(cc, a, "out/test.c", native / "test")
    expect_exit(tests, 0, f"{mode} ProgTest")
    if "Qual/Test" not in tests.stdout + tests.stderr:
        raise AssertionError(f"ProgTest suite did not run\n{tests.stdout}{tests.stderr}")

    # A substituted component fails emission, so nothing exists to link, and
    # the failed request keeps the outputs of the last good one.
    for field, path in [
        ("core_library", "inputs/core-substitute.bosatsu_lib") if binary
        else ("source", "inputs/Prog-tampered.bosatsu"),
        ("runtime_archive", "inputs/runtime-substitute.tar.gz"),
    ]:
        emit(f"{mode} with substituted {field}", runtime(f"runtime-{field}", field, path), ok=False)

    # Rebuild with changed bytes at the existing output paths: publication
    # replaces each output (and loads JNA to carry over its access controls).
    a.write("src/Main.bosatsu", main_source(8))
    a.run(f"recompile against {mode}", compile_command, ["out/qual.pkg", "out/qual.sig"])
    emit(f"{mode} rebuilt", good)
    expect_exit(link_and_run(cc, a, "out/main.c", native / "main-rebuilt"), 8, f"{mode} rebuilt program")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--manifest", type=Path, required=True)
    parser.add_argument("--manifest-sha256", required=True)
    parser.add_argument("--jar", type=Path, required=True)
    parser.add_argument("--jar-sha256", required=True)
    parser.add_argument("--core-library", type=Path, required=True)
    parser.add_argument("--runtime-archive", type=Path, required=True)
    parser.add_argument("--core-source", type=Path, required=True,
                        help="the Bosatsu/Prog source replacement listed in the manifest")
    parser.add_argument("--cc-conf", type=Path, required=True,
                        help="cc_conf.json of a runtime installed from --runtime-archive")
    parser.add_argument("--java", default="java")
    parser.add_argument("--jvm-arg", action="append", default=[],
                        help="extra JVM option for every candidate launch (repeatable)")
    args = parser.parse_args()

    # Authenticate before the candidate runs: nothing below trusts an unpinned file.
    require_pin(args.manifest, args.manifest_sha256, "manifest")
    require_pin(args.jar, args.jar_sha256, "compiler jar")
    manifest = json.loads(args.manifest.read_text())
    if manifest["compiler"]["sha256"] != args.jar_sha256:
        raise SystemExit("the manifest does not name the pinned compiler jar")
    jar = args.jar.resolve()
    java = explicit_java(args.java)
    cc = json.loads(args.cc_conf.read_text())
    core_bytes = args.core_library.read_bytes()
    prog = args.core_source.read_bytes()
    with tarfile.open(args.runtime_archive) as archive:
        member = archive.extractfile("c_runtime/bosatsu_ext_Bosatsu_l_Prog.c")
        if member is None:
            raise SystemExit("the runtime archive has no Bosatsu/Prog implementation")
        prog_native = member.read()
    prog_externals = sorted(set(re.findall(rb"^external def (\w+)", prog, re.MULTILINE)))

    with tempfile.TemporaryDirectory(prefix="bosatsu-qualify-") as tmp:
        work = Path(tmp)
        restrict_launches(work, args.jvm_arg)
        native = work / "native"
        native.mkdir()
        substitute_jar = work / "substitute.jar"
        substitute_jar.write_bytes(jar.read_bytes() + b"\0")
        try:
            require_pin(substitute_jar, args.jar_sha256, "compiler jar")
        except SystemExit:
            print("rejected: substituted jar before launch")
        else:
            raise AssertionError("a substituted jar passed its pin")

        def verify(*extra: str) -> list[str]:
            return ["verify-toolchain", "--manifest", "toolchain.json", "--compiler-jar", str(jar), *extra]

        with Action(work, "compiler-only", java, jar) as a:
            a.write("toolchain.json", args.manifest.read_bytes())
            a.write("src/Plain.bosatsu", "package Qual/Plain\nexport answer\nanswer = add(40, 2)\n")
            a.run("compiler-only verify", verify("--out", "out/compiler.ok"), ["out/compiler.ok"])
            a.run("Predef-only compile", [
                "compile-packages", "--packages-out", "out/plain.pkg", "--sig-out", "out/plain.sig",
                "--src", "src/Plain.bosatsu",
            ], ["out/plain.pkg", "out/plain.sig"])
            a.run("verify with absent core", verify(
                "--core-library", "inputs/core.bosatsu_lib", "--out", "out/core.ok",
            ), ["out/core.ok"], ok=False)

        for binary in (True, False):
            with Action(work, "binary-core" if binary else "matched-source", java, jar) as a:
                a.write("toolchain.json", args.manifest.read_bytes())
                a.write("inputs/core.bosatsu_lib", core_bytes)
                a.write("inputs/runtime.tar.gz", args.runtime_archive.read_bytes())
                a.write("inputs/Prog.bosatsu", prog)
                a.write("inputs/native/Prog.c", prog_native)
                # An unknown protobuf field keeps the core's name and version
                # but changes its bytes.
                a.write("inputs/core-substitute.bosatsu_lib", core_bytes + b"\xc0\x3e\x01")
                a.write("inputs/runtime-substitute.tar.gz", args.runtime_archive.read_bytes() + b"\0")
                a.write("inputs/Prog-tampered.bosatsu", prog + b"\n")
                a.write("inputs/Other.bosatsu", "package Bosatsu/Other\nexport x\nx = 1\n")
                if binary:
                    a.run("verify core and runtime", verify(
                        "--core-library", "inputs/core.bosatsu_lib",
                        "--runtime-archive", "inputs/runtime.tar.gz", "--out", "out/native.ok",
                    ), ["out/native.ok"])
                    for label, compiler, core, runtime in [
                        ("jar", substitute_jar, "core", "runtime"),
                        ("core", jar, "core-substitute", "runtime"),
                        ("runtime", jar, "core", "runtime-substitute"),
                    ]:
                        a.run(f"verify substituted {label}", [
                            "verify-toolchain", "--manifest", "toolchain.json",
                            "--compiler-jar", str(compiler),
                            "--core-library", f"inputs/{core}.bosatsu_lib",
                            "--runtime-archive", f"inputs/{runtime}.tar.gz", "--out", "out/rejected.ok",
                        ], ["out/rejected.ok"], ok=False)
                else:
                    a.run("verify matched source", verify(
                        "--core-source", "inputs/Prog.bosatsu", "--out", "out/source.ok",
                    ), ["out/source.ok"])
                    for label, source in [("tampered", "inputs/Prog-tampered.bosatsu"),
                                          ("unlisted", "inputs/Other.bosatsu")]:
                        a.run(f"verify {label} source", verify(
                            "--core-source", source, "--out", "out/rejected.ok",
                        ), ["out/rejected.ok"], ok=False)
                qualify_program(
                    a, cc, native, binary=binary, core=manifest["core"],
                    prog_externals=[name.decode() for name in prog_externals],
                )
    print(f"qualified toolchain manifest {args.manifest_sha256} with jar {args.jar_sha256}")


if __name__ == "__main__":
    main()
