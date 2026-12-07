#!/usr/bin/env python3
"""Compile separate Bosatsu groups and run their emitted C with the CI runtime."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile


ROOT = Path(__file__).resolve().parents[1]
HEADER = "bosatsu_ext_Demo_l_Native.h"
PROG_HEADER = "bosatsu_ext_Bosatsu_l_Prog.h"
PROVIDER_HEADER = "bosatsu_ext_Demo_l_NativeProgram.h"


def exercise(jar: Path, cc_conf: Path, work: Path, run_prefix: list[str]) -> None:
    # Only the separate native compile/link operation receives cc_conf.
    cc = json.loads(cc_conf.read_text())
    java = shutil.which("java")
    if not java:
        raise RuntimeError("java is required")

    producer = work / "producer"
    action = work / "action"
    empty_path = work / "empty-path"
    for directory in (producer, action, empty_path):
        directory.mkdir()
    java_env = dict(os.environ, PATH=str(empty_path))

    def run_mixed_executable(executable: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [*run_prefix, executable], cwd=work, capture_output=True, text=True, timeout=60
        )

    def tool(cwd: Path, *args: str) -> None:
        subprocess.run([java, "-jar", str(jar), "tool", *args], cwd=cwd,
                       env=java_env, check=True)

    def compile_group(out: str, sources: list[str], deps: list[str]) -> None:
        args = ["compile-packages", "--packages-out", out + ".pkg",
                "--sig-out", out + ".sig", "--error-unused-interfaces"]
        for name in sources:
            args.extend(["--src", name + ".bosatsu"])
        for name in deps:
            args.extend(["--direct-interface", name + ".sig"])
        tool(producer, *args)
        shutil.copyfile(producer / (out + ".pkg"), action / (out + ".pkg"))

    def compile_mixed_group(
        out: str,
        sources: list[str],
        *,
        reverse_inputs: bool = False,
        scope_map_path: str | None = None,
        dependency_context_path: str = "mixed_inputs/dependencies.json",
        interface_paths: list[str] | None = None,
    ) -> None:
        scope_map_path = scope_map_path or (
            "mixed_inputs/scope-map-reversed.json" if reverse_inputs
            else "mixed_inputs/scope-map.json"
        )
        interfaces = interface_paths or [
            "mixed_inputs/shared-v1.sig", "mixed_inputs/shared-v2.sig",
        ]
        if reverse_inputs:
            interfaces.reverse()
        args = [
            "compile-packages", "--packages-out", out + ".pkg", "--sig-out", out + ".sig",
            "--scope-map", scope_map_path,
            "--dependency-context", dependency_context_path,
            "--toolchain-manifest", "mixed_inputs/toolchain.json",
            "--error-unused-interfaces",
        ]
        for name in sources:
            args.extend(["--src", name])
        for signature in interfaces:
            args.extend(["--direct-interface", signature])
        tool(producer, *args)

    shutil.copyfile(ROOT / "test_workspace/Prog.bosatsu", producer / "Prog.bosatsu")
    (producer / "Native.bosatsu").write_text(
        "package Demo/Native\nexport native_id\nexternal def native_id(x: Int) -> Int\n"
    )
    (producer / "Types.bosatsu").write_text(
        "package Demo/Types\nexport Number()\nstruct Number(value: Int)\n"
    )
    (producer / "Api.bosatsu").write_text(
        "package Demo/Api\nfrom Demo/Types import Number\n"
        "export answer\nexposes Demo/Types\nanswer = Number(7)\n"
    )
    (producer / "Main.bosatsu").write_text(
        "package Demo/Main\n"
        "from Bosatsu/Prog import Main, Prog, pure\n"
        "from Demo/Api import answer\n"
        "from Demo/Types import Number\n"
        "export main\nexposes Bosatsu/Prog\n"
        "def run(args: List[String]) -> forall err. Prog[err, Int]:\n"
        "  _ = args\n"
        "  match answer:\n"
        "    case Number(value): pure(value)\n"
        "main = Main(run)\n"
    )
    (producer / "NativeProgram.bosatsu").write_text(
        "package Demo/NativeProgram\nfrom Bosatsu/Prog import Prog\n"
        "export get_program\nexposes Bosatsu/Prog\n"
        "external def get_program(args: List[String]) -> forall err. Prog[err, Int]\n"
    )
    (producer / "MainExternal.bosatsu").write_text(
        "package Demo/MainExternal\nfrom Bosatsu/Prog import Main\n"
        "from Demo/NativeProgram import get_program\n"
        "export main\nexposes Bosatsu/Prog\nmain = Main(get_program)\n"
    )
    (producer / "Dep.bosatsu").write_text(
        "package Demo/Dep\nfrom Demo/Native import native_id\nexport answer\n"
        "answer = native_id(7)\nchecks = Assertion(False, \"dependency must not run\")\n"
    )
    plain = (
        "package Demo/Plain\nfrom Demo/Dep import answer\n"
        "def private_check(x): x matches 7\n"
        "checks = Assertion(private_check(answer), \"plain expectation\")\n"
    )
    prog = (
        "package Demo/Effect\nfrom Bosatsu/Prog import ProgTest, pure\n"
        "checks = ProgTest(_ -> pure(Assertion(True, \"effect expectation\")))\n"
    )
    compile_group("prog", ["Prog"], [])
    compile_group("native", ["Native"], [])
    compile_group("dep", ["Dep"], ["native"])
    compile_group("types", ["Types"], [])
    compile_group("api", ["Api"], ["types"])
    compile_group("main", ["Main"], ["api", "types", "prog"])
    compile_group("provider", ["NativeProgram"], ["prog"])
    compile_group("main_external", ["MainExternal"], ["provider", "prog"])

    manifest = {
        "schema_version": 1, "kind": "local",
        "packages": [
            "api.pkg", "dep.pkg", "main.pkg", "main_external.pkg", "native.pkg",
            "prog.pkg", "provider.pkg", "suite.pkg", "types.pkg",
        ],
        "externals": [
            {"package": "Demo/Native", "symbols": ["native_id"]},
            {"package": "Demo/NativeProgram", "symbols": ["get_program"]},
            {"package": "Bosatsu/Prog", "symbols": ["pure"]},
        ],
    }
    (action / "runtime.json").write_text(json.dumps(manifest))

    # Compile the user's C binding against the header actually declared and
    # generated by this action, including Bosatsu's underscore mangling.
    binding = work / "binding.c"
    binding.write_text(
        f'#include "{HEADER}"\n'
        'BValue ___bsts_g_Demo_l_Native_l_native__id(BValue x) { return x; }\n'
    )
    for plain_ok, prog_ok in [(True, True), (False, True), (True, False)]:
        (producer / "Plain.bosatsu").write_text(
            plain if plain_ok else plain.replace("matches 7", "matches 8")
        )
        (producer / "Effect.bosatsu").write_text(
            prog if prog_ok else prog.replace("Assertion(True", "Assertion(False")
        )
        compile_group("suite", ["Plain", "Effect"], ["dep", "prog"])
        tool(action, "emit-c", "--test-packages", "suite.pkg",
             "--runtime-manifest", "runtime.json", "--out", "test.c",
             "--extern-header-out", "include/" + HEADER)
        subprocess.run(
            [cc["cc_path"], *cc["flags"], *cc["iflags"], "-I", action / "include",
             action / "test.c", binding, *cc["libs"], "-o", work / "suite"],
            check=True,
        )
        result = subprocess.run([work / "suite"], cwd=work, capture_output=True, text=True, timeout=60)
        report = result.stdout + result.stderr
        expected = 0 if plain_ok and prog_ok else 1
        if result.returncode != expected:
            raise AssertionError(f"expected exit {expected}, got {result.returncode}\n{report}")
        for suite in ("Demo/Plain", "Demo/Effect"):
            if suite not in report:
                raise AssertionError(f"missing suite {suite}\n{report}")
        if "Demo/Dep" in report or "dependency must not run" in report:
            raise AssertionError(f"ran tests outside the selected group\n{report}")
        if not plain_ok and "plain expectation" not in report:
            raise AssertionError(report)
        if not prog_ok and "effect expectation" not in report:
            raise AssertionError(report)
        print(f"native suite passed fixture with plain={plain_ok}, prog={prog_ok}, exit={expected}")

    # The emission action sees only copied implementation bundles and its
    # declared runtime manifest. Sources, signatures and native tool settings
    # stay outside the action directory.
    tool(action, "emit-c", "--main-packages", "main.pkg", "--main-package", "Demo/Main",
         "--runtime-manifest", "runtime.json", "--out", "program.c",
         "--extern-header-out", "include/" + PROG_HEADER)

    def compile_program(c_sources: list[Path], executable: Path) -> None:
        subprocess.run(
            [cc["cc_path"], *cc["flags"], "-Werror=implicit-function-declaration",
             "-I", action / "include", *cc["iflags"], *c_sources,
             *cc["libs"], "-o", executable],
            check=True,
        )

    compile_program([action / "program.c"], work / "program")
    result = subprocess.run([work / "program"], cwd=work, capture_output=True,
                            text=True, timeout=60)
    if result.returncode != 7:
        raise AssertionError(
            f"expected program exit 7, got {result.returncode}\n{result.stdout}{result.stderr}"
        )

    tool(action, "emit-c", "--main-packages", "main_external.pkg",
         "--main-package", "Demo/MainExternal", "--runtime-manifest", "runtime.json",
         "--out", "program_external.c", "--extern-header-out",
         "include/" + PROVIDER_HEADER)
    emitted_external_program = (action / "program_external.c").read_text()
    if PROG_HEADER in emitted_external_program:
        raise AssertionError(
            f"external-only main unexpectedly includes the Prog header:\n{emitted_external_program}"
        )

    # The declared native implementation is available only to this separate
    # compile/link operation, never to the compiled-input emission action.
    provider_impl = work / "native_program.c"
    provider_impl.write_text(
        f'#include "{PROVIDER_HEADER}"\n'
        f'#include "{PROG_HEADER}"\n'
        "BValue ___bsts_g_Demo_l_NativeProgram_l_get__program(BValue args) {\n"
        "    (void)args;\n"
        "    return ___bsts_g_Bosatsu_l_Prog_l_pure(bsts_integer_from_int(7));\n"
        "}\n"
    )
    compile_program([action / "program_external.c", provider_impl], work / "program_external")
    result = subprocess.run([work / "program_external"], cwd=work, capture_output=True,
                            text=True, timeout=60)
    if result.returncode != 7:
        raise AssertionError(
            f"expected external-only program exit 7, got {result.returncode}\n"
            f"{result.stdout}{result.stderr}"
        )

    # Exercise the existing mixed-scope decoder and C backend with the two
    # pinned Shared/Api releases that the library inspection fixtures use.
    # Compilation is source based; emission sees only the resulting bundle,
    # checked interface projections, library files, and declared manifest.
    fixture_root = producer / "test_workspace/inspect_library"
    fixture_root.mkdir(parents=True)
    for name in (
        "mixed_left.bosatsu.fixture", "mixed_right.bosatsu.fixture",
        "mixed_main.bosatsu.fixture", "mixed_plain_test.bosatsu.fixture",
        "mixed_prog_test.bosatsu.fixture", "mixed_native_left.bosatsu.fixture",
        "mixed_native_right.bosatsu.fixture", "mixed_native_main.bosatsu.fixture",
        "mixed_native_prog_test.bosatsu.fixture",
    ):
        shutil.copyfile(ROOT / "test_workspace/inspect_library" / name, fixture_root / name)
    shutil.copyfile(ROOT / "test_workspace/Prog.bosatsu", producer / "test_workspace/Prog.bosatsu")

    pins = json.loads((ROOT / "test_workspace/inspect_library/parser-context.json").read_text())
    shared_pins = sorted(
        (entry for entry in pins["libraries"] if entry["name"] == "shared"),
        key=lambda entry: entry["version"],
    )
    if [entry["version"] for entry in shared_pins] != ["1.0.0", "2.0.0"]:
        raise AssertionError("the pinned shared library fixture set changed")

    mixed_inputs = producer / "mixed_inputs"
    mixed_inputs.mkdir()
    for entry in shared_pins:
        version = entry["version"].split(".")[0]
        library_name = f"shared-v{version}.0.0.bosatsu_lib"
        shutil.copyfile(ROOT / entry["path"], mixed_inputs / library_name)
    dependencies = {
        "schema_version": 1,
        "libraries": [
            {
                "name": entry["name"],
                "version": entry["version"],
                "path": f"mixed_inputs/shared-v{entry['version'].split('.')[0]}.0.0.bosatsu_lib",
                "hashes": entry["hashes"],
            }
            for entry in shared_pins
        ],
    }
    (mixed_inputs / "dependencies.json").write_text(json.dumps(dependencies, sort_keys=True))

    for entry in shared_pins:
        version = entry["version"].split(".")[0]
        tool(
            producer, "inspect-library",
            "--input", f"mixed_inputs/shared-v{version}.0.0.bosatsu_lib",
            "--expected-name", "shared", "--expected-version", entry["version"],
            *sum((["--expected-hash", digest] for digest in entry["hashes"]), []),
            "--dependency-context", "mixed_inputs/dependencies.json",
            "--sig-out", f"mixed_inputs/shared-v{version}.sig",
            "--exposures-out", f"mixed_inputs/shared-v{version}-index.json",
        )

    native_context = json.loads(
        (ROOT / "test_workspace/inspect_library/native-context.json").read_text()
    )
    native_pins = sorted(
        native_context["libraries"], key=lambda entry: entry["version"]
    )
    if [(entry["name"], entry["version"]) for entry in native_pins] != [
        ("native_api", "1.0.0"), ("native_api", "2.0.0"),
    ]:
        raise AssertionError("the pinned native_api library fixture set changed")
    native_dependencies = {
        "schema_version": 1,
        "libraries": [
            {
                "name": entry["name"],
                "version": entry["version"],
                "path": f"mixed_inputs/native_api-v{entry['version'].split('.')[0]}.0.0.bosatsu_lib",
                "hashes": entry["hashes"],
            }
            for entry in native_pins
        ],
    }
    (mixed_inputs / "native-dependencies.json").write_text(
        json.dumps(native_dependencies, sort_keys=True)
    )
    for entry in native_pins:
        version = entry["version"].split(".")[0]
        library_name = f"native_api-v{version}.0.0.bosatsu_lib"
        shutil.copyfile(ROOT / entry["path"], mixed_inputs / library_name)
        tool(
            producer, "inspect-library",
            "--input", f"mixed_inputs/{library_name}",
            "--expected-name", entry["name"], "--expected-version", entry["version"],
            *sum(( ["--expected-hash", digest] for digest in entry["hashes"] ), []),
            "--dependency-context", "mixed_inputs/native-dependencies.json",
            "--sig-out", f"mixed_inputs/native-v{version}.sig",
            "--exposures-out", f"mixed_inputs/native-v{version}-index.json",
        )

    def member(name: str) -> dict[str, str]:
        return {"kind": "member", "package": name}

    def predef() -> dict[str, str]:
        return {"kind": "predef"}

    def library(version: str, name: str = "shared") -> dict[str, object]:
        return {"kind": "library", "identity": {"name": name, "version": version}}

    def edge(referrer: str, package: str, provider: dict[str, object]) -> dict[str, object]:
        return {"from": member(referrer), "package": package, "to": provider}

    def binding(
        referrer: str, package: str, provider: dict[str, object], signature: str | None = None,
    ) -> dict[str, object]:
        value = {
            "referrer": member(referrer), "package": package, "provider": provider,
        }
        if signature is not None:
            value["interface_path"] = signature
        return value

    shared_v1 = library("1.0.0")
    shared_v2 = library("2.0.0")
    left = "Mixed/Left"
    right = "Mixed/Right"
    main = "Mixed/Main"
    plain_test = "Mixed/PlainTest"
    prog_test = "Mixed/ProgTest"
    prog = "Bosatsu/Prog"
    local_dependencies = [
        *(edge(name, "Bosatsu/Predef", predef()) for name in (main, plain_test, prog_test)),
        edge(left, "Shared/Api", shared_v1),
        edge(right, "Shared/Api", shared_v2),
        edge(main, left, member(left)), edge(main, right, member(right)),
        edge(main, prog, member(prog)),
        edge(plain_test, left, member(left)), edge(plain_test, right, member(right)),
        edge(prog_test, left, member(left)), edge(prog_test, right, member(right)),
        edge(prog_test, prog, member(prog)),
    ]
    scope_map = {
        "schema_version": 1,
        "members": [prog, left, right, main, plain_test, prog_test],
        "dependencies": local_dependencies,
        "imports": [
            {
                "identity": {"name": "shared", "version": entry["version"]},
                "signature_path": f"mixed_inputs/shared-v{entry['version'].split('.')[0]}.sig",
                "exposures_path": f"mixed_inputs/shared-v{entry['version'].split('.')[0]}-index.json",
            }
            for entry in shared_pins
        ],
        "bindings": [
            binding(left, "Shared/Api", shared_v1, "mixed_inputs/shared-v1.sig"),
            binding(right, "Shared/Api", shared_v2, "mixed_inputs/shared-v2.sig"),
            *(binding(name, "Bosatsu/Predef", predef()) for name in (main, plain_test, prog_test)),
            binding(main, left, member(left)), binding(main, right, member(right)),
            binding(main, prog, member(prog)),
            binding(plain_test, left, member(left)), binding(plain_test, right, member(right)),
            binding(prog_test, left, member(left)), binding(prog_test, right, member(right)),
            binding(prog_test, prog, member(prog)),
        ],
    }
    (mixed_inputs / "scope-map.json").write_text(
        json.dumps(scope_map, ensure_ascii=False, sort_keys=True)
    )
    reversed_scope_map = {
        **scope_map,
        "members": list(reversed(scope_map["members"])),
        "dependencies": list(reversed(scope_map["dependencies"])),
        "imports": list(reversed(scope_map["imports"])),
        "bindings": list(reversed(scope_map["bindings"])),
    }
    (mixed_inputs / "scope-map-reversed.json").write_text(
        json.dumps(reversed_scope_map, ensure_ascii=False, sort_keys=True)
    )

    native_api_v1 = library("1.0.0", "native_api")
    native_api_v2 = library("2.0.0", "native_api")
    native_left = "Mixed/NativeLeft"
    native_right = "Mixed/NativeRight"
    native_main = "Mixed/NativeMain"
    native_prog_test = "Mixed/NativeProgTest"
    native_local_dependencies = [
        edge(native_main, "Bosatsu/Predef", predef()),
        edge(native_left, "Native/Api", native_api_v1),
        edge(native_right, "Native/Api", native_api_v2),
        edge(native_main, prog, member(prog)),
        edge(native_main, native_left, member(native_left)),
        edge(native_main, native_right, member(native_right)),
        edge(native_prog_test, prog, member(prog)),
        edge(native_prog_test, native_left, member(native_left)),
        edge(native_prog_test, native_right, member(native_right)),
    ]
    native_scope_map = {
        "schema_version": 1,
        "members": [prog, native_left, native_right, native_main, native_prog_test],
        "dependencies": native_local_dependencies,
        "imports": [
            {
                "identity": {"name": "native_api", "version": entry["version"]},
                "signature_path": f"mixed_inputs/native-v{entry['version'].split('.')[0]}.sig",
                "exposures_path": f"mixed_inputs/native-v{entry['version'].split('.')[0]}-index.json",
            }
            for entry in native_pins
        ],
        "bindings": [
            binding(native_main, "Bosatsu/Predef", predef()),
            binding(native_left, "Native/Api", native_api_v1, "mixed_inputs/native-v1.sig"),
            binding(native_right, "Native/Api", native_api_v2, "mixed_inputs/native-v2.sig"),
            binding(native_main, prog, member(prog)),
            binding(native_main, native_left, member(native_left)),
            binding(native_main, native_right, member(native_right)),
            binding(native_prog_test, prog, member(prog)),
            binding(native_prog_test, native_left, member(native_left)),
            binding(native_prog_test, native_right, member(native_right)),
        ],
    }
    (mixed_inputs / "native-scope-map.json").write_text(
        json.dumps(native_scope_map, ensure_ascii=False, sort_keys=True)
    )
    reversed_native_scope_map = {
        **native_scope_map,
        "members": list(reversed(native_scope_map["members"])),
        "dependencies": list(reversed(native_scope_map["dependencies"])),
        "imports": list(reversed(native_scope_map["imports"])),
        "bindings": list(reversed(native_scope_map["bindings"])),
    }
    (mixed_inputs / "native-scope-map-reversed.json").write_text(
        json.dumps(reversed_native_scope_map, ensure_ascii=False, sort_keys=True)
    )

    prog_source = ROOT / "test_workspace/Prog.bosatsu"
    runtime_prog_provider = ROOT / "c_runtime/bosatsu_ext_Bosatsu_l_Prog.c"
    mixed_native = mixed_inputs / "native"
    mixed_native.mkdir()
    shutil.copyfile(runtime_prog_provider, mixed_native / "Prog.c")
    provider_pins = json.loads(
        (ROOT / "test_workspace/inspect_library/native-provider-pins.json").read_text()
    )
    native_provider_hashes: dict[str, str] = {}
    for provider in provider_pins["providers"]:
        source = ROOT / "test_workspace/inspect_library" / provider["path"]
        actual_hash = hashlib.sha256(source.read_bytes()).hexdigest()
        if actual_hash != provider["sha256"]:
            raise AssertionError(
                f"native provider pin mismatch for {provider['path']}: "
                f"expected {provider['sha256']}, found {actual_hash}"
            )
        shutil.copyfile(source, mixed_native / provider["path"])
        native_provider_hashes[provider["path"]] = actual_hash
    prog_sha256 = hashlib.sha256(prog_source.read_bytes()).hexdigest()
    jar_sha256 = hashlib.sha256(jar.read_bytes()).hexdigest()
    native_prog_sha256 = hashlib.sha256(runtime_prog_provider.read_bytes()).hexdigest()
    toolchain = {
        "schema_version": 1,
        "compiler": {"uri": "candidate-assembly", "sha256": jar_sha256},
        "core": {
            "library_name": "core_alpha", "version": "9.0.1",
            "uri": "pinned-source-fixture", "sha256": "0" * 64,
        },
        "c_runtime": {"uri": "testC-vendored-runtime", "sha256": "0" * 64},
        "core_sources": {"Bosatsu/Prog": prog_sha256},
    }
    (mixed_inputs / "toolchain.json").write_text(json.dumps(toolchain, sort_keys=True))

    mixed_sources = [
        "test_workspace/Prog.bosatsu",
        *(f"test_workspace/inspect_library/{name}" for name in (
            "mixed_left.bosatsu.fixture", "mixed_right.bosatsu.fixture",
            "mixed_main.bosatsu.fixture", "mixed_plain_test.bosatsu.fixture",
            "mixed_prog_test.bosatsu.fixture",
        )),
    ]
    compile_mixed_group("mixed", mixed_sources)
    compile_mixed_group("mixed-reversed", list(reversed(mixed_sources)), reverse_inputs=True)
    if (producer / "mixed.pkg").read_bytes() != (producer / "mixed-reversed.pkg").read_bytes():
        raise AssertionError("reversed mixed source enumeration changed the compiled bundle")

    mixed_native_sources = [
        "test_workspace/Prog.bosatsu",
        *(f"test_workspace/inspect_library/{name}" for name in (
            "mixed_native_left.bosatsu.fixture", "mixed_native_right.bosatsu.fixture",
            "mixed_native_main.bosatsu.fixture", "mixed_native_prog_test.bosatsu.fixture",
        )),
    ]
    native_interfaces = ["mixed_inputs/native-v1.sig", "mixed_inputs/native-v2.sig"]
    compile_mixed_group(
        "mixed-native", mixed_native_sources,
        scope_map_path="mixed_inputs/native-scope-map.json",
        dependency_context_path="mixed_inputs/native-dependencies.json",
        interface_paths=native_interfaces.copy(),
    )
    compile_mixed_group(
        "mixed-native-reversed", list(reversed(mixed_native_sources)), reverse_inputs=True,
        scope_map_path="mixed_inputs/native-scope-map-reversed.json",
        dependency_context_path="mixed_inputs/native-dependencies.json",
        interface_paths=native_interfaces.copy(),
    )
    if (producer / "mixed-native.pkg").read_bytes() != (producer / "mixed-native-reversed.pkg").read_bytes():
        raise AssertionError("reversed native scope inputs changed the compiled bundle")

    mixed_action = action / "mixed_inputs"
    shutil.copytree(mixed_inputs, mixed_action, dirs_exist_ok=True)
    for bundle in ("mixed.pkg", "mixed-reversed.pkg", "mixed-native.pkg", "mixed-native-reversed.pkg"):
        shutil.copyfile(producer / bundle, action / "mixed_inputs" / bundle)
    action_prog_source = action / "test_workspace/Prog.bosatsu"
    action_prog_source.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(prog_source, action_prog_source)

    def mixed_runtime(bundle: str, manifest_name: str, *, reverse_inputs: bool = False) -> str:
        scope_map_path = (
            "mixed_inputs/scope-map-reversed.json" if reverse_inputs
            else "mixed_inputs/scope-map.json"
        )
        direct_interfaces = ["mixed_inputs/shared-v1.sig", "mixed_inputs/shared-v2.sig"]
        if reverse_inputs:
            direct_interfaces.reverse()
        manifest = {
            "schema_version": 2,
            "kind": "mixed",
            "packages": [f"mixed_inputs/{bundle}"],
            "scope_maps": [{
                "bundle": f"mixed_inputs/{bundle}",
                "scope_map": scope_map_path,
                "direct_interfaces": direct_interfaces,
            }],
            "dependency_context": "mixed_inputs/dependencies.json",
            "toolchain_manifest": "mixed_inputs/toolchain.json",
            "externals": [{
                "scope": member(prog), "package": prog, "symbols": ["pure"],
            }],
            "native_providers": [{
                "scope": member(prog), "package": prog,
                "implementation": "mixed_inputs/native/Prog.c",
                "sha256": native_prog_sha256,
                "header": "bosatsu_ext_Bosatsu_l_Prog.h",
                "symbols": [{
                    "name": "pure",
                    "c_symbol": "___bsts_g_Bosatsu_l_Prog_l_pure",
                }],
            }],
            "matched_sources": [{
                "bundle": f"mixed_inputs/{bundle}", "package": prog,
                "source": "test_workspace/Prog.bosatsu",
            }],
        }
        (mixed_action / manifest_name).write_text(json.dumps(manifest, sort_keys=True))
        return f"mixed_inputs/{manifest_name}"

    for bundle, suffix in (("mixed.pkg", "forward"), ("mixed-reversed.pkg", "reversed")):
        runtime = mixed_runtime(
            bundle, f"runtime-{suffix}.json", reverse_inputs=suffix == "reversed"
        )
        program_c = f"mixed_inputs/program-{suffix}.c"
        program_header = f"mixed_inputs/program-{suffix}-include/bosatsu_ext_Bosatsu_l_Prog.h"
        tool(
            action, "emit-c", "--main-packages", f"mixed_inputs/{bundle}",
            "--main-package", main, "--runtime-manifest", runtime, "--out", program_c,
            "--extern-header-out", program_header,
        )
        test_c = f"mixed_inputs/tests-{suffix}.c"
        test_header = f"mixed_inputs/tests-{suffix}-include/bosatsu_ext_Bosatsu_l_Prog.h"
        tool(
            action, "emit-c", "--test-packages", f"mixed_inputs/{bundle}",
            "--runtime-manifest", runtime, "--out", test_c,
            "--extern-header-out", test_header,
        )

        def compile_mixed(
            c_source: str,
            include_dir: str,
            executable: Path,
            extra_sources: list[Path] | None = None,
        ) -> None:
            subprocess.run(
                [cc["cc_path"], *cc["flags"], "-Werror=implicit-function-declaration",
                 "-I", action / include_dir, *cc["iflags"], action / c_source,
                 *(extra_sources or []), *cc["libs"], "-o", executable],
                check=True,
            )

        program_exe = work / f"mixed-program-{suffix}"
        compile_mixed(program_c, f"mixed_inputs/program-{suffix}-include", program_exe)
        program_result = run_mixed_executable(program_exe)
        if program_result.returncode != 42:
            raise AssertionError(
                f"expected mixed program exit 42, got {program_result.returncode}\n"
                f"{program_result.stdout}{program_result.stderr}"
            )

        test_exe = work / f"mixed-tests-{suffix}"
        compile_mixed(test_c, f"mixed_inputs/tests-{suffix}-include", test_exe)
        test_result = run_mixed_executable(test_exe)
        report = test_result.stdout + test_result.stderr
        if test_result.returncode != 0:
            raise AssertionError(f"expected mixed tests to pass, got {test_result.returncode}\n{report}")
        for suite in (plain_test, prog_test):
            if suite not in report:
                raise AssertionError(f"missing mixed suite {suite}\n{report}")
        print(f"mixed program and private tests passed with {suffix} source order")

    for output in ("program", "tests"):
        forward = mixed_action / f"{output}-forward.c"
        reversed_order = mixed_action / f"{output}-reversed.c"
        if forward.read_bytes() != reversed_order.read_bytes():
            raise AssertionError(f"reversed mixed input order changed emitted {output} C")

    native_api_v1_scope = library("1.0.0", "native_api")
    native_api_v2_scope = library("2.0.0", "native_api")

    def native_provider(
        version: str, implementation: str, c_symbol: str,
    ) -> dict[str, object]:
        provider_file = f"mixed_native_{implementation}.c"
        return {
            "scope": library(version, "native_api"),
            "package": "Native/Api",
            "implementation": f"mixed_inputs/native/{provider_file}",
            "sha256": native_provider_hashes[provider_file],
            "header": "native_api.h",
            "symbols": [{"name": "native_value", "c_symbol": c_symbol}],
        }

    prog_provider = {
        "scope": member(prog),
        "package": prog,
        "implementation": "mixed_inputs/native/Prog.c",
        "sha256": native_prog_sha256,
        "header": "bosatsu_ext_Bosatsu_l_Prog.h",
        "symbols": [{
            "name": "pure", "c_symbol": "___bsts_g_Bosatsu_l_Prog_l_pure",
        }],
    }

    def native_runtime(mode: str, reverse_provider_order: bool) -> str:
        if mode == "shared":
            api_providers = [
                native_provider(version, "shared", "mixed_native_shared")
                for version in ("1.0.0", "2.0.0")
            ]
        elif mode == "distinct":
            api_providers = [
                native_provider("1.0.0", "v1", "mixed_native_v1"),
                native_provider("2.0.0", "v2", "mixed_native_v2"),
            ]
        elif mode == "conflict":
            api_providers = [
                native_provider("1.0.0", "v1", "mixed_native_conflict"),
                native_provider("2.0.0", "v2", "mixed_native_conflict"),
            ]
        else:
            raise AssertionError(f"unknown native provider mode {mode}")

        providers = api_providers + [prog_provider]
        externals = [
            {
                "scope": native_api_v1_scope, "package": "Native/Api",
                "symbols": ["native_value"],
            },
            {
                "scope": native_api_v2_scope, "package": "Native/Api",
                "symbols": ["native_value"],
            },
            {"scope": member(prog), "package": prog, "symbols": ["pure"]},
        ]
        direct_interfaces = ["mixed_inputs/native-v1.sig", "mixed_inputs/native-v2.sig"]
        if reverse_provider_order:
            providers.reverse()
            externals.reverse()
            direct_interfaces.reverse()
        manifest = {
            "schema_version": 2,
            "kind": "mixed",
            "packages": ["mixed_inputs/mixed-native.pkg"],
            "scope_maps": [{
                "bundle": "mixed_inputs/mixed-native.pkg",
                "scope_map": "mixed_inputs/native-scope-map.json",
                "direct_interfaces": direct_interfaces,
            }],
            "dependency_context": "mixed_inputs/native-dependencies.json",
            "toolchain_manifest": "mixed_inputs/toolchain.json",
            "externals": externals,
            "native_providers": providers,
            "matched_sources": [{
                "bundle": "mixed_inputs/mixed-native.pkg",
                "package": prog,
                "source": "test_workspace/Prog.bosatsu",
            }],
        }
        name = f"runtime-native-{mode}-{'reversed' if reverse_provider_order else 'forward'}.json"
        (mixed_action / name).write_text(json.dumps(manifest, sort_keys=True))
        return f"mixed_inputs/{name}"

    def emit_native(
        mode: str, reverse_provider_order: bool,
    ) -> tuple[str, str, str, str, str]:
        order = "reversed" if reverse_provider_order else "forward"
        runtime = native_runtime(mode, reverse_provider_order)
        c_source = f"mixed_inputs/native-{mode}-{order}.c"
        include_dir = f"mixed_inputs/native-{mode}-{order}-include"
        command = [
            "emit-c", "--main-packages", "mixed_inputs/mixed-native.pkg",
            "--main-package", "Mixed/NativeMain", "--runtime-manifest", runtime,
            "--out", c_source,
            "--extern-header-out", f"{include_dir}/bosatsu_ext_Bosatsu_l_Prog.h",
            "--extern-header-out", f"{include_dir}/native_api.h",
        ]
        if mode == "conflict":
            result = subprocess.run(
                [java, "-jar", str(jar), "tool", *command],
                cwd=action, env=java_env, capture_output=True, text=True,
            )
            error = result.stdout + result.stderr
            if result.returncode == 0:
                raise AssertionError("distinct providers sharing one C symbol emitted successfully")
            if "distinct verified native implementations" not in error:
                raise AssertionError(f"unexpected native-provider conflict diagnostic:\n{error}")
            if (action / c_source).exists():
                raise AssertionError("native-provider conflict left emitted C behind")
            print("distinct scoped providers sharing a C symbol were rejected during emission")
            return c_source, include_dir, "", "", runtime

        tool(action, *command)
        test_source = f"mixed_inputs/native-{mode}-{order}-tests.c"
        test_include_dir = f"mixed_inputs/native-{mode}-{order}-tests-include"
        tool(
            action, "emit-c", "--test-packages", "mixed_inputs/mixed-native.pkg",
            "--runtime-manifest", runtime, "--out", test_source,
            "--extern-header-out",
            f"{test_include_dir}/bosatsu_ext_Bosatsu_l_Prog.h",
            "--extern-header-out", f"{test_include_dir}/native_api.h",
        )
        return c_source, include_dir, test_source, test_include_dir, runtime

    native_outputs: dict[tuple[str, str], tuple[str, str, str, str, str]] = {}
    for mode in ("shared", "distinct"):
        for reversed_order in (False, True):
            order = "reversed" if reversed_order else "forward"
            native_outputs[(mode, order)] = emit_native(mode, reversed_order)
        forward_c, forward_include, forward_test, forward_test_include, _ = native_outputs[
            (mode, "forward")
        ]
        reversed_c, reversed_include, reversed_test, reversed_test_include, _ = native_outputs[
            (mode, "reversed")
        ]
        if (action / forward_c).read_bytes() != (action / reversed_c).read_bytes():
            raise AssertionError(f"provider record order changed emitted {mode} C")
        if (action / forward_test).read_bytes() != (action / reversed_test).read_bytes():
            raise AssertionError(f"provider record order changed emitted {mode} test C")
        for header in ("bosatsu_ext_Bosatsu_l_Prog.h", "native_api.h"):
            if (action / forward_include / header).read_bytes() != (
                action / reversed_include / header
            ).read_bytes():
                raise AssertionError(f"provider record order changed {mode} header {header}")
            if (action / forward_test_include / header).read_bytes() != (
                action / reversed_test_include / header
            ).read_bytes():
                raise AssertionError(f"provider record order changed {mode} test header {header}")

        provider_sources = (
            [mixed_action / "native/mixed_native_shared.c"] if mode == "shared" else [
                mixed_action / "native/mixed_native_v1.c",
                mixed_action / "native/mixed_native_v2.c",
            ]
        )
        executable = work / f"mixed-native-{mode}"
        compile_mixed(forward_c, forward_include, executable, provider_sources)
        result = run_mixed_executable(executable)
        expected = 30 if mode == "shared" else 44
        if result.returncode != expected:
            raise AssertionError(
                f"expected native {mode} provider result {expected}, got {result.returncode}\n"
                f"{result.stdout}{result.stderr}"
            )
        print(f"mixed executable passed with {mode} scoped native providers: {expected}")

        test_executable = work / f"mixed-native-tests-{mode}"
        compile_mixed(forward_test, forward_test_include, test_executable, provider_sources)
        test_result = run_mixed_executable(test_executable)
        report = test_result.stdout + test_result.stderr
        if test_result.returncode != 0 or native_prog_test not in report:
            raise AssertionError(
                f"native {mode} scoped-provider test failed with exit "
                f"{test_result.returncode}\n{report}"
            )
        print(f"mixed private ProgTest passed with {mode} scoped native providers")

    emit_native("conflict", False)

    expected_action_files = {
        "runtime.json", "api.pkg", "dep.pkg", "main.pkg", "main_external.pkg",
        "native.pkg", "prog.pkg", "provider.pkg", "suite.pkg", "types.pkg",
        "program.c", "program_external.c", "test.c", "include/" + HEADER,
        "include/" + PROG_HEADER, "include/" + PROVIDER_HEADER,
        "test_workspace/Prog.bosatsu",
    }
    expected_action_files.update(
        f"mixed_inputs/{name}"
        for name in (
            "dependencies.json", "scope-map.json", "scope-map-reversed.json", "toolchain.json",
            "shared-v1.0.0.bosatsu_lib", "shared-v2.0.0.bosatsu_lib",
            "shared-v1.sig", "shared-v2.sig", "shared-v1-index.json",
            "shared-v2-index.json", "mixed.pkg", "mixed-reversed.pkg",
            "native-dependencies.json", "native-scope-map.json",
            "native-scope-map-reversed.json",
            "native_api-v1.0.0.bosatsu_lib", "native_api-v2.0.0.bosatsu_lib",
            "native-v1.sig", "native-v2.sig", "native-v1-index.json", "native-v2-index.json",
            "mixed-native.pkg", "mixed-native-reversed.pkg",
            "native/Prog.c", "native/mixed_native_shared.c",
            "native/mixed_native_v1.c", "native/mixed_native_v2.c",
            "runtime-forward.json", "runtime-reversed.json",
            "runtime-native-shared-forward.json", "runtime-native-shared-reversed.json",
            "runtime-native-distinct-forward.json", "runtime-native-distinct-reversed.json",
            "runtime-native-conflict-forward.json",
            "program-forward.c", "program-reversed.c", "tests-forward.c", "tests-reversed.c",
            "program-forward-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "program-reversed-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "tests-forward-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "tests-reversed-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-shared-forward.c", "native-shared-reversed.c",
            "native-distinct-forward.c", "native-distinct-reversed.c",
            "native-shared-forward-tests.c", "native-shared-reversed-tests.c",
            "native-distinct-forward-tests.c", "native-distinct-reversed-tests.c",
            "native-shared-forward-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-shared-forward-include/native_api.h",
            "native-shared-reversed-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-shared-reversed-include/native_api.h",
            "native-distinct-forward-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-distinct-forward-include/native_api.h",
            "native-distinct-reversed-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-distinct-reversed-include/native_api.h",
            "native-shared-forward-tests-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-shared-forward-tests-include/native_api.h",
            "native-shared-reversed-tests-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-shared-reversed-tests-include/native_api.h",
            "native-distinct-forward-tests-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-distinct-forward-tests-include/native_api.h",
            "native-distinct-reversed-tests-include/bosatsu_ext_Bosatsu_l_Prog.h",
            "native-distinct-reversed-tests-include/native_api.h",
        )
    )
    actual_action_files = {
        path.relative_to(action).as_posix() for path in action.rglob("*") if path.is_file()
    }
    if actual_action_files != expected_action_files:
        raise AssertionError(
            f"unexpected emission action files: {sorted(actual_action_files)}; "
            f"expected {sorted(expected_action_files)}"
        )
    print("native program emitted from declared bundles and exited 7")
    print("external-only native program emitted without a Prog header and exited 7")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jar", type=Path, required=True)
    parser.add_argument("--cc-conf", type=Path, required=True)
    parser.add_argument(
        "--run-prefix", nargs=argparse.REMAINDER, default=[],
        help="command and arguments prepended when executing mixed native fixtures",
    )
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="bosatsu-emit-c-") as tmp:
        exercise(args.jar.resolve(), args.cc_conf.resolve(), Path(tmp), args.run_prefix)
