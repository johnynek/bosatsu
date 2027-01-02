#!/usr/bin/env python3
"""Compare direct, one-shot, and persistent JVM file-command invocations."""
import argparse
import ast
from collections import deque
import hashlib
import io
import json
import os
from pathlib import Path
import re
import select
import shutil
import subprocess
import tarfile
import tempfile
import time
import zipfile
from collections.abc import Callable
from dataclasses import dataclass


ROOT = Path(__file__).resolve().parents[1]
SOURCE = "source files 雪/Suite API.bosatsu"
BUNDLE = "generated files 雪/test suite.pkg"
SIGNATURE = "generated files 雪/test suite.sig"
RUNTIME = "manifests 雪/runtime manifest.json"
ROOT_GRAPH = "graphs 雪/root group.json"

STRICT_SOURCES = "strict sources 雪"
STRICT_OUTPUTS = "strict outputs 雪"
STRICT_LEAF = f"{STRICT_SOURCES}/Leaf.bosatsu"
STRICT_Y = f"{STRICT_SOURCES}/Y.bosatsu"
STRICT_PRIVATE = f"{STRICT_SOURCES}/Private.bosatsu"
STRICT_SIBLING = f"{STRICT_SOURCES}/Sibling.bosatsu"
STRICT_X = f"{STRICT_SOURCES}/X.bosatsu"
STRICT_CLIENT = f"{STRICT_SOURCES}/Client.bosatsu"
STRICT_ONE = f"{STRICT_SOURCES}/One.bosatsu"
STRICT_TWO = f"{STRICT_SOURCES}/Two.bosatsu"
STRICT_LEFT = f"{STRICT_SOURCES}/Left.bosatsu"
STRICT_RIGHT = f"{STRICT_SOURCES}/Right.bosatsu"
STRICT_APP = f"{STRICT_SOURCES}/App.bosatsu"
STRICT_LABELS = "strict interface labels 雪.json"

STRICT_LEAF_SOURCE = (
    "package Leaf\nexport Leaf, leaf\nstruct Leaf(n: Int)\nleaf = Leaf(1)\n"
)
STRICT_Y_SOURCE = (
    "package Y\nfrom Leaf import Leaf, leaf\nexport Token(), token\n"
    "exposes Leaf\nstruct Token(value: Leaf)\ntoken = Token(leaf)\n"
)
STRICT_PRIVATE_SOURCE = "package Private\nexport enabled\nenabled = True\n"
STRICT_SIBLING_SOURCE = "package Sibling\nexport number\nnumber = 7\n"
STRICT_X_SOURCE = (
    "package X\nfrom Private import enabled\nfrom Y import token\n"
    "export shared\nexposes Y\nshared = if enabled: token\n         else: token\n"
)
STRICT_X_REDUCED_SOURCE = "package X\nexport shared\nshared = 1\n"
STRICT_CLIENT_X_SOURCE = "package Client\nfrom X import shared\nmain = [shared]\n"
STRICT_CLIENT_SIBLING_SOURCE = (
    "package Client\nfrom Sibling import number\nmain = number\n"
)
STRICT_PROVIDER_INT_SOURCE = (
    "package Shared/Api\nexport Token(), token\nstruct Token(value: Int)\ntoken = Token(1)\n"
)
STRICT_PROVIDER_BOOL_SOURCE = (
    "package Shared/Api\nexport Token(), token\nstruct Token(value: Bool)\ntoken = Token(True)\n"
)
STRICT_APP_BOTH_SOURCE = (
    "package App\nfrom Left import value as x\nfrom Right import value as y\nmain = (x, y)\n"
)
STRICT_APP_LEFT_SOURCE = "package App\nfrom Left import value\nmain = [value]\n"


# Every candidate launch, direct or persistent, uses these. The defaults inherit
# this process's environment; scripts/qualify_toolchain.py replaces them to run
# the exact release tuple with an empty PATH, a read-only home and a private
# JNA extraction directory.
LAUNCH_ENV: dict[str, str] | None = None
LAUNCH_JVM_ARGS: tuple[str, ...] = ()

RULES = ROOT / "rules_bosatsu"
# How the JVM's unified logging marks a warning line.
JVM_WARNING = b"[warning]"


def invoke(
    java: str, jar: Path, cwd: Path, *args: str, jvm_args: tuple[str, ...] = (),
) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(
        [java, *LAUNCH_JVM_ARGS, *jvm_args, "-jar", str(jar), *args],
        cwd=cwd,
        env=LAUNCH_ENV,
        capture_output=True,
        check=False,
        timeout=60,
    )


def check_result(
    label: str,
    direct: subprocess.CompletedProcess[bytes],
    worker: subprocess.CompletedProcess[bytes],
) -> None:
    for field in ("returncode", "stdout", "stderr"):
        expected = getattr(direct, field)
        actual = getattr(worker, field)
        if expected != actual:
            if field in ("stdout", "stderr"):
                expected_text = expected.decode("utf-8", errors="replace")
                actual_text = actual.decode("utf-8", errors="replace")
                detail = f"direct {field}:\n{expected_text}\nworker {field}:\n{actual_text}"
            else:
                detail = f"direct {field}: {expected}\nworker {field}: {actual}"
            raise AssertionError(f"{label} differs between direct and worker invocation\n{detail}")


# Use a real old-format release from before the Int64 externals were added.
LEGACY_CORE_VERSION = "7.0.1"
LEGACY_CORE = f"core_alpha-v{LEGACY_CORE_VERSION}.bosatsu_lib"
LEGACY_CORE_SIZE = 799196
LEGACY_CORE_SHA256 = "57b9336aede5f6f53ae2e4dc8199b311c98575bd365d93b4250b19c74e42cfb2"
LEGACY_CORE_BLAKE3 = "a6b1ec711d8411013f6859556acf28e8f41072f7a1f162c74b9f0f4c3d6cccfe"
INSPECTION_ROOT = "test_workspace/inspect_library/parser-v1.0.0.bosatsu_lib"
INSPECTION_CONTEXT = "test_workspace/inspect_library/parser-context.json"
SCOPED_INSPECTION_CONTEXT = "test_workspace/inspect_library/scoped-context.json"
PRIVATE_CORE_CONTEXT = "test_workspace/inspect_library/private-core-context.json"
INSPECTION_OUTPUTS = "inspection outputs 雪"


def inspection_command(
    input_path: str,
    name: str,
    version: str,
    hashes: list[str],
    *,
    descriptors_only: bool = False,
    dependency_context: str | None = None,
    outputs: dict[str, str] | None = None,
) -> list[str]:
    command = [
        "inspect-library",
        "--input",
        input_path,
        "--expected-name",
        name,
        "--expected-version",
        version,
    ]
    for digest in hashes:
        command.extend(["--expected-hash", digest])
    if descriptors_only:
        command.append("--descriptors-only")
    if dependency_context is not None:
        command.extend(["--dependency-context", dependency_context])
    for flag, path in (outputs or {}).items():
        command.extend([flag, path])
    return command


def copy_inspection_fixtures(prepared: Path, cwd: Path) -> None:
    destination = cwd / "test_workspace/inspect_library"
    shutil.copytree(prepared, destination, dirs_exist_ok=True)


def inspection_files(prepared: Path) -> tuple[dict[str, object], dict[str, object]]:
    if not prepared.is_dir():
        raise AssertionError(
            f"prepared inspection fixtures are missing: {prepared}; run "
            "python3 scripts/prepare_inspect_library_fixtures.py --out-dir <directory>"
        )
    root_pin_path = prepared / "parser-root.json"
    context_path = prepared / "parser-context.json"
    legacy_path = prepared / LEGACY_CORE
    required = [root_pin_path, context_path, legacy_path]
    missing = [path.name for path in required if not path.is_file()]
    if missing:
        raise AssertionError(
            f"prepared inspection fixtures at {prepared} are incomplete: {missing!r}; "
            "run scripts/prepare_inspect_library_fixtures.py"
        )
    root_pin = json.loads(root_pin_path.read_text(encoding="utf-8"))
    context = json.loads(context_path.read_text(encoding="utf-8"))
    legacy_bytes = legacy_path.read_bytes()
    actual_sha256 = sha256(legacy_bytes)
    if len(legacy_bytes) != LEGACY_CORE_SIZE or actual_sha256 != LEGACY_CORE_SHA256:
        raise AssertionError(
            "prepared legacy core does not match its immutable pin: "
            f"size={len(legacy_bytes)}, sha256={actual_sha256}"
        )
    if root_pin.get("schema_version") != 1 or len(root_pin.get("libraries", [])) != 1:
        raise AssertionError(f"invalid parser root pin file: {root_pin!r}")
    if context.get("schema_version") != 1 or not context.get("libraries"):
        raise AssertionError(f"invalid parser dependency context: {context!r}")
    return root_pin["libraries"][0], context


def _inspection_library_path(cwd: Path, relative: str) -> Path:
    return cwd / relative


def test_library_inspection(
    java: str, candidate_jar: Path, work: Path, prepared: Path
) -> None:
    root, context = inspection_files(prepared)
    fixture_by_identity = {
        (entry["name"], entry["version"]): entry for entry in context["libraries"]
    }
    if len(fixture_by_identity) != len(context["libraries"]):
        raise AssertionError("inspection fixture context repeats a library identity")

    # Descriptor discovery is a resolver loop: each invocation gets exactly
    # the selected child's bytes plus the authenticated pins from its parent.
    resolver_cwd = work / "inspection descriptor resolver workspace"
    resolver_cwd.mkdir()
    resolver_jar = Path("candidate compiler 雪.jar")
    shutil.copyfile(candidate_jar, resolver_cwd / resolver_jar)
    resolver_input_dir = resolver_cwd / "test_workspace/inspect_library"
    resolver_input_dir.mkdir(parents=True)
    resolver_output_dir = resolver_cwd / INSPECTION_OUTPUTS
    resolver_output_dir.mkdir()
    root_source = prepared / Path(root["path"]).name
    shutil.copyfile(root_source, resolver_cwd / INSPECTION_ROOT)
    with PersistentWorker(java, resolver_jar, resolver_cwd) as persistent:
        root_descriptor_path = f"{INSPECTION_OUTPUTS}/parser-descriptor.json"
        root_command = inspection_command(
            INSPECTION_ROOT,
            root["name"],
            root["version"],
            root["hashes"],
            descriptors_only=True,
            outputs={"--descriptor-out": root_descriptor_path},
        )
        compare_command(
            java,
            resolver_jar,
            resolver_cwd,
            persistent,
            "inspect-parser-root-descriptor",
            root_command,
            [root_descriptor_path],
            request_fields={"requestId": 300},
        )
        resolver_root_file = resolver_cwd / INSPECTION_ROOT
        original_root_bytes = resolver_root_file.read_bytes()
        for request_id, (visibility, dependency_field) in enumerate(
            (("public", 8), ("private", 9), ("unused transitive public", 10)),
            start=301,
        ):
            malformed_edge = malformed_dependency_version(
                original_root_bytes, dependency_field
            )
            resolver_root_file.write_bytes(malformed_edge)
            failed_edge = compare_command(
                java,
                resolver_jar,
                resolver_cwd,
                persistent,
                f"inspect-malformed-{visibility.replace(' ', '-')}-descriptor-version",
                inspection_command(
                    INSPECTION_ROOT,
                    "parser",
                    "1.0.0",
                    [f"sha256:{sha256(malformed_edge)}"],
                    descriptors_only=True,
                    outputs={"--descriptor-out": root_descriptor_path},
                ),
                [root_descriptor_path],
                expect_success=False,
                request_fields={"requestId": request_id},
            )
            if "invalid version" not in str(failed_edge["output"]) or "parser 1.0.0" not in str(failed_edge["output"]):
                raise AssertionError(
                    f"malformed {visibility} descriptor diagnostic lost its owner: {failed_edge!r}"
                )
            resolver_root_file.write_bytes(original_root_bytes)

        malformed_root = malformed_root_version(original_root_bytes)
        resolver_root_file.write_bytes(malformed_root)
        failed_root = compare_command(
            java,
            resolver_jar,
            resolver_cwd,
            persistent,
            "inspect-malformed-root-version",
            inspection_command(
                INSPECTION_ROOT,
                "parser",
                "1.0.0",
                [f"sha256:{sha256(malformed_root)}"],
                descriptors_only=True,
                outputs={"--descriptor-out": root_descriptor_path},
            ),
            [root_descriptor_path],
            expect_success=False,
            request_fields={"requestId": 304},
        )
        if "invalid version" not in str(failed_root["output"]):
            raise AssertionError(f"malformed root diagnostic omitted version validation: {failed_root!r}")
        resolver_root_file.write_bytes(original_root_bytes)
        root_descriptor = json.loads(
            (resolver_cwd / root_descriptor_path).read_text(encoding="utf-8")
        )
        if root_descriptor["identity"] != {"name": "parser", "version": "1.0.0"}:
            raise AssertionError(f"unexpected Parser descriptor identity: {root_descriptor!r}")
        (resolver_cwd / INSPECTION_ROOT).unlink()

        pending = deque(
            ("parser", "1.0.0", dependency)
            for dependency in root_descriptor["dependencies"]
        )
        expanded = {("parser", "1.0.0")}
        verified_edges = 0
        common_from_public: list[str] | None = None
        request_id = 301
        while pending:
            parent_name, parent_version, edge = pending.popleft()
            identity = edge["identity"]
            key = (identity["name"], identity["version"])
            fixture = fixture_by_identity.get(key)
            if fixture is None:
                raise AssertionError(f"no local fixture for authenticated edge to {key!r}")
            if not all(value.startswith("blake3:") for value in edge["hashes"]):
                raise AssertionError(f"fixture edge did not retain its BLAKE3-only pin: {edge!r}")

            relative_input = fixture["path"]
            selected_file = prepared / Path(relative_input).name
            local_file = _inspection_library_path(resolver_cwd, relative_input)
            local_file.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(selected_file, local_file)
            if len(list(resolver_cwd.glob("test_workspace/inspect_library/*.bosatsu_lib"))) != 1:
                raise AssertionError("descriptor discovery exposed more than the selected child file")

            output = f"{INSPECTION_OUTPUTS}/descriptor-{request_id}.json"
            command = inspection_command(
                relative_input,
                key[0],
                key[1],
                edge["hashes"],
                descriptors_only=True,
                outputs={"--descriptor-out": output},
            )
            compare_command(
                java,
                resolver_jar,
                resolver_cwd,
                persistent,
                f"inspect-child-{request_id}",
                command,
                [output],
                request_fields={"requestId": request_id},
            )
            document = json.loads((resolver_cwd / output).read_text(encoding="utf-8"))
            child_bytes = selected_file.read_bytes()
            actual_sha256 = sha256(child_bytes)
            if document["identity"] != identity or document["digests"]["sha256"] != actual_sha256:
                raise AssertionError(
                    f"child metadata was not derived from its authenticated bytes: {document!r}"
                )
            verified_edges += 1
            if parent_name == "public_child" and key[0] == "common":
                common_from_public = list(edge["hashes"])
            if key not in expanded:
                expanded.add(key)
                for child_edge in document["dependencies"]:
                    pending.append((key[0], key[1], child_edge))
            local_file.unlink()
            request_id += 1

        if verified_edges != 11 or len(expanded) != 9:
            raise AssertionError(
                f"Parser closure was not traversed edge by edge: "
                f"edges={verified_edges}, identities={len(expanded)}"
            )
        if common_from_public is None:
            raise AssertionError("the public side of the common diamond edge was not traversed")

    # A bad child pin must fail before any descriptor metadata replaces prior output.
    tamper_cwd = work / "inspection tamper workspace"
    tamper_cwd.mkdir()
    tamper_jar = Path("candidate compiler 雪.jar")
    shutil.copyfile(candidate_jar, tamper_cwd / tamper_jar)
    tamper_input = "test_workspace/inspect_library/common-v1.0.0.bosatsu_lib"
    tamper_file = tamper_cwd / tamper_input
    tamper_file.parent.mkdir(parents=True)
    tampered_common = (prepared / Path(fixture_by_identity[("common", "1.0.0")]["path"]).name).read_bytes() + b"\x00"
    tamper_file.write_bytes(tampered_common)
    tamper_output = f"{INSPECTION_OUTPUTS}/common-descriptor.json"
    (tamper_cwd / INSPECTION_OUTPUTS).mkdir()
    (tamper_cwd / tamper_output).write_bytes(b"previous descriptor\n")
    with PersistentWorker(java, tamper_jar, tamper_cwd) as persistent:
        failed = compare_command(
            java,
            tamper_jar,
            tamper_cwd,
            persistent,
            "inspect-tampered-child-before-descriptors",
            inspection_command(
                tamper_input,
                "common",
                "1.0.0",
                common_from_public,
                descriptors_only=True,
                outputs={"--descriptor-out": tamper_output},
            ),
            [tamper_output],
            expect_success=False,
            request_fields={"requestId": 340},
        )
        if "pin mismatch" not in str(failed["output"]):
            raise AssertionError(f"tampered child diagnostic omitted its pin failure: {failed!r}")

    # Full inspection consumes the complete declared graph and publishes the
    # independent signature, exposure, membership, implementation and root projections.
    full_cwd = work / "inspection full workspace"
    full_cwd.mkdir()
    full_jar = Path("candidate compiler 雪.jar")
    shutil.copyfile(candidate_jar, full_cwd / full_jar)
    copy_inspection_fixtures(prepared, full_cwd)
    output_paths = {
        "--sig-out": f"{INSPECTION_OUTPUTS}/parser.sig",
        "--exposures-out": f"{INSPECTION_OUTPUTS}/exposures.json",
        "--membership-out": f"{INSPECTION_OUTPUTS}/membership.json",
        "--implementation-out": f"{INSPECTION_OUTPUTS}/implementation.json",
        "--descriptor-out": f"{INSPECTION_OUTPUTS}/descriptor.json",
    }
    all_outputs = list(output_paths.values())
    output_dir = full_cwd / INSPECTION_OUTPUTS
    output_dir.mkdir()
    with PersistentWorker(java, full_jar, full_cwd) as persistent:
        command = inspection_command(
            INSPECTION_ROOT,
            root["name"],
            root["version"],
            root["hashes"],
            dependency_context=INSPECTION_CONTEXT,
            outputs=output_paths,
        )
        compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-full-graph",
            command,
            all_outputs,
            request_fields={"requestId": 350},
        )
        signature = (full_cwd / output_paths["--sig-out"]).read_bytes()
        exposures = json.loads((full_cwd / output_paths["--exposures-out"]).read_text(encoding="utf-8"))
        membership = json.loads((full_cwd / output_paths["--membership-out"]).read_text(encoding="utf-8"))
        implementation = json.loads((full_cwd / output_paths["--implementation-out"]).read_text(encoding="utf-8"))
        if not signature or not exposures.get("packages") or not membership.get("libraries"):
            raise AssertionError("full Parser inspection omitted a requested projection")
        shared_versions = {
            (item["identity"]["name"], item["identity"]["version"])
            for item in implementation["artifacts"]
            if item["identity"]["name"] == "shared"
        }
        if shared_versions != {("shared", "1.0.0"), ("shared", "2.0.0")}:
            raise AssertionError(f"private Shared releases lost their scopes: {shared_versions!r}")
        if not any(
            edge["to"]["name"] == "shared" and edge["from"]["name"] in {"left", "right"}
            for edge in implementation["edges"]
        ):
            raise AssertionError("implementation projection omitted private-version referring edges")

        signature_only = f"{INSPECTION_OUTPUTS}/signature-only.sig"
        compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-signature-only",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                root["hashes"],
                dependency_context=INSPECTION_CONTEXT,
                outputs={"--sig-out": signature_only},
            ),
            [signature_only],
            request_fields={"requestId": 351},
        )
        if (full_cwd / signature_only).read_bytes() != signature:
            raise AssertionError("signature-only inspection differs from the full signature projection")

        original_root_bytes = (full_cwd / INSPECTION_ROOT).read_bytes()
        malformed_target = malformed_dependency_version(original_root_bytes, 8)
        (full_cwd / INSPECTION_ROOT).write_bytes(malformed_target)
        malformed_signature = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-malformed-target-signature-only",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                [f"sha256:{sha256(malformed_target)}"],
                dependency_context=INSPECTION_CONTEXT,
                outputs={"--sig-out": signature_only},
            ),
            [signature_only],
            expect_success=False,
            request_fields={"requestId": 359},
        )
        if "invalid version" not in str(malformed_signature["output"]):
            raise AssertionError(
                f"signature-only inspection accepted a malformed target: {malformed_signature!r}"
            )

        malformed_root = malformed_root_version(original_root_bytes)
        (full_cwd / INSPECTION_ROOT).write_bytes(malformed_root)
        malformed_root_signature = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-malformed-root-signature-only",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                [f"sha256:{sha256(malformed_root)}"],
                dependency_context=INSPECTION_CONTEXT,
                outputs={"--sig-out": signature_only},
            ),
            [signature_only],
            expect_success=False,
            request_fields={"requestId": 360},
        )
        if "invalid version" not in str(malformed_root_signature["output"]):
            raise AssertionError(
                f"signature-only inspection accepted a malformed root: {malformed_root_signature!r}"
            )
        (full_cwd / INSPECTION_ROOT).write_bytes(original_root_bytes)

        # Reordering declarations preserves every canonical projection byte.
        reverse_context = dict(context)
        reverse_context["libraries"] = list(reversed(context["libraries"]))
        reverse_context_path = "test_workspace/inspect_library/parser-context-reversed.json"
        (full_cwd / reverse_context_path).write_text(
            json.dumps(reverse_context, sort_keys=True), encoding="utf-8"
        )
        reverse_outputs = {
            flag: f"{INSPECTION_OUTPUTS}/reordered-{Path(path).name}"
            for flag, path in output_paths.items()
        }
        compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-reordered-context",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                root["hashes"],
                dependency_context=reverse_context_path,
                outputs=reverse_outputs,
            ),
            list(reverse_outputs.values()),
            request_fields={"requestId": 352},
        )
        for original, reordered in zip(all_outputs, reverse_outputs.values()):
            if (full_cwd / original).read_bytes() != (full_cwd / reordered).read_bytes():
                raise AssertionError(f"reordered context changed projection bytes for {original}")

        # Equal identity aliases coalesce. Distinct bytes under one identity fail.
        common_entry = fixture_by_identity[("common", "1.0.0")]
        alias_path = "test_workspace/inspect_library/aliases/common-copy.bosatsu_lib"
        alias_file = full_cwd / alias_path
        alias_file.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(prepared / Path(common_entry["path"]).name, alias_file)
        alias_context = dict(context)
        alias_context["libraries"] = context["libraries"] + [
            dict(common_entry, path=alias_path)
        ]
        alias_context_path = "test_workspace/inspect_library/parser-context-alias.json"
        (full_cwd / alias_context_path).write_text(
            json.dumps(alias_context, sort_keys=True), encoding="utf-8"
        )
        alias_outputs = {
            flag: f"{INSPECTION_OUTPUTS}/alias-{Path(path).name}"
            for flag, path in output_paths.items()
        }
        compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-equal-alias",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                root["hashes"],
                dependency_context=alias_context_path,
                outputs=alias_outputs,
            ),
            list(alias_outputs.values()),
            request_fields={"requestId": 353},
        )
        alias_implementation = json.loads(
            (full_cwd / alias_outputs["--implementation-out"]).read_text(encoding="utf-8")
        )
        common_artifact = next(
            item for item in alias_implementation["artifacts"]
            if item["identity"] == {"name": "common", "version": "1.0.0"}
        )
        if len(common_artifact["paths"]) != 2:
            raise AssertionError(f"equal identity aliases were not retained: {common_artifact!r}")

        conflicting_path = "test_workspace/inspect_library/aliases/common-conflict.bosatsu_lib"
        conflicting_file = full_cwd / conflicting_path
        conflicting_file.write_bytes(alias_file.read_bytes() + b"\xf0\x01\x01")
        conflicting_entry = dict(
            common_entry,
            path=conflicting_path,
            hashes=[f"sha256:{sha256(conflicting_file.read_bytes())}"],
        )
        conflicting_context = dict(context)
        conflicting_context["libraries"] = context["libraries"] + [conflicting_entry]
        conflicting_context_path = "test_workspace/inspect_library/parser-context-conflict.json"
        (full_cwd / conflicting_context_path).write_text(
            json.dumps(conflicting_context, sort_keys=True), encoding="utf-8"
        )
        conflict = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-conflicting-alias",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                root["hashes"],
                dependency_context=conflicting_context_path,
                outputs=output_paths,
            ),
            all_outputs,
            expect_success=False,
            request_fields={"requestId": 354},
        )
        if "conflicting files claim common" not in str(conflict["output"]):
            raise AssertionError(f"conflicting alias diagnostic was not useful: {conflict!r}")

        # Omitting a declared dependency must fail without replacing any of
        # the projections which the previous successful inspection published.
        missing_context = dict(context)
        missing_context["libraries"] = [
            entry for entry in context["libraries"]
            if (entry["name"], entry["version"]) != ("legacy", "1.0.0")
        ]
        missing_context_path = "test_workspace/inspect_library/parser-context-missing.json"
        (full_cwd / missing_context_path).write_text(
            json.dumps(missing_context, sort_keys=True), encoding="utf-8"
        )
        missing = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-incomplete-context",
            inspection_command(
                INSPECTION_ROOT,
                root["name"],
                root["version"],
                root["hashes"],
                dependency_context=missing_context_path,
                outputs=output_paths,
            ),
            all_outputs,
            expect_success=False,
            request_fields={"requestId": 355},
        )
        if "legacy" not in str(missing["output"]):
            raise AssertionError(f"incomplete graph diagnostic omitted its missing dependency: {missing!r}")

        # Reuse the same path across a successful request, a changed dependency
        # with stale pins, and a successful recovery request in this worker.
        common_file = full_cwd / common_entry["path"]
        original_common = common_file.read_bytes()
        common_file.write_bytes(original_common + b"\xf0\x01\x01")
        changed = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-reused-path-bad-dependency",
            command,
            all_outputs,
            expect_success=False,
            request_fields={"requestId": 356},
        )
        if "pin mismatch" not in str(changed["output"]):
            raise AssertionError(f"same-path dependency edit escaped authentication: {changed!r}")
        common_file.write_bytes(original_common)
        recovered = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-reused-path-recovery",
            command,
            all_outputs,
            request_fields={"requestId": 357},
        )
        if recovered["exitCode"] != 0:
            raise AssertionError(f"persistent inspection did not recover after restoring a pin: {recovered!r}")

        # The second incoming Common edge is bad even though the first one has
        # already authenticated the same identity. Rewrite only pinned strings
        # in the serialized artifacts so every enclosing artifact remains a
        # valid protobuf with the exact expected edge order.
        private_entry = fixture_by_identity[("private_child", "1.0.0")]
        private_path = full_cwd / private_entry["path"]
        original_private = private_path.read_bytes()
        original_common_pin = next(
            digest for digest in common_entry["hashes"] if digest.startswith("blake3:")
        ).encode("ascii")
        bad_common_pin = ("sha256:" + "0" * 64).encode("ascii")
        if original_private.count(original_common_pin) != 1:
            raise AssertionError("could not identify the private-child Common descriptor pin")
        bad_private = original_private.replace(original_common_pin, bad_common_pin, 1)
        private_path.write_bytes(bad_private)
        bad_private_descriptor = f"{INSPECTION_OUTPUTS}/bad-private-descriptor.json"
        private_probe = invoke(
            java,
            full_jar,
            full_cwd,
            "tool",
            *inspection_command(
                private_entry["path"],
                "private_child",
                "1.0.0",
                [f"sha256:{sha256(bad_private)}"],
                descriptors_only=True,
                outputs={"--descriptor-out": bad_private_descriptor},
            ),
        )
        if private_probe.returncode != 0:
            raise AssertionError(
                "candidate jar could not inspect the modified private child for its new root pin: "
                + private_probe.stderr.decode("utf-8", errors="replace")
            )
        bad_private_doc = json.loads(
            (full_cwd / bad_private_descriptor).read_text(encoding="utf-8")
        )
        old_private_pin = next(
            digest for digest in private_entry["hashes"] if digest.startswith("blake3:")
        ).encode("ascii")
        new_private_pin = f"blake3:{bad_private_doc['digests']['blake3']}".encode("ascii")
        root_file = full_cwd / INSPECTION_ROOT
        original_root_bytes = root_file.read_bytes()
        if original_root_bytes.count(old_private_pin) != 1:
            raise AssertionError("could not identify the Parser private-child descriptor pin")
        bad_root_bytes = original_root_bytes.replace(old_private_pin, new_private_pin, 1)
        root_file.write_bytes(bad_root_bytes)
        bad_root_descriptor = f"{INSPECTION_OUTPUTS}/bad-root-descriptor.json"
        root_probe = invoke(
            java,
            full_jar,
            full_cwd,
            "tool",
            *inspection_command(
                INSPECTION_ROOT,
                "parser",
                "1.0.0",
                [f"sha256:{sha256(bad_root_bytes)}"],
                descriptors_only=True,
                outputs={"--descriptor-out": bad_root_descriptor},
            ),
        )
        if root_probe.returncode != 0:
            raise AssertionError(
                "candidate jar could not inspect the modified Parser root for its new pin: "
                + root_probe.stderr.decode("utf-8", errors="replace")
            )
        bad_root_doc = json.loads((full_cwd / bad_root_descriptor).read_text(encoding="utf-8"))
        bad_context = dict(context)
        bad_context["libraries"] = [
            dict(
                entry,
                hashes=[
                    f"blake3:{bad_private_doc['digests']['blake3']}",
                    f"sha256:{sha256(bad_private)}",
                ],
            )
            if (entry["name"], entry["version"]) == ("private_child", "1.0.0")
            else entry
            for entry in context["libraries"]
        ]
        bad_context_path = "test_workspace/inspect_library/parser-context-bad-diamond.json"
        (full_cwd / bad_context_path).write_text(
            json.dumps(bad_context, sort_keys=True), encoding="utf-8"
        )
        bad_diamond = compare_command(
            java,
            full_jar,
            full_cwd,
            persistent,
            "inspect-parser-second-diamond-edge-bad-pin",
            inspection_command(
                INSPECTION_ROOT,
                "parser",
                "1.0.0",
                [
                    f"blake3:{bad_root_doc['digests']['blake3']}",
                    f"sha256:{sha256(bad_root_bytes)}",
                ],
                dependency_context=bad_context_path,
                outputs=output_paths,
            ),
            all_outputs,
            expect_success=False,
            request_fields={"requestId": 358},
        )
        if "sha256 pin mismatch" not in str(bad_diamond["output"]) or "private_child" not in str(bad_diamond["output"]):
            raise AssertionError(f"second diamond edge failure lost its witness: {bad_diamond!r}")

    # The released legacy core provides real old-format signature and exposure
    # evidence, while its empty descriptor list remains separate from traversal.
    legacy_cwd = work / "inspection legacy core workspace"
    legacy_cwd.mkdir()
    legacy_jar = Path("candidate compiler 雪.jar")
    shutil.copyfile(candidate_jar, legacy_cwd / legacy_jar)
    copy_inspection_fixtures(prepared, legacy_cwd)
    legacy_input = f"test_workspace/inspect_library/{LEGACY_CORE}"
    legacy_context = "test_workspace/inspect_library/legacy-empty-context.json"
    (legacy_cwd / legacy_context).write_text(
        json.dumps({"schema_version": 1, "libraries": []}), encoding="utf-8"
    )
    legacy_outputs = {
        "--sig-out": f"{INSPECTION_OUTPUTS}/legacy.sig",
        "--exposures-out": f"{INSPECTION_OUTPUTS}/legacy-exposures.json",
        "--membership-out": f"{INSPECTION_OUTPUTS}/legacy-membership.json",
        "--descriptor-out": f"{INSPECTION_OUTPUTS}/legacy-descriptor.json",
    }
    (legacy_cwd / INSPECTION_OUTPUTS).mkdir()
    with PersistentWorker(java, legacy_jar, legacy_cwd) as persistent:
        legacy_command = inspection_command(
            legacy_input,
            "core_alpha",
            LEGACY_CORE_VERSION,
            [f"sha256:{LEGACY_CORE_SHA256}", f"blake3:{LEGACY_CORE_BLAKE3}"],
            dependency_context=legacy_context,
            outputs=legacy_outputs,
        )
        compare_command(
            java,
            legacy_jar,
            legacy_cwd,
            persistent,
            "inspect-released-legacy-core",
            legacy_command,
            list(legacy_outputs.values()),
            request_fields={"requestId": 370},
        )
        legacy_signature = (legacy_cwd / legacy_outputs["--sig-out"]).read_bytes()
        legacy_exposures = json.loads(
            (legacy_cwd / legacy_outputs["--exposures-out"]).read_text(encoding="utf-8")
        )
        legacy_descriptor = json.loads(
            (legacy_cwd / legacy_outputs["--descriptor-out"]).read_text(encoding="utf-8")
        )
        if not legacy_signature or not legacy_exposures.get("packages"):
            raise AssertionError("released legacy core did not yield nonempty signature/exposure projections")
        if legacy_descriptor["digests"] != {
            "sha256": LEGACY_CORE_SHA256,
            "blake3": LEGACY_CORE_BLAKE3,
        } or legacy_descriptor["dependencies"]:
            raise AssertionError(f"legacy core identity or empty descriptors changed: {legacy_descriptor!r}")



        # A manifest with a different library name must still check the
        # released core that the authenticated graph actually uses.
        legacy_identity = ("core_alpha", LEGACY_CORE_VERSION)
        fake_identity = ("bosatsu", "2.0.0")
        fake_core = (legacy_cwd / "test_workspace/inspect_library/bosatsu-v2.0.0.bosatsu_lib").read_bytes()
        core_context = "core-context.json"
        (legacy_cwd / core_context).write_text(json.dumps({
            "schema_version": 1,
            "libraries": [{
                "name": legacy_identity[0],
                "version": legacy_identity[1],
                "path": legacy_input,
                "hashes": [f"sha256:{LEGACY_CORE_SHA256}", f"blake3:{LEGACY_CORE_BLAKE3}"],
            }],
        }), encoding="utf-8")
        scope = "core-scope.json"
        interfaces = write_scoped_inputs(legacy_cwd, scope, STRICT_LABELS, {
            legacy_identity: {
                "identity": {"name": legacy_identity[0], "version": legacy_identity[1]},
                "signature_path": legacy_outputs["--sig-out"],
                "exposures_path": legacy_outputs["--exposures-out"],
                "public_index": legacy_exposures,
                "label": "//core:released",
            },
        }, [("Candidate/Core", "Bosatsu/Prog", legacy_identity)])
        node = "core.node.json"
        write_group_node(legacy_cwd, node, "//candidate:core", [("Candidate/Core", "Core.bosatsu", [])])
        toolchain = "core-toolchain.json"
        write_empty_toolchain_manifest(legacy_cwd, toolchain)
        manifest = json.loads((legacy_cwd / toolchain).read_text(encoding="utf-8"))
        stamp = "core-validated.stamp"
        command = scoped_validate_command(node, scope, core_context, toolchain, interfaces, stamp)
        for request_id, identity, digest in (
            (371, legacy_identity, LEGACY_CORE_SHA256),
            (372, fake_identity, hashlib.sha256(fake_core).hexdigest()),
        ):
            manifest["core"].update(library_name=identity[0], version=identity[1], sha256=digest)
            (legacy_cwd / toolchain).write_text(json.dumps(manifest), encoding="utf-8")
            response = compare_command(
                java, legacy_jar, legacy_cwd, persistent, f"validate-core-name-{identity[0]}",
                command, [stamp], expect_success=identity == legacy_identity,
                request_fields={"requestId": request_id},
            )
            if identity == fake_identity:
                assert_diagnostic(
                    response, "mismatched core name", "toolchain core identity mismatch",
                    f"expected bosatsu 2.0.0, found core_alpha {LEGACY_CORE_VERSION} "
                    f"via core_alpha {LEGACY_CORE_VERSION}",
                )

def output_bytes(cwd: Path, outputs: list[str]) -> dict[str, bytes]:
    result: dict[str, bytes] = {}
    for name in outputs:
        path = cwd / name
        if not path.is_file():
            raise AssertionError(f"command did not create expected output {name!r}")
        result[name] = path.read_bytes()
    return result


def workspace_snapshot(cwd: Path) -> dict[str, bytes]:
    result: dict[str, bytes] = {}
    for path in cwd.rglob("*"):
        relative = path.relative_to(cwd).as_posix()
        if path.is_symlink():
            result[relative] = b"L\0" + path.readlink().as_posix().encode("utf-8")
        elif path.is_file():
            result[relative] = b"F\0" + path.read_bytes()
        elif path.is_dir():
            result[relative] = b"D\0"
    return result


def path_states(cwd: Path, paths: list[str]) -> dict[str, tuple[str, bytes | str | None]]:
    states: dict[str, tuple[str, bytes | str | None]] = {}
    for name in paths:
        path = cwd / name
        if path.is_symlink():
            states[name] = ("symlink", path.readlink().as_posix())
        elif path.is_file():
            states[name] = ("file", path.read_bytes())
        elif path.is_dir():
            states[name] = ("directory", None)
        else:
            states[name] = ("absent", None)
    return states


def restore_path_states(
    cwd: Path, states: dict[str, tuple[str, bytes | str | None]]
) -> None:
    for name, (kind, value) in states.items():
        path = cwd / name
        if path.is_symlink() or path.is_file():
            path.unlink()
        elif path.is_dir() and kind != "directory":
            shutil.rmtree(path)
        if kind == "file":
            path.parent.mkdir(parents=True, exist_ok=True)
            assert isinstance(value, bytes)
            path.write_bytes(value)
        elif kind == "symlink":
            path.parent.mkdir(parents=True, exist_ok=True)
            assert isinstance(value, str)
            path.symlink_to(value)
        elif kind == "directory":
            path.mkdir(parents=True, exist_ok=True)


def assert_no_scratch(cwd: Path, label: str) -> None:
    leftovers = [
        path.relative_to(cwd).as_posix()
        for path in cwd.rglob("*")
        if ".bosatsu-stage-" in path.name or path.name.startswith("bosatsu-request-")
    ]
    if leftovers:
        raise AssertionError(f"{label} left request scratch behind: {leftovers!r}")


def changed_paths(before: dict[str, bytes], after: dict[str, bytes]) -> set[str]:
    return {
        name
        for name in before.keys() | after.keys()
        if before.get(name) != after.get(name)
    }


def without_jvm_trace_frames(message: str) -> str:
    return "".join(
        line for line in message.splitlines(keepends=True) if not line.startswith("\tat ")
    )


class PersistentWorker:
    """One bounded, context-managed reader for a real candidate JVM process."""

    def __init__(
        self, java: str, jar: Path, cwd: Path, timeout: float = 60, jvm_args: tuple[str, ...] = (),
    ):
        self.timeout = timeout
        self._stderr_dir = tempfile.TemporaryDirectory(prefix="bosatsu-worker-stderr-")
        self._stderr_path = Path(self._stderr_dir.name) / "stderr.log"
        try:
            with self._stderr_path.open("wb") as stderr_writer:
                self.process = subprocess.Popen(
                    [java, *LAUNCH_JVM_ARGS, *jvm_args, "-jar", str(jar), "tool", "bazel-worker",
                     "--persistent_worker"],
                    cwd=cwd,
                    env=LAUNCH_ENV,
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=stderr_writer,
                    bufsize=0,
                )
            assert self.process.stdin is not None
            assert self.process.stdout is not None
            self._stderr_reader = self._stderr_path.open("rb", buffering=0)
            self._stdout_buffer = bytearray()
        except BaseException:
            process = getattr(self, "process", None)
            if process is not None and process.poll() is None:
                process.kill()
                process.wait(timeout=5)
            self._stderr_dir.cleanup()
            raise

    def __enter__(self) -> "PersistentWorker":
        return self

    def __exit__(self, _kind: object, _value: object, _traceback: object) -> None:
        if self.process.poll() is None:
            self._stop()
        elif self.process.stdin is not None:
            try:
                self.process.stdin.close()
            except (BrokenPipeError, OSError):
                pass
            self.process.stdin = None
        if self.process.stdout is not None:
            self.process.stdout.close()
        self._stderr_reader.close()
        self._stderr_dir.cleanup()

    def _stop(self) -> None:
        if self.process.stdin is not None:
            try:
                self.process.stdin.close()
            except (BrokenPipeError, OSError):
                pass
            self.process.stdin = None
        if self.process.poll() is None:
            try:
                self.process.terminate()
            except ProcessLookupError:
                pass
            try:
                self.process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                self.process.kill()
                self.process.wait(timeout=5)

    def _send(self, payload: bytes) -> None:
        if self.process.poll() is not None or self.process.stdin is None:
            raise AssertionError("persistent worker exited before the next request")
        try:
            self.process.stdin.write(payload)
            self.process.stdin.flush()
        except (BrokenPipeError, OSError) as error:
            raise AssertionError("persistent worker closed stdin before its response") from error

    def _take_line(self) -> bytes | None:
        newline = self._stdout_buffer.find(b"\n")
        if newline < 0:
            return None
        line = bytes(self._stdout_buffer[: newline + 1])
        del self._stdout_buffer[: newline + 1]
        return line

    def _read_line(self) -> bytes:
        deadline = time.monotonic() + self.timeout
        while True:
            line = self._take_line()
            if line is not None:
                return line
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise AssertionError("timed out waiting for a complete persistent response line")
            assert self.process.stdout is not None
            ready, _, _ = select.select(
                [self.process.stdout], [], [], min(remaining, 0.05)
            )
            if ready:
                chunk = os.read(self.process.stdout.fileno(), 65536)
                if not chunk:
                    raise AssertionError("persistent worker closed stdout before a complete response")
                self._stdout_buffer.extend(chunk)
            elif self.process.poll() is not None:
                raise AssertionError(
                    "persistent worker exited without a response: "
                    f"{self.stderr_bytes().decode('utf-8', errors='replace')}"
                )

    def _read_response(self, expected_id: int) -> dict[str, object]:
        line = self._read_line()
        if not line.endswith(b"\n") or line.count(b"\n") != 1:
            raise AssertionError(f"worker response is not one LF-terminated frame: {line!r}")
        try:
            response = json.loads(line[:-1].decode("utf-8", errors="strict"))
        except (UnicodeDecodeError, json.JSONDecodeError) as error:
            raise AssertionError(f"worker wrote invalid response JSON: {line!r}") from error
        if not isinstance(response, dict):
            raise AssertionError(f"worker response is not a JSON object: {response!r}")
        if set(response) != {"requestId", "exitCode", "output", "wasCancelled"}:
            raise AssertionError(f"worker response has an unexpected shape: {response!r}")
        if type(response["requestId"]) is not int or response["requestId"] != expected_id:
            raise AssertionError(f"worker returned the wrong request ID: {response!r}")
        if type(response["exitCode"]) is not int or not isinstance(response["output"], str):
            raise AssertionError(f"worker returned invalid response fields: {response!r}")
        if type(response["wasCancelled"]) is not bool or response["wasCancelled"]:
            raise AssertionError(f"worker unexpectedly reported cancellation: {response!r}")
        self._assert_no_extra_stdout()
        self.assert_stderr_empty()
        if self.process.poll() is not None:
            raise AssertionError("persistent worker exited before stdin was closed")
        return response

    def _assert_no_extra_stdout(self, quiet_period: float = 0.05) -> None:
        if self._stdout_buffer:
            raise AssertionError(f"worker wrote extra stdout after its response: {bytes(self._stdout_buffer)!r}")
        assert self.process.stdout is not None
        ready, _, _ = select.select([self.process.stdout], [], [], quiet_period)
        if ready:
            extra = os.read(self.process.stdout.fileno(), 65536)
            if extra:
                raise AssertionError(f"worker wrote extra stdout after its response: {extra!r}")

    def stderr_bytes(self) -> bytes:
        self._stderr_reader.seek(0)
        return self._stderr_reader.read()

    def assert_stderr_empty(self) -> None:
        stderr = self.stderr_bytes()
        if stderr:
            raise AssertionError(f"ordinary worker request wrote to stderr: {stderr!r}")

    @staticmethod
    def _request_bytes(payload: dict[str, object]) -> bytes:
        return json.dumps(payload, ensure_ascii=False, separators=(",", ":")).encode("utf-8") + b"\n"

    def request(self, payload: dict[str, object]) -> dict[str, object]:
        expected_id = payload.get("requestId", payload.get("request_id", 0))
        if type(expected_id) is not int:
            raise AssertionError(f"test request ID must be an integer: {expected_id!r}")
        self._send(self._request_bytes(payload))
        return self._read_response(expected_id)

    def request_raw(self, payload: bytes, expected_id: int) -> dict[str, object]:
        self._send(payload)
        return self._read_response(expected_id)

    def control_then_request(
        self, control: dict[str, object], payload: dict[str, object]
    ) -> dict[str, object]:
        expected_id = payload.get("requestId", payload.get("request_id", 0))
        if type(expected_id) is not int:
            raise AssertionError(f"test request ID must be an integer: {expected_id!r}")
        self._send(self._request_bytes(control) + self._request_bytes(payload))
        return self._read_response(expected_id)

    def raw(self, payload: bytes) -> None:
        self._send(payload)

    def finish(self) -> tuple[int, bytes, bytes]:
        if self.process.stdin is not None:
            try:
                self.process.stdin.close()
            except (BrokenPipeError, OSError):
                pass
            self.process.stdin = None
        deadline = time.monotonic() + self.timeout
        extra = bytearray(self._stdout_buffer)
        self._stdout_buffer.clear()
        eof = False
        assert self.process.stdout is not None
        while not (eof and self.process.poll() is not None):
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                self._stop()
                raise AssertionError("persistent worker did not exit after stdin EOF")
            ready, _, _ = select.select(
                [self.process.stdout], [], [], min(remaining, 0.05)
            )
            if ready:
                chunk = os.read(self.process.stdout.fileno(), 65536)
                if chunk:
                    extra.extend(chunk)
                else:
                    eof = True
                    if self.process.poll() is None:
                        time.sleep(0.01)
        status = self.process.wait(timeout=max(0.1, deadline - time.monotonic()))
        return status, bytes(extra), self.stderr_bytes()


def check_startup_failures(java: str, jar: Path, cwd: Path) -> None:
    params_dir = Path("parameter files 雪")
    params_root = cwd / params_dir
    params_root.mkdir(parents=True, exist_ok=True)
    (params_root / "empty.params").write_bytes(b"")
    (params_root / "empty-operation.params").write_bytes(b"\nheaders")
    (params_root / "invalid-utf8.params").write_bytes(b"headers\n\xc3(")

    cases = (
        ("no parameter argument", (), "requires exactly one @parameter-file argument"),
        (
            "bare filename",
            (str(params_dir / "empty.params"),),
            "requires exactly one @parameter-file argument",
        ),
        ("bare @", ("@",), "requires exactly one @parameter-file argument"),
        (
            "missing file",
            ("@" + (params_dir / "missing.params").as_posix(),),
            "cannot read parameter file",
        ),
        (
            "multiple parameter arguments",
            (
                "@" + (params_dir / "empty.params").as_posix(),
                "@" + (params_dir / "empty-operation.params").as_posix(),
            ),
            "requires exactly one @parameter-file argument",
        ),
        (
            "mixed persistent and parameter-file startup",
            ("--persistent_worker", "@" + (params_dir / "empty.params").as_posix()),
            "requires exactly one @parameter-file argument",
        ),
        (
            "extra persistent startup argument",
            ("--persistent_worker", "extra"),
            "requires exactly one @parameter-file argument",
        ),
        (
            "empty file",
            ("@" + (params_dir / "empty.params").as_posix(),),
            "is empty",
        ),
        (
            "empty operation line",
            ("@" + (params_dir / "empty-operation.params").as_posix(),),
            "empty worker operation",
        ),
        (
            "invalid UTF-8",
            ("@" + (params_dir / "invalid-utf8.params").as_posix(),),
            "not valid UTF-8",
        ),
    )
    before = workspace_snapshot(cwd)
    for label, args, expected in cases:
        result = invoke(java, jar, cwd, "tool", "bazel-worker", *args)
        stderr = result.stderr.decode("utf-8", errors="replace")
        if result.returncode == 0 or expected not in stderr:
            raise AssertionError(
                f"worker did not reject {label} with a useful diagnostic:\n{stderr}"
            )
        if result.stdout:
            raise AssertionError(f"worker wrote stdout while rejecting {label}: {result.stdout!r}")
        after = workspace_snapshot(cwd)
        if after != before:
            raise AssertionError(f"worker changed or published workspace files while rejecting {label}")


def compare_command(
    java: str,
    jar: Path,
    cwd: Path,
    persistent: PersistentWorker,
    name: str,
    command: list[str],
    outputs: list[str],
    *,
    line_ending: str = "\n",
    final_newline: bool = True,
    expect_success: bool = True,
    compare_diagnostics: bool = True,
    request_fields: dict[str, object] | None = None,
    extra_paths: list[str] | None = None,
    control_request: dict[str, object] | None = None,
) -> dict[str, object]:
    parameter_path = Path("parameter files 雪") / f"{name}.params"
    parameter_file = cwd / parameter_path
    parameter_file.parent.mkdir(parents=True, exist_ok=True)
    content = line_ending.join(command)
    if final_newline:
        content += line_ending
    parameter_file.write_bytes(content.encode("utf-8"))

    state_paths = list(dict.fromkeys(outputs + (extra_paths or [])))
    initial_states = path_states(cwd, state_paths)
    direct: subprocess.CompletedProcess[bytes] | None = None
    expected_outputs: dict[str, bytes] = {}
    persistent_response: dict[str, object] | None = None

    routes = ("direct", "params", "persistent")
    for route in routes:
        restore_path_states(cwd, initial_states)
        before = workspace_snapshot(cwd)
        if route == "direct":
            # Worker requests use a single operation name. The public CLI
            # groups emission with the other bundle commands.
            cli = ["bundle", "emit", *command[1:]] if command[:1] == ["emit-bundle"] else command
            result = invoke(java, jar, cwd, "tool", *cli)
            direct = result
            if expect_success and result.returncode != 0:
                raise AssertionError(
                    f"direct {name} command failed ({result.returncode}):\n"
                    f"{result.stderr.decode('utf-8', errors='replace')}"
                )
            if not expect_success and result.returncode == 0:
                raise AssertionError(f"direct {name} command unexpectedly succeeded")
        elif route == "params":
            if direct is None:
                raise AssertionError("direct route did not run before @params")
            result = invoke(java, jar, cwd, "tool", "bazel-worker", "@" + parameter_path.as_posix())
            if compare_diagnostics:
                check_result(name, direct, result)
            else:
                if (direct.returncode, direct.stdout) != (result.returncode, result.stdout):
                    raise AssertionError(f"{name} status or stdout differs between direct and @params")
                direct_error = without_jvm_trace_frames(direct.stderr.decode("utf-8", errors="replace"))
                params_error = without_jvm_trace_frames(result.stderr.decode("utf-8", errors="replace"))
                if direct_error != params_error:
                    raise AssertionError(f"{name} diagnostics differ between direct and @params")
        else:
            if direct is None:
                raise AssertionError("direct route did not run before persistent worker")
            payload: dict[str, object] = {"arguments": command}
            payload.update(request_fields or {})
            if payload.get("arguments") != command:
                raise AssertionError("request_fields cannot replace the persistent command arguments")
            if control_request is None:
                persistent_response = persistent.request(payload)
            else:
                persistent_response = persistent.control_then_request(control_request, payload)
            if persistent_response["exitCode"] != direct.returncode:
                raise AssertionError(
                    f"{name} status differs through persistent worker: "
                    f"direct={direct.returncode}, persistent={persistent_response!r}"
                )
            direct_output = (direct.stdout + direct.stderr).decode("utf-8", errors="strict")
            actual_output = persistent_response["output"]
            assert isinstance(actual_output, str)
            if compare_diagnostics:
                if actual_output != direct_output:
                    raise AssertionError(
                        f"{name} diagnostics differ through persistent worker\n"
                        f"direct stdout+stderr:\n{direct_output}\n"
                        f"persistent output:\n{actual_output}"
                    )
            elif without_jvm_trace_frames(actual_output) != without_jvm_trace_frames(direct_output):
                raise AssertionError(f"{name} diagnostics differ through persistent worker")

        after = workspace_snapshot(cwd)
        unexpected = changed_paths(before, after) - set(outputs)
        if unexpected:
            raise AssertionError(f"{name} {route} route changed undeclared workspace files: {sorted(unexpected)}")
        assert_no_scratch(cwd, f"{name} {route} route")
        if route == "direct" and direct is not None and direct.returncode == 0:
            expected_outputs = output_bytes(cwd, outputs)
        if expect_success:
            actual_outputs = output_bytes(cwd, outputs)
            if route == "direct":
                expected_outputs = actual_outputs
            elif actual_outputs != expected_outputs:
                raise AssertionError(f"{name} output bytes differ through {route}")
        elif path_states(cwd, state_paths) != initial_states:
            raise AssertionError(f"{name} {route} failure changed prior outputs or obstructions")

    assert persistent_response is not None
    return persistent_response


def strict_signature(name: str) -> str:
    return f"{STRICT_OUTPUTS}/{name}.sig"


def strict_compile_command(
    output: str,
    sources: list[str],
    interfaces: list[str],
    *,
    labels: str | None = None,
) -> list[str]:
    command = [
        "compile-packages",
        "--packages-out",
        f"{output}.pkg",
        "--sig-out",
        f"{output}.sig",
    ]
    for source in sources:
        command.extend(("--src", source))
    for interface in interfaces:
        command.extend(("--direct-interface", interface))
    command.append("--error-unused-interfaces")
    if labels is not None:
        command.extend(("--interface-labels", labels))
    return command


def strict_compare(
    java: str,
    jar: Path,
    cwd: Path,
    persistent: PersistentWorker,
    name: str,
    output: str,
    sources: list[str],
    interfaces: list[str],
    *,
    labels: str | None = None,
    expect_success: bool = True,
    request_id: int = 0,
) -> dict[str, object]:
    return compare_command(
        java,
        jar,
        cwd,
        persistent,
        name,
        strict_compile_command(output, sources, interfaces, labels=labels),
        [f"{output}.pkg", f"{output}.sig"],
        expect_success=expect_success,
        request_fields={"requestId": request_id},
    )


def strict_prepare(
    java: str,
    jar: Path,
    cwd: Path,
    name: str,
    output: str,
    sources: list[str],
    interfaces: list[str],
) -> None:
    command = strict_compile_command(output, sources, interfaces)
    result = invoke(java, jar, cwd, "tool", *command)
    if result.returncode != 0:
        raise AssertionError(
            f"candidate jar could not prepare {name}:\n"
            f"{result.stderr.decode('utf-8', errors='replace')}"
        )
    output_bytes(cwd, [f"{output}.pkg", f"{output}.sig"])
    assert_no_scratch(cwd, name)


def write_strict_labels(cwd: Path, entries: list[tuple[str, str]]) -> None:
    manifest = {
        "schema_version": 1,
        "interfaces": [{"path": path, "label": label} for path, label in entries],
    }
    (cwd / STRICT_LABELS).write_text(
        json.dumps(manifest, ensure_ascii=False), encoding="utf-8"
    )


def library_identity(entry: dict[str, object]) -> tuple[str, str]:
    return str(entry["name"]), str(entry["version"])


def library_scope(identity: tuple[str, str]) -> dict[str, object]:
    return {
        "kind": "library",
        "identity": {"name": identity[0], "version": identity[1]},
    }


def member_scope(member: str) -> dict[str, str]:
    return {"kind": "member", "package": member}


def local_signature_scope(package: str) -> dict[str, str]:
    return {"kind": "local-signature", "package": package}


@dataclass(frozen=True)
class MemberProvider:
    """A current-batch source member providing its own package."""

    member: str


@dataclass(frozen=True)
class LocalSignatureProvider:
    """A separately compiled local package in one declared interface file."""

    package: str
    interface_path: str


@dataclass(frozen=True)
class PredefProvider:
    """The compiler-provided Predef package."""


ScopedProvider = tuple[str, str] | MemberProvider | LocalSignatureProvider | PredefProvider


def inspect_fixture_roots(
    java: str,
    jar: Path,
    cwd: Path,
    context_path: str,
    output_dir: str,
    *,
    selected: set[tuple[str, str]] | None = None,
    context_libraries_by_root: dict[
        tuple[str, str], list[dict[str, object]]
    ] | None = None,
) -> dict[tuple[str, str], dict[str, object]]:
    context = json.loads((cwd / context_path).read_text(encoding="utf-8"))
    entries = context["libraries"]
    inspected: dict[tuple[str, str], dict[str, object]] = {}
    for entry in entries:
        identity = library_identity(entry)
        if selected is not None and identity not in selected:
            continue
        name, version = identity
        context_file = f"{output_dir}/{name}-{version}-context.json"
        root_context = dict(context)
        root_context["libraries"] = (
            context_libraries_by_root[identity]
            if context_libraries_by_root is not None and identity in context_libraries_by_root
            else [candidate for candidate in entries if library_identity(candidate) != identity]
        )
        context_target = cwd / context_file
        context_target.parent.mkdir(parents=True, exist_ok=True)
        context_target.write_text(json.dumps(root_context, sort_keys=True), encoding="utf-8")

        signature_path = f"{output_dir}/{name}-{version}.sig"
        exposures_path = f"{output_dir}/{name}-{version}-exposures.json"
        command = inspection_command(
            str(entry["path"]),
            name,
            version,
            list(entry["hashes"]),
            dependency_context=context_file,
            outputs={"--sig-out": signature_path, "--exposures-out": exposures_path},
        )
        result = invoke(java, jar, cwd, "tool", *command)
        if result.returncode != 0:
            raise AssertionError(
                f"candidate jar could not inspect scoped fixture {name} {version}:\n"
                f"{result.stderr.decode('utf-8', errors='replace')}"
            )
        index = json.loads((cwd / exposures_path).read_text(encoding="utf-8"))
        inspected[identity] = {
            "identity": {"name": name, "version": version},
            "signature_path": signature_path,
            "exposures_path": exposures_path,
            "public_index": index,
            "label": f"//inspection:{name}-{version}",
        }
    return inspected


def write_scoped_inputs(
    cwd: Path,
    scope_map_path: str,
    label_path: str,
    imported: dict[tuple[str, str], dict[str, object]],
    member_edges: list[tuple[str, str, ScopedProvider]],
    *,
    reverse: bool = False,
    omit_bindings: frozenset[tuple[str, str]] = frozenset(),
    extra_labels: list[tuple[str, str]] | None = None,
) -> list[str]:
    """Write a scope map and label manifest for the given member edges.

    Library targets also receive the exposure bindings their public index
    requires. `omit_bindings` drops the named (member, package) bindings
    while keeping their dependency edges, so structural checks can be
    exercised on incomplete maps.
    """
    identities = list(imported)
    if reverse:
        identities.reverse()
    imports = [
        {
            "identity": imported[identity]["identity"],
            "signature_path": imported[identity]["signature_path"],
            "exposures_path": imported[identity]["exposures_path"],
        }
        for identity in identities
    ]

    binding_by_key: dict[tuple[tuple[str, str] | str, str], dict[str, object]] = {}
    for identity in identities:
        info = imported[identity]
        packages = info["public_index"]["packages"]
        for package in packages:
            if library_identity(package["library"]) != identity:
                continue
            for exposure in package["exposes"]:
                provider = exposure["provider"]
                if provider.get("kind") == "compiler":
                    continue
                provider_identity = library_identity(provider)
                if provider_identity not in imported:
                    raise AssertionError(
                        f"scope fixture omits exposed provider {provider_identity!r}"
                    )
                key = (identity, str(exposure["package"]))
                binding = {
                    "referrer": library_scope(identity),
                    "package": exposure["package"],
                    "provider": library_scope(provider_identity),
                    "interface_path": imported[provider_identity]["signature_path"],
                }
                previous = binding_by_key.get(key)
                if previous is not None and previous != binding:
                    raise AssertionError(f"scope fixture has inconsistent exposure binding {key!r}")
                binding_by_key[key] = binding

    dependencies: list[dict[str, object]] = []
    for member, package, target in member_edges:
        provider: dict[str, object]
        interface_path: object
        if isinstance(target, MemberProvider):
            provider = member_scope(target.member)
            interface_path = None
        elif isinstance(target, PredefProvider):
            provider = {"kind": "predef"}
            interface_path = None
        elif isinstance(target, LocalSignatureProvider):
            provider = local_signature_scope(target.package)
            interface_path = target.interface_path
        else:
            if target not in imported:
                raise AssertionError(f"scope fixture omits member provider {target!r}")
            provider = library_scope(target)
            interface_path = imported[target]["signature_path"]
        dependencies.append(
            {
                "from": member_scope(member),
                "package": package,
                "to": provider,
            }
        )
        if (member, package) in omit_bindings:
            continue
        binding_by_key[(member, package)] = {
            "referrer": member_scope(member),
            "package": package,
            "provider": provider,
            "interface_path": interface_path,
        }

    members = list(dict.fromkeys(
        [member for member, _, _ in member_edges]
        + [target.member for _, _, target in member_edges if isinstance(target, MemberProvider)]
    ))
    bindings = list(binding_by_key.values())
    if reverse:
        dependencies.reverse()
        bindings.reverse()
        members.reverse()
    scope_map = {
        "schema_version": 1,
        "members": members,
        "dependencies": dependencies,
        "imports": imports,
        "bindings": bindings,
    }
    scope_target = cwd / scope_map_path
    scope_target.parent.mkdir(parents=True, exist_ok=True)
    scope_target.write_text(
        json.dumps(scope_map, ensure_ascii=False, sort_keys=True), encoding="utf-8"
    )

    labels = [
        (str(imported[identity]["signature_path"]), str(imported[identity]["label"]))
        for identity in identities
    ] + (extra_labels or [])
    if reverse:
        labels.reverse()
    write_strict_labels(cwd, list(dict.fromkeys(labels)))
    return list(dict.fromkeys(str(imported[identity]["signature_path"]) for identity in identities))


def scoped_compile_command(
    output: str,
    sources: list[str],
    interfaces: list[str],
    scope_map_path: str,
    dependency_context: str,
    toolchain_manifest: str,
    label_path: str,
) -> list[str]:
    command = [
        "compile-packages",
        "--packages-out",
        f"{output}.pkg",
        "--sig-out",
        f"{output}.sig",
    ]
    for source in sources:
        command.extend(("--src", source))
    for interface in interfaces:
        command.extend(("--direct-interface", interface))
    command.extend(
        (
            "--scope-map",
            scope_map_path,
            "--dependency-context",
            dependency_context,
            "--toolchain-manifest",
            toolchain_manifest,
            "--interface-labels",
            label_path,
        )
    )
    return command


def write_empty_toolchain_manifest(cwd: Path, path: str) -> None:
    empty_sha256 = hashlib.sha256(b"").hexdigest()
    manifest = {
        "schema_version": 1,
        "compiler": {"uri": "unused", "sha256": empty_sha256},
        "core": {
            "library_name": "bosatsu",
            "version": "1.2.3",
            "uri": "unused",
            "sha256": empty_sha256,
        },
        "c_runtime": {"uri": "unused", "sha256": empty_sha256},
    }
    target = cwd / path
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(json.dumps(manifest, sort_keys=True), encoding="utf-8")


def check_scoped_signature_providers(
    java: str, jar: Path, cwd: Path,
    imported: dict[tuple[str, str], dict[str, object]], persistent: PersistentWorker,
) -> None:
    first = ("equal_api", "1.0.0")
    second = ("equal_api", "2.0.0")
    api_imports = {identity: imported[identity] for identity in (first, second)}
    first_signature = str(api_imports[first]["signature_path"])
    scope = "scoped inputs/signature-providers.json"
    toolchain = "scoped inputs/toolchain.json"
    output = "scoped outputs/signature-providers"
    outputs = [f"{output}.pkg", f"{output}.sig"]
    client, other, facade = "Signature/Client", "Signature/Other", "Local/Facade"
    client_source, other_source, facade_source = "Client.bosatsu", "Other.bosatsu", "Facade.bosatsu"
    direct_import = "from Equal/Api import Token\nexport main\nmain = match Token(2):\n  case Token(value): value\n"
    (cwd / client_source).write_text(f"package {client}\n{direct_import}", encoding="utf-8")
    (cwd / other_source).write_text(f"package {other}\n{direct_import}", encoding="utf-8")
    edges = [(client, "Equal/Api", first), (other, "Equal/Api", second)]

    def compile_with(interfaces: list[str]) -> list[str]:
        return scoped_compile_command(
            output, [client_source, other_source], interfaces, scope,
            SCOPED_INSPECTION_CONTEXT, toolchain, STRICT_LABELS,
        ) + ["--error-unused-interfaces"]

    # Both identities own separate member closures, even when they use the
    # same verified signature file.
    shared_imports = {
        first: api_imports[first],
        second: {**api_imports[second], "signature_path": first_signature, "label": api_imports[first]["label"]},
    }
    shared = write_scoped_inputs(cwd, scope, STRICT_LABELS, shared_imports, edges)
    compare_command(
        java, jar, cwd, persistent, "compile-disjoint-scopes-with-shared-signature",
        compile_with(shared), outputs, request_fields={"requestId": 630},
    )
    node, stamp = "scoped inputs/shared-signature.node.json", f"{output}.stamp"
    write_group_node(cwd, node, "//signature:shared", [(client, client_source, []), (other, other_source, [])])
    compare_command(
        java, jar, cwd, persistent, "validate-disjoint-scopes-with-shared-signature",
        scoped_validate_command(node, scope, SCOPED_INSPECTION_CONTEXT, toolchain, shared, stamp),
        [stamp], request_fields={"requestId": 631},
    )

    # The facade exposes Equal/Api through its binding to the first release.
    # The other member's second release must not make that route ambiguous.
    (cwd / facade_source).write_text(
        f"package {facade}\nfrom Equal/Api import Token\nexport token\n"
        "exposes Equal/Api\ntoken = Token(7)\n",
        encoding="utf-8",
    )
    facade_output = "scoped outputs/local-facade"
    strict_prepare(java, jar, cwd, "local facade signature", facade_output, [facade_source], [first_signature])
    facade_signature = f"{facade_output}.sig"
    (cwd / client_source).write_text(
        f"package {client}\nfrom Equal/Api import Token\nfrom {facade} import token\n"
        "export main\nmain = match token:\n  case Token(value): value\n",
        encoding="utf-8",
    )
    interfaces = write_scoped_inputs(
        cwd, scope, STRICT_LABELS, api_imports,
        [*edges, (client, facade, LocalSignatureProvider(facade, facade_signature))],
        extra_labels=[(facade_signature, "//local:facade")],
    )
    scope_file = cwd / scope
    scope_map = json.loads(scope_file.read_text(encoding="utf-8"))
    binding = {
        "referrer": local_signature_scope(facade),
        "package": "Equal/Api",
        "provider": library_scope(first),
        "interface_path": first_signature,
    }
    scope_map["bindings"].append(binding)
    scope_file.write_text(json.dumps(scope_map), encoding="utf-8")
    command = compile_with([facade_signature, *interfaces])
    compare_command(
        java, jar, cwd, persistent, "compile-local-exposure-with-unrelated-release",
        command, outputs, request_fields={"requestId": 632},
    )

    binding.update(provider=library_scope(second), interface_path=api_imports[second]["signature_path"])
    scope_file.write_text(json.dumps(scope_map), encoding="utf-8")
    conflict = compare_command(
        java, jar, cwd, persistent, "reject-local-exposure-with-conflicting-release",
        command, outputs, expect_success=False, request_fields={"requestId": 633},
    )
    assert_diagnostic(
        conflict, "conflicting local exposure", "ambiguous providers for Equal/Api",
        "library equal_api@1.0.0:Equal/Api", "library equal_api@2.0.0:Equal/Api",
    )

def test_scoped_worker(
    java: str, candidate_jar: Path, work: Path, prepared: Path
) -> None:
    cwd = work / "scoped candidate workspace"
    cwd.mkdir()
    copy_inspection_fixtures(prepared, cwd)
    write_empty_toolchain_manifest(cwd, "scoped inputs/toolchain.json")

    parser_context = json.loads(
        (cwd / INSPECTION_CONTEXT).read_text(encoding="utf-8")
    )
    private_imports = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        INSPECTION_CONTEXT,
        "private scope inspection outputs 雪",
        selected={("left", "1.0.0"), ("right", "1.0.0")},
    )
    if set(private_imports) != {("left", "1.0.0"), ("right", "1.0.0")}:
        raise AssertionError(f"private wrapper fixture roots are incomplete: {private_imports!r}")
    parser_dependencies = {
        "schema_version": 1,
        "libraries": [
            json.loads((cwd / "test_workspace/inspect_library/parser-root.json").read_text(
                encoding="utf-8"
            ))["libraries"][0],
            *parser_context["libraries"],
        ],
    }
    parser_dependencies_path = "scoped inputs/parser-dependencies.json"
    parser_dependencies_target = cwd / parser_dependencies_path
    parser_dependencies_target.parent.mkdir(parents=True, exist_ok=True)
    parser_dependencies_target.write_text(
        json.dumps(parser_dependencies, sort_keys=True), encoding="utf-8"
    )

    parser_root = json.loads(
        (cwd / "test_workspace/inspect_library/parser-root.json").read_text(encoding="utf-8")
    )["libraries"][0]
    parser_info = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        parser_dependencies_path,
        "parser scope inspection outputs 雪",
        selected={library_identity(parser_root)},
    )
    parser_identity = library_identity(parser_root)
    parser_import = parser_info[parser_identity]
    parser_member = "Candidate/App"
    parser_source = "scoped sources 雪/ParserApp.bosatsu"
    parser_source_target = cwd / parser_source
    parser_source_target.parent.mkdir(parents=True, exist_ok=True)
    parser_source_target.write_text(
        "package Candidate/App\nfrom Parser import parse_score\n"
        "export main\nmain = parse_score\n",
        encoding="utf-8",
    )
    parser_interfaces = write_scoped_inputs(
        cwd,
        "scoped inputs/parser-scope-map.json",
        STRICT_LABELS,
        parser_info,
        [(parser_member, "Parser", parser_identity)],
    )
    parser_graph = {
        "schema_version": 1,
        "kind": "group",
        "label": "//candidate:app",
        "members": [{"package": parser_member, "source": parser_source}],
        "deps": [],
    }
    parser_graph_path = "scoped inputs/parser.node.json"
    (cwd / parser_graph_path).write_text(json.dumps(parser_graph), encoding="utf-8")
    (cwd / "scoped outputs").mkdir(parents=True, exist_ok=True)
    with PersistentWorker(java, candidate_jar, cwd) as persistent:
        compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "validate-parser-private-releases-and-diamond",
            [
                "validate-graph",
                "--root",
                parser_graph_path,
                "--scope-map",
                "scoped inputs/parser-scope-map.json",
                "--dependency-context",
                parser_dependencies_path,
                "--toolchain-manifest",
                "scoped inputs/toolchain.json",
                "--direct-interface",
                str(parser_import["signature_path"]),
                "--out",
                "scoped outputs/parser-validated.stamp",
            ],
            ["scoped outputs/parser-validated.stamp"],
            request_fields={"requestId": 601},
        )

        client_one = "scoped sources 雪/One.bosatsu"
        client_two = "scoped sources 雪/Two.bosatsu"
        (cwd / client_one).write_text(
            "package Candidate/One\nfrom Left import answer\n"
            "export main\nmain = answer\n",
            encoding="utf-8",
        )
        (cwd / client_two).write_text(
            "package Candidate/Two\nfrom Right import answer\n"
            "export main\nmain = answer\n",
            encoding="utf-8",
        )
        disjoint_scope = "scoped inputs/disjoint-scope-map.json"
        private_interfaces = write_scoped_inputs(
            cwd,
            disjoint_scope,
            STRICT_LABELS,
            private_imports,
            [
                ("Candidate/One", "Left", ("left", "1.0.0")),
                ("Candidate/Two", "Right", ("right", "1.0.0")),
            ],
        )
        disjoint_args = scoped_compile_command(
            "scoped outputs/disjoint",
            [client_one, client_two],
            private_interfaces,
            disjoint_scope,
            INSPECTION_CONTEXT,
            "scoped inputs/toolchain.json",
            STRICT_LABELS,
        )
        private_signature = (
            "scoped outputs/disjoint.pkg",
            "scoped outputs/disjoint.sig",
        )
        compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "compile-disjoint-private-releases",
            disjoint_args,
            list(private_signature),
            request_fields={"requestId": 602},
        )
        disjoint_bytes = output_bytes(cwd, list(private_signature))

        reversed_interfaces = write_scoped_inputs(
            cwd,
            disjoint_scope,
            STRICT_LABELS,
            private_imports,
            [
                ("Candidate/One", "Left", ("left", "1.0.0")),
                ("Candidate/Two", "Right", ("right", "1.0.0")),
            ],
            reverse=True,
        )
        reverse_output = "scoped outputs/disjoint-reversed"
        reverse_args = scoped_compile_command(
            reverse_output,
            [client_two, client_one],
            reversed_interfaces,
            disjoint_scope,
            INSPECTION_CONTEXT,
            "scoped inputs/toolchain.json",
            STRICT_LABELS,
        )
        compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "compile-disjoint-private-releases-reordered",
            reverse_args,
            [f"{reverse_output}.pkg", f"{reverse_output}.sig"],
            request_fields={"requestId": 603},
        )
        reverse_bytes = output_bytes(
            cwd, [f"{reverse_output}.pkg", f"{reverse_output}.sig"]
        )
        if [reverse_bytes[path] for path in (f"{reverse_output}.pkg", f"{reverse_output}.sig")] != [
            disjoint_bytes[path] for path in private_signature
        ]:
            raise AssertionError("reordered scoped source, interface, or label inputs changed output bytes")

        scoped_context = json.loads(
            (cwd / SCOPED_INSPECTION_CONTEXT).read_text(encoding="utf-8")
        )
        scoped_imported = inspect_fixture_roots(
            java,
            candidate_jar,
            cwd,
            SCOPED_INSPECTION_CONTEXT,
            "scoped library inspection outputs 雪",
            context_libraries_by_root={
                **{identity: [] for identity in {
                    library_identity(entry) for entry in scoped_context["libraries"]
                }},
                ("equal_left", "1.0.0"): [
                    entry for entry in scoped_context["libraries"]
                    if library_identity(entry) == ("equal_api", "1.0.0")
                ],
                ("equal_right", "1.0.0"): [
                    entry for entry in scoped_context["libraries"]
                    if library_identity(entry) == ("equal_api", "1.0.0")
                ],
                ("equal_right", "2.0.0"): [
                    entry for entry in scoped_context["libraries"]
                    if library_identity(entry) == ("equal_api", "2.0.0")
                ],
                ("named_left", "1.0.0"): [
                    entry for entry in scoped_context["libraries"]
                    if library_identity(entry) == ("named_api", "1.0.0")
                ],
                ("named_right", "1.0.0"): [
                    entry for entry in scoped_context["libraries"]
                    if library_identity(entry) == ("named_api", "2.0.0")
                ],
            },
        )
        scoped_identities = set(scoped_imported)
        if scoped_identities != {
            library_identity(entry) for entry in scoped_context["libraries"]
        }:
            raise AssertionError("scoped fixture inspection omitted a declared library identity")
        for name in ("equal_api", "equal_right"):
            first = (cwd / scoped_imported[(name, "1.0.0")]["signature_path"]).read_bytes()
            second = (cwd / scoped_imported[(name, "2.0.0")]["signature_path"]).read_bytes()
            if first != second:
                raise AssertionError(f"{name} releases do not have byte-identical interface bundles")

        check_scoped_signature_providers(java, candidate_jar, cwd, scoped_imported, persistent)

        equal_identities = {
            identity: scoped_imported[identity]
            for identity in (
                ("equal_api", "1.0.0"),
                ("equal_api", "2.0.0"),
                ("equal_left", "1.0.0"),
                ("equal_right", "1.0.0"),
                ("equal_right", "2.0.0"),
            )
        }
        equal_source = "scoped sources 雪/EqualApp.bosatsu"
        (cwd / equal_source).write_text(
            # Equal/Api reaches this member only through the two wrappers'
            # public exposures, so a release conflict has two wrapper routes.
            "package Candidate/Equal\nfrom Equal/Left import token as left\n"
            "from Equal/Right import token as right\nexport main\n"
            "main = match (left, right):\n  case (_, _): 0\n",
            encoding="utf-8",
        )
        equal_scope = "scoped inputs/equal-scope-map.json"
        equal_interfaces = write_scoped_inputs(
            cwd,
            equal_scope,
            STRICT_LABELS,
            equal_identities,
            [
                ("Candidate/Equal", "Equal/Left", ("equal_left", "1.0.0")),
                ("Candidate/Equal", "Equal/Right", ("equal_right", "1.0.0")),
            ],
        )
        equal_args = scoped_compile_command(
            "scoped outputs/equal-conflict",
            [equal_source],
            equal_interfaces,
            equal_scope,
            SCOPED_INSPECTION_CONTEXT,
            "scoped inputs/toolchain.json",
            STRICT_LABELS,
        )
        equal_outputs = [
            "scoped outputs/equal-conflict.pkg",
            "scoped outputs/equal-conflict.sig",
        ]
        with PersistentWorker(java, candidate_jar, cwd) as warm_worker:
            compare_command(
                java,
                candidate_jar,
                cwd,
                warm_worker,
                "compile-equal-signature-private-releases",
                equal_args,
                equal_outputs,
                request_fields={"requestId": 604},
            )
            successful_equal_bytes = output_bytes(cwd, equal_outputs)

            equal_conflict_args = write_scoped_inputs(
                cwd,
                equal_scope,
                STRICT_LABELS,
                equal_identities,
                [
                    ("Candidate/Equal", "Equal/Left", ("equal_left", "1.0.0")),
                    ("Candidate/Equal", "Equal/Right", ("equal_right", "2.0.0")),
                ],
            )
            equal_conflict = scoped_compile_command(
                "scoped outputs/equal-conflict",
                [equal_source],
                equal_conflict_args,
                equal_scope,
                SCOPED_INSPECTION_CONTEXT,
                "scoped inputs/toolchain.json",
                STRICT_LABELS,
            )
            warm_failure = compare_command(
                java,
                candidate_jar,
                cwd,
                warm_worker,
                "warm-binding-switch-to-equal-signature-conflict",
                equal_conflict,
                equal_outputs,
                expect_success=False,
                request_fields={"requestId": 605},
            )
            warm_diagnostic = str(warm_failure["output"])
            for expected in (
                "conflicting visible releases for equal_api: member Candidate/Equal",
                "library equal_api@1.0.0:Equal/Api via member Candidate/Equal -> "
                "library equal_left@1.0.0 -> library equal_api@1.0.0",
                "library equal_api@2.0.0:Equal/Api via member Candidate/Equal -> "
                "library equal_right@2.0.0 -> library equal_api@2.0.0",
            ):
                if expected not in warm_diagnostic:
                    raise AssertionError(
                        f"equal-signature conflict omitted {expected!r}: {warm_failure!r}"
                    )
            if output_bytes(cwd, equal_outputs) != successful_equal_bytes:
                raise AssertionError("failed warm scope switch changed previously published outputs")

            reverse_equal_interfaces = write_scoped_inputs(
                cwd,
                equal_scope,
                STRICT_LABELS,
                equal_identities,
                [
                    ("Candidate/Equal", "Equal/Left", ("equal_left", "1.0.0")),
                    ("Candidate/Equal", "Equal/Right", ("equal_right", "2.0.0")),
                ],
                reverse=True,
            )
            reverse_equal = scoped_compile_command(
                "scoped outputs/equal-conflict",
                [equal_source],
                reverse_equal_interfaces,
                equal_scope,
                SCOPED_INSPECTION_CONTEXT,
                "scoped inputs/toolchain.json",
                STRICT_LABELS,
            )
            reverse_failure = compare_command(
                java,
                candidate_jar,
                cwd,
                warm_worker,
                "equal-signature-conflict-reordered-inputs",
                reverse_equal,
                equal_outputs,
                expect_success=False,
                request_fields={"requestId": 606},
            )
            if reverse_failure["output"] != warm_diagnostic:
                raise AssertionError("reordering conflict sources, interfaces, and labels changed diagnostics")
            if output_bytes(cwd, equal_outputs) != successful_equal_bytes:
                raise AssertionError("reordered scope conflict changed previously published outputs")

            with PersistentWorker(java, candidate_jar, cwd) as restarted_worker:
                restarted_failure = compare_command(
                    java,
                    candidate_jar,
                    cwd,
                    restarted_worker,
                    "restarted-binding-switch-to-equal-signature-conflict",
                    equal_conflict,
                    equal_outputs,
                    expect_success=False,
                    request_fields={"requestId": 607},
                )
            if restarted_failure["output"] != warm_diagnostic:
                raise AssertionError("warm, cold, and restarted scoped diagnostics differ")
            if output_bytes(cwd, equal_outputs) != successful_equal_bytes:
                raise AssertionError("restarted scope conflict changed previously published outputs")

            recovered = write_scoped_inputs(
                cwd,
                equal_scope,
                STRICT_LABELS,
                equal_identities,
                [
                    ("Candidate/Equal", "Equal/Left", ("equal_left", "1.0.0")),
                    ("Candidate/Equal", "Equal/Right", ("equal_right", "1.0.0")),
                ],
            )
            recovered_args = scoped_compile_command(
                "scoped outputs/equal-recovered",
                [equal_source],
                recovered,
                equal_scope,
                SCOPED_INSPECTION_CONTEXT,
                "scoped inputs/toolchain.json",
                STRICT_LABELS,
            )
            compare_command(
                java,
                candidate_jar,
                cwd,
                warm_worker,
                "scope-binding-recovery-after-conflict",
                recovered_args,
                ["scoped outputs/equal-recovered.pkg", "scoped outputs/equal-recovered.sig"],
                request_fields={"requestId": 608},
            )
            recovered_outputs = [
                "scoped outputs/equal-recovered.pkg",
                "scoped outputs/equal-recovered.sig",
            ]
            recovered_bytes = output_bytes(cwd, recovered_outputs)
            if [recovered_bytes[path] for path in recovered_outputs] != [
                successful_equal_bytes[path] for path in equal_outputs
            ]:
                raise AssertionError("successful scoped recovery differed from the original outputs")

            named_imports = {
                identity: scoped_imported[identity]
                for identity in (
                    ("named_api", "1.0.0"),
                    ("named_api", "2.0.0"),
                    ("named_left", "1.0.0"),
                    ("named_right", "1.0.0"),
                )
            }
            named_source = "scoped sources 雪/NamesApp.bosatsu"
            (cwd / named_source).write_text(
                "package Candidate/Names\nfrom Names/Left import value as left\n"
                "from Names/Right import value as right\nexport main\n"
                "exposes Names/One, Names/Two\nmain = (left, right)\n",
                encoding="utf-8",
            )
            named_scope = "scoped inputs/named-scope-map.json"
            named_interfaces = write_scoped_inputs(
                cwd,
                named_scope,
                STRICT_LABELS,
                named_imports,
                [
                    ("Candidate/Names", "Names/Left", ("named_left", "1.0.0")),
                    ("Candidate/Names", "Names/Right", ("named_right", "1.0.0")),
                    ("Candidate/Names", "Names/One", ("named_api", "1.0.0")),
                    ("Candidate/Names", "Names/Two", ("named_api", "2.0.0")),
                ],
            )
            named_args = scoped_compile_command(
                "scoped outputs/named-conflict",
                [named_source],
                named_interfaces,
                named_scope,
                SCOPED_INSPECTION_CONTEXT,
                "scoped inputs/toolchain.json",
                STRICT_LABELS,
            )
            named_failure = compare_command(
                java,
                candidate_jar,
                cwd,
                warm_worker,
                "compile-conflict-across-different-package-names",
                named_args,
                ["scoped outputs/named-conflict.pkg", "scoped outputs/named-conflict.sig"],
                expect_success=False,
                request_fields={"requestId": 609},
            )
            named_diagnostic = str(named_failure["output"])
            # Exposures are resolved after imports, so each release's first
            # route is through the wrapper that exposes it.
            for expected in (
                "conflicting visible releases for named_api: member Candidate/Names",
                "library named_api@1.0.0:Names/One via member Candidate/Names -> "
                "library named_left@1.0.0 -> library named_api@1.0.0",
                "library named_api@2.0.0:Names/Two via member Candidate/Names -> "
                "library named_right@1.0.0 -> library named_api@2.0.0",
            ):
                if expected not in named_diagnostic:
                    raise AssertionError(
                        f"different-package conflict omitted {expected!r}: {named_failure!r}"
                    )

    core_context = json.loads(
        (cwd / PRIVATE_CORE_CONTEXT).read_text(encoding="utf-8")
    )
    core_root = next(
        entry for entry in core_context["libraries"]
        if library_identity(entry) == ("private_core_conflict", "1.0.0")
    )
    core_imports = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        PRIVATE_CORE_CONTEXT,
        "private core inspection outputs 雪",
        selected={library_identity(core_root)},
    )
    core_identity = library_identity(core_root)
    core_import = core_imports[core_identity]
    core_scope = "scoped inputs/private-core-scope-map.json"
    core_interfaces = write_scoped_inputs(
        cwd,
        core_scope,
        STRICT_LABELS,
        core_imports,
        [("Candidate/Core", "Core/Conflict", core_identity)],
    )
    core_graph_path = "scoped inputs/private-core.node.json"
    core_graph = {
        "schema_version": 1,
        "kind": "group",
        "label": "//candidate:core-conflict",
        "members": [{"package": "Candidate/Core", "source": "Core.bosatsu"}],
        "deps": [],
    }
    (cwd / core_graph_path).write_text(json.dumps(core_graph), encoding="utf-8")
    core_stamp = "scoped outputs/private-core-validated.stamp"
    (cwd / core_stamp).parent.mkdir(parents=True, exist_ok=True)
    (cwd / core_stamp).write_bytes(b"previous validation\n")
    core_command = [
        "validate-graph",
        "--root",
        core_graph_path,
        "--scope-map",
        core_scope,
        "--dependency-context",
        PRIVATE_CORE_CONTEXT,
        "--toolchain-manifest",
        "scoped inputs/toolchain.json",
        "--direct-interface",
        str(core_import["signature_path"]),
        "--out",
        core_stamp,
    ]
    with PersistentWorker(java, candidate_jar, cwd) as persistent:
        core_failure = compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "validate-private-path-selected-core-conflict",
            core_command,
            [core_stamp],
            expect_success=False,
            request_fields={"requestId": 610},
        )
    if "toolchain core identity mismatch" not in str(core_failure["output"]):
        raise AssertionError(f"private-path core mismatch was not rejected: {core_failure!r}")
    if "private_core_conflict 1.0.0 -> bosatsu 2.0.0" not in str(core_failure["output"]):
        raise AssertionError(f"private-path core diagnostic omitted its witness: {core_failure!r}")


def test_mixed_emit_worker(
    java: str, candidate_jar: Path, work: Path, prepared: Path
) -> None:
    """Compare mixed emit-c output and recovery through every worker transport."""
    cwd = work / "mixed emission worker workspace"
    cwd.mkdir()
    copy_inspection_fixtures(prepared, cwd)

    mixed_dir = "mixed inputs 雪"
    output_dir = "mixed outputs 雪"
    (cwd / mixed_dir).mkdir()
    (cwd / output_dir).mkdir()

    context_source = "test_workspace/inspect_library/native-context.json"
    context = json.loads((cwd / context_source).read_text(encoding="utf-8"))
    entries = sorted(
        context["libraries"],
        key=lambda item: (item["name"], item["version"]),
    )
    identities = {library_identity(entry) for entry in entries}
    expected_identities = {("native_api", "1.0.0"), ("native_api", "2.0.0")}
    if identities != expected_identities:
        raise AssertionError(f"unexpected native fixture identities: {identities!r}")

    dependencies = f"{mixed_dir}/dependencies.json"
    (cwd / dependencies).write_text(
        json.dumps({"schema_version": 1, "libraries": entries}, sort_keys=True),
        encoding="utf-8",
    )
    imported = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        dependencies,
        f"{mixed_dir}/inspection outputs",
        selected=expected_identities,
    )
    native_v1 = ("native_api", "1.0.0")
    native_v2 = ("native_api", "2.0.0")
    native_left = "Mixed/NativeLeft"
    native_right = "Mixed/NativeRight"
    native_main = "Mixed/NativeMain"
    native_test = "Mixed/NativeProgTest"
    prog = "Bosatsu/Prog"
    predef = PredefProvider()
    scope_path = f"{mixed_dir}/scope-map.json"
    interfaces = write_scoped_inputs(
        cwd,
        scope_path,
        STRICT_LABELS,
        imported,
        [
            (native_left, "Native/Api", native_v1),
            (native_right, "Native/Api", native_v2),
            (native_main, "Bosatsu/Predef", predef),
            (native_main, prog, MemberProvider(prog)),
            (native_main, native_left, MemberProvider(native_left)),
            (native_main, native_right, MemberProvider(native_right)),
            (native_test, prog, MemberProvider(prog)),
            (native_test, native_left, MemberProvider(native_left)),
            (native_test, native_right, MemberProvider(native_right)),
        ],
    )

    prog_source = "test_workspace/Prog.bosatsu"
    prog_source_path = cwd / prog_source
    prog_source_path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(ROOT / prog_source, prog_source_path)
    toolchain_path = f"{mixed_dir}/toolchain.json"
    toolchain = {
        "schema_version": 1,
        "compiler": {
            "uri": "candidate-assembly",
            "sha256": sha256(candidate_jar.read_bytes()),
        },
        "core": {
            "library_name": "core_alpha",
            "version": "9.0.1",
            "uri": "pinned-source-fixture",
            "sha256": "0" * 64,
        },
        "c_runtime": {
            "uri": "testC-vendored-runtime",
            "sha256": "0" * 64,
        },
        "core_sources": {"Bosatsu/Prog": sha256(prog_source_path.read_bytes())},
    }
    toolchain_file = cwd / toolchain_path
    toolchain_file.write_text(json.dumps(toolchain, sort_keys=True), encoding="utf-8")

    native_directory = cwd / mixed_dir / "native"
    native_directory.mkdir()
    prog_provider_path = f"{mixed_dir}/native/Prog.c"
    shutil.copyfile(
        ROOT / "c_runtime/bosatsu_ext_Bosatsu_l_Prog.c",
        cwd / prog_provider_path,
    )
    prog_provider_sha256 = sha256((cwd / prog_provider_path).read_bytes())
    provider_pins = json.loads(
        (cwd / "test_workspace/inspect_library/native-provider-pins.json")
        .read_text(encoding="utf-8")
    )
    shared_pin = next(
        item for item in provider_pins["providers"]
        if item["path"] == "mixed_native_shared.c"
    )
    shared_provider_source = (
        ROOT / "test_workspace/inspect_library" / str(shared_pin["path"])
    )
    shared_provider_sha256 = sha256(shared_provider_source.read_bytes())
    if shared_provider_sha256 != shared_pin["sha256"]:
        raise AssertionError(
            "native provider pin mismatch for mixed_native_shared.c: "
            f"expected {shared_pin['sha256']}, found {shared_provider_sha256}"
        )
    native_api_provider_path = f"{mixed_dir}/native/mixed_native_shared.c"
    shutil.copyfile(shared_provider_source, cwd / native_api_provider_path)

    sources = [
        prog_source,
        *(
            f"test_workspace/inspect_library/{name}"
            for name in (
                "mixed_native_left.bosatsu.fixture",
                "mixed_native_right.bosatsu.fixture",
                "mixed_native_main.bosatsu.fixture",
                "mixed_native_prog_test.bosatsu.fixture",
            )
        ),
    ]
    bundle = f"{mixed_dir}/mixed-native.pkg"
    compile_command = scoped_compile_command(
        f"{mixed_dir}/mixed-native",
        sources,
        interfaces,
        scope_path,
        dependencies,
        toolchain_path,
        STRICT_LABELS,
    )
    compile_command.append("--error-unused-interfaces")
    compiled = invoke(java, candidate_jar, cwd, "tool", *compile_command)
    if compiled.returncode != 0:
        raise AssertionError(
            "candidate jar could not prepare the mixed native bundle:\n"
            f"{compiled.stderr.decode('utf-8', errors='replace')}"
        )
    output_bytes(cwd, [bundle, f"{mixed_dir}/mixed-native.sig"])

    native_external = [
        {
            "scope": library_scope(identity),
            "package": "Native/Api",
            "symbols": ["native_value"],
        }
        for identity in (native_v1, native_v2)
    ]
    native_providers = [
        {
            "scope": library_scope(identity),
            "package": "Native/Api",
            "implementation": native_api_provider_path,
            "sha256": shared_provider_sha256,
            "header": "native_api.h",
            "symbols": [{
                "name": "native_value",
                "c_symbol": "mixed_native_shared",
            }],
        }
        for identity in (native_v1, native_v2)
    ]
    prog_external = {
        "scope": member_scope(prog),
        "package": prog,
        "symbols": ["pure"],
    }
    prog_provider = {
        "scope": member_scope(prog),
        "package": prog,
        "implementation": prog_provider_path,
        "sha256": prog_provider_sha256,
        "header": "bosatsu_ext_Bosatsu_l_Prog.h",
        "symbols": [{
            "name": "pure",
            "c_symbol": "bsts_glob_Bosatsu_l_Prog_l_pure",
        }],
    }
    runtime_path = f"{mixed_dir}/runtime.json"
    runtime = {
        "schema_version": 2,
        "kind": "mixed",
        "packages": [bundle],
        "scope_maps": [{
            "bundle": bundle,
            "scope_map": scope_path,
            "direct_interfaces": interfaces,
        }],
        "dependency_context": dependencies,
        "toolchain_manifest": toolchain_path,
        "externals": native_external + [prog_external],
        "native_providers": native_providers + [prog_provider],
        "matched_sources": [{
            "bundle": bundle,
            "package": prog,
            "source": prog_source,
        }],
    }
    (cwd / runtime_path).write_text(
        json.dumps(runtime, sort_keys=True), encoding="utf-8"
    )

    program = f"{output_dir}/program.c"
    program_prog_header = (
        f"{output_dir}/program include/bosatsu_ext_Bosatsu_l_Prog.h"
    )
    program_api_header = f"{output_dir}/program include/native_api.h"
    tests = f"{output_dir}/tests.c"
    tests_prog_header = f"{output_dir}/tests include/bosatsu_ext_Bosatsu_l_Prog.h"
    tests_api_header = f"{output_dir}/tests include/native_api.h"
    program_outputs = [program, program_prog_header, program_api_header]
    test_outputs = [tests, tests_prog_header, tests_api_header]
    for output in program_outputs + test_outputs:
        (cwd / output).parent.mkdir(parents=True, exist_ok=True)

    program_command = [
        "emit-c",
        "--main-packages",
        bundle,
        "--main-package",
        native_main,
        "--runtime-manifest",
        runtime_path,
        "--out",
        program,
        "--extern-header-out",
        program_prog_header,
        "--extern-header-out",
        program_api_header,
    ]
    test_command = [
        "emit-c",
        "--test-packages",
        bundle,
        "--runtime-manifest",
        runtime_path,
        "--out",
        tests,
        "--extern-header-out",
        tests_prog_header,
        "--extern-header-out",
        tests_api_header,
    ]
    library_paths = [str(entry["path"]) for entry in entries]
    declared_inputs = [
        bundle,
        runtime_path,
        scope_path,
        dependencies,
        toolchain_path,
        *interfaces,
        *library_paths,
        prog_source,
        prog_provider_path,
        native_api_provider_path,
    ]

    mixed_context_path = "test_workspace/inspect_library/mixed-scope-context.json"
    mixed_context = json.loads((cwd / mixed_context_path).read_text(encoding="utf-8"))
    parent_identity = ("parent", "1.0.0")
    nested_imported = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        mixed_context_path,
        f"{mixed_dir}/nested inspection outputs",
        selected={parent_identity},
    )
    parent_interface = str(nested_imported[parent_identity]["signature_path"])
    parent_exposures = str(nested_imported[parent_identity]["exposures_path"])
    nested_main = "Mixed/NestedMain"
    nested_test = "Mixed/NestedTest"
    nested_prog_test = "Mixed/NestedProgTest"
    nested_sources = [
        "NestedMain.bosatsu", "NestedTest.bosatsu", "NestedProgTest.bosatsu",
    ]
    (cwd / nested_sources[0]).write_text(
        "package Mixed/NestedMain\nfrom Bosatsu/Predef import add\n"
        "from Parent import total\n"
        "from Bosatsu/Prog import Main, Prog, pure\n"
        "export main\nexposes Bosatsu/Prog\n"
        "def run(args: List[String]) -> forall err. Prog[err, Int]:\n"
        "  _ = args\n"
        "  match total:\n"
        "    case (1, 2): pure(add(10, 2))\n"
        "    case _: pure(0)\n"
        "main = Main(run)\n",
        encoding="utf-8",
    )
    (cwd / nested_sources[1]).write_text(
        "package Mixed/NestedTest\nfrom Bosatsu/Predef import add\n"
        "from Parent import total\n"
        "checks = TestSuite(\"nested Parent\", [\n"
        "  Assertion(total matches (1, 2), \"nested Parent result\"),\n"
        "  Assertion(add(0, 1) matches 1, \"Predef add\")\n])\n",
        encoding="utf-8",
    )
    (cwd / nested_sources[2]).write_text(
        "package Mixed/NestedProgTest\nfrom Bosatsu/Predef import add\n"
        "from Parent import total\n"
        "from Bosatsu/Prog import ProgTest, pure\n"
        "checks = ProgTest(_ -> pure(TestSuite(\"nested Parent ProgTest\", [\n"
        "  Assertion(total matches (1, 2), \"nested Parent ProgTest\"),\n"
        "  Assertion(add(0, 1) matches 1, \"Predef add\")\n])))\n",
        encoding="utf-8",
    )
    nested_scope_path = f"{mixed_dir}/nested-scope-map.json"
    parent_provider = ("parent", "1.0.0")
    nested_direct_interfaces = write_scoped_inputs(
        cwd,
        nested_scope_path,
        STRICT_LABELS,
        nested_imported,
        [
            (nested_main, "Bosatsu/Predef", PredefProvider()),
            (nested_main, "Parent", parent_provider),
            (nested_main, prog, MemberProvider(prog)),
            (nested_test, "Bosatsu/Predef", PredefProvider()),
            (nested_test, "Parent", parent_provider),
            (nested_prog_test, "Bosatsu/Predef", PredefProvider()),
            (nested_prog_test, "Parent", parent_provider),
            (nested_prog_test, prog, MemberProvider(prog)),
        ],
    )
    nested_bundle = f"{mixed_dir}/nested-parent.pkg"
    nested_compile = scoped_compile_command(
        f"{mixed_dir}/nested-parent",
        ["test_workspace/Prog.bosatsu", *nested_sources],
        nested_direct_interfaces,
        nested_scope_path,
        mixed_context_path,
        toolchain_path,
        STRICT_LABELS,
    )
    nested_compile.append("--error-unused-interfaces")
    nested_compiled = invoke(java, candidate_jar, cwd, "tool", *nested_compile)
    if nested_compiled.returncode != 0:
        raise AssertionError(
            "candidate jar could not prepare the nested Parent bundle:\n"
            f"{nested_compiled.stderr.decode('utf-8', errors='replace')}"
        )
    output_bytes(cwd, [nested_bundle, f"{mixed_dir}/nested-parent.sig"])
    nested_toolchain_path = toolchain_path
    nested_native_provider_path = prog_provider_path
    nested_runtime_path = f"{mixed_dir}/nested-runtime.json"
    nested_manifest = {
        "schema_version": 2,
        "kind": "mixed",
        "packages": [nested_bundle],
        "scope_maps": [{
            "bundle": nested_bundle,
            "scope_map": nested_scope_path,
            "direct_interfaces": nested_direct_interfaces,
        }],
        "dependency_context": mixed_context_path,
        "toolchain_manifest": nested_toolchain_path,
        "externals": [{
            "scope": member_scope(prog), "package": prog, "symbols": ["pure"],
        }],
        "native_providers": [{
            "scope": member_scope(prog),
            "package": prog,
            "implementation": nested_native_provider_path,
            "sha256": prog_provider_sha256,
            "header": "bosatsu_ext_Bosatsu_l_Prog.h",
            "symbols": [{
                "name": "pure",
                "c_symbol": "bsts_glob_Bosatsu_l_Prog_l_pure",
            }],
        }],
        "matched_sources": [{
            "bundle": nested_bundle,
            "package": prog,
            "source": prog_source,
        }],
    }
    (cwd / nested_runtime_path).write_text(
        json.dumps(nested_manifest, sort_keys=True), encoding="utf-8"
    )
    nested_program_outputs = [
        f"{output_dir}/nested-program.c",
        f"{output_dir}/nested-program include/bosatsu_ext_Bosatsu_l_Prog.h",
    ]
    nested_test_outputs = [
        f"{output_dir}/nested-tests.c",
        f"{output_dir}/nested-tests include/bosatsu_ext_Bosatsu_l_Prog.h",
    ]
    for output in nested_program_outputs + nested_test_outputs:
        (cwd / output).parent.mkdir(parents=True, exist_ok=True)
    nested_program_command = [
        "emit-c", "--main-packages", nested_bundle, "--main-package", nested_main,
        "--runtime-manifest", nested_runtime_path, "--out", nested_program_outputs[0],
        "--extern-header-out", nested_program_outputs[1],
    ]
    nested_test_command = [
        "emit-c", "--test-packages", nested_bundle,
        "--runtime-manifest", nested_runtime_path, "--out", nested_test_outputs[0],
        "--extern-header-out", nested_test_outputs[1],
    ]
    nested_declared_inputs = [
        nested_bundle,
        nested_runtime_path,
        nested_scope_path,
        mixed_context_path,
        nested_toolchain_path,
        *nested_direct_interfaces,
        *[str(entry["path"]) for entry in mixed_context["libraries"]
          if library_identity(entry) in {parent_identity, ("helper", "1.0.0"),
                                        ("shared", "1.0.0"), ("shared", "2.0.0")}],
        prog_source,
        nested_native_provider_path,
    ]

    def compare_nested(
        persistent: PersistentWorker,
        name: str,
        command: list[str],
        outputs: list[str],
        request_id: int,
    ) -> dict[str, object]:
        return compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            name,
            command,
            outputs,
            request_fields={
                "requestId": request_id,
                "inputs": [{"path": path} for path in dict.fromkeys(nested_declared_inputs)],
            },
        )

    def compare_emit(
        persistent: PersistentWorker,
        name: str,
        command: list[str],
        outputs: list[str],
        request_id: int,
        *,
        expect_success: bool = True,
        empty_digest_paths: set[str] | None = None,
    ) -> dict[str, object]:
        empty = empty_digest_paths or set()
        inputs: list[dict[str, str]] = []
        for path in dict.fromkeys(declared_inputs):
            item = {"path": path}
            if path in empty:
                item["digest"] = ""
            inputs.append(item)
        return compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            name,
            command,
            outputs,
            expect_success=expect_success,
            request_fields={"requestId": request_id, "inputs": inputs},
        )

    def require_diagnostic(
        response: dict[str, object], label: str, *expected: str
    ) -> None:
        output = str(response["output"])
        missing = [item for item in expected if item not in output]
        if missing:
            raise AssertionError(
                f"{label} did not report its expected witness {missing!r}: {output}"
            )

    def write_prog_alias(c_symbol: str) -> None:
        prog_provider["symbols"][0]["c_symbol"] = c_symbol
        (cwd / runtime_path).write_text(
            json.dumps(runtime, sort_keys=True), encoding="utf-8"
        )

    library_path = str(next(
        entry["path"] for entry in entries if entry["version"] == "1.0.0"
    ))
    library_file = cwd / library_path
    bundle_file = cwd / bundle
    scope_file = cwd / scope_path

    with PersistentWorker(java, candidate_jar, cwd) as persistent:
        compare_emit(
            persistent, "mixed-program-cold-worker", program_command,
            program_outputs, 701,
        )
        compare_emit(
            persistent, "mixed-private-tests-warm-worker", test_command,
            test_outputs, 702,
        )

        # Native symbols cannot take a name owned by the compiler's implicit
        # Predef resolver or by the generated C itself, such as the main
        # entry point. Both selectors use this same resolver boundary and
        # must preserve their previous outputs on rejection.
        valid_alias = str(prog_provider["symbols"][0]["c_symbol"])
        predef_symbol = "bsts_glob_Bosatsu_l_Predef_l_popcount__Int"
        for name, command, outputs, request_id, symbol, owner in (
            ("mixed-program-predef-symbol", program_command, program_outputs, 716,
             predef_symbol, "implicit Predef runtime"),
            ("mixed-tests-predef-symbol", test_command, test_outputs, 718,
             predef_symbol, "implicit Predef runtime"),
            ("mixed-program-main-symbol", program_command, program_outputs, 760,
             "main", "emitted C entry point"),
            ("mixed-tests-main-symbol", test_command, test_outputs, 762,
             "main", "emitted C entry point"),
        ):
            previous = output_bytes(cwd, outputs)
            write_prog_alias(symbol)
            rejected = compare_emit(
                persistent, name, command, outputs, request_id, expect_success=False,
            )
            require_diagnostic(rejected, name, owner, symbol)
            if output_bytes(cwd, outputs) != previous:
                raise AssertionError(f"{name} changed previously published outputs")

            write_prog_alias(valid_alias)
            compare_emit(
                persistent, f"{name}-recovers", command, outputs, request_id + 1,
            )
            if output_bytes(cwd, outputs) != previous:
                raise AssertionError(f"{name} recovery changed successful output bytes")

        # Rebinding a compiled member to another private release must be
        # rejected before lowering, even when the exported signatures match.
        scope_original = scope_file.read_bytes()
        stale_scope = json.loads(scope_original)
        for collection, source_key, target_key in (
            ("dependencies", "from", "to"),
            ("bindings", "referrer", "provider"),
        ):
            matches = [
                item for item in stale_scope[collection]
                if (
                    item.get(source_key) == member_scope(native_left)
                    and item.get("package") == "Native/Api"
                )
            ]
            if len(matches) != 1:
                raise AssertionError(
                    f"expected one {collection} record for {native_left}: {matches!r}"
                )
            matches[0][target_key] = library_scope(native_v2)
            if collection == "bindings":
                matches[0]["interface_path"] = imported[native_v2]["signature_path"]
        scope_file.write_text(json.dumps(stale_scope, sort_keys=True), encoding="utf-8")
        scope_failure = compare_emit(
            persistent, "mixed-stale-scope-layout", program_command,
            program_outputs, 703, expect_success=False,
        )
        require_diagnostic(scope_failure, "stale mixed scope", "Mixed/NativeLeft", "Native/Api")
        scope_file.write_bytes(scope_original)
        compare_emit(
            persistent, "mixed-scope-recovers", program_command,
            program_outputs, 704,
        )

        toolchain_original = toolchain_file.read_bytes()
        bad_toolchain = json.loads(toolchain_original)
        bad_toolchain["core_sources"]["Bosatsu/Prog"] = "0" * 64
        toolchain_file.write_text(
            json.dumps(bad_toolchain, sort_keys=True), encoding="utf-8"
        )
        core_failure = compare_emit(
            persistent, "mixed-core-source-mismatch", program_command,
            program_outputs, 705, expect_success=False,
        )
        require_diagnostic(
            core_failure, "mixed core mismatch", "core source SHA-256 mismatch"
        )
        toolchain_file.write_bytes(toolchain_original)
        compare_emit(
            persistent, "mixed-core-recovers", program_command,
            program_outputs, 706,
        )

        bundle_original = bundle_file.read_bytes()
        bundle_file.write_bytes(b"changed compiled bundle bytes")
        bundle_failure = compare_emit(
            persistent, "mixed-replaced-bundle-without-digest", program_command,
            program_outputs, 707, expect_success=False,
        )
        require_diagnostic(bundle_failure, "changed mixed bundle", "mixed-native.pkg")
        bundle_file.write_bytes(bundle_original)
        compare_emit(
            persistent, "mixed-bundle-recovers", program_command,
            program_outputs, 708,
        )

        library_original = library_file.read_bytes()
        library_file.write_bytes(library_original + b" changed")
        library_failure = compare_emit(
            persistent, "mixed-replaced-library-with-empty-digest", program_command,
            program_outputs, 709, expect_success=False,
            empty_digest_paths={library_path},
        )
        require_diagnostic(
            library_failure,
            "changed mixed library",
            "pin mismatch",
            "native_api-v1.0.0.bosatsu_lib",
        )
        library_file.write_bytes(library_original)
        compare_emit(
            persistent, "mixed-library-recovers", program_command,
            program_outputs, 710,
        )
        compare_nested(
            persistent, "nested-parent-program", nested_program_command,
            nested_program_outputs, 720,
        )
        compare_nested(
            persistent, "nested-parent-private-tests", nested_test_command,
            nested_test_outputs, 721,
        )

    with PersistentWorker(java, candidate_jar, cwd) as restarted:
        compare_emit(
            restarted, "mixed-program-restarted-worker", program_command,
            program_outputs, 711,
        )
        compare_emit(
            restarted, "mixed-private-tests-restarted-worker", test_command,
            test_outputs, 712,
        )
        provider_file = cwd / native_api_provider_path
        provider_original = provider_file.read_bytes()
        provider_file.write_bytes(provider_original + b" changed")
        provider_failure = compare_emit(
            restarted, "mixed-replaced-native-provider-with-empty-digest",
            program_command, program_outputs, 713, expect_success=False,
            empty_digest_paths={native_api_provider_path},
        )
        require_diagnostic(
            provider_failure,
            "changed native provider",
            "native implementation SHA-256 mismatch",
            "mixed_native_shared.c",
        )
        provider_file.write_bytes(provider_original)
        compare_emit(
            restarted, "mixed-native-provider-recovers", program_command,
            program_outputs, 714,
        )
        compare_emit(
            restarted, "mixed-native-tests-recover-after-provider-failure",
            test_command, test_outputs, 715,
        )


def write_group_node(
    cwd: Path,
    path: str,
    label: str,
    members: list[tuple[str, str, list[str] | None]],
) -> None:
    """Write a full-topology group; `None` omits a member's exposure metadata."""
    entries: list[dict[str, object]] = []
    for package, source, exposes in members:
        entry: dict[str, object] = {"package": package, "source": source}
        if exposes is not None:
            entry["exposes"] = exposes
        entries.append(entry)
    node = {
        "schema_version": 1,
        "kind": "group",
        "label": label,
        "members": entries,
        "deps": [],
    }
    target = cwd / path
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(json.dumps(node, ensure_ascii=False), encoding="utf-8")


def scoped_validate_command(
    root: str,
    scope_map_path: str,
    dependency_context: str,
    toolchain_manifest: str,
    interfaces: list[str],
    stamp: str,
) -> list[str]:
    command = [
        "validate-graph",
        "--root",
        root,
        "--scope-map",
        scope_map_path,
        "--dependency-context",
        dependency_context,
        "--toolchain-manifest",
        toolchain_manifest,
    ]
    for interface in interfaces:
        command.extend(("--direct-interface", interface))
    command.extend(("--out", stamp))
    return command


def assert_diagnostic(response: dict[str, object], name: str, *expected: str) -> str:
    diagnostic = str(response["output"])
    for fragment in expected:
        if fragment not in diagnostic:
            raise AssertionError(f"{name} omitted {fragment!r}: {response!r}")
    return diagnostic


def test_scoped_signature_chain(java: str, jar: Path, work: Path) -> None:
    cwd = work / "deep local signatures"
    cwd.mkdir()
    context, toolchain, scope = "context.json", "toolchain.json", "scope.json"
    (cwd / context).write_text('{"schema_version":1,"libraries":[]}', encoding="utf-8")
    write_empty_toolchain_manifest(cwd, toolchain)

    # Use actual compiler output. Each package only exposes the next one's
    # Token, so the input size grows with the number of signature roots.
    names = [f"Local/Node{i:05d}" for i in range(800)]
    sources = [f"Node{i:05d}.bosatsu" for i in range(len(names))]
    for name, source, dependency in zip(names, sources, [*names[1:], None]):
        if dependency is None:
            body = "export Token()\nstruct Token(value: Int)\n"
        else:
            body = (
                f"from {dependency} import Token as Next\nexport Token(), next\n"
                f"exposes {dependency}\nstruct Token(value: Int)\nnext = Next(1)\n"
            )
        (cwd / source).write_text(f"package {name}\n{body}", encoding="utf-8")
    strict_prepare(java, jar, cwd, "deep local signature bundle", "chain", sources, [])
    signature = "chain.sig"

    client, source = "Demo/Client", "Client.bosatsu"
    (cwd / source).write_text(
        f"package {client}\nfrom {names[0]} import Token\nexport main\n"
        "main = match Token(1):\n  case Token(value): value\n",
        encoding="utf-8",
    )
    write_scoped_inputs(
        cwd, scope, STRICT_LABELS, {},
        [(client, names[0], LocalSignatureProvider(names[0], signature))],
        extra_labels=[(signature, "//local:chain")],
    )
    scope_file = cwd / scope
    scope_map = json.loads(scope_file.read_text(encoding="utf-8"))
    scope_map["bindings"].extend(
        {
            "referrer": local_signature_scope(name),
            "package": dependency,
            "provider": local_signature_scope(dependency),
            "interface_path": signature,
        }
        for name, dependency in zip(names, names[1:])
    )
    scope_file.write_text(json.dumps(scope_map), encoding="utf-8")

    node, stamp = "root.node.json", "validated.stamp"
    write_group_node(cwd, node, "//demo:client", [(client, source, [])])
    validate = scoped_validate_command(node, scope, context, toolchain, [signature], stamp)
    compile_client = scoped_compile_command(
        "client", [source], [signature], scope, context, toolchain, STRICT_LABELS,
    ) + ["--error-unused-interfaces"]
    for label, command in (("validate", validate), ("compile", compile_client)):
        # With copied paths and a full walk for each referrer, even a 1 GiB
        # heap was insufficient. A smaller heap makes this regression portable.
        result = invoke(java, jar, cwd, "tool", *command, jvm_args=("-Xmx384m",))
        if result.returncode != 0:
            raise AssertionError(
                f"could not {label} the deep signature chain:\n"
                f"{result.stderr.decode('utf-8', errors='replace')}"
            )
    output_bytes(cwd, [stamp, "client.pkg", "client.sig"])


def test_scoped_signature_cycle(java: str, jar: Path, work: Path) -> None:
    cwd = work / "local signature cycle"
    cwd.mkdir()
    context, toolchain, scope = "context.json", "toolchain.json", "scope.json"
    (cwd / context).write_text('{"schema_version":1,"libraries":[]}', encoding="utf-8")
    write_empty_toolchain_manifest(cwd, toolchain)
    api, facade, client = "Demo/Api", "Local/Facade", "Demo/Client"
    api_source, facade_source, client_source = "Api.bosatsu", "Facade.bosatsu", "Client.bosatsu"
    (cwd / api_source).write_text(
        f"package {api}\nexport Token()\nstruct Token(value: Int)\n", encoding="utf-8"
    )
    (cwd / facade_source).write_text(
        f"package {facade}\nfrom {api} import Token\nexport token\n"
        f"exposes {api}\ntoken = Token(7)\n",
        encoding="utf-8",
    )
    strict_prepare(java, jar, cwd, "seed API", "api", [api_source], [])
    strict_prepare(java, jar, cwd, "facade signature", "facade", [facade_source], ["api.sig"])
    signature = "facade.sig"
    node, stamp = "root.node.json", "validated.stamp"
    facade_provider = LocalSignatureProvider(facade, signature)

    def write_scope(edges: list[tuple[str, str, ScopedProvider]]) -> None:
        write_scoped_inputs(
            cwd, scope, STRICT_LABELS, {}, edges, extra_labels=[(signature, "//local:facade")],
        )
        scope_file = cwd / scope
        scope_map = json.loads(scope_file.read_text(encoding="utf-8"))
        scope_map["bindings"].append({
            "referrer": local_signature_scope(facade),
            "package": api,
            "provider": member_scope(api),
            "interface_path": None,
        })
        scope_file.write_text(json.dumps(scope_map), encoding="utf-8")

    # Binding an older signature to a different current member is valid
    # when that member can be compiled before the consumer.
    (cwd / client_source).write_text(
        f"package {client}\nfrom {facade} import token\nfrom {api} import Token\n"
        "export main\nmain = match token:\n  case Token(value): value\n",
        encoding="utf-8",
    )
    write_scope([(client, facade, facade_provider), (client, api, MemberProvider(api))])
    write_group_node(cwd, node, "//demo:batch", [(client, client_source, []), (api, api_source, [])])
    validate = scoped_validate_command(node, scope, context, toolchain, [signature], stamp)
    with PersistentWorker(java, jar, cwd) as persistent:
        compare_command(
            java, jar, cwd, persistent, "validate-acyclic-source-and-signature",
            validate, [stamp], request_fields={"requestId": 741},
        )
        compile_client = scoped_compile_command(
            "client", [client_source, api_source], [signature], scope, context, toolchain, STRICT_LABELS,
        )
        compare_command(
            java, jar, cwd, persistent, "compile-acyclic-source-and-signature",
            compile_client, ["client.pkg", "client.sig"], request_fields={"requestId": 742},
        )

        # Changing the source to depend on the facade introduces a cycle
        # across the source/signature boundary.
        (cwd / api_source).write_text(
            f"package {api}\nfrom {facade} import token\nexport Token(), main\n"
            "struct Token(value: Int)\nmain = match token:\n  case Token(value): value\n",
            encoding="utf-8",
        )
        write_scope([(api, facade, facade_provider)])
        write_group_node(cwd, node, "//demo:batch", [(api, api_source, [])])
        previous = output_bytes(cwd, [stamp])
        failed = compare_command(
            java, jar, cwd, persistent, "reject-source-and-signature-cycle",
            validate, [stamp], expect_success=False, request_fields={"requestId": 743},
        )
        assert_diagnostic(failed, "source/signature cycle", "circular package dependency", api, facade)
        if output_bytes(cwd, [stamp]) != previous:
            raise AssertionError("cyclic validation changed the previous stamp")
        artifacts = ["client.pkg", "client.sig"]
        previous = output_bytes(cwd, artifacts)
        cycle_compile = scoped_compile_command(
            "client", [api_source], [signature], scope, context, toolchain, STRICT_LABELS,
        )
        failed = compare_command(
            java, jar, cwd, persistent, "reject-cyclic-compilation",
            cycle_compile, artifacts, expect_success=False, request_fields={"requestId": 744},
        )
        diagnostic = assert_diagnostic(failed, "cyclic compilation", "circular package dependency", api, facade)
        if diagnostic.count("circular package dependency") != 1 or output_bytes(cwd, artifacts) != previous:
            raise AssertionError("cyclic compilation must report one witness and preserve prior outputs")


def test_scoped_closure_worker(
    java: str, candidate_jar: Path, work: Path, prepared: Path
) -> None:
    """Exercise the shared member-closure resolver through the candidate jar.

    Covers a consumer of a separately compiled local signature under strict
    unused checking, graph validation with omitted bindings, and a visible
    release conflict that reaches the member only through a source wrapper's
    public exposures, across warm, reordered, restarted and recovered runs.
    """
    cwd = work / "scoped closure workspace"
    cwd.mkdir()
    copy_inspection_fixtures(prepared, cwd)
    toolchain = "closure inputs/toolchain.json"
    write_empty_toolchain_manifest(cwd, toolchain)
    outputs_dir = cwd / "closure outputs 雪"
    outputs_dir.mkdir(parents=True, exist_ok=True)

    left_identity = ("left", "1.0.0")
    left_imports = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        INSPECTION_CONTEXT,
        "closure left inspection 雪",
        selected={left_identity},
    )

    # A separately compiled local signature, produced by the candidate jar.
    util_source = "closure sources 雪/Util.bosatsu"
    extra_source = "closure sources 雪/Extra.bosatsu"
    app_source = "closure sources 雪/LocalApp.bosatsu"
    for path, text in (
        (util_source, "package Local/Util\nexport Util(), util\nstruct Util(value: Int)\nutil = Util(1)\n"),
        (extra_source, "package Local/Extra\nexport extra\nextra = 2\n"),
        (
            app_source,
            "package Candidate/LocalApp\nfrom Local/Util import Util, util\n"
            "from Left import answer\nexport main\n"
            "main = match util:\n  case Util(value): add(value, answer)\n",
        ),
    ):
        target = cwd / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8")
    util_output = "closure local 雪/util"
    extra_output = "closure local 雪/extra"
    strict_prepare(java, candidate_jar, cwd, "local util signature", util_output, [util_source], [])
    strict_prepare(java, candidate_jar, cwd, "local extra signature", extra_output, [extra_source], [])
    util_sig = f"{util_output}.sig"
    extra_sig = f"{extra_output}.sig"

    local_scope = "closure inputs/local-scope-map.json"
    local_edges: list[tuple[str, str, ScopedProvider]] = [
        ("Candidate/LocalApp", "Local/Util", LocalSignatureProvider("Local/Util", util_sig)),
        ("Candidate/LocalApp", "Left", left_identity),
    ]
    local_labels = [(util_sig, "//local:util")]
    local_output = "closure outputs 雪/local-app"
    local_outputs = [f"{local_output}.pkg", f"{local_output}.sig"]

    def local_command(interfaces: list[str]) -> list[str]:
        return scoped_compile_command(
            local_output,
            [app_source],
            interfaces,
            local_scope,
            INSPECTION_CONTEXT,
            toolchain,
            STRICT_LABELS,
        ) + ["--error-unused-interfaces"]

    with PersistentWorker(java, candidate_jar, cwd) as persistent:
        library_interfaces = write_scoped_inputs(
            cwd, local_scope, STRICT_LABELS, left_imports, local_edges,
            extra_labels=local_labels,
        )
        compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "compile-against-local-signature-and-pinned-library",
            local_command([util_sig, *library_interfaces]),
            local_outputs,
            request_fields={"requestId": 701},
        )
        local_bytes = output_bytes(cwd, local_outputs)

        reversed_interfaces = write_scoped_inputs(
            cwd, local_scope, STRICT_LABELS, left_imports, local_edges,
            reverse=True, extra_labels=local_labels,
        )
        compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "compile-against-local-signature-reordered",
            local_command([*reversed_interfaces, util_sig]),
            local_outputs,
            request_fields={"requestId": 702},
        )
        if output_bytes(cwd, local_outputs) != local_bytes:
            raise AssertionError("reordered local-signature inputs changed output bytes")

        # An unbound, separately compiled signature is an unused interface.
        write_scoped_inputs(
            cwd, local_scope, STRICT_LABELS, left_imports, local_edges,
            extra_labels=[*local_labels, (extra_sig, "//local:extra")],
        )
        unused = compare_command(
            java,
            candidate_jar,
            cwd,
            persistent,
            "strict-rejects-unbound-local-signature",
            local_command([util_sig, extra_sig, *library_interfaces]),
            local_outputs,
            expect_success=False,
            request_fields={"requestId": 703},
        )
        assert_diagnostic(
            unused, "strict unused local signature", "unused direct interfaces", "//local:extra"
        )
        if output_bytes(cwd, local_outputs) != local_bytes:
            raise AssertionError("strict unused failure changed previously published outputs")

        old_app = "closure sources 雪/OldApp.bosatsu"
        (cwd / old_app).write_text(
            "package Candidate/LocalApp\nexport main\nmain = 0\n", encoding="utf-8"
        )
        wide_output = "closure local 雪/wide"
        strict_prepare(java, candidate_jar, cwd, "wide local signature", wide_output, [util_source, old_app], [])
        wide_sig = f"{wide_output}.sig"
        wide_edges = [
            ("Candidate/LocalApp", "Local/Util", LocalSignatureProvider("Local/Util", wide_sig)),
            local_edges[1],
        ]
        write_scoped_inputs(
            cwd, local_scope, STRICT_LABELS, left_imports, wide_edges,
            extra_labels=[(wide_sig, "//local:util")],
        )
        compare_command(
            java, candidate_jar, cwd, persistent, "compile-wide-signature-with-unused-current-name",
            local_command([wide_sig, *library_interfaces]), local_outputs,
            request_fields={"requestId": 704},
        )
        if output_bytes(cwd, local_outputs) != local_bytes:
            raise AssertionError("unused signature entry for a current member changed compilation output")

        node, stamp = "closure inputs/local.node.json", "closure outputs 雪/local-validated.stamp"
        write_group_node(cwd, node, "//candidate:local-app", [
            ("Candidate/LocalApp", app_source, ["Local/Util"]),
        ])
        validate = scoped_validate_command(
            node, local_scope, INSPECTION_CONTEXT, toolchain, [wide_sig, *library_interfaces], stamp,
        )
        compare_command(
            java, candidate_jar, cwd, persistent, "validate-root-exposure",
            validate, [stamp], request_fields={"requestId": 705},
        )
        write_scoped_inputs(
            cwd, local_scope, STRICT_LABELS, left_imports, [local_edges[1]],
            extra_labels=[(wide_sig, "//local:util")],
        )
        missing = compare_command(
            java, candidate_jar, cwd, persistent, "reject-exposure-missing-edge-and-binding",
            validate, [stamp], expect_success=False, request_fields={"requestId": 706},
        )
        assert_diagnostic(
            missing, "missing root exposure",
            "missing interface binding for Local/Util: member Candidate/LocalApp",
        )

    named_one = ("named_api", "1.0.0")
    named_two = ("named_api", "2.0.0")
    named_imports = inspect_fixture_roots(
        java,
        candidate_jar,
        cwd,
        SCOPED_INSPECTION_CONTEXT,
        "closure named inspection 雪",
        selected={named_one, named_two},
        context_libraries_by_root={named_one: [], named_two: []},
    )
    named_interfaces = [
        str(named_imports[identity]["signature_path"]) for identity in (named_one, named_two)
    ]

    # Graph validation seeds closures from declared dependencies, so an
    # incomplete binding list cannot hide a required package.
    names_node = "closure inputs/names.node.json"
    write_group_node(cwd, names_node, "//candidate:names", [("Candidate/Names", "Names.bosatsu", None)])
    names_scope = "closure inputs/names-scope-map.json"
    names_stamp = "closure outputs 雪/names-validated.stamp"
    (cwd / names_stamp).write_bytes(b"previous validation\n")
    names_edges: list[tuple[str, str, ScopedProvider]] = [
        ("Candidate/Names", "Names/One", named_one),
        ("Candidate/Names", "Names/Two", named_two),
    ]
    names_command = scoped_validate_command(
        names_node, names_scope, SCOPED_INSPECTION_CONTEXT, toolchain, named_interfaces, names_stamp
    )
    with PersistentWorker(java, candidate_jar, cwd) as persistent:
        for request_id, omitted, expected in (
            (
                711,
                frozenset({("Candidate/Names", "Names/One"), ("Candidate/Names", "Names/Two")}),
                ("missing interface binding for Names/One: member Candidate/Names",),
            ),
            (
                712,
                frozenset({("Candidate/Names", "Names/Two")}),
                ("missing interface binding for Names/Two: member Candidate/Names",),
            ),
            (
                713,
                frozenset(),
                (
                    "conflicting visible releases for named_api: member Candidate/Names",
                    "library named_api@1.0.0:Names/One via member Candidate/Names -> "
                    "library named_api@1.0.0",
                    "library named_api@2.0.0:Names/Two via member Candidate/Names -> "
                    "library named_api@2.0.0",
                ),
            ),
        ):
            write_scoped_inputs(
                cwd, names_scope, STRICT_LABELS, named_imports, names_edges,
                omit_bindings=omitted,
            )
            failure = compare_command(
                java,
                candidate_jar,
                cwd,
                persistent,
                f"validate-names-request-{request_id}",
                names_command,
                [names_stamp],
                expect_success=False,
                request_fields={"requestId": request_id},
            )
            assert_diagnostic(failure, f"names validation {request_id}", *expected)
            if (cwd / names_stamp).read_bytes() != b"previous validation\n":
                raise AssertionError("failed names validation replaced the previous stamp")

    # App reaches named_api@1 only if the source wrapper publicly exposes it.
    wrapped_node = "closure inputs/wrapped.node.json"
    wrapped_scope = "closure inputs/wrapped-scope-map.json"
    wrapped_stamp = "closure outputs 雪/wrapped-validated.stamp"
    wrapped_edges: list[tuple[str, str, ScopedProvider]] = [
        ("Candidate/App", "Candidate/Wrapper", MemberProvider("Candidate/Wrapper")),
        ("Candidate/App", "Names/Two", named_two),
        ("Candidate/Wrapper", "Names/One", named_one),
    ]

    def write_wrapped(wrapper_exposes: list[str], *, reverse: bool = False) -> None:
        members = [
            ("Candidate/App", "App.bosatsu", []),
            ("Candidate/Wrapper", "Wrapper.bosatsu", wrapper_exposes),
        ]
        if reverse:
            members.reverse()
        write_group_node(cwd, wrapped_node, "//candidate:wrapped", members)
        write_scoped_inputs(
            cwd, wrapped_scope, STRICT_LABELS, named_imports, wrapped_edges, reverse=reverse
        )

    wrapped_command = scoped_validate_command(
        wrapped_node, wrapped_scope, SCOPED_INSPECTION_CONTEXT, toolchain, named_interfaces,
        wrapped_stamp,
    )
    reversed_wrapped_command = scoped_validate_command(
        wrapped_node, wrapped_scope, SCOPED_INSPECTION_CONTEXT, toolchain,
        list(reversed(named_interfaces)), wrapped_stamp,
    )
    wrapped_expected = (
        "conflicting visible releases for named_api: member Candidate/App",
        "library named_api@1.0.0:Names/One via member Candidate/App -> "
        "member Candidate/Wrapper -> library named_api@1.0.0",
        "library named_api@2.0.0:Names/Two via member Candidate/App -> "
        "library named_api@2.0.0",
    )
    with PersistentWorker(java, candidate_jar, cwd) as warm_worker:
        write_wrapped([])
        compare_command(
            java,
            candidate_jar,
            cwd,
            warm_worker,
            "validate-source-wrapper-private-release",
            wrapped_command,
            [wrapped_stamp],
            request_fields={"requestId": 721},
        )
        success_stamp = (cwd / wrapped_stamp).read_bytes()

        write_wrapped(["Names/One"])
        warm_failure = compare_command(
            java,
            candidate_jar,
            cwd,
            warm_worker,
            "warm-source-wrapper-exposes-conflicting-release",
            wrapped_command,
            [wrapped_stamp],
            expect_success=False,
            request_fields={"requestId": 722},
        )
        warm_diagnostic = assert_diagnostic(
            warm_failure, "source wrapper visible conflict", *wrapped_expected
        )
        if (cwd / wrapped_stamp).read_bytes() != success_stamp:
            raise AssertionError("failed wrapper validation replaced the previous stamp")

        write_wrapped(["Names/One"], reverse=True)
        reordered = compare_command(
            java,
            candidate_jar,
            cwd,
            warm_worker,
            "source-wrapper-conflict-reordered-inputs",
            reversed_wrapped_command,
            [wrapped_stamp],
            expect_success=False,
            request_fields={"requestId": 723},
        )
        if reordered["output"] != warm_diagnostic:
            raise AssertionError("reordering wrapper members, edges, or interfaces changed diagnostics")

        write_wrapped(["Names/One"])
        with PersistentWorker(java, candidate_jar, cwd) as restarted_worker:
            restarted = compare_command(
                java,
                candidate_jar,
                cwd,
                restarted_worker,
                "restarted-source-wrapper-conflict",
                wrapped_command,
                [wrapped_stamp],
                expect_success=False,
                request_fields={"requestId": 724},
            )
        if restarted["output"] != warm_diagnostic:
            raise AssertionError("warm, cold, and restarted wrapper diagnostics differ")
        if (cwd / wrapped_stamp).read_bytes() != success_stamp:
            raise AssertionError("restarted wrapper failure replaced the previous stamp")

        write_wrapped([])
        compare_command(
            java,
            candidate_jar,
            cwd,
            warm_worker,
            "source-wrapper-recovery-after-conflict",
            wrapped_command,
            [wrapped_stamp],
            request_fields={"requestId": 725},
        )
        if (cwd / wrapped_stamp).read_bytes() != success_stamp:
            raise AssertionError("recovered wrapper validation differed from the original stamp")


def write_strict_sources(cwd: Path) -> None:
    (cwd / STRICT_SOURCES).mkdir(parents=True, exist_ok=True)
    (cwd / STRICT_OUTPUTS).mkdir(parents=True, exist_ok=True)
    for path, source in (
        (STRICT_LEAF, STRICT_LEAF_SOURCE),
        (STRICT_Y, STRICT_Y_SOURCE),
        (STRICT_PRIVATE, STRICT_PRIVATE_SOURCE),
        (STRICT_SIBLING, STRICT_SIBLING_SOURCE),
        (STRICT_X, STRICT_X_SOURCE),
        (STRICT_CLIENT, STRICT_CLIENT_X_SOURCE),
        (STRICT_ONE, STRICT_PROVIDER_INT_SOURCE),
        (STRICT_TWO, STRICT_PROVIDER_BOOL_SOURCE),
        (STRICT_LEFT, ""),
        (STRICT_RIGHT, ""),
        (STRICT_APP, STRICT_APP_LEFT_SOURCE),
    ):
        (cwd / path).write_text(source, encoding="utf-8")


def strict_facade_source(name: str) -> str:
    return (
        f"package {name}\nfrom Shared/Api import token\nexport value\n"
        "exposes Shared/Api\nvalue = token\n"
    )


def assert_strict_output(response: dict[str, object], *witnesses: str) -> str:
    output = response["output"]
    if not isinstance(output, str):
        raise AssertionError(f"strict-interface worker output was not text: {response!r}")
    for witness in witnesses:
        if witness not in output:
            raise AssertionError(
                f"strict-interface diagnostic lacks {witness!r}: {output!r}"
            )
    return output


def replay_strict_interface_matrix(
    java: str, jar: Path, cwd: Path, persistent: PersistentWorker
) -> None:
    write_strict_sources(cwd)
    leaf_sig = strict_signature("leaf")
    y_sig = strict_signature("y")
    private_sig = strict_signature("private")
    wide_sig = strict_signature("wide")

    for name, output, sources, interfaces in (
        ("strict-build-leaf", f"{STRICT_OUTPUTS}/leaf", [STRICT_LEAF], []),
        ("strict-build-y", f"{STRICT_OUTPUTS}/y", [STRICT_Y], [leaf_sig]),
        ("strict-build-private", f"{STRICT_OUTPUTS}/private", [STRICT_PRIVATE], []),
        (
            "strict-build-wide",
            f"{STRICT_OUTPUTS}/wide",
            [STRICT_X, STRICT_SIBLING],
            [y_sig, leaf_sig, private_sig],
        ),
    ):
        strict_prepare(java, jar, cwd, name, output, sources, interfaces)

    # Selecting only Sibling from the wide signature must not pull in X's exposure.
    (cwd / STRICT_CLIENT).write_text(STRICT_CLIENT_SIBLING_SOURCE, encoding="utf-8")
    sibling_only = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-sibling-only",
        f"{STRICT_OUTPUTS}/sibling-only",
        [STRICT_CLIENT],
        [wide_sig],
        request_id=210,
    )
    if sibling_only["exitCode"] != 0:
        raise AssertionError(f"Sibling-only selection failed: {sibling_only!r}")

    write_strict_labels(
        cwd,
        [(wide_sig, "//interfaces:wide"), (y_sig, "//interfaces:y")],
    )
    unused_y = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-unused-y-label",
        f"{STRICT_OUTPUTS}/sibling-unused-y",
        [STRICT_CLIENT],
        [wide_sig, y_sig],
        labels=STRICT_LABELS,
        expect_success=False,
        request_id=211,
    )
    assert_strict_output(unused_y, f"{y_sig} (//interfaces:y)")

    (cwd / STRICT_CLIENT).write_text(STRICT_CLIENT_X_SOURCE, encoding="utf-8")
    missing_y = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-missing-y",
        f"{STRICT_OUTPUTS}/missing-y",
        [STRICT_CLIENT],
        [wide_sig],
        expect_success=False,
        request_id=212,
    )
    assert_strict_output(missing_y, "Client -> X -> Y")

    missing_leaf = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-missing-leaf-labels",
        f"{STRICT_OUTPUTS}/missing-leaf",
        [STRICT_CLIENT],
        [wide_sig, y_sig],
        labels=STRICT_LABELS,
        expect_success=False,
        request_id=213,
    )
    assert_strict_output(
        missing_leaf,
        "Client -> X -> Y -> Leaf",
        f"{wide_sig} (//interfaces:wide)",
        f"{y_sig} (//interfaces:y)",
    )

    exact = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-exact-exposure-closure",
        f"{STRICT_OUTPUTS}/exact-exposure",
        [STRICT_CLIENT],
        [leaf_sig, y_sig, wide_sig, wide_sig],
        request_id=214,
    )
    if exact["exitCode"] != 0:
        raise AssertionError(f"exact exposure closure failed: {exact!r}")

    unnecessary_private = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-unnecessary-private",
        f"{STRICT_OUTPUTS}/unnecessary-private",
        [STRICT_CLIENT],
        [wide_sig, leaf_sig, private_sig, y_sig],
        expect_success=False,
        request_id=215,
    )
    assert_strict_output(unnecessary_private, f"unused direct interfaces: {private_sig}")

    # Reversing declarations and labels changes neither diagnostics' meaning nor outputs.
    ordered_interfaces = [wide_sig, y_sig, leaf_sig]
    write_strict_labels(
        cwd,
        [(path, f"//first:{index}") for index, path in enumerate(ordered_interfaces)],
    )
    ordered = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-label-order-first",
        f"{STRICT_OUTPUTS}/label-order",
        [STRICT_CLIENT],
        ordered_interfaces,
        labels=STRICT_LABELS,
        request_id=216,
    )
    if ordered["exitCode"] != 0:
        raise AssertionError(f"labelled exact closure failed: {ordered!r}")
    ordered_bytes = output_bytes(
        cwd, [f"{STRICT_OUTPUTS}/label-order.pkg", f"{STRICT_OUTPUTS}/label-order.sig"]
    )

    reversed_interfaces = list(reversed(ordered_interfaces))
    write_strict_labels(
        cwd,
        [(path, f"@second//:{index}") for index, path in enumerate(reversed_interfaces)],
    )
    reordered = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-label-order-reversed",
        f"{STRICT_OUTPUTS}/label-order",
        [STRICT_CLIENT],
        reversed_interfaces,
        labels=STRICT_LABELS,
        request_id=217,
    )
    if reordered["exitCode"] != 0:
        raise AssertionError(f"reordered labelled closure failed: {reordered!r}")
    if output_bytes(
        cwd, [f"{STRICT_OUTPUTS}/label-order.pkg", f"{STRICT_OUTPUTS}/label-order.sig"]
    ) != ordered_bytes:
        raise AssertionError("declaration order changed successful package/signature bytes")

    write_strict_labels(
        cwd,
        [(wide_sig, "//app:facade"), (y_sig, "//types:owner")],
    )
    labelled_missing = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-labelled-missing-leaf",
        f"{STRICT_OUTPUTS}/label-order",
        [STRICT_CLIENT],
        [wide_sig, y_sig],
        labels=STRICT_LABELS,
        expect_success=False,
        request_id=218,
    )
    assert_strict_output(
        labelled_missing,
        "Client -> X -> Y -> Leaf",
        f"{wide_sig} (//app:facade)",
        f"{y_sig} (//types:owner)",
    )

    group_local = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-group-local-owner",
        f"{STRICT_OUTPUTS}/group-local",
        [STRICT_CLIENT, STRICT_Y],
        [wide_sig, leaf_sig],
        request_id=219,
    )
    if group_local["exitCode"] != 0:
        raise AssertionError(f"group-local Y did not satisfy X's exposure: {group_local!r}")
    redundant_y = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-group-local-redundant-y",
        f"{STRICT_OUTPUTS}/group-local",
        [STRICT_CLIENT, STRICT_Y],
        [wide_sig, leaf_sig, y_sig],
        expect_success=False,
        request_id=220,
    )
    assert_strict_output(redundant_y, f"unused direct interfaces: {y_sig}")

    # Both wrappers expose the same package through different private providers.
    (cwd / STRICT_LEFT).write_text(strict_facade_source("Left"), encoding="utf-8")
    (cwd / STRICT_RIGHT).write_text(strict_facade_source("Right"), encoding="utf-8")
    for name, output, sources, interfaces in (
        ("strict-build-one", f"{STRICT_OUTPUTS}/one", [STRICT_ONE], []),
        ("strict-build-two", f"{STRICT_OUTPUTS}/two", [STRICT_TWO], []),
        ("strict-build-left", f"{STRICT_OUTPUTS}/left", [STRICT_LEFT], [strict_signature("one")]),
        ("strict-build-right", f"{STRICT_OUTPUTS}/right", [STRICT_RIGHT], [strict_signature("two")]),
    ):
        strict_prepare(java, jar, cwd, name, output, sources, interfaces)

    one_sig = strict_signature("one")
    two_sig = strict_signature("two")
    left_sig = strict_signature("left")
    right_sig = strict_signature("right")
    (cwd / STRICT_APP).write_text(STRICT_APP_LEFT_SOURCE, encoding="utf-8")
    baseline = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-ambiguity-baseline",
        f"{STRICT_OUTPUTS}/ambiguity-app",
        [STRICT_APP],
        [one_sig, left_sig],
        request_id=234,
    )
    if baseline["exitCode"] != 0:
        raise AssertionError(f"single provider did not compile: {baseline!r}")

    provider_interfaces = [left_sig, right_sig, one_sig, two_sig]
    write_strict_labels(
        cwd,
        [
            (left_sig, "//:left"),
            (right_sig, "//:right"),
            (one_sig, "@shared_v1//:lib"),
            (two_sig, "@shared_v2//:lib"),
        ],
    )
    (cwd / STRICT_APP).write_text(STRICT_APP_BOTH_SOURCE, encoding="utf-8")
    for index, interfaces in enumerate((provider_interfaces, list(reversed(provider_interfaces)))):
        ambiguous = strict_compare(
            java,
            jar,
            cwd,
            persistent,
            f"strict-exposed-provider-ambiguity-{index}",
            f"{STRICT_OUTPUTS}/ambiguity-app",
            [STRICT_APP],
            interfaces,
            labels=STRICT_LABELS,
            expect_success=False,
            request_id=235 + index,
        )
        assert_strict_output(
            ambiguous,
            "ambiguous interface App -> ",
            " -> Shared/Api",
            f"{one_sig} (@shared_v1//:lib), {two_sig} (@shared_v2//:lib)",
        )

    # The same wide.sig path changes exposure while the worker stays warm.
    (cwd / STRICT_X).write_text(STRICT_X_SOURCE, encoding="utf-8")
    (cwd / STRICT_CLIENT).write_text(STRICT_CLIENT_X_SOURCE, encoding="utf-8")
    reused_output = f"{STRICT_OUTPUTS}/reused-client"
    warm_success = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-reused-exposure-before-edit",
        reused_output,
        [STRICT_CLIENT],
        [wide_sig, y_sig, leaf_sig],
        request_id=240,
    )
    if warm_success["exitCode"] != 0:
        raise AssertionError(f"initial reused-path client compile failed: {warm_success!r}")
    old_client_outputs = output_bytes(cwd, [f"{reused_output}.pkg", f"{reused_output}.sig"])

    (cwd / STRICT_X).write_text(STRICT_X_REDUCED_SOURCE, encoding="utf-8")
    rebuilt = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-rebuild-wide-without-exposure",
        f"{STRICT_OUTPUTS}/wide",
        [STRICT_X, STRICT_SIBLING],
        [],
        request_id=241,
    )
    if rebuilt["exitCode"] != 0:
        raise AssertionError(f"wide signature rebuild failed: {rebuilt!r}")

    stale_declarations = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-reused-exposure-stale-declarations",
        reused_output,
        [STRICT_CLIENT],
        [wide_sig, y_sig, leaf_sig],
        expect_success=False,
        request_id=242,
    )
    assert_strict_output(stale_declarations, f"unused direct interfaces: {leaf_sig}, {y_sig}")
    if output_bytes(cwd, [f"{reused_output}.pkg", f"{reused_output}.sig"]) != old_client_outputs:
        raise AssertionError("failed reused-path compile changed either prior client output")

    recovered = strict_compare(
        java,
        jar,
        cwd,
        persistent,
        "strict-reused-exposure-recovery",
        reused_output,
        [STRICT_CLIENT],
        [wide_sig],
        request_id=243,
    )
    if recovered["exitCode"] != 0:
        raise AssertionError(f"reused-path client did not recover with corrected dependencies: {recovered!r}")


def check_strict_interface_matrix(java: str, jar: Path, work: Path) -> None:
    cwd = work / "strict interface workspace"
    cwd.mkdir()
    for label in ("warm", "restarted"):
        with PersistentWorker(java, jar, cwd) as persistent:
            replay_strict_interface_matrix(java, jar, cwd, persistent)
            status, stdout, stderr = persistent.finish()
            if status != 0 or stdout or stderr:
                raise AssertionError(
                    f"{label} strict-interface worker did not finish cleanly: "
                    f"status={status}, stdout={stdout!r}, stderr={stderr!r}"
                )


def reject_input_alias(
    java: str,
    jar: Path,
    cwd: Path,
    name: str,
    command: list[str],
    inputs: list[str],
) -> None:
    parameter_path = Path("parameter files 雪") / f"{name}.params"
    parameter_file = cwd / parameter_path
    parameter_file.parent.mkdir(parents=True, exist_ok=True)
    parameter_file.write_text("\n".join(command) + "\n", encoding="utf-8")
    before = {path: (cwd / path).read_bytes() for path in inputs}

    direct = invoke(java, jar, cwd, "tool", *command)
    if direct.returncode == 0 or b"refers to requested input" not in direct.stderr:
        raise AssertionError(
            f"direct {name} did not reject an input alias:\n"
            f"{direct.stderr.decode('utf-8', errors='replace')}"
        )
    if {path: (cwd / path).read_bytes() for path in inputs} != before:
        raise AssertionError(f"direct {name} changed a requested input while rejecting its alias")

    worker = invoke(java, jar, cwd, "tool", "bazel-worker", "@" + parameter_path.as_posix())
    check_result(name, direct, worker)
    if worker.returncode == 0:
        raise AssertionError(f"one-shot {name} accepted an output alias to a requested input")
    if {path: (cwd / path).read_bytes() for path in inputs} != before:
        raise AssertionError(f"one-shot {name} changed a requested input while rejecting its alias")


TOOLCHAIN_MANIFEST = "manifests 雪/toolchain.json"
TOOLCHAIN_STAMP = "generated files 雪/toolchain stamp"
TOOLCHAIN_CORE = "components 雪/core.bosatsu_lib"
TOOLCHAIN_SOURCE = "sources 雪/Prog.bosatsu"
TOOLCHAIN_SECOND_SOURCE = "sources 雪/Two.bosatsu"
TOOLCHAIN_RUNTIME = "components 雪/c-runtime.tar.gz"


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def protobuf_varint(value: int) -> bytes:
    encoded = bytearray()
    while value > 0x7F:
        encoded.append((value & 0x7F) | 0x80)
        value >>= 7
    encoded.append(value)
    return bytes(encoded)


def protobuf_bytes(field_number: int, value: bytes) -> bytes:
    return protobuf_varint((field_number << 3) | 2) + protobuf_varint(len(value)) + value


def _protobuf_read_varint(data: bytes, offset: int) -> tuple[int, int]:
    value = 0
    shift = 0
    while offset < len(data):
        byte = data[offset]
        offset += 1
        value |= (byte & 0x7F) << shift
        if byte < 0x80:
            return value, offset
        shift += 7
        if shift >= 70:
            break
    raise AssertionError("invalid or truncated protobuf varint in inspection fixture")


def _protobuf_update_bytes_field(
    data: bytes,
    field_number: int,
    update: Callable[[bytes], bytes],
    *,
    append_missing: bool = False,
) -> bytes:
    result = bytearray()
    offset = 0
    replaced = False
    while offset < len(data):
        start = offset
        key, offset = _protobuf_read_varint(data, offset)
        current_field = key >> 3
        wire_type = key & 7
        if wire_type == 0:
            _, offset = _protobuf_read_varint(data, offset)
        elif wire_type == 1:
            offset += 8
        elif wire_type == 2:
            size, payload_start = _protobuf_read_varint(data, offset)
            end = payload_start + size
            if end > len(data):
                raise AssertionError("truncated length-delimited protobuf field")
            if current_field == field_number and not replaced:
                replacement = update(data[payload_start:end])
                if not isinstance(replacement, bytes):
                    raise AssertionError("protobuf field update did not return bytes")
                result.extend(protobuf_bytes(field_number, replacement))
                replaced = True
            else:
                result.extend(data[start:end])
            offset = end
        elif wire_type == 5:
            offset += 4
        else:
            raise AssertionError(f"unsupported protobuf wire type {wire_type}")
        if wire_type != 2:
            if offset > len(data):
                raise AssertionError("truncated protobuf scalar field")
            result.extend(data[start:offset])

    if not replaced:
        if not append_missing:
            raise AssertionError(f"protobuf field {field_number} is absent")
        replacement = update(b"")
        if not isinstance(replacement, bytes):
            raise AssertionError("protobuf field update did not return bytes")
        result.extend(protobuf_bytes(field_number, replacement))
    return bytes(result)


def _protobuf_replace_message(
    data: bytes, field_number: int, update: Callable[[bytes], bytes]
) -> bytes:
    return _protobuf_update_bytes_field(data, field_number, update)


def _protobuf_set_bytes(data: bytes, field_number: int, value: bytes) -> bytes:
    return _protobuf_update_bytes_field(
        data,
        field_number,
        lambda _: value,
        append_missing=True,
    )


def malformed_root_version(library: bytes) -> bytes:
    return _protobuf_replace_message(
        library,
        5,
        lambda descriptor: _protobuf_replace_message(
            descriptor,
            1,
            lambda version: _protobuf_set_bytes(version, 4, b"alpha."),
        ),
    )


def malformed_dependency_version(library: bytes, dependency_field: int) -> bytes:
    return _protobuf_replace_message(
        library,
        dependency_field,
        lambda dependency: _protobuf_replace_message(
            dependency,
            2,
            lambda descriptor: _protobuf_replace_message(
                descriptor,
                1,
                lambda version: _protobuf_set_bytes(version, 4, b"alpha."),
            ),
        ),
    )


def core_library_fixture(
    name: str = "core_alpha", repo: str = "https://example.invalid/core"
) -> bytes:
    # Minimal bosatsu.Library protobuf: name (field 1), repo_uri (field 4),
    # and descriptor.version (fields 5 and 1) for version 1.2.3.
    version = b"\x08\x01\x10\x02\x18\x03"
    descriptor = protobuf_bytes(1, version)
    return (
        protobuf_bytes(1, name.encode("utf-8"))
        + protobuf_bytes(4, repo.encode("utf-8"))
        + protobuf_bytes(5, descriptor)
    )


def runtime_archive_fixture() -> bytes:
    archive = io.BytesIO()
    content = b"local runtime fixture\n"
    with tarfile.open(fileobj=archive, mode="w:gz") as tar:
        info = tarfile.TarInfo("c_runtime/fixture.txt")
        info.size = len(content)
        info.mtime = 0
        tar.addfile(info, io.BytesIO(content))
    return archive.getvalue()


def write_toolchain_manifest(
    cwd: Path,
    *,
    compiler_bytes: bytes,
    core_bytes: bytes = b"",
    runtime_bytes: bytes = b"",
    core_sources: dict[str, bytes] | None = None,
    core_name: str = "core_alpha",
) -> None:
    manifest = {
        "schema_version": 1,
        "compiler": {
            "uri": "https://unused.invalid/compiler.jar",
            "sha256": sha256(compiler_bytes),
        },
        "core": {
            "library_name": core_name,
            "version": "1.2.3",
            "uri": "https://unused.invalid/core.bosatsu_lib",
            "sha256": sha256(core_bytes),
        },
        "c_runtime": {
            "uri": "https://unused.invalid/c-runtime.tar.gz",
            "sha256": sha256(runtime_bytes),
        },
    }
    if core_sources is not None:
        manifest["core_sources"] = {
            package: sha256(source) for package, source in core_sources.items()
        }
    path = cwd / TOOLCHAIN_MANIFEST
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(manifest, sort_keys=True), encoding="utf-8")


def toolchain_command(
    compiler_jar: Path,
    *,
    out: str = TOOLCHAIN_STAMP,
    core_library: str | None = None,
    core_sources: list[str] | None = None,
    runtime_archive: str | None = None,
) -> list[str]:
    command = [
        "verify-toolchain",
        "--manifest",
        TOOLCHAIN_MANIFEST,
        "--compiler-jar",
        compiler_jar.as_posix(),
        "--out",
        out,
    ]
    if core_library is not None:
        command.extend(["--core-library", core_library])
    for source in core_sources or []:
        command.extend(["--core-source", source])
    if runtime_archive is not None:
        command.extend(["--runtime-archive", runtime_archive])
    return command


def test_toolchain_verification(java: str, candidate_jar: Path, work: Path) -> None:
    cwd = work / "toolchain verification workspace"
    cwd.mkdir()
    (cwd / TOOLCHAIN_STAMP).parent.mkdir(parents=True)
    candidate_name = Path("candidate compiler 雪.jar")
    shutil.copyfile(candidate_jar, cwd / candidate_name)
    candidate_bytes = (cwd / candidate_name).read_bytes()
    write_toolchain_manifest(cwd, compiler_bytes=candidate_bytes)

    with PersistentWorker(java, candidate_name, cwd) as persistent:
        # The selected candidate jar is also the exact jar launched for verification.
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-compiler-only",
            toolchain_command(candidate_name),
            [TOOLCHAIN_STAMP],
        )
        reject_input_alias(
            java,
            candidate_name,
            cwd,
            "toolchain-manifest-alias",
            toolchain_command(candidate_name, out=TOOLCHAIN_MANIFEST),
            [TOOLCHAIN_MANIFEST, candidate_name.as_posix()],
        )
        reject_input_alias(
            java,
            candidate_name,
            cwd,
            "toolchain-candidate-alias",
            toolchain_command(candidate_name, out="./" + candidate_name.as_posix()),
            [TOOLCHAIN_MANIFEST, candidate_name.as_posix()],
        )

        core = core_library_fixture()
        (cwd / TOOLCHAIN_CORE).parent.mkdir(parents=True, exist_ok=True)
        (cwd / TOOLCHAIN_CORE).write_bytes(core)
        write_toolchain_manifest(cwd, compiler_bytes=candidate_bytes, core_bytes=core)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-binary-core",
            toolchain_command(candidate_name, core_library=TOOLCHAIN_CORE),
            [TOOLCHAIN_STAMP],
        )
        reject_input_alias(
            java,
            candidate_name,
            cwd,
            "toolchain-core-alias",
            toolchain_command(candidate_name, core_library=TOOLCHAIN_CORE, out=TOOLCHAIN_CORE),
            [TOOLCHAIN_MANIFEST, candidate_name.as_posix(), TOOLCHAIN_CORE],
        )

        wrong_core = core_library_fixture(repo="https://example.invalid/altered-core")
        (cwd / TOOLCHAIN_CORE).write_bytes(wrong_core)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-substituted-core",
            toolchain_command(candidate_name, core_library=TOOLCHAIN_CORE),
            [TOOLCHAIN_STAMP],
            expect_success=False,
        )

        wrong_identity = core_library_fixture(name="other_core")
        (cwd / TOOLCHAIN_CORE).write_bytes(wrong_identity)
        write_toolchain_manifest(
            cwd,
            compiler_bytes=candidate_bytes,
            core_bytes=wrong_identity,
            core_name="core_alpha",
        )
        (cwd / TOOLCHAIN_STAMP).unlink(missing_ok=True)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-core-identity",
            toolchain_command(candidate_name, core_library=TOOLCHAIN_CORE),
            [TOOLCHAIN_STAMP],
            expect_success=False,
        )

        source = b"package Bosatsu/Prog\n\nmain = 1\n"
        (cwd / TOOLCHAIN_SOURCE).parent.mkdir(parents=True, exist_ok=True)
        (cwd / TOOLCHAIN_SOURCE).write_bytes(source)
        write_toolchain_manifest(
            cwd,
            compiler_bytes=candidate_bytes,
            core_sources={"Bosatsu/Prog": source},
        )
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-core-source",
            toolchain_command(candidate_name, core_sources=[TOOLCHAIN_SOURCE]),
            [TOOLCHAIN_STAMP],
        )

        second_source = b"package Example/Two\n\nvalue = 2\n"
        (cwd / TOOLCHAIN_SECOND_SOURCE).write_bytes(second_source)
        write_toolchain_manifest(
            cwd,
            compiler_bytes=candidate_bytes,
            core_sources={"Bosatsu/Prog": source, "Example/Two": second_source},
        )
        for source_path in (TOOLCHAIN_SOURCE, TOOLCHAIN_SECOND_SOURCE):
            reject_input_alias(
                java,
                candidate_name,
                cwd,
                "toolchain-source-alias-" + Path(source_path).stem,
                toolchain_command(
                    candidate_name,
                    core_sources=[TOOLCHAIN_SOURCE, TOOLCHAIN_SECOND_SOURCE],
                    out=source_path,
                ),
                [
                    TOOLCHAIN_MANIFEST,
                    candidate_name.as_posix(),
                    TOOLCHAIN_SOURCE,
                    TOOLCHAIN_SECOND_SOURCE,
                ],
            )

        changed_source = b"package Bosatsu/Prog\n\nmain = 2\n"
        (cwd / TOOLCHAIN_SOURCE).write_bytes(changed_source)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-modified-core-source",
            toolchain_command(candidate_name, core_sources=[TOOLCHAIN_SOURCE]),
            [TOOLCHAIN_STAMP],
            expect_success=False,
        )
        wrong_package = b"package Bosatsu/Changed\n\nmain = 1\n"
        (cwd / TOOLCHAIN_SOURCE).write_bytes(wrong_package)
        (cwd / TOOLCHAIN_STAMP).unlink(missing_ok=True)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-unlisted-core-source",
            toolchain_command(candidate_name, core_sources=[TOOLCHAIN_SOURCE]),
            [TOOLCHAIN_STAMP],
            expect_success=False,
        )

        runtime = runtime_archive_fixture()
        (cwd / TOOLCHAIN_RUNTIME).parent.mkdir(parents=True, exist_ok=True)
        (cwd / TOOLCHAIN_RUNTIME).write_bytes(runtime)
        write_toolchain_manifest(cwd, compiler_bytes=candidate_bytes, runtime_bytes=runtime)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-native-runtime",
            toolchain_command(candidate_name, runtime_archive=TOOLCHAIN_RUNTIME),
            [TOOLCHAIN_STAMP],
        )
        reject_input_alias(
            java,
            candidate_name,
            cwd,
            "toolchain-runtime-alias",
            toolchain_command(candidate_name, runtime_archive=TOOLCHAIN_RUNTIME, out=TOOLCHAIN_RUNTIME),
            [TOOLCHAIN_MANIFEST, candidate_name.as_posix(), TOOLCHAIN_RUNTIME],
        )

        changed_runtime = runtime_archive_fixture() + b"independently hashed substitute"
        (cwd / TOOLCHAIN_RUNTIME).write_bytes(changed_runtime)
        (cwd / TOOLCHAIN_STAMP).unlink(missing_ok=True)
        compare_command(
            java,
            candidate_name,
            cwd,
            persistent,
            "toolchain-substituted-runtime",
            toolchain_command(candidate_name, runtime_archive=TOOLCHAIN_RUNTIME),
            [TOOLCHAIN_STAMP],
            expect_success=False,
        )

        altered_name = Path("substituted compiler 雪.jar")
        shutil.copyfile(cwd / candidate_name, cwd / altered_name)
        with zipfile.ZipFile(cwd / altered_name, mode="a") as jar_file:
            jar_file.writestr("toolchain-fixture-marker.txt", b"different candidate bytes\n")
        (cwd / TOOLCHAIN_STAMP).unlink(missing_ok=True)
        with PersistentWorker(java, altered_name, cwd) as altered_worker:
            compare_command(
                java,
                altered_name,
                cwd,
                altered_worker,
                "toolchain-substituted-compiler",
                toolchain_command(altered_name),
                [TOOLCHAIN_STAMP],
                expect_success=False,
            )


def write_fixture(cwd: Path) -> None:
    (cwd / SOURCE).parent.mkdir(parents=True, exist_ok=True)
    (cwd / SOURCE).write_text(
        'package Demo/Suite\nchecks = Assertion(True, "candidate 雪")\n', encoding="utf-8"
    )
    (cwd / ROOT_GRAPH).parent.mkdir(parents=True, exist_ok=True)
    graph = {
        "schema_version": 1,
        "kind": "group",
        "label": "//demo:suite",
        "members": [{"package": "Demo/Suite", "source": SOURCE}],
        "deps": [],
    }
    (cwd / ROOT_GRAPH).write_text(json.dumps(graph), encoding="utf-8")
    runtime_path = cwd / RUNTIME
    runtime_path.parent.mkdir(parents=True, exist_ok=True)
    runtime = {
        "schema_version": 1,
        "kind": "local",
        "packages": [BUNDLE],
        "externals": [],
    }
    runtime_path.write_text(json.dumps(runtime), encoding="utf-8")


def compile_command() -> list[str]:
    return ["compile-packages", "--src", SOURCE, "--packages-out", BUNDLE, "--sig-out", SIGNATURE]


def check_registry_rejections(
    java: str, jar: Path, cwd: Path, persistent: PersistentWorker
) -> None:
    for index, operation in enumerate(("check", "fetch", "transpile", "publish-artifacts")):
        params = cwd / "parameter files 雪" / f"reject-{operation}.params"
        params.parent.mkdir(parents=True, exist_ok=True)
        params.write_text(operation + "\n", encoding="utf-8")
        before = workspace_snapshot(cwd)
        one_shot = invoke(
            java,
            jar,
            cwd,
            "tool",
            "bazel-worker",
            "@" + params.relative_to(cwd).as_posix(),
        )
        expected = f"unsupported bazel worker operation: {operation}\n"
        if one_shot.returncode == 0 or one_shot.stdout or one_shot.stderr.decode("utf-8") != expected:
            raise AssertionError(f"one-shot registry rejected {operation} unexpectedly: {one_shot!r}")
        response = persistent.request({"arguments": [operation], "requestId": 100 + index})
        if response["exitCode"] != one_shot.returncode or response["output"] != expected:
            raise AssertionError(f"persistent registry disagrees for {operation}: {response!r}")
        if workspace_snapshot(cwd) != before:
            raise AssertionError(f"registry rejection for {operation} changed workspace files")
        assert_no_scratch(cwd, f"registry rejection for {operation}")

    empty = persistent.request({"arguments": [], "requestId": 104})
    if empty["exitCode"] == 0 or empty["output"] != "expected a bazel worker operation\n":
        raise AssertionError(f"persistent worker accepted an empty command: {empty!r}")


def check_escaped_json_request(
    java: str, jar: Path, cwd: Path, persistent: PersistentWorker
) -> None:
    output = "generated files 雪/escaped/slash headers.json"
    command = ["headers", "--src", SOURCE, "--out", output]
    (cwd / output).parent.mkdir(parents=True, exist_ok=True)
    params = cwd / "parameter files 雪" / "escaped JSON params.params"
    params.parent.mkdir(parents=True, exist_ok=True)
    params.write_text("\n".join(command) + "\n", encoding="utf-8")

    direct = invoke(java, jar, cwd, "tool", *command)
    if direct.returncode != 0:
        raise AssertionError(f"direct escaped-path headers failed: {direct.stderr!r}")
    expected = output_bytes(cwd, [output])
    params_result = invoke(
        java, jar, cwd, "tool", "bazel-worker", "@" + params.relative_to(cwd).as_posix()
    )
    check_result("escaped JSON @params", direct, params_result)
    if output_bytes(cwd, [output]) != expected:
        raise AssertionError("escaped JSON @params output differs from direct execution")
    assert_no_scratch(cwd, "escaped JSON @params")

    payload = json.dumps(
        {
            "arguments": command,
            "requestId": 72,
            "inputs": [{"path": SOURCE, "digest": ""}],
            "unknown": {"nested": "escaped/slash"},
        },
        ensure_ascii=False,
        separators=(",", ":"),
    )
    payload = payload.replace("/", r"\/")
    payload = payload.replace('"headers"', r'"\u0068eaders"', 1)
    if r"\/" not in payload or r"\u0068" not in payload:
        raise AssertionError(f"escaped JSON fixture is missing its wire escapes: {payload!r}")
    (cwd / output).unlink()
    response = persistent.request_raw((payload + "\n").encode("utf-8"), 72)
    if response["exitCode"] != direct.returncode or response["output"] != (
        direct.stdout + direct.stderr
    ).decode("utf-8", errors="strict"):
        raise AssertionError(f"escaped JSON request differs from direct execution: {response!r}")
    if output_bytes(cwd, [output]) != expected:
        raise AssertionError("escaped JSON request output differs from direct and @params")
    assert_no_scratch(cwd, "escaped JSON request")


def test_render_json(java: str, jar: Path, work: Path) -> None:
    """Compares rendering and failed publication on all file command routes."""
    cwd = work / "render JSON 雪"
    cwd.mkdir()
    source = "Config 雪.bosatsu"
    bundle = "Config 雪.bosatsu_package"
    args = "argument 雪.json"
    out = "result 雪.json"
    (cwd / source).write_text(
        'package Demo/Config\nexport base, transform\n'
        'base = range(2024)\n'
        'def transform(i: Int) -> Int: i.add(1)\n',
        encoding="utf-8",
    )
    (cwd / "deps.json").write_text('{"schema_version":1,"libraries":[]}', encoding="utf-8")
    (cwd / "graph.json").write_text(json.dumps({
        "schema_version": 2, "kind": "mixed", "packages": [bundle],
        "dependency_context": "deps.json", "scope_maps": [], "externals": [],
    }), encoding="utf-8")
    compile_result = invoke(
        java, jar, cwd, "tool", "compile-packages", "--src", source,
        "--packages-out", bundle, "--sig-out", "Config.bosatsig",
    )
    if compile_result.returncode:
        raise AssertionError(compile_result.stderr.decode("utf-8"))
    render = ["render-json", "--manifest", "graph.json", "--root-bundle", bundle, "--out", out]
    with PersistentWorker(java, jar, cwd) as persistent:
        compare_command(java, jar, cwd, persistent, "render-value",
                        render + ["--main", "Demo/Config::base"], [out])
        written = (cwd / out).read_bytes()
        if json.loads(written) != list(range(2024)):
            raise AssertionError("large JSON value was not rendered")
        cli = invoke(java, jar, cwd, "tool", "json", "write", "--input", source,
                     "--main", "Demo/Config::base", "--output", "cli.json")
        if cli.returncode or (cwd / "cli.json").read_bytes() != written:
            raise AssertionError(f"render-json and json write disagree: {cli.stderr!r}")
        transform = render + ["--main", "Demo/Config::transform", "--json-arg", args]
        for text, expected in [("10", 11), ("{", None), ("25", 26)]:
            (cwd / args).write_text(text, encoding="utf-8")
            compare_command(java, jar, cwd, persistent, f"render-arg-{len(text)}-{expected}",
                            transform, [out], expect_success=expected is not None)
            if expected is None:
                if (cwd / out).read_bytes() != written:
                    raise AssertionError("failed rendering modified the previous output")
            else:
                written = (cwd / out).read_bytes()
                if json.loads(written) != expected:
                    raise AssertionError("render-json returned a stale or invalid transform")
        alias = [args if option == out else option for option in transform]
        compare_command(java, jar, cwd, persistent, "render-aliased-output",
                        alias, [args], expect_success=False)
    print("ok: direct, @params and warm render-json agree and preserve outputs on failure")


def test_emit_bundle(java: str, jar: Path, work: Path) -> None:
    """Compare direct, parameter file and warm JVM emission from compiled files alone."""
    cwd = work / "Matchless 雪"
    cwd.mkdir()
    source = "Task 雪.bosatsu"
    package = "Task 雪.bosatsu_package"
    output = "Task 雪.bundle.edn"
    (cwd / source).write_text(
        'package Demo/Task\nexport answer\nexternal def host(i: Int) -> Int\n'
        'answer = host(42)\ntest = Assertion(True, "task")\n', encoding="utf-8",
    )
    (cwd / "deps.json").write_text('{"schema_version":1,"libraries":[]}', encoding="utf-8")
    (cwd / "graph.json").write_text(json.dumps({
        "schema_version": 2, "kind": "mixed", "packages": [package],
        "dependency_context": "deps.json", "scope_maps": [], "externals": [],
    }), encoding="utf-8")
    emit = ["emit-bundle", "--manifest", "graph.json", "--root-bundle", package,
            "--output", output, "--main", "Demo/Task::answer"]
    with PersistentWorker(java, jar, cwd) as persistent:
        compare_command(java, jar, cwd, persistent, "bundle-compile", [
            "compile-packages", "--src", source, "--packages-out", package, "--sig-out", "task.bosatsig",
        ], [package, "task.bosatsig"])
        (cwd / source).unlink()
        compare_command(java, jar, cwd, persistent, "bundle-edn", emit, [output])
        written = (cwd / output).read_bytes()
        if b"[host 1]" not in written or b'(test "Demo/Task"' not in written:
            raise AssertionError(f"missing host external or test in {written!r}")
        compare_command(java, jar, cwd, persistent, "bundle-invalid",
                        emit + ["--main-type", "Missing::Task"], [output], expect_success=False)
        if (cwd / output).read_bytes() != written:
            raise AssertionError("failed bundle emission replaced a previous output")
        compare_command(java, jar, cwd, persistent, "bundle-json", emit + ["--no-tests", "--json"], [output])
        data = json.loads((cwd / output).read_bytes())
        if data["tests"]["$vec"] or data["mains"]["$vec"] != [
            ["main", {"$str": "Demo/Task"}, {"$str": "Demo/Task"}, "answer"]
        ]:
            raise AssertionError("warm bundle emission ignored the updated selectors")
    print("ok: direct, @params and warm emit-bundle agree and recover after failure")


def test_worker(java: str, jar: Path, work: Path) -> None:
    cwd = work / "candidate workspace"
    cwd.mkdir()
    write_fixture(cwd)
    (cwd / "generated files 雪").mkdir()

    with PersistentWorker(java, jar, cwd) as persistent:
        header_command = ["headers", "--src", SOURCE, "--out", "generated files 雪/headers.json"]
        headers_result = compare_command(
            java,
            jar,
            cwd,
            persistent,
            "headers",
            header_command,
            ["generated files 雪/headers.json"],
            request_fields={"unknown_worker_field": {"ignored": True}},
        )
        if headers_result["output"] != "":
            raise AssertionError("successful headers request returned action diagnostics")
        check_escaped_json_request(java, jar, cwd, persistent)

        digest_cases = (
            ("missing-input-digest", [{"path": SOURCE}]),
            ("empty-input-digest", [{"path": SOURCE, "digest": ""}]),
            (
                "repeated-opaque-digests",
                [
                    {"path": SOURCE, "digest": "AQID"},
                    {"path": SOURCE, "digest": "AQID"},
                ],
            ),
        )
        for name, inputs in digest_cases:
            compare_command(
                java,
                jar,
                cwd,
                persistent,
                name,
                ["headers", "--src", SOURCE, "--out", f"generated files 雪/{name}.json"],
                [f"generated files 雪/{name}.json"],
                request_fields={"inputs": inputs, "requestId": 0},
            )

        (cwd / SOURCE).write_text(
            'package Demo/Suite\nexport value\nvalue = 1\nchecks = Assertion(True, "candidate 雪")\n',
            encoding="utf-8",
        )
        compile_args = compile_command()
        initial_compile = compare_command(
            java,
            jar,
            cwd,
            persistent,
            "compile-initial",
            compile_args,
            [BUNDLE, SIGNATURE],
            line_ending="\r\n",
            request_fields={"requestId": 0, "inputs": [{"path": SOURCE, "digest": "AQID"}]},
        )
        if initial_compile["exitCode"] != 0:
            raise AssertionError("initial persistent compilation failed")
        initial_bundle = (cwd / BUNDLE).read_bytes()
        initial_signature = (cwd / SIGNATURE).read_bytes()

        (cwd / SOURCE).write_text(
            'package Demo/Suite\nexport value\nvalue = 2\nchecks = Assertion(True, "candidate 雪")\n',
            encoding="utf-8",
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "compile-body-edit",
            compile_args,
            [BUNDLE, SIGNATURE],
            request_fields={
                "requestId": 7,
                "inputs": [{"path": SOURCE, "digest": "AQID"}, {"path": SOURCE, "digest": "AQID"}],
            },
        )
        body_bundle = (cwd / BUNDLE).read_bytes()
        if body_bundle == initial_bundle:
            raise AssertionError("same-path body edit reused stale compiled package bytes")
        if (cwd / SIGNATURE).read_bytes() != initial_signature:
            raise AssertionError("private body edit unexpectedly changed exported signature bytes")

        (cwd / SOURCE).write_text(
            'package Demo/Suite\nexport value\nvalue = missing_name\nchecks = Assertion(True, "candidate 雪")\n',
            encoding="utf-8",
        )
        bad_type = compare_command(
            java,
            jar,
            cwd,
            persistent,
            "compile-type-error",
            compile_args,
            [BUNDLE, SIGNATURE],
            expect_success=False,
            request_fields={"requestId": 8, "inputs": [{"path": SOURCE, "digest": "AQID"}], "verbosity": 1},
        )
        if "unknown name" not in str(bad_type["output"]).lower() or "\n" not in str(bad_type["output"]):
            raise AssertionError(f"type error did not retain its multiline diagnostic: {bad_type!r}")
        if (cwd / BUNDLE).read_bytes() != body_bundle:
            raise AssertionError("failed same-path compile published stale or partial package bytes")

        (cwd / SOURCE).write_text(
            'package Demo/Suite\nexport value\nvalue = "updated type"\nchecks = Assertion(True, "candidate 雪")\n',
            encoding="utf-8",
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "compile-type-edit-recovery",
            compile_args,
            [BUNDLE, SIGNATURE],
            request_fields={"requestId": 8, "inputs": [{"path": SOURCE, "digest": "AQID"}]},
        )
        type_bundle = (cwd / BUNDLE).read_bytes()
        type_signature = (cwd / SIGNATURE).read_bytes()
        if type_bundle == body_bundle or type_signature == initial_signature:
            raise AssertionError("same-path type edit did not recompute implementation and signature bytes")

        literal_source = "@literal source 雪.bosatsu"
        (cwd / literal_source).write_text(
            "package Demo/Literal\nexport value\nvalue = 9\n", encoding="utf-8"
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "literal-at-argument",
            ["headers", "--src", literal_source, "--out", "generated files 雪/literal.json"],
            ["generated files 雪/literal.json"],
            request_fields={"requestId": 21},
        )

        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "validate-graph",
            ["validate-graph", "--root", ROOT_GRAPH, "--out", "generated files 雪/validated stamp"],
            ["generated files 雪/validated stamp"],
            final_newline=False,
            request_fields={"requestId": 29},
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "emit-c",
            ["emit-c", "--runtime-manifest", RUNTIME, "--test-packages", BUNDLE, "--out", "generated files 雪/test suite.c"],
            ["generated files 雪/test suite.c"],
            line_ending="\r\n",
            request_fields={"requestId": 30},
        )

        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "missing-source",
            ["headers", "--src", "missing input 雪.bosatsu", "--out", "generated files 雪/missing.json"],
            ["generated files 雪/missing.json"],
            expect_success=False,
            request_fields={"requestId": 31},
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "missing-graph",
            ["validate-graph", "--root", "missing graph 雪.json", "--out", "generated files 雪/missing stamp"],
            ["generated files 雪/missing stamp"],
            expect_success=False,
            request_fields={"requestId": 32},
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "missing-runtime",
            ["emit-c", "--runtime-manifest", "missing runtime 雪.json", "--test-packages", BUNDLE, "--out", "generated files 雪/missing.c"],
            ["generated files 雪/missing.c"],
            expect_success=False,
            request_fields={"requestId": 33},
        )
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "empty-argument",
            ["headers", "--src", "", "--out", "generated files 雪/empty-argument.json"],
            ["generated files 雪/empty-argument.json"],
            expect_success=False,
            request_fields={"requestId": 34},
        )

        for index, option in enumerate(("--cache_dir", "--cache-dir", "--no-cache")):
            compare_command(
                java,
                jar,
                cwd,
                persistent,
                f"invalid-inference-option-{index}",
                compile_args + [option, "cache"],
                [BUNDLE, SIGNATURE],
                expect_success=False,
                request_fields={"requestId": 40 + index},
            )

        check_registry_rejections(java, jar, cwd, persistent)

        before_sandbox = workspace_snapshot(cwd)
        sandbox = persistent.request(
            {
                "arguments": ["headers", "--src", SOURCE, "--out", "generated files 雪/sandbox.json"],
                "requestId": 50,
                "sandboxDir": "unsupported sandbox 雪",
            }
        )
        if sandbox["exitCode"] == 0 or "unsupported nonempty sandboxDir" not in str(sandbox["output"]):
            raise AssertionError(f"persistent worker did not reject sandboxDir: {sandbox!r}")
        if workspace_snapshot(cwd) != before_sandbox:
            raise AssertionError("sandboxDir rejection changed the workspace")
        assert_no_scratch(cwd, "sandboxDir rejection")

        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "ignored-cancel-before-action",
            ["headers", "--src", SOURCE, "--out", "generated files 雪/after-cancel.json"],
            ["generated files 雪/after-cancel.json"],
            request_fields={"requestId": 52},
            control_request={"requestId": 51, "cancel": True},
        )

        previous_signature = b"previous published signature"
        (cwd / SIGNATURE).write_bytes(previous_signature)
        (cwd / BUNDLE).unlink()
        (cwd / BUNDLE).mkdir()
        failed_publication = compare_command(
            java,
            jar,
            cwd,
            persistent,
            "multi-output-publication-failure",
            compile_args,
            [BUNDLE, SIGNATURE],
            expect_success=False,
            compare_diagnostics=False,
            request_fields={"requestId": 60},
        )
        if "expected a regular output file" not in str(failed_publication["output"]):
            raise AssertionError(f"publication failure lacks its useful diagnostic: {failed_publication!r}")
        if (cwd / SIGNATURE).read_bytes() != previous_signature or not (cwd / BUNDLE).is_dir():
            raise AssertionError("publication failure did not preserve prior signature and obstruction")

        (cwd / BUNDLE).rmdir()
        compare_command(
            java,
            jar,
            cwd,
            persistent,
            "multi-output-publication-retry",
            compile_args,
            [BUNDLE, SIGNATURE],
            request_fields={"requestId": 61},
        )
        check_startup_failures(java, jar, cwd)
        persistent_status, extra_stdout, stderr = persistent.finish()
        if persistent_status != 0 or extra_stdout or stderr:
            raise AssertionError(
                "persistent worker did not finish cleanly after EOF: "
                f"status={persistent_status}, stdout={extra_stdout!r}, stderr={stderr!r}"
            )

    check_transport_failures(java, jar, work)
    check_strict_interface_matrix(java, jar, work)


def check_transport_failures(java: str, jar: Path, work: Path) -> None:
    cwd = work / "transport workspace"
    cwd.mkdir()
    write_fixture(cwd)
    (cwd / "generated files 雪").mkdir()
    prior_output = cwd / "generated files 雪" / "prior output.json"
    prior_output.write_bytes(b"preserve prior output")

    with PersistentWorker(java, jar, cwd) as clean:
        status, stdout, stderr = clean.finish()
        if status != 0 or stdout or stderr:
            raise AssertionError(
                f"clean EOF failed: status={status}, stdout={stdout!r}, stderr={stderr!r}"
            )

    action = [
        "headers",
        "--src",
        SOURCE,
        "--out",
        "generated files 雪/malformed syntax output.json",
    ]
    invalid_operation = json.dumps(
        {"arguments": action, "requestId": 75}, ensure_ascii=False, separators=(",", ":")
    ).replace('"headers"', r'"\x68eaders"', 1)
    invalid_ignored_field = json.dumps(
        {"arguments": action, "requestId": 76}, ensure_ascii=False, separators=(",", ":")
    )[:-1] + r',"ignored":{"nested":"\x41"}}'
    failures = (
        ("malformed JSON", b'{"arguments":[}\n', "invalid worker JSON"),
        ("truncated frame", b'{"arguments":["headers"]}', "truncated worker request"),
        ("invalid UTF-8", b"\xc3(\n", "not valid UTF-8"),
        ("non-JSON escaped operation", (invalid_operation + "\n").encode("utf-8"), "invalid worker JSON"),
        ("invalid ignored nested string", (invalid_ignored_field + "\n").encode("utf-8"), "invalid worker JSON"),
    )
    for label, request, expected in failures:
        before = workspace_snapshot(cwd)
        with PersistentWorker(java, jar, cwd) as broken:
            broken.raw(request)
            status, stdout, stderr = broken.finish()
        message = stderr.decode("utf-8", errors="strict")
        if status == 0 or stdout or "bazel worker transport error" not in message or expected not in message:
            raise AssertionError(
                f"{label} did not retire the worker cleanly: "
                f"status={status}, stdout={stdout!r}, stderr={message!r}"
            )
        if workspace_snapshot(cwd) != before:
            raise AssertionError(f"{label} changed workspace files")
        assert_no_scratch(cwd, label)

    with PersistentWorker(java, jar, cwd) as restarted:
        compare_command(
            java,
            jar,
            cwd,
            restarted,
            "request-after-restart",
            ["headers", "--src", SOURCE, "--out", "generated files 雪/restarted.json"],
            ["generated files 雪/restarted.json"],
            request_fields={"requestId": 71},
        )
        status, stdout, stderr = restarted.finish()
        if status != 0 or stdout or stderr:
            raise AssertionError(
                f"restarted worker did not finish cleanly: status={status}, stdout={stdout!r}, stderr={stderr!r}"
            )


def starlark_strings(path: Path, name: str) -> tuple[str, ...]:
    """The one list of string literals that a Starlark file gives `name`."""
    found = re.findall(rf"\b{name} = (\[[^\]]*\])", path.read_text(encoding="utf-8"))
    if len(found) != 1:
        raise AssertionError(f"expected one `{name} = [...]` in {path}, found {len(found)}")
    return tuple(ast.literal_eval(found[0]))


def test_jvm_output(java: str, jar: Path, work: Path) -> None:
    """Checks that rules_bosatsu's launch flags keep the JVM's own text out of the responses."""
    # The flags every launch by the rules starts with, and those of the Bazel
    # harness's toolchain whose JVM logs a warning as it starts.
    rules_flags = starlark_strings(RULES / "private" / "actions.bzl", "_JVM_OUTPUT_TO_STDERR")
    noisy_flags = starlark_strings(RULES / "tests" / "noisy_jvm" / "BUILD.bazel", "jvm_flags")
    cwd = work / "JVM output workspace"
    cwd.mkdir()
    write_fixture(cwd)
    (cwd / "generated files 雪").mkdir()
    output = "generated files 雪/headers.json"
    request = json.dumps(
        {"arguments": ["headers", "--src", SOURCE, "--out", output], "requestId": 1},
        ensure_ascii=False,
    )

    def serve(jvm_args: tuple[str, ...]) -> tuple[bytes, bytes]:
        """Sends the request, then EOF, and returns all of the worker's stdout and stderr."""
        (cwd / output).unlink(missing_ok=True)
        with PersistentWorker(java, jar, cwd, jvm_args=jvm_args) as persistent:
            persistent.raw((request + "\n").encode("utf-8"))
            status, stdout, stderr = persistent.finish()
        if status != 0 or not (cwd / output).is_file():
            raise AssertionError(
                f"worker started with {jvm_args} did not serve the request: "
                f"status={status}, stdout={stdout!r}, stderr={stderr!r}"
            )
        return stdout, stderr

    # Left alone, the JVM writes the warning first on standard output, where
    # Bazel takes its `[` for the start of a response. A failure here means
    # this JVM does not put a warning there for these flags, so the check
    # below would not show that the rules' flags moved it.
    stdout, stderr = serve(noisy_flags)
    if not stdout.startswith(b"[") or JVM_WARNING not in stdout or stderr:
        raise AssertionError(
            f"{noisy_flags} did not make this JVM warn on stdout as it starts: "
            f"stdout={stdout!r}, stderr={stderr!r}"
        )

    stdout, stderr = serve(rules_flags + noisy_flags)
    lines = stdout.splitlines()
    response = json.loads(lines[0]) if len(lines) == 1 and lines[0].startswith(b"{") else None
    if not isinstance(response, dict) or response.get("requestId") != 1 or response.get("exitCode") != 0:
        raise AssertionError(f"worker stdout is not exactly one successful response: {stdout!r}")
    if JVM_WARNING not in stderr:
        raise AssertionError(f"the JVM's warning did not reach stderr: {stderr!r}")
    print("ok: rules_bosatsu's JVM flags send a start-up warning to stderr, not among the responses")


def test_bosatsuj(java: str, jar: Path, work: Path) -> None:
    repo = work / "bosatsuj fixture"
    # Mirror the sbt 2 output layout that bosatsuj searches:
    # target/out/jvm/scala-<version>/compiler-cli/bosatsu-cli-assembly-*.jar
    assembly_dir = repo / "target" / "out" / "jvm" / "scala-3" / "compiler-cli"
    assembly_dir.mkdir(parents=True)
    shutil.copyfile(jar, assembly_dir / jar.name)
    shutil.copyfile(ROOT / "bosatsuj", repo / "bosatsuj")
    (repo / "bosatsuj").chmod(0o755)

    cwd = work / "bosatsuj workspace"
    cwd.mkdir()
    write_fixture(cwd)
    output = "generated files 雪/launcher headers.json"
    (cwd / "generated files 雪").mkdir()
    direct = invoke(java, jar, cwd, "tool", "headers", "--src", SOURCE, "--out", output)
    direct_output = (cwd / output).read_bytes() if direct.returncode == 0 else b""
    (cwd / output).unlink(missing_ok=True)

    params = cwd / "parameter files 雪" / "launcher.params"
    params.parent.mkdir(parents=True, exist_ok=True)
    params.write_text("headers\n--src\n" + SOURCE + "\n--out\n" + output + "\n", encoding="utf-8")
    launched = subprocess.run(
        [str(repo / "bosatsuj"), "tool", "bazel-worker", "@parameter files 雪/launcher.params"],
        cwd=cwd,
        capture_output=True,
        check=False,
    )
    check_result("bosatsuj launcher", direct, launched)
    if launched.returncode != 0 or (cwd / output).read_bytes() != direct_output:
        raise AssertionError("bosatsuj did not execute the candidate jar with the worker arguments")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jar", type=Path, required=True)
    parser.add_argument("--inspection-fixtures", type=Path, required=True)
    args = parser.parse_args()
    jar = args.jar.resolve()
    if not jar.is_file():
        parser.error(f"candidate jar does not exist: {jar}")
    inspection_fixtures = args.inspection_fixtures.resolve()
    if not inspection_fixtures.is_dir():
        parser.error(
            f"prepared inspection fixtures do not exist: {inspection_fixtures}; run "
            "python3 scripts/prepare_inspect_library_fixtures.py --out-dir <directory>"
        )
    java = shutil.which("java")
    if java is None:
        raise RuntimeError("java is required")
    with tempfile.TemporaryDirectory(prefix="bosatsu-bazel-worker-") as tmp:
        work = Path(tmp)
        test_toolchain_verification(java, jar, work)
        test_worker(java, jar, work)
        test_jvm_output(java, jar, work)
        test_render_json(java, jar, work)
        test_emit_bundle(java, jar, work)
        test_bosatsuj(java, jar, work)
        test_library_inspection(java, jar, work, inspection_fixtures)
        test_scoped_worker(java, jar, work, inspection_fixtures)
        test_mixed_emit_worker(java, jar, work, inspection_fixtures)
        test_scoped_closure_worker(java, jar, work, inspection_fixtures)
        test_scoped_signature_chain(java, jar, work)
        test_scoped_signature_cycle(java, jar, work)
    print("candidate jar Bazel worker and library inspection acceptance passed")


if __name__ == "__main__":
    main()
