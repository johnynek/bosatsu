#!/usr/bin/env python3
"""Write the detached toolchain manifest for one staged compiler/core/runtime tuple.

Run this only after the jar, the core library and the runtime archive are
final: every digest comes from the files given here, and the core's name and
version come from the library bytes, never from a file name or a config.
The manifest holds no digest of itself. Its SHA-256 is printed on stdout;
that value is the pin a consumer must check before trusting the manifest.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import tempfile


def read_varint(data: bytes, offset: int) -> tuple[int, int]:
    value = 0
    shift = 0
    while True:
        if offset >= len(data):
            raise ValueError("truncated protobuf varint")
        byte = data[offset]
        offset += 1
        value |= (byte & 0x7F) << shift
        if byte < 0x80:
            return value, offset
        shift += 7


def fields(data: bytes) -> list[tuple[int, int | bytes]]:
    """Top-level fields of one protobuf message: varint and length-delimited
    values are returned, fixed-width values are skipped."""
    result: list[tuple[int, int | bytes]] = []
    offset = 0
    while offset < len(data):
        key, offset = read_varint(data, offset)
        number, wire = key >> 3, key & 7
        if wire == 0:
            value, offset = read_varint(data, offset)
            result.append((number, value))
        elif wire == 2:
            size, offset = read_varint(data, offset)
            if offset + size > len(data):
                raise ValueError("truncated protobuf field")
            result.append((number, data[offset:offset + size]))
            offset += size
        elif wire == 1:
            offset += 8
        elif wire == 5:
            offset += 4
        else:
            raise ValueError(f"unsupported protobuf wire type {wire}")
    if offset != len(data):
        raise ValueError("truncated protobuf message")
    return result


def last(message: list[tuple[int, int | bytes]], number: int, default):
    values = [value for field, value in message if field == number]
    return values[-1] if values else default


def core_identity(library: bytes) -> tuple[str, str]:
    """Name and rendered version of a TypedAst `Library`, as the compiler's
    `Version.render` writes them: Library.name = 1, Library.descriptor = 5,
    LibDescriptor.version = 1, Version = (major, minor, patch, pre_release, build)."""
    top = fields(library)
    name = last(top, 1, b"").decode("utf-8")
    descriptor = last(top, 5, None)
    version = None if descriptor is None else last(fields(descriptor), 1, None)
    if not name or version is None:
        raise ValueError("core library has no name or no version")
    parts = fields(version)
    rendered = ".".join(str(last(parts, number, 0)) for number in (1, 2, 3))
    pre_release = last(parts, 4, b"").decode("utf-8")
    build = last(parts, 5, b"").decode("utf-8")
    if pre_release:
        rendered += "-" + pre_release
    if build:
        rendered += "+" + build
    return name, rendered


def package_name(source: bytes, path: Path) -> str:
    # The verifier parses the real header; this only names the manifest entry,
    # so a wrong guess here fails qualification rather than passing silently.
    match = re.search(rb"^package\s+(\S+)", source, re.MULTILINE)
    if match is None:
        raise ValueError(f"no package header in {path}")
    return match.group(1).decode("utf-8")


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler-jar", type=Path, required=True)
    parser.add_argument("--core-library", type=Path, required=True)
    parser.add_argument("--runtime-archive", type=Path, required=True)
    parser.add_argument("--core-source", type=Path, action="append", default=[],
                        help="supported source replacement for a core package (repeatable)")
    parser.add_argument("--uri-base", required=True,
                        help="prefix of the published file names, e.g. a release download URL")
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()

    inputs = [args.compiler_jar, args.core_library, args.runtime_archive, *args.core_source]
    out = args.out.resolve()
    if any(path.resolve() == out for path in inputs):
        raise SystemExit("the manifest output must not be one of its inputs")

    # Read each file once, so a name and its digest come from the same bytes.
    core = args.core_library.read_bytes()
    library_name, version = core_identity(core)
    sources: dict[str, str] = {}
    for path in args.core_source:
        data = path.read_bytes()
        name = package_name(data, path)
        if name in sources:
            raise SystemExit(f"duplicate core source provider for {name}")
        sources[name] = sha256(data)

    def artifact(path: Path, digest: str) -> dict[str, str]:
        return {"uri": args.uri_base + path.name, "sha256": digest}

    manifest = {
        "schema_version": 1,
        "compiler": artifact(args.compiler_jar, sha256(args.compiler_jar.read_bytes())),
        "core": {
            "library_name": library_name,
            "version": version,
            **artifact(args.core_library, sha256(core)),
        },
        "c_runtime": artifact(args.runtime_archive, sha256(args.runtime_archive.read_bytes())),
        "core_sources": dict(sorted(sources.items())) or None,
    }
    content = (json.dumps(manifest, indent=2, sort_keys=True) + "\n").encode("utf-8")
    # Publish atomically: a failure leaves any earlier manifest in place.
    out.parent.mkdir(parents=True, exist_ok=True)
    fd, staged = tempfile.mkstemp(prefix=".manifest-", dir=out.parent)
    try:
        with os.fdopen(fd, "wb") as handle:
            handle.write(content)
        os.replace(staged, out)
    except BaseException:
        Path(staged).unlink(missing_ok=True)
        raise
    print(sha256(content))


if __name__ == "__main__":
    main()
