#!/usr/bin/env python3
"""Build and run a native test executable from compiled package bundles.

This replaces `tool transpile ... c --test` for CI callers: the sources are
compiled with `tool compile-packages`, C is generated only from the compiled
bundles with `tool emit-c --test-packages`, and that C is compiled and linked
as a separate step using the runtime's cc_conf.json. Tests run for the --src
packages only; --dep-src packages form a separate dependency group whose tests
are excluded (what `transpile --filter` did). The executable's output is
passed through and its exit status becomes this script's.
"""
import argparse
import json
from pathlib import Path
import re
import subprocess
import sys


# `external def name...` or `external name: Type`, but not external struct/type.
EXTERNAL = r"^external\s+(?:def\s+)?(?!(?:struct|type)\b)([a-z_]\w*)"


def bosatsu_files(directory: Path) -> list[Path]:
    """The direct children that `--input_dir` selected."""
    return sorted(path for path in directory.glob("*.bosatsu") if path.is_file())


def externals(sources: list[Path]) -> list[dict[str, object]]:
    """Declare every external value in the sources as provided by the runtime,
    as transpile did; an unimplemented one still fails at link time."""
    result = []
    for source in sources:
        text = source.read_text(encoding="utf-8")
        package = re.search(r"^package\s+(\S+)", text, re.MULTILINE)
        names = sorted(set(re.findall(EXTERNAL, text, re.MULTILINE)))
        if package and names:
            result.append({"package": package.group(1), "symbols": names})
    return sorted(result, key=lambda entry: entry["package"])


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jar", type=Path, required=True)
    parser.add_argument("--cc-conf", type=Path, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--src", type=Path, action="append", default=[],
                        help="package whose tests run (repeatable)")
    parser.add_argument("--src-dir", type=Path, action="append", default=[],
                        help="every .bosatsu file directly in this directory is a --src")
    parser.add_argument("--dep-src", type=Path, action="append", default=[],
                        help="dependency package whose tests do not run (repeatable)")
    # Also accept transpile's spellings, so callers can share one flag array.
    parser.add_argument("--cc-flag", "--cc_flag", dest="cc_flag", action="append", default=[])
    parser.add_argument("--cc-lib", "--cc_lib", dest="cc_lib", action="append", default=[])
    parser.add_argument("--exe-name", default="test_exe")
    parser.add_argument("--java", default="java")
    parser.add_argument("--run-prefix", nargs=argparse.REMAINDER, default=[],
                        help="command and arguments prepended when running the executable")
    args = parser.parse_args()

    sources = [*(path for d in args.src_dir for path in bosatsu_files(d)), *args.src]
    if not sources:
        parser.error("give at least one --src or --src-dir")
    out = args.out_dir.resolve()
    out.mkdir(parents=True, exist_ok=True)

    def tool(*command: str | Path) -> None:
        subprocess.run([args.java, "-jar", args.jar, "tool", *command], check=True)

    def compile_group(name: str, group: list[Path], deps: list[Path]) -> Path:
        command: list[str | Path] = [
            "compile-packages", "--packages-out", out / f"{name}.pkg", "--sig-out", out / f"{name}.sig",
        ]
        for source in group:
            command += ["--src", source]
        for signature in deps:
            command += ["--direct-interface", signature]
        tool(*command)
        return out / f"{name}.pkg"

    bundles = []
    interfaces = []
    if args.dep_src:
        bundles.append(compile_group("deps", args.dep_src, []))
        interfaces.append(out / "deps.sig")
    tests = compile_group("tests", sources, interfaces)
    bundles.insert(0, tests)
    runtime = out / "runtime.json"
    runtime.write_text(json.dumps({
        "schema_version": 1, "kind": "local",
        "packages": [str(bundle) for bundle in bundles],
        "externals": externals([*sources, *args.dep_src]),
    }, indent=2))
    tool("emit-c", "--test-packages", tests, "--runtime-manifest", runtime, "--out", out / "test.c")

    cc = json.loads(args.cc_conf.read_text())
    exe = out / args.exe_name
    subprocess.run(
        [cc["cc_path"], *cc["flags"], *args.cc_flag, *cc["iflags"], out / "test.c",
         *cc["libs"], *(lib for lib in args.cc_lib if lib not in cc["libs"]), "-o", exe],
        check=True,
    )
    sys.stdout.flush()
    sys.exit(subprocess.run([*args.run_prefix, exe]).returncode)


if __name__ == "__main__":
    main()
