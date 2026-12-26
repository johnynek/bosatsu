"""Compare Bosatsu/Json compiled with both cursor modes and a native DOM parser."""

import argparse
import json
import random
import shlex
import statistics
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
VARIANTS = ("base", "cursor", "trim-base", "trim-cursor")


def corpus(directory):
    directory.mkdir(exist_ok=True, parents=True)
    records = [
        {"id": i, "active": i % 2 == 0, "label": f"row {i} €",
         "values": [None, -i, 1.25e-9]}
        for i in range(16)
    ]
    cases = {
        "deps": (ROOT / "c_runtime/deps.json").read_text(),
        "config": (ROOT / "test_workspace/core_alpha_conf.json").read_text(),
        "plan": (ROOT / "docs/code-plans/2334-scalawasiz3-failure.json").read_text(),
        "ascii": json.dumps("abcd" * 256),
        "escaped": json.dumps("x\n👋\t" * 60),
        "record": json.dumps(records[1], ensure_ascii=False, separators=(",", ":")),
        "records": json.dumps(records, ensure_ascii=False, separators=(",", ":")),
        "pretty": json.dumps(records, ensure_ascii=False, indent=2),
    }
    for n in (32, 128, 512):
        cases[f"ints-{n}"] = "[" + ",".join(str(i % 10) for i in range(n)) + "]"
    valid = [
        "null", " true ", "\r\n[false,{},[]]\t", "-0", "-1.25E+12",
        "123456789012345678901234567890", '"Infinity"', '"NaN"',
        r'{"a":1,"a":2,"b":"\u0000\u00a9\uD83D\uDC4B"}',
        r'"\\\/\"\b\f\r\n\t"', "[" * 64 + "0" + "]" * 64,
    ]
    invalid = [
        "", " ", "t", "false!", "[1,]", '{"a":}', "[}", "1.", "01", "1e-",
        "null null", '"unfinished', '"\x00"', r'"\q"', r'"\u12x4"',
        r'"\uD83D"', r'"\uDC4B"', r'"\uD83D\u005A"', '{"a":1,}',
    ]
    rng = random.Random(42)

    def value(depth):
        if depth and rng.randrange(2):
            children = [value(depth - 1) for _ in range(rng.randrange(5))]
            if rng.randrange(2):
                return {f"k{i}": v for i, v in enumerate(children)}
            return children
        return rng.choice([None, False, True, rng.randrange(-10**20, 10**20),
                           rng.random(), '👋\x00é"\\\n', "", "abc"])

    valid.extend(json.dumps(value(4), ensure_ascii=i % 2 == 0) for i in range(100))
    for name, text in cases.items():
        json.loads(text)
        (directory / name).write_bytes(text.encode())
    checks = list(cases)
    for prefix, texts in (("ok", valid), ("bad", invalid)):
        for i, text in enumerate(texts):
            name = f"{prefix}-{i}"
            (directory / name).write_bytes(text.encode())
            checks.append(name)
    return list(cases), checks


def compile_all(out, reuse, sanitize):
    flags = shlex.split(subprocess.check_output(
        ["pkg-config", "--libs", "--cflags", "libuv", "bdw-gc"], text=True))
    if not reuse:
        for mode in ("base", "cursor"):
            subprocess.run([
                "sbt", "-Dsbt.supershell=false", f"-Dbosatsu.cursorSpike={str(mode == 'cursor').lower()}",
                f'coreJVM/Test/runMain dev.bosatsu.matchless.JsonCursorSpike "{ROOT}" "{out / mode}"'
            ], cwd=ROOT, check=True)
    original = (ROOT / "test_workspace/Bosatsu/Json.bosatsu").read_bytes()
    binaries = {}
    for variant in VARIANTS:
        mode = variant.split("-")[-1]
        form = "trim" if variant.startswith("trim-") else "original"
        directory = out / mode / form
        source = (directory / "Json.bosatsu").read_bytes()
        if source != (out / "base" / form / "Json.bosatsu").read_bytes():
            raise ValueError(f"mismatched parser sources for {form}")
        if form == "original" and source != original:
            raise ValueError("regenerate stale Bosatsu/Json sources")
        generated = (directory / "parser.c").read_text()
        if ("bsts_cursor_matches(" in generated) != (mode == "cursor"):
            raise ValueError(f"wrong cursor lowering in {variant}")
        binary = directory / ("bench-san" if sanitize else "bench")
        options = ["-fsanitize=undefined", "-fno-sanitize-recover=all"] if sanitize else []
        subprocess.run([
            "clang", "-std=gnu11", "-DGC_THREADS", "-O3", "-flto", *options,
            "-Ic_runtime", f"-I{directory}", "scripts/json_cursor_spike.c",
            "c_runtime/bosatsu_runtime.c",
            *(f"c_runtime/bosatsu_ext_Bosatsu_l_{name}.c"
              for name in ("Predef", "Num_l_Float64", "Lazy", "Eval")),
            *flags, "-o", binary
        ], cwd=ROOT, check=True)
        binaries[variant] = binary
    return binaries


def benchmark(out, binaries, cases, runs):
    # Use separate processes to avoid biasing the hand parser with a GC heap
    # that has just grown to accommodate the generated parser (or vice versa).
    order = [*VARIANTS, "hand"]
    results = []
    directory = out / "inputs"
    for i in range(runs):
        rotation = order[i % len(order):] + order[:i % len(order)]
        if (i // len(order)) % 2:
            rotation.reverse()
        row = {}
        for mode in rotation:
            exe = binaries["base"] if mode == "hand" else binaries[mode]
            output = subprocess.check_output(
                [exe, "hand" if mode == "hand" else "generated", *cases],
                cwd=directory, text=True)
            samples = {name: [] for name in cases}
            for line in output.splitlines():
                name, ns, allocated = line.split()
                samples[name].append((float(ns), float(allocated)))
            if any(len(times) != 5 for times in samples.values()):
                raise ValueError(f"incomplete native results for {mode}")
            row[mode] = samples
        results.append(row)
        print(f"Completed round {i + 1}/{runs}", flush=True)
    (out / "samples.json").write_text(json.dumps(results, indent=2))
    median = statistics.median
    for metric, unit in enumerate(("microseconds/parse", "GC KiB/parse")):
        print(unit, "bytes", *order, "cursor/base", "cursor/hand", "trim-cursor/hand")
        for name in cases:
            measurements = {
                mode: [median(x[metric] for x in row[mode][name]) for row in results]
                for mode in order
            }

            def ratio(a, b):
                return median(x / y for x, y in zip(measurements[a], measurements[b]))

            scale = 1000 if metric == 0 else 1024
            print(name, (directory / name).stat().st_size,
                  *(f"{median(measurements[m]) / scale:.3f}" for m in order),
                  f"{ratio('cursor', 'base'):.3f}", f"{ratio('cursor', 'hand'):.2f}",
                  f"{ratio('trim-cursor', 'hand'):.2f}")


if __name__ == "__main__":
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("out", type=Path)
    args.add_argument("--reuse", action="store_true", help="reuse generated C sources")
    args.add_argument("--runs", type=int, default=10)
    args.add_argument("--sanitize", action="store_true", help="check with UBSan and skip timing")
    opts = args.parse_args()
    if opts.runs < 1:
        args.error("--runs must be positive")
    output_dir = opts.out.resolve()
    timed, checks = corpus(output_dir / "inputs")
    parsers = compile_all(output_dir, opts.reuse, opts.sanitize)
    for variant, exe in parsers.items():
        subprocess.run([exe, "check", *checks], cwd=output_dir / "inputs", check=True)
        print(f"{variant} matched hand C on {len(checks)} inputs", flush=True)
    if not opts.sanitize:
        benchmark(output_dir, parsers, timed, opts.runs)
