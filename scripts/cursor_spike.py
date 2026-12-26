"""Generate and check the baseline and cursor spike on identical compiler input."""

import argparse
import itertools
from pathlib import Path
import runpy
import shlex
import statistics
import sys
import subprocess
import timeit

ROOT = Path(__file__).resolve().parents[1]


def check_python(module, spike):
    prefix, suffix, contains, split, segment, overlap, lists, between, unicode_guard, headtail, one = module["main"]
    inputs = ["http://x", "foo", "foo!", "👋=a=b", "👋👋👋!", "👋👋?!",
              "pxaaa👋ab", "p😀aa\0ab", "pab", "paab", "paaab", "paaaaab"]
    for length in range(5):
        inputs.extend(map("".join, itertools.product("pab!=👋\0", repeat=length)))
    for s in inputs:
        xs = (0,)
        for c in reversed(s):
            xs = (1, c, xs)
        assert headtail(s) == (s[:1] or "?", s[1:]), s
        assert bool(one(s)) == (s == "👋"), s
        assert bool(prefix(s)) == s.startswith("http://"), s
        assert bool(suffix(s)) == s.endswith("!"), s
        assert bool(contains(s)) == ("foo" in s), s
        assert split(s) == (tuple(s.split("=", 1)) if "=" in s else ("", "")), s
        assert bool(segment(s)) == bool(lists(xs)) == (
            s.startswith("p") and s.endswith("b") and "a" in s[1:-1]
        ), s
        assert bool(overlap(s)) == s.endswith("aa"), s
        assert bool(unicode_guard(s)) == s.endswith("👋👋!"), s
        first = s.find("aa", 1, len(s) - 2)
        assert between(s) == (
            s[first + 2:-2] if s.startswith("p") and s.endswith("ab") and first >= 0 else "#"
        ), s
    print(f"Python checks passed on {len(inputs)} inputs")
    for name, fn in (("prefix", prefix), ("suffix", suffix), ("contains", contains),
                     ("split", split), ("segment", segment), ("segment_hit", segment),
                     ("listsegment", lists), ("headtail", headtail), ("one", one), ("one_miss", one)):
        sizes = {"segment": [64, 128, 256], "one": [1], "one_miss": [2]}
        for size in sizes.get(name, [256]):
            s = {"one": "👋", "one_miss": "👋a"}.get(name, "p" + "a" * size)
            if name == "headtail":
                s = "👋" + s
            if name == "split":
                s = s[:size // 2] + "=" + s[size // 2 + 1:]
            if name in ("segment_hit", "listsegment"):
                s += "b"
            if name == "listsegment":
                xs = (0,)
                for char in reversed(s):
                    xs = (1, char, xs)
                s = xs
            n = 500 if name == "listsegment" or (name == "segment" and not spike) else 50000
            samples = timeit.repeat("fn(s)", globals={"fn": fn, "s": s}, number=n, repeat=6)
            print(f"Python {name} {size} {1e9 * statistics.median(samples[1:]) / n:.1f} ns/op")


def compile_native(directory, flags, source, name):
    exe = directory / name
    subprocess.run(["clang", "-std=gnu11", "-DGC_THREADS", "-O3", "-flto",
                    "-Ic_runtime", f"-I{directory}", source,
                    "c_runtime/bosatsu_runtime.c", "c_runtime/bosatsu_ext_Bosatsu_l_Predef.c",
                    *flags, "-o", str(exe)], cwd=ROOT, check=True)
    return str(exe)


def check_laws(directory, flags, spike):
    assert ("bsts_cursor_find(" in (directory / "laws.c").read_text()) == spike
    # Each run imports the Predef compiled in the corresponding mode.
    sys.path.insert(0, str(directory))
    try:
        groups = runpy.run_path(str(directory / "laws.py"))["main"]
    finally:
        sys.path.pop(0)
        sys.modules.pop("Bosatsu.Predef", None)
    assert len(groups) == 2
    counts = []
    for form, xs in zip(("String", "List[Char]"), groups):
        i = 0
        while xs[0]:
            _, (predicate, arg), xs = xs
            assert predicate(arg), (form, i, arg)
            i += 1
        counts.append(i)
    assert counts[0] and counts[0] == counts[1]
    print(f"Python equivalence checks passed on {counts[0]} pairs")
    exe = compile_native(directory, flags, "scripts/cursor_laws.c", "laws")
    subprocess.run([exe], check=True)


def compare_native(exe, spike, runs):
    command = [exe] + (["cursor"] if spike else [])
    if runs == 1:
        subprocess.run(command, check=True)
        return

    results = {}
    for _ in range(runs):
        output = subprocess.check_output(command, text=True)
        for line in output.splitlines():
            if "ns/op" in line:
                _, name, size, gen, _, _, ref, _, gap = line.split()
                results.setdefault((name, size), []).append(
                    (float(gen), float(ref), float(gap.rstrip("%"))))
    assert results
    print(f"C checks passed in {runs} processes. Median timings and paired differences")
    for (name, size), rows in results.items():
        assert len(rows) == runs
        gen, ref, gap = map(statistics.median, zip(*rows))
        print(f"C {name} {size} {gen:.2f} ns/op hand {ref:.2f} ns/op {gap:+.1f}%")


def run(directory, spike, generate, native_runs):
    directory = directory.resolve()
    directory.mkdir(exist_ok=True, parents=True)
    if generate:
        subprocess.run(["sbt", "-Dsbt.supershell=false",
                        f"-Dbosatsu.cursorSpike={str(spike).lower()}",
                        f'coreJVM/Test/runMain dev.bosatsu.matchless.CursorSpike "{directory}"'],
                       cwd=ROOT, check=True)
    c = (directory / "probe.c").read_text()
    if spike:
        body = c.split("static BValue bsts_glob_CursorProbe_l_prefix(", 1)[1]
        assert "bsts_cursor_matches(" in body
        assert "bsts_cursor_next(" in body and "bsts_cursor_end(" not in body
        edn = (directory / "probe.edn").read_text()
        for form in ("find? :prefix", "find? :suffix", "find? :anywhere",
                     "next? :advance", "next? :require-end", "slice"):
            assert "(str/" + form + " " in edn, form
        assert "cursor/=" not in edn and "(str/end " not in edn
        assert "Bosatsu.Compiler.StringCursor" not in edn
        assert "partition__String" not in body
        py = (directory / "probe.py").read_text()
        assert "_BosatsuInt64" not in py and ".partition(" not in py
        assert "uncons__String" not in py
        assert " in " in py.split("def contains(", 1)[1].split("def split(", 1)[0]
        for name in ("prefix", "suffix", "contains", "split", "segment", "between", "overlap", "unicode", "one"):
            function = c.split(f"static BValue bsts_glob_CursorProbe_l_{name}(", 1)[1].split("\n}", 1)[0]
            assert "while (" not in function, name
            if name in ("prefix", "suffix", "contains", "segment", "one"):
                assert "substring" not in function and "alloc_" not in function, name
            if name in ("prefix", "suffix", "contains", "segment", "between", "overlap", "unicode"):
                assert function.count("bsts_cursor_matches(") == 1, name
                assert "bsts_cursor_find(" not in function, name
            if name == "one":
                assert "bsts_string_equals(" in function and "bsts_cursor_next(" not in function
                assert "bsts_option_some" not in function
            if name == "split":
                assert function.count("bsts_cursor_matches(") == 1 and "substring" not in function
        headtail = c.split("static BValue bsts_glob_CursorProbe_l_headtail(", 1)[1].split("\n}", 1)[0]
        assert headtail.count("bsts_cursor_next(") == 1 and "substring" not in headtail
        assert "bsts_cursor_" not in c.split("static BValue bsts_glob_CursorProbe_l_listsegment(", 1)[1].split("\n}", 1)[0]
    else:
        assert "bsts_cursor_" not in c
    check_python(runpy.run_path(str(directory / "probe.py")), spike)
    flags = shlex.split(subprocess.check_output(
        ["pkg-config", "--libs", "--cflags", "libuv", "bdw-gc"], text=True))
    check_laws(directory, flags, spike)
    exe = compile_native(directory, flags, "scripts/cursor_spike.c", "bench")
    compare_native(exe, spike, native_runs)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("out", type=Path)
    parser.add_argument("--reuse", action="store_true", help="reuse generated probes and equivalence cases")
    parser.add_argument("--only", choices=["base", "cursor"])
    parser.add_argument("--native-runs", type=int, default=1,
                        help="report medians from this many fresh C benchmark processes")
    args = parser.parse_args()
    if args.native_runs < 1:
        parser.error("--native-runs must be positive")
    for mode in ([args.only] if args.only else ["base", "cursor"]):
        print(mode, flush=True)
        run(args.out / mode, mode == "cursor", not args.reuse, args.native_runs)
