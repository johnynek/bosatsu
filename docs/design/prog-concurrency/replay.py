"""Replay TLC observations against the Bosatsu definitions in the design."""

from pathlib import Path
import json
import re
import subprocess
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
DOC = HERE.parents[1] / "src/main/paradox/design-docs/prog_concurrency_design.md"
PROG = HERE.parents[2] / "test_workspace/Prog.bosatsu"
SHIPPED = HERE.parents[2] / "test_workspace/Bosatsu/Prog/Concurrent.bosatsu"
# Top-level declarations. Nested definitions stay inside their chunk.
DECLARATION = r"(?=^(?:struct |enum |def |external |# ))"


def outcome(tag, index, value):
    if tag == "error":
        return f"Errored({index})"
    if tag == "canceled":
        return "Canceled"
    if tag not in {"ok", "winner", "values", "outcomes", "skipped", "acquireError"}:
        raise ValueError(f"Unknown outcome {tag}")
    return f"Succeeded({value})"


def assertion(line):
    # Replay prints only tuples of fixed tags and small natural numbers.
    kind, mode, cut, first, lhs, rhs, events, result, errors = json.loads(
        line.replace("<<", "[").replace(">>", "]")
    )
    if kind == "pair":
        left, right = outcome(lhs, 1, 11), outcome(rhs, 2, 22)
        # both_outcomes cannot fail, so it takes no combiner.
        call = (f"both_outcomes(leaf(1, {left}), leaf(2, {right}))" if mode == "outcomes"
                else f"{mode}(leaf(1, {left}), leaf(2, {right}), combine)")
        value = {"winner": str(first * 11), "values": "(11, 22)",
                 "outcomes": f"({left}, {right})"}.get(result)
    elif kind == "scope" and mode in {"bracket", "fiber"}:
        value = "11"
        use = f"_ -> leaf(8, {outcome(lhs, 1, 11)})"
        if mode == "bracket":
            acquire = "Errored(1)" if lhs == "acquireError" else "Succeeded(())"
            release = f"_ -> leaf(9, {outcome(rhs, 2, '()')})"
            call = f"bracket(leaf(1, {acquire}), {use}, {release}, combine)"
        else:
            call = f"with_fiber(leaf(1, {outcome(rhs, 2, 22)}), {use}, combine)"
    else:
        raise ValueError(f"Unknown scenario {kind} {mode}")
    error = "".join(map(str, errors))
    expected = outcome(result, error, value)
    label = f"{mode} {cut} first={first} {lhs} {rhs} expects {events} {expected}"
    return (f'Assertion(execute({call}, Plan({first}, "{cut}")) matches '
            f'Step({events}, {expected}), "{label}")')


def check_boundary(cli, source):
    # The ownership argument relies on ordinary callers being unable to
    # reserve children, bypass checked waits or install their own masks.
    check = [cli, "tool", "check", "--input", PROG, "--input", source, "--color", "none"]
    subprocess.run(check, check=True)
    private = ("Owned", "start", "join_either", "request_cancel", "wait_fiber", "scoped")
    names = ", ".join(private)
    borrower = source.with_name("Borrower.bosatsu")
    borrower.write_text(
        "package Proposal/Borrower\n\n"
        f"from Bosatsu/Prog/Concurrent import {names}\nexport ({names})\n"
    )
    run = subprocess.run(check + ["--input", borrower], text=True,
                         stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if not run.returncode or any(f"does not have name {name}." not in run.stdout for name in private):
        print(run.stdout)
        raise SystemExit("Expected a private import error for each internal operation")
    print("Checked the proposed package and its private imports", flush=True)


def declarations(source):
    chunks = re.split(DECLARATION, source, flags=re.M)
    kept = [s.strip() for s in chunks if s.startswith(("struct ", "enum ", "def ", "external "))]
    exports = re.search(r"^export \((.*?)^\)", source, re.M | re.S)
    return kept + [" ".join(exports.group(1).split()).rstrip(",")]


def check_shipped(library):
    # The models and this replay check the guide's definitions. The shipped
    # package may add comments. Its declarations and exports must be the
    # checked ones, in the same order.
    if declarations(SHIPPED.read_text()) != declarations(library):
        raise SystemExit(f"{SHIPPED} differs from the definitions in {DOC}")
    print("Checked the shipped package against the guide", flush=True)


def replay(cli, observations, mutations):
    blocks = re.findall(r"^```bosatsu\n(.*?)^```", DOC.read_text(), re.M | re.S)
    if len(blocks) != 10:
        raise SystemExit("Update replay.py for the changed design examples")
    library = "\n".join(blocks[i] for i in (0, 2, 3, 6, 7, 8, 9))
    # Split only at top-level declarations. Keep nested definitions, including
    # run_pair's wait_for, settle and finish, verbatim.
    chunks = re.split(DECLARATION, library, flags=re.M)
    types = [s for s in chunks if s.startswith(("enum ", "struct ", "external type Fiber"))]
    types = ["struct Fiber[e: +*, a: +*](id: Int, out: Outcome[e, a])"
             if s.startswith("external type Fiber") else s for s in types]
    defs = [s for s in chunks if s.startswith("def ")]
    cases = [assertion(line) for line in sorted(observations)]
    fixture = (HERE / "Replay.bosatsu.in").read_text()
    code = (fixture.replace("# TYPES", "\n\n".join(types))
            .replace("# DEFINITIONS", "\n\n".join(defs))
            .replace("# CASES", ",\n  ".join(cases)))
    with TemporaryDirectory(prefix="bosatsu-replay-") as temp:
        source = Path(temp) / "Concurrent.bosatsu"
        source.write_text(library)
        check_boundary(cli, source)
        check_shipped(library)
        source.write_text(code)
        test = [cli, "tool", "test", "--input", source, "--test_package", "Proposal/Replay",
                "--color", "none"]
        count = len(cases) + 4  # Two public wait modes, uncancelable and cancel_when.
        run = subprocess.run(test, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        print(run.stdout)
        if run.returncode or f"{count} tests, {count} passed 0 failed" not in run.stdout:
            raise SystemExit("Concurrent replay failed or ran the wrong number of tests")
        print(f"Replayed {len(cases)} distinct TLC observations", flush=True)
        if mutations:
            source.write_text(code.replace("request_cancel(r)", "request_cancel(l)"))
            run = subprocess.run(test, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
            if (run.returncode == 0 or "race none first=" not in run.stdout
                    or not re.search(r"[1-9][0-9]* failed", run.stdout)):
                print(run.stdout)
                raise SystemExit("Replay failed to catch duplicate left signal")
            print("Replay caught 'signal the left child twice'", flush=True)
