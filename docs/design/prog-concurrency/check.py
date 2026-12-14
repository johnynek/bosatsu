"""Check the Prog models with TLC 2.19 from TLA+ tools v1.7.4."""

from __future__ import annotations

import argparse
import hashlib
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory

HERE = Path(__file__).resolve().parent
JAR_SHA256 = "936a262061c914694dfd669a543be24573c45d5aa0ff20a8b96b23d01e050e88"
MODELS = ("ProgPair", "ProgJoins", "ProgCleanup", "ProgHandle", "ProgLoop")

# These edits only apply to disposable copies. A parsing failure or an
# arbitrary nonzero status must never pass a counterexample check.
MUTATIONS = (
    ("ProgPair", "prefer the callback drained first",
     "selected' = Earlier", "selected' = IF i = 0 THEN Earlier ELSE i",
     "Invariant ValidWait is violated"),
    ("ProgPair", "ignore a right-hand failure while the left is blocked",
     r'mode = "both" /\ selected \in Failed)' + '\n        THEN',
     r'mode = "both" /\ selected = 1 /\ selected \in Failed)' + '\n        THEN',
     "Invariant ProgressPossible is violated"),
    ("ProgJoins", "check only self-joins",
     "IF Reaches(j, i, {})", "IF i = j",
     "Invariant Acyclic is violated"),
    ("ProgJoins", "limit cycle detection to two hops",
     r"ELSE IF i \in seen THEN FALSE",
     r"ELSE IF i \in seen \/ (\E a, b \in seen : a # b) THEN FALSE",
     "Invariant Acyclic is violated"),
    ("ProgJoins", "signal a rejected cancel",
     r'UNCHANGED <<waiting, signals>>' + "\n     ELSE IF",
     r"waiting' = waiting /\ signals' = IF stop THEN signals \cup {j} ELSE signals" + "\n     ELSE IF",
     "Action property RejectIsAtomic is violated"),
    ("ProgCleanup", "lose a resource between acquisition and registration",
     's.pc = "armFile" ->', 's.pc = "armFile" /\\ Canceled -> Go("unwind")\n'
     '    [] s.pc = "armFile" /\\ ~Canceled ->',
     "Invariant CleanupOrder is violated"),
    ("ProgHandle", "wait for a silent peer before close",
     r"\/ Withdraw \/ Submit", r"\/ Submit",
     "Invariant ProgressPossible is violated"),
    ("ProgLoop", "remove the fallback for failed notifications",
     r"bell \/ more \/ (fault /\ mailbox # <<>>)", r"bell \/ more",
     "Temporal properties were violated"),
)


def check(jar: Path, model: str, mutation: list[str] | None, traces: bool) -> None:
    source = (HERE / (model + ".tla")).read_text()
    label = expected = None
    if mutation:
        label, before, after, expected = mutation
        if source.count(before) != 1:
            raise SystemExit(f"{model} needs an updated mutation for {label}")
        source = source.replace(before, after)
    with TemporaryDirectory(prefix="bosatsu-tlc-") as temp:
        (Path(temp) / (model + ".tla")).write_text(source)
        (Path(temp) / (model + ".cfg")).write_bytes((HERE / (model + ".cfg")).read_bytes())
        cmd = [
            "java", "-XX:+UseParallelGC", "-Xmx1g", "-cp", str(jar),
            "tlc2.TLC", "-workers", "1", "-fp", "0", model,
        ]
        run = subprocess.run(
            cmd, cwd=temp, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT
        )
    log = run.stdout
    if expected:
        if run.returncode and expected in log and "State 1:" in log:
            print(f"{model} caught '{label}' ({expected})", flush=True)
            if traces:
                print(log)
            return
    elif run.returncode == 0 and "Model checking completed. No error" in log:
        counts = re.search(
            r"^[0-9]+ states generated, [0-9]+ distinct states found, 0 states left on queue\.$",
            log,
            re.M,
        )
        if counts:
            print(f"{model} passed. {counts.group()}", flush=True)
            return
    print(log, file=sys.stderr)
    raise SystemExit(f"{model} failed" + (f" to detect '{label}' as expected" if mutation else ""))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("jar", type=Path, help="Path to the official v1.7.4 tla2tools.jar")
    parser.add_argument("--mutations", action="store_true", help="Check deliberately broken variants too")
    parser.add_argument("--traces", action="store_true", help="Show the expected counterexamples")
    args = parser.parse_args()
    jar = args.jar.resolve()
    if hashlib.sha256(jar.read_bytes()).hexdigest() != JAR_SHA256:
        raise SystemExit("Expected the TLA+ tools v1.7.4 jar. See README.md.")
    for model in MODELS:
        check(jar, model, None, False)
    if args.mutations or args.traces:
        for model, *mutation in MUTATIONS:
            check(jar, model, mutation, args.traces)


if __name__ == "__main__":
    main()
