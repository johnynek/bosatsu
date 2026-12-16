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
OBSERVATIONS = {"ProgPair": 147, "ProgScope": 40}
MODELS = ("ProgPair", "ProgScope", "ProgJoins", "ProgCleanup", "ProgHandle", "ProgLoop", "ProgRoot", "ProgNativeWait",
          "ProgPool", "ProgOwned")

# These edits only apply to disposable copies. A parsing failure or an
# arbitrary nonzero status must never pass a counterexample check.
MUTATIONS = (
    ("ProgPair", "prefer the callback drained first",
     'THEN Earlier ELSE selected',
     r'THEN (IF notices = rest THEN Earlier ELSE (CHOOSE n \in notices \ rest : TRUE)[2]) ELSE selected',
     "Invariant ValidWait is violated"),
    ("ProgPair", "ignore a right-hand failure while the left is blocked",
     r'mode = "both" /\ selected \in Failed)' + '\n        THEN',
     r'mode = "both" /\ selected = 1 /\ selected \in Failed)' + '\n        THEN',
     "Invariant ProgressPossible is violated"),
    ("ProgPair", "let a stale notice resume a subsequent wait",
     r"IF parked /\ n[1] = parent", "IF parked",
     "Invariant ValidWait is violated"),
    ("ProgPair", "run the first child before owning the pair",
     r"events' = <<1>> /\ UNCHANGED child",
     r"""events' = <<1>> /\ child' = <<Blank("new"), Blank("absent")>>""",
     "Invariant ValidWait is violated"),
    ("ProgPair", "report a child failure from a canceled both_outcomes",
     'reported == IF mode = "outcomes" THEN {} ELSE Failed', "reported == Failed",
     "Invariant CorrectResult is violated"),
    ("ProgScope", "interrupt a nested masked scope",
     r'cut # "none" /\ ~masked', 'cut # "none"',
     "Invariant Handoff is violated"),
    ("ProgScope", "deliver a value despite a request at the handoff",
     'ELSE IF Interrupt THEN "canceled" ELSE "ok"', 'ELSE "ok"',
     "Invariant Handoff is violated"),
    ("ProgScope", "let cancellation hide a failure",
     """  /\\ result' = IF errors' # <<>> THEN "error"
               ELSE IF Interrupt THEN "canceled" ELSE "ok\"""",
     """  /\\ result' = IF Interrupt THEN "canceled"
               ELSE IF errors' # <<>> THEN "error" ELSE "ok\"""",
     "Invariant Handoff is violated"),
    ("ProgScope", "acquire despite a pending request",
     '  /\\ IF Interrupt\n     THEN Go("done") /\\ result\' = "canceled" /\\ UNCHANGED <<body, cleanup, events, errors>>\n     ELSE Continue("acquire")',
     '  /\\ Continue("acquire")',
     "Invariant Handoff is violated"),
    ("ProgJoins", "reject every wait",
     "IF Reaches(j, i, {})", "IF TRUE",
     "Rejected a valid wait"),
    ("ProgJoins", "drop the accepted cancel signal",
     "signals' = IF stop THEN", "signals' = IF FALSE THEN",
     "Wrong wait or signal"),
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
    ("ProgHandle", "accept readiness after close won",
     r'IF handle = "open" /\ read = "waiting"', 'IF read = "waiting"',
     "Action property RejectLateRead is violated"),
    ("ProgLoop", "fail to restart an idle loop",
     r"mailbox' = Tail(mailbox) /\ idle' = TRUE",
     r"mailbox' = Tail(mailbox) /\ UNCHANGED idle",
     "Invariant Conservation is violated"),
    ("ProgLoop", "lose a fault after the mailbox drains",
     r"bell \/ more \/ fault # reported", r"bell \/ more \/ (fault # reported /\ mailbox # <<>>)",
     "Deadlock reached"),
    ("ProgLoop", "remove the fallback for failed notifications",
     r"bell \/ more \/ fault # reported", r"bell \/ more",
     "Deadlock reached"),
    ("ProgRoot", "resume inside the suspension starter",
     r'phase = "ready" /\ frame # 0 /\ ~insideStart', r'phase = "ready" /\ frame # 0',
     "Invariant Continuation is violated"),
    ("ProgRoot", "let a stale native callback complete a newer wait",
     r'phase = "waiting" /\ frame = n', r'phase = "waiting"',
     "Invariant Continuation is violated"),
    ("ProgRoot", "treat a late wakeup as the new job's result",
     r'IF watchdog /\ published # 0', r'IF watchdog /\ (published # 0 \/ bell)',
     "Invariant Continuation is violated"),
    ("ProgRoot", "remove the root IO watchdog",
     r'IF fromPoll THEN bell ELSE watchdog /\ published # 0',
     r'IF fromPoll THEN bell ELSE FALSE',
     "Deadlock reached"),
    ("ProgRoot", "leave a delivered native request rooted",
     r"rooted' = rooted \ {frame}", "UNCHANGED rooted",
     "Invariant Ownership is violated"),
    ("ProgRoot", "close the channel before the last worker send",
     r'phase = "finished" /\ active = 0 /\ queued = 0', r'phase = "finished" /\ queued = 0',
     "Invariant Ownership is violated"),
    ("ProgNativeWait", "forget withdrawal after a partial write",
     r'IF withdrawnAt >= 0 \/ accepted = 3', 'IF accepted = 3',
     "Invariant WritePrefix is violated"),
    ("ProgNativeWait", "withdraw the other process waiter too",
     '[waiters EXCEPT ![i] = IF timeout THEN "timedout" ELSE "withdrawn"]',
     '[j \\in Waiters |-> IF waiters[j] = "pending" THEN (IF timeout THEN "timedout" ELSE "withdrawn") ELSE waiters[j]]',
     "Invariant IndependentWaits is violated"),
    ("ProgNativeWait", "publish child exit before returning its borrow",
     "exited' = TRUE /\\ borrowed' = FALSE", "exited' = TRUE /\\ UNCHANGED borrowed",
     "Invariant IndependentWaits is violated"),
    ("ProgPool", "leave waiting jobs behind a freed slot",
     "next == Admit(pending, cleared)",
     "next == <<pending, cleared>>",
     "Action property StrandedOnlyWithoutWorkers is violated"),
    ("ProgPool", "post to a worker that is still busy",
     r"LET free == {w \in Workers : Free(slot, w)}",
     r"""LET free == {w \in Workers : thread[w] # "dead"}""",
     "Invariant Conservation is violated"),
    ("ProgPool", "claim a slot before its job publishes",
     r"""slot[w] # 0 /\ (done[slot[w]] \/ thread[w] = "dead")""", "slot[w] # 0",
     "Invariant WorkerSafe is violated"),
    ("ProgPool", "resume a job canceled after posting with its value",
     'ELSE IF asked[j] THEN "canceled"', 'ELSE IF FALSE THEN "canceled"',
     "Invariant Once is violated"),
    ("ProgPool", "leave a withdrawn job in the queue",
     r"THEN /\ pending' = SelectSeq(pending, LAMBDA i : i # j)", r"THEN /\ UNCHANGED pending",
     "Invariant Conservation is violated"),
    ("ProgPool", "strand waiting jobs when the last worker is lost",
     "THEN Range(q) ELSE {}", "THEN {} ELSE {}",
     "Invariant Conservation is violated"),
    ("ProgPool", "stop admitting jobs once a compute job is lost",
     "next == Admit(pending, cleared)",
     "next == IF fault THEN <<pending, cleared>> ELSE Admit(pending, cleared)",
     "Action property StrandedOnlyWithoutWorkers is violated"),
    ("ProgPool", "report a lost compute job without failing the run",
     r"fault' = (fault \/ (faulting /\ (lost \/ stranded # {})))", "fault' = fault",
     "Invariant Faulted is violated"),
    ("ProgPool", "admit the newest waiting job first",
     "ELSE Admit(Tail(q), [s EXCEPT ![First(free)] = Head(q)])",
     "ELSE Admit(SubSeq(q, 1, Len(q) - 1), [s EXCEPT ![First(free)] = q[Len(q)]])",
     "Action property Fifo is violated"),
    ("ProgPool", "post a job without signaling its worker",
     r"/\ thread' = Signal(thread, {First(free)})", r"/\ UNCHANGED thread",
     "Invariant NoLostWakeup is violated"),
    ("ProgPool", "sleep without looking at the command count",
     r'''thread[w] = "awake" /\ cmd[w] = 0 /\ ~stop[w]''', r'''thread[w] = "awake" /\ ~stop[w]''',
     "Invariant NoLostWakeup is violated"),
    ("ProgPool", "tell a worker to stop without signaling it",
     r"/\ thread' = Signal(thread, {w})", r"/\ UNCHANGED thread",
     "Invariant NoLostWakeup is violated"),
    ("ProgPool", "close the shared socket once one worker is joined",
     r'phase = "stopping" /\ \A w \in Workers : joined[w]', r'phase = "stopping" /\ \E w \in Workers : joined[w]',
     "Invariant Ownership is violated"),
    ("ProgOwned", "own a handle only if a fiber receives it",
     r"/\ owned' = owned \cup {i} /\ clock' = clock + 1",
     r"/\ owned' = (IF received THEN owned \cup {i} ELSE owned) /\ clock' = clock + 1",
     "Invariant Registry is violated"),
    ("ProgOwned", "tear down while an open is in flight",
     r'/\ phase = "run" /\ \A i \in Handles : h[i].st # "opening"', r'/\ phase = "run"',
     "Invariant NothingLeft is violated"),
    ("ProgOwned", "close handles before the children are collected",
     r'phase = "children" /\ ~child.owned /\ phase', r'phase = "children" /\ phase',
     "Invariant ChildrenFirst is violated"),
    ("ProgOwned", "kill a child that has already exited",
     r'phase = "children" /\ child.st = "running" /\ child.kills = 0',
     r'phase = "children" /\ child.owned /\ child.kills = 0',
     "Action property KillsRunning is violated"),
    ("ProgOwned", "close the oldest handle first",
     r"\A j \in owned : h[j].stamp <= h[i].stamp", r"\A j \in owned : h[j].stamp >= h[i].stamp",
     "Invariant NewestFirst is violated"),
    ("ProgOwned", "stop teardown at the first failed close",
     r'phase = "handles" /\ owned = {} /\ phase', r'phase = "handles" /\ (owned = {} \/ fault) /\ phase',
     "Invariant NothingLeft is violated"),
    ("ProgOwned", "let teardown close a handle the program closed",
     "  /\\ owned' = owned \\ {i}\n  /\\ UNCHANGED <<bad, child, phase, torn, fault, clock>>",
     "  /\\ UNCHANGED <<bad, owned, child, phase, torn, fault, clock>>",
     "Invariant Registry is violated"),
    ("ProgOwned", "succeed although a teardown close failed",
     r"fault' = (fault \/ Newest \in bad)", "fault' = fault",
     "Invariant NothingLeft is violated"),
)


def check(jar: Path, model: str, mutation: list[str] | None, traces: bool,
          observations: set[str] | None = None) -> None:
    source = (HERE / (model + ".tla")).read_text()
    label = expected = None
    if mutation:
        label, before, after, expected = mutation
        if source.count(before) != 1:
            raise SystemExit(f"{model} needs an updated mutation for {label}")
        source = source.replace(before, after)
    with TemporaryDirectory(prefix="bosatsu-tlc-") as temp:
        (Path(temp) / (model + ".tla")).write_text(source)
        cfg = (HERE / (model + ".cfg")).read_text()
        export = observations is not None and model in OBSERVATIONS
        if export:
            cfg += "\nINVARIANT Replay\n"
        (Path(temp) / (model + ".cfg")).write_text(cfg)
        cmd = [
            "java", "-XX:+UseParallelGC", "-Xmx1g", "-cp", str(jar),
            "tlc2.TLC", "-workers", "1", "-fp", "0",
            *(["-userFile", "observations.txt"] if export else []), model,
        ]
        run = subprocess.run(
            cmd, cwd=temp, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT
        )
        if export and run.returncode == 0:
            rows = set((Path(temp) / "observations.txt").read_text().splitlines())
            if len(rows) != OBSERVATIONS[model]:
                raise SystemExit(f"{model} produced {len(rows)} distinct observations, "
                                 f"expected {OBSERVATIONS[model]}")
            observations.update(rows)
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
    parser.add_argument("--bosatsu", type=Path, help="Replay the library using this Bosatsu CLI")
    args = parser.parse_args()
    jar = args.jar.resolve()
    if hashlib.sha256(jar.read_bytes()).hexdigest() != JAR_SHA256:
        raise SystemExit("Expected the TLA+ tools v1.7.4 jar. See README.md.")
    observations = set() if args.bosatsu else None
    for model in MODELS:
        check(jar, model, None, False, observations)
    if args.bosatsu:
        sys.dont_write_bytecode = True
        from replay import replay
        replay(args.bosatsu.resolve(), observations, args.mutations or args.traces)
    if args.mutations or args.traces:
        for model, *mutation in MUTATIONS:
            check(jar, model, mutation, args.traces)


if __name__ == "__main__":
    main()
