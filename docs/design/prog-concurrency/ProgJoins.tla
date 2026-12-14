-------------------------- MODULE ProgJoins --------------------------
EXTENDS Naturals, Sequences, TLC

\* Root 1 owns 2 and 3. They own 4 and 5. Each may try one public wait,
\* including self-join, ancestor-join, and cancel with a checked wait.
Owners == <<0, 1, 1, 2, 3>>
Fibers == DOMAIN Owners
VARIABLES pc, waiting, signals
vars == <<pc, waiting, signals>>
Live == {i \in Fibers : pc[i] # "done"}
Children(i) == {j \in Live : Owners[j] = i}
Deps(i) == Children(i) \cup ({waiting[i]} \cap Live)

Init ==
  /\ pc = [i \in Fibers |-> "open"]
  /\ waiting = [i \in Fibers |-> 0]
  /\ signals = {}

\* Is the caller reachable from the target? Each nontrivial call
\* consumes one vertex. In the runtime a yielded search must revalidate.
RECURSIVE Reaches(_, _, _)
Reaches(i, goal, seen) ==
  IF i = goal THEN TRUE
  ELSE IF i \in seen THEN FALSE
  ELSE \E j \in Deps(i) : Reaches(j, goal, seen \cup {i})

\* Cross-check rejection by a separate breadth-first expansion. Keep
\* i, j and the chosen mode in scope so a dropped cancel is observable.
RECURSIVE Expand(_, _)
Expand(seen, n) ==
  IF n = 0 THEN seen
  ELSE Expand(seen \cup UNION {Deps(k) : k \in seen}, n - 1)
CheckWait(i, j, stop) ==
  CASE pc'[i] = "CyclicJoin" ->
         Assert(i \in Expand({j}, Len(Owners)), "Rejected a valid wait")
    [] j \notin Live ->
         Assert(pc'[i] = "ready" /\ UNCHANGED <<signals, waiting>>, "Missed cached result")
    [] OTHER ->
         Assert(pc'[i] = "parked" /\ waiting'[i] = j /\
                signals' = signals \cup (IF stop THEN {j} ELSE {}), "Wrong wait or signal")

Try(i, j, stop) ==
  /\ pc[i] = "open" /\ i \notin signals
  /\ IF Reaches(j, i, {})
     THEN /\ pc' = [pc EXCEPT ![i] = "CyclicJoin"]
          /\ UNCHANGED <<waiting, signals>>
     ELSE IF j \notin Live
          THEN /\ pc' = [pc EXCEPT ![i] = "ready"]
               /\ UNCHANGED <<waiting, signals>>
          ELSE /\ pc' = [pc EXCEPT ![i] = "parked"]
               /\ waiting' = [waiting EXCEPT ![i] = j]
               /\ signals' = IF stop THEN signals \cup {j} ELSE signals
  /\ CheckWait(i, j, stop)

Resume(i) ==
  /\ pc[i] = "parked" /\ (waiting[i] \notin Live \/ i \in signals)
  /\ pc' = [pc EXCEPT ![i] = "ready"]
  /\ waiting' = [waiting EXCEPT ![i] = 0]
  /\ UNCHANGED signals

Publish(i) ==
  /\ pc[i] \in {"open", "ready", "CyclicJoin"} /\ Children(i) = {}
  /\ pc' = [pc EXCEPT ![i] = "done"]
  /\ UNCHANGED <<waiting, signals>>

Advance == \E i \in Live : Resume(i) \/ Publish(i)
Next ==
  \/ \E i, j \in Fibers, stop \in BOOLEAN : Try(i, j, stop)
  \/ Advance
  \/ Live = {} /\ UNCHANGED vars
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ pc \in [Fibers -> {"open","parked","ready","CyclicJoin","done"}]
  /\ waiting \in [Fibers -> 0..Len(Owners)] /\ signals \subseteq Fibers

\* Independent of Reaches. Every nonempty subgraph has a sink.
Acyclic ==
  \A s \in SUBSET Live : s # {} => \E i \in s : Deps(i) \cap s = {}
ValidOwnership ==
  \A i \in Fibers :
    /\ (pc[i] = "parked" <=> waiting[i] \in Fibers)
    /\ (pc[i] = "done" => Children(i) = {})
RejectIsAtomic ==
  [][(\E i \in Fibers : pc[i] = "open" /\ pc'[i] = "CyclicJoin")
     => UNCHANGED <<signals, waiting>>]_vars
ProgressPossible == Live = {} \/ ENABLED Advance
Completes == <>(Live = {})
=======================================================================
