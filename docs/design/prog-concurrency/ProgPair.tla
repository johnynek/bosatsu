--------------------------- MODULE ProgPair ---------------------------
EXTENDS Naturals, Sequences, FiniteSets

\* The outer resource is already open. The first start has registered its
\* child. A failed second start exercises partial acquisition by the runner.
Kids == {1, 2}
Modes == {"both", "race", "outcomes"}
VARIABLES mode, blocked, child, parent, abort, cancel, signals,
          notices, first, selected, result, errors

vars == <<mode, blocked, child, parent, abort, cancel, signals,
          notices, first, selected, result, errors>>
Blank(pc) == [pc |-> pc, acquired |-> FALSE, enters |-> 0, exits |-> 0,
              out |-> "ok", stamp |-> 0]
Started == {i \in Kids : child[i].pc # "absent"}
Done == {i \in Kids : child[i].pc = "done"}
Failed == {i \in Done : child[i].out = "error"}
HandedOff == parent \in {"outerRelease", "done"}
Terminal == parent = "done" /\ notices = {}

Init ==
  /\ mode \in Modes
  \* A permanently unready stream needs a reason to be interrupted.
  /\ blocked \in IF mode = "outcomes" THEN {0} ELSE 0..2
  /\ child = <<Blank("new"), Blank("absent")>>
  /\ parent = "startRight"
  /\ abort = FALSE /\ cancel = FALSE /\ signals = {}
  /\ notices = {} /\ first = 0 /\ selected = 0
  /\ result = "pending" /\ errors = <<>>

\* One step per loop transition. "opening" and "closing" include the
\* interval up to delivery of a native callback and mask cancellation.
Local(i, next) ==
  /\ child' = [child EXCEPT ![i] = next]
  /\ UNCHANGED <<mode, blocked, parent, abort, cancel, signals,
                 notices, first, selected, result, errors>>

ChildStep(i) ==
  LET f == child[i]
      stopped == i \in signals
  IN CASE f.pc = "new" ->
            Local(i, [f EXCEPT !.pc = IF stopped THEN "return" ELSE "opening"])
       [] f.pc = "opening" ->
            \/ Local(i, [f EXCEPT !.pc = IF stopped THEN "release" ELSE "body",
                                  !.acquired = TRUE])
            \/ Local(i, [f EXCEPT !.pc = "return", !.out = "error"])
       [] f.pc = "body" ->
            \/ stopped /\ Local(i, [f EXCEPT !.pc = "release"])
            \/ /\ i # blocked
               /\ \E outcome \in {"ok", "error"} :
                    \* A successful sibling cannot unblock both.
                    /\ (mode = "both" /\ blocked # 0 => outcome = "error")
                    /\ Local(i, [f EXCEPT !.pc = "release", !.out = outcome])
       [] f.pc = "release" ->
            Local(i, [f EXCEPT !.pc = "closing", !.enters = @ + 1])
       [] f.pc = "closing" ->
            \E failed \in BOOLEAN :
              Local(i, [f EXCEPT !.pc = "return", !.exits = @ + 1,
                                  !.out = IF failed THEN "error" ELSE @])
       [] OTHER -> FALSE

Publish(i) ==
  /\ child[i].pc = "return"
  /\ child' = [child EXCEPT ![i].pc = "done",
                ![i].stamp = Cardinality(Done) + 1,
                ![i].out = IF i \in signals /\ @ = "ok" THEN "canceled" ELSE @]
  /\ first' = IF first = 0 THEN i ELSE first
  /\ notices' = IF parent = "parked" THEN notices \cup {i} ELSE notices
  /\ UNCHANGED <<mode, blocked, parent, abort, cancel, signals,
                 selected, result, errors>>

\* Compare publication stamps even if the second callback's batch wins.
Earlier == IF 1 \notin Done THEN 2
           ELSE IF 2 \notin Done THEN 1
           ELSE IF child[1].stamp < child[2].stamp THEN 1 ELSE 2

Move(to) ==
  /\ parent' = to
  /\ UNCHANGED <<mode, blocked, child, abort, cancel, signals,
                 notices, first, selected, result, errors>>

StartRight ==
  /\ parent = "startRight"
  /\ abort' \in BOOLEAN
  /\ child' = IF abort' THEN child ELSE [child EXCEPT ![2] = Blank("new")]
  /\ parent' = IF abort' THEN "signalLeft" ELSE "register"
  /\ UNCHANGED <<mode, blocked, cancel, signals, notices,
                 first, selected, result, errors>>

\* A single waiter links both children. Leaving "parked" retires both
\* links. Already queued notifications can run later, even during cleanup.
Choose(i) ==
  /\ parent' = "decide" /\ selected' = Earlier
  /\ notices' = notices \ {i}
  /\ UNCHANGED <<mode, blocked, child, abort, cancel, signals,
                 first, result, errors>>

Deliver(i) ==
  /\ i \in notices
  /\ IF parent = "parked" THEN Choose(i)
     ELSE /\ notices' = notices \ {i}
          /\ UNCHANGED <<mode, blocked, child, parent, abort, cancel,
                         signals, first, selected, result, errors>>

Wait ==
  \/ /\ ~cancel /\ parent = "register"
     /\ IF Done = {} THEN Move("parked") ELSE Choose(0)
  \/ /\ ~cancel /\ parent = "decide"
     /\ IF mode = "race" \/ (mode = "both" /\ selected \in Failed)
        THEN Move("signalLeft") ELSE Move("second")
  \/ /\ ~cancel /\ parent = "second" /\ Done = Kids /\ Move("signalLeft")
  \/ /\ cancel /\ parent \in {"register", "parked", "decide", "second"}
     /\ Move("signalLeft")

Signal(i) ==
  /\ parent = IF i = 1 THEN "signalLeft" ELSE "signalRight"
  /\ signals' = signals \cup ({i} \cap Started)
  /\ parent' = IF i = 2 \/ abort THEN "drain" ELSE "signalRight"
  /\ UNCHANGED <<mode, blocked, child, abort, cancel, notices,
                 first, selected, result, errors>>

Finish ==
  /\ parent = "drain" /\ Done = Started
  /\ LET interrupted == abort \/ cancel
         normalPair == mode = "outcomes" /\ ~interrupted
         primary == IF interrupted THEN 1 ELSE selected
     IN /\ result' = IF abort THEN "runnerFailure"
                     ELSE IF normalPair THEN "outcomes"
                     ELSE IF Failed # {} THEN "error"
                     ELSE IF cancel THEN "canceled"
                     ELSE IF mode = "race" THEN "winner" ELSE "values"
        /\ errors' = IF normalPair THEN <<>>
                     ELSE SelectSeq(<<primary, 3 - primary>>, LAMBDA i: i \in Failed)
  /\ parent' = "outerRelease"
  /\ UNCHANGED <<mode, blocked, child, abort, cancel, signals, notices,
                 first, selected>>

Request ==
  /\ ~cancel /\ ~HandedOff /\ cancel' = TRUE
  /\ UNCHANGED <<mode, blocked, child, parent, abort, signals, notices,
                 first, selected, result, errors>>

Advance ==
  \/ StartRight \/ Wait \/ Finish
  \/ \E i \in Kids : ChildStep(i) \/ Publish(i) \/ Deliver(i) \/ Signal(i)
  \/ parent = "outerRelease" /\ Move("done")
Next == Advance \/ Request \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ mode \in Modes /\ blocked \in 0..2
  /\ child \in [Kids -> [pc : {"absent","new","opening","body","release",
                                "closing","return","done"},
                         acquired : BOOLEAN, enters : 0..1, exits : 0..1,
                         out : {"ok","error","canceled"}, stamp : 0..2]]
  /\ parent \in {"startRight","register","parked","decide","second","signalLeft",
                 "signalRight","drain","outerRelease","done"}
  /\ cancel \in BOOLEAN /\ abort \in BOOLEAN /\ signals \subseteq Started
  /\ first \in 0..2 /\ selected \in 0..2 /\ errors \in Seq(Kids)
  /\ result \in {"pending","runnerFailure","outcomes","error","canceled","winner","values"}

\* No state needs an optional cancellation to rescue it.
ProgressPossible == Terminal \/ ENABLED Advance
ValidWait ==
  /\ notices \subseteq Done
  /\ selected # 0 => selected = first /\ selected \in Done
  /\ parent = "parked" => Done = notices
  /\ parent = "drain" => signals = Started
  /\ signals # {} /\ ~abort /\ ~cancel /\ Done # Kids =>
       mode = "race" \/ (mode = "both" /\ selected \in Failed)
  /\ HandedOff => Done = Started
ReleaseSafety ==
  \A i \in Kids :
    LET f == child[i] IN
      /\ f.enters \in 0..1 /\ f.exits \in 0..f.enters
      /\ ~f.acquired => f.enters = 0
      /\ f.pc \in {"return", "done"} /\ f.acquired => f.exits = 1
      /\ f.pc = "closing" => f.enters = 1 /\ f.exits = 0
      /\ i \in Done => f.stamp \in 1..2
CorrectResult ==
  HandedOff =>
    /\ (abort <=> result = "runnerFailure")
    /\ (~abort /\ cancel => result \in {"canceled", "error"})
    /\ (~abort /\ ~cancel => selected = first /\ selected \in Kids)
    /\ (result = "winner" => mode = "race" /\ selected = first
                               /\ child[selected].out = "ok")
    /\ (result = "values" => mode = "both" /\ \A i \in Kids : child[i].out = "ok")
    /\ (result = "outcomes" <=> mode = "outcomes" /\ ~abort /\ ~cancel)
    /\ IF result = "outcomes" THEN errors = <<>>
       ELSE /\ {errors[k] : k \in 1..Len(errors)} = Failed
            /\ Len(errors) = Cardinality(Failed)
            /\ (Len(errors) = 2 => errors[1] = IF cancel THEN 1 ELSE first)
            /\ (~abort => (result = "error" <=> Failed # {}))

NoRestart ==
  [][\A i \in Kids :
       /\ (i \in Done => child'[i] = child[i])
       /\ (i \in signals /\ child[i].pc # "body" => child'[i].pc # "body")]_vars
Completes == <>Terminal
CleanupEntered == \A i \in Kids : child[i].acquired ~> (child[i].enters = 1)
=======================================================================
