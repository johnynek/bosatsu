--------------------------- MODULE ProgPair ---------------------------
EXTENDS Naturals, Sequences, FiniteSets, TLC

\* The outer resource is already open. Each child has one inner bracket.
Kids == {1, 2}
Modes == {"both", "race", "outcomes"}
Waits == {"first", "second", "left", "right"}
Acquiring == {"reserveLeft", "reserveRight", "arm"}
VARIABLES mode, blocked, child, parent, cut, signals, parked,
          notices, first, selected, result, errors, events
vars == <<mode, blocked, child, parent, cut, signals, parked,
          notices, first, selected, result, errors, events>>

Blank(pc) == [pc |-> pc, acquired |-> FALSE, enters |-> 0, exits |-> 0,
              out |-> "ok", stamp |-> 0]
Started == {i \in Kids : child[i].pc # "absent"}
Done == {i \in Kids : child[i].pc = "done"}
Failed == {i \in Done : child[i].out = "error"}
HandedOff == parent \in {"outerRelease", "done"}
Terminal == parent = "done" /\ notices = {}
Canceled == cut # "none"
Aborted == result = "runnerFailure"

Init ==
  /\ mode \in Modes
  \* A permanently unready stream needs a reason to be interrupted.
  /\ blocked \in IF mode = "outcomes" THEN {0} ELSE 0..2
  /\ child = <<Blank("absent"), Blank("absent")>>
  /\ parent = "reserveLeft" /\ cut = "none" /\ parked = FALSE
  /\ signals = {} /\ notices = {} /\ first = 0 /\ selected = 0
  /\ result = "pending" /\ errors = <<>> /\ events = <<>>

\* An event denotes a completed call. 1/2 reserve left/right, 3 waits
\* for either, 4/5 join left/right and 6/7 signal left/right.
Reserve ==
  /\ parent \in Acquiring
  /\ UNCHANGED <<mode, blocked, cut, parked, signals, notices, first, selected, errors>>
  /\ \/ /\ parent' = "outerRelease" /\ result' = "runnerFailure"
        /\ UNCHANGED <<events, child>>
     \/ /\ UNCHANGED result
        /\ CASE parent = "reserveLeft" ->
                  /\ parent' = "reserveRight" /\ events' = <<1>> /\ UNCHANGED child
             [] parent = "reserveRight" ->
                  /\ parent' = "arm" /\ events' = Append(events, 2) /\ UNCHANGED child
             [] parent = "arm" ->
                  \* Both can run only after the scope owns the complete pair.
                  /\ parent' = "first" /\ child' = <<Blank("new"), Blank("new")>>
                  /\ UNCHANGED events

\* One step per loop transition. "opening" and "closing" include the
\* interval up to delivery of a native callback and mask cancellation.
Local(i, next) ==
  /\ child' = [child EXCEPT ![i] = next]
  /\ UNCHANGED <<mode, blocked, parent, cut, signals, parked, events,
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

\* Single-child waits are join_either(child, child). There is exactly one
\* registered link. Each phase is used once, so it doubles as a wait token.
Targets == CASE parent = "first" -> Kids
             [] parent = "second" -> {3 - selected}
             [] parent = "left" -> {1}
             [] parent = "right" -> {2}
             [] OTHER -> {}

Publish(i) ==
  /\ child[i].pc = "return"
  /\ child' = [child EXCEPT ![i].pc = "done",
                ![i].stamp = Cardinality(Done) + 1,
                ![i].out = IF i \in signals /\ @ = "ok" THEN "canceled" ELSE @]
  /\ first' = IF first = 0 THEN i ELSE first
  /\ notices' = IF parked /\ i \in Targets THEN notices \cup {<<parent, i>>} ELSE notices
  /\ UNCHANGED <<mode, blocked, parent, cut, signals, parked, events,
                 selected, result, errors>>

\* Recheck timestamps when processing a batch, irrespective of wakeup order.
Available == Targets \cap Done
Earlier == IF 1 \notin Available THEN 2
           ELSE IF 2 \notin Available THEN 1
           ELSE IF child[1].stamp < child[2].stamp THEN 1 ELSE 2

Move(to) ==
  /\ parent' = to /\ parked' = FALSE
  /\ UNCHANGED <<mode, blocked, child, cut, signals, notices,
                 first, selected, result, errors, events>>

Resume(rest) ==
  /\ parked' = FALSE /\ notices' = rest
  /\ selected' = IF parent = "first" THEN Earlier ELSE selected
  /\ events' = Append(events, IF parent = "first" THEN 3 ELSE 3 + Earlier)
  /\ parent' = CASE parent = "first" -> "decide"
                 [] parent = "second" -> "signalLeft"
                 [] parent = "left" -> "right"
                 [] parent = "right" -> "finish"
  /\ UNCHANGED <<mode, blocked, child, cut, signals, first, result, errors>>

Interrupt == Canceled /\ parent \in {"first", "decide", "second"}
Register ==
  /\ parent \in Waits /\ ~parked /\ ~Interrupt
  /\ IF Available # {} THEN Resume(notices)
     ELSE /\ parked' = TRUE
          /\ UNCHANGED <<mode, blocked, child, parent, cut, signals,
                         notices, first, selected, result, errors, events>>

Deliver(n) ==
  LET rest == notices \ {n}
  IN IF parked /\ n[1] = parent
     THEN ~Interrupt /\ Resume(rest)
     ELSE /\ notices' = rest
          /\ UNCHANGED <<mode, blocked, child, parent, cut, signals, parked,
                         first, selected, result, errors, events>>

Wait ==
  \/ Register
  \/ /\ ~Canceled /\ parent = "decide"
     /\ IF mode = "race" \/ (mode = "both" /\ selected \in Failed)
        THEN Move("signalLeft") ELSE Move("second")
  \/ Interrupt /\ Move("signalLeft")

Signal(i) ==
  /\ parent = IF i = 1 THEN "signalLeft" ELSE "signalRight"
  /\ signals' = signals \cup {i} /\ events' = Append(events, 5 + i)
  /\ parent' = IF i = 2 THEN "left" ELSE "signalRight"
  /\ UNCHANGED <<mode, blocked, child, cut, parked, notices, first, selected, result, errors>>

Finish ==
  /\ parent = "finish"
  /\ LET primary == IF Canceled THEN 1 ELSE selected
         \* both_outcomes has no error of its own. A child failure is data
         \* in the pair, and a canceled scope has no pair to deliver.
         reported == IF mode = "outcomes" THEN {} ELSE Failed
     IN /\ result' = IF mode = "outcomes" /\ ~Canceled THEN "outcomes"
                     ELSE IF reported # {} THEN "error"
                     ELSE IF Canceled THEN "canceled"
                     ELSE IF mode = "race" THEN "winner" ELSE "values"
        /\ errors' = SelectSeq(<<primary, 3 - primary>>, LAMBDA i: i \in reported)
  /\ parent' = "outerRelease"
  /\ UNCHANGED <<mode, blocked, child, cut, parked, signals, notices, first, selected, events>>

Request ==
  /\ ~Canceled /\ ~HandedOff
  /\ cut' = CASE parent \in Acquiring \cup {"first"} -> "skip"
               [] parent \in {"decide", "second"} -> "afterFirst"
               [] OTHER -> "finish"
  /\ UNCHANGED <<mode, blocked, child, parent, signals, parked, notices,
                 first, selected, result, errors, events>>

Advance ==
  \/ Reserve \/ Wait \/ Finish
  \/ \E i \in Kids : ChildStep(i) \/ Publish(i) \/ Signal(i)
  \/ \E n \in notices : Deliver(n)
  \/ parent = "outerRelease" /\ Move("done")
Next == Advance \/ Request \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ mode \in Modes /\ blocked \in 0..2
  /\ child \in [Kids -> [pc : {"absent","new","opening","body","release",
                                "closing","return","done"},
                         acquired : BOOLEAN, enters : 0..1, exits : 0..1,
                         out : {"ok","error","canceled"}, stamp : 0..2]]
  /\ parent \in Acquiring \cup Waits \cup {"decide","signalLeft","signalRight",
                                          "finish","outerRelease","done"}
  /\ cut \in {"none","skip","afterFirst","finish"}
  /\ parked \in BOOLEAN /\ signals \subseteq Started /\ events \in Seq(1..7)
  /\ first \in 0..2 /\ selected \in 0..2 /\ errors \in Seq(Kids)
  /\ result \in {"pending","runnerFailure","outcomes","error","canceled","winner","values"}

ProgressPossible == Terminal \/ ENABLED Advance
ValidWait ==
  /\ notices \subseteq Waits \X Done
  /\ selected # 0 => selected = first /\ selected \in Done
  /\ parked => parent \in Waits /\ \A i \in Available : <<parent,i>> \in notices
  /\ parent \in {"left","right","finish"} => signals = Kids
  /\ signals # {} /\ ~Canceled /\ Done # Kids =>
       mode = "race" \/ (mode = "both" /\ selected \in Failed)
  /\ (parent \in Acquiring \/ Aborted) => Started = {}
  /\ HandedOff => Done = Started
  /\ HandedOff /\ ~Aborted => SubSeq(events, Len(events)-3, Len(events)) = <<6,7,4,5>>
  /\ parent = "right" => 1 \in Done
  /\ parent = "finish" => Done = Kids
ReleaseSafety ==
  \A i \in Kids :
    LET f == child[i] IN
      /\ f.enters \in 0..1 /\ f.exits \in 0..f.enters
      /\ ~f.acquired => f.enters = 0
      /\ f.pc \in {"return", "done"} /\ f.acquired => f.exits = 1
      /\ f.pc = "closing" => f.enters = 1 /\ f.exits = 0
      /\ i \in Done => f.stamp \in 1..2
CorrectResult ==
  HandedOff /\ ~Aborted =>
    /\ (result = "canceled" <=> Canceled /\ (Failed = {} \/ mode = "outcomes"))
    /\ (~Canceled /\ Failed = {} /\ mode = "both" => result = "values")
    /\ (~Canceled /\ Failed = {} /\ mode = "race" => result = "winner")
    /\ (~Canceled => selected = first /\ selected \in Kids)
    /\ (result = "winner" => mode = "race" /\ selected = first
                               /\ child[selected].out = "ok")
    /\ (result = "values" => mode = "both" /\ \A i \in Kids : child[i].out = "ok")
    /\ (result = "outcomes" <=> mode = "outcomes" /\ ~Canceled)
    /\ IF mode = "outcomes" THEN errors = <<>> /\ result # "error"
       ELSE /\ {errors[k] : k \in 1..Len(errors)} = Failed
            /\ Len(errors) = Cardinality(Failed)
            /\ (Len(errors) = 2 => errors[1] = IF Canceled THEN 1 ELSE first)
            /\ (result = "error" <=> Failed # {})

\* Export only finite observations visible to the library. check.py adds
\* this invariant when replaying the model against the design's definitions.
Replay ==
  IF Terminal /\ ~Aborted THEN
    PrintT(<<"pair", mode, cut, first, child[1].out, child[2].out, events, result, errors>>)
  ELSE TRUE

NoRestart ==
  [][\A i \in Kids :
       /\ (i \in Done => child'[i] = child[i])
       /\ (i \in signals /\ child[i].pc # "body" => child'[i].pc # "body")]_vars
Completes == <>Terminal
CleanupEntered == \A i \in Kids : child[i].acquired ~> (child[i].enters = 1)
=======================================================================
