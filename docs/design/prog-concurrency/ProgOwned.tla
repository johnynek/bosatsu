-------------------------- MODULE ProgOwned --------------------------
EXTENDS Naturals, Sequences

\* What a run owns: two handles and one child, which may borrow handle 2.
\* "bad" chooses the handles whose close fails when it is attempted.
Handles == {1, 2}
VARIABLES bad, h, owned, child, phase, torn, fault, clock
vars == <<bad, h, owned, child, phase, torn, fault, clock>>

NoHandle == [st |-> "none", held |-> FALSE, closes |-> 0, stamp |-> 0]
NoChild == [st |-> "none", owned |-> FALSE, kills |-> 0, borrows |-> FALSE]
Init ==
  /\ bad \in SUBSET Handles
  /\ h = [i \in Handles |-> NoHandle] /\ owned = {} /\ child = NoChild
  /\ phase = "run" /\ torn = <<>> /\ fault = FALSE /\ clock = 0

\* A fiber submits an open. It can be canceled before the result arrives.
Open(i) ==
  /\ phase = "run" /\ h[i].st = "none"
  /\ h' = [h EXCEPT ![i].st = "opening"]
  /\ UNCHANGED <<bad, owned, child, phase, torn, fault, clock>>

\* The scheduler accepts the host's result. It registers a handle whether
\* or not a fiber is left to receive it. "held" says the program got it.
Accept(i) ==
  /\ h[i].st = "opening"
  /\ \E ok, received \in BOOLEAN :
       IF ok
       THEN /\ h' = [h EXCEPT ![i] = [st |-> "open", held |-> received,
                                      closes |-> 0, stamp |-> clock + 1]]
            /\ owned' = owned \cup {i} /\ clock' = clock + 1
       ELSE /\ h' = [h EXCEPT ![i].st = "failed"] /\ UNCHANGED <<owned, clock>>
  /\ UNCHANGED <<bad, child, phase, torn, fault>>

\* The program closes a handle it holds. The attempt removes the handle
\* from the registry even if it fails, and the program gets that failure.
\* A handle lent to a live child is refused and nothing changes.
Close(i) ==
  /\ phase = "run" /\ h[i].st = "open" /\ h[i].held
  /\ ~(i = 2 /\ child.borrows)
  /\ h' = [h EXCEPT ![i].st = "closed", ![i].closes = @ + 1]
  /\ owned' = owned \ {i}
  /\ UNCHANGED <<bad, child, phase, torn, fault, clock>>

Spawn ==
  /\ phase = "run" /\ child.st = "none"
  /\ \E lend \in BOOLEAN :
       /\ lend => (h[2].st = "open" /\ h[2].held)
       /\ child' = [st |-> "running", owned |-> TRUE, kills |-> 0, borrows |-> lend]
  /\ UNCHANGED <<bad, h, owned, phase, torn, fault, clock>>

Exit ==
  /\ child.st = "running" /\ child' = [child EXCEPT !.st = "exited"]
  /\ UNCHANGED <<bad, h, owned, phase, torn, fault, clock>>

\* wait, poll or the reaper collects the status. The borrow ends here.
Collect ==
  /\ child.st = "exited"
  /\ child' = [child EXCEPT !.st = "collected", !.owned = FALSE, !.borrows = FALSE]
  /\ UNCHANGED <<bad, h, owned, phase, torn, fault, clock>>

\* The root has its outcome. Every fiber has finished, so no host
\* operation is in flight.
Finish ==
  /\ phase = "run" /\ \A i \in Handles : h[i].st # "opening"
  /\ phase' = "children"
  /\ UNCHANGED <<bad, h, owned, child, torn, fault, clock>>

Kill ==
  /\ phase = "children" /\ child.st = "running" /\ child.kills = 0
  /\ child' = [child EXCEPT !.kills = 1]
  /\ UNCHANGED <<bad, h, owned, phase, torn, fault, clock>>

ChildrenGone ==
  /\ phase = "children" /\ ~child.owned /\ phase' = "handles"
  /\ UNCHANGED <<bad, h, owned, child, torn, fault, clock>>

Newest == CHOOSE i \in owned : \A j \in owned : h[j].stamp <= h[i].stamp
\* One failure is recorded and the remaining handles are still closed.
Tear ==
  /\ phase = "handles" /\ owned # {}
  /\ h' = [h EXCEPT ![Newest].st = "closed", ![Newest].closes = @ + 1]
  /\ owned' = owned \ {Newest} /\ torn' = Append(torn, Newest)
  /\ fault' = (fault \/ Newest \in bad)
  /\ UNCHANGED <<bad, child, phase, clock>>

Done ==
  /\ phase = "handles" /\ owned = {} /\ phase' = "done"
  /\ UNCHANGED <<bad, h, owned, child, torn, fault, clock>>

\* What the program chooses to do, and a child that exits by itself.
Program == Spawn \/ (\E i \in Handles : Open(i) \/ Close(i)) \/ (child.kills = 0 /\ Exit)
Advance ==
  \/ (\E i \in Handles : Accept(i)) \/ Collect \/ Finish
  \/ Kill \/ (child.kills = 1 /\ Exit) \/ ChildrenGone \/ Tear \/ Done
Terminal == phase = "done"
Next == Advance \/ Program \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ bad \subseteq Handles /\ owned \subseteq Handles /\ fault \in BOOLEAN
  /\ \A i \in Handles :
       /\ h[i].st \in {"none", "opening", "failed", "open", "closed"}
       /\ h[i].held \in BOOLEAN /\ h[i].closes \in 0..2 /\ h[i].stamp \in 0..2
  /\ child.st \in {"none", "running", "exited", "collected"}
  /\ child.owned \in BOOLEAN /\ child.borrows \in BOOLEAN /\ child.kills \in 0..1
  /\ phase \in {"run", "children", "handles", "done"}
  /\ torn \in Seq(Handles) /\ clock \in 0..2

\* The registry holds a handle from acceptance until a close is attempted,
\* and a child from its launch until its status is collected.
Registry ==
  /\ owned = {i \in Handles : h[i].st = "open"}
  /\ child.owned <=> child.st \in {"running", "exited"}
ClosedOnce ==
  \A i \in Handles : h[i].closes <= 1 /\ (h[i].closes = 1 <=> h[i].st = "closed")
\* A handle is never closed under a child that still borrows it, and
\* teardown closes no handle before every child is collected.
ChildrenFirst ==
  /\ child.borrows => (child.owned /\ h[2].st = "open")
  /\ phase \in {"handles", "done"} => ~child.owned
NewestFirst ==
  \A a, b \in 1..Len(torn) : a < b => h[torn[a]].stamp > h[torn[b]].stamp
\* Only teardown signals, only a child that is still running, and once.
KillsRunning ==
  [][child'.kills # child.kills => (phase = "children" /\ child.st = "running")]_vars
NothingLeft ==
  Terminal =>
    /\ owned = {} /\ child.st \in {"none", "collected"}
    /\ \A i \in Handles : h[i].st \in {"none", "failed", "closed"}
    /\ fault <=> (\E k \in 1..Len(torn) : torn[k] \in bad)
ProgressPossible == Terminal \/ ENABLED Advance
Completes == <>Terminal
======================================================================
