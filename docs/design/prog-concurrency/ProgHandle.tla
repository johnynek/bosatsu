------------------------- MODULE ProgHandle -------------------------
EXTENDS Naturals

\* An old stream is aliased by a reader and two callers of close.
\* Model a delayed readiness notification, never a reference to freed
\* native memory. A new stream gets the same descriptor number.
VARIABLES handle, read, posted, callers, closes, closedAs, fresh
vars == <<handle, read, posted, callers, closes, closedAs, fresh>>

Init ==
  /\ handle = "open" /\ read = "new" /\ posted = FALSE
  /\ callers = <<"new", "new">> /\ closes = 0 /\ closedAs = "pending"
  /\ fresh = "absent"

Read ==
  /\ read = "new"
  /\ IF handle = "open"
     THEN /\ read' = "waiting"
          \* FALSE includes a peer that will never write.
          /\ posted' \in BOOLEAN
     ELSE /\ read' = "BadFileDescriptor" /\ UNCHANGED posted
  /\ UNCHANGED <<handle, callers, closes, closedAs, fresh>>

CancelRead ==
  /\ handle = "open" /\ read = "waiting" /\ read' = "canceled"
  /\ UNCHANGED <<handle, posted, callers, closes, closedAs, fresh>>

OldNotice ==
  /\ posted /\ posted' = FALSE
  /\ read' = IF handle = "open" /\ read = "waiting" THEN "ok" ELSE read
  /\ UNCHANGED <<handle, callers, closes, closedAs, fresh>>

Close(i) ==
  /\ callers[i] = "new"
  /\ handle' = IF handle = "open" THEN "closing" ELSE handle
  /\ callers' = [callers EXCEPT ![i] = IF handle = "closed" THEN closedAs ELSE "waiting"]
  /\ UNCHANGED <<read, posted, closes, closedAs, fresh>>

\* No IO has been submitted for a readiness waiter. Withdraw it before
\* close instead of requiring the peer to produce bytes.
Withdraw ==
  /\ handle = "closing" /\ read = "waiting"
  /\ read' = "BadFileDescriptor"
  /\ UNCHANGED <<handle, posted, callers, closes, closedAs, fresh>>

Submit ==
  /\ handle = "closing" /\ read # "waiting"
  /\ handle' = "inFlight" /\ closes' = closes + 1
  /\ UNCHANGED <<read, posted, callers, closedAs, fresh>>

Complete ==
  /\ handle = "inFlight" /\ handle' = "closed"
  /\ closedAs' \in {"ok", "closeError"}
  /\ callers' = [i \in {1, 2} |-> IF callers[i] = "waiting" THEN closedAs' ELSE callers[i]]
  /\ fresh' = "waiting"
  /\ UNCHANGED <<read, posted, closes>>

NewNotice ==
  /\ fresh = "waiting" /\ fresh' = "ok"
  /\ UNCHANGED <<handle, read, posted, callers, closes, closedAs>>

Terminal ==
  /\ handle = "closed" /\ fresh = "ok" /\ ~posted
  /\ read \notin {"new", "waiting"}
  /\ \A i \in {1, 2} : callers[i] = closedAs
Advance ==
  \/ Read \/ OldNotice \/ NewNotice
  \/ Close(1) \/ Close(2) \/ Withdraw \/ Submit \/ Complete
Next == Advance \/ CancelRead \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ handle \in {"open","closing","inFlight","closed"} /\ posted \in BOOLEAN
  /\ read \in {"new","waiting","BadFileDescriptor","canceled","ok"}
  /\ callers \in [1..2 -> {"new","waiting","ok","closeError"}]
  /\ closedAs \in {"pending","ok","closeError"} /\ fresh \in {"absent","waiting","ok"}

ProgressPossible == Terminal \/ ENABLED Advance
SafeClose ==
  /\ closes = (IF handle \in {"inFlight", "closed"} THEN 1 ELSE 0)
  /\ (read = "waiting" => handle \in {"open", "closing"})
  /\ (handle = "closed" => \A i \in {1, 2} : callers[i] \in {"new", closedAs})
NoResurrection ==
  [][(posted /\ ~posted' /\ read # "waiting") => UNCHANGED <<read, fresh>>]_vars
RejectLateRead ==
  [][(handle # "open" /\ read \in {"new","waiting"} /\ read' # read)
       => read' = "BadFileDescriptor"]_vars
Completes == <>Terminal
=====================================================================
