----------------------------- MODULE ProgRoot -----------------------------
EXTENDS Integers, Sequences, FiniteSets

\* The first run admits one root and at most one native IO request at a time.
\* Positive tickets return through flat_map; negative tickets use recover.
Tickets == 1..4
Kind(n) == IF n = 1 THEN "inline" ELSE IF n = 4 THEN "timer" ELSE "worker"
Result(n) == IF n % 2 = 0 THEN -n ELSE n

VARIABLES pc, phase, insideStart, frame, result, expected, resumed,
          queued, active, posted, published, bell, watchdog, reentered

root == <<pc, phase, insideStart, frame, result, expected, resumed, reentered>>
io == <<queued, active, posted, published, bell, watchdog>>
vars == <<root, io>>

Init ==
  /\ pc = 1 /\ phase = "ready" /\ insideStart = FALSE /\ frame = 0
  /\ result = 0 /\ expected = [n \in Tickets |-> 0]
  /\ resumed = <<>> /\ reentered = FALSE
  /\ queued = 0 /\ active = 0 /\ posted = FALSE /\ published = 0
  /\ bell = FALSE /\ watchdog = FALSE

\* Submit on the loop after installing the wait and continuation frame.
\* A failed submission completes locally and does not enqueue worker work.
Start(failed) ==
  /\ phase = "ready" /\ pc \in Tickets /\ frame = 0
  /\ phase' = IF failed THEN "ready" ELSE "waiting"
  /\ frame' = pc /\ insideStart' = TRUE
  /\ expected' = [expected EXCEPT ![pc] = IF failed THEN -pc ELSE Result(pc)]
  /\ result' = IF failed THEN -pc ELSE 0
  /\ LET submitted == ~failed /\ Kind(pc) = "worker"
     IN /\ queued' = IF submitted THEN pc ELSE queued
        /\ watchdog' = (watchdog \/ submitted)
  /\ UNCHANGED <<pc, resumed, reentered, active, posted, published, bell>>

ReturnFromStart ==
  /\ insideStart
  /\ (phase = "ready" \/ Kind(pc) # "inline")
  /\ insideStart' = FALSE
  /\ UNCHANGED <<pc, phase, frame, result, expected, resumed, reentered, io>>

\* A native callback publishes the result for its own suspension token.
\* Old callbacks are allowed at later waits but cannot replace their result.
Direct(n) ==
  /\ Kind(n) # "worker" /\ n <= pc
  /\ phase = "waiting" /\ frame = n
  /\ ((Kind(n) = "inline" /\ n = pc) \/ ~insideStart)
  /\ phase' = "ready" /\ result' = Result(n)
  /\ UNCHANGED <<pc, insideStart, frame, expected, resumed, reentered, io>>

WorkerTake ==
  /\ active = 0 /\ queued # 0
  /\ active' = queued /\ queued' = 0
  /\ UNCHANGED <<root, posted, published, bell, watchdog>>

\* Like the runtime's atomic done flag, published belongs to the request.
WorkerPublish ==
  /\ active # 0 /\ ~posted
  /\ posted' = TRUE /\ published' = expected[active]
  /\ UNCHANGED <<root, queued, active, bell, watchdog>>

\* The polling socket is a hint. The watchdog can deliver the value before
\* this send happens, and a new request can then be waiting at the send.
WorkerNotify ==
  /\ posted
  /\ posted' = FALSE /\ active' = 0
  /\ \E sent \in BOOLEAN : bell' = (bell \/ sent)
  /\ UNCHANGED <<root, queued, published, watchdog>>

Check(fromPoll) ==
  /\ ~insideStart
  /\ IF fromPoll THEN bell ELSE watchdog /\ published # 0
  /\ bell' = IF fromPoll THEN FALSE ELSE bell
  /\ IF watchdog /\ published # 0
     THEN /\ phase' = "ready" /\ result' = published
          /\ published' = 0 /\ watchdog' = FALSE
     ELSE UNCHANGED <<phase, result, published, watchdog>>
  /\ UNCHANGED <<pc, insideStart, frame, expected, resumed, reentered, queued, active, posted>>

Resume ==
  /\ phase = "ready" /\ frame # 0 /\ ~insideStart
  /\ resumed' = Append(resumed, result)
  /\ reentered' = (reentered \/ insideStart)
  /\ pc' = pc + 1 /\ frame' = 0 /\ result' = 0
  /\ phase' = IF pc = Cardinality(Tickets) THEN "finished" ELSE "ready"
  /\ UNCHANGED <<insideStart, expected, io>>

\* The worker must finish its last send before the channel is closed.
Shutdown ==
  /\ phase = "finished" /\ active = 0 /\ queued = 0
  /\ phase' = "closed" /\ bell' = FALSE
  /\ UNCHANGED <<pc, insideStart, frame, result, expected, resumed, reentered,
                 queued, active, posted, published, watchdog>>

Next ==
  \/ (\E failed \in BOOLEAN : Start(failed))
  \/ ReturnFromStart \/ (\E n \in Tickets : Direct(n))
  \/ WorkerTake \/ WorkerPublish \/ WorkerNotify
  \/ Check(TRUE) \/ Check(FALSE) \/ Resume \/ Shutdown
  \/ (phase = "closed" /\ UNCHANGED vars)

Spec ==
  /\ Init /\ [][Next]_vars
  /\ WF_vars(Start(FALSE) \/ Start(TRUE))
  /\ WF_vars(ReturnFromStart)
  /\ \A n \in Tickets : WF_vars(Direct(n))
  /\ WF_vars(WorkerTake) /\ WF_vars(WorkerPublish) /\ WF_vars(WorkerNotify)
  /\ WF_vars(Check(FALSE)) /\ WF_vars(Resume) /\ WF_vars(Shutdown)

TypeOK ==
  /\ pc \in 1..(Cardinality(Tickets) + 1)
  /\ phase \in {"ready", "waiting", "finished", "closed"}
  /\ {frame, queued, active} \subseteq Tickets \cup {0}
  /\ {result, published} \subseteq -Cardinality(Tickets)..Cardinality(Tickets)
  /\ {insideStart, posted, bell, watchdog, reentered} \subseteq BOOLEAN

Continuation ==
  /\ Len(resumed) = pc - 1
  /\ \A n \in 1..Len(resumed) : resumed[n] = expected[n] /\ resumed[n] # 0
  /\ frame # 0 => (frame = pc /\ (phase = "ready" => result = expected[frame]))
  /\ ~reentered

Ownership ==
  /\ watchdog => (phase = "waiting" /\ Kind(frame) = "worker")
  /\ published # 0 => (watchdog /\ published = expected[frame])
  /\ queued # 0 => (watchdog /\ queued = frame)
  /\ phase = "closed" => (~watchdog /\ active = 0 /\ ~bell)

Completes == <>(phase = "closed")
===========================================================================
