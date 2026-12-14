------------------------- MODULE ProgNativeWait --------------------------
EXTENDS Integers

\* A write accepts at most three chunks. A cancellation can arrive after
\* the syscall accepts a chunk and before its watcher close callback.
\* A child with one borrowed handle has two independent process waiters.
Waiters == 1..2
VARIABLES phase, accepted, withdrawnAt, exited, borrowed, waiters, withdrawals, deadlines
write == <<phase, accepted, withdrawnAt>>
child == <<exited, borrowed, waiters, withdrawals, deadlines>>
vars == <<write, child>>

Init ==
  /\ phase = "parked" /\ accepted = 0 /\ withdrawnAt = -1
  /\ exited = FALSE /\ borrowed = TRUE
  /\ waiters = [i \in Waiters |-> "new"] /\ withdrawals = {} /\ deadlines = {}

Accept ==
  /\ phase = "parked" /\ accepted < 3
  /\ accepted' = accepted + 1 /\ phase' = "callback"
  /\ UNCHANGED <<withdrawnAt, child>>

Withdraw ==
  /\ phase # "finished" /\ withdrawnAt = -1
  /\ withdrawnAt' = accepted
  /\ phase' = IF phase = "parked" THEN "finished" ELSE phase
  /\ UNCHANGED <<accepted, child>>

CloseCallback ==
  /\ phase = "callback"
  /\ phase' = IF withdrawnAt >= 0 \/ accepted = 3 THEN "finished" ELSE "parked"
  /\ UNCHANGED <<accepted, withdrawnAt, child>>

Register(i) ==
  /\ waiters[i] = "new"
  /\ waiters' = [waiters EXCEPT ![i] = IF exited THEN "exited" ELSE "pending"]
  /\ UNCHANGED <<write, exited, borrowed, withdrawals, deadlines>>

StopWaiting(i, timeout) ==
  /\ waiters[i] = "pending"
  /\ waiters' = [waiters EXCEPT ![i] = IF timeout THEN "timedout" ELSE "withdrawn"]
  /\ withdrawals' = IF timeout THEN withdrawals ELSE withdrawals \cup {i}
  /\ deadlines' = IF timeout THEN deadlines \cup {i} ELSE deadlines
  /\ UNCHANGED <<write, exited, borrowed>>

ExitChild ==
  /\ ~exited /\ exited' = TRUE /\ borrowed' = FALSE
  /\ waiters' = [i \in Waiters |-> IF waiters[i] = "pending" THEN "exited" ELSE waiters[i]]
  /\ UNCHANGED <<write, withdrawals, deadlines>>

Done == phase = "finished" /\ exited /\
        \A i \in Waiters : waiters[i] \in {"exited", "timedout", "withdrawn"}

Next ==
  \/ Accept \/ Withdraw \/ CloseCallback \/ ExitChild
  \/ \E i \in Waiters : Register(i) \/ StopWaiting(i, TRUE) \/ StopWaiting(i, FALSE)
  \/ (Done /\ UNCHANGED vars)

Spec ==
  /\ Init /\ [][Next]_vars
  /\ WF_vars(Accept) /\ WF_vars(CloseCallback) /\ WF_vars(ExitChild)
  /\ \A i \in Waiters : WF_vars(Register(i))

WritePrefix ==
  /\ accepted \in 0..3
  /\ withdrawnAt >= 0 => accepted = withdrawnAt

IndependentWaits ==
  /\ {i \in Waiters : waiters[i] = "withdrawn"} = withdrawals
  /\ {i \in Waiters : waiters[i] = "timedout"} = deadlines
  /\ \A i \in Waiters : waiters[i] = "exited" => (exited /\ ~borrowed)
  /\ borrowed = ~exited

Completes == <>Done
==========================================================================
