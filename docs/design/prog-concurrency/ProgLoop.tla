-------------------------- MODULE ProgLoop --------------------------
EXTENDS Naturals, Sequences

\* One CPU worker and one IO worker each complete one accepted job.
\* A third fiber (0) is always runnable until both waiters finish.
Workers == {1, 2}
VARIABLES worker, mailbox, bell, more, ready, idle, turn, fault, delivered
vars == <<worker, mailbox, bell, more, ready, idle, turn, fault, delivered>>
Init ==
  /\ worker = [i \in Workers |-> "working"] /\ mailbox = <<>>
  /\ bell = FALSE /\ more = FALSE /\ ready = <<0>> /\ idle = TRUE
  /\ turn = FALSE /\ fault = FALSE /\ delivered = <<>>

\* Publish under the queue lock before signaling. An outstanding wakeup
\* can drain an item even before that worker writes to the pipe.
Post(i) ==
  /\ worker[i] = "working"
  /\ mailbox' = Append(mailbox, i)
  /\ worker' = [worker EXCEPT ![i] = "posted"]
  /\ UNCHANGED <<bell, more, ready, idle, turn, fault, delivered>>

Notify(i) ==
  /\ worker[i] = "posted"
  /\ worker' = [worker EXCEPT ![i] = "stopped"]
  /\ \E lost \in BOOLEAN :
       /\ bell' = (bell \/ ~lost)
       /\ fault' = (fault \/ lost)
  /\ UNCHANGED <<mailbox, more, ready, idle, turn, delivered>>

\* Budget one item per turn. A timer can also discover a lost notification.
\* Keep it live until deliveries settle, even after all producers stopped.
Drain ==
  /\ (bell \/ more \/ (fault /\ mailbox # <<>>))
  /\ bell' = FALSE /\ more' = (Len(mailbox) > 1)
  /\ IF mailbox = <<>>
     THEN UNCHANGED <<mailbox, ready, idle>>
     ELSE /\ ready' = Append(ready, Head(mailbox))
          /\ mailbox' = Tail(mailbox) /\ idle' = TRUE
  /\ UNCHANGED <<worker, turn, fault, delivered>>

\* Flip turn so a busy fiber yielding to itself still takes a real step.
Run ==
  /\ idle /\ ready # <<>>
  /\ LET i == Head(ready)
     IN /\ ready' = IF i = 0 /\ Len(delivered) < 2
                    THEN Append(Tail(ready), i) ELSE Tail(ready)
        /\ delivered' = IF i = 0 THEN delivered ELSE Append(delivered, i)
  /\ turn' = ~turn /\ idle' = (ready' # <<>>)
  /\ UNCHANGED <<worker, mailbox, bell, more, fault>>

Complete == \A i \in Workers : worker[i] = "stopped"
Terminal == Complete /\ ~idle /\ ~bell /\ ~more /\ mailbox = <<>>
Progress ==
  \/ Run
  \/ Drain \/ \E i \in Workers : Post(i) \/ Notify(i)
Next == Progress \/ (Terminal /\ UNCHANGED vars)
Spec ==
  /\ Init /\ [][Next]_vars
  /\ WF_vars(Run) /\ WF_vars(Drain)
  /\ \A i \in Workers : WF_vars(Post(i)) /\ WF_vars(Notify(i))

TypeOK ==
  /\ worker \in [Workers -> {"working","posted","stopped"}]
  /\ mailbox \in Seq(Workers) /\ ready \in Seq(0..2) /\ delivered \in Seq(Workers)
  /\ {idle, turn, bell, more, fault} \subseteq BOOLEAN

Count(i, seq) == Len(SelectSeq(seq, LAMBDA item: item = i))
Conservation ==
  /\ (idle <=> ready # <<>>)
  /\ \A i \in Workers :
       Count(i, mailbox) + Count(i, ready) + Count(i, delivered)
          = (IF worker[i] = "working" THEN 0 ELSE 1)
  /\ Terminal => Len(delivered) = 2
Deliveries == \A i \in Workers : (worker[i] # "working") ~> (Count(i, delivered) = 1)
Completes == <>Terminal
=======================================================================
