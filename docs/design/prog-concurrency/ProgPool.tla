--------------------------- MODULE ProgPool ---------------------------
EXTENDS Naturals, Sequences, FiniteSets

\* A bounded worker pool as the C runtime builds it. Each worker is one
\* instance of the channel in ProgRoot: a notification is only a hint and
\* a watchdog checks the job's published flag. This model adds what a
\* pool needs: several slots, a loop-owned FIFO of jobs waiting for a
\* slot, withdrawal by cancellation and the loss of a worker.
\* Three fibers submit one job each to at most two workers.
Jobs == 1..3
Workers == 1..2

VARIABLES faulting, \* a compute pool: a lost job fails the run, which then unwinds
          job,      \* the loop's record of each submission
          pending,  \* accepted jobs waiting for a slot
          slot,     \* the job posted to each worker
          cmd,      \* an unread command byte for that worker
          thread, running, done, \* the worker and its job's published flag
          asked,    \* cancellation reached the submitting fiber
          ran, resumes, fault
vars == <<faulting, job, pending, slot, cmd, thread, running, done, asked,
          ran, resumes, fault>>

Live == {"queued", "posted"}
Free(s, w) == thread[w] # "dead" /\ s[w] = 0
First(set) == CHOOSE w \in set : \A v \in set : w <= v
Range(q) == {q[n] : n \in 1..Len(q)}

\* A worker whose thread or channel never started is lost from the start.
Init ==
  /\ faulting \in BOOLEAN /\ fault = FALSE
  /\ thread \in [Workers -> {"reading", "dead"}]
  /\ job = [j \in Jobs |-> "new"] /\ pending = <<>>
  /\ slot = [w \in Workers |-> 0] /\ cmd = [w \in Workers |-> 0]
  /\ running = [w \in Workers |-> 0]
  /\ done = [j \in Jobs |-> FALSE] /\ asked = [j \in Jobs |-> FALSE]
  /\ ran = [j \in Jobs |-> 0] /\ resumes = [j \in Jobs |-> 0]

\* Post to the first free worker. With none free, wait behind a busy one.
\* With no worker that can ever run the job, fail before recording it.
Submit(j) ==
  /\ job[j] = "new"
  /\ LET free == {w \in Workers : Free(slot, w)}
     IN IF free # {}
        THEN /\ slot' = [slot EXCEPT ![First(free)] = j]
             /\ cmd' = [cmd EXCEPT ![First(free)] = 1]
             /\ job' = [job EXCEPT ![j] = "posted"]
             /\ UNCHANGED pending
        ELSE IF \E w \in Workers : slot[w] # 0
        THEN /\ pending' = Append(pending, j)
             /\ job' = [job EXCEPT ![j] = "queued"]
             /\ UNCHANGED <<slot, cmd>>
        ELSE /\ job' = [job EXCEPT ![j] = "rejected"]
             /\ UNCHANGED <<pending, slot, cmd>>
  \* A compute job that no worker can ever run is a lost wait as well.
  /\ fault' = (fault \/ (faulting /\ job'[j] = "rejected"))
  /\ UNCHANGED <<faulting, thread, running, done, asked, ran, resumes>>

\* One command byte authorizes one job. The worker reads the byte and
\* then loads its slot.
Take(w) ==
  /\ thread[w] = "reading" /\ cmd[w] = 1
  /\ cmd' = [cmd EXCEPT ![w] = 0]
  /\ thread' = [thread EXCEPT ![w] = "working"]
  /\ running' = [running EXCEPT ![w] = slot[w]]
  /\ UNCHANGED <<faulting, job, pending, slot, done, asked, ran, resumes, fault>>

\* The flag belongs to the job. After setting it the worker touches only
\* its channel, so the loop may post the next job at once.
Publish(w) ==
  /\ thread[w] = "working"
  /\ done' = [done EXCEPT ![running[w]] = TRUE]
  /\ ran' = [ran EXCEPT ![running[w]] = @ + 1]
  /\ thread' = [thread EXCEPT ![w] = "reading"]
  /\ running' = [running EXCEPT ![w] = 0]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, asked, resumes, fault>>

\* Registration with the collector or a command read can fail.
Lose(w) ==
  /\ thread[w] = "reading"
  /\ thread' = [thread EXCEPT ![w] = "dead"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault>>

RECURSIVE Admit(_, _)
\* Waiting jobs take free slots in order.
Admit(q, s) ==
  LET free == {w \in Workers : Free(s, w)}
  IN IF q = <<>> \/ free = {} THEN <<q, s>>
     ELSE Admit(Tail(q), [s EXCEPT ![First(free)] = Head(q)])

\* The poll watcher or the watchdog claims a slot once its job has
\* published or its worker is lost. Clear the slot and admit waiting jobs
\* before completing the claimed job. With no worker left, the jobs still
\* waiting fail as a lost job does. A job lost by a compute pool fails the
\* run. The pool stays in service while that run unwinds, because a
\* release may still need it.
Deliver(w) ==
  /\ slot[w] # 0 /\ (done[slot[w]] \/ thread[w] = "dead")
  /\ LET j == slot[w]
         cleared == [slot EXCEPT ![w] = 0]
         next == Admit(pending, cleared)
         q == next[1]
         s == next[2]
         lost == ~done[j]
         stranded == IF \A v \in Workers : s[v] = 0 THEN Range(q) ELSE {}
         out == IF lost /\ faulting THEN "lost"
                ELSE IF asked[j] THEN "canceled"
                ELSE IF lost THEN "lost" ELSE "value"
     IN /\ slot' = s
        /\ cmd' = [v \in Workers |-> IF s[v] # cleared[v] THEN 1 ELSE cmd[v]]
        /\ pending' = SelectSeq(q, LAMBDA i : i \notin stranded)
        /\ job' = [i \in Jobs |->
                     IF i = j THEN out
                     ELSE IF i \in stranded THEN "lost"
                     ELSE IF \E v \in Workers : s[v] = i THEN "posted" ELSE job[i]]
        /\ resumes' = [i \in Jobs |->
                         IF i \in stranded \cup {j} THEN resumes[i] + 1 ELSE resumes[i]]
        /\ fault' = (fault \/ (faulting /\ (lost \/ stranded # {})))
  /\ UNCHANGED <<faulting, thread, running, done, asked, ran>>

\* Cancellation withdraws a job no worker was given. A posted job cannot
\* be recalled: its fiber resumes as canceled when the job is delivered.
\* A failed run still cancels: that is how its other fibers unwind.
Cancel(j) ==
  /\ job[j] \in Live /\ ~asked[j]
  /\ asked' = [asked EXCEPT ![j] = TRUE]
  /\ IF job[j] = "queued"
     THEN /\ pending' = SelectSeq(pending, LAMBDA i : i # j)
          /\ job' = [job EXCEPT ![j] = "canceled"]
          /\ resumes' = [resumes EXCEPT ![j] = @ + 1]
     ELSE UNCHANGED <<pending, job, resumes>>
  /\ UNCHANGED <<faulting, slot, cmd, thread, running, done, ran, fault>>

\* Every accepted job resumes its fiber, in a failed run too.
Terminal ==
  /\ \A w \in Workers : slot[w] = 0
  /\ \A j \in Jobs : job[j] \notin Live \cup {"new"}
Next ==
  \/ \E j \in Jobs : Submit(j) \/ Cancel(j)
  \/ \E w \in Workers : Take(w) \/ Publish(w) \/ Lose(w) \/ Deliver(w)
  \/ (Terminal /\ UNCHANGED vars)
Spec ==
  /\ Init /\ [][Next]_vars
  /\ \A j \in Jobs : WF_vars(Submit(j))
  /\ \A w \in Workers : WF_vars(Take(w)) /\ WF_vars(Publish(w)) /\ WF_vars(Deliver(w))

TypeOK ==
  /\ {faulting, fault} \subseteq BOOLEAN
  /\ job \in [Jobs -> {"new", "queued", "posted", "value", "canceled", "lost", "rejected"}]
  /\ pending \in Seq(Jobs)
  /\ slot \in [Workers -> Jobs \cup {0}] /\ running \in [Workers -> Jobs \cup {0}]
  /\ cmd \in [Workers -> 0..1]
  /\ thread \in [Workers -> {"reading", "working", "dead"}]
  /\ done \in [Jobs -> BOOLEAN] /\ asked \in [Jobs -> BOOLEAN]
  /\ ran \in [Jobs -> Nat] /\ resumes \in [Jobs -> Nat]

\* Each accepted job is in exactly one place. A waiting job has a busy
\* slot whose delivery will admit it, and no free worker beside it.
Conservation ==
  /\ Len(pending) = Cardinality(Range(pending))
  /\ \A j \in Jobs : (job[j] = "queued") <=> (j \in Range(pending))
  /\ \A j \in Jobs : (job[j] = "posted") <=> (\E w \in Workers : slot[w] = j)
  /\ \A v, w \in Workers : (slot[v] = slot[w] /\ slot[v] # 0) => v = w
  /\ pending # <<>> =>
       /\ \E w \in Workers : slot[w] # 0
       /\ \A w \in Workers : ~Free(slot, w)

\* A worker never loads an empty slot or a finished job, and the loop
\* never replaces the job a worker is evaluating.
WorkerSafe ==
  \A w \in Workers :
    /\ (cmd[w] = 1 /\ thread[w] = "reading") => (slot[w] # 0 /\ ~done[slot[w]])
    /\ thread[w] = "working" =>
         (running[w] # 0 /\ running[w] = slot[w] /\ ~done[running[w]] /\ cmd[w] = 0)
    /\ thread[w] # "working" => running[w] = 0

Once ==
  \A j \in Jobs :
    /\ ran[j] <= 1
    /\ resumes[j] = (IF job[j] \in {"value", "canceled", "lost"} THEN 1 ELSE 0)
    /\ job[j] = "value" => (ran[j] = 1 /\ ~asked[j])
    /\ job[j] = "canceled" => asked[j]
    /\ job[j] \in {"new", "queued", "rejected"} => (ran[j] = 0 /\ ~done[j])

\* A compute pool fails its run exactly when a job did not get a worker.
Faulted == fault <=> (faulting /\ \E j \in Jobs : job[j] \in {"lost", "rejected"})

Before(i, j) == \E m, n \in 1..Len(pending) : m < n /\ pending[m] = i /\ pending[n] = j
Fifo ==
  [][\A i, j \in Jobs :
       (Before(i, j) /\ job'[j] = "posted") => job'[i] = "posted"]_vars
RunsAccepted == [][\A j \in Jobs : ran'[j] # ran[j] => job[j] = "posted"]_vars
RejectIsFinal ==
  [][\A j \in Jobs : (job[j] = "new" /\ job'[j] = "rejected") =>
       /\ \A w \in Workers : thread[w] = "dead" /\ slot[w] = 0
       /\ UNCHANGED <<pending, slot, cmd>>]_vars
\* A waiting job is lost only when no worker is left to run it. A failed
\* run is no reason: its releases may be the ones waiting.
StrandedOnlyWithoutWorkers ==
  [][\A j \in Jobs : (job[j] = "queued" /\ job'[j] = "lost") =>
       \A w \in Workers : thread[w] = "dead"]_vars
Settles == \A j \in Jobs : (job[j] \in Live) ~> (job[j] \notin Live)
Completes == <>Terminal
=======================================================================
