--------------------------- MODULE ProgPool ---------------------------
EXTENDS Naturals, Sequences, FiniteSets

\* A bounded worker pool as the C runtime builds it. The loop gives a
\* worker its job by raising a count under that worker's lock and
\* signaling its condition, on which an idle worker sleeps. Every worker
\* reports through one socket that the pool owns, with a byte that names
\* its slot. As in ProgRoot that report is only a hint: the pool's poll
\* callback checks the slot a byte names exactly as that slot's watchdog
\* does, so Deliver stands for either and no property here depends on
\* the byte arriving. This model adds what a pool needs: several slots,
\* a loop-owned FIFO of jobs waiting for a slot, withdrawal by
\* cancellation, the loss of a worker, and a shutdown that wakes and
\* joins every worker before it closes the socket they share.
\*
\* The model uses four facts from the POSIX contract of a condition
\* variable. A wait gives up the lock and blocks in one step with respect
\* to a thread that takes the lock and then signals, so Sleep is one
\* action. A signal has no effect unless a thread is blocked, and is not
\* remembered, so Signal changes only a sleeper and the count carries the
\* command. A wait can return with no signal, and Darwin can return an
\* error the same way, so Spurious is always possible. A wait returns
\* holding the lock, so a woken worker looks at the count again before it
\* does anything. Each condition has one waiter.
\* Three fibers submit one job each to at most two workers.
Jobs == 1..3
Workers == 1..2

VARIABLES faulting, \* a compute pool: a lost job fails the run, which then unwinds
          job,      \* the loop's record of each submission
          pending,  \* accepted jobs waiting for a slot
          slot,     \* the job posted to each worker
          cmd,      \* commands that worker has not taken, under its lock
          stop,     \* the worker was told to exit, under the same lock
          thread, running, done, \* the worker and its job's published flag
          asked,    \* cancellation reached the submitting fiber
          ran, resumes, fault,
          phase, joined, \* shutdown, and the workers it has joined
          channel   \* the socket every worker reports through, and the
                    \* lock they send under, are not yet released
shut == <<stop, phase, joined, channel>>
vars == <<faulting, job, pending, slot, cmd, thread, running, done, asked,
          ran, resumes, fault, shut>>

Live == {"queued", "posted"}
Gone == {"exited", "dead"}
Free(s, w) == thread[w] # "dead" /\ s[w] = 0
\* Signaling a condition moves its sleeper back to the lock, where it
\* looks at the count and the stop flag again.
Signal(t, set) == [w \in Workers |-> IF w \in set /\ t[w] = "asleep" THEN "awake" ELSE t[w]]
First(set) == CHOOSE w \in set : \A v \in set : w <= v
Range(q) == {q[n] : n \in 1..Len(q)}

\* A worker whose thread never started is lost from the start. A pool
\* that could not open its socket starts none, which is the case here
\* where every worker is lost.
Init ==
  /\ faulting \in BOOLEAN /\ fault = FALSE
  /\ thread \in [Workers -> {"awake", "dead"}]
  /\ job = [j \in Jobs |-> "new"] /\ pending = <<>>
  /\ slot = [w \in Workers |-> 0] /\ cmd = [w \in Workers |-> 0]
  /\ running = [w \in Workers |-> 0]
  /\ done = [j \in Jobs |-> FALSE] /\ asked = [j \in Jobs |-> FALSE]
  /\ ran = [j \in Jobs |-> 0] /\ resumes = [j \in Jobs |-> 0]
  /\ stop = [w \in Workers |-> FALSE] /\ joined = [w \in Workers |-> FALSE]
  /\ phase = "run" /\ channel = TRUE

\* Post to the first free worker. With none free, wait behind a busy one.
\* With no worker that can ever run the job, fail before recording it.
Submit(j) ==
  /\ job[j] = "new"
  /\ LET free == {w \in Workers : Free(slot, w)}
     IN IF free # {}
        THEN /\ slot' = [slot EXCEPT ![First(free)] = j]
             /\ cmd' = [cmd EXCEPT ![First(free)] = @ + 1]
             /\ thread' = Signal(thread, {First(free)})
             /\ job' = [job EXCEPT ![j] = "posted"]
             /\ UNCHANGED pending
        ELSE IF \E w \in Workers : slot[w] # 0
        THEN /\ pending' = Append(pending, j)
             /\ job' = [job EXCEPT ![j] = "queued"]
             /\ UNCHANGED <<slot, cmd, thread>>
        ELSE /\ job' = [job EXCEPT ![j] = "rejected"]
             /\ UNCHANGED <<pending, slot, cmd, thread>>
  \* A compute job that no worker can ever run is a lost wait as well.
  /\ fault' = (fault \/ (faulting /\ job'[j] = "rejected"))
  /\ UNCHANGED <<faulting, running, done, asked, ran, resumes, shut>>

\* A worker holds its lock whenever it looks at the count and the stop
\* flag, so each of the next three steps is atomic. One command
\* authorizes one job: the worker takes it and then loads its slot.
Take(w) ==
  /\ thread[w] = "awake" /\ cmd[w] = 1 /\ ~stop[w]
  /\ cmd' = [cmd EXCEPT ![w] = 0]
  /\ thread' = [thread EXCEPT ![w] = "working"]
  /\ running' = [running EXCEPT ![w] = slot[w]]
  /\ UNCHANGED <<faulting, job, pending, slot, done, asked, ran, resumes, fault, shut>>

\* With nothing to do the worker waits on its condition, which gives up
\* the lock in the same step.
Sleep(w) ==
  /\ thread[w] = "awake" /\ cmd[w] = 0 /\ ~stop[w]
  /\ thread' = [thread EXCEPT ![w] = "asleep"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, shut>>

\* A condition wait can return although nobody signaled. The C worker
\* treats an error from the wait the same way until it persists, which is
\* then Lose.
Spurious(w) ==
  /\ thread[w] = "asleep"
  /\ thread' = [thread EXCEPT ![w] = "awake"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, shut>>

Exit(w) ==
  /\ thread[w] = "awake" /\ stop[w]
  /\ thread' = [thread EXCEPT ![w] = "exited"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, shut>>

\* The flag belongs to the job. After setting it the worker touches only
\* the pool's socket and its own lock, so the loop may post the next job
\* at once.
Publish(w) ==
  /\ thread[w] = "working"
  /\ done' = [done EXCEPT ![running[w]] = TRUE]
  /\ ran' = [ran EXCEPT ![running[w]] = @ + 1]
  /\ thread' = [thread EXCEPT ![w] = "notifying"]
  /\ running' = [running EXCEPT ![w] = 0]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, asked, resumes, fault, shut>>

\* The send on the shared socket, under the lock the pool's workers send
\* under. A worker holds that lock for this one step and takes no other
\* meanwhile. Whether the byte arrives does not matter here.
Notify(w) ==
  /\ thread[w] = "notifying"
  /\ thread' = [thread EXCEPT ![w] = "awake"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, shut>>

\* Registration with the collector, the lock or the condition wait can
\* fail. The worker records the failure and returns.
Lose(w) ==
  /\ thread[w] \in {"awake", "asleep"}
  /\ thread' = [thread EXCEPT ![w] = "dead"]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, shut>>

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
        /\ cmd' = [v \in Workers |-> IF s[v] # cleared[v] THEN cmd[v] + 1 ELSE cmd[v]]
        /\ thread' = Signal(thread, {v \in Workers : s[v] # cleared[v]})
        /\ pending' = SelectSeq(q, LAMBDA i : i \notin stranded)
        /\ job' = [i \in Jobs |->
                     IF i = j THEN out
                     ELSE IF i \in stranded THEN "lost"
                     ELSE IF \E v \in Workers : s[v] = i THEN "posted" ELSE job[i]]
        /\ resumes' = [i \in Jobs |->
                         IF i \in stranded \cup {j} THEN resumes[i] + 1 ELSE resumes[i]]
        /\ fault' = (fault \/ (faulting /\ (lost \/ stranded # {})))
  /\ UNCHANGED <<faulting, running, done, asked, ran, shut>>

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
  /\ UNCHANGED <<faulting, slot, cmd, thread, running, done, ran, fault, shut>>

\* Every accepted job resumes its fiber, in a failed run too.
Terminal ==
  /\ \A w \in Workers : slot[w] = 0
  /\ \A j \in Jobs : job[j] \notin Live \cup {"new"}

\* The loop returns once no slot holds a job and no fiber has one left to
\* submit: a busy slot's watchdog and a ready fiber each keep it running.
\* A worker can still owe the send for a job its watchdog delivered.
Finish ==
  /\ phase = "run"
  /\ \A w \in Workers : slot[w] = 0
  /\ \A j \in Jobs : job[j] # "new"
  /\ phase' = "stopping"
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, thread, running, done, asked,
                 ran, resumes, fault, stop, joined, channel>>

\* Shutdown takes the workers in order. It sets the flag under the
\* worker's lock, signals, and waits for the thread to return. Only then
\* does it destroy that worker's lock and condition.
Stop(w) ==
  /\ phase = "stopping" /\ ~stop[w]
  /\ \A v \in Workers : v < w => joined[v]
  /\ stop' = [stop EXCEPT ![w] = TRUE]
  /\ thread' = Signal(thread, {w})
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, running, done, asked,
                 ran, resumes, fault, phase, joined, channel>>

Join(w) ==
  /\ stop[w] /\ ~joined[w] /\ thread[w] \in Gone
  /\ joined' = [joined EXCEPT ![w] = TRUE]
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, thread, running, done, asked,
                 ran, resumes, fault, stop, phase, channel>>

\* The slots that held the locks are freed later still, once the loop
\* has closed.
Close ==
  /\ phase = "stopping" /\ \A w \in Workers : joined[w]
  /\ phase' = "closed" /\ channel' = FALSE
  /\ UNCHANGED <<faulting, job, pending, slot, cmd, thread, running, done, asked,
                 ran, resumes, fault, stop, joined>>

Next ==
  \/ \E j \in Jobs : Submit(j) \/ Cancel(j)
  \/ \E w \in Workers :
       \/ Take(w) \/ Sleep(w) \/ Spurious(w) \/ Exit(w) \/ Publish(w) \/ Notify(w)
       \/ Lose(w) \/ Deliver(w) \/ Stop(w) \/ Join(w)
  \/ Finish \/ Close
  \/ (phase = "closed" /\ UNCHANGED vars)
Spec ==
  /\ Init /\ [][Next]_vars
  /\ \A j \in Jobs : WF_vars(Submit(j))
  /\ \A w \in Workers :
       /\ WF_vars(Take(w)) /\ WF_vars(Publish(w)) /\ WF_vars(Notify(w)) /\ WF_vars(Deliver(w))
       /\ WF_vars(Exit(w)) /\ WF_vars(Stop(w)) /\ WF_vars(Join(w))
  /\ WF_vars(Finish) /\ WF_vars(Close)

TypeOK ==
  /\ {faulting, fault, channel} \subseteq BOOLEAN
  /\ phase \in {"run", "stopping", "closed"}
  /\ stop \in [Workers -> BOOLEAN] /\ joined \in [Workers -> BOOLEAN]
  /\ job \in [Jobs -> {"new", "queued", "posted", "value", "canceled", "lost", "rejected"}]
  /\ pending \in Seq(Jobs)
  /\ slot \in [Workers -> Jobs \cup {0}] /\ running \in [Workers -> Jobs \cup {0}]
  /\ cmd \in [Workers -> Nat]
  /\ thread \in [Workers -> {"awake", "asleep", "working", "notifying", "exited", "dead"}]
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
\* never replaces the job a worker is evaluating. A worker has at most one
\* command. A worker told to exit has none left, so it does not matter
\* that it looks at the stop flag first.
WorkerSafe ==
  \A w \in Workers :
    /\ cmd[w] <= 1
    /\ (cmd[w] = 1 /\ thread[w] \in {"awake", "asleep", "notifying"}) =>
         (slot[w] # 0 /\ ~done[slot[w]])
    /\ thread[w] = "working" =>
         (running[w] # 0 /\ running[w] = slot[w] /\ ~done[running[w]] /\ cmd[w] = 0)
    /\ thread[w] # "working" => running[w] = 0
    /\ (stop[w] /\ thread[w] # "dead") => cmd[w] = 0

\* No worker sleeps through a command or the order to exit.
NoLostWakeup ==
  \A w \in Workers : thread[w] = "asleep" => (cmd[w] = 0 /\ ~stop[w])

\* With every slot empty no job is waiting either, so shutdown leaves no
\* job behind. A worker that still owes a send has the socket to send on.
\* A joined worker has returned, so its lock and condition can be
\* destroyed, and once the socket is closed and the slots can be freed
\* every worker has.
Ownership ==
  /\ phase # "run" => Terminal
  /\ \A w \in Workers :
       /\ thread[w] = "notifying" => channel
       /\ joined[w] => thread[w] \in Gone
       /\ phase = "closed" => thread[w] \in Gone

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
Completes == <>(phase = "closed")
=======================================================================
