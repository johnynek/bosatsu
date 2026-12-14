-------------------------- MODULE ProgCleanup --------------------------
EXTENDS Naturals, Sequences

\* A nested with_dir / replace_file_at. Write includes flush.
\* "failed" chooses the operations that would fail if attempted.
Ops == {"dir", "stage", "write", "close", "rename", "unlink", "closeDir"}
Releases == {"close", "unlink", "closeDir"}
VARIABLES failed, s
vars == <<failed, s>>
Init ==
  /\ failed \in SUBSET Ops
  /\ s = [pc |-> "begin", requests |-> 0, stack |-> <<>>,
          entered |-> <<>>, history |-> <<>>, errors |-> <<>>, result |-> "pending"]

Canceled == s.requests > 0
Terminal == s.pc = "done"
Attempted(op) == \E k \in 1..Len(s.history) : s.history[k] = op
Succeeded(op) == Attempted(op) /\ op \notin failed

\* Submitting leaves a distinct state for the callback. A failed submission
\* is the same logical result as an error callback with no outstanding IO.
Go(to) == s' = [s EXCEPT !.pc = to]
Complete(to) ==
  s' = [s EXCEPT !.pc = to,
                 !.history = Append(@, s.pc),
                 !.errors = IF s.pc \in failed THEN Append(@, s.pc) ELSE @]
Acquire ==
  CASE s.pc = "begin" -> Go(IF Canceled THEN "unwind" ELSE "dir")
    [] s.pc = "dir" -> Complete(IF "dir" \in failed THEN "unwind" ELSE "armDir")
    [] s.pc = "armDir" ->
         s' = [s EXCEPT !.stack = <<"closeDir">> \o @, !.pc = "beforeStage"]
    [] s.pc = "beforeStage" -> Go(IF Canceled THEN "unwind" ELSE "stage")
    [] s.pc = "stage" -> Complete(IF "stage" \in failed THEN "unwind" ELSE "armFile")
    [] s.pc = "armFile" ->
         s' = [s EXCEPT !.stack = <<"close", "unlink">> \o @, !.pc = "body"]
    [] s.pc = "body" -> Go(IF Canceled THEN "unwind" ELSE "write")
    [] s.pc = "write" -> Complete("unwind")
    [] OTHER -> FALSE

\* Treat submission of rename as the commit decision. Keep the unlink
\* obligation until success is known, even if cancellation arrives meanwhile.
Unwind ==
  /\ s.pc = "unwind"
  /\ IF s.stack = <<>>
     THEN s' = [s EXCEPT !.pc = "done",
               !.result = IF s.errors # <<>> THEN "error"
                          ELSE IF Canceled THEN "canceled" ELSE "ok"]
     ELSE IF Head(s.stack) = "unlink" /\ ~Canceled /\ s.errors = <<>>
          THEN Go("rename")
          ELSE s' = [s EXCEPT !.pc = Head(s.stack), !.stack = Tail(@),
                             !.entered = Append(@, Head(s.stack))]

Commit ==
  /\ s.pc = "rename"
  /\ IF "rename" \in failed THEN Complete("unwind")
     ELSE s' = [s EXCEPT !.pc = "unwind", !.stack = Tail(@),
                        !.history = Append(@, "rename")]

Advance ==
  /\ UNCHANGED failed
  /\ (Acquire \/ Unwind \/ Commit \/ (s.pc \in Releases /\ Complete("unwind")))
Request ==
  /\ ~Terminal /\ s.requests < 2
  /\ s' = [s EXCEPT !.requests = @ + 1] /\ UNCHANGED failed
Next == Advance \/ Request \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ s.pc \in Ops \cup {"begin","armDir","beforeStage","armFile","body","unwind","done"}
  /\ s.stack \in Seq(Releases) /\ s.entered \in Seq(Releases) /\ s.requests \in 0..2
  /\ s.history \in Seq(Ops) /\ s.errors \in Seq(Ops)
  /\ s.result \in {"pending","ok","error","canceled"}

\* Derive obligations from actual successful callbacks independently
\* of the implementation stack. A failed release still counts as attempted.
Required ==
  IF Succeeded("stage")
  THEN IF Succeeded("rename") THEN <<"close", "closeDir">>
       ELSE <<"close", "unlink", "closeDir">>
  ELSE IF Succeeded("dir") THEN <<"closeDir">> ELSE <<>>
Completed == SelectSeq(s.history, LAMBDA op: op \in Releases)
Prefix(a, b) == Len(a) <= Len(b) /\ a = SubSeq(b, 1, Len(a))
CleanupOrder ==
  /\ Prefix(s.entered, Required) /\ Prefix(Completed, s.entered)
  /\ Len(s.entered) = Len(Completed) + (IF s.pc \in Releases THEN 1 ELSE 0)
  /\ Terminal => s.entered = Required /\ Completed = Required
NoReplay ==
  \A i, j \in 1..Len(s.history) : i # j => s.history[i] # s.history[j]
SafeCommit ==
  /\ (s.pc = "rename" \/ Attempted("rename")) =>
        Succeeded("stage") /\ Succeeded("write") /\ Succeeded("close")
  /\ Succeeded("rename") => ~Attempted("unlink")
  /\ (Terminal /\ s.result = "ok") => Succeeded("rename")
NoNewWorkAfterCancel ==
  [][Canceled => (s'.pc \in {"dir","stage","write","rename"} => s'.pc = s.pc)]_vars
FailureOrder ==
  /\ s.errors = SelectSeq(s.history, LAMBDA op: op \in failed)
  /\ Terminal => s.result = IF s.errors # <<>> THEN "error"
                            ELSE IF Canceled THEN "canceled" ELSE "ok"
ProgressPossible == Terminal \/ ENABLED Advance
Completes == <>Terminal
Entered(op) == \E k \in 1..Len(s.entered) : s.entered[k] = op
ReleasesEntered ==
  /\ Succeeded("dir") ~> Entered("closeDir")
  /\ Succeeded("stage") ~> Entered("close")
  /\ Succeeded("stage") ~> (Entered("unlink") \/ Succeeded("rename"))
========================================================================
