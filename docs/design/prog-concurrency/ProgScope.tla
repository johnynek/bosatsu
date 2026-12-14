------------------------- MODULE ProgScope -------------------------
EXTENDS Naturals, Sequences, TLC

\* One invocation of bracket or with_fiber, possibly inside another
\* masked acquisition or release. 1 acquires, 8 runs use, 9 releases.
\* 6 signals the child and 4 joins it, as in ProgPair.
VARIABLES mode, masked, pc, cut, body, cleanup, events, result, errors
vars == <<mode, masked, pc, cut, body, cleanup, events, result, errors>>
Terminal == pc = "done"
Interrupt == cut # "none" /\ ~masked
Init ==
  /\ mode \in {"bracket","fiber"} /\ masked \in BOOLEAN
  /\ pc = "enter" /\ cut = "none"
  /\ body = "skipped" /\ cleanup = "skipped"
  /\ events = <<>> /\ result = "pending" /\ errors = <<>>

Go(to) == pc' = to /\ UNCHANGED <<mode, masked, cut>>
Continue(to) == Go(to) /\ UNCHANGED <<body, cleanup, result, errors, events>>
Request ==
  /\ ~Terminal /\ cut = "none"
  /\ cut' = CASE masked -> "masked"
              [] pc = "enter" -> "before"
              [] pc \in {"acquire","arm","use"} -> "skip"
              [] OTHER -> "finish"
  /\ UNCHANGED <<mode, masked, pc, body, cleanup, events, result, errors>>

Enter ==
  /\ pc = "enter"
  /\ IF Interrupt
     THEN Go("done") /\ result' = "canceled" /\ UNCHANGED <<body, cleanup, events, errors>>
     ELSE Continue("acquire")
Acquire ==
  /\ pc = "acquire" /\ events' = <<1>> /\ UNCHANGED cleanup
  /\ \/ Go("arm") /\ UNCHANGED <<body, result, errors>>
     \/ /\ mode = "bracket" /\ Go("done") /\ body' = "acquireError"
        /\ result' = "error" /\ errors' = <<1>>
Use ==
  /\ pc = "use" /\ Go("settle") /\ UNCHANGED <<cleanup, result, errors>>
  /\ IF Interrupt THEN UNCHANGED <<events, body>>
     ELSE events' = Append(events, 8) /\ body' \in {"ok","error"}
Settle ==
  /\ UNCHANGED <<result, errors, body>>
  /\ \/ /\ mode = "bracket" /\ pc = "settle" /\ Go("finish")
        /\ events' = Append(events, 9) /\ cleanup' \in {"ok","error"}
     \/ /\ mode = "fiber" /\ pc = "settle" /\ Go("join")
        /\ events' = Append(events, 6) /\ UNCHANGED cleanup
     \/ /\ pc = "join" /\ Go("finish")
        /\ events' = Append(events, 4) /\ cleanup' \in {"ok","error","canceled"}
Finish ==
  /\ pc = "finish" /\ Go("done") /\ UNCHANGED <<events, body, cleanup>>
  /\ errors' = (IF body = "error" THEN <<1>> ELSE <<>>)
                \o (IF cleanup = "error" THEN <<2>> ELSE <<>>)
  /\ result' = IF errors' # <<>> THEN "error"
               ELSE IF Interrupt THEN "canceled" ELSE "ok"

Advance == Enter \/ Acquire \/ (pc = "arm" /\ Continue("use")) \/ Use \/ Settle \/ Finish
Next == Advance \/ Request \/ (Terminal /\ UNCHANGED vars)
Spec == Init /\ [][Next]_vars /\ WF_vars(Advance)

TypeOK ==
  /\ mode \in {"bracket","fiber"} /\ masked \in BOOLEAN
  /\ pc \in {"enter","acquire","arm","use","settle","join","finish","done"}
  /\ cut \in {"none","masked","before","skip","finish"}
  /\ body \in {"skipped","ok","error","acquireError"}
  /\ cleanup \in {"skipped","ok","error","canceled"}
  /\ events \in Seq(1..9) /\ errors \in Seq({1,2})
  /\ result \in {"pending","ok","error","canceled"}
Handoff ==
  Terminal =>
    /\ result # "pending"
    /\ CASE cut = "before" -> events = <<>> /\ result = "canceled"
          [] body = "acquireError" -> events = <<1>> /\ result = "error"
          [] OTHER ->
               /\ events = (IF cut = "skip" THEN <<1>> ELSE <<1,8>>)
                           \o (IF mode = "bracket" THEN <<9>> ELSE <<6,4>>)
               /\ (body = "skipped" <=> cut = "skip") /\ cleanup # "skipped"
               /\ (result = "ok" <=> ~Interrupt /\ body = "ok" /\ cleanup # "error")
    /\ (result = "error" <=> errors # <<>>)
    /\ errors = SelectSeq(<<1,2>>, LAMBDA i:
         IF i = 1 THEN body \in {"acquireError","error"} ELSE cleanup = "error")
Completes == <>Terminal
Settles == (pc = "arm") ~> (cleanup # "skipped")
Replay ==
  IF Terminal THEN PrintT(<<"scope", mode, cut, 1, body, cleanup, events, result, errors>>)
  ELSE TRUE
====================================================================
