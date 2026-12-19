---
issue: 2694
priority: 2
touch_paths:
  - docs/design/2694-recursion-checking-through-callbacks-by-parametricity.md
  - core/src/main/scala/dev/bosatsu/TypedExprRecursionCheck.scala
  - core/src/test/scala/dev/bosatsu/TypedExprRecursionCheckTest.scala
  - docs/src/main/paradox/recursion.md
  - docs/src/main/paradox/language_guide.md
  - lean_proofs/LeanProofs/ParametricCallback.lean
  - lean_proofs/LeanProofs.lean
  - lean_proofs/README.md
depends_on: []
estimated_size: L
generated_at: 2026-12-18T00:00:00Z
---

# Recursion checking through callbacks by parametricity

_Issue: #2694 (https://github.com/johnynek/bosatsu/issues/2694)_

## Summary

The recursion checker accepted a recursive call made from a callback only for
four functions it knew by name: `foldl_List`, `get_Lazy`, `eval` and
`flat_map`. This design replaces those with three rules that the checker can
justify:

1. **Parametricity.** A function that is polymorphic in `a` only hands out the
   `a` values it was handed. Read from the type alone.
2. **Local defs.** A `def` written in a recur branch keeps what the branch
   knows of the names it captures, and a parameter that every call passes a
   part of the target is a part of the target.
3. **Package flow summaries.** A top-level helper that is not polymorphic gets
   the same fact read from its body, for the defs after it in its package.

Package interfaces do not change. The four name-keyed rules are removed, and
every program they accepted is accepted by rule 1.

The work also fixes a soundness bug that was already on `main`: a recursion
lint stopped the check, so an error after it was never reported.

## Problem

`List` is an ordinary enum, and `foldl_List` an ordinary function. What made
`children.foldl_List(0, (n, c) -> n.add(size(c)))` safe was never the name: it
is that the fold can only pass the callback elements of the list it was given.
A rule keyed on names can't see that in a user's own fold, in a fold over
another container, in a loop the user writes inside the recur branch, or in a
helper written for one type. All of those were rejected, and each new library
function needed a new special case that was trusted without being checked.

## The existing rules, for reference

A `recur` match names one or more parameters of its `def` as targets. In a
branch the checker keeps a proof per target: the names known to be equal to
it, the names known to be smaller, and which constructor it has. A recursive
call is accepted when its target arguments are lexicographically smaller.
"Smaller" comes from pattern matching (a name bound inside the target), from
forcing a thunk, from the constructor-rank rule, and for `Int` from an SMT
obligation. Those rules are unchanged.

## Rule 1: parametricity

### Statement

For a call `f(args)` with `f: forall a. (A1, ..., An) -> R`, read the type as
an exchange between the caller and `f`:

- the caller supplies an `a` at each output position of an `Ai` and each input
  position of `R`;
- `f` supplies an `a` at each input position of an `Ai` (a callback's
  parameter) and each output position of `R`.

`f` can't make an `a`. If every `a` the caller supplies is a strict part of the
recur target, so is every `a` that `f` supplies.

The checker can only see that the caller supplies parts when the `a` values
sit inside an argument that is the target or a part of it, at a **content
position** of the parameter's type. So the rule applies to `a` when:

- every `Ai` that mentions `a` at a caller-supplied position mentions it only
  at content positions, and the argument there is the target or a part of it
  (a strict part when `Ai` is `a` itself);
- `a` is at no caller-supplied position of `R`.

Then lambda parameters whose type is `a` are smaller than the target, and so
is the result when `R` is `a`.

A content position is one reached through constructor fields, and through the
results of `() -> x` thunks, `Lazy` and `Eval`, which the checker already
reads as parts. A type parameter is a content parameter when it is declared
covariant and every constructor field mentions it only at content positions
(a greatest fixed point over recursive types). A type whose constructors the
package can't see has none, except `Lazy` and `Eval`, which are named.

### Why it is sound

This is the reducibility argument for System F. A term of type `forall a. T`
is in the interpretation of `T` for every candidate chosen for `a`. Choose the
set `C` of strict parts of the target, on which the def being checked
terminates by induction on the checker's well-founded order. Every other
quantified variable gets the interpretation of what it was instantiated with.

- An argument in whose type only `f` supplies `a` is in the interpretation
  whatever `C` is (monotonicity; this is where declared variance is used).
- A lambda whose parameter has type `a` is in it when its body terminates for
  parameters in `C`, which is the induction hypothesis with the parameter
  marked smaller.
- An argument in whose type the caller supplies `a` must hold only values of
  `C` there. That is the content-position condition.

So the call terminates, a result of type `a` is in `C`, and any other result
is an ordinary value because the caller supplied no `a` through `R`.

Variance is used three times. Recursive types are covariant, so the order on
parts is well founded. Monotonicity needs each constructor used at its
declared variance. And under an application of a type variable (`f[a]`) the
rule gives up, since the variance there is the instantiation's.

Existentials and higher-kinded variables only appear in the fundamental
theorem (`forall` is an intersection over candidates, `exists` a union, a
higher-kinded variable an operator on candidates). The rule's own argument
does not mention them.

### Lean

`lean_proofs/LeanProofs/ParametricCallback.lean` has two models, with no
`sorry`:

- a relational model with one type variable, lists and containers, proving
  that a parametric function called on arguments that restrict to parts only
  consults its callbacks on parts, and that a recursive `count` written
  through an arbitrary parametric fold has exactly one solution;
- a candidates model with `forall`, `exists` and type constructors with a
  declared variance, over values whose application may not terminate, proving
  monotonicity and the steps listed above.

Assumed, not proved: the abstraction theorem for the language (a term is
parametric), and that parts reached through constructor fields are smaller,
which `TrustedForceProjection` models. The file's header also states one open
obligation about fields of opaque type under the constructor-rank rule.

Lean covers rule 1 only. Rules 2 and 3 are argued below and in comments.

## Rule 2: local defs

A recur branch and the branches of the defs around it are **frames**: a def,
its targets, and a proof per target. An expression is checked with every frame
in scope, and every binder updates every frame the same way.

### Captured facts

A `def` written in a recur branch runs with the values that were in scope
where it was written, and those never change. So the frames at the `def` are
the frames its body starts with, minus what the def rebinds (its own name and
its parameters). A call from the body to an enclosing def is checked against
that def's frame. This is exactly what a lambda in the same place already
got: a local `def` is a named lambda.

### Parameter facts

Nothing is known of a parameter when a `def` is read alone. But a local `def`
that is **only called** (never used as a value, its name never rebound in its
scope or body) has all of its calls in view: the applications of its name in
its scope and in its own body. If every one of them passes a strict part of a
target at a parameter, the parameter is a strict part of that target.

- The calls in the scope are classified where they are, while the scope is
  checked.
- The body is then checked with those facts assumed, and its calls of itself
  recorded. A fact that a self call does not keep is dropped, and the body is
  checked again, until the facts assumed are the facts every call keeps.

That is induction on the calls of the local def: the first one is in the
scope, and each later one comes from a body that ran with the facts.

The checker starts with the facts from the continuation. If those facts hold
through self calls, it uses that check directly. A failed proof with assumed
facts needs no second check without them. The facts strengthen enclosing
frames, while the reachable callback rule reads the local def's own frame.
The continuation is checked once.

## Rule 3: package flow summaries

For a top-level `def g(p0, ..., pn)`, a source parameter `s` and a callback
parameter `fn` have a flow when every value `fn` is applied to is `s` or a part
of `s`. A call `g(.., e, .., x -> body, ..)` then hands the lambda only parts
of `e`, which is what a polymorphic type would have said, and the call is
checked by rule 1 with a flow built from the body instead of the type.

The flow holds when, in the body of `g`:

1. `fn` is never rebound, and is used only as the function of a call, or as
   the argument at its own position in a call of `g` itself. So the function
   the caller passed is applied only by those calls.
2. At every call `fn(a0, ..)`, the argument at the binder's position is `s` or
   a part of `s`.
3. At every call of `g` itself, the argument at `s`'s position is `s` or a
   part of `s`.

By induction on the depth of the calls of `g` running when the function is
applied: a call in this body applies it to a part of this `s` (2), and a call
of `g` from this body applies it to parts of its own `s`, which is a part of
this one (3). This is a property of every step `g` takes. It does not depend
on `g` terminating, and `g`'s own check is unchanged.

Conditions 2 and 3 are checked with the machinery of rule 2: while `g` is
checked it carries one extra frame per parameter that is not a function, in
which that parameter is the target. Such a frame never learns the parameter's
constructor, so the constructor-rank rule finds nothing in it and "smaller"
there means "part". A local loop inside `g` gets parameter facts in these
frames like any local def.

If `fn` may be applied to `s` itself, the caller's argument must be a strict
part of its target.

Summaries are kept in the checker's top-level state as the package's lets are
checked in order, and are dropped when the name is bound again. They are not
exported: another package sees the type alone. This was a requirement: the
interface a package exports must not grow a per-function summary.

## Lints are not errors

Recursion lints (`recur` whose self calls are all tail calls, `recur` or
`loop` with no self call) were returned through the same failing channel as
errors. The check stops at its first failure, so:

- on `main`, an error after a linted local def was never reported, and with
  `--warn` the package compiled;
- with rule 2, a local def whose facts were not a fixed point was accepted
  when the only thing left to report was a lint.

The check now carries errors only, and the type says so (`Checked`). Lints are
computed by the existing pure lint walk, for a top-level let that passed. A
let with an error reports the error; a let with none reports all of its
lints.

## Implementation notes

All in `TypedExprRecursionCheck.scala`.

- `ParamFlow`, `ParametricFlow`: the flows of a type, cached per type.
- `TargetScope`: what the classifiers read. `InDefRecurred` is one, and so is
  `FlowSource`, a helper's parameter standing as a target for rule 3. A
  `FlowSource` is not a checker state and can't be the frame of a recursive
  call.
- `Frame`, `FrameKey`, `withFrameProofs`: every binder site goes through one
  function that updates every frame and restores them at the end of the
  scope.
- `TrackedCalls`, `FlowSummary`: the two recorders. They are mutable because
  a check does not return what it saw: its state is restored at the end of
  each scope, and a failing check returns only its errors. Each has one owner
  that starts it, snapshots it before an attempt and restores it after.
- `TopLevel.bodyFlows`: the package's summaries, threaded through the fold
  over the lets.

## Testing

- Unit tests for each rule: accepted programs, and attacks that must be
  rejected. Every attack is a program that does not terminate, or that hands
  the callback a value that is not a part.
- Two adversarial hunts by an independent agent with the built CLI: 56 probes
  against rule 1, and 37 against rules 2 and 3. Each accepted probe was
  evaluated to see that it terminates. The first hunt found that a type with
  two contravariant wrappers was read as a content position (fixed: content
  parameters must be declared covariant). Neither found a program that is
  accepted and does not terminate.
- An independent code review found the lint bug above.
- Mutation: 44 conditions of the rules were each taken out alone and the
  suite rerun, to see that a test fails for it. 18 had no such test. Thirteen
  now have one. For seven of those the mutant accepted a program that does
  not terminate: a callback handed on at another position, an `a` supplied
  through the result, an `a` under a type constructor variable, a result that
  is not the variable, a parameter that is only sometimes the target read as
  equal to it, and a reachable function's callback binder read as smaller for
  an outer def (two conditions). One condition could never be true and is
  removed, and one that was written twice is now written once. The other four
  are listed below.

## Cautious choices

These conditions reject programs that no known argument shows to be unsafe.
Each is the simpler statement to prove, and each has a test, so loosening one
is a visible decision:

- a flow source's frame never learns its parameter's constructor, so a value
  that is smaller only by the constructor-rank rule is not a "part" for a flow
  summary;
- a def has no flows while it is checked, including a polymorphic local def
  whose result would be one of its arguments;
- a local def whose name is bound again in its scope gets no parameter facts,
  and a callback parameter that is bound again in the helper is not a
  callback: then "the applications of the name" are exactly the calls;
- a helper that fails its own check has no flow, since its body was not read
  to the end.

Four conditions have no test, and say why where they are written: nothing
under a `forall` or `exists` in a parameter's type is read as content
(cautious, like the above, but no program in the suite depends on it); the
test that a quantified variable has kind `Type` only saves work; a name of
this package that is a def being checked has no flows even as a global, which
the type checker does not produce for a def's own name; and the binders of a
`Loop` node count as rebinding a name, a node that is only made after this
check.

## Limits

These are rejected today and could be accepted later:

- a local def passed as a callback gets no parameter facts;
- a local def that reaches the recursion only through another local def's
  parameter (`def relay(y): go(y)`);
- a tuple scrutinee `match (l, r)` gives the outer frames no facts;
- helpers that return a part of their argument (no result summaries), and a
  mapped list (`fields.map_List(((_, v)) -> v)` is not a part of `fields`);
- a flow where the callback may see the argument itself does not compose
  through a second helper;
- only top-level defs with one parameter group and callback parameters of a
  function type are summarized;
- a helper in another package needs a polymorphic type.

When the facts hold on the first pass, each nested def body is checked once.
Each later round of an outer def's fixed point can revisit the nested defs
under the reduced facts.

## Non-goals

- Changing package interfaces or what is serialized.
- Changing `Int` recursion, lexicographic targets or the constructor-rank
  rule.
