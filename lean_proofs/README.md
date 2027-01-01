# Lean proofs for Bosatsu

## Fuel-free `Eval` and trusted projections

This directory contains a machine-checked Lean proof for a `RunEval` / `RunStack`
interpreter that does **not** take a fuel argument.

It also contains a small proof that extending structural descent with trusted
thunk/Lazy force steps preserves well-foundedness (`TrustedForceProjection`).

There is also a follow-on proof that adding trusted `Eval::eval` steps remains
well-founded, and that the `flat_map` callback binder is just the evaluated
input (`TrustedEvalProjection`).

The proof uses a minimal sound extension: each continuation frame carries a static
output-work bound (`BFn α β wOut wFn` with `wOut < wFn`).

With that bound, the evaluator is accepted by Lean using a well-founded `rank`
measure, proving termination of `runLoop`.

It also contains a second proof over a naive `Eval`:

- all values of this `Eval` shape terminate semantically (`terminates_all`)
- if `Eval` terminates semantically (`Evaluates`), then there exists some finite
  fuel `n` such that `runFuel n` returns `some v`
- this is packaged as `exists_fuel_of_terminates` and
  `exists_fuel_if_total`, with direct corollary `exists_fuel_for_all`

## Recursion through function fields

[FunctionFieldProjection](LeanProofs/FunctionFieldProjection.lean) models
the function field rule in the
[checker](../core/src/main/scala/dev/bosatsu/TypedExprRecursionCheck.scala).

```bosatsu
enum Foo:
  Done(result: Int)
  More(foo: Int, fn: Int -> Foo)

def run(t: Foo) -> Int:
  loop t:
    case Done(n): n
    case More(x, fn): run(fn(x))
```

**Fixed domain.** For an inductive type with a field `fn: X -> Foo`, where
`X` is independent of `Foo`, structural induction gives a hypothesis for
**every** `fn(y)` with `y: X`. In the example even `fn(0)` is a child. The
function can compute that child on demand. It need never have been allocated
inside the parent. A thunk is the case with one possible input.

`wellFoundedChild` proves this relation well-founded. Lean also accepts
`run` by structural recursion. Unlike `TrustedForceProjection`, this proof
needs no hidden height. In fact `noNatRank` rules out a decreasing natural
number for the full relation when `X = Nat`. One node can send each `n` to a
chain of depth `n`, though every path terminates.

**Hidden domain.** Replace the second constructor with
`More[x](foo: x, fn: x -> Foo)`. The producer chooses the type, possibly
`Foo` itself. `Packed.layer_more` models the hidden type as a predicate
`X`. For any predicate `P` interpreting the recursive positions, the package
guarantees `X(foo)` and that `fn` maps every input in `X` to a result in
`P`. So `fn(foo)` terminates with a result in `P`. Conversely, that one
application suffices in this model by choosing the singleton predicate
`X(y) = (y = foo)`. This is exactly the guarantee of `() -> fn(foo)`.
`Packed.guaranteed_input_iff` proves that only the stored value is
guaranteed to work based on the package shape alone.
`Packed.wellFoundedStep` proves descent, and `Packed.member_iff_runs` shows
that membership in the inductive interpretation coincides with a finite
evaluation of this loop.

**Testing a rule.** `Projects` asks whether, for every `P`, observing one
constructor layer with recursive positions interpreted by `P` suffices to
put each proposed child in `P`. Taking `P` to mean accessibility proves
well-foundedness. Projections passing this test for the same interpretation
can be combined. Checking only that the result has type `Foo` would also
let the identity function pass.

For example, accepting any application of a smaller function would admit
this loop with `bad(Relay(x -> x))`. Here the caller chooses `a = Relay`.

```bosatsu
struct Relay(f: forall a. a -> a)

def bad(t: Relay) -> Int:
  loop t:
    case Relay(f): bad(f(t))
```

**Constructor rank.** `wellFoundedBelow` proves that the child relation
can be extended by transitivity and rebuilding earlier constructors, if
every observable child of a rebuilt value is smaller than the old value.
This also works for infinitely many children. Use one relation across all
type arguments of the recursive family, including children reached by
callbacks.

`Family.wellFoundedMixed` puts the rules together for a family of nodes
indexed by their type arguments. Each node can expose children by applying
the function field and by passing values to a callback on the stored
input. The indices can change at each step. The proof uses a single
inductive interpretation for both kinds of child, then adds rank steps.

One regression test for constructor ranking is to add
`Seed(ident: forall a. a -> a)` after the existential `More`. In the
`Seed(ident)` branch, `run(More(t, ident))` must still fail even though
`More` comes earlier. Starting at `t = Seed(x -> x)`, that call followed
by `run(fn(foo))` would return to `run(t)`. In `T[a]` with the constructor
`More[b](foo: a, fn: a -> T[b])`, polymorphic recursion can do the same
thing by choosing `a := T[a]` at the rank step. `rankFieldsMayHoldTarget`
checks inputs hidden by either kind of variable.

**Scope.** The theorems establish semantic rules. They assume that Bosatsu
values have the inductive interpretation and that the checker's field and
callback analyses account for every observable child. They do not verify
the Scala implementation. Bosatsu's covariance check also allows shapes
outside the fixed-domain proof, such as `(Foo -> Int) -> Foo`.
`Family.callback` relates only deliveries on the stored input. A value the
caller supplies apart from the target, through another parameter or a
returned function, is outside the model. The checker guards that case in
`reachableCallbackRuleApplies`.

## Inhabitedness

There is also a model of the inhabitedness checker
(`core/src/main/scala/dev/bosatsu/Inhabitedness.scala`, `Analyzer.checkType`)
in `Inhabitedness`:

- `check` is an executable model of `checkType`: data types with type
  parameters and existential constructor variables, function types, `forall`
  and `exists`, bound variables, the `seen` cycle rule, the two-state
  abstraction of quantified variables, and the `MaxQuantifierVars` cap
- `sem` says which closed types have values (finite constructor trees, total
  functions, `forall` instantiation, `exists` packing), relative to a `Model`
  of the environment
- `uninhabited_sound`: if `check` says Uninhabited, the type has no value
- `example_P_has_no_value`: `struct P(f: (P -> Never) -> Never)` has no value,
  through the cycle rule and function arguments, and `exampleModel` shows the
  `Model` hypotheses hold for that environment
- the "Assumptions" section at the end of the file lists what the proof
  assumes about the rest of Bosatsu. The model is of the search-based
  checker from before johnynek/bosatsu#2520, which could confuse a
  constructor's existential with an outer variable of the same name
  (`capture_example`). The Scala checker now solves data types as a least
  fixed point over keys that name no stated variable, which the proof does
  not cover yet

## Parametric callbacks

`ParametricCallback` models the recursion checker's parametricity rule: a
function of type `forall a. (A1, ..., An) -> R` only hands out values of type
`a` that were handed to it, so when the caller supplies only strict parts of
the recur target, callback binders and results of type `a` are parts too.

- `Ty.call_restricts`: a parametric function called on arguments that restrict
  to parts computes what it computes at the type of parts, so its callbacks
  are only consulted on parts
- `Example.count_eq`, `Example.count_unique`: a recursive def over a tree,
  written through an arbitrary parametric fold of the children, has exactly
  one solution, built by well founded recursion on children only
- `Candidates.mono` and the theorems after it: the same rule for types with
  `forall`, `exists` and type constructors with declared variance, over values
  whose application may not terminate
- the file's header says how these fit a proof for the language, and what is
  assumed: the abstraction theorem (a term is parametric), and that parts
  reached through constructor fields are smaller
- not modeled: the checker's rules for local defs and for helpers of the same
  package, which give the same conclusion from a def's calls and body instead
  of a type. Their arguments are in
  `docs/design/2694-recursion-checking-through-callbacks-by-parametricity.md`

Run locally:

```bash
./setup.sh
```
