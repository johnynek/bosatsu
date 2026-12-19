# Lean proof: fuel-free `Eval`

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
