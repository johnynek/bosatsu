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
- `WModel` is what the soundness proof uses of a `Model`: worlds whose
  assumptions were made at a prefix of the current variables, and the data
  types of a fragment. `WModel.uninhabited_sound` is the general theorem, and
  every `Model` is a `WModel`
- `InhabitednessModels` asks which environments have a semantics:
  `cex_no_model` shows that `enum U: UA` with
  `enum T: C1[x](t: T, w: x -> Int), C0[x](u: U, v: x)` has no `Model`, so
  `uninhabited_sound` for a `Model` says nothing there; `goodModel` builds a
  `WModel` as a least fixed point for every environment whose constructors
  have no existentials and whose fields have no quantifiers and no data type
  or type parameter in a function argument; `good_uninhabited_sound` is
  soundness there with no assumed semantics
- the "Assumptions" section at the end of the file lists what the proof
  assumes about the rest of Bosatsu. The model is of the search-based
  checker from before johnynek/bosatsu#2520, which could confuse a
  constructor's existential with an outer variable of the same name
  (`capture_example`). The Scala checker now solves data types as a least
  fixed point over keys that name no stated variable, which the proof does
  not cover yet

There is a scaffold for the soundness of the whole language, for a core
calculus:

- `Core` defines a cut-down `TypedExpr` (functions, `forall` and `exists`,
  data constructors, a match with one optional branch per constructor, and
  `fix` for a `def` with `recur`), an interpreter `eval` with fuel that returns
  a value, `timeout` or `wrong`, and the judgment `Checked`: typed, total
  matches, structural recursion. A branch may be omitted exactly when the
  inhabitedness checker calls its constructor Uninhabited (`Omit`)
- `CoreSoundness` proves the theorems we want from the hypotheses in `Hyps`:
  `never_crashes`, `terminates`, `uninhabited_no_program`, `no_bottom` and
  `no_cast`. The proofs are complete; what is owed is the fields of `Hyps`,
  and `CoreGoal` is the statement that pays all of it for first-order good
  environments. `omit_sound` (an omitted branch has no value to take it) is
  proved from the checker's soundness theorem
- `CoreExamples` checks and runs three programs (the polymorphic identity, a
  structurally recursive `double`, and a match with an omitted branch), so the
  definitions are not vacuous

Run locally:

```bash
./setup.sh
```
