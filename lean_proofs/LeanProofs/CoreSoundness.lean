import LeanProofs.Core
import LeanProofs.InhabitednessModels

namespace Core

open Inhabitedness

/-!
# Soundness of the core calculus, as a scaffold

The theorems at the end of this file are the ones we want of Bosatsu, for the
core calculus of `Core`:

* `never_crashes` and `terminates`: a checked program never crashes and always
  finishes, so the only failures left are a bug in the program's own logic and
  running out of memory;
* `uninhabited_no_program`: if the inhabitedness checker calls a type
  Uninhabited, no checked program has that type;
* `no_bottom` and `no_cast`: no checked program has the type `forall a. a` or
  `forall a b. a -> b`.

They are proved here, but from hypotheses: the fields of `Hyps`. Each field is
a statement that is believed and not yet proved. The proofs in this file are
complete (`#print axioms` shows no `sorryAx`), so the debt is exactly that
list, and paying it is proving a field for a class of environments and
deleting it from the hypotheses of that class. `Hyps.ofGood` is the first
step: for the environments of `InhabitednessModels.EnvGood` the semantics is
built, and three statements remain.

## What is assumed

1. `Hyps.model`, `Hyps.model_lfp`: the least fixed point of the data type
   equations is a semantics the checker's soundness proof applies to
   (`WModel`). Proved for good environments (`goodModel`).
2. `TypedSem`: a checked program of an admissible type gives a value of that
   type in the semantics. This is the fundamental lemma of the
   proposition-valued model. Its hard cases are `fix` (induction on values),
   `tapp` (a substitution lemma for the least fixed point) and an omitted
   branch (`omit_sound`, proved below).
3. `Terminates` and `Safe`: the fundamental lemma of a model of values. The
   two models have to be glued, because an omitted branch is safe only when
   the constructor has no value, which the value model alone cannot show for
   a type like `(forall a. Either[a, a -> Never]) -> Never`.

## What could make an assumption false

A field of `Hyps` that is false for an environment makes every theorem here
say nothing about it. Known limits of the current statements:

* `TypedSem` is stated for an admissible final type only. A program may use
  other types on the way, and the least fixed point is not the right meaning
  of every one of them: `Box[Never -> Stream]` has a value (`Box` of the
  function with no cases), but `lfpW` has it empty, because a function
  argument is not read covariantly. Proving `TypedSem` needs either the right
  meaning for those types or a restriction of the program to the fragment.
* `Omit` is only accepted at argument lists in `P`, where the checker's
  answer is proved.
* Type variables are first order (`NoVarApp`, `EnvFO`).
* The environment has to be one where recursion in types is covariant;
  `EnvGood` is much stronger than that.
* Nothing here relates the Scala compiler to `Checked`. That needs a model of
  `TypeValidator`, `TotalityCheck` and the recursion check, or a checker in
  Lean run on the compiler's output.

## Keeping the statements honest

The theorems are worth what `Tm`, `eval`, `Checked` and `Hyps` are worth, and
a wrong statement builds as well as a right one.

* A hypothesis can be impossible or false. Both have happened: `Model` has no
  instance for some environments (`cex_no_model`), and `TypedSem` is false
  without `F.A t`. A field of `Hyps` should come with an environment where it
  is proved. Only `model` and `model_lfp` have one (`Hyps.ofGood`).
* `Checked` is tested on programs it must accept (`CoreExamples`). Nothing
  tests that it rejects a program that loops or crashes.
* What is not proved goes in `Hyps`, never in a `sorry`. `lake build` only
  warns about a `sorry`, so CI accepts it; a field of `Hyps` shows in every
  theorem that uses it.
* Externals, when the calculus has them, are hypotheses of the same kind: each
  is assumed to have its declared type, and the theorems are stated relative
  to that list, as `sem` is relative to `Ext` and `Op`.
-/

/-- A checked closed program of an admissible type has a value of that type
in the least fixed point semantics. -/
def TypedSem (E : Env) (Ext : Interp) (Op : Nat → List Prop → Prop) (F : Frag E) : Prop :=
  ∀ (e : Tm) (t : Ty), Checked E F.P 0 [] e t → F.A t → sem Op (lfpW E Ext Op []) [] t

/-- A checked closed program finishes with a value. -/
def Terminates (E : Env) (P : List Ty → Prop) : Prop :=
  ∀ (e : Tm) (t : Ty), Checked E P 0 [] e t → ∃ n v, eval n [] e = .ok v

/-- A checked closed program does not crash, however long it is run. -/
def Safe (E : Env) (P : List Ty → Prop) : Prop :=
  ∀ (e : Tm) (t : Ty) (n : Nat), Checked E P 0 [] e t → eval n [] e ≠ .wrong

/-- Everything the theorems below assume about an environment. -/
structure Hyps (E : Env) (Ext : Interp) (Op : Nat → List Prop → Prop) (F : Frag E) where
  model : WModel E Ext Op F
  model_lfp : model.W = lfpW E Ext Op
  typedSem : TypedSem E Ext Op F
  terminates : Terminates E F.P
  safe : Safe E F.P

/-- For a good environment the semantics is built, and three statements are
left to assume. -/
def Hyps.ofGood {E : Env} (hE : EnvGood E) {Ext : Interp} {Op : Nat → List Prop → Prop}
    (h1 : TypedSem E Ext Op (goodFrag hE)) (h2 : Terminates E (goodFrag hE).P)
    (h3 : Safe E (goodFrag hE).P) : Hyps E Ext Op (goodFrag hE) where
  model := goodModel hE Ext Op
  model_lfp := rfl
  typedSem := h1
  terminates := h2
  safe := h3

/-! ## A proved piece: an omitted branch has no value to take it

This is the case of `TypedSem` for `mtch` that depends on the checker. With
`ρ` the meanings of the type variables in scope, a constructor that `Omit`
accepts cannot have values for all its fields, whatever its existentials are.
-/

theorem omit_sound {E : Env} {Ext : Interp} {Op : Nat → List Prop → Prop} {F : Frag E}
    (M : WModel E Ext Op F) (hEnv : EnvWF E) {d : Nat} {dt : DataDef} {c : Ctor} {k : Nat}
    {targs : List Ty} (hd : E d = some dt) (hc : c ∈ dt.ctors)
    (hnp : dt.nparams = targs.length) (ho : Omit E F.P k targs c) (ρ : List Prop)
    (hρ : ρ.length = k) (hargs : Scoped ρ targs) (ws : List Prop) (hws : ws.length = c.nex) :
    ¬∀ f ∈ c.fields, sem Op (M.W []) (ρ ++ ws) (inst 0 (levels ρ.length c.nex ++ targs) f) := by
  obtain ⟨hP, fuel, hall⟩ := ho
  obtain ⟨σ, hσ, hcomp⟩ := exists_assign ρ
  rw [hρ] at hσ
  have hcs := hall σ hσ
  have hlen : σ.length = ρ.length := hcomp.length
  unfold ctorState at hcs
  by_cases hcap : maxQuantifierVars < c.nex
  · simp [hcap] at hcs
  · simp only [hcap, ite_false] at hcs
    obtain ⟨as, has, hcomp2⟩ := exists_assign ws
    rw [hws] at has
    obtain ⟨s, hsmem, hsun⟩ := andS_un (orS_un hcs _ (List.mem_map_of_mem has))
    obtain ⟨f, hfmem, rfl⟩ := List.mem_map.1 hsmem
    rw [hlen] at hsun
    intro hf
    exact (sound M hEnv maxQuantifierVars fuel [] (σ ++ as) _ [] (ρ ++ ws)
      (hcomp.append hcomp2) ⟨by simp, by simp, by simp [Pre]⟩
      (WF.field hEnv hd hc hfmem hnp hargs ws hws) (F.field hP hd hc hfmem _)).1 hsun
      (hf f hfmem)

/-! ## The theorems -/

section

variable {E : Env} {Ext : Interp} {Op : Nat → List Prop → Prop} {F : Frag E}

/-- A checked program never crashes: no unbound variable, no call of a
non-function, no match without a branch to take. -/
theorem never_crashes (H : Hyps E Ext Op F) {e : Tm} {t : Ty}
    (he : Checked E F.P 0 [] e t) (n : Nat) : eval n [] e ≠ .wrong :=
  H.safe e t n he

/-- A checked program finishes: there are no infinite loops. -/
theorem terminates (H : Hyps E Ext Op F) {e : Tm} {t : Ty}
    (he : Checked E F.P 0 [] e t) : ∃ n v, eval n [] e = .ok v :=
  H.terminates e t he

/-- If the inhabitedness checker calls a closed type Uninhabited, no checked
program has that type. -/
theorem uninhabited_no_program (H : Hyps E Ext Op F) (hEnv : EnvWF E) {t : Ty}
    (ht : WF 0 0 t) (hA : F.A t) {cap fuel : Nat} (h : check E cap fuel [] [] t = .un) :
    ¬∃ e, Checked E F.P 0 [] e t := by
  rintro ⟨e, he⟩
  have hs := H.typedSem e t he hA
  have hn := H.model.uninhabited_sound hEnv cap fuel t ht hA h
  unfold WModel.HasValue at hn
  rw [H.model_lfp] at hn
  exact hn hs

/-- `forall a. a` -/
def bottomTy : Ty := .all 1 (.bvar 0)

/-- `forall a b. a -> b` -/
def castTy : Ty := .all 2 (.arr (.bvar 0) (.bvar 1))

theorem check_bottom (E : Env) : check E maxQuantifierVars 2 [] [] bottomTy = .un := by
  simp [bottomTy, check, maxQuantifierVars, assigns, openAt, inst, levels, andS]

theorem check_cast (E : Env) : check E maxQuantifierVars 3 [] [] castTy = .un := by
  simp [castTy, check, maxQuantifierVars, assigns, openAt, inst, levels, andS, funS]

/-- No checked program has the type `forall a. a`. -/
theorem no_bottom (H : Hyps E Ext Op F) (hEnv : EnvWF E) (hA : F.A bottomTy) :
    ¬∃ e, Checked E F.P 0 [] e bottomTy :=
  uninhabited_no_program H hEnv (by simp [bottomTy, WF]) hA (check_bottom E)

/-- No checked program has the type `forall a b. a -> b`. -/
theorem no_cast (H : Hyps E Ext Op F) (hEnv : EnvWF E) (hA : F.A castTy) :
    ¬∃ e, Checked E F.P 0 [] e castTy :=
  uninhabited_no_program H hEnv (by simp [castTy, WF]) hA (check_cast E)

end

/-! ## For good environments

The semantics is no longer assumed here: what is left is `TypedSem`,
`Terminates` and `Safe`. `CoreGoal` is the statement that pays all of it for
the first-order good environments.
-/

/-- The remaining debt for first-order good environments, as one statement.
Proving it makes every theorem of this file unconditional for them. -/
def CoreGoal : Prop :=
  ∀ (E : Env) (hE : EnvGood E), EnvWF E → EnvFO E →
    Terminates E (goodFrag hE).P ∧ Safe E (goodFrag hE).P ∧
    ∀ (Ext : Interp) (Op : Nat → List Prop → Prop), TypedSem E Ext Op (goodFrag hE)

theorem good_no_bottom {E : Env} (hE : EnvGood E) (hEnv : EnvWF E) {Ext : Interp}
    {Op : Nat → List Prop → Prop} (H : Hyps E Ext Op (goodFrag hE)) :
    ¬∃ e, Checked E GoodArgs 0 [] e bottomTy :=
  no_bottom H hEnv (by simp [goodFrag, bottomTy, Adm])

theorem good_no_cast {E : Env} (hE : EnvGood E) (hEnv : EnvWF E) {Ext : Interp}
    {Op : Nat → List Prop → Prop} (H : Hyps E Ext Op (goodFrag hE)) :
    ¬∃ e, Checked E GoodArgs 0 [] e castTy :=
  no_cast H hEnv (by simp [goodFrag, castTy, Adm])

end Core
