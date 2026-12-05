import LeanProofs.CoreSoundness

namespace Core

open Inhabitedness

/-!
# Programs of the core calculus

Small programs that are checked and run, to keep the definitions of `Core`
honest: a rule of `Checked` that rejects these, or an interpreter that does not
run them, is wrong.

```
enum Never: Never(n: Never)
enum Nat: Zero, Succ(prev: Nat)
enum Q: HasNever(n: Never), HasInt(i: Int)
```
-/

def coreEnv : Env
  | 0 => some ⟨0, [⟨0, [.con 0]⟩]⟩
  | 1 => some ⟨0, [⟨0, []⟩, ⟨0, [.con 1]⟩]⟩
  | 2 => some ⟨0, [⟨0, [.con 0]⟩, ⟨0, [.prim 0]⟩]⟩
  | _ => none

theorem coreEnv_wf : EnvWF coreEnv := by
  intro d dt hd c hc f hf
  match d, hd with
  | 0, hd | 1, hd | 2, hd =>
      simp only [coreEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        (try subst hf) <;> simp [WF] at *
  | n + 3, hd => simp [coreEnv] at hd

theorem coreEnv_good : EnvGood coreEnv := by
  intro d dt hd c hc
  match d, hd with
  | 0, hd | 1, hd | 2, hd =>
      simp only [coreEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;> refine ⟨rfl, fun f hf => ?_⟩ <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        (try subst hf) <;> simp [GoodF] at *
  | n + 3, hd => simp [coreEnv] at hd

theorem coreEnv_fo : EnvFO coreEnv := by
  intro d dt hd c hc f hf
  match d, hd with
  | 0, hd | 1, hd | 2, hd =>
      simp only [coreEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        (try subst hf) <;> simp [NoVarApp] at *
  | n + 3, hd => simp [coreEnv] at hd

abbrev natTy : Ty := .con 1
abbrev intTy : Ty := .prim 0

theorem tyOK_nat (k : Nat) : TyOK k natTy := by simp [TyOK, WF, NoVarApp]
theorem tyOK_int (k : Nat) : TyOK k intTy := by simp [TyOK, WF, NoVarApp]

/-! ## The polymorphic identity, at `Int` -/

/-- `(forall a. (x: a) -> x)[Int](7)` -/
def idInt : Tm := .app (.tapp (.tlam 1 (.lam (.fvar 0) (.var 0))) [intTy]) (.lit 0 7)

theorem idInt_checked : Checked coreEnv GoodArgs 0 [] idInt intTy := by
  have hid : Checked coreEnv GoodArgs 0 [] (.tlam 1 (.lam (.fvar 0) (.var 0)))
      (.all 1 (.arr (.bvar 0) (.bvar 0))) := by
    refine Checked.tlam (by simp [TyOK, WF, NoVarApp]) ?_
    have hopen : openAt 0 1 (.arr (.bvar 0) (.bvar 0)) = .arr (.fvar 0) (.fvar 0) := by
      simp [openAt, inst, levels]
    rw [hopen]
    refine Checked.lam (by simp [TyOK, WF, NoVarApp]) ?_
    exact Checked.var (b := ⟨.fvar 0, .plain⟩) rfl rfl
  have happ := Checked.tapp (ts := [intTy]) hid rfl
    (by intro t ht; simp at ht; subst ht; exact tyOK_int 0)
  have hinst : inst 0 [intTy] (.arr (.bvar 0) (.bvar 0)) = .arr intTy intTy := by
    simp [inst]
  rw [hinst] at happ
  exact Checked.app happ Checked.lit

example : eval 10 [] idInt = .ok (.lit 0 7) := rfl

/-! ## Structural recursion: doubling a `Nat` -/

def zero : Tm := .con 1 0 [] [] []
def succ (n : Tm) : Tm := .con 1 1 [] [] [n]

/--
```
def double(n: Nat) -> Nat:
  recur n:
    case Zero: Zero
    case Succ(p): Succ(Succ(double(p)))
```
In the `Succ` branch index 0 is `p`, 1 is `n` and 2 is `double`.
-/
def double : Tm :=
  .fix natTy natTy (.mtch (.var 0) [some zero, some (succ (succ (.app (.var 2) (.var 0))))])

theorem zero_checked (k : Nat) (Γ : List Bind) : Checked coreEnv GoodArgs k Γ zero natTy :=
  Checked.con (d := 1) (ci := 0) (targs := []) (exs := []) (c := ⟨0, []⟩) rfl rfl rfl rfl
    (by intro t ht; cases ht) (by intro t ht; cases ht) rfl
    (by intro j f a hf; simp at hf)

theorem succ_checked {k : Nat} {Γ : List Bind} {n : Tm}
    (h : Checked coreEnv GoodArgs k Γ n natTy) :
    Checked coreEnv GoodArgs k Γ (succ n) natTy :=
  Checked.con (d := 1) (ci := 1) (targs := []) (exs := []) (c := ⟨0, [.con 1]⟩) rfl rfl rfl rfl
    (by intro t ht; cases ht) (by intro t ht; cases ht) rfl
    (by
      intro j f a hf ha
      match j with
      | 0 =>
          simp at hf ha
          subst hf ha
          simpa [inst] using h
      | j + 1 => simp at hf)

theorem double_checked : Checked coreEnv GoodArgs 0 [] double (.arr natTy natTy) := by
  refine Checked.fix (tyOK_nat 0) (tyOK_nat 0) ?_
  refine Checked.mtch (d := 1) (targs := []) (dt := ⟨0, [⟨0, []⟩, ⟨0, [.con 1]⟩]⟩)
    (Checked.var (b := ⟨natTy, .target⟩) rfl rfl) rfl rfl (by simp) rfl (tyOK_nat 0) ?_ ?_
  · intro i c body hc hb
    match i with
    | 0 =>
        simp at hc hb
        subst hc hb
        exact zero_checked _ _
    | 1 =>
        simp at hc hb
        subst hc hb
        refine succ_checked (succ_checked ?_)
        -- the recursive call, on the field `p`, which is a part of `n`
        refine Checked.recCall (a := natTy) (b := natTy) (f := 2) (y := 0) ?_ ?_
        · simp [fieldBinds, fieldTys]
        · simp [fieldBinds, fieldTys, scrutSub, Tag.sub, inst, mkData]
    | i + 2 => simp at hc
  · intro i c hc hb
    match i with
    | 0 => simp at hb
    | 1 => simp at hb
    | i + 2 => simp at hb

def two : Tm := succ (succ zero)

/-- `double(2)` is `4`. -/
example : eval 40 [] (.app double two) =
    .ok (.con 1 1 [.con 1 1 [.con 1 1 [.con 1 1 [.con 1 0 []]]]]) := rfl

/-! ## A match with an omitted branch

```
def get(q: Q) -> Int:
  match q:
    case HasInt(i): i
```
`HasNever` holds a `Never`, which the checker calls Uninhabited, so the branch
may be left out. Running `get` on `HasNever(...)` would be a crash; `Safe`
says no checked program gets there.
-/

def getQ : Tm := .lam (.con 2) (.mtch (.var 0) [none, some (.var 0)])

theorem getQ_checked : Checked coreEnv GoodArgs 0 [] getQ (.arr (.con 2) intTy) := by
  refine Checked.lam (by simp [TyOK, WF, NoVarApp]) ?_
  refine Checked.mtch (d := 2) (targs := []) (dt := ⟨0, [⟨0, [.con 0]⟩, ⟨0, [.prim 0]⟩]⟩)
    (Checked.var (b := ⟨.con 2, .plain⟩) rfl rfl) rfl rfl (by simp) rfl (tyOK_int 0) ?_ ?_
  · intro i c body hc hb
    match i with
    | 0 => simp at hb
    | 1 =>
        simp at hc hb
        subst hc hb
        exact Checked.var (b := ⟨intTy, .plain⟩)
          (by simp [fieldBinds, fieldTys, scrutSub, Tag.sub, inst, mkData]) rfl
    | i + 2 => simp at hc
  · intro i c hc hb
    match i with
    | 0 =>
        simp at hc
        subst hc
        exact ⟨(by intro a ha; cases ha), 10, (by decide)⟩
    | 1 => simp at hb
    | i + 2 => simp at hc

example : eval 10 [] (.app getQ (.con 2 1 [] [] [.lit 0 5])) = .ok (.lit 0 5) := rfl

/-- The interpreter does crash on the omitted branch. This argument is not a
checked program (`HasNever` holding an `Int`), which is the only way there. -/
example : eval 10 [] (.app getQ (.con 2 0 [] [] [.lit 0 5])) = .wrong := rfl

/-! ## What the scaffold gives for this environment

With the three statements still owed for `coreEnv`, no program has the type
`Never` or `forall a. a`, and `double` and `get` run without a crash.
-/

section

variable {Ext : Interp} {Op : Nat → List Prop → Prop}
  (H : Hyps coreEnv Ext Op (goodFrag coreEnv_good))

include H

theorem core_no_Never : ¬∃ e, Checked coreEnv GoodArgs 0 [] e (.con 0) :=
  uninhabited_no_program H coreEnv_wf (t := .con 0) trivial trivial
    (cap := maxQuantifierVars) (fuel := 10) (by decide)

theorem core_no_bottom : ¬∃ e, Checked coreEnv GoodArgs 0 [] e bottomTy :=
  good_no_bottom coreEnv_good coreEnv_wf H

theorem double_never_crashes (n : Nat) : eval n [] double ≠ .wrong :=
  never_crashes H double_checked n

end

end Core
