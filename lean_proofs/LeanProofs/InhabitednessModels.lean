import LeanProofs.Inhabitedness

namespace Inhabitedness

/-!
# Which environments have a `Model`

`uninhabited_sound` is stated for every `Model` of an environment. This file
asks when one exists.

## `Model` asks too much of an environment with an existential constructor

```
enum U: UA
enum T: C1[x](t: T, w: x -> Int), C0[x](u: U, v: x)
```

`Model.discharge` is stated for every list `X` of assumptions, including ones
made at an environment that the point being discharged does not extend. Take
`X = [U at [True]]`: "`U` has no value once one variable is open and that
variable is inhabited". In that world `T` (at no open variables) still has a
value, `C1` at `x := False` of `C0` at `x := True`: its `U` sits at
`[False, True]`, which does not extend `[True]`. But once `T` itself is assumed
empty, `C1` is gone, and `C0` at an inhabited `x` needs `U` at `[x] = [True]`.
So `T` cannot be built when it is assumed empty, and `discharge` would conclude
that `T` has no value in the world `X`.

The checker never makes such an `X`: every assumption on its `seen` stack was
made at a prefix of the current variables. `WModel` in `Inhabitedness` asks for
`discharge` only there.
-/

def cexEnv : Env
  | 0 => some ⟨0, [⟨0, []⟩]⟩
  | 1 => some ⟨0, [⟨1, [.con 1, .arr (.bvar 0) (.prim 0)]⟩, ⟨1, [.con 0, .bvar 0]⟩]⟩
  | _ => none

theorem cexEnv_wf : EnvWF cexEnv := by
  intro d dt hd c hc f hf
  match d, hd with
  | 0, hd =>
      simp only [cexEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      subst hc
      simp at hf
  | 1, hd =>
      simp only [cexEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        rcases hf with rfl | rfl <;> simp [WF]
  | n + 2, hd => simp [cexEnv] at hd

/-- No `Model` exists for `cexEnv`, whatever unknown types and opaque leaves
mean. -/
theorem cex_no_model {Ext : Interp} {Op : Nat → List Prop → Prop}
    (M : Model cexEnv Ext Op) : False := by
  have hsc : ∀ ρ : List Prop, Scoped ρ ([] : List Ty) := by
    intro ρ a ha
    cases ha
  -- `U` has a value wherever it is not assumed empty
  have hU : ∀ (Y : List Point) (ρ : List Prop), ¬Forced Y 0 [] ρ → M.W Y 0 [] ρ := by
    intro Y ρ hnf
    refine (M.fix Y 0 [] ρ (hsc ρ)).2 ⟨hnf, ?_⟩
    simp [Body, cexEnv]
  let X : List Point := [(0, [], [True])]
  have hXT : ∀ ρ : List Prop, ¬Forced X 1 [] ρ := by
    rintro ρ ⟨ρ0, xs, hmem, _⟩
    simp [X] at hmem
  -- `T` at `[False]`, by `C0` at `x := True`
  have hT1 : M.W X 1 [] [False] := by
    refine (M.fix X 1 [] [False] (hsc _)).2 ⟨hXT _, ?_⟩
    simp only [Body, cexEnv]
    rw [ite_eq_left_of_eq_true _ _ (by simp)]
    refine ⟨⟨1, [.con 0, .bvar 0]⟩, by simp, [True], rfl, ?_⟩
    intro f hf
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf
    rcases hf with rfl | rfl
    · simp only [inst, sem, semData, asData, spine]
      apply hU
      rintro ⟨ρ0, xs, hmem, heq⟩
      simp [X] at hmem
      subst hmem
      simp at heq
    · simp [inst, levels, sem]
  -- `T` at `[]`, by `C1` at `x := False`
  have hT0 : M.W X 1 [] [] := by
    refine (M.fix X 1 [] [] (hsc _)).2 ⟨hXT _, ?_⟩
    simp only [Body, cexEnv]
    rw [ite_eq_left_of_eq_true _ _ (by simp)]
    refine ⟨⟨1, [.con 1, .arr (.bvar 0) (.prim 0)]⟩, by simp, [False], rfl, ?_⟩
    intro f hf
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf
    rcases hf with rfl | rfl
    · simpa [inst, sem, semData, asData, spine] using hT1
    · simp [inst, levels, sem]
  -- but `T` cannot be built once it is itself assumed empty
  have hnb : ¬Body cexEnv Ext Op (M.W ((1, [], []) :: X)) 1 [] [] := by
    simp only [Body, cexEnv]
    rw [ite_eq_left_of_eq_true _ _ (by simp)]
    rintro ⟨c, hc, ws, hws, hf⟩
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
    rcases hc with rfl | rfl
    · -- `C1` holds a `T`, which is assumed empty at every extension
      have h := hf (.con 1) (by simp)
      simp only [inst, sem, semData, asData, spine] at h
      exact ((M.fix _ 1 [] _ (hsc _)).1 h).1 ⟨[], ws, by simp, by simp⟩
    · -- `C0` needs `x` inhabited, and then its `U` is the one assumed empty
      match ws, hws with
      | [P], _ =>
        have hP : P := by
          have h := hf (.bvar 0) (by simp)
          simpa [inst, levels, sem] using h
        have hPT : P = True := propext ⟨fun _ => trivial, fun _ => hP⟩
        have h := hf (.con 0) (by simp)
        simp only [inst, sem, semData, asData, spine] at h
        refine ((M.fix _ 0 [] _ (hsc _)).1 h).1 ⟨[True], [], by simp [X], ?_⟩
        simp [hPT]
  exact M.discharge X 1 [] [] (hsc _) (hXT _) hnb hT0

/-!
## A fragment where a semantics always exists

For data types whose constructors have no existential variables and whose
fields are *good* (no quantifiers, and every function argument free of data
types and type parameters), one unfolding of a data type reads the other data
types only covariantly and only at the same variables. Then `Body` is monotone,
its least fixed point is a `WModel`, and `uninhabited_sound` holds with nothing
assumed about the semantics of data types: `good_uninhabited_sound`.

The fragment has `Never`, `Nat`, `List[a]`, `Option[a]`, trees, tuples,
non-regular types such as `Nest[a] = N(x: Nest[(a, a)])`, and delayed fields
such as `More(next: Int -> Stream)`. It does not have constructors with
existentials, fields with quantifiers, or data types and type parameters as
function arguments (`struct P(f: (P -> Never) -> Never)`, `List[a] -> b`).
The type being checked may use quantifiers and function types freely outside
its data types.
-/

/-- No data types and no quantifiers: what a function argument inside a good
type may be. -/
def SimpleQ : Ty → Prop
  | .bvar _ => True
  | .fvar _ => True
  | .prim _ => True
  | .opaque _ => True
  | .arr a b => SimpleQ a ∧ SimpleQ b
  | .all _ _ => False
  | .ex _ _ => False
  | .con _ => False
  | .app _ _ => False

/-- No bound variables (in a field: no type parameters). -/
def NoB : Ty → Prop
  | .bvar _ => False
  | .arr a b => NoB a ∧ NoB b
  | .all _ b => NoB b
  | .ex _ b => NoB b
  | .app f a => NoB f ∧ NoB a
  | _ => True

/-- A good type: no quantifiers, and every function argument is simple. -/
def GoodQ : Ty → Prop
  | .bvar _ => True
  | .fvar _ => True
  | .prim _ => True
  | .opaque _ => True
  | .con _ => True
  | .arr a b => SimpleQ a ∧ GoodQ b
  | .app f a => GoodQ f ∧ GoodQ a
  | .all _ _ => False
  | .ex _ _ => False

/-- A good field: a good type whose function arguments mention no type
parameter. -/
def GoodF : Ty → Prop
  | .bvar _ => True
  | .fvar _ => True
  | .prim _ => True
  | .opaque _ => True
  | .con _ => True
  | .arr a b => (SimpleQ a ∧ NoB a) ∧ GoodF b
  | .app f a => GoodF f ∧ GoodF a
  | .all _ _ => False
  | .ex _ _ => False

/-- A type the checker may be asked about: any type whose data types are
applied to good arguments. -/
def Adm : Ty → Prop
  | .arr a b => Adm a ∧ Adm b
  | .all _ b => Adm b
  | .ex _ b => Adm b
  | .app f a => GoodQ (.app f a)
  | _ => True

/-- The environments of the fragment. -/
def EnvGood (E : Env) : Prop :=
  ∀ d dt, E d = some dt → ∀ c ∈ dt.ctors, c.nex = 0 ∧ ∀ f ∈ c.fields, GoodF f

abbrev GoodArgs (args : List Ty) : Prop := ∀ a ∈ args, GoodQ a

theorem simpleQ_goodQ : ∀ t, SimpleQ t → GoodQ t
  | .bvar _, _ => trivial
  | .fvar _, _ => trivial
  | .prim _, _ => trivial
  | .opaque _, _ => trivial
  | .arr a b, h => ⟨h.1, simpleQ_goodQ b h.2⟩
  | .all _ _, h => by simp [SimpleQ] at h
  | .ex _ _, h => by simp [SimpleQ] at h
  | .con _, h => by simp [SimpleQ] at h
  | .app _ _, h => by simp [SimpleQ] at h

theorem simpleQ_adm : ∀ t, SimpleQ t → Adm t
  | .bvar _, _ => trivial
  | .fvar _, _ => trivial
  | .prim _, _ => trivial
  | .opaque _, _ => trivial
  | .arr a b, h => ⟨simpleQ_adm a h.1, simpleQ_adm b h.2⟩
  | .all _ _, h => by simp [SimpleQ] at h
  | .ex _ _, h => by simp [SimpleQ] at h
  | .con _, h => by simp [SimpleQ] at h
  | .app _ _, h => by simp [SimpleQ] at h

theorem goodQ_adm : ∀ t, GoodQ t → Adm t
  | .bvar _, _ => trivial
  | .fvar _, _ => trivial
  | .prim _, _ => trivial
  | .opaque _, _ => trivial
  | .con _, _ => trivial
  | .arr a b, h => ⟨simpleQ_adm a h.1, goodQ_adm b h.2⟩
  | .app _ _, h => h
  | .all _ _, h => by simp [GoodQ] at h
  | .ex _ _, h => by simp [GoodQ] at h

/-- Instantiating leaves a simple type with no bound variable alone. -/
theorem inst_simple_noB (k : Nat) (vs : List Ty) : ∀ t, SimpleQ t → NoB t → inst k vs t = t
  | .bvar _, _, h => by simp [NoB] at h
  | .fvar _, _, _ => by simp [inst]
  | .prim _, _, _ => by simp [inst]
  | .opaque _, _, _ => by simp [inst]
  | .arr a b, hs, hn => by
      simp [inst, inst_simple_noB k vs a hs.1 hn.1, inst_simple_noB k vs b hs.2 hn.2]
  | .all _ _, h, _ => by simp [SimpleQ] at h
  | .ex _ _, h, _ => by simp [SimpleQ] at h
  | .con _, h, _ => by simp [SimpleQ] at h
  | .app _ _, h, _ => by simp [SimpleQ] at h

theorem simpleQ_inst {vs : List Ty} (hvs : ∀ v ∈ vs, SimpleQ v) :
    ∀ (k : Nat) (t : Ty), SimpleQ t → SimpleQ (inst k vs t)
  | k, .bvar j, _ => by
      unfold inst
      split
      · trivial
      · split
        · rename_i v hv
          exact hvs v (List.mem_of_getElem? hv)
        · trivial
  | _, .fvar _, _ => by simp [inst, SimpleQ]
  | _, .prim _, _ => by simp [inst, SimpleQ]
  | _, .opaque _, _ => by simp [inst, SimpleQ]
  | k, .arr a b, h => ⟨simpleQ_inst hvs k a h.1, simpleQ_inst hvs k b h.2⟩
  | _, .all _ _, h => by simp [SimpleQ] at h
  | _, .ex _ _, h => by simp [SimpleQ] at h
  | _, .con _, h => by simp [SimpleQ] at h
  | _, .app _ _, h => by simp [SimpleQ] at h

/-- Opening a quantifier of a good type. -/
theorem goodQ_inst {vs : List Ty} (hvs : ∀ v ∈ vs, SimpleQ v) :
    ∀ (k : Nat) (t : Ty), GoodQ t → GoodQ (inst k vs t)
  | k, .bvar j, _ => by
      unfold inst
      split
      · trivial
      · split
        · rename_i v hv
          exact simpleQ_goodQ v (hvs v (List.mem_of_getElem? hv))
        · trivial
  | _, .fvar _, _ => by simp [inst, GoodQ]
  | _, .prim _, _ => by simp [inst, GoodQ]
  | _, .opaque _, _ => by simp [inst, GoodQ]
  | _, .con _, _ => by simp [inst, GoodQ]
  | k, .arr a b, h => ⟨simpleQ_inst hvs k a h.1, goodQ_inst hvs k b h.2⟩
  | k, .app f a, h => ⟨goodQ_inst hvs k f h.1, goodQ_inst hvs k a h.2⟩
  | _, .all _ _, h => by simp [GoodQ] at h
  | _, .ex _ _, h => by simp [GoodQ] at h

theorem adm_inst {vs : List Ty} (hvs : ∀ v ∈ vs, SimpleQ v) :
    ∀ (k : Nat) (t : Ty), Adm t → Adm (inst k vs t)
  | k, .bvar j, _ => by
      unfold inst
      split
      · trivial
      · split
        · rename_i v hv
          exact simpleQ_adm v (hvs v (List.mem_of_getElem? hv))
        · trivial
  | _, .fvar _, _ => by simp [inst, Adm]
  | _, .prim _, _ => by simp [inst, Adm]
  | _, .opaque _, _ => by simp [inst, Adm]
  | _, .con _, _ => by simp [inst, Adm]
  | k, .arr a b, h => ⟨adm_inst hvs k a h.1, adm_inst hvs k b h.2⟩
  | k, .all n b, h => adm_inst hvs (k + n) b h
  | k, .ex n b, h => adm_inst hvs (k + n) b h
  | k, .app f a, h => goodQ_inst hvs k (.app f a) h

theorem levels_simpleQ (l n : Nat) : ∀ v ∈ levels l n, SimpleQ v := by
  intro v hv
  simp only [levels, List.mem_map] at hv
  obtain ⟨_, _, rfl⟩ := hv
  trivial

/-- Instantiating a good field at good arguments gives a good type. -/
theorem goodF_inst {vs : List Ty} (hvs : ∀ v ∈ vs, GoodQ v) :
    ∀ (k : Nat) (t : Ty), GoodF t → GoodQ (inst k vs t)
  | k, .bvar j, _ => by
      unfold inst
      split
      · trivial
      · split
        · rename_i v hv
          exact hvs v (List.mem_of_getElem? hv)
        · trivial
  | _, .fvar _, _ => by simp [inst, GoodQ]
  | _, .prim _, _ => by simp [inst, GoodQ]
  | _, .opaque _, _ => by simp [inst, GoodQ]
  | _, .con _, _ => by simp [inst, GoodQ]
  | k, .arr a b, h => by
      simp only [inst, inst_simple_noB k vs a h.1.1 h.1.2]
      exact ⟨h.1.1, goodF_inst hvs k b h.2⟩
  | k, .app f a, h => ⟨goodF_inst hvs k f h.1, goodF_inst hvs k a h.2⟩
  | _, .all _ _, h => by simp [GoodF] at h
  | _, .ex _ _, h => by simp [GoodF] at h

theorem goodQ_spine :
    ∀ (t : Ty) (acc : List Ty) {d : Nat} {args : List Ty},
      spine t acc = some (d, args) → GoodQ t → GoodArgs acc → GoodArgs args
  | .con _, acc, _, _, h, _, hacc => by
      cases h
      exact hacc
  | .app f a, acc, _, _, h, ht, hacc => by
      refine goodQ_spine f (a :: acc) h ht.1 ?_
      intro x hx
      simp only [List.mem_cons] at hx
      rcases hx with rfl | hx
      · exact ht.2
      · exact hacc x hx
  | .bvar _, _, _, _, h, _, _ => by cases h
  | .fvar _, _, _, _, h, _, _ => by cases h
  | .prim _, _, _, _, h, _, _ => by cases h
  | .opaque _, _, _, _, h, _, _ => by cases h
  | .arr _ _, _, _, _, h, _, _ => by cases h
  | .all _ _, _, _, _, h, _, _ => by cases h
  | .ex _ _, _, _, _, h, _, _ => by cases h

theorem good_field {E : Env} (hE : EnvGood E) {d : Nat} {dt : DataDef} (hd : E d = some dt)
    {c : Ctor} (hc : c ∈ dt.ctors) {f : Ty} (hf : f ∈ c.fields) {args : List Ty}
    (hargs : GoodArgs args) (l : Nat) :
    GoodQ (inst 0 (levels l c.nex ++ args) f) := by
  apply goodF_inst
  · intro v hv
    simp only [List.mem_append] at hv
    rcases hv with hv | hv
    · exact simpleQ_goodQ v (levels_simpleQ _ _ v hv)
    · exact hargs v hv
  · exact (hE d dt hd c hc).2 f hf

/-- The fragment of an environment with good fields. -/
def goodFrag {E : Env} (hE : EnvGood E) : Frag E where
  A := Adm
  P := GoodArgs
  arr := fun h => h
  all := fun h l => adm_inst (levels_simpleQ l _) 0 _ h
  ex := fun h l => adm_inst (levels_simpleQ l _) 0 _ h
  data := by
    intro t d args hA hd
    match t, hA, hd with
    | .con _, _, hd =>
        simp only [asData, spine, Option.some.injEq, Prod.mk.injEq] at hd
        obtain ⟨_, rfl⟩ := hd
        intro a ha
        cases ha
    | .app f a, hA, hd => exact goodQ_spine (.app f a) [] hd hA (by intro a ha; cases ha)
    | .bvar _, _, hd => simp [asData, spine] at hd
    | .fvar _, _, hd => simp [asData, spine] at hd
    | .prim _, _, hd => simp [asData, spine] at hd
    | .opaque _, _, hd => simp [asData, spine] at hd
    | .arr _ _, _, hd => simp [asData, spine] at hd
    | .all _ _, _, hd => simp [asData, spine] at hd
    | .ex _ _, _, hd => simp [asData, spine] at hd
  field := fun hP hd hc hf l => goodQ_adm _ (good_field hE hd hc hf hP l)

/-! ### `sem` on good types -/

/-- A simple type means the same under every interpretation of data types. -/
theorem sem_simple (Op : Nat → List Prop → Prop) (J J' : Interp) (ρ : List Prop) :
    ∀ t, SimpleQ t → sem Op J ρ t = sem Op J' ρ t
  | .bvar _, _ => by simp [sem]
  | .fvar _, _ => by simp [sem]
  | .prim _, _ => by simp [sem]
  | .opaque _, _ => by simp [sem]
  | .arr a b, h => by
      simp only [sem]
      rw [sem_simple Op J J' ρ a h.1, sem_simple Op J J' ρ b h.2]
  | .all _ _, h => by simp [SimpleQ] at h
  | .ex _ _, h => by simp [SimpleQ] at h
  | .con _, h => by simp [SimpleQ] at h
  | .app _ _, h => by simp [SimpleQ] at h

/-- A good type reads data types covariantly, at good arguments and at the
same variables. -/
theorem sem_mono {Op : Nat → List Prop → Prop} {J J' : Interp} {ρ : List Prop}
    (hJ : ∀ d args, GoodArgs args → J d args ρ → J' d args ρ) :
    ∀ t, GoodQ t → sem Op J ρ t → sem Op J' ρ t
  | .bvar _, _, h => by simp [sem] at h
  | .fvar _, _, h => by simpa [sem] using h
  | .prim _, _, _ => by simp [sem]
  | .opaque _, _, h => by simpa [sem] using h
  | .arr a b, hg, h => by
      simp only [sem] at h ⊢
      intro ha
      rw [sem_simple Op J' J ρ a hg.1] at ha
      exact sem_mono hJ b hg.2 (h ha)
  | .con d, _, h => by
      rw [sem_data (.inl ⟨d, rfl⟩)] at h ⊢
      simp only [semData, asData, spine] at h ⊢
      exact hJ d [] (by intro a ha; cases ha) h
  | .app f a, hg, h => by
      rw [sem_data (.inr ⟨f, a, rfl⟩)] at h ⊢
      cases hd : asData (.app f a) with
      | none => simp [semData, hd] at h
      | some p =>
          obtain ⟨d, args⟩ := p
          simp only [semData, hd] at h ⊢
          exact hJ d args (goodQ_spine (.app f a) [] hd hg (by intro a ha; cases ha)) h
  | .all _ _, hg, _ => by simp [GoodQ] at hg
  | .ex _ _, hg, _ => by simp [GoodQ] at hg

/-- `J`, or else the fixed proposition `C`, at good arguments and at `ρ`. -/
def OrAt (J : Interp) (ρ : List Prop) (C : Prop) : Interp :=
  fun d args r => GoodArgs args → r = ρ → (J d args r ∨ C)

/-- A covariant reading of `J or C` is a covariant reading of `J`, or `C`. -/
theorem sem_or {Op : Nat → List Prop → Prop} {J : Interp} {ρ : List Prop} {C : Prop} :
    ∀ t, GoodQ t → sem Op (OrAt J ρ C) ρ t → sem Op J ρ t ∨ C
  | .bvar _, _, h => by simp [sem] at h
  | .fvar _, _, h => by left; simpa [sem] using h
  | .prim _, _, _ => by left; simp [sem]
  | .opaque _, _, h => by left; simpa [sem] using h
  | .arr a b, hg, h => by
      simp only [sem] at h ⊢
      by_cases hC : C
      · exact .inr hC
      · left
        intro ha
        rw [sem_simple Op J (OrAt J ρ C) ρ a hg.1] at ha
        rcases sem_or b hg.2 (h ha) with hb | hb
        · exact hb
        · exact absurd hb hC
  | .con d, _, h => by
      rw [sem_data (.inl ⟨d, rfl⟩)] at h ⊢
      simp only [semData, asData, spine] at h ⊢
      exact h (by intro a ha; cases ha) rfl
  | .app f a, hg, h => by
      rw [sem_data (.inr ⟨f, a, rfl⟩)] at h ⊢
      cases hd : asData (.app f a) with
      | none => simp [semData, hd] at h
      | some p =>
          obtain ⟨d, args⟩ := p
          simp only [semData, hd] at h ⊢
          exact h (goodQ_spine (.app f a) [] hd hg (by intro a ha; cases ha)) rfl
  | .all _ _, hg, _ => by simp [GoodQ] at hg
  | .ex _ _, hg, _ => by simp [GoodQ] at hg

/-! ### `Body` at good arguments -/

theorem body_mono {E : Env} (hE : EnvGood E) {Ext : Interp} {Op : Nat → List Prop → Prop}
    {J J' : Interp} {d : Nat} {args : List Ty} {ρ : List Prop} (hargs : GoodArgs args)
    (hJ : ∀ d args ρ, GoodArgs args → J d args ρ → J' d args ρ) :
    Body E Ext Op J d args ρ → Body E Ext Op J' d args ρ := by
  unfold Body
  cases hEd : E d with
  | none => exact id
  | some dt =>
      simp only
      split
      · rintro ⟨c, hc, ws, hws, hf⟩
        exact ⟨c, hc, ws, hws, fun f hfm =>
          sem_mono (fun d args => hJ d args _) _ (good_field hE hEd hc hfm hargs _) (hf f hfm)⟩
      · exact id

theorem body_or {E : Env} (hE : EnvGood E) {Ext : Interp} {Op : Nat → List Prop → Prop}
    {J : Interp} {C : Prop} {d : Nat} {args : List Ty} {ρ : List Prop} (hargs : GoodArgs args) :
    Body E Ext Op (OrAt J ρ C) d args ρ → Body E Ext Op J d args ρ ∨ C := by
  unfold Body
  cases hEd : E d with
  | none => exact .inl
  | some dt =>
      simp only
      split
      · rintro ⟨c, hc, ws, hws, hf⟩
        have hnil : ws = [] := List.eq_nil_of_length_eq_zero (hws.trans (hE d dt hEd c hc).1)
        subst hnil
        by_cases hC : C
        · exact .inr hC
        · refine .inl ⟨c, hc, [], hws, fun f hfm => ?_⟩
          have h := hf f hfm
          simp only [List.append_nil] at h ⊢
          rcases sem_or _ (good_field hE hEd hc hfm hargs _) h with h | h
          · exact h
          · exact absurd h hC
      · exact .inl

/-! ### The least fixed point -/

/-- The least interpretation closed under `Body`, outside the types `X`
assumes empty. Lean's `Prop` is impredicative, so it can be stated as "in
every closed interpretation". -/
def lfpW (E : Env) (Ext : Interp) (Op : Nat → List Prop → Prop) (X : List Point) : Interp :=
  fun d args ρ => ∀ S : Interp,
    (∀ d args ρ, ¬Forced X d args ρ → Body E Ext Op S d args ρ → S d args ρ) → S d args ρ

theorem lfpW_intro {E : Env} (hE : EnvGood E) {Ext : Interp} {Op : Nat → List Prop → Prop}
    {X : List Point} {d : Nat} {args : List Ty} {ρ : List Prop} (hargs : GoodArgs args)
    (hnf : ¬Forced X d args ρ) (hb : Body E Ext Op (lfpW E Ext Op X) d args ρ) :
    lfpW E Ext Op X d args ρ := by
  intro S hS
  exact hS d args ρ hnf (body_mono hE hargs (fun _ _ _ _ h => h S hS) hb)

theorem lfpW_unfold {E : Env} (hE : EnvGood E) {Ext : Interp} {Op : Nat → List Prop → Prop}
    {X : List Point} {d : Nat} {args : List Ty} {ρ : List Prop} (hargs : GoodArgs args)
    (h : lfpW E Ext Op X d args ρ) :
    ¬Forced X d args ρ ∧ Body E Ext Op (lfpW E Ext Op X) d args ρ := by
  refine h (fun d args ρ => GoodArgs args →
    ¬Forced X d args ρ ∧ Body E Ext Op (lfpW E Ext Op X) d args ρ) ?_ hargs
  intro d' args' ρ' hnf hb hg
  refine ⟨hnf, body_mono hE hg ?_ hb⟩
  intro d2 args2 ρ2 hg2 h2
  obtain ⟨hnf2, hb2⟩ := h2 hg2
  exact lfpW_intro hE hg2 hnf2 hb2

theorem lfpW_weaken {E : Env} {Ext : Interp} {Op : Nat → List Prop → Prop}
    {X : List Point} (p : Point) {d : Nat} {args : List Ty} {ρ : List Prop}
    (h : lfpW E Ext Op (p :: X) d args ρ) : lfpW E Ext Op X d args ρ := by
  intro S hS
  refine h S (fun d args ρ hnf hb => hS d args ρ (fun hf => hnf ?_) hb)
  obtain ⟨ρ0, xs, hx, rfl⟩ := hf
  exact ⟨ρ0, xs, List.mem_cons_of_mem _ hx, rfl⟩

/-- Induction on values: a type that has a value can be built without using
a value of itself. -/
theorem lfpW_discharge {E : Env} (hE : EnvGood E) {Ext : Interp}
    {Op : Nat → List Prop → Prop} {X : List Point} {d : Nat} {args : List Ty} {ρ : List Prop}
    (hargs : GoodArgs args) (hnf : ¬Forced X d args ρ) (hW : lfpW E Ext Op X d args ρ) :
    Body E Ext Op (lfpW E Ext Op ((d, args, ρ) :: X)) d args ρ := by
  apply Classical.byContradiction
  intro hC
  have key := hW (OrAt (lfpW E Ext Op ((d, args, ρ) :: X)) ρ
    (Body E Ext Op (lfpW E Ext Op ((d, args, ρ) :: X)) d args ρ)) ?_ hargs rfl
  · rcases key with h | h
    · exact (lfpW_unfold hE hargs h).1 ⟨ρ, [], List.mem_cons_self, by simp⟩
    · exact hC h
  · intro d' args' ρ' hnf' hb hg heq
    subst heq
    rcases body_or hE hg hb with hb' | hc
    · by_cases hf : Forced ((d, args, ρ') :: X) d' args' ρ'
      · obtain ⟨ρ0, xs, hmem, heq⟩ := hf
        simp only [List.mem_cons] at hmem
        rcases hmem with h | h
        · cases h
          exact .inr hb'
        · exact absurd ⟨ρ0, xs, h, heq⟩ hnf'
      · exact .inl (lfpW_intro hE hg hf hb')
    · exact .inr hc

/-- The least fixed point is a semantics of every good environment, for
every meaning of unknown types and opaque leaves. -/
def goodModel {E : Env} (hE : EnvGood E) (Ext : Interp) (Op : Nat → List Prop → Prop) :
    WModel E Ext Op (goodFrag hE) where
  W := lfpW E Ext Op
  fix := fun _ _ _ _ _ hP _ =>
    ⟨fun h => lfpW_unfold hE hP h, fun h => lfpW_intro hE hP h.1 h.2⟩
  discharge := fun _ _ _ _ _ hP _ hnf hnb hW => hnb (lfpW_discharge hE hP hnf hW)
  cov := fun _ d args ρ _ hP _ _ hb =>
    body_mono hE hP (fun _ _ _ _ h => lfpW_weaken (d, args, ρ) h) hb

/--
**Soundness with no assumed semantics.** In a good environment, if the
checker says a closed admissible type is Uninhabited, the type has no value in
the least fixed point of the data type equations.
-/
theorem good_uninhabited_sound {E : Env} (hWF : EnvWF E) (hE : EnvGood E) (Ext : Interp)
    (Op : Nat → List Prop → Prop) (cap fuel : Nat) (t : Ty) (ht : WF 0 0 t) (hA : Adm t)
    (h : check E cap fuel [] [] t = .un) : ¬sem Op (lfpW E Ext Op []) [] t :=
  (goodModel hE Ext Op).uninhabited_sound hWF cap fuel t ht hA h

/-! ## Example: a good environment

```
enum Never: Never(n: Never)
enum List[a]: Nil, Cons(head: a, tail: List[a])
struct Stream(next: Int -> Stream)
```

`Stream` has no value: a value would hold a function that returns a `Stream`,
and values are finite. The checker says so through the cycle rule under a
function result, and here that needs no assumption about the semantics.
-/

def goodEnv : Env
  | 0 => some ⟨0, [⟨0, [.con 0]⟩]⟩
  | 1 => some ⟨1, [⟨0, []⟩, ⟨0, [.bvar 0, .app (.con 1) (.bvar 0)]⟩]⟩
  | 2 => some ⟨0, [⟨0, [.arr (.prim 0) (.con 2)]⟩]⟩
  | _ => none

theorem goodEnv_wf : EnvWF goodEnv := by
  intro d dt hd c hc f hf
  match d, hd with
  | 0, hd | 1, hd | 2, hd =>
      simp only [goodEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        (try rcases hf with rfl | rfl) <;> (try subst hf) <;> simp [WF] at *
  | n + 3, hd => simp [goodEnv] at hd

theorem goodEnv_good : EnvGood goodEnv := by
  intro d dt hd c hc
  match d, hd with
  | 0, hd | 1, hd | 2, hd =>
      simp only [goodEnv, Option.some.injEq] at hd
      subst hd
      simp only [List.mem_cons, List.mem_nil_iff, or_false] at hc
      rcases hc with rfl | rfl <;> refine ⟨rfl, fun f hf => ?_⟩ <;>
        simp only [List.mem_cons, List.mem_nil_iff, or_false] at hf <;>
        (try rcases hf with rfl | rfl) <;> (try subst hf) <;>
        simp [GoodF, SimpleQ, NoB] at *
  | n + 3, hd => simp [goodEnv] at hd

theorem good_check_Stream : checkTop goodEnv 10 (.con 2) = .un := by decide

/-- `forall a. List[a] -> Stream` -/
def listToStream : Ty := .all 1 (.arr (.app (.con 1) (.bvar 0)) (.con 2))

theorem good_check_listToStream : checkTop goodEnv 10 listToStream = .un := by decide

/-- `Stream` has no value, whatever unknown types and opaque leaves mean. -/
theorem good_Stream_has_no_value (Ext : Interp) (Op : Nat → List Prop → Prop) :
    ¬sem Op (lfpW goodEnv Ext Op []) [] (.con 2) :=
  good_uninhabited_sound goodEnv_wf goodEnv_good Ext Op maxQuantifierVars 10 (.con 2)
    trivial trivial good_check_Stream

/-- Neither has `forall a. List[a] -> Stream`: the type asked about may put a
data type in a function argument, though a field of the fragment may not. -/
theorem good_listToStream_has_no_value (Ext : Interp) (Op : Nat → List Prop → Prop) :
    ¬sem Op (lfpW goodEnv Ext Op []) [] listToStream :=
  good_uninhabited_sound goodEnv_wf goodEnv_good Ext Op maxQuantifierVars 10 listToStream
    (by simp [listToStream, WF]) (by simp [listToStream, Adm, GoodQ]) good_check_listToStream

/-- The least fixed point is not empty: `List[Never]` has the value `Nil`. -/
theorem good_ListNever_has_value (Ext : Interp) (Op : Nat → List Prop → Prop) :
    sem Op (lfpW goodEnv Ext Op []) [] (.app (.con 1) (.con 0)) := by
  rw [sem_data (.inr ⟨_, _, rfl⟩)]
  simp only [semData, asData, spine]
  apply lfpW_intro goodEnv_good
  · intro a ha
    simp only [List.mem_cons, List.mem_nil_iff, or_false] at ha
    subst ha
    trivial
  · simp [Forced]
  · simp only [Body, goodEnv]
    rw [ite_eq_left_of_eq_true _ _ (by simp)]
    exact ⟨⟨0, []⟩, by simp, [], rfl, fun f hf => by cases hf⟩

end Inhabitedness
