namespace ParametricCallback

/-!
This file models the parametricity rule of the recursion checker.

The rule: at a call `f(args)` with `f : forall a. (A1, ..., An) -> R`, if every
`a` the caller supplies is a strict part of the recur target, then every `a`
that `f` supplies (to a callback, or as its result) is one too.

The model has types with one distinguished variable, standing for `a`. The
other quantified variables of `f` are closed types here: they get the
interpretation of whatever they were instantiated with.

What is proved:

- `rel_iff_map`, `rel_iff_comap`: for the relation "`x` is the strict part
  `y`", the relational interpretation of a type in which the caller only
  supplies (positive) is the graph of the inclusion of parts, and of a type in
  which `f` only supplies (negative) the graph of restriction to parts.
- `call_restricts`: a parametric `f` called on arguments that restrict to
  parts computes the same result as `f` at the type of parts, called on the
  restricted arguments. So the callbacks are only ever consulted on parts.
- `Example.count_eq`, `Example.count_unique`: for a tree whose children are a
  list, the equation `count(Branch(cs)) = f(cs, 1, (n, c) -> n + count(c))`
  has exactly one solution for every parametric `f`. The solution is built by
  well founded recursion that only calls `count` on children.

What is assumed: that `f` is parametric (`Parametric`). For a term of the
language that is the abstraction theorem, which is not proved here.

The second model, `Candidates` at the end of the file, has `forall`, `exists`
and type constructors with a declared variance, and values whose application
may not terminate.

## How the two models fit a proof for the language

The claim: a def the checker accepts terminates on every argument.

1. Outer induction on the value `v` of the recur target, in the checker's
   well founded order (`Candidates.recursion_terminates`). Let `C` be the
   values smaller than `v`. The def terminates on `C` by induction.
2. Inner induction on the body. The invariant is that a name the checker marks
   smaller is bound to a value in `C`, and every expression terminates. The
   other rules (patterns, thunk force, constructor rank) keep it as before.
3. At a call `f(args)` with `f : forall a. (A1, ..., An) -> R`, `f` is in the
   candidate of its type for every choice of candidate for `a`. That is the
   fundamental theorem of the reducibility proof of System F, with `forall`
   read as intersection over all candidates, `exists` as union, and a higher
   kinded variable as an operator on candidates. It is the one assumption
   here, and the only place existentials and higher kinds need work: they do
   not appear in the rule's own argument below. Choose `C` for `a`, and for
   every other quantified variable the candidate of what it was instantiated
   with.
4. Each argument must be in the candidate of `Ai` at `C`:
   - a lambda whose binder has type `a`: its body terminates for binders in
     `C`, which is the inner induction with the binder marked smaller
     (`Candidates.lambda_fits`);
   - an argument in whose type only `f` supplies `a`: any ordinary value fits
     (`Candidates.ordinary_argument_fits`). This is `mono`, and it is where
     declared variance is used;
   - an argument in whose type the caller supplies `a`: the values at `a`
     must be in `C`. The checker shows that only for an argument that is the
     target or a part of it, at positions reached through constructor fields
     and forced thunks, whose values are parts. Not proved here: it needs the
     model of data values that `TrustedForceProjection` has.
5. So the call terminates (`Candidates.call_terminates`). A result of type
   `a` is in `C` (`Candidates.result_is_part`). Any other result is an
   ordinary value provided the caller supplies no `a` through `R`
   (`Candidates.result_is_ordinary`); otherwise it could be a function that
   only terminates on `C`.

Covariance is used three times. Recursive types are covariant, so the order on
parts is well founded and no value of the target's type sits under an
invariant constructor. `mono` needs each constructor used at its declared
variance. And under a type constructor variable the rule gives up, since the
variance there is the instantiation's.

Open obligation: the constructor rank rule makes a value smaller whose fields
of opaque type (a type variable of the def, a safe existential) hold anything.
A parametric call can hand such a field's value to a binder, which is then
marked smaller without being in `C`. The value's type is opaque to the def, so
it can't be recursed on or matched, and the invariant has to be stated on
values with those positions erased, as the constructor rank rule's own
argument is.
-/

/-- Types with one distinguished variable. `cont` is a container: a shape and,
at each position of the shape, a value. Thunks (`Shape = Unit`, `Pos = Unit`),
options and lazily computed values are containers. -/
inductive Ty : Type 1 where
  | var : Ty
  | const (B : Type) : Ty
  | arrow (dom cod : Ty) : Ty
  | prod (left right : Ty) : Ty
  | list (elem : Ty) : Ty
  | cont (Shape : Type) (Pos : Shape → Type) (elem : Ty) : Ty

namespace Ty

/-- The values of a type when the variable is `A`. -/
def den (A : Type) : Ty → Type
  | var => A
  | const B => B
  | arrow d c => den A d → den A c
  | prod l r => den A l × den A r
  | list e => List (den A e)
  | cont S P e => (s : S) × (P s → den A e)

/-- Pointwise relation of two lists of the same length. -/
def listRel {X Y : Type} (r : X → Y → Prop) : List X → List Y → Prop
  | [], [] => True
  | x :: xs, y :: ys => r x y ∧ listRel r xs ys
  | _, _ => False

/-- The relational interpretation: the variable is read as `R`. -/
def rel {A A' : Type} (R : A → A' → Prop) :
    (t : Ty) → den A t → den A' t → Prop
  | var, x, y => R x y
  | const _, x, y => x = y
  | arrow d c, f, g => ∀ x y, rel R d x y → rel R c (f x) (g y)
  | prod l r, x, y => rel R l x.1 y.1 ∧ rel R r x.2 y.2
  | list e, xs, ys => listRel (rel R e) xs ys
  | cont _ _ e, x, y =>
      ∃ h : x.1 = y.1, ∀ p, rel R e (x.2 p) (y.2 (h ▸ p))

/-- `Pol true t`: the variable occurs only where a value of the type holds
values of the variable (the caller of a function taking a `t` supplies them).
`Pol false t`: only where a value of the type is given them. -/
def Pol : Bool → Ty → Prop
  | b, var => b = true
  | _, const _ => True
  | b, arrow d c => Pol (!b) d ∧ Pol b c
  | b, prod l r => Pol b l ∧ Pol b r
  | b, list e => Pol b e
  | b, cont _ _ e => Pol b e

mutual
  /-- A value over the parts is a value over the whole. -/
  def map {A A' : Type} (h : A' → A) :
      (t : Ty) → Pol true t → den A' t → den A t
    | var, _, x => h x
    | const _, _, x => x
    | arrow d c, hp, f => fun x => map h c hp.2 (f (comap h d hp.1 x))
    | prod l r, hp, x => (map h l hp.1 x.1, map h r hp.2 x.2)
    | list e, hp, xs => xs.map (map h e hp)
    | cont _ _ e, hp, x => ⟨x.1, fun p => map h e hp (x.2 p)⟩

  /-- A value that is only given values of the variable restricts to the
  parts. -/
  def comap {A A' : Type} (h : A' → A) :
      (t : Ty) → Pol false t → den A t → den A' t
    | var, hp, _ => nomatch hp
    | const _, _, x => x
    | arrow d c, hp, f => fun x => comap h c hp.2 (f (map h d hp.1 x))
    | prod l r, hp, x => (comap h l hp.1 x.1, comap h r hp.2 x.2)
    | list e, hp, xs => xs.map (comap h e hp)
    | cont _ _ e, hp, x => ⟨x.1, fun p => comap h e hp (x.2 p)⟩
end

theorem listRel_iff_map {X Y : Type} (r : X → Y → Prop) (m : Y → X)
    (hr : ∀ x y, r x y ↔ x = m y) :
    ∀ (xs : List X) (ys : List Y), listRel r xs ys ↔ xs = ys.map m
  | [], [] => by simp [listRel]
  | [], _ :: _ => by simp [listRel]
  | _ :: _, [] => by simp [listRel]
  | x :: xs, y :: ys => by
      simp [listRel, hr, listRel_iff_map r m hr xs ys]

theorem listRel_iff_comap {X Y : Type} (r : X → Y → Prop) (m : X → Y)
    (hr : ∀ x y, r x y ↔ y = m x) :
    ∀ (xs : List X) (ys : List Y), listRel r xs ys ↔ ys = xs.map m
  | [], [] => by simp [listRel]
  | [], _ :: _ => by simp [listRel]
  | _ :: _, [] => by simp [listRel]
  | x :: xs, y :: ys => by
      simp [listRel, hr, listRel_iff_comap r m hr xs ys]

/-- The relation "x is the part y", for an inclusion `h` of parts. -/
def graph {A A' : Type} (h : A' → A) : A → A' → Prop :=
  fun x y => x = h y

mutual
  /-- Where only the caller supplies, two values are related exactly when the
  first is the second read as a value over the whole. -/
  theorem rel_iff_map {A A' : Type} (h : A' → A) :
      ∀ (t : Ty) (hp : Pol true t) (x : den A t) (y : den A' t),
        rel (graph h) t x y ↔ x = map h t hp y
    | var, _, _, _ => Iff.rfl
    | const _, _, x, y => by simp [rel, map]
    | arrow d c, hp, f, g => by
        constructor
        · intro hfg
          funext x
          exact (rel_iff_map h c hp.2 _ _).mp
            (hfg x _ ((rel_iff_comap h d hp.1 x _).mpr rfl))
        · intro hf x y hxy
          have hy := (rel_iff_comap h d hp.1 x y).mp hxy
          subst hf
          subst hy
          exact (rel_iff_map h c hp.2 _ _).mpr rfl
    | prod l r, hp, x, y => by
        simp only [rel, map]
        rw [rel_iff_map h l hp.1, rel_iff_map h r hp.2]
        constructor
        · intro hxy
          exact Prod.ext hxy.1 hxy.2
        · intro hxy
          subst hxy
          exact ⟨rfl, rfl⟩
    | list e, hp, xs, ys => by
        simp only [rel, map]
        exact listRel_iff_map _ _ (rel_iff_map h e hp) xs ys
    | cont _ _ e, hp, ⟨s, k⟩, ⟨s', k'⟩ => by
        simp only [rel, map]
        constructor
        · rintro ⟨hs, hk⟩
          cases hs
          congr
          funext p
          exact (rel_iff_map h e hp _ _).mp (hk p)
        · intro hxy
          cases hxy
          exact ⟨rfl, fun p => (rel_iff_map h e hp _ _).mpr rfl⟩

  /-- Where only the function supplies, two values are related exactly when
  the second is the first restricted to parts. -/
  theorem rel_iff_comap {A A' : Type} (h : A' → A) :
      ∀ (t : Ty) (hp : Pol false t) (x : den A t) (y : den A' t),
        rel (graph h) t x y ↔ y = comap h t hp x
    | var, hp, _, _ => nomatch hp
    | const _, _, x, y => by
        simp only [rel, comap]
        exact eq_comm
    | arrow d c, hp, f, g => by
        constructor
        · intro hfg
          funext y
          exact (rel_iff_comap h c hp.2 _ _).mp
            (hfg _ y ((rel_iff_map h d hp.1 _ y).mpr rfl))
        · intro hg x y hxy
          have hx := (rel_iff_map h d hp.1 x y).mp hxy
          subst hg
          subst hx
          exact (rel_iff_comap h c hp.2 _ _).mpr rfl
    | prod l r, hp, x, y => by
        simp only [rel, comap]
        rw [rel_iff_comap h l hp.1, rel_iff_comap h r hp.2]
        constructor
        · intro hxy
          exact Prod.ext hxy.1 hxy.2
        · intro hxy
          subst hxy
          exact ⟨rfl, rfl⟩
    | list e, hp, xs, ys => by
        simp only [rel, comap]
        exact listRel_iff_comap _ _ (rel_iff_comap h e hp) xs ys
    | cont _ _ e, hp, ⟨s, k⟩, ⟨s', k'⟩ => by
        simp only [rel, comap]
        constructor
        · rintro ⟨hs, hk⟩
          cases hs
          congr
          funext p
          exact (rel_iff_comap h e hp _ _).mp (hk p)
        · intro hxy
          cases hxy
          exact ⟨rfl, fun p => (rel_iff_comap h e hp _ _).mpr rfl⟩
end

/-- A family of values, one for each choice of the variable, is parametric
when any two members are related by every relation. -/
def Parametric (t : Ty) (f : ∀ A : Type, den A t) : Prop :=
  ∀ (A A' : Type) (R : A → A' → Prop), rel R t (f A) (f A')

/-- The rule. `f : forall a. args -> res` is parametric, the caller supplies
no `a` through the result (`res` is positive), and the arguments `x` restrict
to arguments `y` over the parts `A'`. Then the call computes what `f` at the
type of parts computes from the restricted arguments. Where `res` is the
variable itself, this says the result is a part. -/
theorem call_restricts {args res : Ty} {f : ∀ A : Type, den A (arrow args res)}
    (hf : Parametric (arrow args res) f) (hres : Pol true res)
    {A A' : Type} (h : A' → A) (x : den A args) (y : den A' args)
    (hxy : rel (graph h) args x y) :
    f A x = map h res hres (f A' y) :=
  (rel_iff_map h res hres _ _).mp (hf A A' (graph h) x y hxy)

/-- An argument in which the caller supplies the variable restricts when it is
made of parts. -/
theorem source_restricts {A A' : Type} (h : A' → A) (t : Ty)
    (hp : Pol true t) (y : den A' t) :
    rel (graph h) t (map h t hp y) y :=
  (rel_iff_map h t hp _ _).mpr rfl

/-- An argument that is only given values of the variable, such as a
callback, always restricts. -/
theorem sink_restricts {A A' : Type} (h : A' → A) (t : Ty)
    (hp : Pol false t) (x : den A t) :
    rel (graph h) t x (comap h t hp x) :=
  (rel_iff_comap h t hp _ _).mpr rfl

end Ty

namespace Example

open Ty

/-- A tree whose children are in a list: recursion goes through `List`. -/
inductive Tree where
  | leaf : Tree
  | branch : List Tree → Tree

/-- `forall a. (List[a], Int, (Int, a) -> Int) -> Int` -/
def foldTy : Ty :=
  arrow (prod (list var) (prod (const Nat) (arrow (prod (const Nat) var) (const Nat))))
    (const Nat)

abbrev Fold := ∀ A : Type, den A foldTy

/-- Call a fold with its three arguments. -/
def run (f : Fold) (X : Type) (xs : List X) (init : Nat) (cb : Nat → X → Nat) : Nat :=
  f X (xs, init, fun nc => cb nc.1 nc.2)

theorem attach_map_val {X : Type} (p : X → Prop) :
    ∀ (xs : List X) (hxs : ∀ x, x ∈ xs → p x),
      xs = (xs.pmap Subtype.mk hxs).map Subtype.val
  | [], _ => rfl
  | x :: xs, hxs => by
      simp only [List.pmap, List.map]
      exact congrArg (x :: ·)
        (attach_map_val p xs (fun y hy => hxs y (List.mem_cons_of_mem x hy)))

/-- A parametric fold over a list whose elements all satisfy `p` only consults
its callback on elements satisfying `p`: the call equals the call at the type
of such elements, with the callback restricted to them. -/
theorem run_restricts (f : Fold) (hf : Parametric foldTy f)
    {X : Type} (p : X → Prop) (xs : List X) (hxs : ∀ x, x ∈ xs → p x)
    (init : Nat) (cb : Nat → X → Nat) :
    run f X xs init cb =
      run f { x // p x } (xs.pmap Subtype.mk hxs) init (fun n y => cb n y.val) := by
  have hpol : Pol true (const Nat) := trivial
  unfold run
  refine call_restricts (args := prod (list var)
      (prod (const Nat) (arrow (prod (const Nat) var) (const Nat))))
    (res := const Nat) hf hpol Subtype.val _ _ ?_
  refine ⟨?_, rfl, ?_⟩
  · exact (rel_iff_map Subtype.val (list var) rfl _ _).mpr (attach_map_val p xs hxs)
  · intro a b hab
    have h1 : a.1 = b.1 := hab.1
    have h2 : a.2 = b.2.val := hab.2
    show cb a.1 a.2 = cb b.1 b.2.val
    rw [h1, h2]

theorem child_lt (cs : List Tree) :
    ∀ c, c ∈ cs → sizeOf c < sizeOf (Tree.branch cs) := by
  intro c hc
  have := List.sizeOf_lt_of_mem hc
  simp only [Tree.branch.sizeOf_spec]
  omega

/-- The recursive def, written so that it only calls itself on children: the
callback's argument carries the proof that it is one. -/
def count (f : Fold) : Tree → Nat
  | .leaf => 1
  | .branch cs =>
      run f { c // sizeOf c < sizeOf (Tree.branch cs) }
        (cs.pmap Subtype.mk (child_lt cs)) 1 (fun n c => n + count f c.val)
termination_by t => sizeOf t
decreasing_by exact c.property

/-- What the user wrote: the callback calls `count` on whatever `f` gives it.
`count` satisfies that equation for every parametric `f`. -/
theorem count_eq (f : Fold) (hf : Parametric foldTy f) (cs : List Tree) :
    count f (.branch cs) = run f Tree cs 1 (fun n c => n + count f c) := by
  rw [count]
  exact (run_restricts f hf (fun c => sizeOf c < sizeOf (Tree.branch cs)) cs
    (child_lt cs) 1 (fun n c => n + count f c)).symm

/-- The equation has no other solution. -/
theorem count_unique (f : Fold) (hf : Parametric foldTy f) (g : Tree → Nat)
    (hleaf : g .leaf = 1)
    (hbranch : ∀ cs, g (.branch cs) = run f Tree cs 1 (fun n c => n + g c)) :
    ∀ t, g t = count f t := by
  intro t
  induction t using (measure (sizeOf : Tree → Nat)).wf.induction with
  | _ t ih =>
    cases t with
    | leaf => rw [hleaf, count]
    | branch cs =>
      rw [hbranch, count_eq f hf,
        run_restricts f hf (fun c => sizeOf c < sizeOf (Tree.branch cs)) cs
          (child_lt cs) 1 (fun n c => n + g c),
        run_restricts f hf (fun c => sizeOf c < sizeOf (Tree.branch cs)) cs
          (child_lt cs) 1 (fun n c => n + count f c)]
      congr
      funext n c
      rw [ih c.val c.property]

end Example

namespace Candidates

/-!
The second model has the quantifiers the first leaves out. Values are untyped
and application may fail to terminate (`app f x = none`). A type is read as a
candidate: a set of values. `forall` is the intersection over every candidate
and `exists` the union, which is how they are read in a reducibility proof.
A type constructor, whether a data type or a higher kinded variable, is an
operator on candidates with a declared variance.

What is proved:

- `mono`: where `f` only supplies the variable, shrinking its candidate only
  enlarges the type's candidate, and where the caller only supplies it, only
  shrinks it. This goes through `forall`, `exists`, and a constructor used at
  its declared variance. Under an invariant constructor the variable must not
  occur. This is the one place variance is needed.
- `call_terminates`, `result_is_part`, `result_is_ordinary`,
  `ordinary_argument_fits`: the rule, from the single assumption that `f` is in
  the candidate of `forall a. args -> res`.
- `recursion_terminates`: the outer induction on the target.

What is assumed: that a term of the language is in the candidate of its type
for every choice of candidates (the fundamental theorem of the reducibility
argument), and that each constructor's operator respects its declared
variance.
-/

/-- A set of values. -/
abbrev Cand (Val : Type) := Val → Prop

inductive Variance where
  | co
  | contra
  | inv

/-- Types with variables as de Bruijn indices. `con j t` applies constructor
`j` (a data type or a higher kinded variable) to `t`. -/
inductive Ty : Type where
  | var (i : Nat) : Ty
  | arrow (dom cod : Ty) : Ty
  | all (body : Ty) : Ty
  | ex (body : Ty) : Ty
  | con (j : Nat) (arg : Ty) : Ty

/-- Bind a new variable 0 to `C`. -/
def cons {Val : Type} (C : Cand Val) (ρ : Nat → Cand Val) : Nat → Cand Val
  | 0 => C
  | i + 1 => ρ i

section

variable {Val : Type}
variable (app : Val → Val → Option Val)
variable (η : Nat → Cand Val → Cand Val)

/-- The candidate of a type. A function is in `arrow d c` when it terminates
on every value of `d`, with a result in `c`. -/
def V : Ty → (Nat → Cand Val) → Cand Val
  | .var i, ρ => ρ i
  | .arrow d c, ρ => fun f => ∀ x, V d ρ x → ∃ y, app f x = some y ∧ V c ρ y
  | .all t, ρ => fun v => ∀ C : Cand Val, V t (cons C ρ) v
  | .ex t, ρ => fun v => ∃ C : Cand Val, V t (cons C ρ) v
  | .con j t, ρ => η j (V t ρ)

/-- `Pol vr true i t`: variable `i` occurs in `t` only where a value of the
type holds values of the variable. `Pol vr false i t`: only where a value of
the type is given them. Under an invariant constructor it must not occur. -/
def Pol (vr : Nat → Variance) : Bool → Nat → Ty → Prop
  | b, i, .var k => k = i → b = true
  | b, i, .arrow d c => Pol vr (!b) i d ∧ Pol vr b i c
  | b, i, .all t => Pol vr b (i + 1) t
  | b, i, .ex t => Pol vr b (i + 1) t
  | b, i, .con j t =>
      match vr j with
      | .co => Pol vr b i t
      | .contra => Pol vr (!b) i t
      | .inv => Pol vr true i t ∧ Pol vr false i t

/-- Each constructor's operator respects its declared variance. -/
def Respects (vr : Nat → Variance) : Prop :=
  ∀ j, match vr j with
    | .co => ∀ C D : Cand Val, (∀ v, C v → D v) → ∀ v, η j C v → η j D v
    | .contra => ∀ C D : Cand Val, (∀ v, C v → D v) → ∀ v, η j D v → η j C v
    | .inv => True

/-- The two environments agree except at `i`, where the first is smaller. -/
def Le (i : Nat) (ρ ρ' : Nat → Cand Val) : Prop :=
  (∀ v, ρ i v → ρ' i v) ∧ ∀ k, k ≠ i → ρ k = ρ' k

theorem Le.cons {i : Nat} {ρ ρ' : Nat → Cand Val} (h : Le i ρ ρ')
    (C : Cand Val) : Le (i + 1) (cons C ρ) (cons C ρ') := by
  refine ⟨h.1, ?_⟩
  intro k hk
  cases k with
  | zero => rfl
  | succ k => exact h.2 k (fun hki => hk (congrArg (· + 1) hki))

/-- Monotonicity in a variable, by its polarity. -/
theorem mono (vr : Nat → Variance) (hη : Respects η vr) :
    ∀ (t : Ty) (i : Nat) (ρ ρ' : Nat → Cand Val), Le i ρ ρ' →
      (Pol vr true i t → ∀ v, V app η t ρ v → V app η t ρ' v) ∧
      (Pol vr false i t → ∀ v, V app η t ρ' v → V app η t ρ v) := by
  intro t
  induction t with
  | var k =>
    intro i ρ ρ' hle
    constructor
    · intro _ v hv
      by_cases hk : k = i
      · subst hk
        exact hle.1 v hv
      · show ρ' k v
        rw [← hle.2 k hk]
        exact hv
    · intro hp v hv
      have hk : k ≠ i := fun hki => Bool.noConfusion (hp hki)
      show ρ k v
      rw [hle.2 k hk]
      exact hv
  | arrow d c ihd ihc =>
    intro i ρ ρ' hle
    constructor
    · intro hp f hf x hx
      obtain ⟨y, hy, hcy⟩ := hf x ((ihd i ρ ρ' hle).2 hp.1 x hx)
      exact ⟨y, hy, (ihc i ρ ρ' hle).1 hp.2 y hcy⟩
    · intro hp f hf x hx
      obtain ⟨y, hy, hcy⟩ := hf x ((ihd i ρ ρ' hle).1 hp.1 x hx)
      exact ⟨y, hy, (ihc i ρ ρ' hle).2 hp.2 y hcy⟩
  | all t ih =>
    intro i ρ ρ' hle
    constructor
    · intro hp v hv C
      exact (ih (i + 1) _ _ (hle.cons C)).1 hp v (hv C)
    · intro hp v hv C
      exact (ih (i + 1) _ _ (hle.cons C)).2 hp v (hv C)
  | ex t ih =>
    intro i ρ ρ' hle
    constructor
    · rintro hp v ⟨C, hv⟩
      exact ⟨C, (ih (i + 1) _ _ (hle.cons C)).1 hp v hv⟩
    · rintro hp v ⟨C, hv⟩
      exact ⟨C, (ih (i + 1) _ _ (hle.cons C)).2 hp v hv⟩
  | con j t ih =>
    intro i ρ ρ' hle
    have hj := hη j
    simp only [Pol, V]
    cases hvr : vr j with
    | co =>
      rw [hvr] at hj
      simp only
      exact ⟨fun hp => hj _ _ ((ih i ρ ρ' hle).1 hp),
        fun hp => hj _ _ ((ih i ρ ρ' hle).2 hp)⟩
    | contra =>
      rw [hvr] at hj
      simp only
      exact ⟨fun hp => hj _ _ ((ih i ρ ρ' hle).2 hp),
        fun hp => hj _ _ ((ih i ρ ρ' hle).1 hp)⟩
    | inv =>
      simp only
      have heq : ∀ hp : Pol vr true i t ∧ Pol vr false i t,
          V app η t ρ = V app η t ρ' := by
        intro hp
        funext v
        exact propext ⟨(ih i ρ ρ' hle).1 hp.1 v, (ih i ρ ρ' hle).2 hp.2 v⟩
      exact ⟨fun hp v hv => heq hp ▸ hv, fun hp v hv => heq hp ▸ hv⟩

/-- Changing only the candidate of variable 0, to a larger one. -/
theorem le_cons_zero (ρ : Nat → Cand Val) {C T : Cand Val}
    (hCT : ∀ v, C v → T v) : Le 0 (cons C ρ) (cons T ρ) := by
  refine ⟨hCT, ?_⟩
  intro k hk
  cases k with
  | zero => exact absurd rfl hk
  | succ k => rfl

/-- The rule. `f` is in the candidate of `forall a. args -> res`. Pick any
candidate `C` for `a`: the strict parts of the target on which the def being
checked terminates. If the argument is in the candidate of `args` at `C`, the
call terminates. -/
theorem call_terminates {args res : Ty} {ρ : Nat → Cand Val} {f : Val}
    (hf : V app η (.all (.arrow args res)) ρ f) (C : Cand Val) (x : Val)
    (hx : V app η args (cons C ρ) x) :
    ∃ y, app f x = some y ∧ V app η res (cons C ρ) y :=
  hf C x hx

/-- Where the result's type is the variable, the result is in `C`: a part. -/
theorem result_is_part {args : Ty} {ρ : Nat → Cand Val} {f : Val}
    (hf : V app η (.all (.arrow args (.var 0))) ρ f) (C : Cand Val) (x : Val)
    (hx : V app η args (cons C ρ) x) :
    ∃ y, app f x = some y ∧ C y :=
  hf C x hx

/-- Where the caller supplies no `a` through the result, the result is an
ordinary value of the result type at `T`, the candidate of what `a` was
instantiated with. Without this condition the result could be a function
that only terminates on parts, which the rest of the program would call on
anything. -/
theorem result_is_ordinary (vr : Nat → Variance) (hη : Respects η vr)
    {args res : Ty} {ρ : Nat → Cand Val} {f : Val}
    (hf : V app η (.all (.arrow args res)) ρ f) (hres : Pol vr true 0 res)
    {C T : Cand Val} (hCT : ∀ v, C v → T v) (x : Val)
    (hx : V app η args (cons C ρ) x) :
    ∃ y, app f x = some y ∧ V app η res (cons T ρ) y := by
  obtain ⟨y, hy, hvy⟩ := hf C x hx
  exact ⟨y, hy, (mono app η vr hη res 0 _ _ (le_cons_zero ρ hCT)).1 hres y hvy⟩

/-- An argument in which only `f` supplies `a`, such as a callback the caller
did not write as a lambda, fits as it is: an ordinary value of the type at `T`
is in the candidate at `C`. -/
theorem ordinary_argument_fits (vr : Nat → Variance) (hη : Respects η vr)
    {t : Ty} {ρ : Nat → Cand Val} (ht : Pol vr false 0 t)
    {C T : Cand Val} (hCT : ∀ v, C v → T v) (x : Val)
    (hx : V app η t (cons T ρ) x) :
    V app η t (cons C ρ) x :=
  (mono app η vr hη t 0 _ _ (le_cons_zero ρ hCT)).2 ht x hx

/-- A callback written as a lambda fits when it terminates on every part: that
is what checking its body with the binder marked smaller establishes. -/
theorem lambda_fits {c : Ty} {ρ : Nat → Cand Val} {C : Cand Val} {cb : Val}
    (hcb : ∀ u, C u → ∃ y, app cb u = some y ∧ V app η c (cons C ρ) y) :
    V app η (.arrow (.var 0) c) (cons C ρ) cb :=
  hcb

/-- The outer induction. `lt` is the checker's well founded order on values
of the target's type. If the def terminates at `v` whenever it terminates on
everything smaller, it terminates everywhere. -/
theorem recursion_terminates (lt : Val → Val → Prop) (hwf : WellFounded lt)
    (dom res : Cand Val) (g : Val)
    (hbody : ∀ v, dom v →
      (∀ u, lt u v → dom u → ∃ y, app g u = some y ∧ res y) →
      ∃ y, app g v = some y ∧ res y) :
    ∀ v, dom v → ∃ y, app g v = some y ∧ res y := by
  intro v
  induction v using hwf.induction with
  | _ v ih => exact fun hv => hbody v hv (fun u hu hdu => ih u hu hdu)

end

end Candidates

end ParametricCallback
