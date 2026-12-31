namespace FunctionFieldProjection

/-!
# Structural descent through a function field

Two readings of `More(x: X, fn: X -> Foo)` give different rules for choosing
the input. First take X to be fixed independently of the recursive type.
As usual for a Lean inductive, values are inductively generated and functions
are total. There is no height index or bound on the results of a function.
-/

universe u

inductive Foo (X : Type u) where
  | done (result : Int)
  | more (x : X) (fn : X → Foo X)

variable {X : Type u}

/-- The recursive occurrences in the field are indexed by *all* inputs. -/
inductive Child : Foo X → Foo X → Prop where
  | apply (x : X) (fn : X → Foo X) (y : X) : Child (fn y) (.more x fn)

theorem wellFoundedChild : WellFounded (Child (X := X)) := by
  constructor
  intro t
  induction t with
  | done => exact Acc.intro _ fun _ h => by cases h
  | more x fn ih =>
    constructor
    intro _ h
    cases h with
    | apply _ _ y => exact ih y

theorem wellFoundedDescendant : WellFounded (Relation.TransGen (Child (X := X))) :=
  wellFoundedChild.transGen

example (th : Unit → Foo Unit) : Child (th ()) (.more () th) :=
  .apply () th ()

/-- Lean also accepts the proposed loop directly by structural recursion. -/
def run : Foo X → Int
  | .done result => result
  | .more x fn => run (fn x)
termination_by structural t => t

/-! One parent can have children of arbitrarily large finite depth. -/

def chain : Nat → Foo Nat
  | 0 => .done 0
  | n + 1 => .more 0 (fun _ => chain n)

theorem noNatRank (rank : Foo Nat → Nat)
    (decreases : ∀ a b, Child a b → rank a < rank b) : False := by
  have lower (n : Nat) : n ≤ rank (chain n) := by
    induction n with
    | zero => exact Nat.zero_le _
    | succ n ih =>
      exact Nat.lt_of_le_of_lt ih (decreases _ _ (.apply 0 (fun _ => chain n) 0))
  let root : Foo Nat := .more 0 chain
  exact Nat.not_lt_of_ge (lower (rank root))
    (decreases _ root (.apply 0 chain (rank root)))

/-!
## A sufficient test for a proposed projection

For a monotone constructor interpretation F, `Mu F` is its least fixed point.
Read `F P t` as "t has one layer of constructors with recursive occurrences
interpreted by P". Test a new edge against *arbitrary* P. Testing only at
`Mu F` would show that the result was well typed, and even the identity
function would pass. Several projections can use this test together when
they use the same F.
-/

section

variable {V : Type u} {F : (V → Prop) → V → Prop} {R S : V → V → Prop}

def Mu (F : (V → Prop) → V → Prop) (t : V) : Prop :=
  ∀ P : V → Prop, (∀ v, F P v → P v) → P t

def Projects (F : (V → Prop) → V → Prop) (R : V → V → Prop) : Prop :=
  ∀ P t, F P t → ∀ child, R child t → P child

theorem Projects.union (hr : Projects F R) (hs : Projects F S) :
    Projects F (fun a b => R a b ∨ S a b) :=
  fun P t ht child h => h.elim (hr P t ht child) (hs P t ht child)

theorem Projects.wellFounded (h : Projects F R) :
    WellFounded (InvImage R (fun t : {v // Mu F v} => t.val)) := by
  constructor
  intro t
  apply InvImage.accessible
  exact t.property (Acc R) fun v hv => .intro v (h (Acc R) v hv)

/-!
## Combining projections with constructor rank

Use a single relation R for all observable children, including function
results and values passed to callbacks. For polymorphic recursion take V
to include all instances of the family. A rank step must justify *every*
observable child of the rebuilt constructor relative to the old node.
This is the semantic obligation of the checker's field analysis. A lower
constructor index alone would allow rebuilding More(parent, id).
-/

inductive Below (R : V → V → Prop) (rank : V → Nat) : V → V → Prop where
  | child : R a b → Below R rank a b
  | rebuild : rank a < rank b →
      (∀ z, R z a → Below R rank z b) → Below R rank a b
  | trans : Below R rank a b → Below R rank b c → Below R rank a c

theorem wellFoundedBelow (wf : WellFounded R) (rank : V → Nat) :
    WellFounded (Below R rank) := by
  -- Given accessibility of the children, prove accessibility of a node
  -- by induction on its constructor index.
  have close (b : V) :
      (∀ z, R z b → Acc (Below R rank) z) → Acc (Below R rank) b := by
    induction (measure rank).wf.apply b with
    | intro b prev lower =>
      clear prev
      intro children
      constructor
      intro a edge
      induction edge with
      | child h => exact children _ h
      | rebuild lt _ ih =>
        exact lower _ lt fun z hz => ih z hz lower children
      | trans left _ _ ih => exact (ih lower children).inv left
  constructor
  intro t
  induction wf.apply t with
  | intro v _ ih => exact close v ih

end

namespace Packed

/-!
## A constructor-local existential

    enum Foo:
      Done(result: Int)
      More[x](foo: x, fn: x -> Foo)

Here the producer chooses the input type. Modelling it as a smaller Lean
universe would rule out packing `Foo` itself. Instead, take a set of raw
arguments A and a set of raw nodes V, which may be the same set. A view
observes one constructor. It can describe cycles. `none` means the application
has no result. We don't assume totality outside the hidden input predicate.
-/

universe v

inductive View (A : Type u) (V : Type v) where
  | done (result : Int)
  | more (x : A) (fn : A → Option V)

variable {A : Type u} {V : Type v}

/-- Interpret one layer of `Int + (∃ X, X × (X → P))` on raw values. -/
def layer (P : V → Prop) : View A V → Prop
  | .done _ => True
  | .more x fn =>
    ∃ X : A → Prop, X x ∧ ∀ y, X y → ∃ t, fn y = some t ∧ P t

/-- For this shape, the whole package gives exactly the guarantee of a thunk.
The forward direction uses the shared witness, the reverse uses a singleton. -/
theorem layer_more (P : V → Prop) (x : A) (fn : A → Option V) :
    layer P (.more x fn) ↔ ∃ t, fn x = some t ∧ P t := by
  constructor
  · rintro ⟨_, hx, hf⟩
    exact hf x hx
  · intro h
    exact ⟨(· = x), rfl, fun _ he => he.symm ▸ h⟩

/-- Which inputs are guaranteed to work from the package shape alone?
For necessity, choose the identity as the function and a singleton as P. -/
theorem guaranteed_input_iff (x y : A) :
    (∀ (V : Type u) (P : V → Prop) (fn : A → Option V),
      layer P (.more x fn) → ∃ child, fn y = some child ∧ P child) ↔ y = x := by
  constructor
  · intro h
    obtain ⟨child, eq, hx⟩ := h A (· = x) some
      ((layer_more _ _ _).mpr ⟨x, rfl, rfl⟩)
    exact (Option.some.inj eq).trans hx
  · rintro rfl V P fn
    exact (layer_more P _ fn).mp

variable (view : V → View A V)

abbrev Member := Mu (fun P v => layer P (view v))

/-- Operational rules for `run`, independent of the predicate interpretation. -/
inductive Runs : V → Int → Prop where
  | done : view t = .done n → Runs t n
  | more : view t = .more x fn → fn x = some child → Runs child n → Runs t n

theorem member_iff_runs (t : V) : Member view t ↔ ∃ n, Runs view t n := by
  constructor
  · intro h
    apply h
    intro v hv
    cases e : view v with
    | done n => exact ⟨n, .done e⟩
    | more x fn =>
      rw [e] at hv
      obtain ⟨child, hfn, n, ih⟩ := (layer_more _ _ _).mp hv
      exact ⟨n, .more e hfn ih⟩
  · rintro ⟨n, h⟩ P closed
    induction h with
    | done e =>
      apply closed
      rw [e]
      trivial
    | more e hfn _ ih =>
      apply closed
      rw [e]
      exact (layer_more _ _ _).mpr ⟨_, hfn, ih⟩

inductive Step : V → V → Prop where
  | call : view t = .more x fn → fn x = some child → Step child t

theorem stored_projects :
    Projects (fun P v => layer P (view v)) (Step view) := by
  intro P v hv child step
  cases step with
  | call e hfn =>
    rw [e] at hv
    obtain ⟨_, hout, hp⟩ := (layer_more _ _ _).mp hv
    cases Option.some.inj (hfn.symm.trans hout)
    exact hp

/-- Well-foundedness alone would also allow a stuck application, hence the
separate termination theorem above. -/
theorem wellFoundedStep :
    WellFounded (InvImage (Step view) (fun t : {v // Member view v} => t.val)) :=
  (stored_projects view).wellFounded

/-- A package with hidden type Foo, stored argument Done(0) and function id.
Feeding the parent back instead would give a self-edge, even for a member. -/
def exampleView : Bool → View Bool Bool
  | false => .done 0
  | true => .more false some

theorem arbitrary_input_counterexample :
    Member exampleView true ∧
    ∃ x fn, exampleView true = .more x fn ∧ fn true = some true := by
  constructor
  · exact (member_iff_runs exampleView true).mpr ⟨0, .more rfl rfl (.done rfl)⟩
  · exact ⟨false, some, rfl, rfl⟩

end Packed

namespace Family

/-!
## A mixed example

Index nodes by their type arguments. A node can carry both the packed
function and a field that sends children to a callback on the same input.
`send t x y` records any possible delivery of y at input x, including
deliveries made later by a returned function. We reason about which
arguments the callback sees, assuming the field respects its input type.
The child may be at a different index from the parent.
-/

variable {I A : Type u} {V : I → Type u}
  (view : Sigma V → Packed.View A (Sigma V))
  (send : Sigma V → A → Sigma V → Prop)

def layer (P : Sigma V → Prop) (t : Sigma V) : Prop :=
  Packed.layer P (view t) ∧
    ∀ x fn, view t = .more x fn →
      ∃ X : A → Prop, X x ∧ ∀ z, X z → ∀ y, send t z y → P y

def callback (y t : Sigma V) : Prop :=
  ∃ x fn, view t = .more x fn ∧ send t x y

theorem wellFoundedMixed (rank : {t // Mu (layer view send) t} → Nat) :
    WellFounded (Below
      (InvImage (fun y t => Packed.Step view y t ∨ callback view send y t) Subtype.val)
      rank) := by
  have direct : Projects (layer view send) (Packed.Step view) :=
    fun P t h => Packed.stored_projects view P t h.1
  have viaCallback : Projects (layer view send) (callback view send) := by
    rintro P t h y ⟨x, fn, e, sent⟩
    obtain ⟨_, hx, delivers⟩ := h.2 x fn e
    exact delivers x hx y sent
  exact wellFoundedBelow (direct.union viaCallback).wellFounded rank

end Family

end FunctionFieldProjection
