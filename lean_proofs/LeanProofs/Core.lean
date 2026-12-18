import LeanProofs.Inhabitedness

namespace Core

open Inhabitedness

/-!
# A core calculus for Bosatsu's typed expressions

This file only defines things: terms, an interpreter and a typing judgment.
`CoreSoundness` states what should be true of them.

The calculus is a cut-down `TypedExpr`:

* Types are `Inhabitedness.Ty`, so the inhabitedness checker and its semantics
  apply to them directly. A type variable in scope is an `fvar`, named by its
  level; `k` in the judgment counts the type variables in scope.
* Term variables are de Bruijn indices. Functions take one argument.
* `tlam` / `tapp` are `Generic(ForAll)` and its instantiation, `pack` /
  `unpack` are `Generic(Exists)` and its use. Types are erased when a program
  runs.
* `mtch` is a match on the constructors of one data type, one optional branch
  per constructor, binding all fields. Nested patterns, literals, guards and
  list or string patterns are left to a pattern compiler. A branch may be
  omitted exactly when the inhabitedness checker calls its constructor
  Uninhabited, which is what `TotalityCheck` allows.
* `fix` is a `def` with `recur` on its argument: the function may only be
  called on a field, of the argument's own type, of the argument or of a value
  already known smaller. The other rules of `recursion.md` (tuple targets,
  constructor rank, callbacks, forcing, `Int`) are not here yet.
* There are no externals and no top-level bindings: a program is one closed
  term.

## Keeping it small

`Checked` is the kernel of the soundness argument: the one judgment that has
to be right, as Lean's kernel is for Lean. Two rules follow.

* A feature of the full language reaches this file by desugaring (nested
  patterns and guards to `mtch`), not as a new rule of `Checked`. The rules of
  `recursion.md` are the exception: they decide what terminates, so each one
  needs a rule here.
* The compiler is to be related to `Checked` one program at a time: it emits a
  term of `Tm`, and a checker for `Checked` accepts it. `Infer`,
  `TotalityCheck` and the recursion check are then the elaborator, and need no
  proof of their own.
-/

inductive Tm where
  | var (i : Nat)
  /-- A literal `v` of the built-in type `prim p`. -/
  | lit (p v : Nat)
  | lam (a : Ty) (body : Tm)
  | app (f x : Tm)
  /-- `fix a b body`: a recursive function from `a` to `b`. In `body`, index 0
  is the argument and index 1 the function itself. -/
  | fix (a b : Ty) (body : Tm)
  | tlam (n : Nat) (e : Tm)
  | tapp (e : Tm) (ts : List Ty)
  /-- `pack ts e n b`: `e`, at the type `exists n. b` with witnesses `ts`. -/
  | pack (ts : List Ty) (e : Tm) (n : Nat) (b : Ty)
  /-- `unpack e body`: `body` with index 0 bound to the packed value of `e`. -/
  | unpack (e body : Tm)
  | let_ (e body : Tm)
  /-- `con d c targs exs args`: constructor `c` of data type `d` at type
  arguments `targs`, with existential witnesses `exs`. -/
  | con (d c : Nat) (targs exs : List Ty) (args : List Tm)
  /-- `mtch s bs`: branch `bs[c]` runs when `s` is constructor `c`, with the
  fields bound (index 0 is the first field). `none` is an omitted branch. -/
  | mtch (s : Tm) (bs : List (Option Tm))

/-! ## Running a program -/

inductive Val where
  | lit (p v : Nat)
  | con (d c : Nat) (args : List Val)
  | clo (env : List Val) (body : Tm)
  | fixc (env : List Val) (body : Tm)

/-- What running a program for a bounded number of steps gives: a value, out
of steps, or a crash. Memory is unbounded, so running out of it is not here. -/
inductive Res (α : Type) where
  | ok (a : α)
  | timeout
  | wrong

mutual
/--
`eval fuel env t`. `wrong` is returned for an unbound variable, a call of
something that is not a function, and a match that no branch takes. `timeout`
is returned only when `fuel` runs out.
-/
def eval : Nat → List Val → Tm → Res Val
  | 0, _, _ => .timeout
  | n + 1, ρ, t =>
    match t with
    | .var i =>
        match ρ[i]? with
        | some v => .ok v
        | none => .wrong
    | .lit p v => .ok (.lit p v)
    | .lam _ b => .ok (.clo ρ b)
    | .fix _ _ b => .ok (.fixc ρ b)
    | .app f a =>
        match eval n ρ f with
        | .ok fv =>
            match eval n ρ a with
            | .ok av =>
                match fv with
                | .clo ρ' b => eval n (av :: ρ') b
                | .fixc ρ' b => eval n (av :: .fixc ρ' b :: ρ') b
                | _ => .wrong
            | .timeout => .timeout
            | .wrong => .wrong
        | .timeout => .timeout
        | .wrong => .wrong
    | .tlam _ e => eval n ρ e
    | .tapp e _ => eval n ρ e
    | .pack _ e _ _ => eval n ρ e
    | .unpack e b =>
        match eval n ρ e with
        | .ok v => eval n (v :: ρ) b
        | .timeout => .timeout
        | .wrong => .wrong
    | .let_ e b =>
        match eval n ρ e with
        | .ok v => eval n (v :: ρ) b
        | .timeout => .timeout
        | .wrong => .wrong
    | .con d c _ _ args =>
        match evalArgs n ρ args with
        | .ok vs => .ok (.con d c vs)
        | .timeout => .timeout
        | .wrong => .wrong
    | .mtch s bs =>
        match eval n ρ s with
        | .ok (.con _ c vs) =>
            match bs[c]? with
            | some (some b) => eval n (vs ++ ρ) b
            | _ => .wrong
        | .ok _ => .wrong
        | .timeout => .timeout
        | .wrong => .wrong

def evalArgs : Nat → List Val → List Tm → Res (List Val)
  | 0, _, _ => .timeout
  | _ + 1, _, [] => .ok []
  | n + 1, ρ, a :: as =>
      match eval n ρ a with
      | .ok v =>
          match evalArgs n ρ as with
          | .ok vs => .ok (v :: vs)
          | .timeout => .timeout
          | .wrong => .wrong
      | .timeout => .timeout
      | .wrong => .wrong
end

/-! ## Typing -/

/-- How a variable may be used inside a `fix`. -/
inductive Tag where
  /-- an ordinary variable -/
  | plain
  /-- the argument of the innermost `fix` -/
  | target
  /-- a value known to be a strict part of that argument -/
  | small
  /-- the innermost `fix` itself: it may only be called, on a `small` value -/
  | recfn
  /-- an outer `fix`, out of reach inside an inner one -/
  | dead
  deriving DecidableEq, Repr

structure Bind where
  ty : Ty
  tag : Tag

def Tag.usable : Tag → Bool
  | .plain => true
  | .target => true
  | .small => true
  | .recfn => false
  | .dead => false

/-- The argument of the `fix`, or a part of it. -/
def Tag.sub : Tag → Bool
  | .target => true
  | .small => true
  | _ => false

/-- Entering a `fix`: smaller-than facts are about the outer argument and are
dropped, and the outer function can no longer be called. -/
def Tag.enterFix : Tag → Tag
  | .recfn => .dead
  | .dead => .dead
  | _ => .plain

def Bind.enterFix (b : Bind) : Bind := ⟨b.ty, b.tag.enterFix⟩

def headIsCon : Ty → Prop
  | .con _ => True
  | .app f _ => headIsCon f
  | _ => False

/-- No type variable is applied to arguments. The semantics of
`Inhabitedness` quantifies over types of kind `*` only, and reads an applied
variable as having no value, so the calculus keeps to first-order type
variables for now. -/
def NoVarApp : Ty → Prop
  | .arr a b => NoVarApp a ∧ NoVarApp b
  | .all _ b => NoVarApp b
  | .ex _ b => NoVarApp b
  | .app f a => headIsCon f ∧ NoVarApp f ∧ NoVarApp a
  | _ => True

/-- A type a program may write with `k` type variables in scope. -/
def TyOK (k : Nat) (t : Ty) : Prop := WF k 0 t ∧ NoVarApp t

/-- Data types whose fields apply no type parameter or existential. -/
def EnvFO (E : Env) : Prop :=
  ∀ d dt, E d = some dt → ∀ c ∈ dt.ctors, ∀ f ∈ c.fields, NoVarApp f

/-- The field types of constructor `c` of `D[targs]`, with its existentials
opened as the type variables `k, k+1, ...`. -/
def fieldTys (k : Nat) (targs : List Ty) (c : Ctor) : List Ty :=
  c.fields.map (inst 0 (levels k c.nex ++ targs))

/-- The bindings a branch gets. When the scrutinee is the argument of the
`fix` or a part of it, the fields of the scrutinee's own type are parts too. -/
def fieldBinds (st : Ty) (sub : Bool) (tys : List Ty) : List Bind :=
  tys.map fun t => ⟨t, if sub = true ∧ t = st then .small else .plain⟩

def scrutSub (Γ : List Bind) : Tm → Bool
  | .var i =>
      match Γ[i]? with
      | some b => b.tag.sub
      | none => false
  | _ => false

/--
The inhabitedness checker's answer for the pattern `C(_, ..., _)` against
`D[targs]`, with `σ` the states of the type variables in scope: the
constructor's existentials are tried at both states, and every field must be
inhabited. This is `checkPattern` of a constructor with wildcard fields.
-/
def ctorState (E : Env) (cap fuel : Nat) (σ : List St) (targs : List Ty) (c : Ctor) : St :=
  if cap < c.nex then .unk
  else orS ((assigns c.nex).map fun as =>
    andS (c.fields.map fun f =>
      check E cap fuel [] (σ ++ as) (inst 0 (levels σ.length c.nex ++ targs) f)))

/--
A match on `D[targs]` may leave out the branch of constructor `c`: the checker
calls the constructor Uninhabited whatever the `k` type variables in scope
stand for. `TotalityCheck` closes those variables with `exists` first, which
is Uninhabited exactly when every assignment is.

`P` limits this to argument lists for which the checker's answer is proved
(`Frag.P`); take `fun _ => True` to trust every answer.
-/
def Omit (E : Env) (P : List Ty → Prop) (k : Nat) (targs : List Ty) (c : Ctor) : Prop :=
  P targs ∧ ∃ fuel, ∀ σ ∈ assigns k, ctorState E maxQuantifierVars fuel σ targs c = .un

/--
`Checked E P k Γ e t`: with `k` type variables and the term variables `Γ` in
scope, `e` has type `t`, its matches are total and its recursion is
structural. This is what the compiler's type check, totality check and
recursion check accept together, for the core calculus.
-/
inductive Checked (E : Env) (P : List Ty → Prop) : Nat → List Bind → Tm → Ty → Prop where
  | var {k : Nat} {Γ : List Bind} {i : Nat} {b : Bind} :
      Γ[i]? = some b → b.tag.usable = true → Checked E P k Γ (.var i) b.ty
  | lit {k : Nat} {Γ : List Bind} {p v : Nat} : Checked E P k Γ (.lit p v) (.prim p)
  | lam {k : Nat} {Γ : List Bind} {a b : Ty} {body : Tm} :
      TyOK k a → Checked E P k (⟨a, .plain⟩ :: Γ) body b →
      Checked E P k Γ (.lam a body) (.arr a b)
  | app {k : Nat} {Γ : List Bind} {a b : Ty} {f x : Tm} :
      Checked E P k Γ f (.arr a b) → Checked E P k Γ x a → Checked E P k Γ (.app f x) b
  | fix {k : Nat} {Γ : List Bind} {a b : Ty} {body : Tm} :
      TyOK k a → TyOK k b →
      Checked E P k (⟨a, .target⟩ :: ⟨.arr a b, .recfn⟩ :: Γ.map Bind.enterFix) body b →
      Checked E P k Γ (.fix a b body) (.arr a b)
  /-- The recursive call: the innermost `fix`, applied to a variable known to
  be a strict part of its argument. -/
  | recCall {k : Nat} {Γ : List Bind} {a b : Ty} {f y : Nat} :
      Γ[f]? = some ⟨.arr a b, .recfn⟩ → Γ[y]? = some ⟨a, .small⟩ →
      Checked E P k Γ (.app (.var f) (.var y)) b
  | tlam {k : Nat} {Γ : List Bind} {n : Nat} {b : Ty} {e : Tm} :
      TyOK k (.all n b) → Checked E P (k + n) Γ e (openAt k n b) →
      Checked E P k Γ (.tlam n e) (.all n b)
  | tapp {k : Nat} {Γ : List Bind} {n : Nat} {b : Ty} {e : Tm} {ts : List Ty} :
      Checked E P k Γ e (.all n b) → ts.length = n → (∀ t ∈ ts, TyOK k t) →
      Checked E P k Γ (.tapp e ts) (inst 0 ts b)
  | pack {k : Nat} {Γ : List Bind} {n : Nat} {b : Ty} {e : Tm} {ts : List Ty} :
      ts.length = n → (∀ t ∈ ts, TyOK k t) → TyOK k (.ex n b) →
      Checked E P k Γ e (inst 0 ts b) → Checked E P k Γ (.pack ts e n b) (.ex n b)
  /-- The result type may not mention the unpacked type variables. -/
  | unpack {k : Nat} {Γ : List Bind} {n : Nat} {b t : Ty} {e body : Tm} :
      Checked E P k Γ e (.ex n b) → TyOK k t →
      Checked E P (k + n) (⟨openAt k n b, .plain⟩ :: Γ) body t →
      Checked E P k Γ (.unpack e body) t
  | let_ {k : Nat} {Γ : List Bind} {a b : Ty} {e body : Tm} :
      Checked E P k Γ e a → Checked E P k (⟨a, .plain⟩ :: Γ) body b →
      Checked E P k Γ (.let_ e body) b
  | con {k : Nat} {Γ : List Bind} {d ci : Nat} {dt : DataDef} {c : Ctor}
      {targs exs : List Ty} {args : List Tm} :
      E d = some dt → dt.ctors[ci]? = some c → dt.nparams = targs.length →
      c.nex = exs.length → (∀ t ∈ targs, TyOK k t) → (∀ t ∈ exs, TyOK k t) →
      args.length = c.fields.length →
      (∀ (j : Nat) (f : Ty) (a : Tm), c.fields[j]? = some f → args[j]? = some a →
        Checked E P k Γ a (inst 0 (exs ++ targs) f)) →
      Checked E P k Γ (.con d ci targs exs args) (mkData d targs)
  /-- One branch per constructor. A branch that is there is checked with the
  constructor's existentials as new type variables and its fields bound; one
  that is not must be `Omit`. The result type may not mention the
  existentials. -/
  | mtch {k : Nat} {Γ : List Bind} {d : Nat} {dt : DataDef} {targs : List Ty} {s : Tm}
      {bs : List (Option Tm)} {t : Ty} :
      Checked E P k Γ s (mkData d targs) → E d = some dt → dt.nparams = targs.length →
      dt.ctors ≠ [] → bs.length = dt.ctors.length → TyOK k t →
      (∀ (i : Nat) (c : Ctor) (body : Tm), dt.ctors[i]? = some c → bs[i]? = some (some body) →
        Checked E P (k + c.nex)
          (fieldBinds (mkData d targs) (scrutSub Γ s) (fieldTys k targs c) ++ Γ) body t) →
      (∀ (i : Nat) (c : Ctor), dt.ctors[i]? = some c → bs[i]? = some none →
        Omit E P k targs c) →
      Checked E P k Γ (.mtch s bs) t

end Core
