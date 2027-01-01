---
issue: 2626
priority: 3
touch_paths:
  - docs/design/2626-logic-functions-and-refined-data-types.md
  - core/src/main/resources/bosatsu/predef.bosatsu
  - core/src/main/scala/dev/bosatsu/Statement.scala
  - core/src/main/scala/dev/bosatsu/DefStatement.scala
  - core/src/main/scala/dev/bosatsu/TypedExprRecursionCheck.scala
  - core/src/main/scala/dev/bosatsu/ProtoConverter.scala
  - core/src/main/scala/dev/bosatsu/Package.scala
  - core/src/main/scala/dev/bosatsu/PackageSignatures.scala
  - core/src/main/scala/dev/bosatsu/library/ApiDiff.scala
  - core/src/main/scala/dev/bosatsu/ValueToJson.scala
  - proto/src/main/protobuf/bosatsu/TypedAst.proto
depends_on:
  - 2628
estimated_size: L
generated_at: 2026-12-12T03:44:19Z
---

# Logic functions and refined data types

_Issue: #2626 (https://github.com/johnynek/bosatsu/issues/2626)_

Status: proposed. The work is staged in four gates, each reviewed and
landed on its own (see "Implementation Gates"). This document is the
design for all four. It was blocked by #2628, a bug in the recursion
check, which #2629 fixed. The examples in "Why: What This Is For" were
chosen after that fix, so each needs something the fix does not give.

What is expected to follow the four gates is under "Roadmap", at the end.
It is future work and reserved syntax, and no gate depends on it.

## Goal
Let users write ordinary Bosatsu functions that the compiler is guaranteed to
be able to read when it proves things, use them across packages, and build
toward data types that carry a proved invariant:

```bosatsu
@logic
def less_than(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches LT

@logic
def operator >(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches GT

struct Bounded(num: Int, bound: Int) where less_than(num, bound)

enum MaybePos: NotPos, Pos(to_Int: Int) where to_Int > 0
```

Constructing `Bounded(n, b)` requires a proof of `n < b`. Matching
`Bounded(n, b) = v` gives the fact `n < b` to everything after it. In an
enum each constructor has its own invariant: `Pos(i)` requires a proof of
`i > 0`, a match on `Pos(n)` gives `n > 0`, and `NotPos` has neither.

The work is staged so that each stage is useful alone:

| Stage | What it adds |
|---|---|
| 1 | `@logic`, a marker for functions whose body must translate to the logic, checked at the definition |
| 1.5 | A typed logic AST the checker lowers into, with a protobuf form and encode/decode |
| 2 | `@logic` functions exported in the interface, usable from other packages |
| 3 | Data types as values in the logic, by `DataFamily`: new types, structs, enums and `Nat` |
| 4 | Path-fact tracking as its own pass, outside the recursion check |
| 5 | `where` invariants on structs and enum constructors |

The stages are reviewed and landed in four gates, each with its own exit
criteria (see "Implementation Gates"): the marker with the in-memory terms,
the interface format, data sorts with path facts, and `where`.

## Why: What This Is For
The checker already proves things about `Int`s, but only from the tests on
the way to a recursive call: in the def itself and, since #2629, where a
local def is written. A fact cannot be handed to a function, kept in a data
structure, returned, or kept from one iteration of a loop to the next.
Refined data types make a proved fact a value with a type, so it can go
wherever values go.

1. **Require a proof as an argument.** A parameter of type `Positive` is a
   precondition the caller has to meet. The function has no branch for the
   bad input, because the bad input cannot be passed.
2. **Use the proof in a recursion check.** Matching the argument puts its
   fact in the path condition, where the termination obligations can use
   it.
3. **Keep a proof from one iteration to the next.** A parameter of a
   refined type is proved at every call, the recursive ones included. So a
   fact about a value that changes on every iteration is proved by
   induction, and nothing is tested at runtime.
4. **Return a proof.** `def positive(i: Int) -> Option[Positive]` tests
   once and returns the evidence with the number. The caller that gets
   `Some(p)` never tests again.
5. **Carry proofs through code that knows nothing about them.** A
   `List[Positive]` or a field of type `Positive` keeps the fact through
   `map`, a record, or another package, with no cost at runtime.

`@logic` functions are what make the facts writable: a predicate in a
`where`, and the same predicate in the `if` that earns it, are one
function the checker can see through.

### What #2629 Covers
#2629, which fixed #2628, lets a def use the facts in force where it is
written. A test made once, around a local loop, is now enough when the
values it tests do not change. With these two helpers,

```bosatsu
def operator >(a, b): cmp_Int(a, b) matches GT
def operator >=(a, b): cmp_Int(a, b) matches GT | EQ
```

this fold over `top - step`, `top - 2 * step`, and so on is accepted:

```bosatsu
def fold_down_by(top: Int, step: Int, init: a, fn: (Int, a) -> a) -> a:
  if step > 0:
    def go(i: Int, acc: a) -> a:
      loop i:
        case _ if i >= step:
          next_i = i.sub(step)
          go(next_i, fn(next_i, acc))
        case _:
          acc

    go(top, init)
  else: init
```

It was the motivating example of the first version of this design, when it
was rejected. A fact still reaches a def only from where the def is
written, so facts still do not cross:

1. from one iteration of a loop to the next, when the value changes,
2. from a list or a record to the code that reads it,
3. from a caller to the function it calls.

The three examples below are one of each. The versions that run today were
checked with `bosatsu tool check` on `19655de9c`, the merge of #2629, and
the errors shown are its output without the source excerpt. The versions
with this design cannot run yet. Their recursion obligations were checked
by putting a runtime test in place of each fact the design's match
supplies.

### Example: a Loop Invariant
`isqrt(n)`, the integer square root, counts how many odd numbers, 1, 3, 5
and so on, can be taken from `n` in turn: the first `k` of them add up to
`k * k`.

```bosatsu
def isqrt(n: Int) -> Int:
  def go(rem: Int, odd: Int, k: Int) -> Int:
    loop rem:
      case _ if rem >= odd:
        go(rem.sub(odd), odd.add(2), k.add(1))
      case _:
        k

  go(n, 1, 0)
```

It is rejected:

```
cannot prove Int recursion obligation for go: (< (- rem_1 odd_2) rem_1)
recur target: rem
path condition: (or (> rem_1 odd_2) (= rem_1 odd_2))
model:
(define-fun odd_2 () Int 0)
(define-fun rem_1 () Int 0)
```

`rem - odd < rem` needs `odd > 0`, which is true at every call: `odd` is 1
at the first and grows by 2 at each. But `odd` is a parameter, a new value
on every iteration, and the checker carries nothing about a parameter from
one call to the next. #2629 does not change that, and should not: one
call's arguments say nothing about the next call's. So today the loop
tests `odd > 0` on every iteration, and the branch where the test fails
needs an answer that is never used:

```bosatsu
    loop rem:
      case _ if odd > 0:
        if rem >= odd: go(rem.sub(odd), odd.add(2), k.add(1))
        else: k
      case _:
        k
```

Testing before `loop rem:` instead is the same, since each iteration is a
call of `go`.

With this design:

```bosatsu
@logic
def operator >(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches GT
@logic
def operator >=(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches GT | EQ

struct Positive(to_Int: Int) where to_Int > 0

def isqrt(n: Int) -> Int:
  def go(rem: Int, odd: Positive, k: Int) -> Int:
    Positive(o) = odd               # known from here on: o > 0
    loop rem:
      case _ if rem >= o:
        go(rem.sub(o), Positive(o.add(2)), k.add(1))
      case _:
        k

  go(n, Positive(1), 0)
```

1. `rem - o < rem` follows from `o > 0`, which the match on `odd` supplies
   (stage 5).
2. That fact holds because every call of `go` is checked. `Positive(1)` at
   the first call is the base case. `Positive(o.add(2))` at the recursive
   call is the step: its obligation, `o + 2 > 0`, follows from `o > 0`.
   Together they are a proof by induction that `odd` stays positive.
3. The loop has one test, the one the algorithm needs, and there is no
   branch with an unused answer.

### Example: Facts Inside Data
A cashier hands back the largest coin that fits, until nothing is left:

```bosatsu
def make_change(amount: Int, coins: List[Int]) -> List[Int]:
  def go(coins: List[Int], amount: Int, acc: List[Int]) -> List[Int]:
    loop (coins, amount):
      case ([], _): acc.reverse()
      case ([c, *rest], _):
        if amount >= c: go(coins, amount.sub(c), [c, *acc])
        else: go(rest, amount, acc)

  go(coins, amount, [])
```

It is rejected:

```
cannot prove Int recursion obligation for go: (< (- amount_1 c_2) amount_1)
recur target: amount
path condition: (or (> amount_1 c_2) (= amount_1 c_2))
model:
(define-fun amount_1 () Int 0)
(define-fun c_2 () Int 0)
```

`amount - c < amount` needs `c > 0`. Whoever made the list of coins knows
that, but it is a fact about each element of a list, and a list carries no
facts. So today each coin is tested as it is used:

```bosatsu
        if (c > 0).and(amount >= c): go(coins, amount.sub(c), [c, *acc])
        else: go(rest, amount, acc)
```

A coin of `0` or less is then skipped with no sign:
`make_change(7, [5, 0, 2])` is `[5, 2]`.

With this design, and `Positive` as above:

```bosatsu
def make_change(amount: Int, coins: List[Positive]) -> List[Int]:
  def go(coins: List[Positive], amount: Int, acc: List[Int]) -> List[Int]:
    loop (coins, amount):
      case ([], _): acc.reverse()
      case ([Positive(c), *rest], _):   # known here: c > 0
        if amount >= c: go(coins, amount.sub(c), [c, *acc])
        else: go(rest, amount, acc)

  go(coins, amount, [])

# Each coin is proved positive when this is compiled.
cents = [Positive(25), Positive(10), Positive(5), Positive(1)]
```

1. `List` knows nothing about `Positive`, and does not need to. Every value
   of type `Positive` is valid wherever it is, so matching one inside a
   list gives `c > 0`. `List` is recursive and so is not a sort (stage 3);
   the fact comes from the rule for a field bound by a match (see "When a
   Value Is Known Valid").
2. The proof is made once, where the list is built, and costs nothing at
   runtime.
3. A coin of `0` is not skipped. It cannot be written.

### Example: a Precondition
`fold_down_by` above is accepted, and two problems are left in it that no
change to the check removes:

1. There is still a branch for a bad step, and a caller that passes `0`
   gets `init` back and no sign that anything was wrong.
2. The requirement is not in the signature. A caller that already knows
   its step is positive has no way to say so, so the test runs on every
   call. Writing `go` before the test and calling it inside the tested
   branch is rejected, and rightly: `go` is also in scope in the `else`
   branch, where `step > 0` is false.

Code in this repository has the same problem. `int_range(high)` in
`test_workspace/Rand.bosatsu` picks a number from 0 up to `high`, and its
comment says that for `high <= 0` it returns `const_Rand(0)`: a number from
an empty range, because no answer is right.

With this design, and `Positive` as above:

```bosatsu
def fold_down_by(top: Int, by: Positive, init: a, fn: (Int, a) -> a) -> a:
  Positive(step) = by               # known from here on: step > 0
  def go(i: Int, acc: a) -> a:
    loop i:
      case _ if i >= step:
        next_i = i.sub(step)
        go(next_i, fn(next_i, acc))
      case _:
        acc

  go(top, init)
```

1. `i - step < i` follows from `step > 0`, which the match on `by`
   supplies (stage 5) and which is in force inside `go` because `go` is
   written after it (the rule #2629 added, and stage 4 keeps).
2. There is no branch for a bad step, and no silent result for one.
3. The requirement is in the signature, where a caller and the generated
   documentation can see it.

The callers show the other uses:

```bosatsu
# 3 > 0 is proved when this is compiled. Nothing is tested at runtime.
total = fold_down_by(100, Positive(3), 0, add)

# Earn the proof with a test, once, and return it.
def positive(i: Int) -> Option[Positive]:
  if i > 0: Some(Positive(i))
  else: None

# The caller decides what a bad step means. It is not buried in the loop.
def sum_down(top: Int, step: Int) -> Option[Int]:
  match positive(step):
    case Some(p): Some(fold_down_by(top, p, 0, add))
    case None: None
```

`Positive(step)` with an unknown `step` and no test is a compile error
that shows the counterexample `step = 0`.

### What It Does Not Do
1. A predicate relates the fields of one value. "The result is smaller
   than the argument" is a fact about a function's result and its
   argument, which is a postcondition, and those are a non-goal. To say it
   here, both numbers have to be fields of one refined value. The fuel
   lists in `test_workspace/Bosatsu/Proto/Wire.bosatsu` stay for this
   reason: each decoding loop there walks a copy of its input beside the
   input, because nothing says that the decoder it calls returns a shorter
   list than it was given.
2. The result of an ordinary function is unknown to the checker beyond its
   type. A fact comes back from a function only inside a refined value.
3. Facts are in the logic of stage 1: linear arithmetic over `Int`, `Bool`
   and the data types of stage 3. "This list is sorted" is not expressible.
4. A refined value cannot be a recursion target. Euclid's gcd by
   subtraction needs both of its targets to stay positive:

   ```bosatsu
   def gcd(a: Int, b: Int) -> Int:
     loop (a, b):
       case _ if a > b: gcd(a.sub(b), b)
       case _ if b > a: gcd(a, b.sub(a))
       case _: a
   ```

   Both calls are rejected today: `a - b < a` needs `b > 0`, and
   `b - a < b` needs `a > 0`. Testing both once, around a local loop, does
   not help, because both change: the model the checker reports for that
   version has 1 and 1 for the tested values and 1 and 0 for the current
   ones. This is the loop invariant of `isqrt`, but about the targets
   themselves. `gcd(a: Positive, b: Positive) -> Positive` would say all of
   it, and each recursive call would prove the invariant by constructing
   `Positive(x.sub(y))` under `x > y`. But the recursion check picks its
   strategy from the target's type, and only `Int` has the integer
   strategy, so this needs that strategy for a `NewType` over `Int` (see
   "Open Questions").

## Non-goals
1. Shipping z3 or any external solver in the compiler. z3 stays a test-only
   dependency used to cross-check our own procedure.
2. Refinements on arbitrary types (`{v: Int | v > 0}` as a parameter type),
   refinement subtyping, or inferring predicates. Invariants live only on
   nominal data types.
3. Any change to `Infer` or `TypeValidator`. A refined struct is an ordinary
   nominal type to type inference; predicates are checked by a later pass.
4. Recursive logic functions (measures over lists or trees, such as "sorted"
   or "balanced"). They need fuel-bounded unfolding and are left for later.
5. User-written proof terms.
6. Pre- and postconditions on ordinary `def`s.

Items 2, 4 and 6 are out of this design and not out of the language.
The "Roadmap" gives the order in which they would come, and this design
reserves the syntax they would use.

## Background: What Exists Today
1. `TypedExprRecursionCheck` lowers typed expressions of type `Int`, `Bool`
   and `Comparison` to `SmtExpr` terms to prove the two `Int` recursion
   obligations (`next >= 0` and `next < current`) under the path condition:
   what the lets, patterns, guards and `match` branches between the def's
   entry and the call bind and test, and, for a def written inside another
   def or a top-level value, what was known where it is written (#2629).
2. A fixed table of twelve Predef functions lowers (`lowerablePredefOps`):
   `add`, `sub`, `mul`, `div`, `mod_Int`, `cmp_Int`, `eq_Int`, `and`, `or`,
   `not`, `xor`, `implies`. The first seven are `external def`s in
   `predef.bosatsu`; the five on `Bool` are ordinary defs there. `match`,
   `let`, `matches` and guards lower too. `Comparison` is encoded as the
   integers -1, 0 and 1.
3. Non-recursive top-level defs of the same package with one argument group
   are inlined while lowering (`topLevelLowerableAliases`), so
   `def operator >(a, b): cmp_Int(a, b) matches GT` already works as a loop
   guard. This is best effort and silent: when a body does not lower, the
   fact is dropped, and nothing crosses a package boundary.
4. `IntDecide` (module `intdecide`) decides the obligations. Its fragment is
   quantifier-free linear integer arithmetic with booleans: `+`, `-`,
   multiplication by a constant, `div` and `mod` by a constant, `ite`,
   comparisons and every connective. Conjunctions are decided exactly by the
   Omega test. Terms outside the fragment are read as unknowns, which keeps
   proofs sound. Work is bounded by a count of steps, not by time.
5. `Interface` carries types and the types of exported values, and no
   expressions. Downstream builds are keyed on a hash of the interface.

So the logic this design needs already exists. The work is in a checked
contract for users, a stable representation, interface plumbing, and (for
stage 5) generating obligations outside the recursion check.

## Standard Names
| Here | Elsewhere |
|---|---|
| A program function usable in proofs | Refinement reflection, and `inline` for non-recursive functions (Liquid Haskell); `let function` (Why3); `function` as opposed to `method` (Dafny) |
| `struct ... where p` | Refinement of a data type; subset type (Coq, Dafny); predicate subtype (PVS); type invariant (SPARK) |
| Prove at construction, learn at match | Introduction and elimination of a subset type |
| Passing a refined value where a fact is needed | Evidence or witness passing; "parse, don't validate"; a smart constructor the compiler checks |
| A parameter type that callers must prove | Precondition (`requires` in Dafny and SPARK), here carried by a type |
| Facts from branches and guards | Path conditions; path-sensitive (occurrence) typing |
| `next >= 0` and `next < current` | Ranking function, well-founded measure (`decreases` in Dafny and F*) |
| Function body in the interface | Transparent as opposed to opaque definitions; unfoldings (GHC) |
| Enum as an integer | Ordinal encoding |
| The logic | QF_LIA, the quantifier-free fragment of Presburger arithmetic |

## Language Surface: The Marker
Bosatsu has no annotation syntax today. The only modifier on a definition is
the keyword in `external def`. The marker would be the first annotation, so
its spelling sets a precedent.

What the marker has to say to a reader:
1. the compiler can see through this function when it proves things,
2. the function is still an ordinary function that runs,
3. its body is part of the package's public interface once exported.

### Decision
The marker is `@logic`, written on the line before `def` or on the same
line:

```bosatsu
@logic
def less_than(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches LT

@logic def non_negative(x: Int) -> Bool: cmp_Int(x, 0) matches GT | EQ
```

It goes only before a `def` or an `external def`, the one place a Python
reader expects a decorator. Python does not allow one before an assignment,
and neither does this design: `@logic` before a top-level binding is an
error. A constant is written as a def (see "Constants").

Parse `@name` before a `def` or an `external def` as a closed set: an
unknown name is an error. That leaves room for more annotations without committing
to user-defined ones.

### Spellings Considered
| Spelling | Reads as | For | Against |
|---|---|---|---|
| `@logic` | "this def is part of the logic the checker reasons in" | Short; fits both uses (guards and `where`); matches Why3 and ACSL | In ACSL a logic function is specification-only |
| `@spec` | "this def can appear in specifications" | Reads very well next to `where` | In Dafny, Verus and others a spec function is ghost and cannot run; ours runs |
| `@transparent` | "importers and the checker see the body" | Says the real consequence (point 3) outright; pairs with opaque exports | Long; says nothing about the restricted body |
| `@reflect` | "reflect this def into the logic" | The exact Liquid Haskell term | Jargon; in most languages reflection means runtime introspection |
| `@provable` | "the checker can prove things about this" | Plain English, no prior meaning to collide with | Suggests the function is itself proved |
| `@known` | "the compiler knows what this computes" | Plain English, very short | Vague |
| `@const` | "usable at compile time" | Familiar from `const fn` and `constexpr` | Those mean compile-time evaluation, which this is not |
| `@inline` | "substitute the body" | Familiar; Liquid Haskell uses it for exactly this | Everyone will read it as an optimization hint |
| `@measure` | (reserved) | The Liquid Haskell name for recursive functions over data | Should be kept for that later feature |

Two variations on where the marker goes were also considered:
1. Keyword form, following `external def`: `logic def less_than(...)`. No new
   sigil. It cannot collide with existing source, since an identifier
   followed by `def` does not parse today.
2. Marking the export instead of the definition, following `export Foo()`
   (constructors visible) as opposed to `export Foo` (opaque). This puts
   point 3 where the decision is made, but loses the definition-site check
   for functions that are not exported.

## Stage 1: The Marker and Its Check
A `@logic` def must lower. The check runs at the definition, so the error
points at the part of the body that does not lower, not at some later use.

What the marker guarantees is that the body translates to the logic. It
does not guarantee that every obligation mentioning the function can be
decided (see "What the Marker Does Not Promise").

Rules for a `@logic def`:
1. Top level, not recursive, one argument group, no type parameters.
2. Every parameter type and the result type is `Int`, `Bool`, `Comparison`
   or `Unit` (stage 3 widens this). The types are the inferred ones, so
   annotations are not required.
3. A parameter is usually a plain name. A pattern in parameter position
   is not a separate case: source desugaring turns it into a fresh
   parameter and a `match` on it in the body before the check runs, and
   that `match` lowers or not like any other. With the sorts of stage 1
   only `()` and `_` can appear there. The empty parameter list is one
   `Unit` parameter (see "Constants").
4. The body is built from:
   1. `Int` literals, `True`, `False`, `LT`, `EQ`, `GT`, `()`, and the
      parameters,
   2. fully applied calls to other `@logic` functions,
   3. non-recursive `let`,
   4. `if`/`elif`/`else`, `matches`, and `match` whose patterns and guards
      lower.
5. Not allowed: lambdas, local defs, partial application, function values,
   strings, and calls to anything that is not `@logic`.

There is one rule for calls: a `@logic` function only calls `@logic`
functions. Predef follows the same rule, as "Predef" below describes.

The check runs on the typed program, after source desugaring. A call is
accepted when its head is the global name of a `@logic` def. Anything else
in head position is rejected: a local name, a parameter, or a top-level
alias such as `plus = add`, which is a binding and not a `@logic` def.
Write `@logic def plus(a, b): a.add(b)`.

A tuple has no sort until stage 3, so a `match` on a tuple of parameters
does not lower in stage 1. Nothing in Predef needs one (see "Predef").

Notes:
1. A call lowers to an `Apply` node that holds the callee's logic function
   and the lowered arguments (stage 1.5). Nothing is substituted into the
   callee's body, so nested helpers do not duplicate work.
2. The existing silent inlining of unmarked same-package helpers stays as it
   is for code that is not `@logic`. Nothing that passes today stops passing.
3. Stage 1 needs no interface change: user `@logic` functions are only seen
   through in their own package until stage 2.
4. Stage 1 lands together with the in-memory terms of stage 1.5
   (`LogicExpr`, `LogicFn`, `eval`, `encode`), because the check lowers
   into them and the Predef bodies are written in them. The protobuf form
   is the rest of stage 1.5 and lands with stage 2.

### What the Marker Does Not Promise
A translated function can still produce an obligation the solver cannot
decide. Whether a product is linear depends on the call:

```bosatsu
@logic
def scaled(x: Int, k: Int) -> Int: x.mul(k)

@logic
def below(x: Int, k: Int, limit: Int) -> Bool:
  cmp_Int(scaled(x, k), limit) matches LT
```

1. `scaled` and `below` are accepted: a product of two parameters lowers.
2. A goal using `below(n, 2, m)` is linear and is decided: proved, or
   rejected with a counterexample.
3. A goal using `below(n, j, m)` contains the product `n * j`, which the
   solver reads as an unknown integer. If the goal follows whatever that
   integer is, it is proved. Otherwise the error says the obligation
   depends on a term outside linear arithmetic and names `n.mul(j)`; it
   does not show a counterexample, because the values found may not be one.
4. Any obligation can also end at the work limit, which is its own message.

### Constants
A constant is a `@logic` def with an empty parameter list:

```bosatsu
@logic
def max_size(): 1024

@logic
def limit(): max_size().mul(2)

@logic
def fits(n: Int) -> Bool: cmp_Int(n, limit()) matches LT
```

1. `def max_size(): 1024` is existing Bosatsu: sugar for a function from
   `Unit`, called as `max_size()`. Marked, it is a logic function of one
   `Unit` parameter, checked like any other `@logic def`.
2. `Unit` is a struct with no fields, so it has no symbols in the solver and
   costs nothing. It is a sort from stage 1, alongside `Comparison`, ahead
   of the other data types in stage 3.
3. A top-level binding (`max_size = 1024`) cannot be marked. It is opaque
   to the checker, like any other value, and a `@logic` body cannot refer
   to it.
4. The stored body is the value as written, not its evaluated result, since
   lowering does no simplification.

Two spellings were considered and left out:
1. `@logic` before a binding. It reads well, and languages whose
   annotations are metadata allow it (Rust on `const`, Scala on `val`), but
   Python does not, and it can be added later without breaking anything.
2. `def max_size: 1024`, with no parameter list. A `def` needs at least one
   parenthesized group today. If that form returns as a way to write a
   binding, whether `@logic` applies to it is decided then.

### Predef
The twelve Predef functions that lower today become `@logic` in
`predef.bosatsu` itself, so the marker in the source is the whole story and
the checker has no hidden exceptions.

The five on `Bool` are ordinary defs and need nothing special:

```bosatsu
@logic
def and(x: Bool, y: Bool) -> Bool:
  ...
```

They are checked like any other `@logic def`. `or`, `not` and `implies`
are the same. `xor` is rewritten, because its body today matches a tuple,
`(x, y) matches (True, False) | (False, True)`, which is more than the
logic needs:

```bosatsu
@logic
def xor(x: Bool, y: Bool) -> Bool:
  not(y) if x else y
```

The seven on `Int` are externals. An external has no body to lower, so its
meaning in the logic comes from the compiler:

```bosatsu
@logic
external def add(a: Int, b: Int) -> Int
```

1. `@logic external def` is accepted only when the compiler has a built-in
   logic body for that package and name, and the declared type matches the
   built-in's sorts. Anywhere else it is an error. A user cannot declare
   their own external to be a logic function, because nothing could check
   the claim.
2. The built-in bodies are a table of `LogicFn` (stage 1.5), next to where
   the externals' implementations are registered. Each entry is written
   with its full Scala type, so the compiler checks the body against the
   signature (see "Functions and Signatures"). The bodies are in the table
   after this list.
3. Each built-in body is a trusted statement about the external's runtime
   behavior. A property test holds each one to the external's
   implementation on random inputs, on every backend that has one: the
   evaluator and the Python and C code generators. Signed division and
   modulus, and a zero divisor, are the cases most likely to differ.
4. No new keyword: `@logic external def` reuses the annotation, so there is
   no `external logic def` form.

The built-in bodies:

| External | Built-in body |
|---|---|
| `add(a, b)` | `a + b` |
| `sub(a, b)` | `a - b` |
| `mul(a, b)` | `a * b` |
| `div(a, b)` | Bosatsu division: rounds down, and `a.div(0) == 0` |
| `mod_Int(a, b)` | Bosatsu modulus: sign of the divisor, and `a.mod_Int(0) == a` |
| `eq_Int(a, b)` | `a == b` |
| `cmp_Int(a, b)` | `LT` if `a < b`, else `EQ` if `a == b`, else `GT` |

How the checker finds them, by stage:
1. Stage 1: user `@logic` functions cannot cross packages yet, so the checker
   keeps a table for Predef, as it does today (`lowerablePredefOps`). A test
   requires the table and the `@logic` markers in `predef.bosatsu` to name
   the same functions.
2. Stage 2: Predef's interface exports all twelve as ordinary `LogicFn`
   entries. The checker then looks up a Predef function exactly as it looks
   up any imported `@logic` function, and its own table goes away. The
   built-in bodies are used in one place only: when Predef is compiled.

The alternative is to leave `predef.bosatsu` unmarked and have the compiler
know the list. That is less to write, but the rule "only `@logic` calls"
would then have an exception that appears nowhere in source, generated
documentation or the interface, and the checker would need its table at
every call site forever.

Other Predef externals could be given built-in bodies later without any new
mechanism. `not_Int(a)` is linear (`-1 - a`), and `div_mod` fits once tuples
are representable in stage 3.

## Stage 1.5: A Typed Logic AST
Today the checker lowers straight to `SmtExpr`, which is the solver's input
language: `div` and `mod` have SMT-LIB meaning (Bosatsu's are built from them
with `ite`), `Comparison` is an integer, and variables are strings. None of
that should be frozen into interfaces.

Add a layer between the program and the solver:

```
TypedExpr --lower--> LogicExpr --encode--> SmtExpr --> IntDecide
                        |
                        +--> protobuf (interfaces)
```

`LogicExpr` means what the Bosatsu program means. Encodings chosen for the
solver can then change without changing a byte of any interface.

### Sorts
```scala
enum LogicSort {
  case IntS
  case BoolS
  // a defined type at representable arguments, such as Comparison,
  // Nat or Tuple2[Int, Bool]
  case DataS(tpe: Type.Const.Defined, args: List[LogicSort])
}
```

`Bool` is a primitive sort, not a data sort, since the connectives are
primitive. Lowering maps Predef's `Bool` to `BoolS`.

A sort is a restricted `Type`, and converts both ways:
1. `LogicSort.toType`: `IntS` is `Int`, `BoolS` is `Bool`, and
   `DataS(c, args)` is `c` applied to the arguments' types.
2. `LogicSort.fromType(tpe): Option[LogicSort]`, which is `None` for a
   function type, a quantified type, or a type variable.

Lowering starts from `TypedExpr`, where every expression has a type, so the
sort of every term it builds is `fromType` of that type. An expression whose
type is not a sort does not lower.

Which data types are sorts, and how each is represented for the solver, is
decided from the classification the compiler already has: `DataFamily` and
`DataRepr` (`rankn/DataRepr.scala`), which `DefinedType` computes for the
code generators.

| `DataFamily` | Example | Representable when | Solver representation |
|---|---|---|---|
| `NewType` | `struct Meters(m: Int)` | the field is | the field's own representation; constructing and reading the field do nothing |
| `Struct` | `struct P(x: Int, y: Int)`, `Unit`, tuples | every field is | one symbol per field (none for arity 0) |
| `Enum` | `Comparison`, `Option[Int]` | every field of every constructor is, and the type is not recursive | an integer tag, using `DataRepr.Enum.variant` as the ordinal, plus one symbol per field of each constructor; an enum of constants is the tag alone |
| `Nat` | `enum Nat: Zero, Succ(prev: Nat)` | always | an integer `n` |

A representation is symbols only. What is known about a value's symbols
(`0 <= tag < n`, `n >= 0`) is a separate matter, given under "Valid
Values".

1. The `Nat` family is the one recursive shape that is representable. `Zero`
   is `0`, `Succ(p)` is `p + 1`, matching `Succ(p)` gives `n >= 1` and
   `p == n - 1`, and matching `Zero` gives `n == 0`. This is a faithful model
   of the type, and the same reading of it that `DataRepr.ZeroNat` and
   `SuccNat` exist to give the backends.
2. Type parameters are handled by the sort's arguments: `Tuple2[Int, Bool]`
   is `DataS(Tuple2, List(IntS, BoolS))`, and a field's sort is its declared
   type with the arguments put in. A type is representable only at
   arguments that are themselves sorts, so every parameter must have kind
   `*`. Constructors with existential type parameters are not representable.
3. External types other than `Int` are not sorts.
4. A type is a sort only where its constructors are visible. A type
   imported opaquely has an empty constructor list (`DefinedType.isOpaque`),
   which `DataFamily` classifies as an enum of no variants. It must never
   be encoded that way: the tag constraint would be `0 <= tag < 0`, which
   is false and proves anything. `fromType` rejects opaque types before the
   family is looked at.
5. The ordinal of an enum constructor is its `variant` index, the same number
   the runtime uses, so there is one definition of constructor order.

These representations belong to `encode`, not to `LogicExpr`. A term keeps
`Construct` and `Match` whatever the family, so stored terms and error
messages speak in the program's constructors, and a representation can
change without touching an interface. `encode` and the well-sortedness
check therefore take the type environment, to look up each data sort's
`DefinedType`.

### Valid Values
The symbols of a representation can take values no program value has: a tag
of 7 for `Comparison`, or -1 for a `Nat`. What separates the real values is
a formula, `valid(v)`, defined by the sort:

| Sort | `valid(v)` |
|---|---|
| `Int`, `Bool` | true |
| `Nat` family | `n >= 0` |
| `NewType` | `valid` of the field |
| `Struct` | `valid` of every field |
| `Enum` | `0 <= tag < n`, and for each constructor `c`: `tag == c` implies `valid` of every field of `c` |

1. A field's facts are inside its constructor's tag test. An enum has a
   slot for the fields of every constructor, and the slots of the
   constructors a value was not built with hold nothing: no fact is ever
   stated about them. `None: Option[Nat]` is valid whatever the integer in
   the `Some` slot is.
2. The definition is not recursive, since the only recursive sort is the
   `Nat` family, whose formula is `n >= 0`.
3. Stage 5 adds a constructor's `where` predicate to its row, inside the
   same tag test.
4. `valid(v)` is a premise the checker supplies for values it knows exist:
   a parameter, the result of a call, a field bound by a successful match.
   `encode` never adds it. Making symbols for a term states nothing about
   them (see "The Encoder's State").

The soundness condition this serves: every value a program can have at
runtime has an assignment of its symbols that satisfies every fact the
checker emits about it. The tests hold `valid` to that with generated
values, and stage 3 depends on the runtime keeping its side (see "The
Runtime Must Agree").

### Terms
Every term knows the sort of the value it denotes. `sort` is total and needs
no environment: a node stores its sort exactly where the sort cannot be
computed from its children, which is on variables, `Construct`, and the
fields a `Match` arm binds.

A sketch; the exact node set is settled in implementation.

```scala
sealed trait LogicExpr[S <: LogicSort] {
  def sort: S
}
type IntExpr = LogicExpr[LogicSort.IntS.type]
type BoolExpr = LogicExpr[LogicSort.BoolS.type]
type DataExpr = LogicExpr[LogicSort.DataS]

// variables carry their sort
Param[S](index: Int, sort: S)      // parameter of the enclosing logic function
Bound[S](index: Int, sort: S)      // de Bruijn index: 0 is the nearest binder
Free[S](symbol: String, sort: S)   // a program variable; checker only, never stored

IntLit(value: BigInt)                                    // IntS
BoolLit(value: Boolean)                                  // BoolS

// Bosatsu meaning: div rounds down, x.div(0) == 0, x.mod_Int(0) == x
IntBinary(op: Add | Sub | Mul | Div | Mod, left: IntExpr, right: IntExpr)   // IntS
IntCompare(rel: Lt | Lte | Eq, left: IntExpr, right: IntExpr)               // BoolS
BoolBinary(op: And | Or | Xor | Implies | Eq, left: BoolExpr, right: BoolExpr) // BoolS
Not(arg: BoolExpr)                                                          // BoolS

Ite[S](cond: BoolExpr, ifTrue: LogicExpr[S], ifFalse: LogicExpr[S])  // ifTrue.sort
// binds no name: inside body, Bound(0) is value; value is outside the scope
Let[S](value: LogicExpr[?], body: LogicExpr[S])                      // body.sort

// a call: the callee is held by value, not by name (see "Calls")
Apply[Ps <: Tuple, R](fn: LogicFn[Ps, R], args: Exprs[Ps])           // fn.result

// data sorts, for every family
// the sort is stored: `None` alone does not say it is an Option[Int]
Construct(constructor, args: List[LogicExpr[?]], sort: DataS)

// the only way to test a constructor or reach a field (see "Match")
Match[S](arg: DataExpr, arms: List[Arm[S]], default: Option[LogicExpr[S]])  // the arms' sort
// inside body the constructor's fields are bound: the last field is Bound(0)
Arm[S](constructor, fieldSorts: List[LogicSort], body: LogicExpr[S])
```

The Scala type parameter separates `Int`, `Bool` and data terms, so
`IntBinary` cannot be built from a `Bool`. Which data type a data term has
is a value, checked when a node is built: the branches of an `Ite` and the
arms of a `Match` have equal sorts, and a `Bound` has the sort its binder
gives it (see "Binders").

Why every term carries its sort:
1. `encode` makes solver symbols for a variable from its sort alone (one
   integer for an `Int` or a `Nat`, a tag and fields for an enum), with no
   environment of variable sorts threaded beside the term.
2. Counterexamples print as values of the program's types (`m = Pos(3)`),
   not as raw integers.
3. A decoded term can be checked without anything outside it.

`cmp_Int` is not a node. Its built-in body is
`Ite(a < b, LT, Ite(a == b, EQ, GT))`, and `c matches LT` lowers to
`Match(c, [LT -> true], default = false)`. The same holds for the rest of
Predef: every built-in body in the stage 1 table is an ordinary `LogicFn`
over these nodes.

### Binders
There are two binders, `Let` and the arm of a `Match`, and bound variables
are de Bruijn indices. A `Let` is one binder. An arm whose constructor has
`k` fields is `k` binders, in field order, as if the fields were bound by
`k` nested `Let`s. A `Bound(i, sort)` refers to the binder found by
skipping `i` enclosing binders, so `Bound(0)` is the nearest one. There are no names to keep unique and no
renaming, and two terms that differ only in the names a program used are
the same term.

```
let a = x + 1 in (let b = a * 2 in a + b)

Let(x + 1, Let(Bound(0) * 2, Bound(1) + Bound(0)))
```

In the inner value, `Bound(0)` is `a`. In the inner body, `a` is one binder
further out, so it is `Bound(1)`, and `Bound(0)` is `b`.

Indices are chosen over levels (numbering from the outermost binder)
because a subterm then looks the same at any depth: a term with no dangling
`Bound` is identical wherever it sits, which is what lets equal subterms
share a table entry in the stored form and an entry in the encoder's table.

The rules:
1. Scope. `Bound(i, sort)` is valid where at least `i + 1` binders enclose
   it, and `sort` is the sort of what its binder binds: the value of a
   `Let`, or the field's entry in the arm's `fieldSorts`. The body of a
   `LogicFn` has no dangling `Bound`.
2. No term is ever substituted into another or moved under a binder it was
   not written under. A call is an `Apply` node, and its callee's body is
   left as it is. So no index is ever renumbered, and there is no `shift`
   operation to get wrong.
3. `Let` is for sharing inside one term: a `@logic` body, a predicate, one
   guard. A program name that several facts mention is not a `Let`; the
   checker keeps it in its state as it does today, as the term it is bound
   to or as a `Free` symbol.

The law that pins this down, checked against `eval`: `eval(Let(v, b))` is
`eval(b)` with `Bound(0)` standing for `eval(v)`.

### Match
`Match` is the one node that looks inside a data value. There is no
separate constructor test and no projection, so a field cannot be read
except in the arm of its own constructor. A stored term that reads the
`Pos` field of a `NotPos` cannot be written or decoded.

```
match m:
  case NotPos: 0
  case Pos(n): n.sub(1)

Match(m, [NotPos -> 0, Pos(Int) -> Bound(0) - 1], default = None)
```

The rules:
1. Each constructor has at most one arm, and the arms are in the type's
   constructor order. So two matches that mean the same are the same term.
2. `default` is present exactly when some constructor has no arm. A `Match`
   is therefore total: every value of the sort reaches one body.
3. Every arm's body and the default have the same sort, which is the sort
   of the `Match`.
4. An arm for a constructor with `k` fields binds `k` variables. Field `i`
   is `Bound(k - 1 - i)` at the top of the arm's body, so the last field is
   `Bound(0)`. The arm stores the fields' sorts, which makes the scope
   check need nothing outside the term; the check against the type
   environment requires them to be the declared sorts.
5. The default binds nothing.

`eval(Match(v, arms, default))` is the body of the arm whose constructor
built `eval(v)`, with the fields bound, or the default when there is no
such arm.

### Lowering a `match`
A Bosatsu `match` has ordered rows, nested patterns, guards and
fall-through. `Match` has none of these, so lowering spells them out. The
result is fixed by the source, as "Stability" requires.

What has to be preserved is the meaning of a row: the pattern is tried; if
it succeeds its names are bound and the guard, if any, is evaluated; if
the guard holds the row's body is the result. If the pattern fails or the
guard is false, the next row is tried, and none of the failed row's names
are in scope there.

```bosatsu
match x:
  case Some(0): 10
  case Some(n): n
  case None: 20
```

For `Some(7)` the first row fails inside the `Some` arm, and the second
row must be reached. So a row does not end an arm because it has no
guard. It ends an arm only when its pattern cannot fail there.

The procedure is the standard one for compiling patterns to a decision
tree, which splits on one value at a time:

1. The scrutinee is bound by a `Let`, so that rows can test it again and a
   pattern that is a name, or `p as name`, has something to refer to.
2. Splitting on a value of a data sort makes one `Match`. The arm for a
   constructor keeps, in source order, the rows that can match a value
   built with it: rows naming that constructor, whose sub-patterns now
   apply to the arm's fields, and rows whose pattern there is a name or a
   wildcard. Rows naming another constructor are left out of the arm.
   Constructors no row names share the default, which keeps the name and
   wildcard rows.
3. Splitting on a `Bool` makes `Ite(value, rows for True, rows for False)`.
   Splitting on an `Int` literal makes
   `Ite(value == literal, rows that can match it, the other rows)`. `Match`
   is not used for these: `Bool` and `Int` are not data sorts.
4. Inside an arm, look at the first row. If something in it can still
   fail, split on the first value where it can, by rule 2 or 3, carrying
   all the arm's rows along. If nothing in it can fail, the row matches:
   with no guard its body ends the arm, and with a guard the arm is
   `Ite(guard, body, rest)`, where `rest` is this procedure on the rows
   after it.
5. A guard of the form `e matches q`, which binds the names of `q` for the
   row's body, is a row of its own nested `match` on `e`: the body under
   `q`, and `rest` under a wildcard. The names of `q` are in scope in the
   body only.
6. A union pattern `A | B` is its alternatives as consecutive rows with
   the same guard and body.
7. The compiler's totality check has already passed, and it does not count
   a guarded row as covering anything. So every arm the procedure builds
   ends in a row that cannot fail, and no "no row matched" term is needed.

`x matches p` is `match x: case p: True; case _: False`.

A row's body or guard can end up in more than one arm, when a row with a
wildcard is kept in several. Whether such a body is repeated or shared
(by binding its names with `Let`s in a fixed order just around it, so
that every copy is the same term and one stored entry) is an open
question; the limits count it either way.

Stages 1 and 2 need little of this. Their sorts are `Int`, `Bool`,
`Comparison` and `Unit`, so there are no fields and no nesting: only
rules 1 to 4 on constants.

A property test holds the procedure to the evaluator. The same generated
`match` expressions are run by the evaluator and by `eval` on the lowered
term, on generated values. The generator covers the cases above: a
literal sub-pattern before a name in the same constructor, guards that
fail, overlapping unions, a name for the whole value, and a `matches`
guard that binds a name.

### Functions and Signatures
A logic function is a closed, well-sorted body with its signature. It is
typed by the tuple of its parameter sorts and by its result sort. The result
is not stored a second time: it is the body's sort.

```scala
// a tuple of sorts to the tuple of terms of those sorts
type Exprs[Ss <: Tuple] <: Tuple = Ss match {
  case EmptyTuple => EmptyTuple
  case h *: t     => LogicExpr[h & LogicSort] *: Exprs[t]
}

final class LogicFn[Ps <: Tuple, R <: LogicSort] private (
    // for messages only: the def it was lowered from, if it has one
    val name: Option[(PackageName, Bindable)],
    val params: Ps,
    val body: LogicExpr[R]
) {
  def result: R = body.sort
}
```

So a predicate is a `LogicFn[Ps, BoolS]`, and "the body has the declared
result sort" holds by construction instead of by a check. A `where`
predicate, a guard and an obligation's goal all ask for a `Bool` result; a
table of mixed functions holds `LogicFn[?, ?]`.

### Calls
A call is a term:

```scala
Apply[Ps <: Tuple, R <: LogicSort](fn: LogicFn[Ps, R], args: Exprs[Ps])   // sort: fn.result
```

`Apply` binds a function to arguments of the right sorts. It holds the
callee by value, not by name.

1. `Param` is to `Apply` what `Bound` is to `Let`. Inside `fn.body`,
   `Param(i)` is argument `i` of the `Apply` being evaluated. The arguments
   themselves are written in the caller's scope, with the caller's
   parameters and `Let`s.
2. A body refers only to its own parameters. There are no closures: a
   function cannot see the parameters or `Let`s of whoever calls it.
3. Terms stay closed. The callee travels with the call, so a term needs
   nothing looked up by name, in this package or another. Equal callees are
   one object in memory and one entry in the stored form, so a function
   called in ten places is stored once.
4. Nothing can be recursive. A function held by value is a finite tree, so
   a function cannot reach itself.
5. Messages can name functions. A failed obligation prints
   `less_than(n, b)`, using the callee's `name`, and can expand the body on
   request.
6. Lowering a call builds one node. It does not rewrite the callee's body,
   so lowering needs no substitution (see "Binders").

The law, checked against `eval`: `eval(Apply(fn, args))` is `eval(fn.body)`
with each parameter standing for the value of its argument.

Calls to Predef are `Apply` nodes like any other: `a.add(b)` is
`Apply(add, (a, b))`, where `add` is the built-in function whose body is
`IntBinary(Add, Param(0), Param(1))`.

What the tuple buys depends on where the signature comes from.

**Signatures written in Scala.** Where the signature is in the compiler's
own source, Scala checks sorts and arity:

```scala
val lt: LogicFn[(IntS, IntS), BoolS] = ...
Apply(lt, (IntLit(1), IntLit(2)))        // ok
Apply(lt, (IntLit(1), BoolLit(true)))    // does not compile: wrong sort
Apply(lt, Tuple1(IntLit(1)))             // does not compile: wrong arity
```

This covers the Predef built-in table, tests, and helpers in the checker.
The built-in table is trusted, so it is the part most worth having the
compiler check. A builder hands a body its parameters already typed, so a
built-in cannot name a parameter that does not exist or give one the wrong
sort:

```scala
val add: LogicFn[(IntS, IntS), IntS] =
  LogicFn.build((IntS, IntS)) { case (a, b) => IntBinary(Add, a, b) }
```

Data sorts known in Scala source get singleton types, so they are told
apart statically too: with `val Comparison: DataS = ...`, the built-in for
`cmp_Int` is a `LogicFn[(IntS, IntS), Comparison.type]`, and a term of
another data sort is not accepted where a `Comparison` is asked for.

**Signatures from programs.** A function lowered from a user's `@logic`
def, or decoded from an interface, has a signature that is data. Its tuple
type is unknown where it is used (`LogicFn[?, ?]`), and no implicit witness
can help, because the compiler can only supply a witness for a signature it
can see. The witness is a value, returned by the one runtime gate:

```scala
def checkArgs[Ps <: Tuple](params: Ps, args: List[LogicExpr[?]]): Option[Exprs[Ps]]
```

It compares the number of arguments and each argument's `sort` with the
parameter's, and its result is the typed tuple that `Apply` requires. It
holds the only cast in the design. Lowering and decoding both go through
it, and everything after it is typed.

**Constructors.** What a constructor takes is in the user's type
declaration, so it is always data. Looking a constructor up in the type
environment at a data sort gives a signature value, the declared field
sorts with the sort's type arguments put in, and a `Construct` is built
from that signature and arguments that passed `checkArgs`. Only data types
the compiler knows in source (`Comparison`, `Bool`, `Unit`, tuples) could
have static constructor signatures, and terms are not indexed by user data
types: that type would be unknown everywhere it was used and would add
nothing to the runtime gate.

The constructor of `LogicFn` is private. The only ways to get one are
lowering a `@logic` def, the builder, and decoding, and all of them
guarantee that the body is closed (no `Free`), that every `Bound` is in
scope with the sort its `Let` gives it, and that every `Param` in the body
(outside the bodies of the functions it calls) is one of the function's own
parameters at its declared sort.

A prototype of these signatures, the builder, `checkArgs`, the call node
and the typed `eval` was compiled and run on Scala 3.8.3 before this section
was written.

### Sizes and Limits
A function held by value can be small to store and huge to expand:

```bosatsu
@logic
def f1(x: Int) -> Int: x.add(1)
@logic
def f2(x: Int) -> Int: f1(x).add(f1(x.add(1)))
@logic
def f3(x: Int) -> Int: f2(x).add(f2(x.add(1)))
```

Each def stores a handful of nodes, and `f30` expands to a billion. So
there are two measures, each computed once per function and kept on the
`LogicFn`:

1. Stored size: the bytes of the function and everything it reaches in the
   stored form, large literals included.
2. Expanded size: the number of nodes when every call is expanded. It is
   the function's own nodes plus, for each `Apply`, the callee's expanded
   size. It is computed bottom up with saturating arithmetic, in time
   linear in the stored size, without expanding anything.

Sorts have the same problem as calls. With

```bosatsu
struct P1(a: Int, b: Int)
struct P2(a: P1, b: P1)
struct P3(a: P2, b: P2)
```

each declaration is one line and `P30` needs a billion symbols. One
variable of that sort would allocate them all, and `valid` or an equality
of two such values is as large. So a third measure:

3. Width: the number of solver symbols a sort's representation has. It is
   computed from the type declarations, bottom up and saturating, without
   building the representation.

The limits:
1. A `@logic` def whose expanded size is over the limit is an error at the
   definition, exported or not. The message names the def, the size and
   the calls that contribute most.
2. A type whose width is over the limit is not a sort. The check is made
   before any symbol is made, and before `valid` or an equality is built
   for a value of the type.
3. An exported function also has a stored-size limit (stage 2).
4. A decoded artifact is bounded before anything is built from it: its
   total bytes, the number of entries in each table, and the nesting depth
   reached through both tables together. Each function is then measured
   again. A file over a limit is rejected.
5. `encode` counts the nodes it visits and the symbols it makes for a
   query and stops at a limit, giving the result "unknown: the query is
   too large", which is its own message. This bounds the queries the
   compiler builds itself, which no definition-site check sees.
6. These are separate from the solver's work limit and are checked before
   the solver runs. The solver's own fast path, `pathImplies`, runs today
   before its budget starts counting. Gate 3 measures it, and puts it
   under the budget unless it is shown to be linear in the query.

All of them count steps, with a fixed traversal order, so the outcome is
the same on every machine.

### Well-Sortedness
Well-sortedness has two parts:
1. Local, needing nothing but the term: the checks above, and those made
   when a node is built. Every `LogicFn` has passed these.
2. Against the type environment: each data sort is representable, each
   constructor belongs to its term's data type, the arguments of a
   `Construct` have the declared field sorts at the sort's type arguments,
   and a `Match` has its arms in constructor order, each with the declared
   field sorts, and a default exactly when a constructor has no arm.
   Lowering passes these by construction, since it starts from a typed
   program. A decoded function is checked when its interface is loaded with
   the packages it depends on.

### Operations
1. `sort` on every term, and the two well-sortedness checks above.
2. `eval`, a reference evaluator. It is the definition of what a term means,
   and the tests are built on it. Its result type follows the sort through a
   match type, so evaluating an `Int` term gives a `BigInt` with no cast at
   the caller, and a branch that returns the wrong kind of value does not
   compile (its signature follows this list).
3. `encode`, the one place that knows the solver's encodings:
   `SmtExpr.bosatsuDiv` and `bosatsuMod`, and the representation of each data
   sort by its `DataFamily`, from the table above. It is typed the same way:
   an `Int` term encodes to an `SmtExpr.IntExpr`, a `Bool` term to a
   `BoolExpr`, and a data term to the symbols of its family. `SmtExpr` has
   no binder, so `encode` runs in a state, described next.
4. A renderer for error messages that prints Bosatsu-like syntax
   (`less_than(n, b)`, `n.sub(1)`), not SMT-LIB. Names come from the
   `LogicFn` an `Apply` holds. The checker keeps each lowered term's source
   region beside it; regions are not part of a term and are not stored.

The signature of `eval`:

```scala
type Value[S <: LogicSort] = S match {
  case IntS  => BigInt
  case BoolS => Boolean
  case DataS => DataValue
}
def eval[S <: LogicSort](e: LogicExpr[S], env: Env): Value[S]
```

### The Encoder's State
`SmtExpr` has no binders, calls or data, so `encode` removes all three. One
encoder is used for a whole query, the facts and the goal together. It
holds:

1. The binders in scope: a stack, innermost first, of what each enclosing
   `Let` or arm field stands for in the solver. `Bound(i)` is entry `i`.
2. The current call's arguments: what each `Param` of the function being
   encoded stands for. Outside any call there are none.
3. A table of terms already encoded, with their results. A term met again is
   not encoded again. The key is the term together with what its variables
   stand for (the stack entries its dangling `Bound`s refer to and the
   arguments its `Param`s refer to), because `Bound(0)` under one binder is
   not `Bound(0)` under another. For a term with no variables the key is the
   term alone, and a call met again with the same function and the same
   encoded arguments is one lookup.
4. The definitions made so far, and a counter for fresh solver variables.
5. The count of nodes visited, for the limit in "Sizes and Limits".

Encoding `Let(value, body)`:
1. encode `value`,
2. make fresh solver variables of the value's sort (one integer, one
   boolean, or a data sort's symbols), and record the definition that they
   equal the encoded value,
3. push them on the stack, encode `body`, and pop.

Encoding `Apply(fn, args)`:
1. encode each argument in the current scope,
2. bind each as a `Let` value is bound, when the function uses that
   parameter more than once,
3. encode `fn.body` with those as the call's arguments and an empty binder
   stack, since a body sees nothing of its caller, then restore both.

Encoding `Match(arg, arms, default)`:
1. encode `arg` to its representation: a tag and a slot of symbols for each
   constructor's fields (or the family's own form, from the table in
   "Sorts"),
2. for each arm, push the constructor's field symbols and encode the body,
3. the result is the body of the arm whose tag test holds: a chain of
   `ite`s on the tag.

The constructor test and the projection exist only here, as steps of the
encoder, and a field symbol is only ever used under its tag test.

Two simplifications keep the common cases small. They are part of
`encode`, not of the stored term, and they look at the encoded scrutinee,
not at the shape of the term. That matters because the scrutinee of
`cmp_Int(a, b) matches LT` is an `Apply`, and only encoding the callee's
body shows what it is:
1. When the encoded scrutinee's tag is a constant, the result is that
   constructor's arm with the encoded fields.
2. When the encoded scrutinee is an `ite`, the result is the `ite` of the
   two results.

With them `cmp_Int(a, b) matches LT` encodes to `a < b`, the same
constraint the checker builds directly today, with no tag at all. A test
pins that.

**Sharing must not hide a constant.** The solver's fragment depends on
what is a constant: `x * k` is linear only when `k` is one. Take

```bosatsu
@logic
def scaled_plus(x: Int, k: Int) -> Int: x.mul(k).add(k)
```

called as `scaled_plus(n, 1.add(1))`. The parameter `k` is used twice, so
the rule above would bind the argument to a fresh variable `v` with the
definition `v == 1 + 1`. The solver would then see `n * v`, a product of
two variables, and read it as an unknown, though the expanded term
`n * (1 + 1)` is linear. The definition is true, and the proof is lost
anyway. So:
1. `encode` evaluates every subterm that has no variables, with `eval`,
   before anything else. `1.add(1)` is `2`.
2. A value that encodes to a constant or a variable is used as it is, with
   no fresh variable.

Two different claims follow, and the tests keep them apart. Encoding with
sharing and encoding with everything expanded mean the same: that is a
law, checked with `eval`. They get the same verdict from the solver: that
is expected with the two rules above, and is checked on source fixtures
that put a computed constant at a multiplication and at a division.

**Definitions are equalities and nothing else.** Each says that a fresh
variable equals an encoded term. They are added to the facts of the query:
`facts and definitions imply goal`. That is sound wherever the binder or
the call sits, including inside an arm that the value does not take,
because a definition can always be satisfied: whatever the program's
symbols are, giving each fresh variable the value of its term satisfies
it. So the definitions rule out no values of the program's variables.

That argument needs definitions to state nothing else. `encode` never adds
`valid(v)`, a tag range, `n >= 0` or an invariant for symbols it makes.
Those are premises, supplied by the checker for values that exist (see
"Valid Values"). If `encode` added them, a term in an arm that is not
taken could contradict the facts and prove anything: with
`struct Never(n: Int) where False`, the `Some` slot of a `None` of type
`Option[Never]` must be allowed to hold any integer.

The output is linear in the size of the input, since a bound value is
encoded once however often it is used.

Encoding always ends: every `Apply` holds its callee, callees are finite
trees, and so calls cannot nest without bound. The node count bounds how
long it takes.

Fresh variables are numbered in the order they are made, so the same query
always encodes the same way. They are left out of counterexamples, which
show the program's variables only.

### The Checker Lowers Into It
`TypedExprRecursionCheck` changes its lowering target from `SmtExpr` to
`LogicExpr` and encodes when it calls `IntDecide`. Program variables become
`Free`. There is then one lowering, shared by the recursion check, the
`@logic` check, and later the invariant pass.

What guards the refactor is acceptance of source programs, before and
after:
1. Every program in the recursion check's tests and in `test_workspace`
   gets the same verdict from the old lowering and the new one, obligation
   by obligation. The two paths run side by side in a test until the old
   one is deleted.
2. The obligation replay corpus (`core/src/test/resources/int_obligations`)
   is not that guard. It holds obligations already lowered, so it tests the
   solver on old inputs and says nothing about a new lowering. It stays as
   the solver's regression test.
3. The cases the old lowering handles directly, such as
   `cmp_Int(a, b) matches LT`, get tests that compare the encoded
   constraints and the solver's work count, so going through a tag and
   nested `ite`s does not make accepted programs slower or push them over
   the work limit.

### Protobuf Form
Follow the conventions of `TypedAst.proto`: a table of nodes, children as
1-based indices into the table, strings and types through the existing
tables. Equal subterms share an entry, so the stored form is a DAG.

A sort is stored as its type: a 1-based index into the interface's existing
type table, like every other `typeOf` in the file. No new messages are
needed for sorts, and decoding fails on a type that is not a sort.

The tuple typing of `LogicFn` is a Scala matter only. The stored form is a
list of parameter sorts, and decoding rebuilds the function through
`checkArgs`-style runtime checks.

```proto
enum LogicIntOp { LogicAdd = 0; LogicSub = 1; LogicMul = 2; LogicDiv = 3; LogicMod = 4; }
enum LogicIntRel { LogicLt = 0; LogicLte = 1; LogicEqInt = 2; }
enum LogicBoolOp { LogicAnd = 0; LogicOr = 1; LogicXor = 2; LogicImplies = 3; LogicEqBool = 4; }

message LogicIntBinary { LogicIntOp op = 1; int32 left = 2; int32 right = 3; }
message LogicIntCompare { LogicIntRel rel = 1; int32 left = 2; int32 right = 3; }
message LogicBoolBinary { LogicBoolOp op = 1; int32 left = 2; int32 right = 3; }
message LogicIte { int32 cond = 1; int32 ifTrue = 2; int32 ifFalse = 3; }
message LogicLet { int32 value = 1; int32 body = 2; }
// fn: a 1-based index into the table of functions
message LogicApply { int32 fn = 1; repeated int32 args = 2; }
// param: the parameter's position. bound: a de Bruijn index.
message LogicVar { int32 index = 1; int32 sortOf = 2; }
message LogicConstruct { ConstructorReference constructor = 1; repeated int32 args = 2; int32 sortOf = 3; }
// fieldSorts: the sorts of the fields the arm binds, in field order
message LogicArm { ConstructorReference constructor = 1; repeated int32 fieldSorts = 2; int32 body = 3; }
// defaultBody: 0 when every constructor has an arm
message LogicMatch { int32 arg = 1; repeated LogicArm arms = 2; int32 defaultBody = 3; }

message LogicExpr {
  oneof value {
    LogicVar param = 1;
    LogicVar bound = 2;
    int64 intLitAs64 = 3;
    string intLitAsString = 4;
    bool boolLit = 5;
    LogicIntBinary intBinary = 6;
    LogicIntCompare intCompare = 7;
    LogicBoolBinary boolBinary = 8;
    int32 notOf = 9;
    LogicIte ite = 10;
    LogicLet let = 11;
    LogicConstruct construct = 12;
    LogicMatch match = 13;
    LogicApply apply = 14;
  }
}

message LogicFn {
  repeated int32 params = 1;  // sorts, as indices into the type table
  int32 body = 2;             // the result sort is the body's sort
  // for messages only; both 0 when the function has no name
  int32 packageName = 3;
  int32 name = 4;
}
```

Integer literals follow `Literal`: an `int64` when the value fits, a decimal
string otherwise. There is no case for `Free`, so an open term cannot be
written.

`LogicLet` stores no name, and a `bound` entry is a de Bruijn index, as in
the Scala terms.

Variables store their sort because table entries are shared: the entry for
"parameter 0" can be reached from two functions whose first parameters
differ in sort, and the entry for "bound 0" from the bodies of many binders.
Each entry must have one sort. With that, the sort of every entry is
computed from the entry, the entries before it, and for an `apply` the
function it names, whose sort is its body's.

Functions are a second table. An `apply` entry names its callee by index in
that table, so a callee is stored once however many calls reach it, and a
callee from another package is copied into this interface's table. A
callee's body comes before every `apply` that names it (see "Encode and
Decode"), so a function cannot reach itself.

Scope is checked bottom up and once per entry. Each entry has the set of
dangling `bound` indices under it, and the set of `param` positions it
uses, each with the sort it is used at. A `let` entry requires index 0 of
its body, if used, to have the sort of its value, and lowers the body's
other indices by one. An arm with `k` field sorts requires indices `0` to
`k - 1` of its body, where used, to have those sorts, last field first, and
lowers the others by `k`. An `apply` entry has the variables of its arguments,
and none from its callee's body, which is checked as its own function. A
variable used at two sorts is an error. The body of a `LogicFn` must have
no dangling index, and may use only its own parameters at their declared
sorts.

### Encode and Decode
In `ProtoConverter`, next to the type and expression converters:

1. `logicFnToProto(fn: LogicFn[?, ?]): Tab[proto.LogicFn]`, adding nodes to a
   `LogicExpr` table and callees to the function table, and reusing the
   entry of an equal subterm or an equal function.
2. `logicFnFromProto(...): Try[LogicFn[?, ?]]`. Decoding does not trust its
   input. A caller that needs a predicate asks for a `Bool` result, which
   fails for any other result sort.
   It fails unless the two tables are well ordered together, every
   `apply` passes `checkArgs`
   against its callee, every stored type is a sort, the term passes the
   local well-sortedness checks, the scope check for `bound` indices among
   them, and the function is within the limits of "Sizes and Limits". It
   needs no other package to do so. The checks against the type environment
   run when the interface is loaded with its dependencies, before any
   function in it is used.

The order across the two tables, which is what rules out cycles: an
expression entry refers only to expression entries before it, and an
`apply` at expression index `e` names a function whose body is an
expression entry before `e`. Every reference then leads to a smaller
expression index, whichever table it passes through, so no function can
reach itself and depth is bounded by one walk.

Laws:
1. `decode(encode(fn)) == fn` for every `LogicFn`.
2. `encode(decode(p))` is `p` for every `p` that `encode` produced.
3. `decode` never yields an open term or one that fails the local checks,
   for any bytes.

### Stability
Lowering becomes part of the interface format: the same source must give the
same stored term from one compiler version to the next, or interface hashes
churn. So lowering stays structural and dumb, with no simplification, and
all cleverness goes in `encode` and the solver, which can change freely.

## Stage 2: Exporting Logic Functions
### What Is Stored
1. `Interface` gains three fields: the `LogicExpr` table, the table of
   `LogicFn`s, and a list of `(export name, function index)` for the
   exported `@logic` values.
2. The list sits beside the existing exports and does not change `Referant`.
   The TypedAst compatibility check in CI applies to the change.
3. A stored function is closed. Every function it calls, Predef's included,
   is in the same interface's function table, reached through `Apply`. An
   interface then needs nothing from other packages to use a logic function,
   beyond the types it mentions. A helper that is not exported is in the
   table too when an exported function calls it, but it is not in the export
   list, so importers cannot name it.
4. An exported function over the stored-size limit is an error at the
   definition, so an interface cannot grow without the author seeing it.
5. The importing package's checker looks up `(package, name)` in the imported
   interfaces where it looks up same-package `@logic` defs in stage 1.
6. Predef's interface exports its twelve `@logic` functions the same way,
   and the checker's own Predef table is removed. An `@logic external def`
   is stored with its built-in body, so a reader cannot tell it from a def.

### Everything a Stored Body Mentions Is Public
A helper's name disappears from a stored body, but the types and
constructors the helper used do not. A function whose signature is
`Int -> Bool` can build and match a private wrapper inside. An importer
that checks a proof through that body must know the wrapper's
constructors, and the canonical interface strips the constructors of every
type that is not exported with them (`PackageSignatures.canonical`).

The rules for an exported `@logic` function, checked at its definition and
covering the bodies of every function it calls:
1. Every type its terms mention as a sort, and every constructor in a
   `Construct` or a `Match` arm, is exported with its constructors by the
   package that defines it. A private type, or one exported opaquely, is an
   error that names the type and the helper that uses it.
2. A `@logic` function that is not exported is free of this rule. It
   becomes subject to it when an exported function calls it.
3. Types from other packages that a body mentions count as exposed
   dependencies of the interface, even when no exported type signature
   mentions them. They are included when the interface's dependencies are
   found, when exposure is validated, and in the interface hash.

### The Stored Function Belongs to Its Export
A well-sorted `LogicFn` could still be attached to the wrong name. When an
interface is decoded:
1. each name in the logic export list is an exported value of the
   interface, and appears once in the list,
2. that value's type is a function type whose argument sorts and result
   sort are exactly the `LogicFn`'s (a `@logic def f()` has the one
   argument `Unit`),
3. a `where` predicate (stage 5) is checked the same way against its
   constructor's fields.

A logic function is identified by the package that defines it and its name
there. An import under another local name resolves to that identity, as an
imported value does.

### The Stored Body and the Code That Runs
The checks above show that a stored function has the right name and
sorts. They do not show that it computes what the def computes at
runtime: two `Int -> Bool` bodies pass them equally. A proof made through
a stored body is about the program only if the two agree. Where the
agreement comes from:

1. From the compiler that wrote the artifact, which lowered the stored
   body from the def it compiled. This is the same trust placed in the
   typed expressions of a compiled package.
2. From a check at load, where one is possible. A compiled package has
   both the def and the stored function, and lowering is deterministic
   (see "Stability"), so the loader lowers the def again and requires the
   same term. A standalone interface has no def to compare with, and rests
   on rule 1 and its digest.
3. For `@logic external def`, from the built-in table and its tests.

A test builds a compiled package whose stored body differs from its def
and requires the load to fail.

### Round Trips
An interface is not only written from source. `Package.interfaceOf` builds
one from a compiled package, among other places when digests are checked at
load. So the compiled `Package` message stores the same three fields, and:
1. the interface made from source and the interface made from the compiled
   package after a protobuf round trip are equal, with equal digests,
2. a change to a helper's body changes the interface's digest when an
   exported function reaches the helper, and both kinds of consumer see it:
   one linked against the compiled package and one that imports a
   standalone interface.

Both are tests.

### Compatibility
1. The body of an exported logic function is public API. Changing it changes
   the interface hash and rebuilds dependents, as it must.
2. Rebuilding and compatibility are different questions. Any change to a
   stored term changes the hash and causes a rebuild. Whether the change is
   compatible for semantic versioning is `ApiDiff`'s question.
3. `ApiDiff` gets new cases: marker added (compatible), marker removed
   (breaking), body changed.
4. A body change is breaking unless the old and new bodies are proved equal:
   1. The ordinary checks come first: same signature and same shape of
      every data type involved. If they fail the change is breaking and no
      proof is tried.
   2. The query is "for all valid arguments, the results are equal".
      "Valid" has to mean the same in both versions, so the types of the
      arguments are compared first, with every type and invariant they
      reach. If any of those changed, the change is breaking and no proof
      is tried. Results of sort `Int` or `Bool` are compared directly.
      Data results are equal when their tags are equal and the fields of
      that constructor are equal; fields of other constructors are not
      compared.
   3. Anything but `Proved` (a counterexample, the work limit, a term
      outside the fragment) leaves the change breaking.

## Stage 3: Data Types in the Logic
Stages 1 and 1.5 have `Comparison` and `Unit` as their only data sorts.
Stage 3 opens data sorts to user types, by `DataFamily`, as the table in
stage 1.5 lays out. All four families are in scope:

1. `NewType` and `Struct`: nothing to decide beyond the fields. Tuples and
   `Unit` come with them, so `div_mod` can get a built-in body.
2. `Enum`: an enum of constants is a bounded integer. With fields it is the
   tag plus the fields of each constructor. `Option[Int]` is the common case.
3. `Nat`: a non-negative integer.

What changes:
1. Rule 2 of stage 1 widens from `Int`, `Bool`, `Comparison` and `Unit` to
   any sort, so struct and tuple patterns in parameter position start to
   lower.
2. `Comparison` stops being special in the checker and goes through the
   `Enum` path. Its tags become 0, 1, 2 where the checker uses -1, 0, 1
   today; no obligation's answer depends on which. That is the test that the
   design is right.
3. A value of a data sort that the checker knows nothing about (a parameter,
   a call result) gets fresh symbols for its representation the first time
   it is used, and the same symbols every time after, with the premise
   `valid(v)`.

### Match Facts
A row of a `match` tells the checker two kinds of thing: what is true in
its body, and, for the rows after it, that it did not match. Neither is a
stored term, since no term reads a field outside an arm. The checker's
facts are:

```scala
enum Fact {
  case Holds(cond: BoolExpr)
  // value was built by constructor; each name is the field at that position
  case Matched(value: ValueId, constructor, fields: List[(Int, Free[?])])
  // the row did not match: not (its pattern matched and its guard held)
  case Missed(value: ValueId, pattern, guard: Option[BoolExpr])
}
```

**A hit.** In a row's body the checker has a `Matched` for each
constructor its pattern names, a `Holds` for each literal it compares, and
a `Holds` for the guard. Each is stated separately, so a part that does
not lower (a string pattern on a sibling field, a guard that calls an
unmarked function) is left out and the rest still stand. That is sound:
every part is true whenever the row matched.

**A miss.** `Missed` is the negation of the whole row, pattern and guard
together. For

```bosatsu
match x:
  case Some(0): 10
  case Some(n): n
  case None: 20
```

the second row knows `not (x is Some and its field is 0)`, not `x is not
Some`. With `Matched(x, Some, [0 -> n])` that gives `n != 0`. After a guard
fails on `Some(n)`, the tag can still be `Some`.

A pattern's names are not new unknowns. Each stands for a field of the
scrutinee, so the row's condition is a formula over the scrutinee's own
symbols: tag tests, comparisons of field symbols, and the guard with the
field symbols in place of the names. Its negation needs no quantifier, and
the failed row's names never reach the next row.

Unlike a hit, a miss is all or nothing. The negation of a condition is
known only when the whole condition is, so `Missed` is stated only when
the row's entire pattern and guard lower. Otherwise the next row gets no
fact from the failure, which is sound.

`encode` builds both from the value's tag and field symbols. Messages
print them as `m matches Pos(n)` and `not (m matches Pos(0))`.

**Values that are not sorts.** `Entry[String]` is not a sort, since one
field is a `String`, yet stage 5 lets it be refined on its `Int` field. So
a `ValueId` is not a `DataExpr`. It is the identity of a program value
with whatever the checker can represent of it: a tag when the type has
several constructors, and a symbol for each field that has a sort, kept by
field position. `Matched` binds only those fields, and a pattern that
looks only at the tag and those fields gives `Matched` and `Missed` as
usual. Such a value never appears in a stored term.

### The Runtime Must Agree
The checker will assume `valid(v)` for every value of a sort, so every way
a value can come to exist at runtime has to produce a valid one.
Constructors do. Boundaries that build values from outside data have to be
checked one by one:

1. The JSON decoder accepts any integer for a `Nat`-family type today, so
   `-1` becomes a value of a type whose values the checker would assume are
   non-negative (#2625). That is fixed, with tests of zero,
   positive and negative inputs, before stage 3 relies on `n >= 0`.
2. Every other boundary that can supply a `Nat` or an enum tag gets the
   same check: other decoders, and each backend's own input path.
3. Externals are trusted to return values of their declared types, as they
   are today.

### What `Nat` Gives
1. A `Nat` in a `@logic` signature or a refined struct's field is known to be
   non-negative with no test, which makes the `Nat` family the first
   refinement of `Int` the logic knows.
2. `Succ(Succ(n))` and matching a fixed number of `Succ`s lower, as `n + 2`
   and `n >= 2`. In the `Nat` family `Match` encodes with no tag: the `Zero`
   arm is taken when `n == 0`, and the `Succ` arm binds `n - 1`.
3. Anything that walks a `Nat` is recursive (`to_Int`, `cmp_Nat`, `add` in
   `Bosatsu/Nat`), so it is not `@logic`, and there is no way yet to say in
   the logic that a `Nat` equals some `Int`. The family is found by shape,
   not by name, so a built-in body keyed on a package and name does not
   cover every such type. This is left as it is: stage 5's refined new type
   over `Int` does the job (see "`Nat` and `Natural`").

## Stage 4: Path Facts as Their Own Pass
`SmtBranchState` and the code around it (pattern conditions, guard facts,
fall-through facts, let bindings, shadowing) already compute, for a point in
a def, what is known there. Today that lives inside the recursion check and
runs only for defs that recur on an `Int`.

Extract it into a pass that yields, at a program point, the facts in force.
The recursion check becomes one client, and every program gets the same
verdict as before the extraction.

#2629 already made the check use facts from outside the recur match:
those between a def's entry and the match, and those where a local def is
written. The extraction moves rules that already hold, rule 3 below among
them, and does not change what is accepted.

#2629 also keeps the facts at every expression as a pending computation
that only a recur match forces, so a let, pattern or guard with no recur
match in its scope is never lowered. Stage 5 adds a second thing that
forces it, a construction of a refined type, so the cost is paid at those
sites as well and nowhere else.

### Where the Pass Runs
1. It covers every typed expression that can evaluate a constructor, not
   only defs: top-level bindings, defs, local defs and lambdas, the
   scrutinees and guards of matches.
2. It runs on the typed program after source desugaring and before any
   optimization, where the recursion check runs today. Source desugaring
   has by then turned record construction, record update and default field
   values into ordinary constructor applications (`SourceConverter`), so
   stage 5 sees each as a site. Optimization could remove or merge sites,
   so the pass never runs after it.
3. Facts in force where a lambda or local def is written are in force in
   its body. Values do not change, so what was true of a captured name
   stays true whenever the body runs.

### Which Facts Hold Where
For `match x: case p1 if g1: b1; case p2: b2`:

| Point | Facts added to those before the `match` |
|---|---|
| evaluating `x` | none |
| evaluating `g1` | `x` matched `p1` |
| evaluating `b1` | `x` matched `p1`, and `g1` |
| evaluating `b2` | `x` matched `p2`, and not (`x` matched `p1` and `g1`) |
| after the `match` | none from the branches |

This is the distinction the branch-entry code makes today between the
facts before a guard and the facts in its body.

### Identities
1. A name bound once is one value wherever it is used, including inside
   lambdas that capture it. Shadowing makes a new identity.
2. Two occurrences of the same term over the same identities are the same
   value, because evaluation has no effects. So the same unknown call
   `f(x)` gets the same symbols each time. This is the existing rule ("the
   same term gets the same unknown") and purity is what justifies it.
3. Rule 2 covers externals too, and for them it is trust, not proof: an
   external is assumed to be a function of its arguments. That is already
   the contract for externals; here the checker relies on it.
4. A local def's parameters are new identities in its body, and each call
   is a different invocation, so nothing known about one call's arguments
   is assumed of another's. Facts about names the def captures stay,
   since those do not change between invocations. In `fold_down_by`,
   `step > 0` holds in every iteration of `go`, and nothing is carried
   over about `i`. In `isqrt` nothing is carried over about `odd` either:
   what is known about it comes from its type.
5. Nothing else is assumed equal.

### Relevance Filtering
The invariant pass will call the solver far more often than the recursion
check does, so sending only the facts that share variables (transitively)
with the goal is worth having. It is not safe as a plain filter. A fact
such as `False`, or two facts that contradict each other over variables the
goal does not mention, makes the path unreachable, and a goal on an
unreachable path is proved today. Dropping those facts would reject
programs that are accepted now.

1. Filtering is added only after the extraction above is shown to give the
   same verdicts as the code it replaces.
2. A query that is not proved with the filtered facts is run again with all
   of them, with a fresh work budget.
3. The acceptance rule is then: an obligation is accepted when the filtered
   query or the full query is proved within its own budget. Everything
   accepted without filtering is still accepted. More can be, because a
   smaller query can finish where the full one would run out of budget.
   The filter is a fixed function of the query, so the rule is still the
   same on every machine, and it is part of what the language accepts
   (see "Solver Policy").
4. A counterexample is reported only from the query with all facts, and is
   checked against all of them.

## Stage 5: `where` Invariants
```bosatsu
struct Bounded(num: Int, bound: Int) where less_than(num, bound)

struct Natural(to_Int: Int) where non_negative(to_Int)

enum MaybePos: NotPos, Pos(to_Int: Int) where to_Int > 0

enum Range:
  Empty
  NonEmpty(lo: Int, hi: Int) where less_than(lo, hi)
```

### Syntax
1. `where` follows a constructor's parameter list and belongs to that
   constructor alone. In `MaybePos` it constrains `Pos`; `NotPos` has no
   invariant. Each constructor of an enum may have its own:
   `enum Sign: Neg(n: Int) where 0 > n, Zero, Pos(n: Int) where n > 0`.
2. The predicate is one expression, read by the expression parser in the
   mode it uses for the condition of an `if`, not by scanning text for a
   comma. In that mode a `:` after an expression is not a type annotation;
   a predicate that needs one puts it in parentheses. The predicate ends
   where that parser stops, so a comma inside a call or brackets is part of
   the predicate and a comma after it starts the next constructor. The mode
   is chosen for what comes later: a `where` on a def ends at the def's
   `:` (see "Roadmap").
3. In the first version the predicate is on one line, or in parentheses if
   it needs more. A `match` or `if` block is not accepted bare. Comments
   and indentation follow the rules of the enclosing `struct` or `enum`.
   Both enum layouts are tested: all constructors on one line, and one per
   line.
4. A constructor with no fields cannot have a `where`. The parser accepts
   one and a check rejects it with its own message, because index
   parameters allow it later (see "Roadmap").
5. In scope are the constructor's own fields and the package's top-level
   names. A field shadows a top-level name, so in `Pos(to_Int: Int)` the
   name `to_Int` is the field.
6. Operators are ordinary functions, so `to_Int > 0` needs a `@logic`
   `operator >` in scope, as in the goal section. Predef's own `operator >`
   is private.

### The Predicate
1. A predicate is a `LogicFn[Ps, BoolS]` together with a list saying which
   field each parameter is: `where non_negative(count)` on
   `struct Entry[a](count: Int, value: a)` is a function of one `Int` with
   the list `[0]`. The parameters are the fields the predicate mentions, in
   field order.
2. Every field it mentions has a sort that does not depend on a type
   parameter. Other fields may have any type, so `Entry[String]` can be
   refined on `count` though it is not a sort as a whole.
3. It follows the rules for a `@logic` body, with one more: it cannot
   construct a value of a refined type (see "When a Value Is Known Valid").
4. Name resolution and type inference see it as an ordinary function from
   the mentioned fields to `Bool`, so `Infer` is unchanged. The `@logic`
   check then runs on it like any other def, and the obligations it creates
   are checked by the later pass of stage 4.
5. It is stored as a record on its constructor: the constructor, the
   index of the predicate in the function table, and the list of field
   positions. The compiled package keeps the record for every refined
   constructor. The canonical interface publishes it for constructors that
   are exported; a type exported opaquely publishes no constructors and so
   no predicate, and importers can neither build nor match it.
6. On import the record is validated: each index is a field of the
   constructor, the indices increase, and each parameter's sort is the
   field's declared sort.
7. The predicate of an exported constructor is a root for the rules in
   "Everything a Stored Body Mentions Is Public", exactly as an exported
   `@logic` function is. A predicate that reaches a private or opaque type
   through a helper is an error at the constructor.
8. A name used only in a `where` is used. The synthetic def is a root for
   the unused-binding and unused-import checks and for reachability, so a
   helper or an import that only a predicate mentions is kept and is not
   reported. It is not an entry point: it is never a `main` or a test.
9. A `where` on a constructor of a `Nat`-family type is rejected in the
   first version. A predicate on `Succ(prev)` would make validity depend on
   every predecessor, which `valid` cannot say without recursion.

### When a Value Is Known Valid
The invariant of a refined constructor is part of `valid(v)`: the row for
the constructor in "Valid Values" gains `predicate(fields)`, inside the
constructor's tag test. Where the whole type is not a sort, the same fact
is used directly on the fields a match binds.

What matters is when the checker may assume it. It is never a consequence
of making symbols. It is a premise, and the checker supplies it in exactly
these places:

| Value | Why it is valid |
|---|---|
| a parameter of the def being checked | every caller was checked |
| the result of a call to an ordinary function | the function's body was checked |
| a field bound by a successful match | it is part of a valid value |
| a value from an imported package | its package was checked the same way |
| the result of `C(args)` | only after the obligation at that site is proved |

The rules:
1. Construction: `C(args)` is an obligation, `facts => predicate(args)`,
   where the facts are those in force before the construction. A failure
   reports the predicate, the path condition, and a counterexample. Nothing
   about the new value is among the facts of its own obligation.
2. After the obligation is proved the value is valid like any other. That
   adds nothing new, since the predicate already followed from the facts.
3. Destructuring: a successful match on the constructor adds the predicate,
   at the bound fields, to the facts of that branch.
4. A `Let` in a term states nothing about the value it binds. This is the
   encoder's rule that definitions are equalities only, and it is what stops
   `x = Pos(i)` from supplying `i > 0` to the obligation of `Pos(i)`.
5. A `@logic` body or a predicate may not contain a `Construct` of a type
   that has a `where` on any constructor, directly or in any function it
   calls. A `LogicFn` records whether it does, so the check is one flag at
   the definition. This removes the cycle in which a predicate calls a
   helper that builds the type the predicate guards, and it means every
   refined construction is a site in ordinary code, checked by rule 1.
   Matching a refined value in a logic body is allowed and is how a
   predicate uses another type's invariant: the invariant comes from the
   premise on the argument, not from the body.
6. Validity through fields is well founded. A refined type's fields may be
   of other refined types, and `valid` descends through them; it cannot
   loop, because the only recursive sorts are the `Nat` family, which has
   no `where`.
7. Proofs are erased where a construction was checked statically. There is
   no change to the runtime representation or to `DataFamily`: `Natural` is
   still a `NewType` and `MaybePos` still an `Enum`.

Cases the tests must reject: a construction whose predicate is false; the
same construction bound by a `let` first, or sitting in the scrutinee or
guard of a `match`; and a predicate that reaches a construction of its own
type through a helper.

### Example: an Enum
```bosatsu
@logic
def operator >(x: Int, y: Int) -> Bool: cmp_Int(x, y) matches GT

enum MaybePos: NotPos, Pos(to_Int: Int) where to_Int > 0

def classify(i: Int) -> MaybePos:
  if i > 0: Pos(i)        # obligation: i > 0 implies i > 0. Proved.
  else: NotPos            # no invariant, no obligation

def pred(m: MaybePos) -> Int:
  match m:
    case NotPos: 0
    case Pos(n): n.sub(1) # known here: n > 0

def bad(i: Int) -> MaybePos:
  Pos(i.sub(1))           # rejected: nothing is known about i
```

The error for `bad` shows the obligation `i.sub(1) > 0`, the empty path
condition, and a counterexample such as `i = 1`.

In the logic `MaybePos` is in the `Enum` family: a tag that is 0 for
`NotPos` and 1 for `Pos`, and one integer for `to_Int`. For a `MaybePos`
the checker knows to exist, `valid` is `0 <= tag < 2` and
`tag == 1 implies to_Int > 0`. Nothing is said about `to_Int` when the tag
is 0.

### `Nat` and `Natural`
Stage 3 gives a `Nat`-family type no way to be related to an `Int`. Stage 5
is the answer, with no special case: `Natural` above is a `NewType` over
`Int`, so in the logic it is the integer itself, known to be non-negative,
and its field is the conversion. When the argument of a recursive call is
the field of a `Natural`, the `next >= 0` obligation of `Int` recursion is
already a fact.

### Reaching a Constructor
How a proof reaches a constructor:
1. from a runtime test: `if less_than(n, b): Bounded(n, b) else: ...`,
2. from another refined value that was matched,
3. from arithmetic the solver can follow.

The result of an ordinary function is unknown to the checker beyond being
valid for its type. That is the price of having no postconditions, and the
answer is to return a refined type or to test.

### Boundaries
The premise "every value of the type is valid" holds only if every way of
making a value is checked. Inside one package, compiled by one compiler,
these are the ways and their rules:

1. The constructor as a function value (`map(Bounded, pairs)`) or partially
   applied: rejected for refined constructors.
2. Record construction, record update and default field values: source
   desugaring makes each an application, and it is checked as one. A
   default is a synthetic top-level binding. The checker reads through it
   when its expression lowers; otherwise the field is unknown at that site.

Across packages, tools and time, more is needed. Each of these fails
closed.

1. **Compilers that predate `where`.** Such a compiler would skip a
   predicate it does not know and accept `Pos(0)` against a current
   provider, and no digest is stale in that case. None are assumed to be
   in use, so this is not built for now. The mechanism is recorded because
   it is nearly free: a refined constructor is exported under a new export
   kind, and today's interface decoder already fails on an export kind it
   does not know. Gate 4 confirms that with the previous compiler, for a
   standalone interface and for a published library, whose loading path
   has not been checked.
2. **Stale artifacts.** A predicate is part of the interface, so changing
   it changes the digest, and the build, library load and link steps that
   compare digests today reject a consumer compiled against the old one. A
   test changes a predicate and requires each of those steps to reject the
   stale consumer.
3. **Externals.** Foreign code is not checked, so the rule is about every
   place where an external hands a value to Bosatsu: its result, the
   arguments it passes to a function it was given, and the results of a
   function it returns. Call these the positions it supplies.
   1. A refined type written in a supplied position, at any depth, is
      rejected in the first version. That covers a result of
      `Option[Bounded]` and a parameter of type `Positive -> Int`, since
      the external chooses what to call that function with.
   2. A type variable in a supplied position is allowed, on the contract
      that the external only passes along values Bosatsu gave it at that
      type. `get_Lazy[a](l: Lazy[a]) -> a` returns what the Bosatsu thunk
      produced, so at `a = Positive` it returns a valid value. This is
      the existing trust in externals, relied on in a new way, and it is
      stated in the documentation for writing externals.
   3. An external type that wraps values, such as `Lazy[a]`, is covered by
      the same contract.
   4. The rule applies to the externals of packages compiled earlier, when
      they are loaded.
   5. A later version can add a checked adapter that runs the predicate,
      or an explicit way to mark a boundary as audited.
4. **Decoders.** The type-directed JSON path (`ValueToJson.toValue`) builds
   runtime values directly and can reach a refined type under any
   container. Until it runs predicates it reports a type that contains a
   refined constructor, at any depth, as unsupported. Encoding to JSON is
   unaffected.
5. **Runtime validation.** When decoders and adapters do run predicates,
   that is real work at runtime. Erasure applies to statically checked
   constructions only. For a type from another package the predicate is
   compiled from the interface (see "Converting Logic Terms Back to
   `TypedExpr`").

### Changing an Invariant
Strengthening an exported invariant breaks callers that construct;
weakening it breaks callers that rely on the fact. Any change to an
exported predicate is breaking unless the old and new predicates are
proved equal. That proof assumes neither invariant: it ranges over every
value of the fields' own sorts. Assuming the new, narrower invariant would
make a strengthening look like no change. When the old and new predicates
mention different fields, they are lined up by field position and compared
over all the fields either one mentions. As in stage 2, anything but
`Proved` leaves the change breaking.

## Future Direction: Converting Logic Terms Back to `TypedExpr`
A stored logic body is a complete definition of its function, so it can be
turned back into a `TypedExpr`. This is usually called reification or
readback; GHC calls bodies stored in interfaces unfoldings.

### What It Is For
1. Running a `where` predicate. A predicate lives on a constructor, not in a
   named def. A decoder in another package that must check it at runtime
   (stage 5, "Boundaries") has only the interface
   to compile it from.
2. Simplifying across packages at the `TypedExpr` level: an importer could
   turn `cmp_Int(n, max_size())` into a comparison with `1024` before
   lowering to Matchless.
3. A law for tests: the converted term and the logic term mean the same.

### What Exists Today
1. Inside the logic nothing is needed: `max_size()` is an `Apply` of a
   function whose body is the literal, and it evaluates and encodes to it.
2. `TypedExprNormalization` is per package. `normalizeAll` starts from an
   empty scope and adds only the package's own lets, so it never reads
   another package's body.
3. Inlining across packages is done later by `MatchlessGlobalInlining`, on
   the whole program, with the real bodies and a weight budget.

So the logic AST is not needed to inline at runtime, and use 2 is an
optimization on top of what exists.

### The Conversion
For the sorts of stages 1 and 2 it is mechanical:

| Logic term | `TypedExpr` |
|---|---|
| `IntLit`, `BoolLit` | a literal, `True` or `False` |
| `Param` | the parameter's name in the converted function |
| `Apply` | a call of the stored callee, converted in the same way and bound once as a local function however many calls reach it; never a call by name |
| `IntBinary` | a call of Predef's `add`, `sub`, `mul`, `div` or `mod_Int` |
| `IntCompare` | a match on `cmp_Int`, or `eq_Int` |
| `BoolBinary`, `Not` | a match on `Bool` |
| `Ite` | a match on `Bool` |
| `Let` and `Bound` | a `let` with a fresh name, and that name |
| `Construct` | the constructor applied |
| `Match` | a `match` with one branch per arm, each binding the fields, and a wildcard branch for the default |

Sorts convert to types already (`LogicSort.toType`), and the renaming
normalization does after inlining (`unshadowInlineBinders`) applies to the
fresh names.

An `Apply` is never converted to a call by name. The callee an `Apply`
holds is its meaning, and the name on it is for messages. An importer may
have a binding with that package and name that is not the body that was
copied: a predicate exported by package A can hold a copy of a helper from
package B, and the importer's B need not be the one A was compiled
against. Calling a runtime symbol instead of the stored body could be
added later as an optimization, and only with a check that the symbol's
provider and digest are the ones the body was copied from.

Why it is sound:
1. The logic body is part of the interface hash, so a package that inlined
   it is rebuilt when it changes.
2. The converted term equals the original def only if lowering preserves
   meaning. The checker's proofs already depend on exactly that, so no new
   trust is added. A lowering bug would show up as a miscompile, where
   differential tests find it, and not only as an unsound proof.

The law is equality of meaning, not of syntax: for every input, `eval` of
the logic term equals the evaluator's result on the converted term.
Lowering the converted term need not give back the same logic term, since
lowering and conversion are not built to be inverses.

### Why `Match` and Not a Projection
An earlier draft had a constructor test and a projection,
`Field(arg, constructor, index)`, in place of `Match`. A projection is
partial: it means something only for values built by its constructor. That
caused three problems, and `Match` removes all of them:

1. A decoded body could read the `Pos` field of a `NotPos` and still be
   well sorted, so the meaning of an imported body depended on a guard
   that nothing checked.
2. A projection alone has no `TypedExpr`: converting it needs a `match`
   with a default branch, and for a refined type there may be no value to
   put there.
3. With table entries shared, one projection entry could be reached both
   under its test and outside it.

The cost is a second kind of binder. The solver sees the same thing either
way: a test of the tag and the field symbols.

### What This Design Commits To
1. Nothing in stages 1 and 2 depends on the conversion, and normalization
   stays per package.
2. Letting normalization read logic bodies from other interfaces changes
   what a compiled package depends on. It is allowed by the hash, but it is
   its own decision, taken with measurements of what `MatchlessGlobalInlining`
   already achieves.
3. The conversion is written when stage 5 needs to run a predicate from an
   interface, and its law joins the test plan then.

## Solver Policy
With stage 5 the solver decides whether ordinary programs compile, so what
it proves becomes part of the language.

1. The specification is: an obligation is accepted when it is valid in
   QF_LIA with the terms outside the fragment read as unknowns, and the
   procedure finishes within the work limit. Once relevance filtering is
   on, "finishes" means for the filtered query or for the full one.
2. The work limit counts steps and never measures time, so acceptance is
   the same on every machine.
3. "A release does not prove less than the one before" is a policy, not a
   theorem about all programs. What backs it is a corpus of source programs
   that were accepted, compiled again by every release from source; the
   corpus grows with every stage. A program outside the corpus that sits
   near the work limit can change verdict when the procedure changes.
4. z3 remains the oracle in tests, in both directions. It is given the
   same encoded query, with the same terms read as unknowns, so the
   comparison is between two procedures on one fragment. Whether the logic
   agrees with what programs do at runtime is a different comparison,
   between `eval` and the evaluator.

### What Exists and What Does Not
`IntDecide` already decides everything this design asks of a solver.

1. Every query the design builds is in the solver's input language after
   `encode`: integer arithmetic, `div`, `mod`, `ite`, booleans and every
   connective. Data sorts add nothing, since a tag is a bounded integer, a
   field is a symbol, a `Nat` is a non-negative integer, and equality of
   data values is equality of tags and fields.
2. A query is in the decided fragment when its products and divisions are
   by constants. Stage 1 deliberately lets a `@logic` body multiply two
   variables, so not every query is (see "What the Marker Does Not
   Promise").
3. On the fragment it is a decision procedure. With a large enough limit
   the answer is never unknown: `Proved` exactly when the goal follows, and
   otherwise a counterexample that is checked against the facts and goal
   before it is reported.
4. Outside the fragment (a product of variables, division by a variable)
   it stays sound and may answer unknown.

What it does not have, and whether the design needs it:

| Missing | Needed? |
|---|---|
| Binders, calls, data | No. `encode` removes them before the solver sees a term. |
| Congruence for unknown functions (`x == y` gives `f(x) == f(y)`) | No. Possible later, by Ackermann's reduction. |
| Quantifiers, recursive definitions | No. Both are non-goals. |
| Evidence that it is fast enough for stage 5 | Yes, and this is unmeasured. |

On the last row: deciding QF_LIA is NP-hard, and the procedure splits on
disjunctions as it needs them. The obligations it sees today are small.
Its work limit is set at about 100 times the largest of them. Stage 5
makes many more queries, and enum sorts add `ite`s and tag cases to each.
Gate 3 measures the work counts of real queries through the new encoding
before `where` is built on it.

## Error Reporting
1. A `@logic` def that does not lower: the def, the sub-expression that does
   not lower, and why (a call to a function that is not `@logic`, an
   unsupported type, recursion). When the callee is in the same package the
   message suggests marking it.
2. `@logic external def` with no built-in body, or with a type that does not
   match it.
3. A failed obligation: the source location, the goal and the facts rendered
   from `LogicExpr` in Bosatsu syntax with the names of the functions
   called, and what the solver found. The outcomes are told apart, as in
   the table after this list.
4. An exported function over the stored-size limit, or any `@logic` def
   over the expanded-size limit: the def and the size.
5. An exported `@logic` function that reaches a private or opaque type: the
   type and the function that uses it.

The outcomes of a failed obligation:

| Outcome | What the message shows |
|---|---|
| Refuted | values for the program's variables, checked against all the facts and the goal by `eval` |
| Refuted only if an unknown call returns a certain value | the same values, with each such result labelled as assumed: "if `f(x)` returns 3". The checker had to allow any result, and the function may never return that one |
| Depends on a term outside linear arithmetic | the term, and no values, since values found with the term read as an unknown may not be a counterexample |
| Solver work limit | that the limit was reached |
| Query too large | the encoder's limit, and the calls that contribute most |
| A term that does not lower | the sub-expression of the goal or fact |

## Test Plan
1. Parser: `@logic` before `def` and `external def`, on the line before and
   on the same line; unknown annotation names are rejected; `@logic` before
   a binding, a `struct` or an `enum` is rejected; existing source is
   unaffected.
2. `@logic` check: each allowed form is accepted, each disallowed form is
   rejected with the right location, including a call to a function that is
   not `@logic`, a call through an alias, and `@logic external def`
   outside the built-in table. Constants:
   `@logic def f(): 10`, called as `f()` in a guard, proves what the
   literal would; `@logic` before a binding is rejected. The `scaled`
   example: accepted, decided with a literal multiplier, and reported as
   outside linear arithmetic with two variables.
3. Predef: all twelve functions pass the `@logic` check, `xor` in its
   `if`/`else` form. The markers in `predef.bosatsu` and the
   built-in table name the same functions. Each built-in body agrees with
   the implementation of its external on random inputs, with zero and
   negative divisors among them, on every backend that implements it: the
   evaluator and the Python and C code generators.
4. `LogicExpr` laws, with a generator of well-sorted terms:
   1. `eval` agrees with the Bosatsu evaluator on `@logic` defs at random
      inputs,
   2. `eval` agrees with `IntDecide`'s evaluator on `encode`d terms,
   3. the encode and decode laws above,
   4. decoding corrupted tables fails, and never yields an ill-sorted term,
   5. the laws for `Let`, `Apply` and `Match` against `eval`, on generated
      terms with nested binders, nested calls, and arguments that mention
      bound variables and parameters,
   6. `encode` of a term and `encode` of the same term with every `Let` and
      `Apply` expanded away give the same answer from `IntDecide`; the
      encoder's output grows linearly when a bound value or a parameter is
      used many times,
   7. the scope check rejects a dangling index, a variable used at two
      sorts, a binder whose body uses its variable at the wrong sort, a
      body that uses a parameter it does not have, and a function that
      reaches itself,
   8. `Match`: arms out of constructor order, a repeated constructor, a
      missing or surplus default, and field sorts that are not the declared
      ones are rejected; a term that reads a field outside its arm cannot
      be built or decoded,
   9. lowering a `match`: `eval` of the lowered term equals the evaluator
      on generated matches with nested patterns, guards, fall-through,
      unions and defaults, and on the fixed cases: `Some(0)` before
      `Some(n)`, an overlapping union, a name for the whole value, a
      `matches` guard that binds a name, and matches on `Bool` and on
      `Int` literals,
   10. `checkArgs` returns arguments exactly when the count and every sort
       match, for signatures built from random lists of sorts,
   11. compile-time checks: a built-in with a body of the wrong sort, and
       `Apply` with a wrong sort or a wrong arity, are compile errors
       (munit's `compileErrors`),
   12. limits: the doubling example is rejected at its definition; expanded
       size is computed without expanding; a small term over a wide sort
       is rejected before any symbol is made; a large table of small
       functions and a deep graph alternating between the two tables are
       rejected on decode before anything is built; a query over the
       encoder's limit gives its own result,
   13. constants: `scaled_plus(n, 1.add(1))` and a divisor computed the
       same way are proved exactly when the expanded forms are.
5. Refactor guard: every program in the recursion tests and
   `test_workspace` gets the same verdict from the old lowering and the
   new one, obligation by obligation. `cmp_Int(a, b) matches LT` encodes to
   the constraint it has today. The frozen obligation corpus keeps testing
   the solver.
6. Cross-package: a guard using an imported logic function proves
   termination; with the marker removed upstream the same program is
   rejected.
7. Interfaces:
   1. an exported function that reaches a private or opaque type, directly
      or through a helper, is rejected,
   2. a stored function attached to the wrong name, arity or sorts is
      rejected on decode,
   3. the interface from source equals the interface rebuilt from the
      compiled package after a round trip, digest included,
   4. a helper's body change changes the digest for a linked consumer and
      for a consumer of a standalone interface,
   5. a compiled package whose stored body is not the lowering of its def
      is rejected at load,
   6. readback: a predicate that holds a copy of a helper from another
      package runs the copy, with an importer whose binding for that name
      is a different function,
   7. a type mentioned only in a logic body is among the interface's
      dependencies.
8. `ApiDiff`: marker added, marker removed, body changed, body changed to a
   provably equal one, a change whose proof is unknown (breaking), data
   results compared by tag and active fields, and a strengthened invariant
   (breaking, with the proof run over the unrefined fields).
9. Stage 3:
   1. `Comparison` through the general path gives the same answers as the
      special case it replaces,
   2. for each `DataFamily`, `eval` of a term and the evaluator agree on
      random values, and `encode` agrees with `eval`,
   3. `valid`: every generated runtime value satisfies it; for
      `None: Option[Nat]` the `Some` slot may hold a negative integer and
      nothing follows from it; nested enums; a field read in an arm that
      is not taken constrains nothing,
   4. `Nat`: a `Nat` parameter is non-negative without a test; `Succ(p)`
      patterns give `p == n - 1`; the JSON decoder rejects a negative
      integer for a `Nat`-family type,
   5. recursive enums, opaque types, constructors with existentials, and
      higher-kinded parameters are rejected as sorts.
10. Stage 4:
    1. facts at each point of the table in "Which Facts Hold Where",
       including a guard that fails and a sub-pattern that fails: after
       `Some(0)` the next row knows the field is not 0 and can still be
       `Some`; a row that does not fully lower gives no `Missed`,
    2. a local loop keeps facts about captured names and assumes nothing
       about its parameters from one invocation to the next,
    3. sites in top-level bindings, lambdas, local defs, record updates and
       default values are found,
    4. with filtering on, a goal on a path made unreachable by a fact that
       shares no variable with it is still proved, and every reported
       counterexample satisfies all the facts.
11. Stage 5:
    1. construction accepted and rejected, facts after a match, each bypass
       in "Boundaries" rejected,
    2. the rejections listed under "When a Value Is Known Valid": a false
       predicate, the construction behind a `let`, in a scrutinee and in a
       guard, and a predicate that reaches its own type's constructor
       through a helper,
    3. enums: `where` on one constructor of several, in both layouts; the
       other constructors have no obligation; the fact appears only in the
       refined constructor's branch,
    4. the `MaybePos` example as written, with `bad` rejected with a
       counterexample,
    5. a field shadowing a top-level name in a predicate; a predicate with
       a comma inside a call, in parentheses over two lines, and followed
       by another constructor; a predicate followed by `: Bool` is a parse
       error, and the same annotation inside parentheses is accepted; a
       `where` on a constructor with no fields parses and is rejected by
       the check,
    6. a predicate over some fields: a generic struct refined on a field
       that comes after one with no sort; a predicate that mentions a field
       whose type is a type parameter is rejected,
    7. fail closed: a consumer compiled against a changed predicate is
       rejected at build, load and link; an external returning a refined
       type under `Option`, and one taking a callback from a refined type,
       are rejected; a polymorphic external instantiated at a refined type
       is accepted; the JSON decoder reports a refined type under a
       container as unsupported,
    8. `None` of `Option[Never]`, where `Never` has `where False`, is valid
       and proves nothing false,
    9. `Entry[String]` refined on its `Int` field: the fact is taken from a
       match, used for a new construction, and correct after an earlier
       row's sub-pattern or guard fails,
    10. a helper and an import used only in a `where` are not reported as
        unused; an exported predicate that reaches an opaque type through
        a helper is rejected,
    11. the three examples from "Why" (`isqrt`, `make_change` and
        `fold_down_by`) as end-to-end fixtures, and the versions of them
        that run today as recursion-check fixtures, each accepted or
        rejected as shown there,
    12. a refined value inside a type that is not a sort: on a
        `List[Positive]`, the pattern `[Positive(c), *rest]` gives `c > 0`,
    13. a loop invariant: a refined parameter of a local loop, built
        again at each recursive call, gives its fact in every iteration,
        and a recursive call that builds it from a value not known to
        satisfy the predicate is rejected.
12. Reserved syntax: every form in the table under "Reserved Syntax" is a
    parse error, and the recursive `@logic def` is rejected by the check.
    A phase of the "Roadmap" that gives a form its meaning removes its row
    from this test.
13. These tests link on Scala.js, like the rest of `core/src/test`.

## Open Questions
1. The values of the limits: stored size, expanded size, width, table
   sizes, nesting depth, and the encoder's counts.
2. Which further Predef externals get built-in bodies, and when.
3. Whether `TypedExprNormalization` should inline logic bodies from other
   packages' interfaces.
4. Whether `IntDecide` is fast enough at the number and size of queries
   stage 5 makes. To be measured at gate 3.
5. Whether a row body that lands in several arms of a decision tree is
   repeated or shared through `Let`s around it. To be settled with the
   prototype of that lowering at gate 3.
6. Whether the published-library loading path rejects an unknown export
   kind as the interface decoder does.
7. Whether the recursion check gets the `Int` strategy for a target whose
   type is a `NewType` over `Int`, such as `Positive`. That would let a
   loop invariant about the targets themselves be a parameter type, as
   `gcd` in "What It Does Not Do" needs. For `Natural` the `next >= 0`
   obligation would then come from the new value's invariant.
8. Whether a program `let` that facts read should get a solver variable of
   its own, defined once, instead of being kept as the term it is bound to
   (rule 3 of "Binders"). #2629 measured the cost of the current choice: a
   chain of `n` lets that each double the one before gives a term of `2^n`
   nodes, and a rejected program with `n = 24` took 29 s.

## Implementation Gates
Each gate is reviewed on its own and has to meet its exit criteria before
the next begins.

| Gate | Contents | Exit criteria |
|---|---|---|
| 1 | `@logic` and the in-memory terms (stage 1 and the Scala half of 1.5) | All twelve Predef functions pass the check, with `xor` rewritten as an `if`/`else`. `Unit` functions and predicate calls work in guards. The recursion tests give the same verdicts from source through the new lowering. |
| 2 | Interfaces (the protobuf half of 1.5, and stage 2) | Public closure, validation on decode, round trips, digests and limits are settled and tested. Cross-package runtime inlining and further built-ins are not in this gate. |
| 3 | Data sorts and path facts (stages 3 and 4) | `Match` lowering agrees with the evaluator. The runtime keeps the `Nat` domain. The extracted pass gives the same verdicts as the code it replaces, and only then is filtering enabled. A small set of representative queries is fixed, and for it the number of queries, encoder nodes, solver steps and unknown results are recorded as the baseline for gate 4. |
| 4 | `where` (stage 5) | The validity rule, guarded facts, predicates over some fields and their stored record, the rule for foreign calls, and the fail-closed tests for artifacts and decoders. The previous compiler is shown to reject an interface with a refined constructor. The first end-to-end case is a guarded construction in one package and a match in a second; then the same type through a false construction, a stale artifact, and a nested decoder input. |

Two fixes to existing code are tracked on their own:

| Issue | What it fixes | Status |
|---|---|---|
| #2628 | The recursion check ignored facts established outside the recur match, so they did not reach a local def | Fixed by #2629. Gate 3's extracted pass starts from that code and must give the same verdicts. |
| #2625 | The JSON decoder accepts negative integers for `Nat`-family types | Open. Blocks gate 3's exit, where the runtime keeps the `Nat` domain. |

## Decided
1. The marker is `@logic`. It guarantees that the body translates to the
   logic, not that every obligation using it is decided.
2. A `@logic` function calls only `@logic` functions. Predef's lowerable
   functions are marked in `predef.bosatsu`; the `Int` externals among them
   are `@logic external def` with built-in bodies.
3. A call is an `Apply` node that holds its callee by value. Stored
   functions are closed and a callee is stored once per interface. Nothing
   is substituted when lowering. Stored size and expanded size are both
   limited, and the encoder has its own limit.
4. Logic exports sit in a list beside the existing exports, not inside
   `Referant`. Everything a stored body mentions is public, and the same
   tables are stored in the compiled package.
5. A change to an exported body is a breaking API change unless the old and
   new bodies are proved equal. An unknown proof is breaking.
6. Data sorts and their solver representation follow `DataFamily`. All four
   families, `Nat` and enums with fields included, are in stage 3. Opaque
   types are not sorts.
7. No bridge between a `Nat`-family type and `Int` is built. A refined new
   type over `Int` in stage 5 covers it.
8. Every `LogicExpr` carries its sort. `LogicFn` is typed by the tuple of
   its parameter sorts and by its result sort. Signatures in Scala source are
   checked by the compiler; signatures from programs go through one runtime
   gate, `checkArgs`. Terms are not indexed by user data types.
9. `where` belongs to one constructor, in structs and in enums. Its
   predicate is a function of the fields it mentions.
10. The binders are `Let` and the arms of `Match`, and bound variables are
    de Bruijn indices. `encode` runs in a state: the binders in scope, a
    table of terms already encoded, and the definitions of the solver
    variables it made.
11. `@logic` goes only before `def` and `external def`. A constant is
    `@logic def f(): value`, a logic function of `Unit` called as `f()`.
12. `Match` is the only way a term tests a constructor or reads a field.
    There is no projection node.
13. What is known about a value (`valid`, with invariants inside their tag
    tests) is a premise the checker supplies for values that exist. The
    encoder's definitions are equalities only.
14. A `@logic` body or a predicate does not construct a refined value. Every
    refined construction is a checked site in ordinary code.
15. `where` fails closed at every boundary: stale artifacts, externals and
    decoders. Compilers that predate `where` are assumed not to be in use;
    a new export kind for refined constructors is the recorded way to make
    them fail.
16. A `match` lowers by the standard decision-tree procedure, keeping the
    order of rows. A failed row is known as the negation of its whole
    pattern and guard.
17. `encode` folds constants before it shares, so sharing never turns a
    constant multiplier or divisor into a variable.
18. Readback compiles the stored callee and never calls by name. A
    compiled package's stored bodies are checked against its defs at load.
19. With filtering, an obligation is accepted when the filtered or the full
    query is proved within its own budget.
20. A `where` predicate is read in the grammar of an `if` condition. A
    `where` on a constructor with no fields parses, and a check rejects it.
21. The forms in "Reserved Syntax" are parse errors today and stay so until
    their phase. A parser test holds each one.

## Roadmap: Contracts, Index Types and Dependent Types
Nothing in this section is part of the four gates, and none of it is
designed in detail. It records two things:

1. the features expected to follow this design, in the order they would be
   added,
2. the syntax each would use, so that neither this design nor a later one
   gives that syntax another meaning.

Each phase gets its own design when its turn comes. What is meant to hold
until then is the order, the rules under "Syntax Rules" and the table under
"Reserved Syntax".

The examples assume `@logic` operators over `Int` in scope (`+`, `-`, `*`,
`<`, `<=`, `>`, `>=` and `==`), each defined the way `operator >` is in the
goal section.

### The Order
| Phase | Adds | Needs | Type inference | New for the checker |
|---|---|---|---|---|
| A | Contracts on defs: a `where` on a def, and a name for its result | gate 4 | unchanged | obligations at calls and at results |
| B | `is`: an equality the checker proves, at any type, written in a `where` | gate 4 | both sides have one type | an equality term at every sort |
| C | Recursive `@logic` functions; lists and trees as logic values | A and B | unchanged | unknown functions, unfolded one step at a time |
| D | Index parameters: `[n: Int]` on types and defs, and `term e` inside a type | B, and C for shapes that are lists | equations between index arguments are handed to the checker | solving for erased parameters |
| E | Binders and contracts in function types; a refinement as a type | A and D | function types are compared by implication | implications between contracts |
| F | Type equations: `where type a is Int` | B | equations that hold inside one `match` branch | none |
| G | Full dependent types: types computed by terms, and types as values | all of the above | replaced by elaboration | terms are evaluated to compare types |

The order follows two rules: what asks less of the compiler comes first,
and each phase is useful without the ones after it.

1. Phases A to C change nothing in type inference. Each adds obligations
   and facts to the pass this design builds in stage 4. Together they give
   preconditions, postconditions, lemmas and proofs by induction about
   `Int`s and lists.
2. Phase D is the first that changes what a type is. It is where sizes
   enter types, and it is what "Sketch: Typing a numpy-like API" needs.
3. Phases E and F each change inference more than D does and are needed
   less often. Neither depends on the other.
4. Phase G replaces inference instead of extending it. Nothing before it
   depends on it, so whether to build it can be decided when A to F exist.

### Syntax Rules
1. Terms and types stay two namespaces with two grammars. Position decides
   which grammar applies. Nothing is decided by what a name resolves to.
2. There is one header shape:
   `Name[static binders](runtime binders) -> result where predicate`.
   A constructor in this design is that shape with no result.
3. A keyword that changes grammar is named for what follows it. `where`
   and `term` are followed by a term. `type`, inside a term, is followed by
   a type.
4. A binder's classifier decides its namespace. `x: T`, with `T` a type,
   binds a term. `a: K`, with `K` a kind, or `a` alone in brackets, binds a
   type. A classifier is a kind exactly when it contains `*`.
5. Brackets bind what is erased, and parentheses bind what exists at
   runtime. This is independent of rule 4: `[n: Int]` binds a term that is
   erased.
6. A term written in a header, after `where` or `term`, is read in the
   grammar of an `if` condition. It ends at a `,`, at a closing bracket, at
   the header's `:` or at the end of the line.
7. `(name: Type)` in type position binds a term name, in scope to its
   right.

Rule 4 is what keeps the namespaces apart once values appear in types. A
size is an `Int`, so it is a term, and it is written in a type only after
`term`. A name written bare in a type is a type variable, as today:
`def f(n: Int, v: List[n])` is accepted now, its `n` in `List[n]` is a type
variable that has nothing to do with the parameter, and that stays true.

### Reserved Syntax
Each row was run through `bosatsu tool check`, built from this branch, and
each fails to parse today. None of them is made a keyword: `where`, `is`,
`term` and `type` are recognized by position, so no identifier is taken
from existing source.

| Form | Example | Phase |
|---|---|---|
| a `where` after a def's result type or parameters | `def f(lo: Int, hi: Int) -> Int where lo < hi:` | A |
| more than one `where` clause | `where lo < hi where res >= lo` | A |
| a named result | `-> (res: Int)` | A |
| named parts of a tuple result | `-> (q: Int, r: Int)` | A |
| `a is b` | `where left is right` | B |
| a bracket binder classified by a type, on a struct, an enum, a def or a constructor | `struct Vect[n: Int, a]`, `Cons[m: Int](...)` | D |
| the same in a quantifier | `exists n: Int. Vect[term n, a]` | D |
| `term e` as a type argument | `Vect[term n + 1, a]` | D |
| a literal as a type argument | `Vect[3, a]` | D |
| a `where` on a constructor with no fields | `Nil where n is 0` | D |
| a type inside a kind | `[f: Int -> * -> *]` | D |
| a named binder in a function type | `(n: Int) -> Vect[term n, a]` | E |
| a refinement as a type | `(x: Int) where x > 0` | E |
| `type T` as an operand of `is` | `where type a is Int` | F |
| `type T` wherever a term is expected, and `term e` wherever a type of kind `*` is | `-> term result_type(spec)` | G |

One form is reserved by a check and not by the parser: a recursive
`@logic def` is rejected by the check of stage 1 until phase C.

### What This Design Does to Keep It Open
1. A `where` predicate is read in the grammar of an `if` condition (see
   "Syntax" under stage 5). In the ordinary grammar `expr: Type` is an
   annotation, so a one-line def such as
   `def f(x: Int) -> (r: Int) where r > x: x.add(1)` would read `x: x` as
   one. With one grammar for every `where`, a predicate means the same on a
   constructor and on a def.
2. A `where` on a constructor with no fields is rejected by a check and not
   by the grammar, because phase D allows it.
3. A parser test holds every row of "Reserved Syntax" as an error, so none
   of them gets a meaning by accident.

### Phase A: Contracts on Defs
```bosatsu
def middle(lo: Int, hi: Int) -> (res: Int) where lo < hi where (lo <= res).and(res < hi):
  lo.add(hi.sub(lo).div(2))
```

A caller has to prove `lo < hi`. The body is checked once, with `lo < hi`
as a fact, to return a result in the range. After a call the caller knows
the result is in the range.

1. A `where` clause follows the result type and comes before the def's
   `:`. There may be several.
2. A clause that mentions no result name is a precondition: an obligation
   at every call, and a fact in the body. A clause that mentions one is a
   postcondition: an obligation in the body, at each expression that
   produces the result and with the preconditions as facts, and a fact
   about the result after every call.
3. The result is named by writing `(name: Type)` where the result type
   goes. `(q: Int, r: Int)` names the parts of a tuple result.
4. A recursive call is a call like any other: its precondition is proved
   and its postcondition is assumed. That is induction, and it is sound
   because the recursion check already requires every recursive call to be
   on a smaller argument.
5. The predicate follows the rules of a constructor's predicate, and
   patterns bind in it as they do in any condition:

   ```bosatsu
   def middle(s: Int, e: Int) -> (res: Option[Int]) where (
       (s <= m).and(m < e) if res matches Some(m) else e <= s):
     if s < e: Some(s.add(e.sub(s).div(2)))
     else: None
   ```

6. A contract is stored with the def's export, as a predicate is stored
   with its constructor, and is not part of the def's type. A change is
   compatible when the new precondition is proved to follow from the old
   one and the old postcondition from the new one. Any other change, an
   unknown proof included, is breaking.
7. A def with a precondition cannot be used as a function value or be
   partially applied, which is the rule for refined constructors in
   "Boundaries". Phase E lifts it.
8. A postcondition on an `external def` is a claim nothing checks. It
   needs a marker of its own from the closed set of annotations.

What it gives:

1. A requirement that relates two parameters, such as `lo < hi`, with no
   wrapper type and no unwrapping in the body.
2. Facts that come back from a call, which removes items 1 and 2 of "What
   It Does Not Do" for the types of stage 3.
3. Lemmas. A def whose result is `()` and whose postcondition states a
   fact is a lemma, and calling it puts the fact among the facts that
   follow. No proof terms are added.

### Phase B: `is`, an Equality the Checker Proves
Bosatsu has no equality function for all types, on purpose: one cannot be
right for functions, and a function of type `forall a. (a, a) -> Bool` that
inspects its arguments breaks parametricity. Equality at runtime stays
what it is today, a function written by pattern matching for each type, and
supplied as an external for `Int`, `String` and the like.

The checker has an equality of its own, which never runs. `is` writes it
down, and only in a `where`:

```bosatsu
enum Nat: ZNat, SuccNat(prev: Nat)

struct Same(left: Nat, right: Nat) where left is right

struct Distinct(left: Nat, right: Nat) where not(left is right)
```

1. `a is b` is allowed only inside a `where`. There it is an expression of
   type `Bool`. The two sides have one type, and it can be any type. It
   binds as `matches` does.
2. It is never given a value. A `where` is a formula over the names in
   scope, and `a is b` is the atom "`a` equals `b`". It composes with
   `and`, `or`, `not` and `if`/`else` like any other `Bool` expression, so
   `not(left is right)` says that the two differ.
3. The predicate is proved as a whole. At a construction or a call the
   checker proves it from the facts in force, and rejects the site if it
   cannot. Failing to prove it is never read as false. After a match, or in
   the body, the whole predicate is a fact.
4. Anywhere else `is` is an error: in a def body, in a guard and in the
   body of a `@logic def`. Code that runs needs a value, and the checker
   has three outcomes for an equality: proved, refuted and neither. So `is`
   cannot test anything, and it cannot be moved into a helper, because a
   helper runs:

   ```bosatsu
   @logic
   def same(a: Nat, b: Nat) -> Bool: a is b   # rejected: not in a `where`
   ```

5. A predicate that contains `is` never runs. A type with one is never
   validated at runtime, and the decoders of "Boundaries" reject it for
   good.
6. The equality is the logic's own. At a sort it is equality of tags and
   fields, which the encoder already has and the solver decides under every
   connective. At any other type two terms are equal when they are the same
   term or the facts make them so. That is sound for functions, externals
   and opaque types, and it proves less there: `not(a is b)` then follows
   only from a fact that says so.
7. `is` is syntax and not a function. It cannot be passed as a value and
   it never inspects one, so parametricity is untouched.
8. To require an equality at a point in a def body, call a def whose
   precondition states it (phase A):

   ```bosatsu
   def must_be_same(a: Nat, b: Nat) -> () where a is b: ()
   ```

### Phase C: Recursive Logic Functions
This lifts "not recursive" from rule 1 of stage 1, and "no type
parameters" for a type the body never matches on. `@measure` stays
reserved in case these functions are worth a marker of their own.

```bosatsu
@logic
def length(xs: List[a]) -> Int:
  recur xs:
    case []: 0
    case [_, *tail]: length(tail).add(1)

def append(xs: List[a], ys: List[a]) -> (res: List[a]) where (
    length(res) == length(xs) + length(ys)):
  recur xs:
    case []: ys
    case [head, *tail]: [head, *append(tail, ys)]
```

1. To the solver a recursive function is an unknown function: equal
   arguments give equal results, and nothing else is known. "Solver Policy"
   lists that congruence as possible later, by Ackermann's reduction. This
   phase needs it.
2. The definition is used by unfolding, one step at a time. When the
   constructor of a call's recursion target is known, the call is replaced
   by the branch of its body for that constructor. It is known when the
   path matched on it, or when the argument is a constructor application or
   a literal. Calls that appear in the branch are unfolded by the same
   rule. A call whose target is not known stays an unknown.
3. Unfolding has a limit that counts steps and never time, like the
   solver's, so a program is accepted on every machine or on none.
4. A value of a recursive type such as `List` has no representation in the
   solver. It is a symbol, known through the matches on the path and the
   constructors applied to it. `[head, *tail]` is a term, and `xs` is that
   term inside the branch that matched it.
5. Induction is written by the user, as recursion. A recursive def with a
   postcondition is checked branch by branch. In each branch the target's
   constructor is known, so every logic call on it unfolds one step, and
   each recursive call supplies its postcondition (rule 4 of phase A).
6. Unfolding is sound because every Bosatsu def terminates. The equation
   `f(x) == f(x) + 1` proves anything, and no accepted def has it.
7. These are still ordinary functions that run.

How `append` is checked:

1. In the `[]` branch `xs` is `[]`, so `length(xs)` unfolds to `0`. The
   result is `ys`, and the obligation `length(ys) == 0 + length(ys)` holds
   with `length(ys)` an unknown integer.
2. In the other branch the recursive call returns some `r` with
   `length(r) == length(tail) + length(ys)`. The result is `[head, *r]`,
   so `length(res)` unfolds to `length(r) + 1`, and `length(xs)` unfolds to
   `length(tail) + 1`. What is left is linear arithmetic over three unknown
   integers.

With `length` and a postcondition, "this decoder returns a shorter list"
can be said, which item 1 of "What It Does Not Do" could not. Using it as
the reason a loop ends also needs the recursion check to accept a measure
(see "Other Directions").

### Phase D: Index Parameters
A type can be indexed by a value, and the value is written as a term:

```bosatsu
enum Vect[n: Int, a]:
  Nil where n is 0
  Cons[m: Int](head: a, tail: Vect[term m, a]) where n is m + 1

external def zeros(n: Int) -> Vect[term n, Float64] where n >= 0

def append[n: Int, m: Int, a](xs: Vect[term n, a], ys: Vect[term m, a]) -> Vect[term n + m, a]:
  recur xs:
    case Nil: ys
    case Cons(head, tail): Cons(head, append(tail, ys))
```

1. `[n: T]` binds an erased term. It is allowed in the parameter list of a
   struct, an enum, an `external type`, a def and a constructor, and after
   `forall` and `exists`. It is in scope in a `where` and after `term`, and
   never in code that runs.
2. `T` is any type. Equality of two indices is the equality of phase B, so
   it is strongest where `T` is a sort. A user's type is a sort under the
   rules of stage 3: `enum Nat: ZNat, SuccNat(prev: Nat)` is one, and
   `[n: Nat]` works as `[n: Int]` does.
3. A type argument that is a term is written `term e`. A literal needs no
   `term`. A bare name is a type variable and is an error in an index
   position, so allowing a bare name to mean a term there later breaks no
   program.
4. Index variables are always declared. An unbound name after `term` is an
   error and never an implicit binder. Lean and Idris both found binding
   such names automatically to be a source of errors.
5. Inference unifies everything but index arguments as it does today. For
   each pair of index arguments it emits `a is b` to the checker. The
   erased parameters of a def or a constructor are solved from the
   equations that determine them, and the rest are obligations. Only an
   equation that is a top-level conjunct of a `where` is used to solve. One
   under `or` or `not` is checked and solves nothing.
6. A runtime parameter may appear after `term`. The type of `zeros` above
   is read as `[k: Int](n: Int) -> Vect[term k, Float64] where n is k`,
   with its own precondition kept, so no type mentions a runtime binder.
   At a call the index is the argument's logic term. An argument that does
   not lower is an unknown standing for that value.
7. Data uses the rule of stage 5 unchanged: a constructor's `where` is
   proved to construct and learned on a match. In the `Cons` branch of
   `append` the fact is `n is k + 1` for the tail's `k`. The result is
   `Cons` of a `Vect[term k + m, a]`, whose length is `(k + m) + 1`, and
   the obligation `(k + m) + 1 is n + m` is linear.
8. An index that is not known when the program is compiled is an
   existential, which the type syntax already has:
   `exists n: Int. Vect[term n, a]` is a vector read from a file.
9. Evidence and singletons are library definitions and need nothing more:

   ```bosatsu
   enum Equal[t, a: t, b: t]:
     Refl where a is b

   struct Sing[t, n: t](value: t) where value is n
   ```

   A test written by pattern matching then returns evidence where it
   returned `True`, and each `Some(Refl)` is checked from the facts of its
   branch, so a wrong equality function does not compile:

   ```bosatsu
   def same_Nat(x: Nat, y: Nat) -> Option[Equal[Nat, term x, term y]]:
     recur x:
       case ZNat: Some(Refl) if y matches ZNat else None
       case SuccNat(px):
         match y:
           case ZNat: None
           case SuccNat(py):
             match same_Nat(px, py):
               case Some(Refl): Some(Refl)
               case None: None
   ```

What it needs from the compiler:

1. A type argument can be a logic term. That reaches `Type`, `Kind`, kind
   inference, `TypeValidator`, the interface format and `ApiDiff`.
2. A way to write a branch the facts rule out. `head` of a
   `Vect[term n, a]` with `where n > 0` has a `Nil` branch whose facts,
   `n is 0` and `n > 0`, contradict. The form is an expression of any type
   that is accepted only where the facts in force are contradictory, and
   its spelling is open. Refined enums in this design meet the same case,
   so it may be wanted before this phase.
3. A choice between `Int` and a user's `Nat` for sizes. `Int` has literals
   and linear arithmetic and needs `where n >= 0` in places. `Nat` has
   neither literals nor arithmetic and suits structural recursion.

### Phase E: Binders and Contracts in Types
1. A function type may name its parameters: `(n: Int) -> Vect[term n, a]`.
   The names are term names, usable after `term` and `where` to their
   right.
2. A function type may carry a contract:
   `fn: (x: Int) -> (r: Int) where r >= x`. A def with a precondition then
   has a type that says so, which lifts rule 7 of phase A.
3. A refinement may be a type without a struct:
   `type Pos = (x: Int) where x > 0`. It removes the wrapping and the
   `Positive(o) = odd` of this design's examples. It needs either
   subtyping, so that a `Pos` is an `Int`, or a coercion at checked sites.
4. Function types are then compared by implication: one is accepted where
   another is expected when the expected precondition implies its own and
   its postcondition implies the expected one. A lambda needs its contract
   inferred or written.

This is non-goal 2 of this design, taken up once contracts and index terms
exist to be put in a type.

### Phase F: Type Equations
```bosatsu
enum Expr[a]:
  IntLit(i: Int) where type a is Int
  BoolLit(b: Bool) where type a is Bool
  If(cond: Expr[Bool], then: Expr[a], otherwise: Expr[a])
```

1. `type T` marks a type inside a term. When the left operand of `is` is
   `type T`, the right operand is read as a type as well.
2. Constructing `IntLit` requires `a` to be `Int`, by unification as today.
   Matching it makes the equation hold inside that branch.
3. A type equation is a top-level conjunct of its `where`. It goes to
   inference, which handles a conjunction of equations and neither `or`
   nor `not`. An equation between terms goes to the solver, which handles
   all three.
4. The second half of rule 2 is the cost. An equation that holds in one
   branch is an assumption inside type inference, not a fact for the
   solver, and a `match` over such a type usually needs its result type
   written.

It is placed late because it changes the inference of `match` the most,
and because index parameters cover the common need, which is sizes.

### Phase G: Full Dependent Types
Two things are added: a type can be computed by a term, and a type is a
value.

1. `term e` where a type of kind `*` is expected means `e` evaluates to a
   type. A format string can then decide a type:
   `def einsum(spec: String, ...) -> term einsum_type(spec, ...)`.
2. `type T` is accepted wherever a term is. By rule 4 of "Syntax Rules" a
   type parameter `[a]` is then an erased binder classified by the type of
   types, like any other erased binder.
3. Comparing two types means evaluating terms. To decide whether
   `term f(x)` and `Vect[term n, a]` are one type the checker runs `f(x)`
   as far as it can. That is the unfolding of phase C: one step at a time,
   driven by the constructors that are known, stopping at an unknown.
   Because every Bosatsu def terminates, a closed term always evaluates to
   a value. This is why recursive logic functions come first.
4. What has to be built: one checker for terms and types in place of
   today's inference, with more annotations required; a hierarchy for the
   type of types; and matching in which a branch refines types through the
   equations of phases D and F.
5. What already exists by then: evidence and singletons (phase D), lemmas
   (phase A), induction (phase C), subset types (this design) and
   existentials.
6. The two grammars stay. `->` is a lambda in a term and a function type in
   a type; `Foo` is a constructor in a term and a type in a type; `(a, b)`
   is a tuple in one and a tuple type in the other. They never meet,
   because `term` and `type` say which grammar is in force. One collision
   is left: `*` is a kind and a multiplication, so the kind needs a name
   once a classifier can be any term.

Most of what dependent types are used for arrives in phases A to D. What
only this phase adds is a type decided by a value that is not a size, and
functions over types as values.

### Sketch: Typing a numpy-like API
This is the case for phases A to D: the array operations of a deep learning
library, with shapes checked when the program is compiled. A shape is a
`List[Int]`, and a tensor is indexed by one:

```bosatsu
external type Tensor[shape: List[Int], a]
```

The operations are `external def`s. Their types are trusted, as an
external's type is today. What is checked is every program that calls them.

Shapes are computed by recursive `@logic` functions (phase C):

| Function | Meaning |
|---|---|
| `length(s)` | the rank |
| `product(s)` | the number of elements |
| `get_at(s, i)` | dimension `i` |
| `remove_at(s, i)`, `insert_at(s, i, d)`, `replace_at(s, i, d)` | the shape with dimension `i` dropped, added or changed |
| `valid_axis(s, i)` | `0 <= i` and `i < length(s)` |
| `all_non_negative(s)` | every dimension is at least 0 |
| `broadcast(s1, s2)`, `broadcastable(s1, s2)` | numpy's rule, lined up from the last dimension |
| `concat_shape(s1, s2, i)`, `same_except(s1, s2, i)` | dimension `i` added, the others equal |
| `permute_shape(s, axes)`, `is_permutation(axes, n)` | the dimensions in the order `axes` gives |

Each is a few lines:

```bosatsu
@logic
def remove_at(s: List[Int], axis: Int) -> List[Int]:
  recur s:
    case []: []
    case [d, *rest]: rest if axis matches 0 else [d, *remove_at(rest, axis.sub(1))]

# Both shapes reversed, so the last dimensions come first.
@logic
def broadcast_rev(r1: List[Int], r2: List[Int]) -> List[Int]:
  recur r1:
    case []: r2
    case [d1, *t1]:
      match r2:
        case []: r1
        case [d2, *t2]: [d2 if d1 matches 1 else d1, *broadcast_rev(t1, t2)]
```

Making tensors:

```bosatsu
external def zeros(shape: List[Int]) -> Tensor[term shape, Float64] where all_non_negative(shape)

external def arange(n: Int) -> Tensor[term [n], Int] where n >= 0

external def eye(n: Int) -> Tensor[term [n, n], Float64] where n >= 0
```

Pointwise operations, with and without broadcasting:

```bosatsu
external def add[s: List[Int]](
  x: Tensor[term s, Float64],
  y: Tensor[term s, Float64]
) -> Tensor[term s, Float64]

external def mul[s1: List[Int], s2: List[Int]](
  x: Tensor[term s1, Float64],
  y: Tensor[term s2, Float64]
) -> Tensor[term broadcast(s1, s2), Float64] where broadcastable(s1, s2)

external def relu[s: List[Int]](x: Tensor[term s, Float64]) -> Tensor[term s, Float64]
```

Products. `dot` is not an external: it is pointwise multiplication and a
sum, and it is checked.

```bosatsu
external def matmul[m: Int, n: Int, k: Int](
  x: Tensor[term [m, n], Float64],
  y: Tensor[term [n, k], Float64]
) -> Tensor[term [m, k], Float64]

# Any number of leading batch dimensions.
external def batch_matmul[batch: List[Int], m: Int, n: Int, k: Int](
  x: Tensor[term [*batch, m, n], Float64],
  y: Tensor[term [*batch, n, k], Float64]
) -> Tensor[term [*batch, m, k], Float64]

external def sum_all[s: List[Int]](x: Tensor[term s, Float64]) -> Float64

def dot[n: Int](x: Tensor[term [n], Float64], y: Tensor[term [n], Float64]) -> Float64:
  sum_all(mul(x, y))
```

Reductions and operations along an axis:

```bosatsu
external def sum[s: List[Int]](
  x: Tensor[term s, Float64],
  axis: Int
) -> Tensor[term remove_at(s, axis), Float64] where valid_axis(s, axis)

external def mean_keepdims[s: List[Int]](
  x: Tensor[term s, Float64],
  axis: Int
) -> Tensor[term replace_at(s, axis, 1), Float64] where valid_axis(s, axis)

external def argmax[s: List[Int]](
  x: Tensor[term s, Float64],
  axis: Int
) -> Tensor[term remove_at(s, axis), Int] where valid_axis(s, axis)

external def softmax[s: List[Int]](
  x: Tensor[term s, Float64],
  axis: Int
) -> Tensor[term s, Float64] where valid_axis(s, axis)
```

Changing shape:

```bosatsu
external def reshape[s: List[Int], a](
  x: Tensor[term s, a],
  shape: List[Int]
) -> Tensor[term shape, a] where product(shape) == product(s)

external def transpose[m: Int, n: Int, a](x: Tensor[term [m, n], a]) -> Tensor[term [n, m], a]

external def permute[s: List[Int], a](
  x: Tensor[term s, a],
  axes: List[Int]
) -> Tensor[term permute_shape(s, axes), a] where is_permutation(axes, length(s))

external def expand_dims[s: List[Int], a](
  x: Tensor[term s, a],
  axis: Int
) -> Tensor[term insert_at(s, axis, 1), a] where (0 <= axis).and(axis <= length(s))

external def squeeze[s: List[Int], a](
  x: Tensor[term s, a],
  axis: Int
) -> Tensor[term remove_at(s, axis), a] where valid_axis(s, axis) where get_at(s, axis) == 1
```

Joining:

```bosatsu
external def concatenate[s1: List[Int], s2: List[Int], a](
  x: Tensor[term s1, a],
  y: Tensor[term s2, a],
  axis: Int
) -> Tensor[term concat_shape(s1, s2, axis), a] where same_except(s1, s2, axis)

# `k` tensors of one shape, with `k` as a new dimension.
external def stack[k: Int, s: List[Int], a](
  xs: Vect[term k, Tensor[term s, a]],
  axis: Int
) -> Tensor[term insert_at(s, axis, k), a] where (0 <= axis).and(axis <= length(s))
```

Indexing. An index out of range does not compile, and a result whose size
depends on the data is an existential:

```bosatsu
external def get[n: Int, rest: List[Int], a](
  x: Tensor[term [n, *rest], a],
  i: Int
) -> Tensor[term rest, a] where (0 <= i).and(i < n)

external def slice[n: Int, rest: List[Int], a](
  x: Tensor[term [n, *rest], a],
  lo: Int,
  hi: Int
) -> Tensor[term [hi - lo, *rest], a] where (0 <= lo).and(lo <= hi) where hi <= n

external def masked_select[s: List[Int], a](
  x: Tensor[term s, a],
  mask: Tensor[term s, Bool]
) -> exists k: Int. Tensor[term [k], a]
```

Layers. The ids of an embedding are proved to be in range by their element
type, a refined struct of this design with an index:

```bosatsu
struct Below[n: Int](to_Int: Int) where (0 <= to_Int).and(to_Int < n)

external def embedding[vocab: Int, d: Int, s: List[Int]](
  table: Tensor[term [vocab, d], Float64],
  ids: Tensor[term s, Below[term vocab]]
) -> Tensor[term [*s, d], Float64]

@logic
def conv_out(size: Int, kernel: Int, stride: Int, pad: Int) -> Int:
  (size + 2 * pad - kernel).div(stride) + 1

external def conv2d[n: Int, c: Int, h: Int, w: Int, o: Int, kh: Int, kw: Int](
  x: Tensor[term [n, c, h, w], Float64],
  kernel: Tensor[term [o, c, kh, kw], Float64],
  stride: Int,
  pad: Int
) -> Tensor[
  term [n, o, conv_out(h, kh, stride, pad), conv_out(w, kw, stride, pad)],
  Float64
] where stride > 0
```

A model is then ordinary checked code. Attention over a batch `b` of
sequences of length `t` and width `d`:

```bosatsu
external def swap_last[batch: List[Int], m: Int, n: Int, a](
  x: Tensor[term [*batch, m, n], a]
) -> Tensor[term [*batch, n, m], a]

def attention[b: Int, t: Int, d: Int](
  q: Tensor[term [b, t, d], Float64],
  k: Tensor[term [b, t, d], Float64],
  v: Tensor[term [b, t, d], Float64]
) -> Tensor[term [b, t, d], Float64]:
  scores = batch_matmul(q, swap_last(k))
  weights = softmax(scores, 2)
  batch_matmul(weights, v)
```

What the checker does, call by call:

1. `swap_last(k)`: it solves `[*batch, m, n] is [b, t, d]`, which gives
   `batch` as `[b]`, `m` as `t` and `n` as `d`. The result has shape
   `[b, d, t]`.
2. `batch_matmul(q, ...)`: from `q` it gets `batch` as `[b]`, `m` as `t`
   and `n` as `d`. The second argument then has to have shape
   `[b, d, k]`, which gives `k` as `t`. `scores` has shape `[b, t, t]`.
3. `softmax(scores, 2)`: the precondition is `valid_axis([b, t, t], 2)`.
   `length` unfolds three steps, to `3`, and `0 <= 2` and `2 < 3` are
   arithmetic.
4. `batch_matmul(weights, v)`: the shapes `[b, t, t]` and `[b, t, d]` give
   `[b, t, d]`, the declared result.

Without `swap_last` the first call needs `d is t`, which does not follow,
and the error reports it with values such as `d = 0` and `t = 1`.

`dot` is checked the same way. `broadcastable([n], [n])` unfolds one step
to a condition on `n` and `n`, which holds, and `sum_all` accepts any
shape.

What each group of operations asks of the checker:

| Operations | What is needed | Phase |
|---|---|---|
| a fixed rank: `matmul`, `transpose`, `eye`, `arange`, `conv2d` with a literal stride | linear arithmetic over the dimensions, which `IntDecide` decides | D |
| any rank, called where the rank is known: `sum`, `softmax`, `concatenate`, `stack`, `permute`, `expand_dims`, `squeeze`, broadcasting, and `dot` through `mul` | unfolding a shape function over a list of known length, then linear arithmetic | C and D |
| batch prefixes: `batch_matmul`, `embedding`, `get`, `slice` | solving a list equation with one splice against a list of known length | C and D |
| `reshape` | equal products of dimensions. The solver reads a product of two unknowns as an unknown, so products are put in one order before they are compared | C and D |
| a body written for any rank, such as a layer over any `batch` | lemmas about the shape functions, written as recursive defs with postconditions | A and C |
| a size that depends on the data: `masked_select`, `nonzero`, `unique` | an existential | D |
| integer elements with a bound: the ids of `embedding` | a refined element type | this design and D |
| a shape given by a string: `einsum` | a type computed from a value | G |

What the sketch leaves out: `reshape` with a `-1` dimension, the promotion
of element types, and negative axes, which a `@logic` function would
normalize.

### Spellings Considered
| Spelling | Decision |
|---|---|
| A `where` between a def's parameters and `->` | Not used. `x -> (res: Int)` is already a lambda, so a predicate could not end at the `->`. Every `where` comes after the result. |
| One `where` whose conjuncts are sorted into preconditions and postconditions | Not used. The meaning would depend on seeing through `and`. A clause is one or the other. |
| A result type on a constructor, `Cons(...) -> Vect[term m + 1, a]`, as in GADT syntax | Not used. It says what `where n is m + 1` says, so it would be a second spelling of `where`. It stays a parse error. |
| `x is y` as a clause of a `where` and not an expression | Not used. Inside a `where` it is an ordinary `Bool` expression, so it composes with `and`, `or` and `not`, and predicates keep one grammar. |
| `x is y` in code that runs: proved where it is written and always `True`, or `True` when proved and `False` when refuted | Not used. It would need a value, and the checker has three outcomes: proved, refuted and neither. Reading "neither" as `False` is unsound under `not`, and making it an error leaves an expression that is legal only where something is provable. A `where` asks for a proof and never for a value. |
| An equality function for every type, built in or derived | Not used. It cannot be right for functions, and `is` never runs. |
| The operands of `is` read as types, with `term x is term y` for terms | Not used. `is` sits in a term, and most equations are between terms. The type case is marked instead: `type a is Int`. |
| `type n` or `astype n` to put a term in a type | Not used. The keyword names what follows it, and what follows is a term. |
| `n: type Nat` for an index parameter | Not needed. `Nat` there is a type classifying a term, and nothing is lifted. It would be wanted only if kinds got variables. |
| A bare name in an index position read as a term | Possible later (rule 3 of phase D). |
| Index variables bound by their first use | Not used (rule 4 of phase D). |

### Other Directions
These have no place in the order yet.

1. A measure as a recursion target: `loop` over a logic expression that
   decreases, which is open question 7 made general. With phase C it lets
   "the rest is shorter" end a loop.
2. A checked adapter at a boundary, which runs a predicate that can run
   (see "Boundaries").
