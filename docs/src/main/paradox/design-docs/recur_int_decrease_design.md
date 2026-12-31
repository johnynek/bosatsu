# `recur` Type-Directed Decrease Design

Status: proposed  
Date: 2026-02-28

## Goal
Enable total recursion over `Int` without adding new `recur` syntax. Recursion strategy should be selected from the target type, not from a user-written `by ...` clause.

## Non-goals
1. Full automatic termination proving.
2. User-authored proof terms.
3. Implementing enum-based decrease rules in phase 1.
4. Changing runtime semantics of `recur`.

## Why this change
The previous draft required syntax like `recur i by int_decrease:`.
That is now the wrong abstraction boundary. The recursion checker should choose the strategy from type information:
1. Types can expose zero or more decrease strategies.
2. `recur` syntax remains unchanged.
3. Strategy application is an internal checker choice, not source-level syntax.

## Language Surface
No syntax change.

Valid source remains:

```bosatsu
def int_loop[a](i: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
  recur i:
    ...
```

There is no `by int_decrease` form in this design.

## Type-Directed Strategy Model
At each recursive self-call, for each recur target, the checker:
1. Looks up the target type.
2. Finds applicable recursion strategies for that type.
3. Tries to discharge the obligations for at least one applicable strategy.
4. Reports an error if no strategy can be proven.

This keeps `recur` syntax stable while allowing strategy growth by type over time.

## Phase 1: `Int` Strategy
`Int` gets one strategy in phase 1:
1. measure is the next recursive `Int` argument,
2. recursive call must decrease strictly,
3. recursive argument must stay in the non-negative region. (A step toward
   zero from below is accepted too: see [Closer to zero](#closer-to-zero).)

For current value `i`, next recursive value `next_i`, and path condition `PC`, require:
1. `PC => next_i >= 0`
2. `PC => next_i < i`

This is the same well-founded argument as before, but now selected because the target type is `Int`, not because syntax requested `int_decrease`.

### Closer to zero
The measure behind those two obligations is the absolute value: `0 <=
next_i < i` gives `|next_i| < |i|`. A step toward zero from below decreases
the same measure, so when the two obligations are not both proved the
checker tries a third, `PC => |next_i| < |i|`. It is sent to the decision
procedure without an `ite`, as
`(i > 0 and -i < next_i < i) or (i < 0 and i < next_i < -i)`.

The calls of one def may be accepted in different ways, since each is a
step down in `|i|`, a natural number. This is what Euclid's algorithm needs
when it tests `b` against zero and not its sign: `mod_Int(a, b)` is in
`[0, b - 1]` for `b > 0` and in `[b + 1, 0]` for `b < 0`.

```bosatsu
def gcd(a: Int, b: Int) -> Int:
  loop b:
    case 0: a
    case _: gcd(b, mod_Int(a, b))
```

The first two obligations stay first: they are single comparisons that the
fast paths of the decision procedure prove, and they are what an error
reports.

## Example
```bosatsu
def int_loop[a](i: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
  loop i:
    if cmp_Int(i, 0) matches GT:
      (next_i, next_state) = fn(i, state)
      if cmp_Int(next_i, 0) matches GT:
        if cmp_Int(next_i, i) matches LT:
          int_loop(next_i, next_state, fn)
        else:
          next_state
      else:
        next_state
    else:
      state
```

On the recursive call path, guards provide facts to prove both `Int` obligations.

## Where the Path Condition Comes From
`PC` at a recursive call is what the checker knows on the way to the call:
1. what the lets, patterns and guards between the def's entry and the call
   bind and test. Those before the `recur` or `loop` match count too, so a
   test made once around the match is not repeated in its branches.
2. for a def written inside another def, or inside a top-level value, what
   was known at the place the def is written.

```bosatsu
def fold_down_by(top: Int, step: Int, init: a, fn: (Int, a) -> a) -> a:
  if cmp_Int(step, 0) matches GT:
    def go(i: Int, acc: a) -> a:
      loop i:
        if cmp_Int(i, step) matches GT | EQ:
          next_i = i.sub(step)
          go(next_i, fn(next_i, acc))
        else:
          acc

    go(top, init)
  else: init
```

`step > 0` is tested once, around `go`. Values do not change, and `go`
exists only if control reached the place it is written, so a fact that held
there about a value `go` captures holds every time its body runs, also when
`go` is called later or returned as a value.

Two things are not facts in a def's body:
1. a fact that holds only where the def is called. If `go` were written
   before the `if` and called inside it, the check would fail: `go` is also
   in scope in the `else` branch, where `step > 0` is false.
2. a fact about an outer value whose name the def rebinds. A parameter, let
   or pattern of the same name is a new value.

Nothing on the way to a `recur` or `loop` match is lowered to `SmtExpr`
until the match is reached, so a def with no such match in it, or in a def
written inside it, is never lowered.

## Deciding the Obligations
The checker lowers each obligation `PC => goal` to `SmtExpr` terms
(`intdecide/src/main/scala/dev/bosatsu/smt`) and decides it with
`IntDecide`, which is plain Scala in the `intdecide` module, so every
platform (JVM, Scala.js, native image) accepts the same programs and the
compiler ships no SMT solver.

The obligations are linear integer arithmetic with booleans (Presburger
arithmetic): `+`, `-`, multiplication by a constant, `div` and `mod` by a
constant (Bosatsu's rounding, built by `SmtExpr.bosatsuDiv` and
`bosatsuMod`), `ite`, comparisons and the boolean connectives, which is
decidable. `IntDecide`:
1. tries `SmtExpr.pathImplies` and `LinearBounds`, which prove the common
   goals quickly,
2. otherwise puts `PC and not goal` in negation normal form over linear
   constraints, with a fresh quotient and remainder for each `div` or `mod` and
   a fresh variable for each `ite`,
3. searches for integer values that make it true, splitting a disjunction
   only when the values found so far make it false, and deciding each
   conjunction of linear constraints exactly with the Omega test.

Interpretation:
1. no values: obligation proven,
2. values found: obligation failed, and the values are checked against
   `PC` and `goal` and shown in the error,
3. a term outside the fragment (a product of variables, division by a
   variable) is read as an unknown integer, which keeps proofs sound; values
   that only refute the goal because of that, or reaching the work limit,
   fail conservatively.

### Division by a variable
`a div b` and `a mod b` for a `b` that is not a constant are outside the
fragment, since `a == b * q + r` has a product of unknowns in it. They are
not read as plain unknowns, though: the quotient `q`, the remainder `r`
and the product `p` of `b` and `q` are three unknown integers with the
linear facts that hold of them. Where `b` is not zero:
1. `a == p + r` and `0 <= r <= |b| - 1`,
2. `p` is zero when `q` is, and otherwise at least as far from zero as `q`
   and `b` are. With `e = |b|` and `t` the quotient with the sign of `b`, so
   that `p == e * t`: `t >= 1` gives `p >= t + e - 1`, `t <= -1` gives
   `p <= t - e + 1`, and `t == 0` gives `p == 0`.

A quotient times its divisor is read as `p`, also through the `ite` on the
sign of the divisor that `bosatsuDiv` builds.

So these follow, in Bosatsu's rounding, and each is what some recursion
needs:
1. `0 <= mod_Int(a, b) < b` for `b > 0`, and `b < mod_Int(a, b) <= 0` for
   `b < 0`, which is Euclid's algorithm recursing on `b`,
2. `0 <= div(a, b) <= a` for `a >= 0` and `b >= 0`, and `div(a, b) < a` for
   `a > 0` and `b >= 2`, which is counting digits in a base,
3. `a == div(a, b) * b + mod_Int(a, b)` for every `b`, zero included, where
   `div(a, 0) == 0` and `mod_Int(a, 0) == a`.

These facts are not all there is to know about a product: `2 * div(a, b) <=
a` for `b >= 2` is true and does not follow from them.

The tests check `IntDecide` against z3 (through `scalawasiz3`, a test-only
dependency) in both directions, and replay the obligations the checker
produces for `test_workspace` (`core/src/test/resources/int_obligations`).
The facts about division by a variable are stated once in
`BosatsuDivModTest` and checked three ways: `IntDecide` proves them, z3
agrees, and they hold of what `PredefImpl` computes.

## Compiler Placement
1. Keep existing declaration-phase recursion checks for structural shape.
2. Run typed recursion termination checks after inference, when argument types and call targets are resolved.
3. In typed checking, dispatch strategy by recur-target type (`Int` in phase 1).

No parser changes are required for this issue.

## Error Reporting
When an `Int` obligation fails, report:
1. recursive call location,
2. failed obligation, `next_i >= 0` or `next_i < i`,
3. simplified path condition used,
4. values of the variables that make the path condition true and the
   obligation false, when there are some.

A step can fail `next_i >= 0` at values where it is closer to zero, which is
no reason to reject it: `up(i.add(1))` fails it at `i == -2`, where the call
is `up(-1)`. So when the decision procedure finds values at which
`|next_i| < |i|` fails, those are the values reported, with whichever of
the two obligations is false at them. One always is, since the two together
give `|next_i| < |i|`. For `up` that is `i + 1 < i` at `i == 1`. Without
such values, the first of the two that was not proved is reported.

## Future Direction: Enums (Not Phase 1)
We should keep moving toward one unified, type-directed notion of decrease.

A likely next step for enums:
1. `EnumOrdinal`: constructor declaration order defines base order.
2. Example: `enum Opt[a]: None, Some(v: a)` gives `None < Some(_)`.

Possible refinement after that:
1. For same constructor, compare payloads when payload types have applicable strategies.
2. Example direction: `Some(n) < Some(m)` when `n < m`.

These enum refinements are intentionally out of scope for phase 1, but this type-dispatch design leaves room for them without introducing new syntax.

## Test Plan
1. Parser regression: existing `recur` parsing unchanged; no `by int_decrease` syntax.
2. Positive typed recursion tests: accepted `Int` loops with provable decrease.
3. Negative typed recursion tests: reject non-decreasing or non-provable `Int` calls.
4. Structural recursion regression: existing ADT recursion behavior unchanged.
5. Decision procedure policy: reaching the work limit, or depending on terms
   outside linear integer arithmetic, remains a conservative error.
