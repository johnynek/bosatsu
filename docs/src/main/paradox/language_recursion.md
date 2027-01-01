# Loops and recursion

Look for `loop` or `recur` in a `def`. **If neither appears for that
definition, it can't call itself.** You don't have to search the
branches for the function's name. A nested `def` makes its own choice.

| What you see | What you know in a strictly checked definition |
|---|---|
| Neither keyword | The function can branch with `match`, call other functions or use a fold. It has no self-calls. |
| `loop xs:` | Every self-call is in tail position. The compiler turns those calls into a constant-stack loop. |
| `recur xs:` | At least one self-call is outside tail position. Check how much work can wait on the stack. |

Both forms name the argument the compiler checks for progress.
The stack guarantee covers the self-calls. For example,
[`foldl_List`](generated/core_alpha/Bosatsu/Predef.html#value-foldl-list)
uses constant stack space to traverse the list. The function you
pass to it has its own stack cost.

## Recursive functions

For a list, start with a [comprehension](language_values.html#lists-and-list-comprehensions)
or a [fold](idiomatic_bosatsu.html#choose-a-fold-or-a-loop).
To see how a loop works, count the items yourself.

```bosatsu
def len(lst):
  def count(remaining, acc):
    loop remaining:
      case []: acc
      case [_, *tail]: count(tail, acc.add(1))

  count(lst, 0)
```

`len` calls `count` once. Only `count` calls itself. It adds one
**before** the call, so its branch can return the result directly.
This is [tail position](glossary.html#patterns-and-recursion).
Now put the addition **after** the call.

```bosatsu
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
```

Both versions terminate because `tail` is shorter. In the second,
`len([7, 8])` leaves two additions waiting when it reaches `[]`.
A long list can exhaust the stack. For deeper traversals see
[stack space and termination](recursion.html#stack-space-and-termination).

The compiler checks the choice **in both directions**. A non-tail
self-call under `loop` is always an error. If all the calls under
`recur` are tail calls, the default check requires `loop`. If you
remove the last self-call, it asks for `match`.

[`--warn` and `--lax`](cli.html#check-test-and-inspect) can postpone
the last two diagnostics. They can't allow unmarked recursion, a
non-tail self-call under `loop`, an incomplete match or a failure to prove
termination. [Try changing just the keyword](already_functional.html#show-what-gets-smaller)
and compare the result with Scala's `@tailrec`.

## Counting down

An `if` branch can supply the facts needed to check a loop.
Here `i` is positive in the recursive branch, so subtracting one
gives a smaller, non-negative integer.

```bosatsu
def count_down(i: Int) -> Int:
  loop i:
    if cmp_Int(i, 0) matches GT: count_down(i.sub(1))
    else: i
```

The next integer can even come from a function you pass in.
Check the result before calling the loop again. In this example
a non-positive result or one that fails to decrease ends the loop.

```bosatsu
def int_loop(int_v: Int, state: a, fn: (Int, a) -> (Int, a)) -> a:
  loop int_v:
    if cmp_Int(int_v, 0) matches GT:
      (next_i, next_state) = fn(int_v, state)
      if cmp_Int(next_i, 0) matches GT:
        if cmp_Int(next_i, int_v) matches LT:
          int_loop(next_i, next_state, fn)
        else:
          next_state
      else:
        next_state
    else:
      state
```

## Getting closer to zero

What the checker needs of an `Int` is that the next value is closer to
zero than the current one. Counting down to zero is the usual case, and a
loop can also step toward zero from below:

```bosatsu
def count_up(i: Int, acc: Int) -> Int:
  loop i:
    if cmp_Int(i, 0) matches LT: count_up(i.add(1), acc.add(1))
    else: acc
```

A remainder or a quotient can be the next integer too, also when the
divisor is not a constant. `mod_Int(a, b)` is closer to zero than `b` is,
unless `b` is zero: it is at least 0 and less than `b` for a positive `b`,
and at most 0 and more than `b` for a negative one. That is all Euclid's
algorithm needs, and it is how `gcd_Int` is written in `Bosatsu/Predef`:

```bosatsu
def gcd(a: Int, b: Int) -> Int:
  loop b:
    case 0: a
    case _: gcd(b, mod_Int(a, b))
```

Likewise `div(n, base)` is between 0 and `n` when neither is negative, and
less than `n` when `n` is positive and `base` is at least 2. The checker
also knows that `div(a, b).mul(b).add(mod_Int(a, b))` is `a`, for every `b`.

## Counting with Int64

An `Int64` has a finite range. A loop can count up or down, in signed
order or in unsigned order. Bosatsu looks for one order per target that
works across all recursive calls. For multiple targets, the first one
that changes must make progress in its order.

```bosatsu
from Bosatsu/Num/Int64 import Int64, add_Int64, cmp_Int64

def count_up(i: Int64, limit: Int64) -> Int64:
  loop i:
    if cmp_Int64(i, limit) matches LT: count_up(add_Int64(i, 1i64), limit)
    else: i
```

Here `i < limit` guarantees that adding one cannot wrap past the signed
maximum. The checker accounts for wrapping at every step. It understands
`cmp_Int64`, `eq_Int64`, literal patterns, addition and subtraction,
multiplication and division by constants, and constant shifts. An
unknown step can still be checked by comparing its result before the call.

In unsigned order the bit patterns run from `0i64` to
`0xffff_ffff_ffff_ffffi64`. Shifting a nonzero word right with
`shift_right_unsigned_Int64(bits, 7i64)` makes it smaller in that order,
even when its signed value was negative. Termination alone gives no
practical time bound. Subtracting one until zero from `-1i64` takes
2^64 − 1 steps.

## Other ways to show progress

### Delayed values

Both `loop` and `recur` can follow delayed values. If a branch binds
`th: () -> T` or `l: Lazy[T]`, then `th()` and `get_Lazy(l)` are smaller children
of the current value. Those facts compose through `let` bindings and nested
`match` destructuring.

```bosatsu
enum Stream[a]:
  End
  More(next: () -> Stream[a])

def consume(s: Stream[a]) -> Stream[a]:
  loop s:
    case End:
      End
    case More(th):
      next = th()
      consume(next)
```

A [function field](recursion.html#function-fields) can also compute a
child from an input. For example, when a `Tree` branch has a field
`child: Int -> Tree`, both `child(0)` and `child(1)` are smaller trees.

### Callbacks

A recursive call can also be made from a callback. A function that is
polymorphic in its element type, such as `foldl_List` or a fold you write
yourself, can only hand its callback the elements it was given, so
`children.foldl_List(0, (n, c) -> n.add(size(c)))` is accepted when `children`
is a part of the value being recurred on. See
[Recursion in Bosatsu](recursion.html#recursion-through-callbacks) for the rule, and for local defs and
same-package helpers.

### Multiple arguments

In `recur (a, b, ...)` the first target that changes must get smaller.
Earlier targets must stay equal. In the last branch here, the inner
call decreases `m`. The outer call decreases `n`, so its second
argument can grow.

```bosatsu
def ack(n: Nat, m: Nat) -> Nat:
  recur (n, m):
    case (Zero, _): Succ(m)
    case (Succ(n_prev), Zero): ack(n_prev, Succ(Zero))
    case (Succ(n_prev), Succ(m_prev)): ack(n_prev, ack(n, m_prev))
```

This Ackermann example illustrates the rule. Even small inputs
can require a very deep stack. [Recursion in Bosatsu](recursion.html)
covers more examples, including explicit fuel (a decreasing `Nat`),
divide and conquer, strings and trees.

## Note on totality

The compiler checks that a function produces a value for
every input of its type. This rules out using an infinite loop to
satisfy an impossible return type. It puts no practical upper bound
on running time.

Suppose `fn` returns `Left(next)` to request another step and
`Right(result)` when it finishes. A function that limits the
number of attempts could have this signature.

```bosatsu
def repeat(n: Int, fn: a -> Either[a, b]) -> (a -> Either[a, b])
```

After `n` attempts, `repeat` can return the remaining work as
`Left`. The result of `repeat(1000, fn)` has the same type as `fn`,
so `repeat(1000, repeat(1000, fn))` can try a million steps.
Keep nesting and the bound grows exponentially. A terminating
computation can still exhaust time, memory or stack space.
[Running a program](language_testing.html#purity-effects-and-prog)
can also wait indefinitely for input.
