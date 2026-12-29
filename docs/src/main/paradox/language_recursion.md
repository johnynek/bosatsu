# Loops and recursion

Start with a [comprehension](language_values.html#lists-and-list-comprehensions)
or a [fold](idiomatic_bosatsu.html#choose-a-fold-or-a-loop) for a list.
When you need to control the traversal, use a recursive `def`.
Bosatsu checks that each call makes progress toward a stopping point.

## Recursive functions

Use `loop` when the recursive call gives the result of its branch.
Here `tail` is smaller than `lst`. The accumulator `acc` counts the
items already visited, so the empty list case can return the answer
immediately.

```bosatsu
def len(lst):
  def loop(acc, lst):
    loop lst:
      case []: acc
      case [_, *tail]: loop(acc.add(1), tail)

  loop(0, lst)
```

Bosatsu compiles these tail calls into a loop that uses constant
stack space. Compare this shorter definition of the same function.

```bosatsu
def len(lst):
  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
```

Each call has to wait for `len(tail)` before it can add one.
`recur` allows that extra work. The list still gets shorter on each
call, but a long list can exhaust the stack.

Generally reserve direct non-tail recursion for depths at most
logarithmic in the size of one argument, as with a balanced tree.
For deeper traversals, try [`Bosatsu/Eval` for pure code](recursion.html#defer-pure-recursion)
or [`Prog` for effects](recursion.html#sequence-effects).
If there is no recursive call, use [`match`](language_patterns.html).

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

`recur` can also follow delayed values. If a branch binds `th: () -> T` or
`l: Lazy[T]`, then `th()` and `get_Lazy(l)` are treated like smaller children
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

The compiler checks that a pure function produces a value for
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
