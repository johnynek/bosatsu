# Recursion in Bosatsu
When you read a recursive function, ask two questions. **What makes
it stop? What has to wait for the answer?** In `loop xs:` and
`recur xs:`, `xs` tells you where to look for progress. The keyword
tells you whether the compiler guarantees constant stack space for
the self-calls. Without either form, the function can't call itself.

[Loops and recursion](language_recursion.html) explains the checks.
This page shows how to satisfy them using the shape of your data,
a count, or an explicit step budget called *fuel*.

## Stack space and termination

The compiler checks that recursive calls make progress. A terminating
function can still run out of stack space. Ask how many calls can be
waiting for a result **at the same time**.

- Use `loop` when each self-call is the last thing its branch does.
  Bosatsu compiles those calls into a loop that uses constant stack space.
- Generally use direct non-tail `recur` only when the maximum depth is
  at most logarithmic in the size of one argument. A balanced tree with
  `n` nodes has depth `O(log n)`, even if you visit every node.
- A list or a tree with one child per node can have depth `n`. Try a
  fold or a `loop` with an accumulator first. A decreasing counter
  proves termination but can still allow `n` pending calls.

### Defer pure recursion

If you need the result of a deep recursive call before you can finish
the current step, [`Bosatsu/Eval`](generated/core_alpha/Bosatsu/Eval.html)
can store the pending work on the heap. Here is the
[checkout sum](already_functional.html#show-what-gets-smaller) written
that way in a project with the core library.

```bosatsu
package Shop/DeferredSum

from Bosatsu/Eval import Eval, defer, done, eval, map

def sum_later(xs: List[Int]) -> Eval[Int]:
  recur xs:
    case []: done(0)
    case [x, *rest]:
      defer(() -> sum_later(rest)).map(n -> add(x, n))

bill = eval(sum_later([17, 8]))
```

`defer` delays the recursive call itself. `map` records what to do with
the result. Call `eval` once on the outside to get `25`. Calling
`sum_later(rest)` eagerly would still build up the call stack.

This version uses constant call stack space but stores one pending
addition per element on the heap. A `loop` is simpler for a sum.
For a case where deferral helps, see how
[`json_node_count_eval`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/Json.bosatsu)
counts nodes in deeply nested JSON.

### Sequence effects

For an effectful program, use [`recursive`](generated/core_alpha/Bosatsu/Prog.html#value-recursive)
from `Bosatsu/Prog`. It gives you a function that describes the next step.
For example,
[`read_all_stdin`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/Bosatsu/IO/Std.bosatsu)
uses `await` to handle each read. At end of input it returns the text.
Otherwise it requests the next chunk. The runtime executes these steps
without nesting a call per chunk. The program can still wait indefinitely
for input.

## Terms Used In This Page
Papers in the references use a few terms repeatedly. Here is what they mean in
plain language:

1. Structural recursion (well-founded recursion):
   each recursive call is on a strictly smaller argument under a well-founded
   order (for example, list tail, tree child, predecessor `Nat`).

1. Fuel pattern (step-indexed style):
   add an explicit counter/fuel argument, decrement it on each recursive call,
   and stop when fuel reaches zero.

1. Accessibility predicate / domain predicate:
   a predicate describing inputs on which a recursive function terminates.

1. Bove-Capretta method:
   define a recursive function by structural recursion on evidence that the
   input is in the domain predicate; then separately prove totality by proving
   the domain predicate for all inputs of interest.

Bosatsu source code usually does not pass explicit proof terms. Instead, the
same idea appears operationally as carrying explicit bounds/companion values
(`Nat` sizes, depths, budgets) that witness termination.

## The `recur` Form
Recursion is expressed through `recur`, which is a restricted `match`:

```bosatsu
def len(lst: List[a]) -> Int:
  recur lst:
    case []: 0
    case [_, *tail]: len(tail).add(1)
```

This `len` example illustrates the termination rule. It uses linear
stack space, so use an accumulator and `loop` for long lists.
[Strict checking](language_recursion.html#recursive-functions) rejects
`recur` if every self-call is in tail position or if there are no
self-calls.

At a high level:

1. `recur` matches a parameter name, or a tuple of parameter names, of the
   nearest enclosing `def`.

1. With a single target (`recur x`), recursive calls are allowed only when the
   call argument for `x` is structurally smaller.

1. For ADT targets, Bosatsu also accepts constructor-rank decreases in a
   branch that proves the current constructor.
   A recursive call can pass an earlier constructor in source order
   (for example `Some(_) -> None`, `Even(prev) -> Odd(prev)`), including
   zero-argument constructors.
   Every field whose value could hand out a value of the target type must
   get a value already proven smaller in the branch. That is a field whose
   type has `T` at an output position: the target type itself
   (`Fi == T`), `T` at other type arguments (`T[List[a]]`, or an
   existential `T[b]`), a type that can hand one out (`List[T]`, or a type
   declared after `T` with such a field), or a function that returns one or
   passes one to a callback (`() -> T`, `(T -> Int) -> Int`). So
   `B(xs) -> A(xs)` with `xs: List[T]` bound by the pattern is accepted,
   but `B(x) -> A([B(x)])` is not: the list is new, and so is its element.
   A constructor nested inside a field is checked the same way, at that field's
   type: with `D(y: T[T[Int]])`, the `E(t)` in `D(E(t))` is a `T[T[Int]]` whose
   field holds a `T[Int]`. If that type mentions a type variable that a sibling
   field can hand back as a `T` (see below), the constructor is checked at its
   own type instead, which is conservative for the rest of the field's type. One
   bound by `let` or matched on is checked at its own type. That is conservative
   when it is then passed to the recursive call under polymorphic recursion, as
   in `u = E(t); g(u)` with `def g(t: T[a])`. Other fields can take any value,
   since the `def` can never read a target value out of them. These include a
   function that only takes a `T` (`T -> Int`, or a type whose fields only take
   one), and a type whose constructors the package can't name. A field of
   abstract type (`b`, `List[b]`, `() -> b`) can also take any value unless
   a field of the same constructor takes `b` as input and can output a `T`,
   directly or through another such variable. This applies both to constructor
   existentials and to variables of the `def` that polymorphic recursion can
   instantiate with the target type. In `D[b](x: b, f: (b, T -> Int) -> Int)`,
   `f` can hand `x` to a callback as a `T`. In `Step[b](x: b, out: b -> T)`,
   `out(x)` can return it directly. In `Step[b](x: b, k: b -> Int)` neither
   path exists.

1. Forcing a thunk gives a smaller value: `th()` (canonical `th(())`) when
   `th: () -> T` is already known equal to or smaller than the current
   recur-target component.
   This composes through intermediate `let` bindings and nested `match`
   destructuring, so a recursive call can use fields extracted from the forced
   result. It also applies when `T` changes through polymorphic recursion (for
   example `FreeF[a] -> FreeF[b]`).

1. Calling a [function field](#function-fields) that returns the recursive
   type can also select a smaller child.

1. A function that is polymorphic in a type `a` can only hand out the `a`
   values it was handed. So when a value that is the recur target or a part
   of it is passed to such a function, the `a` values it passes to a callback,
   or returns, are smaller. This covers `foldl_List`, `map_List`, `get_Lazy`
   and a fold a package writes for itself, with no list of trusted names. See
   [Recursion through callbacks](#recursion-through-callbacks).

1. A `def` written inside a recur branch keeps what the branch knows about the
   names it captures, so it can call the enclosing `def`. See
   [Local defs in a recur branch](#local-defs-in-a-recur-branch).

1. With a tuple target (`recur (x0, x1, ..., xk)`), recursive calls must be
   lexicographically smaller in that target order.

   1. Compare call arguments at target positions left-to-right.
   1. The first position that differs must be structurally smaller.
   1. All earlier target positions must be equal.
   1. If a position becomes unrelated/non-decreasing before any smaller
      position appears, the call is rejected.

1. These value-level restrictions are only part of totality. Bosatsu also
   restricts recursive types to covariant positions (issue #104:
   https://github.com/johnynek/bosatsu/issues/104), so type-level recursion is
   also constrained to preserve totality.

Recursion validation runs after typechecking on typed IR, and before typed
normalization/rewrite phases. This keeps recursion diagnostics anchored to
source tags while preserving a clear trust boundary before optimization.

Tuple targets are useful for nested-recursive definitions where one argument is
allowed to reset or increase only after an earlier argument decreases.

### Delayed Values
The checker treats forcing a thunk as exposing a strictly smaller child value.
This lets structural recursion continue through delayed nodes without manually
reshaping the data first.

```bosatsu
enum Stream[a]:
  End
  More(next: () -> Stream[a])

def consume(s: Stream[a]) -> Stream[a]:
  loop s:
    case End:
      End
    case More(th):
      match th():
        case End:
          End
        case More(next):
          consume(next())
```

The projection can be bound in a `let`, matched immediately, or destructured
further before the recursive call.

`Lazy[T]` and `Eval[T]` values work the same way, through the callback rule
below: `get_Lazy: forall a. Lazy[a] -> a` can only return the value inside the
`Lazy` it was given, so `get_Lazy(l)` is smaller when `l` is the target or a
part of it. Any function with such a type does the same. A function written
for one type, `Lazy[Tree] -> Tree`, does not: its type does not say where the
tree it returns came from.

`Lazy` and `Eval` here are the types of the core library's `Bosatsu/Lazy` and
`Bosatsu/Eval`. Their declarations do not show the checker that a value taken
out of one is a part of it, so it knows these two types by name. The compiler
rejects a package with one of these names that declares the type differently
from the core library.

### Function Fields

A field of type `Int -> Tree` can compute a different child for each
integer. The checker accepts any input to that field, including one
computed during traversal.

```bosatsu
enum Tree:
  Leaf(value: Int)
  Branch(child: Int -> Tree)

def read(t: Tree, i: Int) -> Int:
  loop t:
    case Leaf(n): n
    case Branch(child): read(child(i), i.add(1))
```

The field must be a direct field of the matched target, declared as a
unary function returning the same type constructor, possibly at different
type arguments. Any input works when its declared type is closed and
doesn't mention the recursive type.

If the input type is a type variable, supply a field of that variable
from the same target. Here each `More` can choose its own input type.

```bosatsu
enum Foo:
  Done(result: Int)
  More[x](foo: x, fn: x -> Foo)

def run(t: Foo) -> Int:
  loop t:
    case Done(n): n
    case More(x, fn): run(fn(x))
```

You can give the fields or the result local names. A field such as
`forall a. a -> a` gets no such rule. Calling it on the parent could
return that very parent.

### Recursion Through Callbacks
Recursive data often holds its children in a container, and the natural code
passes the recursive call to a fold or a map:

```bosatsu
enum Tree:
  Leaf
  Branch(children: List[Tree])

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      children.foldl_List(1, (n, c) -> n.add(count(c)))
```

`count(c)` is accepted because of the type of the fold:
`foldl_List: forall a, b. (List[a], b, (b, a) -> b) -> b`. A function of that
type knows nothing about `a`. It can't make an `a`, so every `a` it passes to
the callback came out of the list it was given. `children` is a part of `t`,
so its elements are too, and `c` is smaller than `t`.

The rule reads only the type, so it applies to any function, not a fixed list
of library functions. A fold written in the same package, a function imported
from another package, or a function passed in at a polymorphic type all work:

```bosatsu
def my_fold[a, b](xs: List[a], init: b, fn: (b, a) -> b) -> b:
  def loop(xs, acc):
    loop xs:
      case []: acc
      case [h, *t]: loop(t, fn(acc, h))
  loop(xs, init)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      my_fold(children, 1, (n, c) -> n.add(count(c)))
```

For a call `f(args)` with `f: forall a. (A1, ..., An) -> R`, the rule applies
to `a` when both of these hold:

1. Every argument whose type mentions `a` is the recur target or a part of it,
   and its type holds `a` only as content: under type constructors whose
   values really contain it (`List[a]`, `Option[a]`, `(String, a)`, a
   user-defined `enum` with a covariant parameter), or as the result of a
   thunk, `Lazy` or `Eval`. An argument whose type is `a` itself must be a
   strict part of the target, not the target.

1. The caller supplies no `a` any other way. A callback that returns an `a`
   (`a -> a`), a function argument that produces one and is not a thunk
   (`Int -> a`), or an `a` under a type variable (`f[a]`) could each hand the
   function a value that is not a part of the target, so the rule does not
   apply.

Then the parameters of type `a` of lambdas passed to `f` are smaller than the
target, and so is the result when `R` is `a`. A parameter of another type gets
nothing: in `foldl_List` the accumulator has type `b`, and may hold anything.

The function must be parametric in the element. For a function written for
one type, such as `(List[Tree], Tree -> Int) -> Int`, the type says nothing
about which trees the callback is given. Those are covered, inside one
package, by [helpers in the same package](#helpers-in-the-same-package).

When the function itself comes from the recur target, the checker also
looks at what the caller can pass in. For example, a field of `T[a]` with
type `(a, T[b] -> Int) -> Int` could simply pass its first argument to the
callback if a polymorphic recursive call chose `a = T[b]`. The checker
therefore gives the callback no automatic decrease if the caller can
supply that `a` through a separate parameter of the recursive definition
or through a function it returns. The function need not take an `a`
itself: a field such as `pack: a -> c` could turn the caller's value into
the `c` that a field of type `(c, T[b] -> Int) -> Int` takes. So once the
caller can supply any type variable of the target separately, a call that
passes such a function a value of an abstract type gets no automatic
decrease. The one exception is a type parameter of the recursive
definition, or of a definition around it, that the target's type does not
mention. An accumulator of type `b` in a fold over `T[a]` is an example:
nothing reachable from the target can know what `b` stands for.

### Local Defs In A Recur Branch
A `def` written inside a recur branch runs with the values that were in scope
where it was written. What the branch knows about those values still holds
when the `def` runs, so it can call the enclosing `def` on them:

```bosatsu
def depth(t: Tree) -> Int:
  recur t:
    case Leaf: 0
    case Branch([]): 1
    case Branch([first, *_]):
      def go(n): depth(first).add(n)
      go(1)
```

A parameter of the local `def` is a new name, and nothing is known about it
when the `def` is read alone. But a local `def` that is only ever called (not
stored, returned or passed to another function) is called only where the
checker can see. If every call passes a part of the target for a parameter,
that parameter is a part of the target in the body. This is what a work loop
over the children needs:

```bosatsu
def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children):
      def go(items, acc):
        loop items:
          case []: acc
          case [h, *rest]: go(rest, acc.add(count(h)))
      go(children, 1)
```

Every call of `go` passes a part of `t` as `items`: `children` from outside,
and `rest` from inside. So `h` is a part of `t`, and `count(h)` is accepted.
The checker starts with facts from the calls in the surrounding scope. It
keeps the facts that also hold at every self call of the local `def`.

### Helpers In The Same Package
The callback check in this section was added after the 0.0.71 release.

A helper written for one type has nothing in its type for the callback rule
to read. Inside one package the checker reads the helper's body instead:

```bosatsu
def sum_over(items: List[Tree], acc: Int, fn: Tree -> Int) -> Int:
  loop items:
    case []: acc
    case [h, *t]: sum_over(t, acc.add(fn(h)), fn)

def count(t: Tree) -> Int:
  recur t:
    case Leaf: 1
    case Branch(children): sum_over(children, 1, c -> count(c))
```

The accumulator starts at `1` for the branch itself. The loop visits
siblings in constant stack space. Counting a child still adds a stack
frame, so use this version for shallow or balanced trees.

While `sum_over` is checked, the checker records what `fn` is applied to. Here
it is only ever applied to parts of `items`. A later `def` in the package that
calls `sum_over` with a part of its recur target can then treat the callback's
parameter as smaller, as if `sum_over` had been polymorphic.

A helper gets such a summary for a callback parameter when:

1. It is a top-level `def` with one parameter group, checked before the `def`
   that uses it.
1. The callback parameter has a function type, is never rebound, and is used
   only by calling it, or by passing it on unchanged in a recursive call of
   the helper. A callback that is stored, returned or passed to another
   function could be applied to anything.
1. Every value the callback is applied to is the source parameter or a part
   of it, and a recursive call of the helper passes the source parameter or a
   part of it on.

If the helper applies the callback to its argument itself (`fn(x)` rather
than `fn(part_of_x)`), the caller must pass a strict part of its target.

These summaries are not part of a package's interface. Another package that
imports the helper sees only its type, so across packages a helper needs a
polymorphic type for the callback rule to apply. Changing a helper's body can
therefore only affect the recursion check of its own package.

## The `loop` Form
`loop` has the same termination checks as `recur`, and adds one extra
requirement: every recursive self-call must be in tail position.

The compiler turns those self-calls into a loop that uses constant
stack space. If a recursive call is not in tail position, compilation fails.

```bosatsu
def size1(list, acc):
  loop list:
    case []: acc
    case [_, *t]: size1(t, Succ(acc))
```

## Pattern 1: Structural Recursion On Lists
Building the result after the recursive call leaves work on the stack.
Compare the following definition with the accumulator in Pattern 2.

In terminology above, this is structural/well-founded recursion where list
shape gives the decreasing measure for free.

Simple example:

```bosatsu
def size(list: List[a]) -> Nat:
  recur list:
    case []: Zero
    case [_, *tail]: Succ(size(tail))
```

## Pattern 2: Tail Recursion With Accumulators
The list shrinks just as in Pattern 1. Updating the accumulator before
the recursive call lets `loop` traverse the list in constant stack space.

```bosatsu
def size1(list, acc):
  loop list:
    case []: acc
    case [_, *t]: size1(t, Succ(acc))
```

For more examples, see `zip_List` in `List.bosatsu` and
`to_Int`, `mul2` and `add` in `Nat.bosatsu`.

## Pattern 3: Structural Recursion On Trees
Recur on tree subtrees (`left`, `right`) instead of list tails.

This style is especially useful when the tree-like structure is kept balanced.
In that case, recursive depth is logarithmic in input size (`O(log n)`), so deep
recursion risk is much lower. Many balanced tree-shaped data structures can use
this pattern.

This is again structural/well-founded recursion, with the tree structure
supplying the decrease relation.

From `Predef` (the balanced tree behind `Dict` and `Set`):

```bosatsu
def fold_right_Tree(t: Tree[a], right_v: b, fn: (a, b) -> b) -> b:
  recur t:
    case Empty: right_v
    case Branch { key, left, right, ... }:
      v1 = fold_right_Tree(right, right_v, fn)
      v2 = fn(key, v1)
      fold_right_Tree(left, v2, fn)
```

Here the call on `right` has to return before we can apply `fn`.
The call on `left` is in tail position. **One non-tail call is enough
to require `recur`**, even when other branches or calls are tail calls.

See also `fold_Tree` in `TreeList.bosatsu`.

## Pattern 4: Fuel / Step-Indexed Recursion On `Nat`
The fuel pattern means one function input is designated as "fuel" and consumed
as recursion proceeds. A `Nat` is the most direct fuel: recurse on it, and
decrement (`Succ(prev) -> prev`) each step until `Zero`.

This is equivalent to placing an explicit upper bound on how many recursive
calls can happen.

When recursion is not naturally "one structural child", introduce a decreasing
`Nat` budget (fuel). Often this bound is computed from the real inputs. If the
bound computation is the same asymptotic order as the main algorithm, overall
runtime complexity is unchanged in `O(...)` terms (though constants may grow).

In the Bosatsu implementation, `Nat` used in this style is runtime-optimized to
an integer-like counter representation rather than a linked unary structure. In
practice, that means these loops compile down to counter-style code without
per-step allocation, so this pattern is usually fast enough not to dominate
runtime.

Bosatsu is aiming for very fast, practically usable performance, but it is not
trying to beat C or Rust on raw speed. The non-negotiable design goal is a sound
type system you can trust, so libraries can be composed fearlessly.

Seen this way, earlier structural recursion examples can be read as implicit
fuel patterns too: in list recursion the list value is fuel, and in tree
recursion the current subtree is fuel.

In the literature this is also called step-indexed (or petrol-driven)
evaluation.

From `BinNat.bosatsu`:

```bosatsu
def fib(b: BinNat) -> BinNat:
  def loop(n: Nat, cur: BinNat, next: BinNat) -> BinNat:
    loop n:
      case NatZero: cur
      case NatSucc(n):
        sum = add_BinNat(cur, next)
        loop(n, next, sum)
  one = Odd(Zero)
  loop(to_Nat(b), one, one)
```

Other examples:

1. `recur_max` in `Parser.bosatsu` (bounded parse steps).
1. `rand_Queue_depth` and `geometric` in `Queue.bosatsu` and `Rand.bosatsu`.

## Pattern 5: Compute A Size, Then Recur On That Size
In [`Bosatsu/List`](https://github.com/johnynek/bosatsu/blob/main/test_workspace/List.bosatsu),
`sort_List` measures the input once. Its helper `run(rest, n)` sorts the
first `n` elements and returns the sorted list and the unconsumed tail.
Read `run` first. Each recursive call handles about half as many elements,
so the stack depth is logarithmic even for an already sorted input.

```bosatsu
def sort_List[a](xs: List[a], cmp: (a, a) -> Comparison) -> List[a]:
  def merge(left: List[a], right: List[a], rev: List[a]) -> List[a]:
    loop (left, right):
      case ([], _): reverse_concat_List(rev, right)
      case (_, []): reverse_concat_List(rev, left)
      case ([x, *xt], [y, *yt]):
        if cmp(x, y) matches GT: merge(left, yt, [y, *rev])
        else: merge(xt, right, [x, *rev])

  def run(rest: List[a], n: Int) -> (List[a], List[a]):
    recur n:
      if cmp_Int(n, 1) matches GT:
        half = n.div(2)
        (left, mid) = run(rest, half)
        (right, tail) = run(mid, n.sub(half))
        (merge(left, right, []), tail)
      else:
        match rest:
          case []: ([], [])
          case [h, *tail]: ([h], tail)
  (sorted, _) = run(xs, length_List(xs))
  sorted

result = sort_List([3, 1, 2], cmp_Int)
```

For `[3, 1, 2]` the first call sorts one item, `[3]`, and the second
sorts the remaining two, `[1, 2]`. The `merge` loop combines them into
`[1, 2, 3]` in constant stack space.

## Pattern 6: Convert One Measure To Another
Sometimes the data is not directly convenient for recursion checking, so convert
to a `Nat` bound and recurse on that.

From `BinNat.bosatsu`:

```bosatsu
def fold_left_BinNat(fn: (a, BinNat) -> a, init: a, cnt: BinNat) -> a:
  def loop(init: a, cnt: BinNat, cnt_Nat: Nat) -> a:
    loop cnt_Nat:
      case NatZero: init
      case NatSucc(prev_nat):
        cnt = prev(cnt)
        init = fn(init, cnt)
        loop(init, cnt, prev_nat)
  loop(init, cnt, to_Nat(cnt))
```

## Pattern 7: Recur Directly On `String`
Bosatsu string patterns can expose the next char plus tail, so parsing-like
loops can recurse structurally on the tail string.

`length_String` is already available in `Bosatsu/Predef`, so call it directly:

```bosatsu
len = length_String(input)
```

For a long input, collect the matches in reverse order and reverse the
list once at the end. This keeps the self-call in tail position.

```bosatsu
def get_foos(s: String) -> List[String]:
  def collect(text, found):
    loop text:
      case "${_}foo: (${foo})${rest}": collect(rest, [foo, *found])
      else: reverse_List(found)
  collect(s, [])
```

## Pattern 8: String Parsing With Length-Derived Fuel
If direct string recursion is awkward, you can compute a string length, convert
to `Nat`, and recurse on that `Nat` as the parse budget.

Sketch:

1. `len = to_Nat(length_String(input))`
1. `loop(len, input)` with `loop len`
1. consume string as you go, and always recurse with the predecessor fuel

This is the same fuel pattern as Pattern 4, but with a string-derived bound.

## Pattern 9: Lexicographic Tuple Recursion (Ackermann)
`Ackermann.bosatsu` now uses direct tuple `recur` with lexicographic decrease:

```bosatsu
def ack(n: Nat, m: Nat) -> Nat:
  recur (n, m):
    case (Zero, _): Succ(m)
    case (Succ(n_prev), Zero): ack(n_prev, Succ(Zero))
    case (Succ(n_prev), Succ(m_prev)): ack(n_prev, ack(n, m_prev))
```

Why this is accepted:

1. `ack(n_prev, Succ(Zero))` is valid because the first target (`n`) decreases.
   The second target may increase/reset once an earlier target has decreased.

1. `ack(n, m_prev)` is valid because `n` is equal and `m` decreases.
1. `ack(n_prev, ack(n, m_prev))` is valid because:
   1. the outer call decreases `n`;
   1. the nested call `ack(n, m_prev)` is itself lexicographically smaller
      (`n` equal, `m` smaller).

This lets us write Ackermann directly without the old higher-order encoding.

This is related to the nested-recursion discussion in Bove-Capretta-style
presentations: each nested layer needs its own decreasing argument/evidence.

## Pattern 10: Random Choice / Divide Patterns With Explicit Size Fuel
`Rand.bosatsu` function `one_of` computes `len(items)` as a `BinNat`, then
recurses on that size while splitting the list. This is the same termination
proof idea as sorting: derive a bound, decrease it, recurse.

## Int Loops
Bosatsu supports direct recursion on `Int` when the checker can prove the next
recursive argument is closer to zero on the recursive path. Being non-negative
and strictly smaller is the usual way, and a step toward zero from below also
counts. A helper like `int_loop` can be implemented in Bosatsu using these checks.
In a tuple target such as `recur (n, xs)`, only the target that decreases needs
this: an `Int` passed unchanged ahead of it, as in `f(n, tail)`, may be any
value.

## Relation To Fuel And Bove-Capretta
The design request for this page is tracked at
https://github.com/johnynek/bosatsu/issues/410.

How that maps to Bosatsu practice:

1. Fuel pattern: add a decreasing counter, return `None` or fallback on
   exhaustion (`Parser.recur_max`, `BinNat.fib`).

1. Domain/companion pattern (Bove-Capretta spirit): build a companion structure
   that justifies recursive calls (`sort_List` with `length_List`, `Rand.one_of` with
   list length).

1. Bosatsu keeps these ideas at the program level (data and recursion shape)
   instead of requiring explicit accessibility/domain proof terms in source
   code.

## Choosing A Pattern
1. If the recursive call is on an obvious subvalue, use structural recursion.
1. If not, compute a bound and recurse on that fuel (`Nat` is usually easiest).
1. If progress depends on multiple arguments, use `loop (a, b, ...)` or
   `recur (a, b, ...)` and check lexicographic decrease in that order.
1. Use `loop` for tail recursion. Check the [maximum stack depth](#stack-space-and-termination)
   before choosing direct non-tail `recur`.
1. Use `match` for non-recursive branching instead of `recur` or `loop`.

1. For parsing-like string scans, either recurse on string tail directly or use
   length-derived fuel.

## References
1. Ana Bove and Venanzio Capretta, "Modelling general recursion in type
   theory" (MSCS, 2005): https://people.cs.nott.ac.uk/pszvc/publications/General_Recursion_MSCS_2005.pdf

1. Ana Bove, "General Recursion in Type Theory" (TYPES 2002):
   https://doi.org/10.1007/3-540-39185-1_3

1. Venanzio Capretta, "General Recursion via Coinductive Types" (LMCS, 2005):
   https://lmcs.episciences.org/2265

1. Conor McBride, "Turing-Completeness Totally Free" (2015):
   https://personal.cis.strath.ac.uk/conor.mcbride/TotallyFree.pdf

1. Casper Bach Poulsen, Arjen Rouvoet, Andrew Tolmach, Robbert Krebbers, and
   Eelco Visser, "Intrinsically-Typed Definitional Interpreters for Imperative
   Languages" (POPL, 2018): https://casperbp.net/store/intrinsicallytyped.pdf

1. Background on well-founded/domain-style termination arguments:
   https://en.wikipedia.org/wiki/Well-founded_relation

1. Project issue for this docs task:
   https://github.com/johnynek/bosatsu/issues/410

1. Related Bosatsu implementation discussion:
   https://github.com/johnynek/bosatsu/pull/406
