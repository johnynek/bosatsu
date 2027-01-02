# Advanced types

Start with [type parameters on data](language_data.html#type-parameters)
if you are defining your first generic struct. This chapter covers how
to read a function signature, constrain type parameters and hide a type
inside a constructor.

## Function types

Type variables begin with a lowercase letter. A function type records
[how many arguments the function takes](language_functions.html#functions).
Write `a -> b` for `Fn1`, `(a, b) -> c` for `Fn2` and `(a, b, c) -> d`
for `Fn3`.

To write a function that takes a tuple as its single argument, use an extra
layer of parentheses in both values and types.

```bosatsu
# Fn1 taking a tuple
add_tuple: ((Int, Int)) -> Int = ((x, y)) -> add(x, y)
```

The caller of a universally quantified function chooses the type.
For example, a function of type `forall a. a -> List[a]` must work
for every `a`. A caller could pass an `Int` and get a `List[Int]`,
or pass a `String` and get a `List[String]`.

Now consider `cast: forall a, b. a -> b`. The caller could pass an
`Int` and demand a value of a private type whose constructors you
can't access. Returning the input would require `a` and `b` to be
the same type. A type annotation can't make that true. Since a
[total function](language_recursion.html#note-on-totality) must
return, there's no implementation in Bosatsu.

You can still convert between specific types. For example,
[`string_to_Int`](generated/core_alpha/Bosatsu/Predef.html#value-string-to-int)
returns `Option[Int]` so that even invalid text has a well-typed result.

## Type soundness and System F

To the best of our knowledge, **Bosatsu's type system is fully sound**.
Evaluating a Bosatsu expression preserves its type and can't
get stuck on a type error. If `string_to_Int("3")` has type
`Option[Int]`, a caller can safely match on `Some(n)` and `None` and
use `n` as an integer. [Totality](language_recursion.html#note-on-totality)
adds the guarantee that evaluation finishes, given enough resources.
Both guarantees assume a correct compiler and runtime, including
[external implementations](#external-types-functions-and-values).
Strict checking rejects the [editing placeholder `todo`](language_testing.html#type-check-only-todo).

You can think of Bosatsu's polymorphic core as a variant of
[System F](https://www.cs.utexas.edu/~bornholt/courses/cs345h-24sp/lectures/8-system-f/),
the polymorphic lambda calculus. A function can abstract over a type
and a caller can instantiate it. For example, the call
[`line(25, int_to_String)`](already_functional.html#who-chooses-the-type-)
instantiates `a` at `Int`. Bosatsu infers that step.
Quantifying over a type constructor, as in the
[`Monad` example](already_functional.html#monad), brings us closer to
[System Fω](https://www.cl.cam.ac.uk/teaching/1718/L28/04-lambda-notes.pdf).
Bosatsu also has [existential types](#existential-types), algebraic
data types, pattern matching and its own rules for recursion.
The [type checker](https://github.com/johnynek/bosatsu/blob/main/core/src/main/scala/dev/bosatsu/rankn/Infer.scala)
builds on ideas from [Practical type inference for arbitrary-rank types](https://www.microsoft.com/en-us/research/publication/practical-type-inference-for-arbitrary-rank-types/).

We've started [formalizing parts of the argument in Lean](https://github.com/johnynek/bosatsu/tree/main/lean_proofs).
For example, one [proof about callbacks](https://github.com/johnynek/bosatsu/blob/main/lean_proofs/LeanProofs/ParametricCallback.lean)
shows how a polymorphic fold can pass smaller values to a recursive
call, assuming the fold is parametric. A machine-checked proof of
soundness for the whole language remains open.

## Kinds and variance annotations

You can annotate type parameters with kinds and variance. `*` is the kind of
value types, and `* -> *` (or higher) are type constructors. Variance markers
`+*` and `-*` mark covariant and contravariant parameters. Here `map` shows the signature only.

```bosatsu
enum NEList[a: +*]: NEOne(head: a), NEMore(head: a, tail: NEList[a])
struct Box[a: *](value: a)
def map[f: * -> *, a, b](fa: f[a], fn: a -> b) -> f[b]: ...
def wrap2[shape: (* -> *) -> *](s: shape[List]) -> shape[List]: s
```

For `struct`/`enum` definitions, kinds are inferred. For functions, kinds are
not currently inferred. Unannotated type parameters are assumed to be `*`.

## Limited recursion in custom data types

A [struct or enum](language_data.html) can refer to itself in
covariant positions. For example, each nonempty list contains a
smaller list.

```bosatsu
enum List:
  EmptyList, NonEmptyList(head: a, tail: List[a])
```

Apart from these self-references, type dependencies must be acyclic.
Here is a **rejected** definition. The type `W` occurs as an input to
the function stored inside it.

```bosatsu
struct W(fn: W[a, b] -> a -> b)
```

Allowing this definition would let a program encode a fixed-point
combinator and bypass [termination checking](language_recursion.html#note-on-totality).

## Existential types

Bosatsu also supports existential quantification to hide a type parameter chosen
by the producer of a value. The syntax is `exists a. ...`, and you can quantify
multiple variables with commas, e.g. `exists a, b. ...`.

Here is a simple example that stores an internal type but keeps it opaque in the
public constructor.

```bosatsu
enum Build[a: *]:
  Mapped(consume: exists b. (Build[b], b -> a))
  Map2(consume: exists b, c. (Build[b], Build[c], (b, c) -> a))
```

When you pattern match on a constructor that contains an existential, the hidden
type is scoped to that branch, so the parts that depend on it stay consistent.

```bosatsu
enum FreeF[a]:
  Pure(a: a)
  Mapped(tup: exists b. (FreeF[b], b -> a))

def run[a](fa: FreeF[a]) -> a:
  recur fa:
    case Pure(a): a
    case Mapped((prev, fn)):
      fn(run(prev))
```

Each `Mapped` leaves a call to `fn` waiting on the stack. For long
chains, see [how to defer pure recursion](recursion.html#defer-pure-recursion).

### When to use existentials

- To hide intermediate types in data constructors while still allowing later
  consumption (e.g. `Mapped`/`Map2` store an internal `b` or `c` plus functions
  that know how to use them).

- To model heterogeneous or stateful structures where the internal type varies
  but is not part of the public API (e.g. existential tails in custom list-like
  structures, or continuations with hidden state).

- To return or store values that must remain opaque to callers while keeping
  internal consistency inside a match branch.

## External types, functions, and values

The standard runtimes supply implementations for the external types,
values and functions in the compiler's trusted libraries. You can import
and use them like other definitions.

A [Matchless bundle](cli.html#write-a-matchless-bundle) may also contain
external declarations from your own packages. Your host must supply
their implementations. Declaring an external does not install an
implementation in the built-in evaluator.

An opaque type whose representation is owned by the runtime is declared with
`external type`.

```bosatsu
external type Bytes
external type Array[a: +*]
```

External types have no Bosatsu constructors or fields. Unannotated type
parameters are invariant. Explicit variance and kind annotations use the same
syntax as other type declarations. Unlike a transparent alias such as
`type IntList = List[Int]`, an external type defines a distinct opaque type.

External implementations, including those in the C runtime, must
uphold Bosatsu's typing and termination guarantees. A host that supplies
its own implementations takes responsibility for both guarantees.
