package dev.bosatsu

/** Whole programs, for the shapes of typed tree that no other test builds.
  *
  * A program in an `accepted` group has to type check, and its tree has to
  * validate with the proofs recorded in it at every stage: as inference built
  * it, after loop lowering, after normalization and optimized
  * (TestUtils.testInferred does all four). One in a `rejected` group has to
  * fail to type check.
  *
  * Several of these failed before they were written: inference accepted the
  * program and the tree did not validate. The fixes are in checkSigma (a let in
  * front of a match), ExistentialLets (a recursive definition on the way to an
  * opening) and the union case of the pattern checks.
  */
class EvidenceProgramsTest extends munit.FunSuite {
  private def source(body: String): String = s"package Test\n\n$body\n"

  private def accepted(group: String, name: String, body: String)(using
      munit.Location
  ): Unit =
    test(s"$group: $name") {
      Par.withEC {
        TestUtils.testInferred(List(source(body)), "Test", (_, _) => ())
      }
    }

  private def rejected(group: String, name: String, body: String)(using
      munit.Location
  ): Unit =
    test(s"$group: $name") {
      Par.withEC {
        TestUtils.evalFail(List(source(body))) {
          case _: PackageError.TypeErrorIn => ()
        }
      }
    }

  // a function whose result hides its argument type, another for each call
  private val mk = """
def mk(b: Bool) -> exists a. (a -> Int):
  if b: (x: Int) -> x
  else: (_: String) -> 0
"""

  // packages with a value of the hidden type, and what uses them
  private val pairs = """
def mkp(b: Bool) -> exists a. (a, a -> Int):
  if b: (1, (x: Int) -> x)
  else: ("a", (_: String) -> 0)

def first(p: (a, c)) -> a:
  (x, _) = p
  x

def run(p: (a, a -> Int)) -> Int:
  (x, f) = p
  f(x)
"""

  // a constructor that hides a type, and a struct with two fields
  private val chain = """
enum Chain[a: +*]:
  Leaf(value: a)
  Link[b](prev: Chain[b], fn: b -> Chain[a])

def depth(c: Chain[a]) -> Int:
  match c:
    case Leaf(_): 0
    case Link(_, _): 1

struct Two[a, b](fst: a, snd: b)

def ident(x: a) -> a: x
"""

  // A let or a local def in front of a match is checked branch by branch
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "an opening in a branch is packed in that branch",
    pairs + """
def fst_of(p: exists a. (a, a -> Int)) -> exists b. b:
  y = 1
  _ = y
  first(p)

main = (fst_of(mkp(True)), run)
"""
  )
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "branches after a let can hide different types",
    """
def f(b: Bool) -> exists a. (a, a -> Int):
  y = 1
  if b: (y, (x: Int) -> x)
  else: ("a", (_: String) -> 0)

main = f
"""
  )
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "a package from a pattern variable is packed in its branch",
    pairs + """
def fst_of(t: (exists a. (a, a -> Int), Int)) -> exists b. b:
  y = 1
  (p, _) = t
  _ = y
  first(p)

main = (fst_of((mkp(True), 1)), run)
"""
  )
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "branches after a local def can hide different types",
    """
def f(b: Bool) -> exists a. (a, a -> Int):
  def inc(x: Int) -> Int: x.add(1)
  if b: (1, inc)
  else: ("a", (_: String) -> 0)

main = f
"""
  )
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "a let whose body is a name of the expected type",
    pairs + """
def keep(p: exists a. (a, a -> Int)) -> exists a. (a, a -> Int):
  y = 1
  _ = y
  p

main = (keep(mkp(True)), run, first)
"""
  )
  accepted(
    "A let or a local def in front of a match is checked branch by branch",
    "a let-bound package taken apart and packed again",
    pairs + """
def again(b: Bool) -> exists a. (a, a -> Int):
  p = mkp(b)
  (x, f) = p
  (x, f)

main = (again(True), run, first)
"""
  )

  // An unsound pack is still rejected behind a let
  rejected(
    "An unsound pack is still rejected behind a let",
    "a String paired with a function on Int",
    """
def f(b: Bool) -> exists a. (a, a -> Int):
  y = 1
  if b: (y, (x: Int) -> x)
  else: ("a", (x: Int) -> x.add(1))

main = f
"""
  )
  rejected(
    "An unsound pack is still rejected behind a let",
    "one hidden type for the parts of two packages",
    pairs + """
def mix(p: exists a. (a, a -> Int), q: exists a. (a, a -> Int)) -> exists a. (a, a -> Int):
  y = 1
  (x, _) = p
  (_, g) = q
  _ = y
  (x, g)

main = (mix(mkp(True), mkp(False)), run, first)
"""
  )
  rejected(
    "An unsound pack is still rejected behind a let",
    "the hidden type of a let-bound package used as an Int",
    pairs + """
def bad(b: Bool) -> Int:
  p = mkp(b)
  first(p).add(1)

main = (bad, run)
"""
  )
  rejected(
    "An unsound pack is still rejected behind a let",
    "a package at an existential type it does not have",
    pairs + """
def g(p: exists a. (a, a -> Int)) -> exists a. (a, a -> String): p

main = (g, run, first, mkp)
"""
  )

  // An opening that stays inside its proof needs no let
  accepted(
    "An opening that stays inside its proof needs no let",
    "a call result opened for an argument",
    mk + """
def never(_: (forall x. x) -> Int) -> Int: 0

main = never(mk(True))
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "a forall over an existential, instantiated and opened",
    """
def never2(_: (List[Int], (forall x. x) -> Int)) -> Int: 0

v: forall a. exists b. (List[a], b -> Int) = ([], (x: Int) -> x)

main = never2(v)
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "the same with the existential under an alias",
    """
type Inner[a] = forall c. exists b. (List[a], List[c], b -> Int)

w: forall a. Inner[a] = ([], [], (x: Int) -> x)

def never3(_: (List[Int], List[String], (forall x. x) -> Int)) -> Int: 0

main = never3(w)
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "the same with two foralls under two aliases",
    """
type In2[a, c] = forall d. exists b. (List[a], List[c], List[d], b -> Int)
type In1[a] = forall c. In2[a, c]

w: forall a. In1[a] = ([], [], [], (x: Int) -> x)

def never3(_: (List[Int], List[String], List[Bool], (forall x. x) -> Int)) -> Int: 0

main = never3(w)
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "an instance of a forall over an existential",
    """
v: forall a. exists b. (List[a], b -> Int) = ([], (x: Int) -> x)

def take(_: exists b. (List[Int], b -> Int)) -> Int: 0

main = take(v)
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "the same as an annotated binding",
    """
v: forall a. exists b. (List[a], b -> Int) = ([], (x: Int) -> x)

main: exists b. (List[Int], b -> Int) = v
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "the same as the body of a let",
    """
def g(v: forall a. exists b. (List[a], b -> Int)) -> exists b. (List[Int], b -> Int):
  y = 1
  _ = y
  v

main = g
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "the same as a branch",
    """
def g(v: forall a. exists b. (List[a], b -> Int), c: Bool) -> exists b. (List[Int], b -> Int):
  if c: v
  else: ([1], (x: Int) -> x)

main = g
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "a forall over an existential at a forall target",
    """
def use(_: (forall c. (List[c], (forall y. y) -> Int)) -> Int) -> Int: 0

def get(v: forall a. exists b. (List[a], b -> Int)) -> Int:
  (xs, _) = (v: (List[Int], (forall y. y) -> Int))
  xs.foldl_List(0, add)

main = use(get)
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "a witness nothing constrains, beside a forall",
    """
main: exists a. (List[a], forall b. b -> b) = ([], x -> x)
"""
  )

  // Equal types in an invariant position are proved in both directions
  accepted(
    "Equal types in an invariant position are proved in both directions",
    "under a contravariant, an invariant and a phantom parameter",
    """
struct Inv[a: *](get: a -> a)
struct Pred[a: -*](fn: a -> Bool)
struct Ph[a: 👻*](n: Int)

def same(x: Inv[a], _: Inv[a]) -> Inv[a]: x

def use1(x: Inv[Pred[forall a. a -> a]], y: Inv[Pred[forall b. b -> b]]) -> Inv[Pred[forall a. a -> a]]: same(x, y)
def use2(x: Inv[Inv[forall a. a -> a]], y: Inv[Inv[forall b. b -> b]]) -> Inv[Inv[forall a. a -> a]]: same(x, y)
def use3(x: Inv[Ph[forall a. a -> a]], y: Inv[Ph[forall b. b -> b]]) -> Inv[Ph[forall a. a -> a]]: same(x, y)

main = (use1, use2, use3)
"""
  )
  accepted(
    "Equal types in an invariant position are proved in both directions",
    "with the quantifier in another place",
    """
struct Inv[a: *](get: a -> a)
struct Pred[a: -*](fn: a -> Bool)
struct Ph[a: 👻*](n: Int)

def id1(x: Inv[Pred[forall a. Int -> a -> a]]) -> Inv[Pred[Int -> forall a. a -> a]]: x
def id2(x: Inv[Inv[forall a. Int -> a -> a]]) -> Inv[Inv[Int -> forall a. a -> a]]: x
def id3(x: Inv[Ph[forall a. Int -> a -> a]]) -> Inv[Ph[Int -> forall a. a -> a]]: x

main = (id1, id2, id3)
"""
  )

  // An opening whose hidden type leaves it gets a let and a scope
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "packed by the enclosing function",
    pairs + """
def fst_of(p: exists a. (a, a -> Int)) -> exists b. b:
  first(p)

main = (fst_of(mkp(True)), run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "with an ordinary let on the way",
    pairs + """
def fst_of(p: exists a. (a, a -> Int)) -> exists b. b:
  y = 1
  z = first(p)
  _ = y
  z

main = (fst_of(mkp(True)), run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "with a recursive definition on the way",
    pairs + """
def both(x: Int, y: a) -> (Int, a): (x, y)

def fst_of(p: exists a. (a, a -> Int)) -> exists b. (Int, b):
  def count(xs: List[Int]) -> Int:
    recur xs:
      case []: 0
      case [_, *t]: count(t).add(1)
  both(count([3]), first(p))

main = (fst_of(mkp(True)), run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "as a later operand of a call",
    pairs + """
def both(x: Int, y: a) -> (Int, a): (x, y)

def fst_of(p: exists a. (a, a -> Int)) -> exists b. (Int, b):
  both(run((1, x -> x)), first(p))

main = fst_of(mkp(True))
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "as an earlier operand of a call",
    pairs + """
def both(x: a, y: Int) -> (a, Int): (x, y)

def dep(p: exists a. (a, a -> Int)) -> exists b. (b, Int):
  both(first(p), run(p))

main = dep(mkp(True))
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "twice in one call",
    pairs + """
def both(x: a, y: c) -> (a, c): (x, y)

def two(p: exists a. (a, a -> Int), q: exists a. (a, a -> Int)) -> exists b, c. (b, c):
  both(first(p), first(q))

main = (two(mkp(True), mkp(False)), run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "as the scrutinee of a match",
    pairs + """
def fst_of(p: exists a. (a, a -> Int)) -> exists b. b:
  match first(p):
    case x: x

main = (fst_of(mkp(True)), run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "as an annotated binding",
    pairs + """
e6: exists b. b = first(mkp(True))

main = (e6, run)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "in a function with an inferred type",
    pairs + """
def pick(p: exists a. (a, a -> Int)):
  y = 1
  z = run(p)
  z.add(y)

main = (pick(mkp(True)), first)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "in a lambda passed as an argument",
    pairs + """
def app(f: Int -> Int) -> Int: f(1)

def user(p: exists a. (a, a -> Int)) -> Int:
  app(n -> (
    y = n
    z = run(p)
    z.add(y)))

main = (user(mkp(True)), first)
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "of an instance of a forall over an existential",
    """
v: forall a. exists b. (List[a], b) = ([], 1)

def second(p: (c, d)) -> d:
  (_, y) = p
  y

def get(_: Int) -> exists e. e: second(v)

main = get
"""
  )
  accepted(
    "An opening whose hidden type leaves it gets a let and a scope",
    "with an earlier operand at its hidden type",
    """
def same2(x: List[a], _: List[a]) -> List[a]: x

def rest(p: (List[a], a -> Int)) -> List[a]:
  (xs, _) = p
  xs

def wrap(x: List[a]) -> List[a]: x

def go(p: exists a. (List[a], a -> Int)) -> exists b. List[b]:
  same2(wrap([]), rest(p))

main = go
"""
  )

  // A match on a known constructor accounts for the types its pattern changes
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a field annotation picks an instance",
    chain + """
def use1(n: Int) -> Int:
  match (Two(ident, n): Two[forall a. a -> a, Int]):
    case Two(g: Int -> Int, y): g(y)

main = (use1(1), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a wildcard field annotation picks an instance",
    chain + """
def use2(n: Int) -> Int:
  match (Two(ident, n): Two[forall a. a -> a, Int]):
    case Two(_: Int -> Int, y): y

main = (use2(1), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "the same with a name for the whole value",
    chain + """
def use3(n: Int) -> (Int, Two[forall a. a -> a, Int]):
  match (Two(ident, n): Two[forall a. a -> a, Int]):
    case Two(g: Int -> Int, y) as whole: (g(y), whole)

main = (use3(1), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a nested pattern picks an instance",
    chain + """
def use4(n: Int) -> Int:
  match (Two(Two(ident, n), n): Two[Two[forall a. a -> a, Int], Int]):
    case Two(Two(g: Int -> Int, y), _): g(y)

main = (use4(1), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a hidden type the arguments do not show",
    chain + """
def use6(x: Chain[Int], f: Int -> Chain[String]) -> Int:
  match Link(x, f):
    case Link(Leaf(v), fn): depth(fn(v))
    case _: 0

main = (use6(Leaf(1), _ -> Leaf("a")), ident, Two(1, 2))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "in a polymorphic function",
    chain + """
def use7[a](x: Chain[Int], f: Int -> Chain[a], d: a) -> a:
  match Link(x, f):
    case Leaf(v): v
    case Link(prev, fn):
      match prev:
        case Leaf(v):
          match fn(v):
            case Leaf(r): r
            case Link(_, _): d
        case Link(_, _): d

main = (use7(Leaf(1), _ -> Leaf("a"), "d"), ident, Two(1, 2), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a name for the whole of a constructor with a hidden type",
    chain + """
def use8(x: Chain[Int], f: Int -> Chain[String]) -> (Int, Chain[String]):
  match Link(x, f):
    case Leaf(_) as w: (0, w)
    case Link(prev, _) as w: (depth(prev), w)

main = (use8(Leaf(1), _ -> Leaf("a")), ident, Two(1, 2))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a name for a wildcard",
    chain + """
def nd(n: Int) -> Int:
  match Two(n, n):
    case _ as w:
      Two(a, _) = w
      a

main = (nd(1), depth(Leaf(1)), ident)
"""
  )

  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a hidden type only a nested pattern names",
    chain + """
def use9(x: Chain[Int], f: Int -> Chain[String]) -> Int:
  match Link(x, f):
    case Link(Leaf(v), _):
      _ = v
      0
    case _: 0

main = (use9(Leaf(1), _ -> Leaf("a")), ident, Two(1, 2), depth(Leaf(1)))
"""
  )
  accepted(
    "A match on a known constructor accounts for the types its pattern changes",
    "a hidden type that leaves the match",
    chain + """
def use10(x: Chain[Int], f: Int -> Chain[String]) -> Int:
  rs = match Link(x, f):
    case Leaf(_): []
    case Link(prev, _): [prev]
  rs.foldl_List(0, (n, c) -> n.add(depth(c)))

main = (use10(Leaf(1), _ -> Leaf("a")), ident, Two(1, 2))
"""
  )

  // A name for an empty list in a union has the type every alternative allows
  accepted(
    "A name for an empty list in a union has the type every alternative allows",
    "two alternatives, one of them the empty list",
    """
def ne(xs: List[Int]) -> (List[String], Int):
  match xs:
    case ([] as e) | ([_] as e): (e.map_List(_ -> "a"), 0)
    case [h, *_]: ([], h)

main = ne([1])
"""
  )
  accepted(
    "A name for an empty list in a union has the type every alternative allows",
    "an empty list named among the items",
    """
def ne2(xs: List[List[Int]]) -> List[String]:
  match xs:
    case [[] as e, *_]: e.map_List(_ -> "a")
    case _: []

main = ne2([[1]])
"""
  )

  // A closure given its captures as parameters keeps its proofs
  accepted(
    "A closure given its captures as parameters keeps its proofs",
    "a definition whose declared type has its forall in another place",
    """
def outer(k: Int, xs: List[Int]) -> Int:
  def go(ys: List[Int]) -> (forall a. a -> Int):
    loop ys:
      case []: _ -> k
      case [_, *t]: go(t)
  go(xs)("x")

main = outer(1, [2])
"""
  )
  accepted(
    "A closure given its captures as parameters keeps its proofs",
    "a polymorphic definition used through an annotation",
    """
def outer2(k: Int, xs: List[String], ys: List[Int]) -> Int:
  def go[a](zs: List[a]) -> Int:
    loop zs:
      case []: k
      case [_, *t]: go(t)
  (go: forall b. List[b] -> Int)(xs).add(go(ys))

main = outer2(1, ["a"], [2])
"""
  )
  accepted(
    "A closure given its captures as parameters keeps its proofs",
    "a definition passed through a constructor",
    """
struct Wrap[f](get: f)

def outer3(k: Int, xs: List[Int]) -> Int:
  def go(ys: List[Int]) -> Int:
    loop ys:
      case []: k
      case [_, *t]: go(t)
  Wrap(g) = Wrap(go)
  g(xs)

main = outer3(1, [2])
"""
  )

  accepted(
    "A closure given its captures as parameters keeps its proofs",
    "a definition that is not tail recursive, with its forall in another place",
    """
def outer(k: Int, xs: List[Int]) -> Int:
  def go(ys: List[Int]) -> (forall a. a -> Int):
    recur ys:
      case []: _ -> k
      case [_, *t]:
        r = go(t)
        z -> r(z).add(1)
  go(xs)("x")

main = outer(1, [2])
"""
  )
  accepted(
    "A closure given its captures as parameters keeps its proofs",
    "a use at an alias of its type is not a direct call",
    """
type Count = List[Int] -> Int

def outer(k: Int, xs: List[Int]) -> Int:
  def go(ys: List[Int]) -> Int:
    recur ys:
      case []: k
      case [_, *t]: go(t).add(1)
  (go: Count)(xs)

main = outer(1, [2])
"""
  )
  accepted(
    "An opening that stays inside its proof needs no let",
    "a forall under two aliases over an existential, as a parameter",
    """
type In2[a, c] = forall d. exists b. (List[a], List[c], List[d], b -> Int)
type In1[a] = forall c. In2[a, c]

def never3(_: (List[Int], List[String], List[Bool], (forall x. x) -> Int)) -> Int: 0

def g(v: forall a. In1[a]) -> Int: never3(v)

main = g
"""
  )

  // Scoping an opening moves the lets on the way to it. They keep the names
  // the user wrote, so a let that shadows a name at another type is still
  // an error where there is an opening after it.
  test(
    "A let that shadows a name at another type is rejected beside an opening"
  ) {
    val body = pairs + """
def fst_of(p: exists a. (a, a -> Int), y: Int) -> exists b. (b, String, Int):
  w = y
  y = "one"
  (first(p), y, w)

main = (fst_of, run, mkp)
"""
    Par.withEC {
      TestUtils.evalFail(List(source(body))) {
        case _: PackageError.ShadowedBindingTypeError => ()
      }
    }
  }

  // A pattern annotation records no proof, and the validator builds one by
  // matching the two types. An instance under a type argument is found by
  // comparing them part by part (SubtypeProof.structural).
  accepted(
    "A pattern annotation that widens under a type argument",
    "the whole value at an instance of a field",
    chain + """
def use5(n: Int) -> Int:
  match (Two(ident, n): Two[forall a. a -> a, Int]):
    case (w: Two[Int -> Int, Int]):
      Two(g, y) = w
      g(y)

main = (use5(1), depth(Leaf(1)))
"""
  )

  // `use` is called with a function of a more general parameter type, so
  // the post-inference pass widens `use` itself, and the proof for the
  // argument is inside the proof of that widening. Inlining `use` takes it
  // out again (SubtypeProof.callProofs).
  accepted(
    "A function widened at its call is inlined with its argument's proof",
    "a lambda of a more general parameter type",
    """
def use(f: (forall a. exists b. (List[a], b -> Int)) -> Int) -> Int: f(([], (x: Int) -> x))

main = use((_: forall c. (List[c], (forall y. y) -> Int)) -> 0)
"""
  )
}
