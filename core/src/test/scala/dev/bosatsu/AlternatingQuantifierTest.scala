package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.Type
import SubtypeJudgmentHunt.{Outcome, check}

/** Issue #2567: forall and exists alternate in any order, and each keeps the
  * place it is written in. `exists b. forall a. T` has one witness for `b`
  * that works for every `a`; `forall a. exists b. T` lets each `a` have its
  * own. The first is the stronger type.
  */
class AlternatingQuantifierTest extends munit.FunSuite {

  private def accepted(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Accepted => ()
      case other            => fail(s"expected the program to type check, got ${other.kind}:\n$other")
    }

  private def rejected(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Rejected(_) => ()
      case other               => fail(s"expected a type error, got ${other.kind}:\n$other")
    }

  private def rejectedWith(src: String, message: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Rejected(m) => assert(m.contains(message), m)
      case other               => fail(s"expected a type error, got ${other.kind}:\n$other")
    }

  private val a = Type.Var.Bound("a")
  private val b = Type.Var.Bound("b")
  private def one(v: Type.Var.Bound) = NonEmptyList.one((v, Kind.Type))
  private def pair: Type = Type.Tuple(List(Type.TyVar(a), Type.TyVar(b)))

  test("exists-forall and forall-exists are different types") {
    val existsForAll = Type.exists(one(b), Type.forAll(one(a), pair))
    val forAllExists = Type.forAll(one(a), Type.exists(one(b), pair))
    assert(!existsForAll.sameAs(forAllExists))
    assert(existsForAll.sameAs(existsForAll.normalize))
    assertEquals(Type.prefix(existsForAll)._1.map(_._1),
      List(Type.Quantifier.Existential, Type.Quantifier.Universal))
  }

  test("normalizing drops a block of unused binders and merges its neighbors") {
    val c = Type.Var.Bound("c")
    // forall a. exists c. forall b. (a, b) with c unused is forall a, b. (a, b)
    val t = Type.forAll(one(a), Type.exists(one(c), Type.forAll(one(b), pair)))
    assert(t.sameAs(Type.forAll(NonEmptyList.of((a, Kind.Type), (b, Kind.Type)), pair)))
    // exists c. forall a, b. (a, b) with c unused is a forall at the root
    val u = Type.exists(one(c), Type.forAll(NonEmptyList.of((a, Kind.Type), (b, Kind.Type)), pair))
    assert(u.normalize match {
      case _: Type.ForAll => true
      case _              => false
    })
  }

  test("a witness for an outer exists can't depend on an inner forall") {
    accepted(
      """x: exists b: * -> *. forall a. b[a] = None
        |""".stripMargin
    )
    // the witness for b would be Fn1[a], which names a
    rejected(
      """y: exists b: * -> *. forall a. b[a] = z -> z
        |""".stripMargin
    )
  }

  test("an alias that hides the forall means the same as writing it out") {
    accepted(
      """type F[b: * -> *] = forall a. b[a]
        |x: exists b: * -> *. F[b] = None
        |""".stripMargin
    )
    rejected(
      """type F[b: * -> *] = forall a. b[a]
        |y: exists b: * -> *. F[b] = z -> z
        |""".stripMargin
    )
    // G[b] = forall a. (a -> b, b -> a), from SubtypeJudgmentHunt.preamble
    accepted(
      """def there(x: exists b. G[b]) -> exists b. forall a. (a -> b, b -> a):
        |  x
        |def back(x: exists b. forall a. (a -> b, b -> a)) -> exists b. G[b]:
        |  x
        |""".stripMargin
    )
  }

  test("the stronger type is a subtype of the weaker one, and not the other way") {
    accepted(
      """def weaken(y: exists b. forall a. (a -> b, b -> a)) -> forall a. exists b. (a -> b, b -> a):
        |  y
        |""".stripMargin
    )
    rejected(
      """def strengthen(y: forall a. exists b. (a -> b, b -> a)) -> exists b. forall a. (a -> b, b -> a):
        |  y
        |""".stripMargin
    )
  }

  // exists b. forall a. (a -> b, b -> a) has no total value: b would map to
  // and from every type. A value of the weaker type, with b := a, must not
  // be passed where the stronger one is expected.
  test("a function of the stronger type can't take a value of the weaker one") {
    rejected(
      """struct Never(n: forall a. a)
        |
        |def take(s: exists b. (b -> b, forall a. (a -> b, b -> a))) -> Never:
        |  match s:
        |    case (_, g):
        |      (to, _) = g
        |      (_, from) = g
        |      from(to(()))
        |
        |def use_weak(w: forall a. exists b. (b -> b, (a -> b, b -> a))) -> Never:
        |  take(w)
        |""".stripMargin
    )
  }

  // One hidden a for the value, and its own hidden c for each b.
  test("opening exists-forall-exists gives one hidden type and keeps the rest polymorphic") {
    accepted(
      """struct Iso[r, b](to: r -> b, from: b -> r)
        |def get(b: Box[a]) -> a:
        |  match b:
        |    case Box(v): v
        |
        |x: exists a. forall b. exists c. (a, a -> Int, Iso[b, c]) = (41, n -> n.add(1), Iso(Box, get))
        |
        |main = match x:
        |  case (n, f, _): f(n)
        |""".stripMargin
    )
  }

  // In forall r. exists b. forall c. T the payload is itself polymorphic,
  // so a pattern that destructures it can't keep the outer forall over its
  // fields, and each use instantiates c.
  test("a constructor pattern on forall-exists-forall binds an instance of the payload") {
    accepted(
      """def const1(_: t) -> Int: 1
        |def use(v: forall r. exists b. forall c. Box[(r, (b, c))]) -> Int:
        |  match v:
        |    case Box(y): const1(y)
        |""".stripMargin
    )
  }

  // A let checked against forall a. exists b. (a, b) skolemizes a only, and
  // x has one type, the lambda's parameter type, which can't be every a.
  test("a let checked against forall-exists can't give a skolem to an outer type") {
    rejected(
      """def const1(_: t) -> Int: 1
        |def use(_: Int) -> Int:
        |  f = x -> (
        |    y: forall a. exists b. (a, b) = (
        |      z = 1
        |      (x, z))
        |    const1(y))
        |  f(1)
        |""".stripMargin
    )
  }

  test("an exists whose binder nothing uses needs no witness") {
    accepted(
      """def use(v: forall b. b -> b) -> exists a. forall b. b -> b:
        |  v
        |""".stripMargin
    )
  }

  // Inference picks a type constructor as the witness of an existential that
  // nothing constrains. No type has the kind -* -> -* -> *, so there is no
  // witness, and without type lambdas there is no such type to pick.
  test("an existential of a kind no type constructor has gets no witness") {
    val noType = "no type has the kind -* -> -* -> *"
    rejectedWith(
      """def use(v: forall g: -* -> -* -> *, a. g[a, a]) -> exists f: -* -> -* -> *. forall a. f[a, a]:
        |  v
        |""".stripMargin,
      noType
    )
    // A name of a package type is proved a subtype of the target, and the
    // proof left f's witness unsolved. Generalizing the definition then bound
    // it as `exists b: -* -> -* -> *` around the whole def, which no type
    // can be, and TypeValidator took b for a type in scope.
    rejectedWith(
      """def use(v: exists x. (x, forall g: -* -> -* -> *, a. g[a, a])) -> exists y, f: -* -> -* -> *. (y, forall a. f[a, a]):
        |  v
        |""".stripMargin,
      noType
    )
    rejectedWith(
      """def use(v: exists x. (x, forall g: -* -> -* -> *, a. g[a, a])) -> exists y, f: -* -> -* -> *. (y, forall a. f[a, a]):
        |  x = v
        |  x
        |""".stripMargin,
      noType
    )
    // A hidden type of such a kind that a value has needs no other witness:
    // the pattern opens f, and generalizing binds it with an exists around
    // the def, whether or not it leaves the match.
    val hasHidden =
      """enum E:
        |  Mk[f: -* -> -* -> *](get: f[Int, Int], put: f[Int, Int] -> Int)
        |""".stripMargin
    accepted(
      hasHidden +
        """def use(e: E) -> Int:
          |  match e:
          |    case Mk(a, b): b(a)
          |""".stripMargin
    )
    accepted(
      hasHidden +
        """def use(e: E) -> exists g: -* -> -* -> *. (g[Int, Int], g[Int, Int] -> Int):
          |  match e:
          |    case Mk(a, b): (a, b)
          |""".stripMargin
    )
  }
}
