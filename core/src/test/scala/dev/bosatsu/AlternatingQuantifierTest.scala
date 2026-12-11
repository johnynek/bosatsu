package dev.bosatsu

import cats.data.NonEmptyList
import dev.bosatsu.rankn.Type
import SubtypeJudgmentHunt.{Outcome, check}

/** Issue #2567: forall and exists alternate in any order, and each keeps the
  * place it is written in. `exists b. forall a. T` has one witness for `b` that
  * works for every `a`; `forall a. exists b. T` lets each `a` have its own. The
  * first is the stronger type.
  */
class AlternatingQuantifierTest extends munit.FunSuite {

  private def accepted(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Accepted => ()
      case other            =>
        fail(s"expected the program to type check, got ${other.kind}:\n$other")
    }

  private def rejected(src: String)(using munit.Location): Unit =
    check(src) match {
      case Outcome.Rejected(_) => ()
      case other => fail(s"expected a type error, got ${other.kind}:\n$other")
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
    assertEquals(
      Type.prefix(existsForAll)._1.map(_._1),
      List(Type.Quantifier.Existential, Type.Quantifier.Universal)
    )
  }

  test("normalizing drops a block of unused binders and merges its neighbors") {
    val c = Type.Var.Bound("c")
    // forall a. exists c. forall b. (a, b) with c unused is forall a, b. (a, b)
    val t = Type.forAll(one(a), Type.exists(one(c), Type.forAll(one(b), pair)))
    assert(
      t.sameAs(
        Type.forAll(NonEmptyList.of((a, Kind.Type), (b, Kind.Type)), pair)
      )
    )
    // exists c. forall a, b. (a, b) with c unused is a forall at the root
    val u = Type.exists(
      one(c),
      Type.forAll(NonEmptyList.of((a, Kind.Type), (b, Kind.Type)), pair)
    )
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

  test(
    "the stronger type is a subtype of the weaker one, and not the other way"
  ) {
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
  test(
    "opening exists-forall-exists gives one hidden type and keeps the rest polymorphic"
  ) {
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
  test(
    "a constructor pattern on forall-exists-forall binds an instance of the payload"
  ) {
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
  test(
    "a let checked against forall-exists can't give a skolem to an outer type"
  ) {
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

  // A witness nothing constrains stays abstract: inference binds it with
  // `exists` and never looks for a type of its kind in scope. Every kind has
  // a type, since a struct can be declared with any parameters, and
  // declaring one changes nothing at run time. So whether such a type is in
  // scope can't change what checks: each program is checked as it is, and
  // again with types of the higher kinds declared beside it. Without them
  // no type in scope has the kind `-* -> -* -> *` or `(* -> *) -> *`, and
  // the first program was rejected for that.
  test("an existential nothing constrains needs no type of its kind in scope") {
    val ofTheKinds =
      """struct K2[a: -*, b: -*](n: Int)
        |struct HK[f: * -> *](n: Int)
        |""".stripMargin
    val programs = List(
      // checked directly, where the witness is packed outside the forall
      """def use(v: forall g: -* -> -* -> *, a. g[a, a]) -> exists f: -* -> -* -> *. forall a. f[a, a]:
        |  v
        |""".stripMargin,
      // a name of a package type, which is proved a subtype of the target
      """def use(v: exists x. (x, forall g: -* -> -* -> *, a. g[a, a])) -> exists y, f: -* -> -* -> *. (y, forall a. f[a, a]):
        |  v
        |""".stripMargin,
      """def use(v: exists x. (x, forall g: -* -> -* -> *, a. g[a, a])) -> exists y, f: -* -> -* -> *. (y, forall a. f[a, a]):
        |  x = v
        |  x
        |""".stripMargin,
      // an annotated let inside a def: the pack is in the let's value
      """def const1(_: t) -> Int: 1
        |def use(v: forall g: -* -> -* -> *, a. g[a, a]) -> Int:
        |  x: exists f: -* -> -* -> *. forall a. f[a, a] = v
        |  const1(x)
        |""".stripMargin,
      // values, with and without a forall under the exists
      """empty: exists f: (* -> *) -> *. Option[f[Option]] = None
        |""".stripMargin,
      """empty: exists f: -* -> -* -> *. forall a. List[f[a, a]] = []
        |""".stripMargin,
      // kind * is no special case
      """def use(v: forall a, b. (a, b)) -> exists c. forall a. (a, c):
        |  v
        |""".stripMargin
    )
    programs.foreach { src =>
      accepted(src)
      accepted(ofTheKinds + src)
    }
  }

  /** The kinds of the variables of the first `exists` that is directly around a
    * pack (an Annotation with a proof) in the def `use` of src, or None if
    * there is no such exists. Fails if an exists is around the whole def.
    */
  private def abstractWitnesses(
      src: String
  )(using munit.Location): Option[List[Kind]] =
    SubtypeJudgmentHunt.infer(SubtypeJudgmentHunt.preamble + src) match {
      case Left(err)        => fail(err)
      case Right((_, prog)) =>
        val use = prog.lets
          .collectFirst { case (Identifier.Name("use"), _, te) => te }
          .getOrElse(fail("use is not in the program"))
        use match {
          case TypedExpr.Generic(quant, _) if quant.existList.nonEmpty =>
            fail(s"an exists is around the whole def: ${use.reprString}")
          case _ => ()
        }
        TypedExpr
          .findIn(use) {
            case TypedExpr.Generic(
                  quant,
                  TypedExpr.Annotation(
                    _,
                    _,
                    TypedExpr.SubtypeEvidence.Proved(_)
                  )
                ) =>
              quant.forallList.isEmpty && quant.existList.nonEmpty
            case _ => false
          }
          .collect { case TypedExpr.Generic(quant, _) =>
            quant.existList.map(_._2)
          }
    }

  // The witness is bound where it is packed, under the lambda, and not by
  // the generalization of the whole def: no existential meta of the pack is
  // left in the term, so nothing checked after the pack can solve one.
  test("an abstract witness is bound by an exists around its pack") {
    val k2 = Kind(Kind.Type.contra, Kind.Type.contra)
    val k1 = Kind(Kind.Type.in)
    assertEquals(
      abstractWitnesses(
        """def use(v: forall g: -* -> -* -> *, a. g[a, a]) -> exists f: -* -> -* -> *. forall a. f[a, a]:
          |  v
          |""".stripMargin
      ),
      Some(List(k2))
    )
    // under the foralls before the exists, which are generalized around it
    assertEquals(
      abstractWitnesses(
        """def use(v: forall b, g: -* -> -* -> *, a. (b, g[a, a])) -> forall b. exists f: -* -> -* -> *. forall a. (b, f[a, a]):
          |  v
          |""".stripMargin
      ),
      Some(List(k2))
    )
    // f is solved to List, and only c stays abstract
    assertEquals(
      abstractWitnesses(
        """def use(v: forall a, b. (List[a], b)) -> exists f: * -> *, c. forall a. (f[a], c):
          |  v
          |""".stripMargin
      ),
      Some(List(Kind.Type))
    )
    // f and g are the one unconstrained h, so one variable is both witnesses
    assertEquals(
      abstractWitnesses(
        """def use(v: forall h: * -> *, a. (h[a], h[a])) -> exists f: * -> *, g: * -> *. forall a. (f[a], g[a]):
          |  v
          |""".stripMargin
      ),
      Some(List(k1))
    )
    // every witness is solved: no exists is added
    assertEquals(
      abstractWitnesses(
        """def use(v: forall a. List[a]) -> exists f: * -> *. forall a. f[a]:
          |  v
          |""".stripMargin
      ),
      None
    )
  }
}
