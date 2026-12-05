package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Kind, Platform, SubtypeJudgmentHunt, TestUtils, TypeName}
import dev.bosatsu.SubtypeJudgmentHunt.TypeOnly
import scala.util.Random
import CounterModel.Verdict

class CounterModelTest extends munit.FunSuite {
  private val kinds = Type.builtInKinds ++ SubtypeJudgmentHunt.env.toKindMap
  private val models =
    new CounterModel(tc => kinds.get(tc.tpe.toDefined), SubtypeJudgmentHunt.env.expandAliasesDeep, new CounterModel.Spaces)

  private def con(name: String): Type =
    SubtypeJudgmentHunt.constructors.find(_.tpe.tpe.toDefined.name.asString == name) match {
      case Some(c) => c.tpe
      case None    => fail(s"no constructor $name")
    }

  private val int: Type = Type.IntType
  private val str: Type = Type.StrType
  private val bool: Type = Type.BoolType
  private def fn(a: Type, b: Type): Type = Type.Fun(a, b)
  private def pair(a: Type, b: Type): Type = Type.Tuple(a :: b :: Nil)
  private def ap(head: Type, args: Type*): Type = Type.applyAll(head, args.toList)
  private def opt(a: Type): Type = ap(Type.OptionType, a)
  private val a = Type.Var.Bound("a")
  private val b = Type.Var.Bound("b")
  private val f = Type.Var.Bound("f")
  private val g = Type.Var.Bound("g")
  private def v(x: Type.Var.Bound): Type = Type.TyVar(x)
  private def star(x: Type.Var.Bound) = NonEmptyList.one((x, Kind.Type: Kind))
  private def forall(x: Type.Var.Bound, in: Type): Type = Type.forAll(star(x), in)
  private def exists(x: Type.Var.Bound, in: Type): Type = Type.exists(star(x), in)

  // A model that tells two types apart can need particular meanings for
  // several constructors at once: about one interpretation in 500 refutes
  // the judgment of issue 2586 below. An evaluation is cheap, so try many.
  private def verdict(left: Type, right: Type, scope: List[(Type.Var.Bound, Kind)]): Verdict =
    models.refute(left, right, scope, new Random(7L), 5000)

  private def holds(left: Type, right: Type)(using munit.Location): Unit =
    verdict(left, right, Nil) match {
      case r: Verdict.Refuted => fail(s"a judgment that holds was refuted: $r")
      case Verdict.Unknown    => fail("the judgment could not be evaluated")
      case Verdict.NotRefuted => ()
    }

  private def fails(left: Type, right: Type, scope: List[(Type.Var.Bound, Kind)])(using munit.Location): Unit =
    assert(verdict(left, right, scope).isRefuted, "a judgment that does not hold was not refuted")

  test("the lattices are distributive lattices") {
    CounterModel.lattices.foreach { l =>
      assert(l.isDistributive, l.name)
      (0 until l.size).foreach { x =>
        assert(l.leq(l.bottom, x) && l.leq(x, l.top), l.name)
      }
    }
  }

  test("judgments that hold are not refuted") {
    holds(forall(a, fn(v(a), v(a))), fn(int, int))
    holds(int, exists(a, v(a)))
    // the stronger alternation is below the weaker one
    val iso = pair(fn(v(a), v(b)), fn(v(b), v(a)))
    holds(exists(b, forall(a, iso)), forall(a, exists(b, iso)))
    // a forall moves out of a covariant argument, both ways
    holds(opt(forall(a, fn(v(a), v(a)))), forall(a, opt(fn(v(a), v(a)))))
    holds(forall(a, opt(fn(v(a), v(a)))), opt(forall(a, fn(v(a), v(a)))))
    // an exists moves out when its variable is covariant, both ways
    holds(fn(bool, exists(a, opt(v(a)))), exists(a, fn(bool, opt(v(a)))))
    holds(exists(a, fn(bool, opt(v(a)))), fn(bool, exists(a, opt(v(a)))))
    // and inward whatever its variance
    val hidden = pair(v(a), fn(v(a), int))
    holds(exists(a, fn(bool, hidden)), fn(bool, exists(a, hidden)))
    // b is covariant, so `exists x. x` is a witness for every a
    holds(forall(a, exists(b, pair(v(a), v(b)))), exists(b, forall(a, pair(v(a), v(b)))))
    // a contravariant argument turns the judgment around
    holds(ap(con("Sink"), exists(a, v(a))), ap(con("Sink"), int))
    // every kind has a meaning, so a forall is below an exists at any kind
    val k2 = Kind(Kind.Type.contra, Kind.Type.contra)
    holds(
      Type.forAll(NonEmptyList.of((g, k2), (a, Kind.Type)), ap(v(g), v(a), v(a))),
      Type.exists(NonEmptyList.one((f, k2)), forall(a, ap(v(f), v(a), v(a))))
    )
    holds(opt(int), Type.exists(NonEmptyList.one((f, Kind(Kind.Type.in))), ap(v(f), int)))
    // unused binders and the order of a block's binders don't matter
    holds(forall(a, int), int)
    holds(int, exists(a, int))
    holds(
      Type.forAll(NonEmptyList.of((a, Kind.Type), (b, Kind.Type)), pair(v(a), v(b))),
      Type.forAll(NonEmptyList.of((b, Kind.Type), (a, Kind.Type)), pair(v(a), v(b)))
    )
  }

  test("judgments that do not hold are refuted") {
    fails(int, str, Nil)
    fails(fn(int, int), forall(a, fn(v(a), v(a))), Nil)
    fails(exists(a, v(a)), int, Nil)
    fails(ap(con("Box"), int), ap(con("Box"), str), Nil)
    fails(ap(con("Sink"), int), ap(con("Sink"), exists(a, v(a))), Nil)
    fails(pair(v(a), v(b)), pair(v(b), v(a)), (a, Kind.Type) :: (b, Kind.Type) :: Nil)
    // the weaker alternation is not below the stronger one
    val iso = pair(fn(v(a), v(b)), fn(v(b), v(a)))
    fails(forall(a, exists(b, iso)), exists(b, forall(a, iso)), Nil)
    fails(Type.exists(NonEmptyList.one((f, Kind(Kind.Type.in))), ap(v(f), int)), opt(int), Nil)
    // Each call can hide its own type, and no one type fits them all
    // (issue 2586). Every monotone function on a chain preserves joins, so
    // only a lattice that is not a chain tells these apart.
    val hidden = pair(v(a), fn(v(a), int))
    fails(fn(bool, exists(a, hidden)), exists(a, fn(bool, hidden)), Nil)
  }

  // LiftForall follows a path of covariant arguments whatever their kinds,
  // so the forall here moves out through `G[..]`, an argument of F of kind
  // `👻* -> *`. A model where F were only monotone in that argument refutes
  // it: on the diamond, with F(const 0) = 0 and F = 1 elsewhere, G(x) the
  // constant x, and H taking the values 1 and 2, the left is 1 and the
  // right is F(const (1 ∧ 2)) = 0. So a covariant function preserves meets
  // at every kind of argument.
  test("a forall moves out through a covariant argument of a higher kind") {
    def named(name: String): Type.TyConst =
      Type.TyConst(Type.Const.Defined(TestUtils.testPackage, TypeName(name)))
    val kindOf: Map[Type.TyConst, Kind] = Map(
      named("F") -> Kind(Kind(Kind.Type.phantom).co),
      named("G") -> Kind(Kind.Type.co, Kind.Type.phantom),
      named("H") -> Kind(Kind.Type.in),
      Type.IntType -> Kind.Type
    )
    val local = new CounterModel(kindOf.get(_), identity, new CounterModel.Spaces)
    val outside = forall(a, ap(named("F"), ap(named("G"), ap(named("H"), v(a)))))
    val inside = ap(named("F"), ap(named("G"), forall(a, ap(named("H"), v(a)))))
    assertEquals(local.refute(outside, inside, Nil, new Random(7L), 5000), Verdict.NotRefuted)
    assertEquals(local.refute(inside, outside, Nil, new Random(7L), 5000), Verdict.NotRefuted)
    // and it is not that nothing is refuted with these constructors
    assert(local.refute(inside, ap(named("H"), int), Nil, new Random(7L), 5000).isRefuted)
  }

  // Scala.js runs these many times slower
  private val sampleSize = if (Platform.isScalaJvm) 400 else 60

  private def judgments(seed: Long, count: Int): List[SubtypeJudgmentGen.Judgment] = {
    val rnd = new Random(seed)
    val checker = new SubtypeProof.Checker(SubtypeJudgmentHunt.env)
    List.fill(count) {
      val gen = SubtypeJudgmentHunt.generator(new Random(rnd.nextLong()), SubtypeJudgmentGen.Config.default)
      gen.judgment(rnd.nextInt(3))
    }.filter(j => checker.validate(j.proof, j.left, j.right, j.scopeKinds).isRight)
  }

  private def show(j: SubtypeJudgmentGen.Judgment): String =
    s"${SubtypeJudgmentHunt.render(j.left)}  <:  ${SubtypeJudgmentHunt.render(j.right)}"

  // The argument that every rule of the checker holds in every model is in
  // CounterModel's comment. This checks it against the checker itself: each
  // of these judgments has a proof the checker accepts.
  test("no judgment the checker has a proof of is refuted") {
    val rnd = new Random(11L)
    val results = judgments(101L, sampleSize).map(j => (j, models.refute(j.left, j.right, j.scope.toList, rnd, 20)))
    val refuted = results.collect { case (j, r: Verdict.Refuted) => s"${show(j)}\n  $r\n  ${j.proof}" }
    assert(refuted.isEmpty, refuted.take(5).mkString("\n\n"))
    // most of them can be evaluated, so the check is not empty
    val evaluated = results.count(_._2 == Verdict.NotRefuted)
    assert(evaluated * 2 > results.length, s"$evaluated of ${results.length} were evaluated")
  }

  // What the models are for: a judgment refuted by one has no proof, so the
  // proof search of inference must not find one that replays.
  test("the proof search proves no refuted judgment") {
    val rnd = new Random(13L)
    val mutantRnd = new Random(17L)
    val candidates = judgments(202L, sampleSize).flatMap { j =>
      val reversed = j.copy(left = j.right, right = j.left, proof = SubtypeProof.Derivation.Same)
      val mutant = SubtypeJudgmentGen.mutate(mutantRnd, j, SubtypeJudgmentHunt.constructors).map {
        case (_, l, r) => j.copy(left = l, right = r, proof = SubtypeProof.Derivation.Same)
      }
      reversed :: mutant.toList
    }
    val refuted = candidates.filter(j => models.refute(j.left, j.right, j.scope.toList, rnd, 20).isRefuted)
    val proved = refuted.filter(j => SubtypeJudgmentHunt.typeOnly(j) == TypeOnly.Proved)
    assert(proved.isEmpty, proved.take(5).map(show).mkString("\n"))
    assert(refuted.length * 10 > candidates.length, s"${refuted.length} of ${candidates.length} were refuted")
  }
}
