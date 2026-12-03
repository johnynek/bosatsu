package dev.bosatsu.rankn

import cats.data.NonEmptyList
import dev.bosatsu.{Identifier, Kind, PackageMap, PackageName, Pattern}

import Identifier.{Constructor, Name}

class PatternProofTest extends munit.FunSuite {
  private type Pat = Pattern[(PackageName, Constructor), Type]

  private val env = PackageMap.predefCompiled.types
  private val checker = new SubtypeProof.Checker(env)
  private val search = new ProofSearch(env)
  private val expand = Type.rewriteDeep(env.normalizeAliasHead, preserveQuantifierOrder = true)

  private val tuple2: (PackageName, Constructor) = (PackageName.PredefName, Constructor("Tuple2"))
  private def v(n: String): Type = Type.TyVar(Type.Var.Bound(n))
  private def fn(a: Type, b: Type): Type = Type.Fun(NonEmptyList.one(a), b)
  private def pair(a: Type, b: Type): Type = Type.Tuple(List(a, b))
  private def exists(n: String, in: Type): Type =
    Type.exists(NonEmptyList.one((Type.Var.Bound(n), Kind.Type)), in)
  private def forall(n: String, in: Type): Type =
    Type.forAll(NonEmptyList.one((Type.Var.Bound(n), Kind.Type)), in)
  private def bind(n: String, t: Type): Pat = Pattern.Annotation(Pattern.Var(Name(n)), t)
  private def tuple(a: Pat, b: Pat): Pat = Pattern.PositionalStruct(tuple2, List(a, b))

  private def coerces(scrutinee: Type, pattern: Pat): Boolean =
    PatternProof.coerces(scrutinee, pattern, env.typeConstructors.get, checker.kindIn(Map.empty), env.normalizeAliasHead)

  // what a branch learns from a proof that the search found and the checker accepts
  private def opened(from: Type, to: Type): Option[PatternProof.Opened] =
    search.pattern(from, to, Map.empty).map { proof =>
      proof.validate(checker, from, to, Map.empty, expand) match {
        case Right(o)  => o
        case Left(err) => fail(s"the search found a proof the checker rejects: $err")
      }
    }

  test("an annotation that repeats the type it annotates changes nothing") {
    val scrutinee = pair(Type.IntType, Type.StrType)
    assert(!coerces(scrutinee, tuple(bind("x", Type.IntType), bind("y", Type.StrType))))
    assert(!coerces(scrutinee, bind("p", scrutinee)))
    assert(!coerces(scrutinee, tuple(Pattern.WildCard, Pattern.Var(Name("y")))))
    // a field keeps the quantifier of the value it came from
    val packed = exists("a", pair(v("a"), fn(v("a"), Type.IntType)))
    assert(!coerces(packed, tuple(bind("x", exists("a", v("a"))), Pattern.WildCard)))
  }

  test("an annotation that names a hidden type or picks an instance changes the type") {
    val packed = exists("a", pair(v("a"), fn(v("a"), Type.IntType)))
    assert(coerces(packed, tuple(bind("x", v("h")), bind("f", fn(v("h"), Type.IntType)))))
    assert(coerces(packed, tuple(Pattern.WildCard, bind("f", fn(v("h"), Type.IntType)))))

    val id = forall("a", fn(v("a"), v("a")))
    assert(coerces(id, bind("f", fn(Type.IntType, Type.IntType))))
    assert(coerces(pair(id, Type.IntType), tuple(bind("f", fn(Type.IntType, Type.IntType)), Pattern.WildCard)))
  }

  test("a name for a nullary constructor gets its scheme") {
    val ints = Type.TyApply(Type.ListType, Type.IntType)
    assert(coerces(ints, Pattern.Named(Name("empty"), Pattern.ListPat(Nil))))
    assert(!coerces(ints, Pattern.Named(Name("all"), Pattern.WildCard)))
  }

  test("a pattern that cannot be typed is reported as changing types") {
    val unknown: Pat = Pattern.PositionalStruct((PackageName.PredefName, Constructor("NoSuchConstructor")),
      List(bind("x", Type.IntType)))
    assert(coerces(Type.IntType, unknown))
    assert(coerces(Type.IntType, tuple(bind("x", Type.IntType), Pattern.WildCard)))
  }

  test("matching the two types gives the proof the search finds, where it gives one") {
    val h = Type.Var.Bound("h")
    def slots(from: Type, to: Type) = (
      PatternProof.matched(from, to, Map.empty, expand).map(_.slots),
      search.pattern(from, to, Map.empty).map(_.slots)
    )
    val packed = exists("a", fn(v("a"), Type.IntType))
    val poly = forall("b", exists("a", fn(v("b"), v("a"))))
    val id = forall("a", fn(v("a"), v("a")))
    List(
      (packed, fn(v("h"), Type.IntType), List[Type](Type.TyVar(h))),
      (poly, fn(Type.IntType, v("h")), List[Type](Type.IntType, Type.TyVar(h))),
      (id, fn(Type.IntType, Type.IntType), Nil)
    ).foreach { case (from, to, expected) =>
      assertEquals(slots(from, to), (Some(expected), Some(expected)))
      val proof = PatternProof.matched(from, to, Map.empty, expand).getOrElse(fail("no proof"))
      assert(proof.validate(checker, from, to, Map.empty, expand).isRight)
    }
    // neither finds one for an annotation the scrutinee cannot be used at
    assertEquals(slots(Type.IntType, Type.StrType), (None, None))
    assertEquals(slots(exists("a", pair(v("a"), v("a"))), pair(v("h"), v("k"))), (None, None))
  }

  test("the search names existential slots and instantiates universals") {
    val h = Type.Var.Bound("h")
    val packed = exists("a", fn(v("a"), Type.IntType))
    assertEquals(
      opened(packed, fn(v("h"), Type.IntType)).map(_.slots),
      Some(Map(Type.Var.Bound("a") -> (h, Kind.Type)))
    )

    // forall b. exists a. b -> a, used at b = Int with a named h
    val poly = forall("b", exists("a", fn(v("b"), v("a"))))
    val used = opened(poly, fn(Type.IntType, v("h")))
    assertEquals(used.map(_.slots), Some(Map(Type.Var.Bound("a") -> (h, Kind.Type))))
    assertEquals(used.map(_.instantiations), Some(Map[Type.Var.Bound, Type](Type.Var.Bound("b") -> Type.IntType)))

    // an ordinary subtype needs no slots
    val id = forall("a", fn(v("a"), v("a")))
    assertEquals(opened(id, fn(Type.IntType, Type.IntType)), Some(PatternProof.Opened.empty))
  }

  test("the search finds nothing for an annotation the scrutinee cannot be used at") {
    assertEquals(search.pattern(Type.IntType, Type.StrType, Map.empty).map(_.slots), None)
    // one hidden type cannot be two names
    val packed = exists("a", pair(v("a"), v("a")))
    assertEquals(search.pattern(packed, pair(v("h"), v("k")), Map.empty).map(_.slots), None)
    // nor a type the branch already knows
    assertEquals(search.pattern(packed, pair(Type.IntType, Type.IntType), Map.empty).map(_.slots), None)
  }

  test("a proof that does not fit says which part is wrong") {
    import PatternProof.Failure

    val b = Type.Var.Bound("b")
    val packed = exists("a", fn(v("a"), Type.IntType))
    val named = fn(v("h"), Type.IntType)
    val naming = PatternProof.matched(packed, named, Map.empty, expand).getOrElse(fail("no proof"))

    // Int hides no type for h to name
    assertEquals(
      naming.validate(checker, Type.IntType, named, Map.empty, expand),
      Left(Failure.Binders(Type.IntType, naming.slots))
    )
    // h is already a type of another kind
    assertEquals(
      naming.validate(checker, packed, named, Map(Type.Var.Bound("h") -> Kind(Kind.Type.co)), expand),
      Left(Failure.Binders(packed, naming.slots))
    )
    // the slots are right and the rest of the proof is for another type
    naming.validate(checker, packed, fn(v("h"), Type.StrType), Map.empty, expand) match {
      case Left(Failure.Residual(inner)) =>
        assertEquals(inner.detail, SubtypeProof.Failure.Detail.TypesDisagree)
      case other => fail(s"expected the subtype proof to fail: $other")
    }

    // forall x. exists a. x -> a, used at x = b where b is in scope
    val poly = forall("x", exists("a", fn(v("x"), v("a"))))
    val used = fn(v("b"), v("h"))
    val scope = Map(b -> Kind.Type)
    val instance = PatternProof.matched(poly, used, scope, expand).getOrElse(fail("no proof"))
    assert(instance.validate(checker, poly, used, scope, expand).isRight)
    // and b is not a type where it is not in scope
    assertEquals(
      instance.validate(checker, poly, used, Map.empty, expand),
      Left(Failure.Witness(Type.TyVar(b), Kind.Type))
    )
    List(
      Failure.Binders(packed, naming.slots),
      Failure.Witness(Type.TyVar(b), Kind.Type)
    ).foreach(f => assert(f.message.nonEmpty))
  }

  test("one owner cannot instantiate a universal at two types") {
    val x = Type.Var.Bound("x")
    val y = Type.Var.Bound("y")
    def same(l: Type, r: Type): Boolean = l.sameAs(r)

    assertEquals(PatternProof.conflict[Int](Nil, same), None)
    // two fields of one value agree, and name different universals
    assertEquals(
      PatternProof.conflict(
        List((1, List(x -> Type.IntType)), (1, List(x -> Type.IntType, y -> Type.StrType))),
        same
      ),
      None
    )
    // another value can pick another type
    assertEquals(
      PatternProof.conflict(List((1, List(x -> Type.IntType)), (2, List(x -> Type.StrType))), same),
      None
    )
    assertEquals(
      PatternProof.conflict(
        List((1, List(x -> Type.IntType)), (2, List(x -> Type.IntType)), (1, List(x -> Type.StrType))),
        same
      ),
      Some((1, x, Type.IntType, Type.StrType))
    )
  }
}
