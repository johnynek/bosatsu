package dev.bosatsu.rankn

import cats.data.{Chain, NonEmptyList, Writer}
import dev.bosatsu.{Kind, Variance}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll

class SubtypeProofTest extends munit.ScalaCheckSuite {
  import SubtypeProof.{Argument, Derivation, Step}

  private def nonEmpty[A](element: Gen[A]): Gen[NonEmptyList[A]] =
    for {
      head <- element
      size <- Gen.choose(0, 3)
      tail <- Gen.listOfN(size, element)
    } yield NonEmptyList(head, tail)

  private val genStep: Gen[Step] = Gen.oneOf(
    Gen.const(Step.Same),
    NTypeGen.genVariance.map(Step.Apply(_)),
    nonEmpty(NTypeGen.genDepth03).map(Step.ForallLeft(_)),
    nonEmpty(NTypeGen.genDepth03).map(Step.ExistsRight(_)),
    nonEmpty(NTypeGen.genBound).map(Step.ForallRight(_)),
    nonEmpty(NTypeGen.genBound).map(Step.ExistsLeft(_)),
    nonEmpty(Gen.choose(0, Type.MaxArity)).map(Step.LiftForall(_)),
    NTypeGen.genDepth03.map(Step.Rebase(_)),
    NTypeGen.genDepth03.map(Step.Trans(_))
  )

  private def genProof(depth: Int): Gen[SubtypeProof] =
    if (depth == 0) Gen.const(Derivation.Same)
    else {
      val child = genProof(depth - 1)
      genStep.flatMap {
        case Step.Same => Gen.const(Derivation.Same)
        case Step.Apply(v) =>
          val arg = v match {
            case Variance.Phantom => Gen.const(Argument.Phantom)
            case Variance.Covariant => child.map(Argument.Co(_))
            case Variance.Contravariant => child.map(Argument.Contra(_))
            case Variance.Invariant => Gen.zip(child, child).map(Argument.Invariant(_, _))
          }
          Gen.zip(child, arg).map(Derivation.Apply(_, _))
        case Step.ForallLeft(ts) => child.map(Derivation.ForallLeft(ts, _))
        case Step.ExistsRight(ts) => child.map(Derivation.ExistsRight(ts, _))
        case Step.ForallRight(ns) => child.map(Derivation.ForallRight(ns, _))
        case Step.ExistsLeft(ns) => child.map(Derivation.ExistsLeft(ns, _))
        case Step.LiftForall(path) => child.map(Derivation.LiftForall(path, _))
        case Step.Rebase(source) => child.map(Derivation.Rebase(source, _))
        case Step.Trans(middle) => Gen.zip(child, child).map { case (f, s) => Derivation.Trans(middle, f, s) }
      }
    }

  property("the hash of a proof agrees with structural equality") {
    val hash = SubtypeProof.structuralHash
    forAll(genProof(5), genProof(5)) { (a, b) =>
      assert(hash.eqv(a, a))
      assertEquals(hash.eqv(a, b), a.equals(b))
      if (a.equals(b)) assertEquals(hash.hash(a), hash.hash(b))
    }
  }

  property("witnesses lists what traverseWitnesses visits, in the same order and scopes") {
    forAll(genProof(5)) { proof =>
      val visited = SubtypeProof
        .traverseWitnesses[[x] =>> Writer[Chain[(Type, Set[Type.Var.Bound])], x]](proof) { (tpe, scope) =>
          Writer(Chain.one((tpe, scope)), tpe)
        }
        .written
        .toList
      assertEquals(SubtypeProof.witnesses(proof).toList, visited)
    }
  }

  test("an instance proof is built by matching, with the type variables in scope fixed") {
    import Derivation.{ExistsRight, ForallLeft, Same}
    val a = Type.Var.Bound("a")
    val b = Type.TyVar(Type.Var.Bound("b"))
    def fn(x: Type, y: Type): Type = Type.Fun(NonEmptyList.one(x), y)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a), b))
    val scope: Map[Type.Var.Bound, Kind] = Map(Type.Var.Bound("b") -> Kind.Type)
    def check(left: Type, right: Type, expected: SubtypeProof) = {
      assertEquals(SubtypeProof.exactInScope(left, right), Some(expected))
      assertEquals(expected.validate(TypeEnv.empty, left, right, scope), Right(()))
    }
    // b is free in both types: it is the b in scope, not a witness
    check(poly, fn(Type.IntType, b), ForallLeft(NonEmptyList.one(Type.IntType), Same))
    check(poly, fn(b, b), ForallLeft(NonEmptyList.one(b), Same))
    check(fn(b, b), Type.exists(List(a -> Kind.Type), fn(Type.TyVar(a), b)), ExistsRight(NonEmptyList.one(b), Same))
    // a free variable is not a witness for itself being another type
    assertEquals(SubtypeProof.exactInScope(fn(b, b), fn(Type.IntType, b)), None)
    // the matcher alone needs to be told the kind of b
    assertEquals(SubtypeProof.exact(poly, fn(Type.IntType, b)), None)
  }

  test("every type of kind Type is a subtype of Type.top") {
    import Derivation.{ExistsRight, Same}

    val env = TypeEnv.empty
    val pack: Type => SubtypeProof = t => ExistsRight(NonEmptyList.one(t), Same)
    val list = Type.TyApply(Type.ListType, Type.IntType)
    List[Type](Type.IntType, list, Type.Fun(NonEmptyList.one(list), Type.StrType), Type.top).foreach { t =>
      assertEquals(pack(t).validate(env, t, Type.top, Map.empty), Right(()))
    }
    // a constructor is not a type of values
    assert(pack(Type.ListType).validate(env, Type.ListType, Type.top, Map.empty).isLeft)
    // and top is not a subtype of the types below it
    assert(Same.validate(env, Type.top, Type.IntType, Map.empty).isLeft)
  }

  test("transitivity replays both premises through the middle type") {
    import Derivation.{ExistsRight, ForallLeft, Same, Trans}

    val a = Type.Var.Bound("a")
    val idAll = Type.forAll(NonEmptyList.one(a -> Kind.Type), Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a)))
    val idInt = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    val hidden = Type.exists(NonEmptyList.one(a -> Kind.Type), Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a)))
    val ints = NonEmptyList.one(Type.IntType: Type)
    val instantiate = ForallLeft(ints, Same)
    val hide = ExistsRight(ints, Same)
    val both: SubtypeProof = Trans(idInt, instantiate, hide)

    assertEquals(both.validate(TypeEnv.empty, idAll, hidden, Map.empty), Right(()))
    // each premise is checked against the stated middle type
    assert(Trans(Type.StrType, instantiate, hide).validate(TypeEnv.empty, idAll, hidden, Map.empty).isLeft)
    assert(Trans(idInt, Same, hide).validate(TypeEnv.empty, idAll, hidden, Map.empty).isLeft)
    assert(Trans(idInt, instantiate, Same).validate(TypeEnv.empty, idAll, hidden, Map.empty).isLeft)
    // the middle type is closed in the scope of the judgment
    val open = Type.Fun(NonEmptyList.one(Type.TyVar(Type.Var.Bound("b"))), Type.IntType)
    assert(Trans(open, instantiate, hide).validate(TypeEnv.empty, idAll, hidden, Map.empty).isLeft)
  }
}
