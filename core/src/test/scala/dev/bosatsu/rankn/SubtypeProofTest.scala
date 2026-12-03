package dev.bosatsu.rankn

import cats.data.{Chain, NonEmptyList, Writer}
import dev.bosatsu.{Kind, Variance}
import org.scalacheck.Gen
import org.scalacheck.Prop.forAll
import scala.annotation.tailrec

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

  /** How many premises a rule has. A proof's steps are in prefix order, so
    * this is what says where each premise ends.
    */
  private def premises(step: Step): Int =
    step match {
      case Step.Same => 0
      case Step.Apply(Variance.Phantom) => 1
      case Step.Apply(Variance.Covariant | Variance.Contravariant) => 2
      case Step.Apply(Variance.Invariant) => 3
      case Step.Trans(_) => 2
      case Step.ForallLeft(_) | Step.ExistsRight(_) | Step.ForallRight(_) |
          Step.ExistsLeft(_) | Step.LiftForall(_) | Step.Rebase(_) => 1
    }

  /** The inverse of SubtypeProof.steps: the one proof these steps are the
    * prefix order of. Left where they stop before a premise is given, or go
    * on after the proof is complete.
    */
  private def fromSteps(steps: List[Step]): Either[String, SubtypeProof] = {
    type Read[A] = Either[String, (A, List[Step])]

    // read one proof off the front, and return it with the steps after it
    def read(steps: List[Step]): Read[SubtypeProof] =
      steps match {
        case Nil => Left("the steps end where a premise is expected")
        case step :: rest =>
          def one(rule: SubtypeProof => SubtypeProof): Read[SubtypeProof] =
            read(rest).map { case (body, after) => (rule(body), after) }
          def two[A](from: List[Step])(rule: (SubtypeProof, SubtypeProof) => A): Read[A] =
            read(from).flatMap { case (first, mid) =>
              read(mid).map { case (second, after) => (rule(first, second), after) }
            }

          step match {
            case Step.Same => Right((Derivation.Same, rest))
            case Step.Apply(variance) =>
              read(rest).flatMap { case (prefix, args) =>
                val argument: Read[Argument[Type.Var.Bound]] = variance match {
                  case Variance.Phantom => Right((Argument.Phantom, args))
                  case Variance.Covariant =>
                    read(args).map { case (a, after) => (Argument.Co(a), after) }
                  case Variance.Contravariant =>
                    read(args).map { case (a, after) => (Argument.Contra(a), after) }
                  case Variance.Invariant => two(args)(Argument.Invariant(_, _))
                }
                argument.map { case (arg, after) => (Derivation.Apply(prefix, arg), after) }
              }
            case Step.ForallLeft(ws) => one(Derivation.ForallLeft(ws, _))
            case Step.ExistsRight(ws) => one(Derivation.ExistsRight(ws, _))
            case Step.ForallRight(ns) => one(Derivation.ForallRight(ns, _))
            case Step.ExistsLeft(ns) => one(Derivation.ExistsLeft(ns, _))
            case Step.LiftForall(path) => one(Derivation.LiftForall(path, _))
            case Step.Rebase(source) => one(Derivation.Rebase(source, _))
            case Step.Trans(middle) => two(rest)(Derivation.Trans(middle, _, _))
          }
      }

    read(steps).flatMap {
      case (proof, Nil) => Right(proof)
      case (_, extra) => Left(s"${extra.length} steps follow a complete proof")
    }
  }

  /** The steps of a proof that starts with as many of `steps` as one proof
    * can hold: stop where the proof is complete, and give every premise
    * still open at the end Same.
    */
  private def completed(steps: List[Step]): List[Step] = {
    @tailrec def loop(rest: List[Step], open: Int, acc: List[Step]): List[Step] =
      if (open == 0) acc.reverse
      else
        rest match {
          case Nil => acc.reverse ::: List.fill(open)(Step.Same)
          case step :: tail => loop(tail, open - 1 + premises(step), step :: acc)
        }

    loop(steps, 1, Nil)
  }

  property("steps and fromSteps round trip a proof") {
    forAll(genProof(5)) { proof =>
      assertEquals(fromSteps(SubtypeProof.steps(proof).toList), Right(proof))
    }
  }

  property("steps and fromSteps round trip a list of steps") {
    forAll(Gen.listOf(genStep)) { raw =>
      val steps = completed(raw)
      assertEquals(fromSteps(steps).map(SubtypeProof.steps(_).toList), Right(steps))
      // an arbitrary list is a proof only if it is already complete
      fromSteps(raw).foreach(proof => assertEquals(SubtypeProof.steps(proof).toList, raw))
      assertEquals(fromSteps(raw).isRight, raw == steps)
    }
  }

  property("the steps of a proof end where the proof does") {
    forAll(genProof(5), genStep) { (proof, extra) =>
      val steps = SubtypeProof.steps(proof).toList
      // no proper prefix is a proof, and nothing can follow one
      steps.inits.drop(1).foreach(prefix => assert(fromSteps(prefix).isLeft, prefix))
      assert(fromSteps(steps :+ extra).isLeft)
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

  test("Type.bottom is a subtype of every type of kind Type") {
    import Derivation.{ForallLeft, Same}

    val env = TypeEnv.empty
    val list = Type.TyApply(Type.ListType, Type.IntType)
    List[Type](Type.IntType, list, Type.Fun(NonEmptyList.one(list), Type.StrType), Type.top, Type.bottom).foreach { t =>
      val proof: SubtypeProof = ForallLeft(NonEmptyList.one(t), Same)
      assertEquals(proof.validate(env, Type.bottom, t, Map.empty), Right(()))
    }
    // and no type below it is one of them
    assert(Same.validate(env, Type.IntType, Type.bottom, Map.empty).isLeft)
  }

  test("a failed replay says which rule failed and on which judgment") {
    import Derivation.{Apply, ExistsLeft, ForallLeft, LiftForall, Rebase, Same, Trans}
    import SubtypeProof.Failure
    import Failure.Detail

    val env = TypeEnv.empty
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    val idAll = Type.forAll(NonEmptyList.one(a -> Kind.Type), fn(Type.TyVar(a), Type.TyVar(a)))
    val idInt = fn(Type.IntType, Type.IntType)
    val hidden = Type.exists(NonEmptyList.one(a -> Kind.Type), fn(Type.TyVar(a), Type.IntType))
    val ints = Type.TyApply(Type.ListType, Type.IntType)
    val strs = Type.TyApply(Type.ListType, Type.StrType)
    val one = NonEmptyList.one(Type.IntType: Type)

    def failure(proof: SubtypeProof, left: Type, right: Type, scope: Map[Type.Var.Bound, Kind] = Map.empty) =
      proof.validate(env, left, right, scope) match {
        case Left(f)   =>
          // every failure can be shown
          assert(f.message.contains(f.detail.message), f.message)
          f
        case Right(()) => fail(s"expected $proof to fail")
      }

    assertEquals(failure(Same, Type.IntType, Type.StrType), Failure(Type.IntType, Type.StrType, Detail.TypesDisagree))
    // the failure is at the premise that failed, not at the root
    assertEquals(
      failure(Apply(Same, Argument.Co(Same)), ints, strs),
      Failure(Type.IntType, Type.StrType, Detail.TypesDisagree)
    )
    // List is covariant, and the two applications are the judgment
    assertEquals(
      failure(Apply(Same, Argument.Contra(Same)), ints, strs),
      Failure(ints, strs, Detail.ArgumentVariance(Variance.Covariant, Variance.Contravariant))
    )
    assertEquals(
      failure(Apply(Same, Argument.Phantom), ints, strs).detail,
      Detail.ArgumentVariance(Variance.Covariant, Variance.Phantom)
    )
    // Int is not applied to anything
    val intOfInt = Type.TyApply(Type.IntType, Type.IntType)
    assertEquals(failure(Same, intOfInt, intOfInt).detail, Detail.IllKinded(intOfInt))
    assertEquals(
      failure(ForallLeft(one, Same), Type.IntType, Type.IntType).detail,
      Detail.RuleMismatch(Step.ForallLeft(one))
    )
    assertEquals(
      failure(ForallLeft(NonEmptyList.one(Type.TyVar(b)), Same), idAll, idInt).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    failure(ForallLeft(NonEmptyList.one(Type.ListType), Same), idAll, idInt).detail match {
      case Detail.WitnessKind(Type.ListType, Kind.Type, found) => assertEquals(found, Kind(Kind.Type.co))
      case other                                               => fail(s"expected a kind mismatch: $other")
    }
    assertEquals(
      failure(ForallLeft(NonEmptyList.of(Type.IntType, Type.IntType), Same), idAll, idInt).detail,
      Detail.TooManyBinders(2, 1)
    )
    // b is already a type here
    assertEquals(
      failure(ExistsLeft(NonEmptyList.one(b), Same), hidden, fn(Type.TyVar(b), Type.IntType), Map(b -> Kind.Type)).detail,
      Detail.BindersNotFresh(NonEmptyList.one(b))
    )
    assertEquals(
      failure(LiftForall(NonEmptyList.one(0), Same), ints, ints).detail,
      Detail.NoCovariantForall(NonEmptyList.one(0))
    )
    assertEquals(failure(Rebase(Type.StrType, Same), Type.IntType, Type.StrType).detail, Detail.NotPrenexEquivalent(Type.StrType))
    assertEquals(
      failure(Trans(Type.TyVar(b), Same, Same), Type.IntType, Type.IntType).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    assertEquals(failure(Same, Type.TyVar(b), Type.IntType).detail, Detail.OutOfScope(Type.TyVar(b)))
    // Dict is invariant in its first argument, and List is covariant
    assertEquals(
      failure(Apply(Same, Argument.Co(Same)), Type.TyApply(Type.DictType, Type.IntType), ints).detail,
      Detail.ApplicationKinds(Some(Kind(Kind.Type.in, Kind.Type.co)), Some(Kind(Kind.Type.co)))
    )
  }

  test("prenexEquivalent holds for one type with its quantifiers in other places") {
    val env = TypeEnv.empty
    val checker = new SubtypeProof.Checker(env)
    val a = Type.Var.Bound("a")
    val ta = Type.TyVar(a)
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def all(t: Type): Type = Type.forAll(NonEmptyList.one(a -> Kind.Type), t)
    def some(t: Type): Type = Type.exists(NonEmptyList.one(a -> Kind.Type), t)
    def list(t: Type): Type = Type.TyApply(Type.ListType, t)
    def equivalent(l: Type, r: Type): Boolean =
      SubtypeProof.prenexEquivalent(l, r, checker.kindIn(Map.empty), env.normalizeAliasHead)

    assert(equivalent(fn(Type.IntType, all(fn(ta, ta))), all(fn(Type.IntType, fn(ta, ta)))))
    assert(equivalent(list(all(fn(ta, ta))), all(list(fn(ta, ta)))))
    assert(equivalent(fn(Type.UnitType, some(list(ta))), some(fn(Type.UnitType, list(ta)))))

    // a forall in a contravariant position
    assert(!equivalent(fn(all(fn(ta, ta)), Type.IntType), all(fn(fn(ta, ta), Type.IntType))))
    // an exists whose variable is not covariant in its body
    val pkg = Type.Tuple(List(ta, fn(ta, Type.IntType)))
    assert(!equivalent(fn(Type.BoolType, some(pkg)), some(fn(Type.BoolType, pkg))))
    // a subtype is not the same type
    assert(!equivalent(all(fn(ta, ta)), fn(Type.IntType, Type.IntType)))
  }
}
