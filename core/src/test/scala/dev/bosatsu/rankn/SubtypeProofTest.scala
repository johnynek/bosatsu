package dev.bosatsu.rankn

import cats.data.{Chain, NonEmptyList, Writer}
import dev.bosatsu.{Kind, PackageMap, Variance}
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
        case Step.Same     => Gen.const(Derivation.Same)
        case Step.Apply(v) =>
          val arg = v match {
            case Variance.Phantom       => Gen.const(Argument.Phantom)
            case Variance.Covariant     => child.map(Argument.Co(_))
            case Variance.Contravariant => child.map(Argument.Contra(_))
            case Variance.Invariant     =>
              Gen.zip(child, child).map(Argument.Invariant(_, _))
          }
          Gen.zip(child, arg).map(Derivation.Apply(_, _))
        case Step.ForallLeft(ts)   => child.map(Derivation.ForallLeft(ts, _))
        case Step.ExistsRight(ts)  => child.map(Derivation.ExistsRight(ts, _))
        case Step.ForallRight(ns)  => child.map(Derivation.ForallRight(ns, _))
        case Step.ExistsLeft(ns)   => child.map(Derivation.ExistsLeft(ns, _))
        case Step.LiftForall(path) => child.map(Derivation.LiftForall(path, _))
        case Step.Rebase(source)   => child.map(Derivation.Rebase(source, _))
        case Step.Trans(middle)    =>
          Gen.zip(child, child).map { case (f, s) =>
            Derivation.Trans(middle, f, s)
          }
      }
    }

  /** How many premises a rule has. A proof's steps are in prefix order, so this
    * is what says where each premise ends.
    */
  private def premises(step: Step): Int =
    step match {
      case Step.Same                                               => 0
      case Step.Apply(Variance.Phantom)                            => 1
      case Step.Apply(Variance.Covariant | Variance.Contravariant) => 2
      case Step.Apply(Variance.Invariant)                          => 3
      case Step.Trans(_)                                           => 2
      case Step.ForallLeft(_) | Step.ExistsRight(_) | Step.ForallRight(_) |
          Step.ExistsLeft(_) | Step.LiftForall(_) | Step.Rebase(_) =>
        1
    }

  /** The inverse of SubtypeProof.steps: the one proof these steps are the
    * prefix order of. Left where they stop before a premise is given, or go on
    * after the proof is complete.
    */
  private def fromSteps(steps: List[Step]): Either[String, SubtypeProof] = {
    type Read[A] = Either[String, (A, List[Step])]

    // read one proof off the front, and return it with the steps after it
    def read(steps: List[Step]): Read[SubtypeProof] =
      steps match {
        case Nil          => Left("the steps end where a premise is expected")
        case step :: rest =>
          def one(rule: SubtypeProof => SubtypeProof): Read[SubtypeProof] =
            read(rest).map { case (body, after) => (rule(body), after) }
          def two[A](
              from: List[Step]
          )(rule: (SubtypeProof, SubtypeProof) => A): Read[A] =
            read(from).flatMap { case (first, mid) =>
              read(mid).map { case (second, after) =>
                (rule(first, second), after)
              }
            }

          step match {
            case Step.Same            => Right((Derivation.Same, rest))
            case Step.Apply(variance) =>
              read(rest).flatMap { case (prefix, args) =>
                val argument: Read[Argument[Type.Var.Bound]] = variance match {
                  case Variance.Phantom   => Right((Argument.Phantom, args))
                  case Variance.Covariant =>
                    read(args).map { case (a, after) =>
                      (Argument.Co(a), after)
                    }
                  case Variance.Contravariant =>
                    read(args).map { case (a, after) =>
                      (Argument.Contra(a), after)
                    }
                  case Variance.Invariant => two(args)(Argument.Invariant(_, _))
                }
                argument.map { case (arg, after) =>
                  (Derivation.Apply(prefix, arg), after)
                }
              }
            case Step.ForallLeft(ws)   => one(Derivation.ForallLeft(ws, _))
            case Step.ExistsRight(ws)  => one(Derivation.ExistsRight(ws, _))
            case Step.ForallRight(ns)  => one(Derivation.ForallRight(ns, _))
            case Step.ExistsLeft(ns)   => one(Derivation.ExistsLeft(ns, _))
            case Step.LiftForall(path) => one(Derivation.LiftForall(path, _))
            case Step.Rebase(source)   => one(Derivation.Rebase(source, _))
            case Step.Trans(middle) => two(rest)(Derivation.Trans(middle, _, _))
          }
      }

    read(steps).flatMap {
      case (proof, Nil) => Right(proof)
      case (_, extra) => Left(s"${extra.length} steps follow a complete proof")
    }
  }

  /** The steps of a proof that starts with as many of `steps` as one proof can
    * hold: stop where the proof is complete, and give every premise still open
    * at the end Same.
    */
  private def completed(steps: List[Step]): List[Step] = {
    @tailrec def loop(
        rest: List[Step],
        open: Int,
        acc: List[Step]
    ): List[Step] =
      if (open == 0) acc.reverse
      else
        rest match {
          case Nil          => acc.reverse ::: List.fill(open)(Step.Same)
          case step :: tail =>
            loop(tail, open - 1 + premises(step), step :: acc)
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
      assertEquals(
        fromSteps(steps).map(SubtypeProof.steps(_).toList),
        Right(steps)
      )
      // an arbitrary list is a proof only if it is already complete
      fromSteps(raw).foreach(proof =>
        assertEquals(SubtypeProof.steps(proof).toList, raw)
      )
      assertEquals(fromSteps(raw).isRight, raw == steps)
    }
  }

  property("the steps of a proof end where the proof does") {
    forAll(genProof(5), genStep) { (proof, extra) =>
      val steps = SubtypeProof.steps(proof).toList
      // no proper prefix is a proof, and nothing can follow one
      steps.inits
        .drop(1)
        .foreach(prefix => assert(fromSteps(prefix).isLeft, prefix))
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

  property(
    "witnesses lists what traverseWitnesses visits, in the same order and scopes"
  ) {
    forAll(genProof(5)) { proof =>
      val visited = SubtypeProof
        .traverseWitnesses[[x] =>> Writer[Chain[
          (Type, Set[Type.Var.Bound])
        ], x]](proof) { (tpe, scope) =>
          Writer(Chain.one((tpe, scope)), tpe)
        }
        .written
        .toList
      assertEquals(SubtypeProof.witnesses(proof).toList, visited)
    }
  }

  test("Rebase validates the stable form after deep quantifier hoisting") {
    import Derivation.{Rebase, Same}

    def parse(input: String): Type =
      Type.fullyResolvedParser
        .parseAll(input)
        .fold(err => fail(err.toString), identity)

    val input = parse("exists f: +* -> *. f[f[exists u. forall a. a]]")
    // Lifting a through the outer application would put it in the
    // leading forall block and let the choice of f depend on a.
    val expected = parse("exists f: +* -> *, u. f[forall a. f[a]]")

    assertEquals(
      Rebase(expected, Same)
        .validate(TypeEnv.empty, input, expected, Map.empty),
      Right(())
    )
    val reordered = parse("forall a. exists f: +* -> *, u. f[f[a]]")
    assertEquals(
      Rebase(reordered, Same)
        .validate(TypeEnv.empty, input, reordered, Map.empty)
        .left
        .map(_.detail),
      Left(SubtypeProof.Failure.Detail.NotPrenexEquivalent(reordered))
    )
  }

  test(
    "an instance proof is built by matching, with the type variables in scope fixed"
  ) {
    import Derivation.{ExistsRight, ForallLeft, Same}
    val a = Type.Var.Bound("a")
    val b = Type.TyVar(Type.Var.Bound("b"))
    def fn(x: Type, y: Type): Type = Type.Fun(NonEmptyList.one(x), y)
    val poly = Type.forAll(List(a -> Kind.Type), fn(Type.TyVar(a), b))
    val scope: Map[Type.Var.Bound, Kind] = Map(Type.Var.Bound("b") -> Kind.Type)
    def check(left: Type, right: Type, expected: SubtypeProof) = {
      assertEquals(SubtypeProof.exactInScope(left, right), Some(expected))
      assertEquals(
        expected.validate(TypeEnv.empty, left, right, scope),
        Right(())
      )
    }
    // b is free in both types: it is the b in scope, not a witness
    check(
      poly,
      fn(Type.IntType, b),
      ForallLeft(NonEmptyList.one(Type.IntType), Same)
    )
    check(poly, fn(b, b), ForallLeft(NonEmptyList.one(b), Same))
    check(
      fn(b, b),
      Type.exists(List(a -> Kind.Type), fn(Type.TyVar(a), b)),
      ExistsRight(NonEmptyList.one(b), Same)
    )
    // a free variable is not a witness for itself being another type
    assertEquals(SubtypeProof.exactInScope(fn(b, b), fn(Type.IntType, b)), None)
    // the matcher alone needs to be told the kind of b
    assertEquals(SubtypeProof.exact(poly, fn(Type.IntType, b)), None)
  }

  test("an instance proof gives no witness to a binder its body doesn't use") {
    import Derivation.{ExistsRight, ForallLeft, Rebase, Same, Trans}
    val (a, u) = (Type.Var.Bound("a"), Type.Var.Bound("u"))
    // no constructor in an empty TypeEnv has this kind, so no closed type
    // could stand for u
    val noType = Kind(Kind.Type.contra, Kind.Type.contra, Kind.Type.contra)
    val fn = Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a))
    val intFn = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    def check(left: Type, right: Type, expected: SubtypeProof) = {
      assertEquals(SubtypeProof.exactInScope(left, right), Some(expected))
      assertEquals(
        expected.validate(TypeEnv.empty, left, right, Map.empty),
        Right(())
      )
    }
    List(Kind.Type, Kind(Kind.Type.co), noType).foreach { k =>
      // u first in the block, where ForallLeft would read a witness for it
      val left = Type.forAll(List(u -> k, a -> Kind.Type), fn)
      check(
        left,
        intFn,
        Rebase(
          Type.forAll(List(a -> Kind.Type), fn),
          ForallLeft(NonEmptyList.one(Type.IntType), Same)
        )
      )
      val right = Type.exists(List(u -> k, a -> Kind.Type), fn)
      check(
        intFn,
        right,
        Trans(
          Type.exists(List(a -> Kind.Type), fn),
          ExistsRight(NonEmptyList.one(Type.IntType), Same),
          Same
        )
      )
    }
    // every binder unused: nothing to choose
    assertEquals(
      SubtypeProof.exactInScope(Type.forAll(List(u -> noType), intFn), intFn),
      None
    )
  }

  test("every type of kind Type is a subtype of Type.top") {
    import Derivation.{ExistsRight, Same}

    val env = TypeEnv.empty
    val pack: Type => SubtypeProof = t => ExistsRight(NonEmptyList.one(t), Same)
    val list = Type.TyApply(Type.ListType, Type.IntType)
    List[Type](
      Type.IntType,
      list,
      Type.Fun(NonEmptyList.one(list), Type.StrType),
      Type.top
    ).foreach { t =>
      assertEquals(pack(t).validate(env, t, Type.top, Map.empty), Right(()))
    }
    // a constructor is not a type of values
    assert(
      pack(Type.ListType)
        .validate(env, Type.ListType, Type.top, Map.empty)
        .isLeft
    )
    // and top is not a subtype of the types below it
    assert(Same.validate(env, Type.top, Type.IntType, Map.empty).isLeft)
  }

  test("transitivity replays both premises through the middle type") {
    import Derivation.{ExistsRight, ForallLeft, Same, Trans}

    val a = Type.Var.Bound("a")
    val idAll = Type.forAll(
      NonEmptyList.one(a -> Kind.Type),
      Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a))
    )
    val idInt = Type.Fun(NonEmptyList.one(Type.IntType), Type.IntType)
    val hidden = Type.exists(
      NonEmptyList.one(a -> Kind.Type),
      Type.Fun(NonEmptyList.one(Type.TyVar(a)), Type.TyVar(a))
    )
    val ints = NonEmptyList.one(Type.IntType: Type)
    val instantiate = ForallLeft(ints, Same)
    val hide = ExistsRight(ints, Same)
    val both: SubtypeProof = Trans(idInt, instantiate, hide)

    assertEquals(
      both.validate(TypeEnv.empty, idAll, hidden, Map.empty),
      Right(())
    )
    // each premise is checked against the stated middle type
    assert(
      Trans(Type.StrType, instantiate, hide)
        .validate(TypeEnv.empty, idAll, hidden, Map.empty)
        .isLeft
    )
    assert(
      Trans(idInt, Same, hide)
        .validate(TypeEnv.empty, idAll, hidden, Map.empty)
        .isLeft
    )
    assert(
      Trans(idInt, instantiate, Same)
        .validate(TypeEnv.empty, idAll, hidden, Map.empty)
        .isLeft
    )
    // the middle type is closed in the scope of the judgment
    val open =
      Type.Fun(NonEmptyList.one(Type.TyVar(Type.Var.Bound("b"))), Type.IntType)
    assert(
      Trans(open, instantiate, hide)
        .validate(TypeEnv.empty, idAll, hidden, Map.empty)
        .isLeft
    )
  }

  test("Type.bottom is a subtype of every type of kind Type") {
    import Derivation.{ForallLeft, Same}

    val env = TypeEnv.empty
    val list = Type.TyApply(Type.ListType, Type.IntType)
    List[Type](
      Type.IntType,
      list,
      Type.Fun(NonEmptyList.one(list), Type.StrType),
      Type.top,
      Type.bottom
    ).foreach { t =>
      val proof: SubtypeProof = ForallLeft(NonEmptyList.one(t), Same)
      assertEquals(proof.validate(env, Type.bottom, t, Map.empty), Right(()))
    }
    // and no type below it is one of them
    assert(Same.validate(env, Type.IntType, Type.bottom, Map.empty).isLeft)
  }

  test("a failed replay says which rule failed and on which judgment") {
    import Derivation.{
      Apply,
      ExistsLeft,
      ForallLeft,
      LiftForall,
      Rebase,
      Same,
      Trans
    }
    import SubtypeProof.Failure
    import Failure.Detail

    val env = TypeEnv.empty
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    val idAll = Type.forAll(
      NonEmptyList.one(a -> Kind.Type),
      fn(Type.TyVar(a), Type.TyVar(a))
    )
    val idInt = fn(Type.IntType, Type.IntType)
    val hidden = Type.exists(
      NonEmptyList.one(a -> Kind.Type),
      fn(Type.TyVar(a), Type.IntType)
    )
    val ints = Type.TyApply(Type.ListType, Type.IntType)
    val strs = Type.TyApply(Type.ListType, Type.StrType)
    val one = NonEmptyList.one(Type.IntType: Type)

    def failure(
        proof: SubtypeProof,
        left: Type,
        right: Type,
        scope: Map[Type.Var.Bound, Kind] = Map.empty
    ) =
      proof.validate(env, left, right, scope) match {
        case Left(f) =>
          // every failure can be shown
          assert(f.message.contains(f.detail.message), f.message)
          f
        case Right(()) => fail(s"expected $proof to fail")
      }

    assertEquals(
      failure(Same, Type.IntType, Type.StrType),
      Failure(Type.IntType, Type.StrType, Detail.TypesDisagree)
    )
    // the failure is at the premise that failed, not at the root
    assertEquals(
      failure(Apply(Same, Argument.Co(Same)), ints, strs),
      Failure(Type.IntType, Type.StrType, Detail.TypesDisagree)
    )
    // List is covariant, and the two applications are the judgment
    assertEquals(
      failure(Apply(Same, Argument.Contra(Same)), ints, strs),
      Failure(
        ints,
        strs,
        Detail.ArgumentVariance(Variance.Covariant, Variance.Contravariant)
      )
    )
    assertEquals(
      failure(Apply(Same, Argument.Phantom), ints, strs).detail,
      Detail.ArgumentVariance(Variance.Covariant, Variance.Phantom)
    )
    // Int is not applied to anything
    val intOfInt = Type.TyApply(Type.IntType, Type.IntType)
    assertEquals(
      failure(Same, intOfInt, intOfInt).detail,
      Detail.IllKinded(intOfInt)
    )
    assertEquals(
      failure(ForallLeft(one, Same), Type.IntType, Type.IntType).detail,
      Detail.RuleMismatch(Step.ForallLeft(one))
    )
    assertEquals(
      failure(
        ForallLeft(NonEmptyList.one(Type.TyVar(b)), Same),
        idAll,
        idInt
      ).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    failure(
      ForallLeft(NonEmptyList.one(Type.ListType), Same),
      idAll,
      idInt
    ).detail match {
      case Detail.WitnessKind(Type.ListType, Kind.Type, found) =>
        assertEquals(found, Kind(Kind.Type.co))
      case other => fail(s"expected a kind mismatch: $other")
    }
    assertEquals(
      failure(
        ForallLeft(NonEmptyList.of(Type.IntType, Type.IntType), Same),
        idAll,
        idInt
      ).detail,
      Detail.TooManyBinders(2, 1)
    )
    // b is already a type here
    assertEquals(
      failure(
        ExistsLeft(NonEmptyList.one(b), Same),
        hidden,
        fn(Type.TyVar(b), Type.IntType),
        Map(b -> Kind.Type)
      ).detail,
      Detail.BindersNotFresh(NonEmptyList.one(b))
    )
    assertEquals(
      failure(LiftForall(NonEmptyList.one(0), Same), ints, ints).detail,
      Detail.NoCovariantForall(NonEmptyList.one(0))
    )
    assertEquals(
      failure(Rebase(Type.StrType, Same), Type.IntType, Type.StrType).detail,
      Detail.NotPrenexEquivalent(Type.StrType)
    )
    assertEquals(
      failure(
        Trans(Type.TyVar(b), Same, Same),
        Type.IntType,
        Type.IntType
      ).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    assertEquals(
      failure(Same, Type.TyVar(b), Type.IntType).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    // Dict is invariant in its first argument, and List is covariant
    assertEquals(
      failure(
        Apply(Same, Argument.Co(Same)),
        Type.TyApply(Type.DictType, Type.IntType),
        ints
      ).detail,
      Detail.ApplicationKinds(
        Some(Kind(Kind.Type.in, Kind.Type.co)),
        Some(Kind(Kind.Type.co))
      )
    )
    // a skolem belongs to an inference run, and no proof can name one
    val skolem: Type =
      Type.TyVar(Type.Var.Skolem("s", Kind.Type, existential = false, 0L))
    assertEquals(
      failure(Same, skolem, Type.IntType).detail,
      Detail.OutOfScope(skolem)
    )
    // a type the proof supplies has to be in scope and have a kind
    assertEquals(
      failure(Trans(intOfInt, Same, Same), Type.IntType, Type.IntType).detail,
      Detail.IllKinded(intOfInt)
    )
    assertEquals(
      failure(Rebase(Type.TyVar(b), Same), Type.IntType, Type.IntType).detail,
      Detail.OutOfScope(Type.TyVar(b))
    )
    // the proof for the constructor fails before its argument is looked at
    assertEquals(
      failure(Apply(ForallLeft(one, Same), Argument.Co(Same)), ints, strs),
      Failure(
        Type.ListType,
        Type.ListType,
        Detail.RuleMismatch(Step.ForallLeft(one))
      )
    )
    // and the first direction of an invariant argument fails before the second
    assertEquals(
      failure(Apply(Same, Argument.Invariant(Same, Same)), ints, strs),
      Failure(Type.IntType, Type.StrType, Detail.TypesDisagree)
    )
  }

  test("substituting into a proof renames a binder that would capture") {
    import Derivation.{ForallLeft, ForallRight, Same}
    val env = TypeEnv.empty
    val a = Type.Var.Bound("a")
    val c = Type.Var.Bound("c")
    val x = Type.Var.Bound("x")
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def all(v: Type.Var.Bound, t: Type): Type =
      Type.forAll(NonEmptyList.one(v -> Kind.Type), t)

    // forall c. c  <:  forall a. a -> x, by naming a and instantiating c
    val left = all(c, Type.TyVar(c))
    val right = all(a, fn(Type.TyVar(a), Type.TyVar(x)))
    val proof: SubtypeProof =
      ForallRight(
        NonEmptyList.one(a),
        ForallLeft(NonEmptyList.one(fn(Type.TyVar(a), Type.TyVar(x))), Same)
      )
    assertEquals(
      proof.validate(env, left, right, Map(x -> Kind.Type)),
      Right(())
    )

    // Now x is the a of an outer scope. The proof's own a has to give way.
    val subst = Map[Type.Var, Type](x -> Type.TyVar(a))
    val moved = SubtypeProof.substituteWitnesses(proof, subst)
    val renamed = moved match {
      case ForallRight(names, ForallLeft(witnesses, Same)) =>
        assertNotEquals(names.head, a)
        assertEquals(witnesses.head, fn(Type.TyVar(names.head), Type.TyVar(a)))
        names.head
      case other => fail(s"expected the same rules with other names: $other")
    }
    assertEquals(
      moved.validate(
        env,
        left,
        Type.substituteVar(right, subst),
        Map(a -> Kind.Type)
      ),
      Right(())
    )
    // a binder that captures nothing keeps its name, and a later one avoids
    // the names the proof already uses
    val twice: SubtypeProof = ForallRight(
      NonEmptyList.one(a),
      ForallRight(NonEmptyList.one(renamed), Same)
    )
    SubtypeProof.substituteWitnesses(twice, subst) match {
      case ForallRight(first, ForallRight(second, Same)) =>
        assertNotEquals(first.head, a)
        assertNotEquals(first.head, renamed)
        assertEquals(second.head, renamed)
      case other => fail(s"expected the same rules with other names: $other")
    }
    // the same for a binder that opens an existential
    val opening: SubtypeProof =
      ForallRight(
        NonEmptyList.one(a),
        Derivation.ExistsLeft(NonEmptyList.one(renamed), Same)
      )
    SubtypeProof.substituteWitnesses(opening, subst) match {
      case ForallRight(first, Derivation.ExistsLeft(second, Same)) =>
        assertNotEquals(first.head, a)
        assertNotEquals(first.head, renamed)
        assertEquals(second.head, renamed)
      case other => fail(s"expected the same rules with other names: $other")
    }
  }

  test(
    "a proof between two function types gives the proof each argument of a call needs"
  ) {
    import Derivation.{Apply, ForallLeft, Rebase, Same, Trans}
    import Argument.{Co, Contra, Invariant}
    val env = TypeEnv.empty
    val a = Type.Var.Bound("a")
    def fn(args: List[Type], res: Type): Type =
      Type.Fun(NonEmptyList.fromListUnsafe(args), res)
    val bottom = Type.bottom
    val top = Type.top
    val toTop: SubtypeProof =
      Derivation.ExistsRight(NonEmptyList.one(Type.IntType), Same)
    val fromBottom: SubtypeProof =
      ForallLeft(NonEmptyList.one(Type.IntType), Same)

    // (Int, top) -> Int  <:  (Int, Int) -> top: the second parameter takes
    // more than an Int, and the result is used as less than an Int
    val left = fn(List(Type.IntType, top), Type.IntType)
    val right = fn(List(Type.IntType, Type.IntType), top)
    // the prefix Same covers the first parameter
    val whole: SubtypeProof = Apply(Apply(Same, Contra(toTop)), Co(toTop))
    assertEquals(whole.validate(env, left, right, Map.empty), Right(()))
    assertEquals(
      SubtypeProof.callProofs(whole, left),
      Some((List(Same, toTop), toTop))
    )
    assertEquals(
      SubtypeProof.callProofs(Same, left),
      Some((List[SubtypeProof](Same, Same), Same: SubtypeProof))
    )
    // an invariant comparison has both directions, and each part takes its own
    val both: SubtypeProof = Apply(
      Apply(Apply(Same, Invariant(Same, Same)), Invariant(fromBottom, toTop)),
      Invariant(toTop, fromBottom)
    )
    assertEquals(
      SubtypeProof.callProofs(both, left),
      Some((List(Same, toTop), toTop))
    )

    // through a middle type the two halves compose, in the order each part needs
    val middle = fn(List(Type.IntType, Type.IntType), Type.IntType)
    val first: SubtypeProof = Apply(Apply(Same, Contra(toTop)), Co(Same))
    val second: SubtypeProof = Apply(Same, Co(toTop))
    val composed: SubtypeProof = Trans(middle, first, second)
    assertEquals(composed.validate(env, left, right, Map.empty), Right(()))
    assertEquals(
      SubtypeProof.callProofs(composed, left),
      Some((List(Same, toTop), toTop))
    )
    val twice: SubtypeProof = Trans(
      fn(List(bottom, Type.IntType), Type.IntType),
      Apply(Apply(Apply(Same, Contra(fromBottom)), Contra(toTop)), Co(Same)),
      Apply(Apply(Apply(Same, Contra(Same)), Contra(Same)), Co(toTop))
    )
    SubtypeProof.callProofs(twice, left) match {
      case Some((firstArg :: secondArg :: Nil, result)) =>
        // bottom <: Int, and Int <: top: each is a proof for an argument of that type
        assertEquals(
          firstArg.validate(env, bottom, Type.IntType, Map.empty),
          Right(())
        )
        assertEquals(
          secondArg.validate(env, Type.IntType, top, Map.empty),
          Right(())
        )
        assertEquals(
          result.validate(env, Type.IntType, top, Map.empty),
          Right(())
        )
      case other => fail(s"expected two argument proofs: $other")
    }

    // where one half says nothing about a part, the other half is its proof
    val firstOnly: SubtypeProof = Trans(right, whole, Same)
    val secondOnly: SubtypeProof = Trans(left, Same, whole)
    List(firstOnly, secondOnly).foreach { p =>
      assertEquals(p.validate(env, left, right, Map.empty), Right(()))
      assertEquals(
        SubtypeProof.callProofs(p, left),
        Some((List(Same, toTop), toTop))
      )
    }

    // Int -> forall a. a -> a restated with its forall at the root
    val inner = fn(
      List(Type.IntType),
      Type.forAll(
        NonEmptyList.one(a -> Kind.Type),
        fn(List(Type.TyVar(a)), Type.TyVar(a))
      )
    )
    val idInt = fn(List(Type.IntType), Type.IntType)
    val hoisted = fn(List(Type.IntType), idInt)
    val outer = Type.forAll(
      NonEmptyList.one(a -> Kind.Type),
      fn(List(Type.IntType), fn(List(Type.TyVar(a)), Type.TyVar(a)))
    )
    // A call can move the forall in a parameter and in the result. The
    // proof for the argument goes from outer to inner, the result the other way.
    val callee = fn(List(Type.IntType, inner), inner)
    val call = fn(List(Type.IntType, outer), outer)
    val kindOf = new SubtypeProof.Checker(env).kindIn(Map.empty)
    def restate(t: Type) =
      SubtypeProof.restateArrow(callee, t, kindOf, env.normalizeAliasHead)
    val proof = restate(call).getOrElse(fail("could not restate the call"))
    assertEquals(proof.validate(env, callee, call, Map.empty), Right(()))
    assertEquals(
      SubtypeProof.callProofs(proof, callee),
      Some(
        (
          List[SubtypeProof](Same, Rebase(inner, Same)),
          Rebase(outer, Same): SubtypeProof
        )
      )
    )
    assertEquals(restate(fn(List(Type.IntType, idInt), outer)), None)
    assertEquals(restate(fn(List(outer), outer)), None)

    // a proof that starts by instantiating the function is not about its parts
    assertEquals(
      SubtypeProof.callProofs(
        Rebase(outer, ForallLeft(NonEmptyList.one(Type.IntType), Same)),
        inner
      ),
      None
    )
    // one that restates a result is: the argument is unchanged, and the
    // result is restated before it is compared
    val respelled = fn(
      List(Type.IntType),
      Type.forAll(
        NonEmptyList.one(Type.Var.Bound("b") -> Kind.Type),
        fn(
          List(Type.TyVar(Type.Var.Bound("b"))),
          Type.TyVar(Type.Var.Bound("b"))
        )
      )
    )
    val instance: SubtypeProof =
      Apply(Same, Co(ForallLeft(NonEmptyList.one(Type.IntType), Same)))
    val restated: SubtypeProof = Rebase(respelled, instance)
    assertEquals(restated.validate(env, inner, hoisted, Map.empty), Right(()))
    SubtypeProof.callProofs(restated, inner) match {
      case Some((arg :: Nil, result)) =>
        assertEquals(arg, Same)
        assertEquals(
          result.validate(
            env,
            inner match { case Type.Fun(_, r) => r; case _ => fail("arrow") },
            idInt,
            Map.empty
          ),
          Right(())
        )
      case other => fail(s"expected one argument proof: $other")
    }

    // not a function, not built from the parts, or with the wrong shape
    assertEquals(SubtypeProof.callProofs(Same, Type.IntType), None)
    assertEquals(
      SubtypeProof
        .callProofs(ForallLeft(NonEmptyList.one(Type.IntType), Same), left),
      None
    )
    assertEquals(
      SubtypeProof.callProofs(Apply(Apply(Same, Co(Same)), Co(Same)), left),
      None
    )
    assertEquals(
      SubtypeProof
        .callProofs(Apply(Apply(Same, Contra(Same)), Contra(Same)), left),
      None
    )
    assertEquals(
      SubtypeProof.callProofs(
        Apply(
          Apply(Apply(Apply(Same, Co(Same)), Co(Same)), Co(Same)),
          Co(Same)
        ),
        left
      ),
      None
    )
    assertEquals(
      SubtypeProof.callProofs(
        Apply(ForallLeft(NonEmptyList.one(Type.IntType), Same), Co(Same)),
        left
      ),
      None
    )
  }

  test(
    "a proof is found part by part where one type is an instance of the other under an argument"
  ) {
    val env = PackageMap.predefCompiled.types
    val checker = new SubtypeProof.Checker(env)
    val a = Type.Var.Bound("a")
    val b = Type.Var.Bound("b")
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def all(v: Type.Var.Bound, t: Type): Type =
      Type.forAll(NonEmptyList.one(v -> Kind.Type), t)
    def some(v: Type.Var.Bound, t: Type): Type =
      Type.exists(NonEmptyList.one(v -> Kind.Type), t)
    def list(t: Type): Type = Type.TyApply(Type.ListType, t)
    def dict(k: Type, v: Type): Type =
      Type.TyApply(Type.TyApply(Type.DictType, k), v)
    val id = all(a, fn(Type.TyVar(a), Type.TyVar(a)))
    val idInt = fn(Type.IntType, Type.IntType)
    def found(
        left: Type,
        right: Type,
        scope: Map[Type.Var.Bound, Kind] = Map.empty
    ): Option[SubtypeProof] = {
      val proof = SubtypeProof.structural(left, right, scope, checker.kindIn)
      proof.foreach(p =>
        assertEquals(
          checker.validate(p, left, right, scope),
          Right(()),
          s"$left <: $right"
        )
      )
      proof
    }

    assertEquals(
      found(Type.IntType, Type.IntType),
      Some(Derivation.Same: SubtypeProof)
    )
    // an exact instance at the root
    assert(found(id, idInt).nonEmpty)
    // under a covariant argument, and under a contravariant one
    assert(found(list(id), list(idInt)).nonEmpty)
    assert(found(idInt, fn(Type.bottom, Type.IntType)).nonEmpty)
    assert(found(fn(idInt, Type.IntType), fn(id, Type.IntType)).nonEmpty)
    // an invariant argument is compared both ways
    assert(found(dict(Type.IntType, id), dict(Type.IntType, idInt)).nonEmpty)
    // exists a. List[a] and List[exists a. a] are each a subtype of the other
    val hiddenList = some(a, list(Type.TyVar(a)))
    assert(
      found(
        dict(hiddenList, Type.IntType),
        dict(list(Type.top), Type.IntType)
      ).nonEmpty
    )
    assertEquals(found(dict(id, Type.IntType), dict(idInt, Type.IntType)), None)
    // a forall on the right, and an existential on the left, get new names
    assert(
      found(list(id), all(b, list(fn(Type.TyVar(b), Type.TyVar(b))))).nonEmpty
    )
    assert(found(some(a, list(Type.TyVar(a))), list(Type.top)).nonEmpty)
    // and the names stay clear of the ones in scope
    val part0 = Type.Var.Bound("$part0")
    found(
      fn(Type.TyVar(part0), list(id)),
      fn(Type.TyVar(part0), all(b, list(fn(Type.TyVar(b), Type.TyVar(b))))),
      Map(part0 -> Kind.Type)
    ) match {
      case Some(proof) =>
        assert(
          SubtypeProof
            .steps(proof)
            .collect { case Step.ForallRight(ns) => ns.toList }
            .flatten
            .forall(!_.equals(part0))
        )
      case None => fail("no proof")
    }
    // nothing is guessed: the inner forall would have to be instantiated too
    val nested = all(
      a,
      Type.Tuple(List(Type.TyVar(a), all(b, fn(Type.TyVar(b), Type.TyVar(b)))))
    )
    assertEquals(found(nested, Type.Tuple(List(Type.IntType, idInt))), None)
    // types that are not related, constructors of other kinds, a head with no kind
    assertEquals(found(Type.IntType, Type.StrType), None)
    assertEquals(
      found(list(Type.IntType), dict(Type.IntType, Type.IntType)),
      None
    )
    assertEquals(
      found(list(Type.IntType), fn(Type.IntType, Type.IntType)),
      None
    )
    val unknown = Type.TyApply(Type.TyVar(Type.Var.Bound("f")), Type.IntType)
    assertEquals(found(unknown, list(Type.IntType)), None)
    // a phantom argument compares nothing
    val ph = Type.Var.Bound("ph")
    val phantom = Map(ph -> Kind(Kind.Type.phantom))
    assert(
      found(
        Type.TyApply(Type.TyVar(ph), Type.IntType),
        Type.TyApply(Type.TyVar(ph), Type.StrType),
        phantom
      ).nonEmpty
    )
  }

  test(
    "a variable a type binds has its binder's kind, not that of a name in scope"
  ) {
    import Derivation.{Rebase, Same}
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    val f = Type.Var.Bound("f")
    val tf = Type.TyVar(f)
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def at(t: Type): Type = Type.TyApply(tf, t)
    val contra = Kind(Kind.Type.contra)
    val co = Kind(Kind.Type.co)
    def inside(k: Kind): Type =
      Type.forAll(
        NonEmptyList.one(f -> k),
        fn(at(Type.IntType), at(Type.bottom))
      )
    def outside(k: Kind): Type =
      Type.forAll(
        NonEmptyList.of(f -> k, a -> Kind.Type),
        fn(at(Type.IntType), at(Type.TyVar(a)))
      )

    // forall f: -* -> *. f[Int] -> f[forall a. a] holds of the identity,
    // since a predicate on Int is one on the bottom type. With the forall
    // moved out it would turn a predicate on Int into one on any type, so
    // the two are different types, whatever f means outside them.
    List(Map.empty[Type.Var.Bound, Kind], Map(f -> co)).foreach { scope =>
      val proof: SubtypeProof = Rebase(outside(contra), Same)
      assertEquals(
        proof
          .validate(env, inside(contra), outside(contra), scope)
          .left
          .map(_.detail),
        Left(SubtypeProof.Failure.Detail.NotPrenexEquivalent(outside(contra)))
      )
    }
    // for a covariant f they are the same type, also where a contravariant
    // f is in scope
    List(Map.empty[Type.Var.Bound, Kind], Map(f -> contra)).foreach { scope =>
      val proof: SubtypeProof = Rebase(outside(co), Same)
      assertEquals(
        proof.validate(env, inside(co), outside(co), scope),
        Right(())
      )
    }
    // and the variance of an occurrence is read the same way
    val kindOf = new SubtypeProof.Checker(env).kindIn(Map(f -> co))
    val under = Type.forAll(NonEmptyList.one(f -> contra), at(Type.TyVar(a)))
    assertEquals(Type.occurrenceVariance(a, under, kindOf), Variance.contra)
    assertEquals(
      Type.occurrenceVariance(a, at(Type.TyVar(a)), kindOf),
      Variance.co
    )
  }

  test("a quantified type is not a witness for a type constructor") {
    import Derivation.{ExistsRight, ForallLeft, Same}
    import SubtypeProof.Failure.Detail
    val env = PackageMap.predefCompiled.types
    val a = Type.Var.Bound("a")
    val c = Type.Var.Bound("c")
    val f = Type.Var.Bound("f")
    val tf = Type.TyVar(f)
    val unary = Kind(Kind.Type.in)
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def all(v: Type.Var.Bound, t: Type): Type =
      Type.forAll(NonEmptyList.one(v -> Kind.Type), t)
    def some(v: Type.Var.Bound, t: Type): Type =
      Type.exists(NonEmptyList.one(v -> Kind.Type), t)
    def dict(k: Type, v: Type): Type =
      Type.TyApply(Type.TyApply(Type.DictType, k), v)
    // forall c. Dict[c], which has the kind of its body, * -> *
    val quantified: Type = Type.ForAll(
      NonEmptyList.one(c -> Kind.Type),
      Type.TyApply(Type.DictType, Type.TyVar(c))
    )
    // forall f. (exists a. f[a]) -> (forall a. f[a] -> Int) -> Int
    val left = Type.forAll(
      NonEmptyList.one(f -> unary),
      fn(
        some(a, Type.TyApply(tf, Type.TyVar(a))),
        fn(
          all(a, fn(Type.TyApply(tf, Type.TyVar(a)), Type.IntType)),
          Type.IntType
        )
      )
    )
    // what substituting it for f spells: the forall has moved outside the exists
    val right = fn(
      all(c, some(a, dict(Type.TyVar(c), Type.TyVar(a)))),
      fn(
        all(a, fn(all(c, dict(Type.TyVar(c), Type.TyVar(a))), Type.IntType)),
        Type.IntType
      )
    )
    val one = NonEmptyList.one(quantified)
    assertEquals(
      (ForallLeft(one, Same): SubtypeProof)
        .validate(env, left, right, Map.empty)
        .left
        .map(_.detail),
      Left(Detail.IllKinded(quantified))
    )
    // nor for an existential
    val packed =
      Type.exists(NonEmptyList.one(f -> unary), Type.TyApply(tf, Type.IntType))
    assertEquals(
      (ExistsRight(one, Same): SubtypeProof)
        .validate(env, Type.IntType, packed, Map.empty)
        .left
        .map(_.detail),
      Left(Detail.IllKinded(quantified))
    )
    // a constructor that is not quantified is, and so is a quantified type
    // of values
    val listOfInt =
      Type.exists(NonEmptyList.one(f -> unary), Type.TyApply(tf, Type.IntType))
    assertEquals(
      (ExistsRight(NonEmptyList.one(Type.ListType), Same): SubtypeProof)
        .validate(
          env,
          Type.TyApply(Type.ListType, Type.IntType),
          listOfInt,
          Map.empty
        ),
      Right(())
    )
    val checker = new SubtypeProof.Checker(env)
    assertEquals(
      checker.witnessKind(all(c, fn(Type.TyVar(c), Type.TyVar(c))), Map.empty),
      Some(Kind.Type)
    )
    assertEquals(
      checker.witnessKind(Type.ListType, Map.empty),
      Some(Kind(Kind.Type.co))
    )
    assertEquals(checker.witnessKind(quantified, Map.empty), None)
  }

  test(
    "prenexEquivalent holds for one type with its quantifiers in other places"
  ) {
    val env = TypeEnv.empty
    val checker = new SubtypeProof.Checker(env)
    val a = Type.Var.Bound("a")
    val ta = Type.TyVar(a)
    def fn(from: Type, to: Type): Type = Type.Fun(NonEmptyList.one(from), to)
    def all(t: Type): Type = Type.forAll(NonEmptyList.one(a -> Kind.Type), t)
    def some(t: Type): Type = Type.exists(NonEmptyList.one(a -> Kind.Type), t)
    def list(t: Type): Type = Type.TyApply(Type.ListType, t)
    def equivalent(l: Type, r: Type): Boolean =
      SubtypeProof.prenexEquivalent(
        l,
        r,
        checker.kindIn(Map.empty),
        env.normalizeAliasHead
      )

    assert(
      equivalent(
        fn(Type.IntType, all(fn(ta, ta))),
        all(fn(Type.IntType, fn(ta, ta)))
      )
    )
    assert(equivalent(list(all(fn(ta, ta))), all(list(fn(ta, ta)))))
    assert(
      equivalent(
        fn(Type.UnitType, some(list(ta))),
        some(fn(Type.UnitType, list(ta)))
      )
    )

    // a forall in a contravariant position
    assert(
      !equivalent(
        fn(all(fn(ta, ta)), Type.IntType),
        all(fn(fn(ta, ta), Type.IntType))
      )
    )
    // an exists whose variable is not covariant in its body
    val pkg = Type.Tuple(List(ta, fn(ta, Type.IntType)))
    assert(
      !equivalent(fn(Type.BoolType, some(pkg)), some(fn(Type.BoolType, pkg)))
    )
    // a subtype is not the same type
    assert(!equivalent(all(fn(ta, ta)), fn(Type.IntType, Type.IntType)))
  }
}
