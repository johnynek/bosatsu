package dev.bosatsu.rankn

import cats.Id
import dev.bosatsu.{
  Kind,
  Parser,
  Platform,
  SubtypeJudgmentHunt,
  TestUtils,
  TypeRef,
  TypeRefConverter,
  Variance
}
import org.scalacheck.Prop.forAllNoShrink
import org.scalacheck.Test
import scala.concurrent.duration.{Duration, DurationInt}
import scala.util.Random

/** FullTypeGen makes well-kinded types, the structs it declares have the kinds
  * it says, and the shapes SubtypeJudgmentGen.genType cannot make do occur.
  */
class FullTypeGenTest extends munit.ScalaCheckSuite {
  import FullTypeGenTest._
  import SubtypeJudgmentHunt.genSeed

  // Each property makes `samplesPerSeed` types from each seed ScalaCheck
  // gives it (see SubtypeJudgmentHunt.genSeed). Scala.js runs these many
  // times slower.
  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 4 else 1
    )

  override val munitTimeout: Duration = 5.minutes

  // The seeds of the one test that counts how often each shape occurs,
  // which is about the generator and has to say the same thing every run.
  // The smaller sample of Scala.js still has every shape: the rarest is in
  // about one type of 36.
  private val seeds: List[Long] = List(1L, 2L, 3L, 4L)
  private val samplesPerSeed = if (Platform.isScalaJvm) 1000 else 150

  private def generator(seed: Long): (Random, FullTypeGen) = {
    val rnd = new Random(seed)
    (
      rnd,
      new FullTypeGen(
        rnd,
        SubtypeJudgmentHunt.constructors,
        TestUtils.testPackage,
        FullTypeGen.Config.default
      )
    )
  }

  /** One sample: a scope, a kind, and a type of that kind over the scope. */
  private def sample(rnd: Random, gen: FullTypeGen): Sample = {
    val scope = gen.genScope(rnd.nextInt(4))
    val kind = if (rnd.nextDouble() < 0.7) Kind.Type else gen.genKind()
    Sample(scope, kind, gen.genType(scope, kind, rnd.nextInt(9)))
  }

  private def samples(seed: Long): (FullTypeGen, Vector[Sample]) = {
    val (rnd, gen) = generator(seed)
    // strict, so that gen has declared every struct the samples use
    val all = Vector.fill(samplesPerSeed)(sample(rnd, gen))
    (gen, all)
  }

  property("genSubKind and genSuperKind give kinds that fit") {
    forAllNoShrink(genSeed) { seed =>
      val (_, gen) = generator(seed)
      (0 until samplesPerSeed).foreach { _ =>
        val k = gen.genKind()
        val sub = gen.genSubKind(k)
        val sup = gen.genSuperKind(k)
        assert(
          Kind.leftSubsumesRight(k, sub),
          s"${show(sub)} does not fit where ${show(k)} is expected"
        )
        assert(
          Kind.leftSubsumesRight(sup, k),
          s"${show(k)} does not fit where ${show(sup)} is expected"
        )
      }
    }
  }

  property("every generated type has the kind asked for") {
    forAllNoShrink(genSeed) { seed =>
      val (gen, all) = samples(seed)
      val cons = conKinds(gen)
      all.foreach { s =>
        // Type.foldKinds and Kind.validApply are what inference kinds a
        // type with (Type.kindOf, Infer.Env.getKindOpt)
        kindOf(cons, s.scope.toMap)(s.tpe) match {
          case Right(k) =>
            assert(
              Kind.leftSubsumesRight(s.kind, k),
              s"seed $seed: ${show(s.tpe)} has kind ${show(k)}, not ${show(s.kind)}"
            )
            if (s.kind.isType) assertEquals(k, Kind.Type, show(s.tpe))
          case Left(err) =>
            fail(s"seed $seed: ${show(s.tpe)} is not well kinded: $err")
        }
        // foldKinds takes the kind of a quantifier from its body, so check
        // here that the body has kind `*`, and that no name is bound twice
        val binders = checkQuantifiers(s.tpe, cons, s.scope.toMap)
        assertEquals(
          binders.distinct.length,
          binders.length,
          s"a name is bound twice in ${show(s.tpe)}"
        )
        assert(
          !binders.exists(s.scope.toMap.contains),
          s"a binder shadows the scope in ${show(s.tpe)}"
        )
      }
    }
  }

  property("a declared struct gets the kind the generator recorded") {
    forAllNoShrink(genSeed) { seed =>
      val (gen, _) = samples(seed)
      assert(gen.declared.nonEmpty)
      SubtypeJudgmentHunt.infer(
        SubtypeJudgmentHunt.preamble + gen.preamble
      ) match {
        case Left(err) =>
          fail(s"seed $seed: the declared structs do not type check: $err")
        case Right((env, _)) =>
          val kinds = env.toKindMap
          gen.declared.foreach { d =>
            val inferred = kinds.get(d.con.tpe.tpe.toDefined)
            assertEquals(inferred.map(show), Some(show(d.con.kind)), d.source)
          }
      }
    }
  }

  property("a generated type is printed and parsed back as the same type") {
    forAllNoShrink(genSeed) { seed =>
      val (gen, all) = samples(seed)
      val byName = gen.constructors.iterator
        .map(c => (c.tpe.tpe.toDefined.name.asString, c.tpe.tpe))
        .toMap
      all.foreach { s =>
        val printed = SubtypeJudgmentHunt.render(s.tpe)
        val parsed = Parser.parse(TypeRef.parser, printed).toOption match {
          case Some((_, ref)) =>
            TypeRefConverter[Id](ref)(c =>
              byName.getOrElse(
                c.asString,
                fail(s"unknown type name ${c.asString} in $printed")
              )
            )
          case None => fail(s"seed $seed: does not parse: $printed")
        }
        assert(
          parsed.sameAs(s.tpe),
          s"seed $seed: $printed parsed as ${show(parsed)}"
        )
      }
    }
  }

  // The annotation of a def's parameter is kinded by inference itself, so a
  // type it accepts there is well kinded by more than the fold above. A type
  // of a higher kind k is the argument of a struct declared to take one
  // parameter of kind k, which inference only accepts if the type fits.
  property("inference accepts a generated type as an annotation") {
    forAllNoShrink(genSeed) { seed =>
      val (rnd, gen) = generator(seed)
      val batch = Vector.fill(250)(sample(rnd, gen))
      val defs = batch.iterator.zipWithIndex.map { case (s, i) =>
        val annotated =
          if (s.kind.isType) s.tpe
          else
            Type.TyApply(
              gen
                .declare(Kind.Cons(s.kind.withVar(Variance.in), Kind.Type))
                .tpe,
              s.tpe
            )
        val used = Type.freeBoundTyVars(annotated :: Nil).toSet
        val ps = s.scope.collect {
          case (v, k) if used(v) =>
            if (k.isType) v.name else s"${v.name}: ${show(k)}"
        }
        val typeParams = if (ps.isEmpty) "" else ps.mkString("[", ", ", "]")
        s"def use$i$typeParams(_: ${SubtypeJudgmentHunt.render(annotated)}) -> Int: $i\n"
      }.mkString
      SubtypeJudgmentHunt.infer(
        SubtypeJudgmentHunt.preamble + gen.preamble + defs
      ) match {
        case Left(err) => fail(s"seed $seed: $err")
        case Right(_)  => ()
      }
    }
  }

  // each of these is a shape SubtypeJudgmentGen.genType does not make
  test("the shapes the older generator cannot make do occur") {
    val shapes = new Shapes
    seeds.foreach { seed =>
      val (gen, all) = samples(seed)
      val cons = conKinds(gen)
      val declared = gen.declared.iterator.map(_.con.tpe).toSet
      all.foreach(s => shapes.visit(s.tpe, cons, declared, s.scope.toMap))
    }
    shapes.counts.foreach { case (name, n) =>
      assert(n > 0, s"no sample has $name: ${shapes.counts}")
    }
  }
}

object FullTypeGenTest {
  final case class Sample(
      scope: Vector[(Type.Var.Bound, Kind)],
      kind: Kind,
      tpe: Type
  )

  def show(k: Kind): String = Kind.toDoc(k).render(100000)

  def show(t: Type): String = SubtypeJudgmentHunt.render(t)

  def conKinds(gen: FullTypeGen): Map[Type.TyConst, Kind] =
    gen.constructors.iterator.map(c => (c.tpe, c.kind)).toMap

  /** The kind of `t`, by the fold and the application rule that inference uses,
    * with `scope` for the kinds of the variables free in `t`.
    */
  def kindOf(
      cons: Map[Type.TyConst, Kind],
      scope: Map[Type.Var.Bound, Kind]
  ): Type => Either[String, Kind] =
    Type.foldKinds[Either[String, Kind]](
      Right(_),
      b => scope.get(b).toRight(s"${b.name} is not in scope"),
      tc =>
        cons
          .get(tc)
          .toRight(s"no constructor ${tc.tpe.toDefined.name.asString}")
    ) { (ap, left, right) =>
      for {
        fn <- left
        arg <- right
        res <- Kind.validApply[String](
          fn,
          arg,
          s"${show(ap)} applies a type of kind *"
        ) { c =>
          s"in ${show(ap)} the argument has kind ${show(arg)}, and the head takes ${show(c.arg.kind)}"
        }
      } yield res
    }

  /** Fail unless the body of every quantifier in `t` has kind `*`. Returns the
    * names the quantifiers of `t` bind, one for each binder.
    */
  def checkQuantifiers(
      t: Type,
      cons: Map[Type.TyConst, Kind],
      scope: Map[Type.Var.Bound, Kind]
  ): List[Type.Var.Bound] = {
    def body(
        vs: List[(Type.Var.Bound, Kind)],
        in: Type
    ): List[Type.Var.Bound] = {
      val inner = scope ++ vs
      kindOf(cons, inner)(in) match {
        case Right(Kind.Type) => ()
        case other            =>
          throw new AssertionError(
            s"the quantifier body ${show(in)} has kind $other"
          )
      }
      vs.map(_._1) ::: checkQuantifiers(in, cons, inner)
    }
    t match {
      case Type.ForAll(vs, in)   => body(vs.toList, in)
      case Type.Exists(vs, in)   => body(vs.toList, in)
      case Type.TyApply(on, arg) =>
        checkQuantifiers(on, cons, scope) ::: checkQuantifiers(arg, cons, scope)
      case _ => Nil
    }
  }

  private def isQuantifier(t: Type): Boolean =
    t match {
      case _: (Type.ForAll | Type.Exists) => true
      case _                              => false
    }

  /** Counts, over the types visited, of the shapes FullTypeGen is meant to add
    * to what SubtypeJudgmentGen.genType makes.
    */
  final class Shapes {
    private var phantomBinder = 0
    private var twoArgumentBinder = 0
    private var higherOrderBinder = 0
    private var threeBinders = 0
    private var threeBlocks = 0
    private var underContra = 0
    private var underInvariant = 0
    private var underPhantom = 0
    private var twoSupplied = 0
    private var variableHead = 0
    private var declaredHead = 0

    def counts: List[(String, Int)] =
      List(
        "a binder whose kind has a phantom argument" -> phantomBinder,
        "a binder whose kind has two arguments" -> twoArgumentBinder,
        "a binder whose kind has an argument that is not *" -> higherOrderBinder,
        "a quantifier with three binders" -> threeBinders,
        "a forall under an exists under a forall" -> threeBlocks,
        "a quantifier as a contravariant argument" -> underContra,
        "a quantifier as an invariant argument" -> underInvariant,
        "a quantifier as a phantom argument" -> underPhantom,
        "a head given two of more than two arguments" -> twoSupplied,
        "a variable of a higher kind as the head of an application" -> variableHead,
        "a declared struct as the head of an application" -> declaredHead
      )

    private def binders(vs: List[(Type.Var.Bound, Kind)]): Unit = {
      if (vs.length >= 3) threeBinders += 1
      vs.foreach { case (_, k) =>
        val ps = SubtypeJudgmentGen.params(k)
        if (ps.exists(_.variance == Variance.phantom)) phantomBinder += 1
        if (ps.length == 2) twoArgumentBinder += 1
        if (ps.exists(!_.kind.isType)) higherOrderBinder += 1
      }
    }

    private def alternates(t: Type): Boolean =
      Type.prefix(t)._1.map(_._1).sliding(3).exists {
        case List(
              Type.Quantifier.Universal,
              Type.Quantifier.Existential,
              Type.Quantifier.Universal
            ) =>
          true
        case _ => false
      }

    def visit(
        t: Type,
        cons: Map[Type.TyConst, Kind],
        declared: Set[Type.TyConst],
        scope: Map[Type.Var.Bound, Kind]
    ): Unit =
      t match {
        case Type.ForAll(vs, in) =>
          binders(vs.toList)
          if (alternates(t)) threeBlocks += 1
          visit(in, cons, declared, scope ++ vs.toList)
        case Type.Exists(vs, in) =>
          binders(vs.toList)
          visit(in, cons, declared, scope ++ vs.toList)
        case ta: Type.TyApply =>
          val (head, args) = Type.unapplyAll(ta)
          val headKind = head match {
            case tc: Type.TyConst =>
              if (declared(tc)) declaredHead += 1
              cons.get(tc)
            case Type.TyVar(b: Type.Var.Bound) =>
              variableHead += 1
              scope.get(b)
            case _ => None
          }
          val ps =
            headKind.fold(List.empty[Kind.Arg])(SubtypeJudgmentGen.params)
          if (args.length == 2 && ps.length > 2) twoSupplied += 1
          args.zip(ps).foreach { case (arg, p) =>
            if (isQuantifier(arg)) p.variance match {
              case Variance.Contravariant => underContra += 1
              case Variance.Invariant     => underInvariant += 1
              case Variance.Phantom       => underPhantom += 1
              case Variance.Covariant     => ()
            }
            visit(arg, cons, declared, scope)
          }
        case _ => ()
      }
  }
}
