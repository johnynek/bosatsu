package dev.bosatsu.rankn

import dev.bosatsu.{Kind, Platform, SubtypeJudgmentHunt, TestUtils}
import dev.bosatsu.SubtypeJudgmentHunt.genSeed
import org.scalacheck.Prop.forAllNoShrink
import org.scalacheck.Test
import scala.concurrent.duration.{Duration, DurationInt}
import scala.util.Random
import CounterModel.Verdict
import KnownPairs.{Pair, Relation}

/** Inference is asked about pairs of types whose relation is already known: it
  * may fail to prove a pair that holds, and it must never prove one that a
  * counter-model refutes.
  */
class KnownPairsTest extends munit.ScalaCheckSuite {
  import KnownPairsTest._

  // A property makes a batch of pairs from each seed ScalaCheck gives it
  // (SubtypeJudgmentHunt.genSeed), so each run checks other pairs. Scala.js
  // runs these many times slower.
  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (Platform.isScalaJvm) 4 else 1
    )

  override val munitTimeout: Duration = 5.minutes

  private val spaces = new CounterModel.Spaces
  private val batchSize = 40

  property("every type of a pair is well kinded") {
    forAllNoShrink(genSeed) { seed =>
      val b = batch(seed, batchSize, spaces)
      val checker = new SubtypeProof.Checker(b.env)
      (b.known ::: b.candidates).foreach { p =>
        val kindOf = checker.kindIn(p.scope.toMap)
        (p.left :: p.right :: Nil).foreach { t =>
          assertEquals(
            kindOf(t),
            Some(Kind.Type: Kind),
            s"seed $seed, ${p.how}: ${show(t)}"
          )
          // the kind fold takes a quantifier's kind from its body, so check
          // that each body has kind `*`
          FullTypeGenTest.checkQuantifiers(t, b.kinds, p.scope.toMap): Unit
        }
      }
    }
  }

  // each side of a pair that holds, with what the models say of it
  private def knownVerdicts(
      b: Batch,
      rnd: Random
  ): List[(Pair, Type, Type, Verdict)] =
    for {
      p <- b.known
      (l, r) <- (p.left, p.right) :: (if (p.relation == Relation.Equal)
                                        (p.right, p.left) :: Nil
                                      else Nil)
    } yield (p, l, r, b.models.refute(l, r, p.scope.toList, rnd, 40))

  // each candidate with what the models say of it
  private def candidateVerdicts(b: Batch, rnd: Random): List[(Pair, Verdict)] =
    b.candidates.map(p =>
      (p, b.models.refute(p.left, p.right, p.scope.toList, rnd, 40))
    )

  // A pair KnownPairs builds holds by the rules of the checker, and every
  // rule holds in every model, so no model can refute one.
  property("no pair that holds by construction is refuted") {
    forAllNoShrink(genSeed) { seed =>
      val rnd = new Random(seed)
      val b = batch(rnd.nextLong(), batchSize, spaces)
      val refuted = knownVerdicts(b, rnd).collect {
        case (p, l, r, verdict: Verdict.Refuted) =>
          s"${p.how} (${p.relation}): ${show(l)}  <:  ${show(r)}\n  scope ${showScope(p)}\n  $verdict"
      }
      assert(
        refuted.isEmpty,
        s"seed $seed, ${refuted.length} refuted:\n" + refuted
          .take(5)
          .mkString("\n\n")
      )
    }
  }

  property("the proof search proves no pair a counter-model refutes") {
    forAllNoShrink(genSeed) { seed =>
      val rnd = new Random(seed)
      val b = batch(rnd.nextLong(), batchSize, spaces)
      val search = new ProofSearch(b.env)
      val proved = candidateVerdicts(b, rnd).flatMap {
        case (p, verdict: Verdict.Refuted) =>
          search.subtype(p.left, p.right, p.scope.toMap).map { proof =>
            val replays =
              proof.validate(b.env, p.left, p.right, p.scope.toMap).isRight
            s"${p.how}: ${show(p.left)}  <:  ${show(p.right)}\n  scope ${showScope(p)}\n  $verdict\n" +
              s"  proof (replays: $replays): $proof"
          }
        case _ => None
      }
      assert(
        proved.isEmpty,
        s"seed $seed, ${proved.length} refuted pairs were proved:\n" + proved
          .take(5)
          .mkString("\n\n")
      )
    }
  }

  // The properties above say nothing if no pair is evaluated and no
  // candidate is refuted. How many are is a matter of the sample, so it is
  // checked on fixed ones. A pair with a binder of a kind too large to list
  // is not evaluated.
  test("most pairs are evaluated and many candidates are refuted") {
    val seeds = if (Platform.isScalaJvm) List(1L, 2L, 3L, 4L) else List(1L)
    val rnd = new Random(31L)
    val batches = seeds.map(batch(_, batchSize, spaces))
    val known = batches.flatMap(knownVerdicts(_, rnd))
    val evaluated = known.count(_._4 == Verdict.NotRefuted)
    assert(
      evaluated * 2 > known.length,
      s"$evaluated of ${known.length} were evaluated"
    )
    val candidates = batches.flatMap(candidateVerdicts(_, rnd))
    val refuted = candidates.count(_._2.isRefuted)
    assert(
      refuted * 4 > candidates.length,
      s"$refuted of ${candidates.length} candidates were refuted"
    )
  }
}

object KnownPairsTest {
  final case class Batch(
      env: TypeEnv[Kind.Arg],
      kinds: Map[Type.TyConst, Kind],
      models: CounterModel,
      declared: Vector[FullTypeGen.Declared],
      known: List[Pair],
      candidates: List[Pair]
  ) {

    /** The declarations of the structs `p` mentions, to put in front of a
      * program about it.
      */
    def preambleFor(p: Pair): String = {
      val used = constants(p.left) ++ constants(p.right)
      declared.iterator
        .filter(d => used(d.con.tpe))
        .map(_.source + "\n")
        .mkString
    }
  }

  private def constants(t: Type): Set[Type.TyConst] =
    t match {
      case tc: Type.TyConst      => Set(tc)
      case Type.TyApply(on, arg) => constants(on) ++ constants(arg)
      case Type.ForAll(_, in)    => constants(in)
      case Type.Exists(_, in)    => constants(in)
      case _                     => Set.empty
    }

  def show(t: Type): String = SubtypeJudgmentHunt.render(t)

  def showScope(p: Pair): String =
    p.scope.iterator
      .map { case (b, k) => s"${b.name}: ${Kind.toDoc(k).render(80)}" }
      .mkString("[", ", ", "]")

  /** `count` pairs that hold and the candidates made from them, with the
    * environment that has the structs their types use. One generator makes them
    * all, so one preamble declares every struct.
    */
  def batch(seed: Long, count: Int, spaces: CounterModel.Spaces): Batch = {
    val rnd = new Random(seed)
    val gen = new FullTypeGen(
      rnd,
      SubtypeJudgmentHunt.constructors,
      TestUtils.testPackage,
      FullTypeGen.Config.default
    )
    val pairs = new KnownPairs(rnd, gen)
    val known =
      List.fill(count)(pairs.pair(rnd.nextInt(3), 1 + rnd.nextInt(6), 4))
    val candidates = known.flatMap(pairs.candidates(_, 1 + rnd.nextInt(6)))
    SubtypeJudgmentHunt.infer(
      SubtypeJudgmentHunt.preamble + gen.preamble
    ) match {
      case Left(err) =>
        sys.error(s"the declared structs do not type check: $err")
      case Right((env, _)) =>
        // The models respect the variances inference gives each
        // constructor, which are the ones the checker reads: not the ones
        // the generator recorded, should the two ever differ.
        val inferred = Type.builtInKinds ++ env.toKindMap
        val kinds = gen.constructors.iterator.flatMap { c =>
          inferred.get(c.tpe.tpe.toDefined).map(k => (c.tpe, k))
        }.toMap
        Batch(
          env,
          kinds,
          new CounterModel(kinds.get(_), identity, spaces),
          gen.declared,
          known,
          candidates
        )
    }
  }
}
