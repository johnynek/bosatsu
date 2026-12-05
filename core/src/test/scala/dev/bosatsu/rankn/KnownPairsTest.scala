package dev.bosatsu.rankn

import dev.bosatsu.{Kind, Platform, SubtypeJudgmentHunt, TestUtils}
import scala.util.Random
import CounterModel.Verdict
import KnownPairs.{Pair, Relation}

/** Inference is asked about pairs of types whose relation is already known:
  * it may fail to prove a pair that holds, and it must never prove one that
  * a counter-model refutes.
  */
class KnownPairsTest extends munit.FunSuite {
  import KnownPairsTest._

  private val spaces = new CounterModel.Spaces
  // Scala.js runs these many times slower
  private lazy val batches: List[Batch] =
    (if (Platform.isScalaJvm) List(1L, 2L, 3L, 4L) else List(1L)).map(batch(_, 40, spaces))

  test("every type of a pair is well kinded") {
    batches.foreach { b =>
      val checker = new SubtypeProof.Checker(b.env)
      (b.known ::: b.candidates).foreach { p =>
        val kindOf = checker.kindIn(p.scope.toMap)
        (p.left :: p.right :: Nil).foreach { t =>
          assertEquals(kindOf(t), Some(Kind.Type: Kind), s"${p.how}: ${show(t)}")
          // the kind fold takes a quantifier's kind from its body, so check
          // that each body has kind `*`
          FullTypeGenTest.checkQuantifiers(t, b.kinds, p.scope.toMap): Unit
        }
      }
    }
  }

  // A pair KnownPairs builds holds by the rules of the checker, and every
  // rule holds in every model, so no model can refute one.
  test("no pair that holds by construction is refuted") {
    val rnd = new Random(31L)
    val verdicts = for {
      b <- batches
      p <- b.known
      (l, r) <- (p.left, p.right) :: (if (p.relation == Relation.Equal) (p.right, p.left) :: Nil else Nil)
    } yield (p, l, r, b.models.refute(l, r, p.scope.toList, rnd, 40))
    val refuted = verdicts.collect { case (p, l, r, verdict: Verdict.Refuted) =>
      s"${p.how} (${p.relation}): ${show(l)}  <:  ${show(r)}\n  scope ${showScope(p)}\n  $verdict"
    }
    assert(refuted.isEmpty, s"${refuted.length} refuted:\n" + refuted.take(5).mkString("\n\n"))
    // most are evaluated in some model, so the check above is not empty: a
    // pair with a binder of a kind too large to list is not
    val evaluated = verdicts.count(_._4 == Verdict.NotRefuted)
    assert(evaluated * 2 > verdicts.length, s"$evaluated of ${verdicts.length} were evaluated")
  }

  test("the proof search proves no pair a counter-model refutes") {
    val rnd = new Random(37L)
    var refutedCount = 0
    var unknownCount = 0
    var total = 0
    val proved = List.newBuilder[String]
    batches.foreach { b =>
      val search = new ProofSearch(b.env)
      b.candidates.foreach { p =>
        total += 1
        b.models.refute(p.left, p.right, p.scope.toList, rnd, 40) match {
          case verdict: Verdict.Refuted =>
            refutedCount += 1
            search.subtype(p.left, p.right, p.scope.toMap).foreach { proof =>
              val replays = proof.validate(b.env, p.left, p.right, p.scope.toMap).isRight
              proved += s"${p.how}: ${show(p.left)}  <:  ${show(p.right)}\n  scope ${showScope(p)}\n  $verdict\n" +
                s"  proof (replays: $replays): $proof"
            }
          case Verdict.Unknown    => unknownCount += 1
          case Verdict.NotRefuted => ()
        }
      }
    }
    val found = proved.result()
    assert(found.isEmpty, s"${found.length} refuted pairs were proved:\n" + found.take(5).mkString("\n\n"))
    // enough candidates are refuted that the check above is not empty
    assert(refutedCount * 4 > total, s"$refutedCount of $total candidates were refuted, $unknownCount unknown")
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
      declared.iterator.filter(d => used(d.con.tpe)).map(_.source + "\n").mkString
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
    p.scope.iterator.map { case (b, k) => s"${b.name}: ${Kind.toDoc(k).render(80)}" }.mkString("[", ", ", "]")

  /** `count` pairs that hold and the candidates made from them, with the
    * environment that has the structs their types use. One generator makes
    * them all, so one preamble declares every struct.
    */
  def batch(seed: Long, count: Int, spaces: CounterModel.Spaces): Batch = {
    val rnd = new Random(seed)
    val gen = new FullTypeGen(rnd, SubtypeJudgmentHunt.constructors, TestUtils.testPackage, FullTypeGen.Config.default)
    val pairs = new KnownPairs(rnd, gen)
    val known = List.fill(count)(pairs.pair(rnd.nextInt(3), 1 + rnd.nextInt(6), 4))
    val candidates = known.flatMap(pairs.candidates(_, 1 + rnd.nextInt(6)))
    SubtypeJudgmentHunt.infer(SubtypeJudgmentHunt.preamble + gen.preamble) match {
      case Left(err)       => sys.error(s"the declared structs do not type check: $err")
      case Right((env, _)) =>
        // The models respect the variances inference gives each
        // constructor, which are the ones the checker reads: not the ones
        // the generator recorded, should the two ever differ.
        val inferred = Type.builtInKinds ++ env.toKindMap
        val kinds = gen.constructors.iterator.flatMap { c =>
          inferred.get(c.tpe.tpe.toDefined).map(k => (c.tpe, k))
        }.toMap
        Batch(env, kinds, new CounterModel(kinds.get(_), identity, spaces), gen.declared, known, candidates)
    }
  }
}
