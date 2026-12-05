package dev.bosatsu

import dev.bosatsu.rankn.{
  CounterModel,
  KnownPairs,
  KnownPairsTest,
  ProofSearch,
  SubtypeJudgmentGen,
  SubtypeProof
}
import java.nio.file.{Files, Paths}
import org.scalacheck.Prop.forAllNoShrink
import org.scalacheck.Test
import scala.collection.mutable
import scala.concurrent.duration._
import scala.util.Random

/** Type checks programs about pairs of types whose relation is known
  * (KnownPairs): JVM only, since each check runs on a thread with a time limit.
  *
  * A pair that holds by construction may be rejected, which is incompleteness
  * and is only counted. A pair a counter-model refutes must be rejected by
  * every program and must have no proof: anything else is a finding, as is a
  * crash, a timeout, or an accepted program whose proofs do not replay.
  */
object KnownPairHunt {
  import KnownPairs.{Pair, Relation}
  import SubtypeJudgmentHunt.{Context, Outcome, check, program}
  import SubtypeJudgmentHuntRunner.timed

  final case class Finding(kind: String, pair: Pair, detail: String)

  final case class Report(counts: Map[String, Int], findings: List[Finding]) {
    def render: String = {
      val cs = counts.toList
        .sortBy(_._1)
        .map { case (k, n) => s"  $k: $n" }
        .mkString("\n")
      val fs = findings
        .groupBy(_.kind)
        .toList
        .sortBy(_._1)
        .map { case (kind, group) =>
          s"## $kind (${group.length})\n" + group
            .take(20)
            .map { f =>
              s"${f.pair.how}: ${KnownPairsTest.show(f.pair.left)}  <:  ${KnownPairsTest.show(f.pair.right)}\n" +
                s"  scope ${KnownPairsTest.showScope(f.pair)}\n${f.detail}"
            }
            .mkString("\n\n")
        }
        .mkString("\n\n")
      s"counts:\n$cs\n\n$fs\n"
    }
  }

  /** How many times more interpretations are tried for a candidate that
    * inference accepts than for the first look at it.
    */
  private val escalation = 100

  val issue2587: String =
    "known (issue 2587): a pattern annotation after normalization has no proof"

  val noRecordedProof: String =
    "an annotation has no recorded proof (issue 2599 is a known cause)"

  /** What a run of the tests does not fail for: the two known ways an accepted
    * program's proofs do not replay, and a check that ran out of time, which a
    * loaded machine can cause.
    */
  def tolerated(f: Finding): Boolean =
    f.kind == issue2587 || f.kind == noRecordedProof || f.kind.contains(
      "timed out"
    )

  def run(
      seed: Long,
      batches: Int,
      perBatch: Int,
      trials: Int,
      limit: FiniteDuration
  ): Report = {
    val rnd = new Random(seed)
    val counts = mutable.Map.empty[String, Int].withDefaultValue(0)
    val findings = List.newBuilder[Finding]
    val spaces = new CounterModel.Spaces

    (0 until batches).foreach { _ =>
      val batch = KnownPairsTest.batch(rnd.nextLong(), perBatch, spaces)
      // The models draw from a generator of their own. How many numbers a
      // search for a model uses depends on what inference did with the
      // pairs before, and the pairs of the next batch must not: a run with
      // a changed compiler has to check the same pairs.
      val modelRnd = new Random(rnd.nextLong())
      val search = new ProofSearch(batch.env)

      def judgment(p: Pair) =
        SubtypeJudgmentGen.Judgment(
          p.scope,
          p.left,
          p.right,
          SubtypeProof.Derivation.Same,
          Set.empty
        )

      // the outcome of each program about p, and of the proof search
      def outcomes(group: String, p: Pair): List[(String, String, Outcome)] = {
        val decls = batch.preambleFor(p)
        Context.values.toList.map { ctx =>
          val src = decls + program(judgment(p), ctx)
          val outcome = timed(limit)(check(src)) match {
            case Right(Some(o)) => o
            case Right(None)    => Outcome.TimedOut
            case Left(t)        =>
              Outcome.Crashed(s"${t.getClass.getName}: ${t.getMessage}")
          }
          counts(s"$group, $ctx, ${outcome.kind}") += 1
          (ctx.toString, src, outcome)
        }
      }

      def searched(group: String, p: Pair): Option[Either[String, Boolean]] = {
        val res =
          timed(limit)(search.subtype(p.left, p.right, p.scope.toMap)) match {
            case Right(Some(None))        => None
            case Right(Some(Some(proof))) =>
              Some(
                Right(
                  proof
                    .validate(batch.env, p.left, p.right, p.scope.toMap)
                    .isRight
                )
              )
            case Right(None) => Some(Left("timed out"))
            case Left(t)     =>
              Some(Left(s"${t.getClass.getName}: ${t.getMessage}"))
          }
        val name = res match {
          case None               => "no proof"
          case Some(Right(true))  => "proved"
          case Some(Right(false)) => "proof does not replay"
          case Some(Left(_))      => "crashed or timed out"
        }
        counts(s"$group, search, $name") += 1
        res
      }

      def broken(
          group: String,
          p: Pair,
          results: List[(String, String, Outcome)]
      ): Unit =
        results.foreach {
          // Issue 2587: a rewrite of the normalizer leaves a pattern
          // annotation that matching the two types can't explain. It is
          // listed apart from the rest, which are not known.
          case (ctx, src, o @ Outcome.Unproven(message))
              if message.contains("typed expr normalization") && message
                .contains("pattern annotation type mismatch") =>
            findings += Finding(issue2587, p, s"  in $ctx: $o\n$src")
          // Issue 2599 is one known cause: a witness nothing constrains,
          // of a kind no type in scope has.
          case (ctx, src, o @ Outcome.Unproven(message))
              if message.contains("annotation has no recorded proof") =>
            findings += Finding(noRecordedProof, p, s"  in $ctx: $o\n$src")
          case (
                ctx,
                src,
                o @ (Outcome.Unproven(_) | Outcome.Crashed(_) |
                Outcome.TimedOut)
              ) =>
            findings += Finding(s"$group: ${o.kind}", p, s"  in $ctx: $o\n$src")
          case _ => ()
        }

      batch.known.foreach { p =>
        val group = if (p.relation == Relation.Equal) "equal" else "subtype"
        broken(group, p, outcomes(group, p))
        searched(group, p) match {
          case Some(Right(false)) =>
            findings += Finding(s"$group: proof does not replay", p, "")
          case Some(Left(err)) =>
            findings += Finding(s"$group: search $err", p, "")
          case _ => ()
        }
      }

      // A failure of the model is reported as a finding and the pair is
      // left as not evaluated, so one bad pair does not end the hunt.
      def refute(p: Pair, tries: Int): CounterModel.Verdict =
        try
          batch.models.refute(p.left, p.right, p.scope.toList, modelRnd, tries)
        catch {
          case err: RuntimeException =>
            findings += Finding(
              "the counter-model failed",
              p,
              s"  ${err.getMessage}"
            )
            CounterModel.Verdict.Unknown
        }

      batch.candidates.foreach { p =>
        refute(p, trials) match {
          case verdict: CounterModel.Verdict.Refuted =>
            val results = outcomes("refuted", p)
            broken("refuted", p, results)
            results.foreach {
              case (ctx, src, Outcome.Accepted) =>
                findings += Finding(
                  "refuted: a program was accepted",
                  p,
                  s"  $verdict\n  in $ctx:\n$src"
                )
              case _ => ()
            }
            searched("refuted", p) match {
              case Some(Right(replays)) =>
                findings += Finding(
                  "refuted: the search proved it",
                  p,
                  s"  $verdict\n  the proof replays: $replays"
                )
              case Some(Left(err)) =>
                findings += Finding(s"refuted: search $err", p, "")
              case None => ()
            }
          case CounterModel.Verdict.Unknown =>
            counts("candidate, not evaluated") += 1
          case CounterModel.Verdict.NotRefuted =>
            // Not refuted is not known to hold. Where inference accepts
            // the pair, a far longer search for a counter-model is worth
            // its time: a model found now is a false judgment accepted.
            val results = outcomes("not refuted", p)
            broken("not refuted", p, results)
            val accepted = results.collect { case (ctx, _, Outcome.Accepted) =>
              ctx
            }
            val proved = searched("not refuted", p) match {
              case Some(Right(_)) => true
              case _              => false
            }
            if (accepted.nonEmpty || proved) {
              counts("not refuted, accepted or proved") += 1
              refute(p, trials * escalation) match {
                case verdict: CounterModel.Verdict.Refuted =>
                  findings += Finding(
                    "refuted after it was accepted",
                    p,
                    s"  $verdict\n  accepted in: ${accepted.mkString(", ")}; proved by the search: $proved"
                  )
                case _ => ()
              }
            }
        }
      }
    }
    Report(counts.toMap, findings.result())
  }
}

class KnownPairHuntTest extends munit.ScalaCheckSuite {
  override val munitTimeout: Duration = 4.hours

  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(2)

  // A small hunt on every run of the tests, from a seed ScalaCheck gives
  // (SubtypeJudgmentHunt.genSeed), so each run checks other pairs: no
  // program is accepted and no proof is found for a refuted pair, and
  // nothing crashes or fails to replay in a way that is not known.
  //
  // So this can fail on a change that has nothing to do with what it
  // finds. That is its purpose. The report says what was found, and
  // KNOWN_PAIR_SEED with KNOWN_PAIR_BATCHES=1 KNOWN_PAIR_COUNT=15
  // KNOWN_PAIR_TRIALS=40 runs the same pairs again.
  property("inference accepts no refuted pair in a small hunt") {
    forAllNoShrink(SubtypeJudgmentHunt.genSeed) { seed =>
      val report = KnownPairHunt.run(
        seed,
        batches = 1,
        perBatch = 15,
        trials = 40,
        60.seconds
      )
      val unknown = report.findings.filterNot(KnownPairHunt.tolerated)
      assert(unknown.isEmpty, s"seed $seed\n" + report.render)
    }
  }

  // The property says nothing if no candidate is refuted, which is a
  // matter of the sample, so it is checked on a fixed one.
  test("a small hunt refutes some candidates") {
    val report = KnownPairHunt.run(
      seed = 2596L,
      batches = 2,
      perBatch = 15,
      trials = 40,
      60.seconds
    )
    val refuted = report.counts.iterator.collect {
      case (k, n) if k.startsWith("refuted, search") => n
    }.sum
    assert(refuted > 5, report.render)
  }

  // KNOWN_PAIR_BATCHES sets how many batches of KNOWN_PAIR_COUNT pairs to
  // run, from KNOWN_PAIR_SEED, and KNOWN_PAIR_OUT names a file for the report.
  test("hunt with pairs of known relation") {
    val batches = sys.env.get("KNOWN_PAIR_BATCHES").map(_.toInt).getOrElse(0)
    assume(batches > 0, "set KNOWN_PAIR_BATCHES to run the hunt")
    val perBatch = sys.env.get("KNOWN_PAIR_COUNT").map(_.toInt).getOrElse(50)
    val seed = sys.env.get("KNOWN_PAIR_SEED").map(_.toLong).getOrElse(1L)
    val trials = sys.env.get("KNOWN_PAIR_TRIALS").map(_.toInt).getOrElse(100)
    val report = KnownPairHunt.run(seed, batches, perBatch, trials, 20.seconds)
    val text =
      s"seed=$seed batches=$batches perBatch=$perBatch trials=$trials\n" + report.render
    sys.env.get("KNOWN_PAIR_OUT") match {
      case Some(out) => Files.writeString(Paths.get(out), text): Unit
      case None      => println(text)
    }
  }
}
