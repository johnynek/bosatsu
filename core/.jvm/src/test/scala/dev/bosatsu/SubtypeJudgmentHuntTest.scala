package dev.bosatsu

import dev.bosatsu.rankn.{SubtypeJudgmentGen, SubtypeProof}
import java.nio.file.{Files, Paths, StandardOpenOption}
import java.util.concurrent.{Executors, ThreadFactory, TimeoutException}
import org.scalacheck.Prop.forAllNoShrink
import org.scalacheck.Test
import scala.collection.mutable
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._
import scala.util.Random

/** The hunt over generated judgments (see SubtypeJudgmentHunt), JVM only since
  * it needs threads and files.
  *
  * Checks run on threads with a large stack, since inference recurses on the
  * depth of a type. A check that runs past its time limit can't be stopped, so
  * its thread keeps running; the hunt stops after five of them.
  */
object SubtypeJudgmentHuntRunner {
  import SubtypeJudgmentGen.Judgment
  import SubtypeJudgmentHunt._

  private val pool: ExecutionContext = ExecutionContext.fromExecutor(
    Executors.newCachedThreadPool(new ThreadFactory {
      def newThread(r: Runnable): Thread = {
        val t = new Thread(null, r, "subtype-hunt", 1L << 27)
        t.setDaemon(true)
        t
      }
    })
  )

  def timed[A](limit: FiniteDuration)(a: => A): Either[Throwable, Option[A]] =
    try Right(Some(Await.result(Future(a)(using pool), limit)))
    catch {
      case _: TimeoutException => Right(None)
      case t: Throwable        => Left(t)
    }

  /** `kind` is "valid" for a generated judgment, which holds, or the name of
    * the mutation for a pair that may not hold.
    */
  final case class Finding(
      kind: String,
      context: Context,
      judgment: Judgment,
      source: String,
      outcome: Outcome,
      typeOnly: TypeOnly
  ) {
    def valid: Boolean = kind == "valid" || typeOnly == TypeOnly.Proved

    /** Whether this is a bug: an accepted program whose proofs do not replay, a
      * crash, a timeout, a type-only proof that does not replay, or a valid
      * judgment that is rejected.
      */
    def interesting: Boolean = {
      val badProof = typeOnly match {
        case TypeOnly.BadProof(_) => true
        case _                    => false
      }
      outcome match {
        case Outcome.Accepted    => badProof
        case Outcome.Rejected(_) => valid || badProof
        case _                   => true
      }
    }
  }

  final case class Report(
      generatorBugs: List[String],
      findings: List[Finding],
      counts: Map[(String, Context, String), Int]
  )

  def run(
      seed: Long,
      count: Int,
      config: SubtypeJudgmentGen.Config,
      mutants: Boolean,
      limit: FiniteDuration
  ): Report = {
    val rnd = new Random(seed)
    val checker = new SubtypeProof.Checker(env)
    val genBugs = List.newBuilder[String]
    val findings = List.newBuilder[Finding]
    val counts =
      mutable.Map.empty[(String, Context, String), Int].withDefaultValue(0)
    var timeouts = 0
    var i = 0

    // SUBTYPE_HUNT_LOG names a file each program is appended to before it
    // is checked, to find one that hangs or uses up memory
    val log = sys.env.get("SUBTYPE_HUNT_LOG").map(Paths.get(_))
    def checkTimed(src: String): Outcome = {
      log.foreach(path =>
        Files.writeString(
          path,
          src + "---\n",
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
        ): Unit
      )
      timed(limit)(check(src)) match {
        case Right(Some(o)) => o
        case Right(None)    => timeouts += 1; Outcome.TimedOut
        case Left(t)        =>
          Outcome.Crashed(s"${t.getClass.getName}: ${t.getMessage}")
      }
    }

    def runContexts(kind: String, j: Judgment): Unit = {
      lazy val tOnly = typeOnly(j)
      val group = if (kind == "valid") "valid" else "mutant"
      val outcomes = Context.values.toList.map { ctx =>
        val src = program(j, ctx)
        val outcome = checkTimed(src)
        counts((group, ctx, outcome.kind)) += 1
        val f = Finding(
          kind,
          ctx,
          j,
          src,
          outcome,
          if (outcome == Outcome.Accepted && kind == "valid") TypeOnly.Proved
          else tOnly
        )
        if (f.interesting) findings += f
        (ctx, outcome)
      }
      // the same judgment with its bound variables renamed has the same outcome
      val (cl, cr) = canonical(j.left :: j.right :: Nil) match {
        case l :: r :: Nil => (l, r)
        case _             => (j.left, j.right)
      }
      val renamed = j.copy(left = cl, right = cr)
      val src = program(renamed, Context.Return)
      val again = checkTimed(src)
      val before = outcomes
        .collectFirst { case (Context.Return, o) => o }
        .getOrElse(Outcome.TimedOut)
      if (again.kind != before.kind) {
        counts((group, Context.Return, "differs when renamed")) += 1
        findings += Finding(
          kind,
          Context.Return,
          renamed,
          program(j, Context.Return) + "# renamed:\n" + src,
          Outcome.Differs(s"${before.kind} as written, ${again.kind} renamed"),
          tOnly
        )
      }
      // and with every alias expanded: an alias means the type it stands for
      val expanded = j.copy(
        left = env.expandAliasesDeep(j.left),
        right = env.expandAliasesDeep(j.right)
      )
      if (!(expanded.left == j.left && expanded.right == j.right)) {
        val expandedSrc = program(expanded, Context.Return)
        val viaExpanded = checkTimed(expandedSrc)
        if (viaExpanded.kind != before.kind) {
          counts((group, Context.Return, "differs when expanded")) += 1
          findings += Finding(
            kind,
            Context.Return,
            expanded,
            program(j, Context.Return) + "# expanded:\n" + expandedSrc,
            Outcome.DiffersExpanded(
              s"${before.kind} as written, ${viaExpanded.kind} expanded"
            ),
            tOnly
          )
        }
      }
      // and with binders nothing uses added: normalizing drops them, so
      // the type is the same. A let annotation and a parameter's type are
      // read differently, so both programs are checked.
      val padded = j.copy(
        left = withUnusedBinders(j.left),
        right = withUnusedBinders(j.right)
      )
      List(Context.Return, Context.Let).foreach { ctx =>
        val paddedSrc = program(padded, ctx)
        val viaPadded = checkTimed(paddedSrc)
        val asWritten = outcomes
          .collectFirst { case (`ctx`, o) => o }
          .getOrElse(Outcome.TimedOut)
        if (viaPadded.kind != asWritten.kind) {
          counts((group, ctx, "differs when unused binders are added")) += 1
          findings += Finding(
            kind,
            ctx,
            padded,
            program(j, ctx) + "# with unused binders:\n" + paddedSrc,
            Outcome.DiffersPadded(
              s"${asWritten.kind} as written, ${viaPadded.kind} with unused binders"
            ),
            tOnly
          )
        }
      }
    }

    while (i < count && timeouts < 5) {
      i += 1
      val genRnd = new Random(rnd.nextLong())
      val gen = generator(genRnd, config)
      val j = gen.judgment(rnd.nextInt(3))
      checker.validate(j.proof, j.left, j.right, j.scopeKinds) match {
        case Left(err) =>
          genBugs += s"${render(j.left)}  <:  ${render(j.right)}\n  ${err.message}\n  proof: ${j.proof}"
        case Right(()) =>
          if (!j.left.sameAs(j.right)) runContexts("valid", j)
          if (mutants) {
            SubtypeJudgmentGen.mutate(genRnd, j, constructors).foreach {
              case (name, l, r) =>
                runContexts(
                  name,
                  j.copy(
                    left = l,
                    right = r,
                    proof = SubtypeProof.Derivation.Same
                  )
                )
            }
          }
      }
    }
    Report(genBugs.result(), findings.result(), counts.toMap)
  }
}

class SubtypeJudgmentHuntTest extends munit.ScalaCheckSuite {
  import SubtypeJudgmentHunt._
  import SubtypeJudgmentHuntRunner._

  override val munitTimeout: Duration = 2.hours

  // The two properties below take a seed from ScalaCheck (genSeed), so each
  // run of the tests checks other judgments than the last.
  override def scalaCheckTestParameters: Test.Parameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(2)

  property("generated judgments replay with SubtypeProof.Checker") {
    forAllNoShrink(genSeed) { seed =>
      val rnd = new Random(seed)
      val checker = new SubtypeProof.Checker(env)
      val failures = (1 to 250).flatMap { _ =>
        val j = generator(
          new Random(rnd.nextLong()),
          SubtypeJudgmentGen.Config.default
        )
          .judgment(rnd.nextInt(3))
        checker
          .validate(j.proof, j.left, j.right, j.scopeKinds)
          .left
          .toOption
          .map { err =>
            s"${render(j.left)}  <:  ${render(j.right)}: ${err.message}"
          }
      }
      assert(
        failures.isEmpty,
        s"seed $seed:\n" + failures.take(10).mkString("\n")
      )
    }
  }

  // The laws the hunt checks, on a small fixed sample, so every test run
  // checks them. A larger hunt (SUBTYPE_HUNT_COUNT) explores further.
  //
  // Every generated judgment holds, and these laws need no other ground
  // truth: an accepted program's proofs replay through normalization, no
  // check crashes or runs out of time, and renaming bound variables or
  // expanding aliases does not change the outcome. A rejected judgment is
  // incompleteness, which this does not check.
  //
  // The hunt also adds binders nothing uses, which has known exceptions, so
  // this does not check it. Each one found so far changes a rejection, never
  // a proof that replays, and needs a polytype witness, which only
  // SubtypeProof.exact chooses (#2586).
  //
  // The seed is ScalaCheck's, so this can fail on a change that has nothing
  // to do with what it finds. SUBTYPE_HUNT_SEED with SUBTYPE_HUNT_COUNT=20
  // runs the same judgments again.
  property(
    "a small hunt finds no unproven acceptance, crash, or dependence on spelling"
  ) {
    forAllNoShrink(genSeed) { seed =>
      val report = run(
        seed,
        count = 20,
        SubtypeJudgmentGen.Config.default,
        mutants = true,
        20.seconds
      )
      assertEquals(report.generatorBugs, Nil, s"seed $seed")
      val bad = report.findings.filter { f =>
        f.outcome match {
          case Outcome.Unproven(_) | Outcome.Crashed(_) | Outcome.TimedOut |
              Outcome.Differs(_) | Outcome.DiffersExpanded(_) =>
            true
          case _ => false
        }
      }
      assert(
        bad.isEmpty,
        s"seed $seed:\n" + bad
          .take(3)
          .map(f => s"${f.outcome.kind}:\n${f.source}\n${f.outcome}")
          .mkString("\n\n")
      )
    }
  }

  // Checking this never ended, on the commit this branch started from too.
  // The occurs check missed the meta being solved behind a solved
  // existential meta, which zonk does not look past, and the solution made
  // a cycle that zonking then followed forever. It holds only with a
  // polytype witness (t8 := forall x. x), so a rejection is fine; what
  // matters is that the check ends.
  test("solving a meta behind an existential meta does not make a cycle") {
    val src =
      """def use(v: Poly) -> exists t8. t8 -> Sink[exists t7. Option[t8]]:
        |  v
        |""".stripMargin
    timed(60.seconds)(check(src)) match {
      case Right(Some(_)) => ()
      case Right(None)    => fail("type checking did not end within a minute")
      case Left(err)      => fail(s"type checking crashed: $err")
    }
  }

  // Each level of this nest checks a forall over an exists against an exists
  // over a forall, and it fails only at the bottom. Trying both orders of
  // quantifiers at every level took time that doubled with each level; the
  // second order is tried only outside a retry (Infer.RetryScope), so the
  // time is at most quadratic in the depth.
  test(
    "a nest of checks that fail in both orders of quantifiers ends quickly"
  ) {
    def nest(depth: Int, source: Boolean): String =
      if (depth == 0) (if (source) "Int" else "String")
      else {
        val inner = nest(depth - 1, source)
        if (source)
          s"forall a$depth. exists b$depth. Box[($inner, b$depth, a$depth -> a$depth)]"
        else
          s"exists c$depth. forall d$depth. Box[($inner, c$depth, d$depth -> d$depth)]"
      }
    val src =
      s"def use(v: ${nest(24, source = true)}) -> ${nest(24, source = false)}:\n  x = v\n  x\n"
    timed(60.seconds)(check(src)) match {
      case Right(Some(Outcome.Rejected(_))) => ()
      case Right(Some(other))               =>
        fail(s"expected a type error, got ${other.kind}")
      case Right(None) => fail("type checking did not end within a minute")
      case Left(err)   => fail(s"type checking crashed: $err")
    }
  }

  // Issue 2586. Each level of these nests fails over hidden types and is
  // tried again: a function whose calls each hide a type, used at one
  // hidden type for every call, has its judgment derived with the witness
  // at a bound. An application to values that each hide a type is checked
  // with its type parameter at a bound, and a constructor applied to such
  // values is checked against an existential with its variable at one. A
  // retry at every level inside the
  // retry of the level above would double the time with each level, and
  // none of these would end. A term has its own retries once however many
  // retries are made around it, and nothing is tried twice inside the retry
  // of a judgment (Infer.RetryScope), so the number of checks grows with a
  // power of the depth instead.
  test("a nest of checks that are tried again at their bounds ends") {
    // each call hides a type, at every level
    def perCall(depth: Int, invariant: Boolean): String =
      if (depth == 0) "Int"
      else {
        val hidden =
          if (invariant) s"(a$depth, a$depth -> Int)" else s"(a$depth -> Int)"
        s"Bool -> exists a$depth. ($hidden, ${perCall(depth - 1, invariant)})"
      }
    // one type is hidden for every call, at every level
    def once(depth: Int, invariant: Boolean): String =
      if (depth == 0) "Int"
      else {
        val hidden =
          if (invariant) s"(a$depth, a$depth -> Int)" else s"(a$depth -> Int)"
        s"exists a$depth. Bool -> ($hidden, ${once(depth - 1, invariant)})"
      }
    def ends(src: String): Outcome =
      timed(60.seconds)(check(src)) match {
        case Right(Some(outcome)) => outcome
        case Right(None) => fail("type checking did not end within a minute")
        case Left(err)   => fail(s"type checking crashed: $err")
      }
    val depth = 24
    // a name, an annotated let, and an argument
    def programs(source: String, target: String): List[String] =
      List(
        s"def use(v: $source) -> $target:\n  v\n",
        s"def use(v: $source) -> $target:\n  x: $target = v\n  x\n",
        s"def use(take: ($target) -> Int, v: $source) -> Int:\n  take(v)\n"
      )
    // With the hidden type both ways no level has a witness, so every level
    // fails over a hidden type, every retry does too, and nothing proves
    // the judgment.
    programs(perCall(depth, invariant = true), once(depth, invariant = true))
      .foreach { src =>
        ends(src) match {
          case Outcome.Rejected(_) => ()
          case other => fail(s"expected a type error, got ${other.kind}")
        }
      }
    def accepts(src: String): Unit =
      ends(src) match {
        case Outcome.Accepted => ()
        case other            =>
          fail(
            s"expected the program to type check, got ${other.kind}:\n$other"
          )
      }
    // With it contravariant, a bound is the witness at each level, and each
    // level needs its bound inside the retry of the level above.
    programs(perCall(depth, invariant = false), once(depth, invariant = false))
      .foreach(accepts)
    val values =
      """def pkgs(b: Bool) -> exists a. List[a]:
        |  if b: [1]
        |  else: ["a"]
        |def pick(b: Bool) -> exists a. (a -> Int):
        |  if b: (x: Int) -> x
        |  else: (_: String) -> 0
        |def hide(b: Bool) -> exists a. a:
        |  if b: 1
        |  else: "a"
        |ps: List[exists a. List[a]] = [pkgs(True), pkgs(False)]
        |def total(_: List[List[a]], _: Int) -> Int: 0
        |""".stripMargin
    // an application that needs a bound in an argument of another that does
    val calls = (1 to depth).foldLeft("0")((inner, _) => s"total(ps, $inner)")
    accepts(s"${values}main = $calls\n")
    // and one that fails at every bound, at every level: `a` is both ways
    val failing = (1 to depth).foldLeft("0")((inner, _) =>
      s"inv3(hide(True), pick(False), $inner)"
    )
    ends(
      s"${values}def inv3(_: a, _: a -> Int, _: Int) -> Int: 0\nmain = $failing\n"
    ) match {
      case Outcome.Rejected(_) => ()
      case other => fail(s"expected a type error, got ${other.kind}")
    }
    // a term checked against an existential inside another: with the
    // hidden type one way each level has its bound, and with it both ways
    // none has, and each level fails over hidden types
    def pairs(level: Int, invariant: Boolean): (String, String) =
      if (level == 0) ("Int", "0")
      else {
        val (tpe, term) = pairs(level - 1, invariant)
        if (invariant)
          (
            s"exists a$level. (a$level -> Int, a$level, $tpe)",
            s"(pick(True), hide(False), $term)"
          )
        else
          (
            s"exists a$level. (a$level -> Int, a$level -> Int, $tpe)",
            s"(pick(True), pick(False), $term)"
          )
      }
    val (oneWay, oneWayTerm) = pairs(depth, invariant = false)
    accepts(s"${values}main: $oneWay = $oneWayTerm\n")
    val (bothWays, bothWaysTerm) = pairs(depth, invariant = true)
    ends(s"${values}main: $bothWays = $bothWaysTerm\n") match {
      case Outcome.Rejected(_) => ()
      case other => fail(s"expected a type error, got ${other.kind}")
    }
  }

  test("check the programs in SUBTYPE_HUNT_PROGRAMS") {
    val path = sys.env.get("SUBTYPE_HUNT_PROGRAMS")
    assume(
      path.nonEmpty,
      "set SUBTYPE_HUNT_PROGRAMS to a file of programs separated by lines of ---"
    )
    val programs = Files
      .readString(Paths.get(path.get))
      .split("\n---\n")
      .toList
      .map(_.trim)
      .filter(_.nonEmpty)
    val showTrees = sys.env.get("SUBTYPE_HUNT_TREES").contains("1")
    val text = programs
      .map { src =>
        val outcome = check(src + "\n")
        val trees =
          if (!showTrees) ""
          else
            infer(preamble + src + "\n") match {
              case Right((fullEnv, prog)) =>
                val normalized = TypedExprNormalization.normalizeAll(
                  TestUtils.testPackage,
                  TypedExprLoopRecurLowering.lowerAll(prog.lets),
                  fullEnv
                )
                def show(
                    lets: List[
                      (
                          Identifier.Bindable,
                          RecursionKind,
                          TypedExpr[Declaration]
                      )
                    ]
                ) =
                  lets
                    .map { case (n, _, te) =>
                      s"${n.sourceCodeRepr} = ${te.repr.render(100)}"
                    }
                    .mkString("\n", "\n", "\n")
                show(prog.lets) + "# normalized:" + show(normalized)
              case Left(_) => ""
            }
        val detail = outcome match {
          case Outcome.Rejected(m) =>
            m.linesIterator.drop(6).take(6).mkString("\n")
          case Outcome.Unproven(m) => m
          case Outcome.Crashed(m)  => m
          case _                   => ""
        }
        s"$src\n=> ${outcome.kind}\n$detail\n$trees"
      }
      .mkString("\n#####\n")
    sys.env.get("SUBTYPE_HUNT_OUT") match {
      case Some(out) => Files.writeString(Paths.get(out), text): Unit
      case None      => println(text)
    }
  }

  test("hunt for inference bugs with generated judgments") {
    val count = sys.env.get("SUBTYPE_HUNT_COUNT").map(_.toInt).getOrElse(0)
    assume(count > 0, "set SUBTYPE_HUNT_COUNT to run the hunt")
    val seed = sys.env.get("SUBTYPE_HUNT_SEED").map(_.toLong).getOrElse(1L)
    val poly = sys.env.get("SUBTYPE_HUNT_POLY").map(_.toDouble).getOrElse(0.0)
    val fuel = sys.env.get("SUBTYPE_HUNT_FUEL").map(_.toInt).getOrElse(6)
    val mutants = sys.env.get("SUBTYPE_HUNT_MUTANTS").forall(_ != "0")
    val higher = sys.env
      .get("SUBTYPE_HUNT_HK")
      .map(_.toDouble)
      .getOrElse(SubtypeJudgmentGen.Config.default.higherKindChance)
    val config = SubtypeJudgmentGen.Config.default.copy(
      fuel = fuel,
      polytypeWitnessChance = poly,
      higherKindChance = higher
    )
    val report = run(seed, count, config, mutants, 20.seconds)

    val out = new StringBuilder
    out ++= s"seed=$seed count=$count mutants=$mutants config=$config\n"
    out ++= s"generator bugs: ${report.generatorBugs.length}\n"
    report.generatorBugs.take(5).foreach(b => out ++= b + "\n\n")
    out ++= "\ncounts:\n"
    report.counts.toList.sortBy(_._1.toString).foreach { case (k, n) =>
      out ++= s"  $k: $n\n"
    }
    val groups = report.findings.groupBy { f =>
      val tOnly = f.typeOnly match {
        case TypeOnly.BadProof(_) => "type-only bad proof"
        case TypeOnly.Crashed(_)  => "type-only crashed"
        case other                => s"type-only $other"
      }
      (
        if (f.kind == "valid") "valid" else "mutant",
        f.context,
        f.outcome.kind,
        tOnly
      )
    }
    groups.toList.sortBy(_._1.toString).foreach { case (key, fs) =>
      out ++= s"\n==== $key: ${fs.length}\n"
      fs.sortBy(_.source.length).take(4).foreach { f =>
        out ++= s"-- ${f.kind} tags=${f.judgment.tags.toList.sorted.mkString(",")}\n${f.source}"
        f.typeOnly match {
          case TypeOnly.BadProof(m) => out ++= s"type-only: $m\n"
          case TypeOnly.Crashed(m)  => out ++= s"type-only crashed: $m\n"
          case _                    => ()
        }
        f.outcome match {
          case Outcome.Rejected(m) =>
            out ++= m.linesIterator.drop(6).take(8).mkString("", "\n", "\n")
          case Outcome.Unproven(m) =>
            out ++= m.linesIterator.take(12).mkString("", "\n", "\n")
          case Outcome.Crashed(m) =>
            out ++= m.linesIterator.take(6).mkString("", "\n", "\n")
          case Outcome.Differs(m)         => out ++= m + "\n"
          case Outcome.DiffersExpanded(m) => out ++= m + "\n"
          case _                          => ()
        }
      }
    }
    val text = out.result()
    sys.env.get("SUBTYPE_HUNT_OUT") match {
      case Some(path) => Files.writeString(Paths.get(path), text): Unit
      case None       => println(text)
    }
  }
}
