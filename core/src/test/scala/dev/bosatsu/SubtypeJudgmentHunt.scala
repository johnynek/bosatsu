package dev.bosatsu

import cats.Id
import cats.data.{Ior, NonEmptyList, Validated}
import dev.bosatsu.rankn.{ProofSearch, SubtypeJudgmentGen, SubtypeProof, Type, TypeEnv}
import java.nio.file.{Files, Paths, StandardOpenOption}
import java.util.concurrent.{Executors, ThreadFactory, TimeoutException}
import scala.collection.mutable
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration._
import scala.util.Random

/** Runs generated subtyping judgments through inference as programs.
  *
  * A judgment from SubtypeJudgmentGen holds by construction. Each one is put
  * into the programs of [[Context]] that need it (a return type, a function
  * argument, an argument to a polymorphic function, a contravariant use, an
  * annotated let, a match, a constructor pattern and a constructor
  * application), and each program is type checked. An accepted program then
  * has its recorded proofs replayed by TypeValidator.
  *
  * Checks run on threads with a large stack, since inference recurses on the
  * depth of a type. A check that runs past its time limit can't be stopped,
  * so its thread keeps running; the hunt stops after five of them.
  */
object SubtypeJudgmentHunt {
  import SubtypeJudgmentGen.Judgment

  val preamble: String =
    """struct Box[a](get: a)
      |struct Sink[a](put: a -> Int)
      |struct Ref[a](get: a, put: a -> Int)
      |struct Ph[a: 👻*](n: Int)
      |struct Lift[f: +* -> *, a](get: f[a])
      |struct Hold[f: * -> *, a](get: f[a])
      |struct Feed[f: -* -> *, a](get: f[a])
      |type Poly = forall a. a -> a
      |type G[b] = forall a. (a -> b, b -> a)
      |type Hide = exists a. (a, a -> Int)
      |type Twice[a] = (a, a)
      |""".stripMargin

  private val constructorNames =
    Set("Int", "String", "Bool", "Option", "List", "Fn1", "Fn2", "Tuple2", "Box", "Sink", "Ref", "Ph", "Lift", "Hold", "Feed")

  lazy val env: TypeEnv[Kind.Arg] =
    infer(preamble) match {
      case Right((env, _)) => env
      case Left(err)       => sys.error(s"preamble failed: $err")
    }

  lazy val constructors: Vector[SubtypeJudgmentGen.Con] =
    SubtypeJudgmentGen.constructors(Type.builtInKinds ++ env.toKindMap, constructorNames)

  /** Aliases the generator can write, several of which hide a quantifier. */
  lazy val aliases: Vector[SubtypeJudgmentGen.Con] =
    SubtypeJudgmentGen.constructors(env.toKindMap, Set("Poly", "G", "Hide", "Twice"))

  def generator(rnd: Random, config: SubtypeJudgmentGen.Config): SubtypeJudgmentGen =
    new SubtypeJudgmentGen(rnd, constructors, aliases, env.normalizeAliasHead, env.expandAliasesDeep, config)

  def render(t: Type): String =
    TypeRef.document
      .document(
        TypeRefConverter.fromTypeA[Id](
          t,
          sk => TypeRef.TypeVar(s"${sk.name}_${sk.id}"),
          id => TypeRef.TypeVar(s"meta_$id"),
          d => TypeRef.TypeName(d.name)
        )
      )
      .render(100000)

  enum Context derives CanEqual {
    case Return, Argument, GenericArgument, Contra, Let, Match, BoxMatch, Construct
  }

  /** `ts` with every bound variable renamed to a, b, c, ... in the order
    * the binders appear. The generator names binders t0, t1, ..., so this
    * gives the same judgment spelled the way normalization spells it.
    */
  def canonical(ts: List[Type]): List[Type] = {
    val names = Iterator.from(0).map(i => Type.Var.Bound(if (i < 26) ('a' + i).toChar.toString else s"a$i"))
    def rename(vs: NonEmptyList[(Type.Var.Bound, Kind)], in: Type): (NonEmptyList[(Type.Var.Bound, Kind)], Type) = {
      val ns = vs.map { case (v, k) => (v, names.next(), k) }
      val sub = ns.toList.map { case (v, n, _) => (v: Type.Var) -> (Type.TyVar(n): Type) }.toMap
      (ns.map { case (_, n, k) => (n, k) }, Type.substituteVar(in, sub))
    }
    def loop(t: Type): Type = t match {
      case Type.ForAll(vs, in) => val (ns, in1) = rename(vs, in); Type.forAll(ns, loop(in1))
      case Type.Exists(vs, in) => val (ns, in1) = rename(vs, in); Type.exists(ns, loop(in1))
      case ta: Type.TyApply    => val (h, args) = Type.unapplyAll(ta); Type.applyAll(h, args.map(loop))
      case other               => other
    }
    ts.map(loop)
  }

  def program(j: Judgment, context: Context): String = {
    val l = render(j.left)
    val r = render(j.right)
    val used = Type.freeBoundTyVars(j.left :: j.right :: Nil).toSet
    val params = j.scope.collect {
      case (v, k) if used(v) =>
        if (k.isType) v.name else s"${v.name}: ${Kind.toDoc(k).render(80)}"
    }
    val ps = if (params.isEmpty) "" else params.mkString("[", ", ", "]")
    context match {
      case Context.Return   => s"def use$ps(v: $l) -> $r:\n  v\n"
      case Context.Argument => s"def use$ps(take: ($r) -> Int, v: $l) -> Int:\n  take(v)\n"
      // a polymorphic callee given simple arguments: Infer matches the
      // parameter types against the argument types and trusts the match
      case Context.GenericArgument =>
        s"def use$ps(take: forall qq. ($r, qq) -> Int, v: $l) -> Int:\n  take(v, 1)\n"
      case Context.Contra   => s"def use$ps(k: ($r) -> Int) -> (($l) -> Int):\n  k\n"
      case Context.Let      => s"def use$ps(v: $l) -> $r:\n  x: $r = v\n  x\n"
      case Context.Match    => s"def use$ps(v: $l) -> $r:\n  match v:\n    case y: y\n"
      case Context.BoxMatch => s"def use$ps(v: Box[$l]) -> Box[$r]:\n  match v:\n    case Box(y): Box(y)\n"
      case Context.Construct => s"def use$ps(v: $l) -> Box[$r]:\n  Box(v)\n"
    }
  }

  def infer(src: String): Either[String, (TypeEnv[Kind.Arg], Program[TypeEnv[Kind.Arg], TypedExpr[Declaration], List[Statement]])] =
    Parser.parse(Statement.parser, src) match {
      case Validated.Invalid(errs) => Left(s"PARSE: ${errs.head.showContext(LocationMap.Colorize.None).render(120)}")
      case Validated.Valid((_, stmts)) =>
        Package.inferBodyUnopt(TestUtils.testPackage, TestUtils.predefResolvedImport :: Nil, Nil, stmts) match {
          case Ior.Right(res) => Right(res)
          case Ior.Left(errs) => Left(messages(src, errs.toList))
          case Ior.Both(errs, _) => Left(messages(src, errs.toList))
        }
    }

  private def messages(src: String, errs: List[PackageError]): String = {
    val sm = Map(TestUtils.testPackage -> (LocationMap(src), src))
    errs.map(_.message(sm, LocationMap.Colorize.None)).mkString("\n")
  }

  enum Outcome derives CanEqual {
    case Accepted
    case Rejected(message: String)
    case Unproven(message: String)
    case Crashed(message: String)
    case TimedOut
    case Differs(message: String)
    case DiffersExpanded(message: String)

    def kind: String = this match {
      case Differs(_)         => "differs when bound variables are renamed"
      case DiffersExpanded(_) => "differs when aliases are expanded"
      case Accepted    => "accepted"
      case Rejected(_) => "rejected"
      case Unproven(_) => "accepted, proofs do not replay"
      case Crashed(_)  => "crashed"
      case TimedOut    => "timed out"
    }
  }

  def check(src: String): Outcome =
    infer(preamble + src) match {
      case Left(msg) if msg.startsWith("PARSE:") => Outcome.Crashed(msg)
      case Left(msg) => Outcome.Rejected(msg)
      case Right((fullEnv, prog)) =>
        // replays the proofs of the tree inference built, and of the trees
        // each rewrite after it builds, through normalization
        try {
          TypeValidator.normalizeWithRewriteValidation(TestUtils.testPackage, fullEnv, prog): Unit
          Outcome.Accepted
        } catch {
          case err: AssertionError => Outcome.Unproven(String.valueOf(err.getMessage))
        }
    }

  /** What the type-only judgment in Infer (ProofSearch.subtype) says. */
  enum TypeOnly derives CanEqual {
    case Proved, NoProof
    case BadProof(message: String)
    case Crashed(message: String)
  }

  def typeOnly(j: Judgment): TypeOnly =
    try {
      new ProofSearch(env).subtype(j.left, j.right, j.scopeKinds) match {
        case None    => TypeOnly.NoProof
        case Some(p) =>
          p.validate(env, j.left, j.right, j.scopeKinds) match {
            case Right(()) => TypeOnly.Proved
            case Left(err) => TypeOnly.BadProof(err.message)
          }
      }
    } catch { case t: Throwable => TypeOnly.Crashed(s"${t.getClass.getName}: ${t.getMessage}") }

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

  /** `kind` is "valid" for a generated judgment, which holds, or the name
    * of the mutation for a pair that may not hold.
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

    /** Whether this is a bug: an accepted program whose proofs do not
      * replay, a crash, a timeout, a type-only proof that does not replay,
      * or a valid judgment that is rejected.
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
    val counts = mutable.Map.empty[(String, Context, String), Int].withDefaultValue(0)
    var timeouts = 0
    var i = 0

    // SUBTYPE_HUNT_LOG names a file each program is appended to before it
    // is checked, to find one that hangs or uses up memory
    val log = sys.env.get("SUBTYPE_HUNT_LOG").map(Paths.get(_))
    def checkTimed(src: String): Outcome = {
      log.foreach(path => Files.writeString(path, src + "---\n", StandardOpenOption.CREATE, StandardOpenOption.APPEND): Unit)
      timed(limit)(check(src)) match {
        case Right(Some(o)) => o
        case Right(None)    => timeouts += 1; Outcome.TimedOut
        case Left(t)        => Outcome.Crashed(s"${t.getClass.getName}: ${t.getMessage}")
      }
    }

    def runContexts(kind: String, j: Judgment): Unit = {
      lazy val tOnly = typeOnly(j)
      val group = if (kind == "valid") "valid" else "mutant"
      val outcomes = Context.values.toList.map { ctx =>
        val src = program(j, ctx)
        val outcome = checkTimed(src)
        counts((group, ctx, outcome.kind)) += 1
        val f = Finding(kind, ctx, j, src, outcome, if (outcome == Outcome.Accepted && kind == "valid") TypeOnly.Proved else tOnly)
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
      val before = outcomes.collectFirst { case (Context.Return, o) => o }.getOrElse(Outcome.TimedOut)
      if (again.kind != before.kind) {
        counts((group, Context.Return, "differs when renamed")) += 1
        findings += Finding(kind, Context.Return, renamed, program(j, Context.Return) + "# renamed:\n" + src,
          Outcome.Differs(s"${before.kind} as written, ${again.kind} renamed"), tOnly)
      }
      // and with every alias expanded: an alias means the type it stands for
      val expanded = j.copy(left = env.expandAliasesDeep(j.left), right = env.expandAliasesDeep(j.right))
      if (!(expanded.left == j.left && expanded.right == j.right)) {
        val expandedSrc = program(expanded, Context.Return)
        val viaExpanded = checkTimed(expandedSrc)
        if (viaExpanded.kind != before.kind) {
          counts((group, Context.Return, "differs when expanded")) += 1
          findings += Finding(kind, Context.Return, expanded, program(j, Context.Return) + "# expanded:\n" + expandedSrc,
            Outcome.DiffersExpanded(s"${before.kind} as written, ${viaExpanded.kind} expanded"), tOnly)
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
            SubtypeJudgmentGen.mutate(genRnd, j, constructors).foreach { case (name, l, r) =>
              runContexts(name, j.copy(left = l, right = r, proof = SubtypeProof.Derivation.Same))
            }
          }
      }
    }
    Report(genBugs.result(), findings.result(), counts.toMap)
  }
}

class SubtypeJudgmentHuntTest extends munit.FunSuite {
  import SubtypeJudgmentHunt._

  override val munitTimeout: Duration = 2.hours

  test("generated judgments replay with SubtypeProof.Checker") {
    val rnd = new Random(42)
    val checker = new SubtypeProof.Checker(env)
    val failures = (1 to 500).flatMap { _ =>
      val j = generator(new Random(rnd.nextLong()), SubtypeJudgmentGen.Config.default)
        .judgment(rnd.nextInt(3))
      checker.validate(j.proof, j.left, j.right, j.scopeKinds).left.toOption.map { err =>
        s"${render(j.left)}  <:  ${render(j.right)}: ${err.message}"
      }
    }
    assert(failures.isEmpty, failures.take(10).mkString("\n"))
  }

  // The laws the hunt checks, on a small fixed sample, so every test run
  // checks them. A larger hunt (SUBTYPE_HUNT_COUNT) explores further.
  //
  // Every generated judgment holds, and these laws need no other ground
  // truth: an accepted program's proofs replay through normalization, no
  // check crashes or runs out of time, and renaming bound variables does
  // not change the outcome. A rejected judgment is incompleteness, which
  // this does not check.
  test("a small hunt finds no unproven acceptance, crash, or dependence on names") {
    val report = run(seed = 2567L, count = 40, SubtypeJudgmentGen.Config.default, mutants = true, 20.seconds)
    assertEquals(report.generatorBugs, Nil)
    val bad = report.findings.filter { f =>
      f.outcome match {
        case Outcome.Unproven(_) | Outcome.Crashed(_) | Outcome.TimedOut | Outcome.Differs(_) => true
        case _                                                                               => false
      }
    }
    assert(bad.isEmpty, bad.take(3).map(f => s"${f.outcome.kind}:\n${f.source}\n${f.outcome}").mkString("\n\n"))
  }

  test("check the programs in SUBTYPE_HUNT_PROGRAMS") {
    val path = sys.env.get("SUBTYPE_HUNT_PROGRAMS")
    assume(path.nonEmpty, "set SUBTYPE_HUNT_PROGRAMS to a file of programs separated by lines of ---")
    val programs = Files.readString(Paths.get(path.get))
      .split("\n---\n").toList.map(_.trim).filter(_.nonEmpty)
    val showTrees = sys.env.get("SUBTYPE_HUNT_TREES").contains("1")
    val text = programs.map { src =>
      val outcome = check(src + "\n")
      val trees =
        if (!showTrees) ""
        else infer(preamble + src + "\n") match {
          case Right((fullEnv, prog)) =>
            val normalized = TypedExprNormalization.normalizeAll(
              TestUtils.testPackage, TypedExprLoopRecurLowering.lowerAll(prog.lets), fullEnv)
            def show(lets: List[(Identifier.Bindable, RecursionKind, TypedExpr[Declaration])]) =
              lets.map { case (n, _, te) => s"${n.sourceCodeRepr} = ${te.repr.render(100)}" }.mkString("\n", "\n", "\n")
            show(prog.lets) + "# normalized:" + show(normalized)
          case Left(_)          => ""
        }
      val detail = outcome match {
        case Outcome.Rejected(m) => m.linesIterator.drop(6).take(6).mkString("\n")
        case Outcome.Unproven(m) => m
        case Outcome.Crashed(m)  => m
        case _                   => ""
      }
      s"$src\n=> ${outcome.kind}\n$detail\n$trees"
    }.mkString("\n#####\n")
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
    val higher = sys.env.get("SUBTYPE_HUNT_HK").map(_.toDouble).getOrElse(SubtypeJudgmentGen.Config.default.higherKindChance)
    val config = SubtypeJudgmentGen.Config.default.copy(fuel = fuel, polytypeWitnessChance = poly, higherKindChance = higher)
    val report = run(seed, count, config, mutants, 20.seconds)

    val out = new StringBuilder
    out ++= s"seed=$seed count=$count mutants=$mutants config=$config\n"
    out ++= s"generator bugs: ${report.generatorBugs.length}\n"
    report.generatorBugs.take(5).foreach(b => out ++= b + "\n\n")
    out ++= "\ncounts:\n"
    report.counts.toList.sortBy(_._1.toString).foreach { case (k, n) => out ++= s"  $k: $n\n" }
    val groups = report.findings.groupBy { f =>
      val tOnly = f.typeOnly match {
        case TypeOnly.BadProof(_) => "type-only bad proof"
        case TypeOnly.Crashed(_)  => "type-only crashed"
        case other                => s"type-only $other"
      }
      (if (f.kind == "valid") "valid" else "mutant", f.context, f.outcome.kind, tOnly)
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
          case Outcome.Rejected(m) => out ++= m.linesIterator.drop(6).take(8).mkString("", "\n", "\n")
          case Outcome.Unproven(m) => out ++= m.linesIterator.take(12).mkString("", "\n", "\n")
          case Outcome.Crashed(m)  => out ++= m.linesIterator.take(6).mkString("", "\n", "\n")
          case Outcome.Differs(m)  => out ++= m + "\n"
          case Outcome.DiffersExpanded(m) => out ++= m + "\n"
          case _                   => ()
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
