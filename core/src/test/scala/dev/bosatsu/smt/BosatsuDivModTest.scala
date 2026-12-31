package dev.bosatsu.smt

import dev.bosatsu.PredefImpl
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.forAll
import org.scalacheck.rng.Seed
import scala.concurrent.duration.DurationInt

/** `SmtExpr.bosatsuDiv` and `bosatsuMod` must mean exactly Bosatsu's `div` and
  * `mod_Int` under SMT-LIB semantics, or the recursion check could prove a
  * false termination goal.
  */
class BosatsuDivModTest extends munit.ScalaCheckSuite {

  // some tests ask z3: see Z3BatchSuite for how slow that can be
  override val munitTimeout = 5.minutes

  import SmtExpr.*
  import LinearBoundsGens.{Env, bigIntGen, byZeroChoices, evalBool, evalInt}

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(
      if (dev.bosatsu.Platform.isJvm) 2000 else 300
    )

  // Bosatsu's documented semantics, stated independently of PredefImpl:
  // Python's floor division, with x / 0 == 0 and x % 0 == x
  private def specDiv(x: BigInt, d: BigInt): BigInt =
    if (d == 0) BigInt(0)
    else {
      val q = x / d // truncates toward zero
      if ((x % d != 0) && ((x < 0) != (d < 0))) q - 1 else q
    }

  private def specMod(x: BigInt, d: BigInt): BigInt =
    if (d == 0) x else x - d * specDiv(x, d)

  private def predefDiv(x: BigInt, d: BigInt): BigInt =
    BigInt(PredefImpl.divBigInteger(x.bigInteger, d.bigInteger))

  private def predefMod(x: BigInt, d: BigInt): BigInt =
    BigInt(PredefImpl.modBigInteger(x.bigInteger, d.bigInteger))

  private val x = Var[SmtSort.IntSort]("x")
  private val d = Var[SmtSort.IntSort]("d")

  // the numerator and divisor as variables or as constants, in every
  // combination, since the lowering treats a constant divisor specially
  private def shapes(xv: BigInt, dv: BigInt): List[(IntExpr, IntExpr)] =
    for {
      num <- List[IntExpr](x, IntConst(xv))
      den <- List[IntExpr](d, IntConst(dv))
    } yield (num, den)

  private def mismatches(xv: BigInt, dv: BigInt): List[String] = {
    val env0 = Map("x" -> xv, "d" -> dv)
    for {
      (num, den) <- shapes(xv, dv)
      bz <- byZeroChoices
      env = Env(env0, Map.empty, bz)
      (name, term, expected) <- List(
        ("div", bosatsuDiv(num, den), predefDiv(xv, dv)),
        ("mod_Int", bosatsuMod(num, den), predefMod(xv, dv))
      )
      got = evalInt(term, env)
      if got != expected
    } yield s"$xv $name $dv: expected $expected, SMT-LIB term $term gives $got"
  }

  test(
    "PredefImpl div and mod_Int are Python's floor division, with x / 0 == 0 and x % 0 == x"
  ) {
    forAll(bigIntGen, bigIntGen) { (xv, dv) =>
      Prop(
        predefDiv(xv, dv) == specDiv(xv, dv) && predefMod(xv, dv) == specMod(
          xv,
          dv
        )
      ) :|
        s"$xv, $dv: ${predefDiv(xv, dv)}, ${predefMod(xv, dv)}"
    }
  }

  test("the spec matches Python on fixed cases") {
    // values from Python 3: (x // d, x % d)
    val cases = List(
      (7, 3, 2, 1),
      (-7, 3, -3, 2),
      (7, -3, -3, -2),
      (-7, -3, 2, -1),
      (5, -3, -2, -1),
      (6, -3, -2, 0),
      (-6, 3, -2, 0),
      (0, -5, 0, 0),
      (1, -1, -1, 0),
      (-1, 2, -1, 1)
    )
    cases.foreach { case (xv, dv, q, r) =>
      assertEquals(specDiv(xv, dv), BigInt(q), s"$xv // $dv")
      assertEquals(specMod(xv, dv), BigInt(r), s"$xv % $dv")
    }
    assertEquals(specDiv(5, 0), BigInt(0))
    assertEquals(specMod(5, 0), BigInt(5))
  }

  property("bosatsuDiv and bosatsuMod evaluate to Bosatsu's div and mod_Int") {
    forAll(bigIntGen, bigIntGen) { (xv, dv) =>
      val bad = mismatches(xv, dv)
      Prop(bad.isEmpty) :| bad.mkString("\n")
    }
  }

  test(
    "bosatsuDiv and bosatsuMod agree with Bosatsu on every small numerator and divisor"
  ) {
    for {
      xv <- -30 to 30
      dv <- -9 to 9
    } assertEquals(mismatches(xv, dv), Nil)
  }

  private def divisors(e: SmtExpr[?]): List[IntExpr] =
    e match {
      case Div(n, den)  => den :: divisors(n) ::: divisors(den)
      case Mod(n, den)  => den :: divisors(n) ::: divisors(den)
      case Add(args)    => args.toList.flatMap(divisors)
      case Sub(args)    => args.toList.flatMap(divisors)
      case Mul(args)    => args.toList.flatMap(divisors)
      case Ite(c, a, b) => divisors(c) ::: divisors(a) ::: divisors(b)
      case EqInt(a, b)  => divisors(a) ::: divisors(b)
      case Gt(a, b)     => divisors(a) ::: divisors(b)
      case _            => Nil
    }

  private def hasIte(e: SmtExpr[?]): Boolean =
    e match {
      case Ite(_, _, _) => true
      case Div(n, den)  => hasIte(n) || hasIte(den)
      case Mod(n, den)  => hasIte(n) || hasIte(den)
      case Add(args)    => args.exists(hasIte)
      case Sub(args)    => args.exists(hasIte)
      case Mul(args)    => args.exists(hasIte)
      case _            => false
    }

  property(
    "a constant divisor gives no ite, and SMT-LIB div and mod only by a positive constant"
  ) {
    forAll(bigIntGen) { dv =>
      val terms = List(bosatsuDiv(x, IntConst(dv)), bosatsuMod(x, IntConst(dv)))
      Prop(terms.forall { t =>
        !hasIte(t) && divisors(t).forall {
          case IntConst(k) => k > 0
          case _           => false
        }
      }) :| terms.mkString("\n")
    }
  }

  test(
    "a variable divisor only reaches SMT-LIB div and mod as d or -d, under a guard"
  ) {
    List(bosatsuDiv(x, d), bosatsuMod(x, d)).foreach { t =>
      t match {
        case Ite(
              EqInt(`d`, IntConst(zero)),
              _,
              Ite(Gt(`d`, IntConst(zero1)), pos, neg)
            ) =>
          assertEquals(zero, BigInt(0))
          assertEquals(zero1, BigInt(0))
          assertEquals(divisors(pos), List(d))
          assertEquals(divisors(neg), List(Sub(Vector(IntConst(BigInt(0)), d))))
        case other =>
          fail(s"unexpected shape: $other")
      }
    }
  }

  // An independent check of the SMT-LIB side, with the real solver instead of
  // the test evaluator.
  private def z3Unsat(
      ints: Vector[String],
      assertions: Vector[BoolExpr]
  ): Unit = {
    val queries = assertions.map { assertion =>
      Z3Api.Query(
        SmtCommand.SetLogic.QF_LIA,
        ints.map(_ -> SmtSort.IntS),
        Vector(assertion)
      )
    }
    val results = Z3Api.runAll(queries, Z3Oracle.runner)
    assertEquals(results.size, queries.size)
    queries.zip(results).foreach { case (query, result) =>
      val smt2 = SmtLibRender.renderScript(query.script)
      result match {
        case Right(status) => assertEquals(status, Z3Api.Status.Unsat, smt2)
        case Left(err)     => fail(s"z3 failed: ${err.message}\n$smt2")
      }
    }
  }

  test("z3 agrees with Bosatsu on every small constant numerator and divisor") {
    val mismatches =
      for {
        xv <- (-12 to 12).toVector
        dv <- (-6 to 6).toVector
        (term, expected) <- Vector(
          bosatsuDiv(IntConst(xv), IntConst(dv)) -> predefDiv(xv, dv),
          bosatsuMod(IntConst(xv), IntConst(dv)) -> predefMod(xv, dv)
        )
      } yield Not(EqInt(term, IntConst(expected)))
    z3Unsat(Vector.empty, Vector(Or(mismatches)))
  }

  test(
    "z3 proves bosatsuDiv and bosatsuMod by a constant are floor division, for every x"
  ) {
    // q and r are floor division of x by k exactly when x == k * q + r and r
    // is between 0 and k, on k's side of 0
    val wrong = (-9 to 9).toVector.filter(_ != 0).map { k =>
      val q = bosatsuDiv(x, IntConst(k))
      val r = bosatsuMod(x, IntConst(k))
      val rInRange =
        if (k > 0) And(Vector(Gte(r, IntConst(0)), Lt(r, IntConst(k))))
        else And(Vector(Lte(r, IntConst(0)), Gt(r, IntConst(k))))
      val defn = And(
        Vector(EqInt(x, Add(Vector(Mul(Vector(IntConst(k), q)), r))), rInRange)
      )
      Not(defn)
    }
    z3Unsat(Vector("x"), wrong)
    // and by 0, x div 0 == 0 and x mod_Int 0 == x
    assertEquals(bosatsuDiv(x, IntConst(0)), IntConst(BigInt(0)))
    assertEquals(bosatsuMod(x, IntConst(0)), x)
  }

  // ---------------------------------------------------------------------------
  // Division by a variable
  //
  // IntDecide keeps facts about `div` and `mod` by a term that isn't a
  // constant (`IntDecide.Translator.termDivMod`). Those are about SMT-LIB's
  // `div` and `mod`, which `bosatsuDiv` and `bosatsuMod` only reach under a
  // guard on the sign of the divisor. What matters to the recursion check is
  // what follows for Bosatsu's own `div` and `mod_Int`, so here each
  // statement is made once and checked twice: IntDecide must prove it of
  // `bosatsuDiv` and `bosatsuMod`, and it must hold of what PredefImpl
  // computes, also for a divisor that is zero or negative.

  /** `claim`, about Bosatsu's `q = x div d` and `r = x mod_Int d`, follows from
    * `premises`, which are about `x` and `d`.
    */
  final private case class Law(
      name: String,
      premises: List[BoolExpr],
      claim: (IntExpr, IntExpr) => BoolExpr
  ) {
    def goal: BoolExpr = claim(bosatsuDiv(x, d), bosatsuMod(x, d))

    /** Whether it holds at these values, with what PredefImpl computes. */
    def holdsAt(xv: BigInt, dv: BigInt): Boolean = {
      val env = Env(Map("x" -> xv, "d" -> dv), Map.empty, byZeroChoices.head)
      !premises.forall(evalBool(_, env)) ||
      evalBool(
        claim(IntConst(predefDiv(xv, dv)), IntConst(predefMod(xv, dv))),
        env
      )
    }
  }

  private def n(i: Int): IntExpr = IntConst(BigInt(i))
  private def all(bs: BoolExpr*): BoolExpr = And(bs.toVector)
  private def times(a: IntExpr, b: IntExpr): IntExpr = Mul(Vector(a, b))
  private def plus(a: IntExpr, b: IntExpr): IntExpr = Add(Vector(a, b))
  private def minus(a: IntExpr, b: IntExpr): IntExpr = Sub(Vector(a, b))

  private val laws: List[Law] = List(
    Law(
      "0 <= r < d for d > 0",
      List(Gt(d, n(0))),
      (_, r) => all(Gte(r, n(0)), Lt(r, d))
    ),
    Law(
      "d < r <= 0 for d < 0",
      List(Lt(d, n(0))),
      (_, r) => all(Gt(r, d), Lte(r, n(0)))
    ),
    Law(
      "x == q * d + r for d > 0",
      List(Gt(d, n(0))),
      (q, r) => EqInt(x, plus(times(q, d), r))
    ),
    Law(
      "q == 0 and r == x for d == 0",
      List(EqInt(d, n(0))),
      (q, r) => all(EqInt(q, n(0)), EqInt(r, x))
    ),
    Law(
      "0 <= q <= x for x >= 0 and d >= 0",
      List(Gte(x, n(0)), Gte(d, n(0))),
      (q, _) => all(Gte(q, n(0)), Lte(q, x))
    ),
    Law(
      "0 <= r <= x for x >= 0 and d >= 0",
      List(Gte(x, n(0)), Gte(d, n(0))),
      (_, r) => all(Gte(r, n(0)), Lte(r, x))
    ),
    Law(
      "q == 0 and r == x for 0 <= x < d",
      List(Gte(x, n(0)), Lt(x, d)),
      (q, r) => all(EqInt(q, n(0)), EqInt(r, x))
    ),
    Law(
      "q >= 1 and r <= x - d for x >= d > 0",
      List(Gt(d, n(0)), Gte(x, d)),
      (q, r) => all(Gte(q, n(1)), Lte(r, minus(x, d)))
    ),
    Law(
      "2 * r < x for x >= d > 0",
      List(Gt(d, n(0)), Gte(x, d)),
      (_, r) => Lt(times(n(2), r), x)
    ),
    Law(
      "q < x for x > 0 and d >= 2",
      List(Gt(x, n(0)), Gte(d, n(2))),
      (q, _) => Lt(q, x)
    ),
    Law(
      "x <= q <= -1 for x < 0 and d > 0",
      List(Lt(x, n(0)), Gt(d, n(0))),
      (q, _) => all(Lte(x, q), Lte(q, n(-1)))
    ),
    Law(
      "q * d <= x < q * d + d for d > 0",
      List(Gt(d, n(0))),
      (q, _) => all(Lte(times(q, d), x), Lt(x, plus(times(q, d), d)))
    ),
    Law(
      "0 <= q <= -x for x <= 0 and d < 0",
      List(Lte(x, n(0)), Lt(d, n(0))),
      (q, _) => all(Gte(q, n(0)), Lte(q, minus(n(0), x)))
    ),
    Law(
      "q <= -1 for x > 0 and d < 0",
      List(Gt(x, n(0)), Lt(d, n(0))),
      (q, _) => Lte(q, n(-1))
    ),
    Law(
      "q * d + d < x <= q * d for d < 0",
      List(Lt(d, n(0))),
      (q, _) => all(Lt(plus(times(q, d), d), x), Lte(x, times(q, d)))
    )
  )

  // The same for a negative divisor, and for every divisor. z3 is not asked
  // these: the embedded z3 works on them for seconds and then traps.
  private val lawsOfEveryDivisor: List[Law] = List(
    Law(
      "x == q * d + r for d < 0",
      List(Lt(d, n(0))),
      (q, r) => EqInt(x, plus(times(q, d), r))
    ),
    Law("x == q * d + r", Nil, (q, r) => EqInt(x, plus(times(q, d), r))),
    Law("x == d * q + r", Nil, (q, r) => EqInt(x, plus(times(d, q), r))),
    Law("x - r == q * d", Nil, (q, r) => EqInt(minus(x, r), times(q, d)))
  )

  private val allLaws: List[Law] = laws ::: lawsOfEveryDivisor

  // each fails somewhere, so IntDecide must not prove it
  private val nonLaws: List[Law] = List(
    Law(
      "q < x for x > 0 and d >= 1",
      List(Gt(x, n(0)), Gte(d, n(1))),
      (q, _) => Lt(q, x)
    ),
    Law("q <= x for d >= 0", List(Gte(d, n(0))), (q, _) => Lte(q, x)),
    Law("r <= x for d > 0", List(Gt(d, n(0))), (_, r) => Lte(r, x)),
    Law("r >= 0", Nil, (_, r) => Gte(r, n(0))),
    Law("r < d for d >= 0", List(Gte(d, n(0))), (_, r) => Lt(r, d)),
    Law("0 <= r for d != 0", List(Not(EqInt(d, n(0)))), (_, r) => Gte(r, n(0))),
    Law(
      "r < d - 1 for d > 0",
      List(Gt(d, n(0))),
      (_, r) => Lt(r, minus(d, n(1)))
    ),
    Law("q * d < x for d > 0", List(Gt(d, n(0))), (q, _) => Lt(times(q, d), x))
  )

  private val smallValues: List[(BigInt, BigInt)] =
    (for {
      xv <- -40 to 40
      dv <- -12 to 12
    } yield (BigInt(xv), BigInt(dv))).toList

  test(
    "the laws of div and mod_Int by a variable hold of PredefImpl on small values"
  ) {
    allLaws.foreach { law =>
      val bad = smallValues.find { case (xv, dv) => !law.holdsAt(xv, dv) }
      assertEquals(bad, None, law.name)
    }
    nonLaws.foreach { law =>
      assert(
        smallValues.exists { case (xv, dv) => !law.holdsAt(xv, dv) },
        law.name
      )
    }
  }

  property("the laws of div and mod_Int by a variable hold of PredefImpl") {
    forAll(bigIntGen, bigIntGen) { (xv, dv) =>
      val bad = allLaws.filterNot(_.holdsAt(xv, dv)).map(_.name)
      Prop(bad.isEmpty) :| s"$xv, $dv: $bad"
    }
  }

  test(
    "IntDecide proves the laws of div and mod_Int by a variable, and nothing false"
  ) {
    allLaws.foreach { law =>
      assertEquals(
        IntDecide.implies(law.goal, law.premises, IntDecide.DefaultWorkLimit),
        IntDecide.Result.Proved,
        law.name
      )
    }
    nonLaws.foreach { law =>
      assertNotEquals(
        IntDecide.implies(law.goal, law.premises, IntDecide.DefaultWorkLimit),
        IntDecide.Result.Proved,
        law.name
      )
    }
  }

  test("z3 agrees on the laws of div and mod_Int by a variable") {
    val all = laws.map((_, true)) ::: nonLaws.map((_, false))
    val answers = Z3Oracle.answers(
      all.toVector.map { case (law, _) =>
        Z3Oracle.Question(
          law.goal,
          law.premises.toVector,
          Vector("x", "d"),
          Vector.empty
        )
      }
    )
    // z3 proves each law, and finds values where each of the others fails
    all.zip(answers).foreach { case ((law, holds), answer) =>
      assertEquals(answer, Right(Some(holds)), law.name)
    }
  }

  // x and d as variables, and the quotient and remainder as two more, which
  // stand for whatever PredefImpl computes
  private val quot = Var[SmtSort.IntSort]("quot")
  private val rem = Var[SmtSort.IntSort]("rem")
  private val xy: (IntExpr, IntExpr) =
    (Var[SmtSort.IntSort]("x"), Var[SmtSort.IntSort]("y"))

  property(
    "what IntDecide proves of div and mod_Int by a variable holds of PredefImpl"
  ) {
    // the same case twice: about bosatsuDiv and bosatsuMod for IntDecide,
    // and about `quot` and `rem` to evaluate with PredefImpl's values
    val seedGen = Gen.long.map(Seed(_))
    forAll(seedGen) { seed =>
      val params = Gen.Parameters.default
      val (xe, ye) = xy
      val cases =
        for {
          (facts, goal) <- IntDecideGens.divModCaseOf(
            bosatsuDiv(xe, ye),
            bosatsuMod(xe, ye)
          )(params, seed)
          (facts1, stated) <- IntDecideGens.divModCaseOf(quot, rem)(
            params,
            seed
          )
        } yield (facts, goal, facts1, stated)
      cases match {
        case None                                => Prop.undecided
        case Some((facts, goal, facts1, stated)) =>
          // the facts don't mention the quotient or the remainder
          assertEquals(facts1, facts)
          val proved =
            IntDecide.implies(
              goal,
              facts,
              IntDecide.DefaultWorkLimit
            ) == IntDecide.Result.Proved
          if (!proved) Prop.passed
          else {
            val bad = smallValues.find { case (xv, yv) =>
              val env = Env(
                Map(
                  "x" -> xv,
                  "y" -> yv,
                  "quot" -> predefDiv(xv, yv),
                  "rem" -> predefMod(xv, yv)
                ),
                Map.empty,
                byZeroChoices.head
              )
              facts.forall(evalBool(_, env)) && !evalBool(stated, env)
            }
            Prop(
              bad.isEmpty
            ) :| s"proved, but false at $bad\nfacts: $facts\ngoal: $goal"
          }
      }
    }
  }
}
