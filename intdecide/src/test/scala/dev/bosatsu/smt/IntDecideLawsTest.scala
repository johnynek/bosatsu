package dev.bosatsu.smt

import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.{forAll, forAllNoShrink, propBoolean}
import org.scalacheck.rng.Seed

import IntDecide.{Reason, Result}
import LinearBoundsGens.{byZeroChoices, evalBool}

/** The laws in the doc comment of `IntDecide.implies`, checked without z3:
  *   - soundness on a grid of values,
  *   - every counterexample really is one,
  *   - with every Int variable bounded, the grid covers every value, so it
  *     decides the goal, and `implies` must agree with it exactly.
  *
  * The properties take the result with a limit large enough
  * (`IntDecideGens.decide`), as the third law does; "the default limit decides
  * the generated goals" checks that the default is rarely short.
  *
  * IntDecideZ3Test in core checks the same procedure against z3 on unbounded
  * goals.
  */
class IntDecideLawsTest extends munit.ScalaCheckSuite {
  import SmtExpr.*
  import IntDecideGens.*

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters
      .withMinSuccessfulTests(if (TestPlatform.isJvm) 400 else 60)

  private def implies(goal: BoolExpr, facts: List[BoolExpr]): Result =
    IntDecide.implies(goal, facts, IntDecide.DefaultWorkLimit)

  private def describe(facts: List[BoolExpr], goal: BoolExpr): String =
    s"facts: $facts\ngoal: $goal"

  // Every variable of the facts and goal has a value, and the facts hold
  // there and the goal doesn't, under every interpretation of division by
  // zero.
  private def realCounterexample(
      m: IntDecide.Model,
      facts: List[BoolExpr],
      goal: BoolExpr
  ): Prop = {
    val (ints, bools) =
      (goal :: facts)
        .map(names)
        .foldLeft((Set.empty[String], Set.empty[String])) {
          case ((a, b), (c, d)) => (a ++ c, b ++ d)
        }
    val refutes = byZeroChoices.forall { bz =>
      val env = envOf(m, bz)
      facts.forall(evalBool(_, env)) && !evalBool(goal, env)
    }
    Prop.all(
      ints.forall(
        m.ints.contains
      ) :| s"model $m is missing an Int variable of $ints",
      bools.forall(
        m.bools.contains
      ) :| s"model $m is missing a Bool variable of $bools",
      refutes :| s"model $m does not refute\n${describe(facts, goal)}"
    )
  }

  property(
    "in the fragment, with every Int variable bounded, implies agrees with the grid"
  ) {
    forAll(caseGen(nonlinear = false)) { case (facts0, goal) =>
      val facts = boxFacts ::: facts0
      (decide(goal, facts), counterexample(grid, facts, goal)) match {
        case (Result.Proved, None)      => Prop.passed
        case (Result.Proved, Some(env)) =>
          Prop.falsified :| s"proved, but $env is a counterexample\n${describe(facts, goal)}"
        case (Result.Refuted(m), Some(_)) => realCounterexample(m, facts, goal)
        case (Result.Refuted(m), None)    =>
          Prop.falsified :| s"refuted by $m, but the grid has no counterexample\n${describe(facts, goal)}"
        case (Result.Unknown(r), _) =>
          Prop.falsified :| s"unknown ($r) in the fragment\n${describe(facts, goal)}"
      }
    }
  }

  property("in the fragment, implies proves or refutes, and is right") {
    forAll(caseGen(nonlinear = false)) { case (facts, goal) =>
      decide(goal, facts) match {
        case Result.Proved =>
          val bad = counterexample(grid, facts, goal)
          bad.isEmpty :| s"proved, but $bad is a counterexample\n${describe(facts, goal)}"
        case Result.Refuted(m) => realCounterexample(m, facts, goal)
        case Result.Unknown(r) =>
          Prop.falsified :| s"unknown ($r) in the fragment\n${describe(facts, goal)}"
      }
    }
  }

  property("outside the fragment, proofs are sound and counterexamples real") {
    // fewer cases: each grid check runs under every interpretation of
    // division by zero
    forAll(caseGen(nonlinear = true)) { case (facts, goal) =>
      decide(goal, facts) match {
        case Result.Proved =>
          val bad = counterexample(gridAllByZero, facts, goal)
          bad.isEmpty :| s"proved, but $bad is a counterexample\n${describe(facts, goal)}"
        case Result.Refuted(m) => realCounterexample(m, facts, goal)
        case Result.Unknown(r) =>
          (r != Reason.UnverifiedCounterexample) :| s"unverified counterexample\n${describe(facts, goal)}"
      }
    }
  }

  property("a goal that fails at a point where every fact holds is refuted") {
    forAll(refutableCaseGen) { case (facts, goal, _) =>
      decide(goal, facts) match {
        case Result.Refuted(m) => realCounterexample(m, facts, goal)
        case other             =>
          Prop.falsified :| s"expected a counterexample, got $other\n${describe(facts, goal)}"
      }
    }
  }

  property("a goal built to follow from the facts is proved") {
    forAllNoShrink(provableCaseGen) { case (facts, goal) =>
      val res = decide(goal, facts)
      (res == Result.Proved) :| s"got $res\n${describe(facts, goal)}"
    }
  }

  test("the provable cases mostly need more than the fast path") {
    // so the property above checks the search, not just pathImplies
    val cases = (0 until 300).flatMap(i =>
      provableCaseGen(Gen.Parameters.default, Seed(i.toLong))
    )
    val slow = cases.count { case (facts, goal) => !pathImplies(goal, facts) }
    assert(
      slow * 2 >= cases.size,
      s"only $slow of ${cases.size} need the search"
    )
  }

  property("adding facts never stops a proof") {
    forAll(caseGen(nonlinear = false), factGen(nonlinear = false)) {
      case ((facts, goal), extra) =>
        (decide(goal, facts) == Result.Proved) ==>
          (decide(goal, extra :: facts) == Result.Proved) :| describe(
            extra :: facts,
            goal
          )
    }
  }

  test("the default limit decides the generated goals") {
    // the properties fall back to a larger limit, so check the default
    // separately, on fixed cases so the check isn't flaky
    def cases(
        gen: Gen[(List[BoolExpr], BoolExpr)]
    ): Seq[(List[BoolExpr], BoolExpr)] =
      (0 until 300).flatMap(i => gen(Gen.Parameters.default, Seed(i.toLong)))
    val all =
      cases(provableCaseGen) ++ cases(caseGen(nonlinear = false)) ++
        cases(refutableCaseGen.map { case (facts, goal, _) => (facts, goal) })
    val reached = all.filter { case (facts, goal) =>
      implies(goal, facts) == Result.Unknown(Reason.WorkLimit)
    }
    assert(
      reached.isEmpty,
      reached.map { case (facts, goal) => describe(facts, goal) }.mkString("\n")
    )
  }

  // ---------------------------------------------------------------------------
  // What the issue found LinearBounds and pathImplies can't prove

  private val n = iv("n")
  private val k = iv("k")
  private val step = iv("step")
  private val cap = iv("cap")
  private val done = bv("done")
  private val fast = bv("fast")

  private def assertProved(goal: BoolExpr, facts: BoolExpr*)(using
      munit.Location
  ): Unit =
    assertEquals(implies(goal, facts.toList), Result.Proved)

  // proved, where the fast path alone can't
  private def assertProvedNew(goal: BoolExpr, facts: BoolExpr*)(using
      munit.Location
  ): Unit = {
    assert(
      !pathImplies(goal, facts),
      "pathImplies proves it, so this checks nothing new"
    )
    assertProved(goal, facts*)
  }

  private def assertRefuted(goal: BoolExpr, facts: BoolExpr*)(using
      munit.Location
  ): IntDecide.Model =
    implies(goal, facts.toList) match {
      case Result.Refuted(m) =>
        assert(
          facts.forall(f => IntDecide.evalBool(f, m).contains(true)),
          s"facts fail at $m"
        )
        assertEquals(IntDecide.evalBool(goal, m), Some(false))
        m
      case other => fail(s"expected a counterexample, got $other")
    }

  test("facts relating two variables") {
    // n > k gives n - k - 1 >= 0
    assertProvedNew(Gte(Sub(Vector(Sub(Vector(n, k)), c(1))), c(0)), Gt(n, k))
    // step <= cap and cap <= n give n - step >= 0
    assertProvedNew(
      Gte(Sub(Vector(n, step)), c(0)),
      Lte(step, cap),
      Lte(cap, n)
    )
  }

  test("a fallthrough fact with an or") {
    // `case _ if (n <= 0) and done` missed, and then done
    assertProvedNew(
      Gte(Sub(Vector(n, c(1))), c(0)),
      Not(And(Vector(Lte(n, c(0)), done))),
      done
    )
  }

  test("an ite whose condition is not a constant") {
    // `if fast: n.sub(2) else: n.sub(1)` is < n
    val next =
      Ite[SmtSort.IntSort](fast, Sub(Vector(n, c(2))), Sub(Vector(n, c(1))))
    assertProvedNew(Lt(next, n), Gt(n, c(0)))
  }

  test("an ite restated is the same term") {
    // `ite c a b` and `ite (not c) b a`, with c and the branches written
    // differently: one variable for both, so there is nothing to split (45
    // work; with a variable each, splitting their definitions takes 242)
    val ite1 = Ite[SmtSort.IntSort](Lt(n, k), Sub(Vector(n, c(1))), k)
    val ite2 = Ite[SmtSort.IntSort](Gte(n, k), k, Add(Vector(n, c(-1))))
    assert(!pathImplies(EqInt(ite1, ite2), Nil))
    assertEquals(IntDecide.implies(EqInt(ite1, ite2), Nil, 100), Result.Proved)
    // a condition that translates to a constant picks its branch
    assertProvedNew(EqInt(Ite[SmtSort.IntSort](Lte(n, n), n, k), n))
    assertProvedNew(EqInt(Ite[SmtSort.IntSort](Lt(n, n), k, n), n))
  }

  test("a case split on a Bool variable") {
    assertProvedNew(
      Gte(n, c(1)),
      Implies(fast, Gt(n, c(5))),
      Implies(Not(fast), Gt(n, c(0)))
    )
  }

  test("div and mod by negative constants, with Bosatsu's semantics") {
    // n div -2 is floor(n / -2), so for n >= 1 it is <= -1
    assertProved(Lt(bosatsuDiv(n, c(-2)), c(0)), Gte(n, c(1)))
    // n mod_Int -3 is in [-2, 0]
    assertProved(
      And(
        Vector(
          Lte(bosatsuMod(n, c(-3)), c(0)),
          Gte(bosatsuMod(n, c(-3)), c(-2))
        )
      ),
      BoolConst.True
    )
    // n == 3 * (n div 3) + n mod_Int 3
    assertProved(
      EqInt(
        n,
        Add(Vector(Mul(Vector(c(3), bosatsuDiv(n, c(3)))), bosatsuMod(n, c(3))))
      ),
      BoolConst.True
    )
  }

  test("an integer-only fact: 2n == 1 has no solution") {
    assertProved(BoolConst.False, EqInt(Mul(Vector(c(2), n)), c(1)))
  }

  test("counterexamples") {
    val m = assertRefuted(Lt(Sub(Vector(n, c(1))), k), Gt(n, c(0)))
    assert(m.ints.contains("n") && m.ints.contains("k"), m.toString)
    // the earlier branch missed because done is false
    val m1 = assertRefuted(
      Gte(Sub(Vector(n, c(1))), c(0)),
      Not(And(Vector(Lte(n, c(0)), done)))
    )
    assertEquals(m1.bools.get("done"), Some(false))
    assert(m1.ints.get("n").exists(_ <= 0), m1.toString)
  }

  test("products of variables are unknowns: sound proofs, unknown otherwise") {
    val nk = Mul(Vector(n, k))
    // the same term is the same unknown
    assertEquals(implies(Lt(Sub(Vector(nk, c(1))), nk), Nil), Result.Proved)
    // n * k > 0 doesn't follow from n > 0, and n = 1, k = 0 shows it
    val m = assertRefuted(Gt(nk, c(0)), Gt(n, c(0)))
    assertEquals(m.ints.get("k"), Some(BigInt(0)))
    // n * n >= 0 is true, but not linear
    assertEquals(
      implies(Gte(Mul(Vector(n, n)), c(0)), Nil),
      Result.Unknown(Reason.OutsideFragment)
    )
  }

  test("division by zero is an unknown") {
    // the same one for the same numerator
    assertEquals(implies(Lte(Div(n, c(0)), Div(n, c(0))), Nil), Result.Proved)
    assertEquals(
      implies(EqInt(Mod(n, c(0)), Mod(Add(Vector(n, c(0))), c(0))), Nil),
      Result.Proved
    )
    // and nothing is known of it
    List(Gte(Div(n, c(0)), c(0)), Gte(Mod(n, c(0)), c(0)), Lte(Mod(n, c(0)), n))
      .foreach { goal =>
        assertEquals(
          implies(goal, List(Gt(n, c(0)))),
          Result.Unknown(Reason.OutsideFragment)
        )
      }
    // another numerator is another unknown
    assertNotProved(EqInt(Div(n, c(0)), Div(step, c(0))))
    assertNotProved(EqInt(Mod(n, c(0)), Mod(step, c(0))))
  }

  test(
    "divisions of different numerators by one divisor are different unknowns"
  ) {
    List(
      EqInt(Div(n, k), Div(step, k)),
      EqInt(Mod(n, k), Mod(step, k))
    ).foreach { goal =>
      val m = assertRefuted(goal, Gt(k, c(0)))
      assertNotEquals(m.ints.get("n"), m.ints.get("step"))
    }
    assertNotProved(EqInt(bosatsuDiv(n, k), bosatsuDiv(step, k)))
    assertNotProved(EqInt(bosatsuMod(n, k), bosatsuMod(step, k)))
    // and so are their products with the divisor
    assertNotProved(
      EqInt(Mul(Vector(Div(n, k), k)), Mul(Vector(Div(step, k), k))),
      Gt(k, c(0))
    )
    // the numerators that are the same term are the same unknown
    assertProved(
      EqInt(Div(Add(Vector(n, step)), k), Div(Add(Vector(step, n)), k))
    )
  }

  // ---------------------------------------------------------------------------
  // Division by a term that isn't a constant

  private def assertNotProved(goal: BoolExpr, facts: BoolExpr*)(using
      munit.Location
  ): Unit =
    assertNotEquals(implies(goal, facts.toList), Result.Proved)

  private def neg(e: IntExpr): IntExpr = Sub(Vector(c(0), e))
  private def abs(e: IntExpr): IntExpr =
    Ite[SmtSort.IntSort](Gte(e, c(0)), e, neg(e))
  private def both(l: BoolExpr, r: BoolExpr): BoolExpr = And(Vector(l, r))

  test("mod by a variable is in the range its divisor gives") {
    val m = Mod(n, k)
    assertProvedNew(both(Gte(m, c(0)), Lt(m, k)), Gt(k, c(0)))
    assertProvedNew(both(Gte(m, c(0)), Lt(m, neg(k))), Lt(k, c(0)))
    assertProvedNew(both(Gte(m, c(0)), Lt(m, abs(k))), Not(EqInt(k, c(0))))
    // the divisor can be any term
    val d = Add(Vector(k, step))
    assertProvedNew(Lt(Mod(n, d), d), Gt(d, c(0)))
    // SMT-LIB doesn't say what mod by zero is
    assertNotProved(Gte(m, c(0)))
    assertNotProved(Lt(m, abs(k)))
    // and the range is all there is: k - 1 is a remainder
    assertNotProved(Lt(m, Sub(Vector(k, c(1)))), Gt(k, c(0)))
    assertNotProved(Gt(m, c(0)), Gt(k, c(0)))
  }

  test(
    "Euclid's algorithm: the obligations of gcd(k, n mod_Int k), recursing on k"
  ) {
    val r = bosatsuMod(n, k)
    assertProvedNew(Gte(r, c(0)), Gt(k, c(0)))
    assertProvedNew(Lt(r, k), Gt(k, c(0)))
    // six times the work they need, which is 1/600 of the default limit
    assertEquals(
      IntDecide.implies(Gte(r, c(0)), List(Gt(k, c(0))), 2000),
      Result.Proved
    )
    assertEquals(
      IntDecide.implies(Lt(r, k), List(Gt(k, c(0))), 2000),
      Result.Proved
    )
    // mod_Int has the sign of its divisor
    assertProvedNew(both(Gt(r, k), Lte(r, c(0))), Lt(k, c(0)))
    // and n mod_Int 0 is n, so without k > 0 neither obligation holds
    val m = assertRefuted(Gte(r, c(0)), Gte(k, c(0)))
    assertEquals(m.ints.get("k"), Some(BigInt(0)))
    assertNotProved(Lt(r, k), Gte(k, c(0)))
    assertNotProved(Gte(r, c(0)))
  }

  test("Bosatsu's div by a variable is between zero and the numerator") {
    val q = bosatsuDiv(n, k)
    val r = bosatsuMod(n, k)
    // also for k == 0, where the quotient is 0 and the remainder is n
    assertProvedNew(both(Gte(q, c(0)), Lte(q, n)), Gte(n, c(0)), Gte(k, c(0)))
    assertProvedNew(both(Gte(r, c(0)), Lte(r, n)), Gte(n, c(0)), Gte(k, c(0)))
    assertProvedNew(both(Lte(n, q), Lte(q, c(-1))), Lt(n, c(0)), Gt(k, c(0)))
    // the obligations of a recursion on n div k, such as counting digits
    assertProvedNew(Lt(q, n), Gt(n, c(0)), Gte(k, c(2)))
    assertNotProved(Lt(q, n), Gt(n, c(0)), Gte(k, c(1)))
    // a numerator smaller than its divisor
    assertProvedNew(both(EqInt(q, c(0)), EqInt(r, n)), Gte(n, c(0)), Lt(n, k))
    assertProvedNew(
      both(Gte(q, c(1)), Lte(r, Sub(Vector(n, k)))),
      Gt(k, c(0)),
      Gte(n, k)
    )
    // negative divisors round down too
    assertProvedNew(
      both(Gte(q, c(0)), Lte(q, neg(n))),
      Lte(n, c(0)),
      Lt(k, c(0))
    )
    assertProvedNew(Lte(q, c(-1)), Gt(n, c(0)), Lt(k, c(0)))
    // not without the sign of the numerator
    assertNotProved(Lte(q, n), Gte(k, c(0)))
    assertNotProved(Lte(r, n), Gt(k, c(0)))
  }

  test("a quotient times its divisor, plus the remainder, is the numerator") {
    val q = bosatsuDiv(n, k)
    val r = bosatsuMod(n, k)
    // for every k: n div 0 is 0 and n mod_Int 0 is n
    assertProvedNew(EqInt(n, Add(Vector(Mul(Vector(q, k)), r))))
    assertProvedNew(EqInt(n, Add(Vector(Mul(Vector(k, q)), r))))
    // q * k <= n < (q + 1) * k for k > 0
    assertProvedNew(Lte(Mul(Vector(q, k)), n), Gt(k, c(0)))
    assertProvedNew(Lt(n, Mul(Vector(Add(Vector(q, c(1))), k))), Gt(k, c(0)))
    // a multiple of the divisor, and a constant factor
    assertProvedNew(
      EqInt(
        Mul(Vector(c(2), n)),
        Add(Vector(Mul(Vector(q, c(3), neg(k))), Mul(Vector(c(5), q, k)), r, r))
      )
    )
    // SMT-LIB's div and mod, where the divisor isn't zero
    val euclid = EqInt(n, Add(Vector(Mul(Vector(k, Div(n, k))), Mod(n, k))))
    assertProvedNew(euclid, Not(EqInt(k, c(0))))
    assertNotProved(euclid)
    // a quotient times another term is still an unknown
    assertNotProved(
      Lte(Mul(Vector(q, step)), n),
      Gt(k, c(0)),
      Gt(step, c(0)),
      Lte(step, k),
      Gte(n, c(0))
    )
  }

  test(
    "a product that isn't a quotient times a multiple of its divisor is an unknown"
  ) {
    val q = Div(n, k)
    val r = Mod(n, k)
    // k + 1 has the divisor's variable in it and is not a multiple of k.
    // (It is true: q * (k + 1) is q * k + q.)
    assertNotProved(
      EqInt(
        Mul(Vector(q, Add(Vector(k, c(1))))),
        Add(Vector(Sub(Vector(n, r)), q))
      ),
      Gt(k, c(0))
    )
    // so it is not q * k, wherever the quotient isn't zero: n = 1, k = 1
    val m = assertRefuted(
      EqInt(Mul(Vector(q, Add(Vector(k, c(1))))), Mul(Vector(q, k))),
      Gt(k, c(0))
    )
    assertNotEquals(IntDecide.evalBool(EqInt(q, c(0)), m), Some(true))
    // a divisor of two variables: k + 2 * step shares one coefficient with
    // k + step and is not a multiple of it, where 2 * k + 2 * step is
    val d = Add(Vector(k, step))
    val qd = Div(n, d)
    val twoStep = Mul(Vector(c(2), step))
    assertNotProved(
      EqInt(Mul(Vector(qd, Add(Vector(k, twoStep)))), Mul(Vector(qd, d))),
      Gt(d, c(0))
    )
    assertProvedNew(
      EqInt(
        Mul(Vector(qd, Add(Vector(Mul(Vector(c(2), k)), twoStep)))),
        Mul(Vector(c(2), Mul(Vector(qd, d))))
      )
    )
    // three factors, also when two of them are a quotient and its divisor
    val three = Mul(Vector(q, k, step))
    assertNotProved(
      Gte(three, c(0)),
      Gte(n, c(0)),
      Gt(k, c(0)),
      Gte(step, c(0))
    )
    // the same term is still the same unknown
    assertProved(EqInt(three, Mul(Vector(q, k, step))))
  }

  // ite(x > 0, q, ite(x > 1, q + 1, ... q + depth)): q plus something that
  // isn't negative, in `depth` nested `ite`s
  private def quotientChain(q: IntExpr, x: IntExpr, depth: Int): IntExpr =
    (0 until depth).foldRight[IntExpr](Add(Vector(q, c(depth)))) { (i, rest) =>
      Ite[SmtSort.IntSort](Gt(x, c(i)), Add(Vector(q, c(i))), rest)
    }

  test(
    "a product is read through nested ites, up to a bound on the terms looked at"
  ) {
    val q = Div(n, k)
    val x = iv("x")
    // (q + i) * k is q * k + i * k, which is at least q * k for k > 0
    def atLeast(depth: Int): BoolExpr =
      Gte(Mul(Vector(quotientChain(q, x, depth), k)), Mul(Vector(q, k)))

    assertProvedNew(atLeast(1), Gt(k, c(0)))
    assertProvedNew(atLeast(3), Gt(k, c(0)))
    // it needs the sign of k
    assertNotProved(atLeast(3))
    // two terms are looked at for each `ite`, so 40 of them are past the
    // bound, and the product is an unknown
    assertNotProved(atLeast(40), Gt(k, c(0)))
    // reading a product is work, so it stops at the work limit too
    assertEquals(
      IntDecide.implies(atLeast(3), Gt(k, c(0)) :: Nil, 1L),
      Result.Unknown(Reason.WorkLimit)
    )
  }

  test("an ite whose condition is a constant is the branch it selects") {
    def parity(e: IntExpr): IntExpr = Mod(e, c(2))
    val first = Ite[SmtSort.IntSort](Lt(c(0), c(1)), n, k)
    val second = Ite[SmtSort.IntSort](Lt(c(1), c(0)), n, k)
    assertProved(EqInt(parity(first), parity(n)))
    assertNotProved(EqInt(parity(first), parity(k)))
    assertProved(EqInt(parity(second), parity(k)))
    assertNotProved(EqInt(parity(second), parity(n)))
  }

  test(
    "the facts kept about a division hold of the real quotient, remainder and product"
  ) {
    // If one of them failed at some numerator and divisor, then stating
    // those two with the real quotient, remainder and product would
    // contradict it, and anything would follow.
    val x = iv("x")
    val y = iv("y")
    val quotient = Div(x, y)
    val product = Mul(Vector(quotient, y))
    for {
      nv <- -30 to 30
      dv <- -9 to 9
      if dv != 0
    } {
      val rv = BigInt(nv).mod(BigInt(dv).abs)
      val qv = (BigInt(nv) - rv) / dv
      val m = assertRefuted(
        BoolConst.False,
        EqInt(x, c(nv)),
        EqInt(y, c(dv)),
        EqInt(quotient, IntConst(qv)),
        EqInt(Mod(x, y), IntConst(rv)),
        EqInt(product, IntConst(qv * dv))
      )
      assertEquals(
        (m.ints.get("x"), m.ints.get("y")),
        (Some(BigInt(nv)), Some(BigInt(dv)))
      )
    }
    // by zero the quotient and the remainder can be anything
    assertNotProved(
      BoolConst.False,
      EqInt(y, c(0)),
      EqInt(quotient, c(5)),
      EqInt(Mod(x, y), c(-7)),
      EqInt(product, c(0))
    )
    // and anything times zero is zero
    assertProved(EqInt(product, c(0)), EqInt(y, c(0)))
    // a remainder out of range, or a product on the wrong side, is ruled out
    assertProved(BoolConst.False, EqInt(y, c(4)), EqInt(Mod(x, y), c(4)))
    assertProved(
      BoolConst.False,
      Gt(y, c(0)),
      Gt(quotient, c(0)),
      Lt(product, quotient)
    )
  }

  test("what the facts kept about a quotient don't give") {
    // true, since n div k <= n div 2, but it needs more than the facts kept
    assertNotProved(
      Lte(Mul(Vector(c(2), bosatsuDiv(n, k))), n),
      Gte(n, c(0)),
      Gte(k, c(2))
    )
  }

  property(
    "a remainder by a term that isn't zero is in range, and Euclid's identity holds"
  ) {
    val term = intTermGen(2, nonlinear = false)
    forAll(term, term) { (num, den) =>
      val nonzero = List(Not(EqInt(den, c(0))))
      val m = Mod(num, den)
      val range = both(Gte(m, c(0)), Lt(m, abs(den)))
      val euclid = EqInt(num, Add(Vector(Mul(Vector(den, Div(num, den))), m)))
      val bosatsu =
        EqInt(
          num,
          Add(
            Vector(Mul(Vector(bosatsuDiv(num, den), den)), bosatsuMod(num, den))
          )
        )
      Prop.all(
        (decide(range, nonzero) == Result.Proved) :| s"range of $m",
        (decide(euclid, nonzero) == Result.Proved) :| s"$euclid",
        (decide(bosatsu, Nil) == Result.Proved) :| s"$bosatsu"
      )
    }
  }

  property(
    "goals about division by a variable: proofs are sound and counterexamples real"
  ) {
    forAll(divModCaseGen) { case (facts, goal) =>
      decide(goal, facts) match {
        case Result.Proved =>
          val bad = counterexample(divModGrid, facts, goal)
          bad.isEmpty :| s"proved, but $bad is a counterexample\n${describe(facts, goal)}"
        case Result.Refuted(m) => realCounterexample(m, facts, goal)
        case Result.Unknown(r) =>
          (r != Reason.UnverifiedCounterexample) :| s"unverified counterexample\n${describe(facts, goal)}"
      }
    }
  }

  test("the goals about division by a variable go every way") {
    // so the property above checks proofs that need the facts kept about
    // a quotient and a remainder, and not only goals that fail
    val cases = (0 until 400).flatMap(i =>
      divModCaseGen(Gen.Parameters.default, Seed(i.toLong))
    )
    val results = cases.map { case (facts, goal) =>
      (pathImplies(goal, facts), implies(goal, facts))
    }
    val proved = results.count { case (fast, res) =>
      !fast && (res == Result.Proved)
    }
    val refuted = results.count {
      case (_, Result.Refuted(_)) => true
      case _                      => false
    }
    // of 400: 41 proved by the search, 243 refuted
    assert(
      proved * 20 >= cases.size,
      s"$proved of ${cases.size} proved by the search"
    )
    assert(refuted * 4 >= cases.size, s"$refuted of ${cases.size} refuted")
  }

  test("terms with no arguments and uninterpreted functions are unknowns") {
    val f = App[SmtSort.IntSort]("f", Vector(n))
    assertEquals(implies(EqInt(f, f), Nil), Result.Proved)
    assertEquals(
      implies(Gt(f, c(0)), Nil),
      Result.Unknown(Reason.OutsideFragment)
    )
    assertEquals(
      implies(Gt(Add(Vector()), c(0)), Nil),
      Result.Unknown(Reason.OutsideFragment)
    )
    val p = App[SmtSort.BoolSort]("p", Vector(n))
    assertEquals(implies(Or(Vector(p, Not(p))), Nil), Result.Proved)
    assertEquals(implies(p, Nil), Result.Unknown(Reason.OutsideFragment))
  }

  test("a work limit that runs out gives Unknown") {
    val goal = Lt(
      Ite[SmtSort.IntSort](fast, Sub(Vector(n, c(2))), Sub(Vector(n, c(1)))),
      n
    )
    assertEquals(
      IntDecide.implies(goal, List(Gt(n, c(0))), 5),
      Result.Unknown(Reason.WorkLimit)
    )
  }

  // ---------------------------------------------------------------------------
  // Goals the properties found

  test("a case split whose goal restates its conclusion") {
    // provableCaseGen's case split, from "a goal built to follow from the
    // facts is proved" with seed bKIYNUNqfIju_KfiSLcknBzzbAFhV5MmTSNWQVk9KUH=:
    // the facts are a or b, a ==> g and b ==> g, and the goal is g restated
    // by IntDecideGens.equivalent. The ites of the restatement got their own
    // variables, and the search split each against its twin in g: it needed
    // 1,456,000 work, more than seven times the default limit. Sharing
    // their variables and deciding constraints by the bounds already found
    // brings that under 250,000.
    val x = iv("x")
    val y = iv("y")
    val z = iv("z")
    val p = bv("p")
    val q = bv("q")
    val a = Ite[SmtSort.BoolSort](
      And(
        Vector(
          p,
          Gt(
            Ite[SmtSort.IntSort](
              Ite[SmtSort.BoolSort](Lte(y, z), Gt(y, z), Gt(x, z)),
              y,
              z
            ),
            x
          ),
          Gte(Div(c(5), c(5)), z)
        )
      ),
      Gte(Mod(z, c(5)), Div(z, c(4))),
      And(
        Vector(
          Gte(Ite[SmtSort.IntSort](EqBool(Gte(x, y), Gt(y, z)), c(6), x), z),
          BoolConst.False
        )
      )
    )
    val b = And(
      Vector(
        Or(
          Vector(
            EqInt(z, Sub(Vector(z, x))),
            EqInt(Add(Vector(c(-1), x)), Sub(Vector(z, y, c(-5))))
          )
        ),
        Xor(
          Lt(Sub(Vector(c(5), c(0), c(2))), Sub(Vector(z, c(0)))),
          Gt(c(6), Mod(z, c(5)))
        )
      )
    )
    val g = EqBool(
      Or(
        Vector(
          EqInt(
            Ite[SmtSort.IntSort](And(Vector(Lte(x, x), p)), c(0), x),
            Ite[SmtSort.IntSort](EqBool(Gte(y, z), BoolConst.True), z, c(-5))
          ),
          Gt(x, Add(Vector(c(4), c(0))))
        )
      ),
      Or(
        Vector(
          Lte(
            Div(Sub(Vector(c(0), z)), c(5)),
            Ite[SmtSort.IntSort](
              And(Vector(BoolConst.True, q, Lt(x, z))),
              z,
              c(5)
            )
          ),
          Lte(
            Sub(Vector(c(0), Mod(c(-2), c(3)))),
            Ite[SmtSort.IntSort](Ite[SmtSort.BoolSort](p, q, Lt(x, z)), z, x)
          ),
          Lte(
            Sub(Vector(x, z)),
            Ite[SmtSort.IntSort](Or(Vector(p, BoolConst.False)), c(4), y)
          )
        )
      )
    )
    val restated = Not(
      Xor(
        Or(
          Vector(
            Lt(
              Sub(Vector(Add(Vector(Add(Vector(c(4), c(0))), c(0))), x)),
              c(0)
            ),
            And(
              Vector(
                Lte(
                  Ite[SmtSort.IntSort](
                    Not(And(Vector(Not(Not(p)), Gte(x, x)))),
                    x,
                    Add(Vector(c(0), c(0)))
                  ),
                  Ite[SmtSort.IntSort](
                    Not(
                      And(
                        Vector(
                          Implies(
                            Lt(Add(Vector(z, c(0))), Add(Vector(y, c(1)))),
                            BoolConst.True
                          ),
                          Implies(
                            BoolConst.True,
                            Lt(Add(Vector(z, c(0))), Add(Vector(y, c(1))))
                          )
                        )
                      )
                    ),
                    c(-5),
                    z
                  )
                ),
                Gte(
                  Ite[SmtSort.IntSort](
                    Not(And(Vector(Not(Not(p)), Gte(x, x)))),
                    x,
                    Add(Vector(c(0), c(0)))
                  ),
                  Ite[SmtSort.IntSort](
                    Not(
                      And(
                        Vector(
                          Implies(
                            Lt(Add(Vector(z, c(0))), Add(Vector(y, c(1)))),
                            BoolConst.True
                          ),
                          Implies(
                            BoolConst.True,
                            Lt(Add(Vector(z, c(0))), Add(Vector(y, c(1))))
                          )
                        )
                      )
                    ),
                    c(-5),
                    z
                  )
                )
              )
            )
          )
        ),
        Not(
          And(
            Vector(
              Not(
                Lt(
                  Div(Sub(Vector(c(0), z)), c(5)),
                  Add(
                    Vector(
                      Ite[SmtSort.IntSort](
                        And(
                          Vector(
                            Not(Not(BoolConst.True)),
                            Not(Not(q)),
                            Lte(Add(Vector(Add(Vector(x, c(0))), c(1))), z)
                          )
                        ),
                        Add(Vector(z, c(0))),
                        c(5)
                      ),
                      c(1)
                    )
                  )
                )
              ),
              Not(
                Lt(
                  Add(
                    Vector(
                      Add(Vector(c(0), c(0))),
                      Mul(Vector(c(-1), Mod(Add(Vector(c(-2), c(0))), c(3))))
                    )
                  ),
                  Add(
                    Vector(
                      Ite[SmtSort.IntSort](
                        And(
                          Vector(
                            Implies(Not(Not(p)), q),
                            Implies(
                              Not(Not(Not(p))),
                              Not(Gte(x, Add(Vector(z, c(0)))))
                            )
                          )
                        ),
                        Add(Vector(z, c(0))),
                        x
                      ),
                      c(1)
                    )
                  )
                )
              ),
              Not(
                Lt(
                  Add(Vector(x, Mul(Vector(c(-1), z)))),
                  Add(
                    Vector(
                      Ite[SmtSort.IntSort](
                        Not(
                          And(Vector(Not(Not(Not(p))), Not(BoolConst.False)))
                        ),
                        c(4),
                        y
                      ),
                      c(1)
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
    val facts =
      List(Or(Vector(a, b)), Implies(a, g), Implies(b, g), Gte(x, c(-4)))
    assertEquals(
      IntDecide.implies(restated, facts, 2 * IntDecide.DefaultWorkLimit),
      Result.Proved
    )
    // It doesn't follow without the facts: shrinking reported it with none,
    // refuted, which is why that property doesn't shrink.
    val _ = assertRefuted(restated)
  }

  test("Reason messages") {
    Reason.values.foreach(r => assert(r.message.nonEmpty))
  }
}
